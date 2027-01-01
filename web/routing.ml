open Js_of_ocaml
module Route_pack = Map_format.Route_pack

type exports = Js.Unsafe.any

(* Indices of the result record: mirrors of routing-rs/cch/src/ffi.rs (ABI 6). *)
let abi_version = 6
let out_len = 64
let out_version = 0
let out_poly_capacity = 2
let out_bytes = 7
let out_cost = 9
let out_length_dm = 10
let out_points = 11
let out_path_arcs = 12
let out_kind = 13
let out_queries = 14
let out_snap = 16
let snap_len = 16
let out_custom_cells = 52
let out_need_count = 57
let out_time = 58
let out_alternatives = 59

type float64s =
  (float, Bigarray.float64_elt, Bigarray.c_layout) Bigarray.Array1.t

module Int_tbl = Hashtbl.Make (Int)

type need = Need_page of int | Need_chunk of int

type cells = {
  manifest : Route_pack.cells_manifest;
  index_url : string;
  chunks_url : string;
  loaded : bool array;
  page_loaded : bool array;
  pending : unit Promise.t Int_tbl.t;
  pending_pages : unit Promise.t Int_tbl.t;
  mutable on_page_load : (int list -> unit) list;
  mutable loads : int;  (** Pages and chunks loaded so far. *)
  mutable on_load : (unit -> unit) list;
      (** Called once, at the next load ({!fetch_some}). *)
  mutable fetched : float;
  mutable fetches : int;
  mutable cell_ms : float;
  mutable custom_cells : int;
  store : Store.t option;
  page_keys : string array;
  keys : string option array;
  mutable store_hits : int;
  mutable store_bytes : float;
}

type t = {
  exports : exports;
  header : Route_pack.header;
  cells : cells option;
  handle : float;
  mutable closed : bool;
  mutable buffer : Typed_array.arrayBuffer Js.t;
  mutable out : float64s;
  mutable poly : Typed_array.float32Array Js.t;
  mutable poly_xy :
    (float, Bigarray.float32_elt, Bigarray.c_layout) Bigarray.Array1.t;
  mutable views : int;
  customized : bool array;
  mutable snaps : int;
}

let num x = Js.Unsafe.inject (Js.number_of_float x)
let int i = num (float_of_int i)

let call (e : exports) name args : float =
  Js.float_of_number (Js.Unsafe.meth_call e name args : Js.number Js.t)

(* WebAssembly i32 pointers arrive in JS as signed 32-bit numbers; normalise to
   unsigned 32-bit floats so offsets >= 1 GiB (wasm_of_ocaml 31-bit int) or
   >= 2 GiB (signed i32) stay valid byteOffsets. *)
let call_ptr (e : exports) name args : float =
  Js.float_of_number
    (Js.Unsafe.fun_call
       (Js.Unsafe.pure_js_expr "(x => x >>> 0)")
       [| num (call e name args) |])

let u8_view (buf : Typed_array.arrayBuffer Js.t) (off : float) (len : int) :
    Typed_array.uint8Array Js.t =
  Js.Unsafe.fun_call
    (Js.Unsafe.pure_js_expr "(b, o, n) => new Uint8Array(b, o, n)")
    [| Js.Unsafe.inject buf; num off; int len |]

let u32_view (buf : Typed_array.arrayBuffer Js.t) (off : float) (len : int) :
    Typed_array.uint32Array Js.t =
  Js.Unsafe.fun_call
    (Js.Unsafe.pure_js_expr "(b, o, n) => new Uint32Array(b, o, n)")
    [| Js.Unsafe.inject buf; num off; int len |]

let f32_view (buf : Typed_array.arrayBuffer Js.t) (off : float) (len : int) :
    Typed_array.float32Array Js.t =
  Js.Unsafe.fun_call
    (Js.Unsafe.pure_js_expr "(b, o, n) => new Float32Array(b, o, n)")
    [| Js.Unsafe.inject buf; num off; int len |]

let f64_view (buf : Typed_array.arrayBuffer Js.t) (off : float) (len : int) :
    Typed_array.float64Array Js.t =
  Js.Unsafe.fun_call
    (Js.Unsafe.pure_js_expr "(b, o, n) => new Float64Array(b, o, n)")
    [| Js.Unsafe.inject buf; num off; int len |]

let ensure_open t = if t.closed then invalid_arg "Routing: closed"

let memory (e : exports) : Typed_array.arrayBuffer Js.t =
  Js.Unsafe.get (Js.Unsafe.get e "memory") "buffer"

let instantiate (bytes : Typed_array.arrayBuffer Js.t) : exports Promise.t =
  let wasm = Js.Unsafe.get Js.Unsafe.global "WebAssembly" in
  Promise.of_any
    (Js.Unsafe.meth_call wasm "instantiate"
       [| Js.Unsafe.inject bytes; Js.Unsafe.inject (Js.Unsafe.obj [||]) |])
  |> Promise.map (fun r -> Js.Unsafe.get (Js.Unsafe.get r "instance") "exports")

let make_views t =
  ensure_open t;
  let buf = memory t.exports in
  let out_ptr = call_ptr t.exports "rt_out" [| num t.handle |] in
  let poly_ptr = call_ptr t.exports "rt_polyline" [| num t.handle |] in
  let out = f64_view buf out_ptr out_len in
  t.buffer <- buf;
  t.out <- Bigarray.array1_of_genarray (Typed_array.to_genarray out);
  t.poly <- f32_view buf poly_ptr (2 * int_of_float t.out.{out_poly_capacity});
  t.poly_xy <- Bigarray.array1_of_genarray (Typed_array.to_genarray t.poly);
  t.views <- t.views + 1

let check_views t =
  ensure_open t;
  if
    (not (Js.strict_equals (memory t.exports) t.buffer))
    || t.poly##.length <> 2 * int_of_float t.out.{out_poly_capacity}
  then make_views t

let now () = Js.to_float Performance.performance##now

let copy_in exports (buf : Typed_array.arrayBuffer Js.t) =
  let len = buf##.byteLength in
  let ptr = call_ptr exports "rt_alloc" [| int len |] in
  if ptr =. 0. then failwith "routing: rt_alloc failed";
  let dst = u8_view (memory exports) ptr len in
  dst##set_fromTypedArray (new%js Typed_array.uint8Array_fromBuffer buf) 0;
  (ptr, len)

let open_ exports (pack : Typed_array.arrayBuffer Js.t) =
  let header = Route_pack.read_header (Pack_source.of_array_buffer pack) in
  let ptr, len = copy_in exports pack in
  let handle = call_ptr exports "rt_open" [| num ptr; int len |] in
  if handle =. 0. then
    failwith
      (Printf.sprintf "routing: rt_open rejected the pack (error %.0f)"
         (call exports "rt_error" [||]));
  let dummy = Bigarray.Array1.create Bigarray.float64 Bigarray.c_layout 0 in
  let t =
    {
      exports;
      header;
      cells = None;
      handle;
      closed = false;
      snaps = 0;
      buffer = memory exports;
      out = dummy;
      poly = new%js Typed_array.float32Array 0;
      poly_xy = Bigarray.Array1.create Bigarray.float32 Bigarray.c_layout 0;
      views = 0;
      customized = Array.make (Array.length header.h_groups) false;
    }
  in
  make_views t;
  if int_of_float t.out.{out_version} <> abi_version then begin
    let v = t.out.{out_version} in
    ignore (call exports "rt_close" [| num handle |]);
    failwith
      (Printf.sprintf "routing: runtime interface version %.0f, expected %d" v
         abi_version)
  end;
  t

(* ---- Cell packs (formats 7 to 9) ---- *)

let open_cells ?store exports (manifest : Typed_array.arrayBuffer Js.t) ~url =
  let src = Pack_source.of_array_buffer manifest in
  let m = Route_pack.read_cells_manifest src in
  let index_url, chunks_url = Route_pack.cells_files m ~manifest:url in
  let page_keys =
    match store with
    | Some _ ->
        Array.map
          (fun (pd : Route_pack.page_dir) -> Store.routing_key pd.pg_hash)
          m.c_pages
    | None -> [||]
  in
  let keys =
    Array.map
      (function
        | Some (ck : Route_pack.chunk_meta) when Option.is_some store ->
            Some (Store.routing_key ck.ck_hash)
        | _ -> None)
      m.c_chunks
  in
  let header : Route_pack.header =
    {
      h_frame = m.c_frame;
      h_profiles = m.c_profiles;
      h_groups = m.c_metric_group;
      h_time_metric = m.c_time_metric;
      h_bytes = m.c_bytes;
      h_arcs = 0;
      h_edges = m.c_edges;
      h_shape_points = 0;
      h_segments = 0;
    }
  in
  let ptr, len = copy_in exports manifest in
  let handle = call_ptr exports "rt_cells_open" [| num ptr; int len |] in
  if handle =. 0. then
    failwith
      (Printf.sprintf
         "routing: rt_cells_open rejected the manifest (error %.0f)"
         (call exports "rt_error" [||]));
  let t =
    {
      exports;
      header;
      cells =
        Some
          {
            manifest = m;
            index_url;
            chunks_url;
            loaded = Array.make (Route_pack.chunk_count m) false;
            page_loaded = Array.make (Array.length m.c_pages) false;
            pending = Int_tbl.create 16;
            pending_pages = Int_tbl.create 8;
            on_page_load = [];
            loads = 0;
            on_load = [];
            fetched = float len;
            fetches = 0;
            cell_ms = 0.;
            custom_cells = 0;
            store;
            page_keys;
            keys;
            store_hits = 0;
            store_bytes = 0.;
          };
      handle;
      closed = false;
      snaps = 0;
      buffer = memory exports;
      out = Bigarray.Array1.create Bigarray.float64 Bigarray.c_layout 0;
      poly = new%js Typed_array.float32Array 0;
      poly_xy = Bigarray.Array1.create Bigarray.float32 Bigarray.c_layout 0;
      views = 0;
      customized = Array.make (Array.length m.c_metric_group) false;
    }
  in
  make_views t;
  if int_of_float t.out.{out_version} <> abi_version then begin
    let v = t.out.{out_version} in
    ignore (call exports "rt_close" [| num handle |]);
    failwith
      (Printf.sprintf "routing: runtime interface version %.0f, expected %d" v
         abi_version)
  end;
  t

let cells t = t.cells

let cells_exn t =
  match t.cells with
  | Some c -> c
  | None -> invalid_arg "Routing: not a cell pack"

let on_page_load t f =
  match t.cells with
  | Some c -> c.on_page_load <- f :: c.on_page_load
  | None -> ()

let note_load c =
  c.loads <- c.loads + 1;
  let l = c.on_load in
  c.on_load <- [];
  List.iter (fun f -> f ()) l

let load_page_buf t pg (buf : Typed_array.arrayBuffer Js.t) ~verified =
  ensure_open t;
  let c = cells_exn t in
  let ptr, len = copy_in t.exports buf in
  let s =
    int_of_float
      (call t.exports "rt_cells_load_page"
         [|
           num t.handle;
           int pg;
           num ptr;
           int len;
           int (if verified then 1 else 0);
         |])
  in
  check_views t;
  if s <> 0 then failwith (Printf.sprintf "routing: page %d rejected (%d)" pg s);
  let ids =
    Route_pack.load_cells_page c.manifest pg (Pack_source.of_array_buffer buf)
  in
  if Option.is_some c.store then
    List.iter
      (fun ch ->
        match c.manifest.c_chunks.(ch) with
        | Some ck -> c.keys.(ch) <- Some (Store.routing_key ck.ck_hash)
        | None -> ())
      ids;
  c.page_loaded.(pg) <- true;
  note_load c;
  ids

let load_chunk t chunk (buf : Typed_array.arrayBuffer Js.t) ~verified =
  ensure_open t;
  let c = cells_exn t in
  let ptr, len = copy_in t.exports buf in
  let s =
    int_of_float
      (call t.exports "rt_cells_load"
         [|
           num t.handle;
           int chunk;
           num ptr;
           int len;
           int (if verified then 1 else 0);
         |])
  in
  check_views t;
  if s <> 0 then
    failwith (Printf.sprintf "routing: chunk %d rejected (%d)" chunk s);
  c.loaded.(chunk) <- true;
  note_load c

let is_loaded t chunk =
  match t.cells with Some c -> c.loaded.(chunk) | None -> true

let group_of_metric t k =
  match t.cells with Some c -> c.manifest.c_metric_group.(k) | None -> 0

let js_error msg =
  Promise.error_of_any
    (Js.Unsafe.inject (new%js Js.error_constr (Js.string msg)))

let reject_msg msg = Promise.reject (js_error msg)

let slice_checked (buf : Typed_array.arrayBuffer Js.t) ~offset ~len =
  let total = float buf##.byteLength in
  let stop = offset +. float len in
  if offset <. 0. || len < 0 || stop >. total then None
  else
    Some
      (Js.Unsafe.meth_call buf "slice" [| num offset; num stop |]
        : Typed_array.arrayBuffer Js.t)

let fetch_range url (offset, len) =
  if len <= 0 then Promise.resolve (new%js Typed_array.arrayBuffer 0)
  else
    Range_request.fetch url ~first:offset ~last:(offset +. float (len - 1))
    |> Promise.then_ (fun (resp : Fetch.response Js.t) ->
        let status = resp##.status in
        if status <> 206 && status <> 200 then
          reject_msg (Printf.sprintf "%s: HTTP %d" url status)
        else Promise.map (fun b -> (b, status = 200)) resp##arrayBuffer)
    |> Promise.then_ (fun ((b : Typed_array.arrayBuffer Js.t), whole) ->
        if whole then
          match slice_checked b ~offset ~len with
          | Some s -> Promise.resolve s
          | None ->
              reject_msg
                (Printf.sprintf
                   "%s: truncated response (%d bytes, need %.0f..%.0f)" url
                   b##.byteLength offset
                   (offset +. float len))
        else if b##.byteLength < len then
          reject_msg
            (Printf.sprintf "%s: truncated range (%d bytes, expected %d)" url
               b##.byteLength len)
        else Promise.resolve b)

let gap = 16384
let max_run = 4 * 1024 * 1024

let runs ?(parts = [||]) ~gap ~range ids =
  let part_of off = fst (Map_format.Parts.of_offset parts off) in
  List.fold_left
    (fun acc id ->
      let o, len = range id in
      match acc with
      | (a, b, l) :: rest
        when part_of (fst (range a)) = part_of o
             && o -. (fst (range b) +. float (snd (range b))) <=. float gap
             && o +. float len -. fst (range a) <=. float max_run ->
          (a, id, id :: l) :: rest
      | _ -> (id, id, [ id ]) :: acc)
    []
    (List.sort (fun a b -> Float.compare (fst (range a)) (fst (range b))) ids)
  |> List.rev_map (fun (a, b, l) -> (a, b, List.rev l))

let wait_loaded loaded id p =
  Promise.catch
    (fun e -> if loaded.(id) then Promise.resolve () else Promise.reject e)
    p

let rec fetch_pages t pages =
  if t.closed then reject_msg "routing: closed"
  else
    let c = cells_exn t in
    let pages = List.sort_uniq compare pages in
    let todo =
      List.filter
        (fun pg -> not (c.page_loaded.(pg) || Int_tbl.mem c.pending_pages pg))
        pages
    in
    let waits =
      List.filter_map
        (fun pg ->
          Option.map
            (wait_loaded c.page_loaded pg)
            (Int_tbl.find_opt c.pending_pages pg))
        pages
    in
    if List.is_empty todo then Promise.all waits |> Promise.map ignore
    else begin
      let range pg =
        let pd = c.manifest.c_pages.(pg) in
        (pd.pg_offset, pd.pg_length)
      in
      let fetch_run (a, b, l) =
        let o = fst (range a) in
        let e = fst (range b) +. float (snd (range b)) in
        match c.store with
        | None ->
            fetch_range c.index_url (o, int_of_float (e -. o))
            |> Promise.then_ (fun (buf : Typed_array.arrayBuffer Js.t) ->
                c.fetched <- c.fetched +. float buf##.byteLength;
                c.fetches <- c.fetches + 1;
                let rec slice_all acc = function
                  | [] -> Promise.resolve (List.rev acc)
                  | pg :: rest -> (
                      let off, len = range pg in
                      match slice_checked buf ~offset:(off -. o) ~len with
                      | Some s -> slice_all ((pg, s, false, false) :: acc) rest
                      | None ->
                          reject_msg
                            (Printf.sprintf
                               "routing: page %d range out of bounds" pg))
                in
                slice_all [] l)
        | Some s ->
            let items =
              List.map
                (fun pg -> (c.page_keys.(pg), fst (range pg), snd (range pg)))
                l
            in
            fst (Store.fetch s ~url:c.index_url ~first:o ~last:(e -. 1.) items)
            |> Promise.then_ (fun (r : Store.fetched) ->
                c.fetched <- c.fetched +. float r.bytes;
                c.fetches <- c.fetches + 1;
                let rec collect acc l_pg l_buf =
                  match (l_pg, l_buf) with
                  | [], [] -> Promise.resolve (List.rev acc)
                  | pg :: rest_pg, (_, Some buf) :: rest_buf ->
                      (* Verified by Web Crypto in store_worker.js. *)
                      collect ((pg, buf, false, true) :: acc) rest_pg rest_buf
                  | pg :: _, (_, None) :: _ ->
                      reject_msg
                        (Printf.sprintf
                           "routing: page %d differs from the manifest on the \
                            server (the pack was rebuilt: reload the page)"
                           pg)
                  | _ -> reject_msg "routing: unexpected page count from store"
                in
                collect [] l r.chunks)
      in
      let stored, net =
        match c.store with
        | Some s -> List.partition (fun pg -> Store.has s c.page_keys.(pg)) todo
        | None -> ([], todo)
      in
      let from_store =
        match c.store with
        | None -> Promise.resolve []
        | Some s ->
            let ver = Store.verify s in
            Promise.all
              (List.map
                 (fun pg ->
                   Store.get s c.page_keys.(pg) ~length:(snd (range pg))
                   |> Promise.map (fun b -> (pg, b, ver)))
                 stored)
      in
      let p =
        from_store
        |> Promise.then_ (fun hits ->
            let found =
              List.filter_map
                (fun (pg, b, ver) -> Option.map (fun b -> (pg, b, true, ver)) b)
                hits
            in
            let missed =
              List.filter_map
                (fun (pg, b, _) -> if Option.is_none b then Some pg else None)
                hits
            in
            Promise.all
              (List.map fetch_run
                 (runs ~gap:4096 ~range (List.sort compare (net @ missed))))
            |> Promise.map (fun l -> found @ List.concat l))
        |> Promise.then_ (fun l ->
            Promise.all waits |> Promise.map (fun _ -> l))
        |> Promise.then_ (fun bufs ->
            if t.closed then reject_msg "routing: closed"
            else begin
              let retry = ref [] in
              let loaded_ids = ref [] in
              let error = ref None in
              List.iter
                (fun (pg, buf, from_store, verified) ->
                  if Option.is_some !error then ()
                  else begin
                    Int_tbl.remove c.pending_pages pg;
                    if not c.page_loaded.(pg) then
                      if not from_store then
                        begin match load_page_buf t pg buf ~verified with
                        | ids -> loaded_ids := ids @ !loaded_ids
                        | exception Failure msg -> error := Some msg
                        | exception Map_format.Container.Format_error msg ->
                            error := Some msg
                        end
                      else
                        match load_page_buf t pg buf ~verified with
                        | ids ->
                            c.store_hits <- c.store_hits + 1;
                            c.store_bytes <-
                              c.store_bytes +. float buf##.byteLength;
                            loaded_ids := ids @ !loaded_ids
                        | exception
                            (Failure msg | Map_format.Container.Format_error msg)
                          ->
                            Console.console##warn
                              (Js.string
                                 (Printf.sprintf
                                    "routing: stored %s, fetching it again" msg));
                            Option.iter
                              (fun s -> Store.remove s [ c.page_keys.(pg) ])
                              c.store;
                            retry := pg :: !retry
                  end)
                bufs;
              let notify () =
                if not (List.is_empty !loaded_ids) then
                  let ids = List.sort_uniq compare !loaded_ids in
                  List.iter (fun f -> f ids) c.on_page_load
              in
              match !error with
              | Some msg ->
                  notify ();
                  reject_msg msg
              | None ->
                  notify ();
                  if List.is_empty !retry then Promise.resolve ()
                  else fetch_pages t !retry
            end)
      in
      List.iter (fun pg -> Int_tbl.replace c.pending_pages pg p) todo;
      ignore
        (Promise.catch
           (fun _ ->
             List.iter
               (fun pg ->
                 match Int_tbl.find_opt c.pending_pages pg with
                 | Some q when q == p -> Int_tbl.remove c.pending_pages pg
                 | _ -> ())
               todo;
             Promise.resolve ())
           p);
      p
    end

let chunk_kind c ch =
  match c.manifest.c_chunks.(ch) with Some ck -> ck.ck_kind | None -> 3

let chunk_key c ch =
  match c.keys.(ch) with
  | Some k -> k
  | None -> failwith (Printf.sprintf "routing: chunk %d key not loaded" ch)

(* Whether a chunk can be loaded: the geometry of a piece or a cell comes first. *)
let geometry_there c ch =
  let there = Array.for_all (fun g -> c.loaded.(g)) in
  match c.manifest.c_chunks.(ch) with
  | Some { ck_kind = 1; ck_arg0 = p; _ } ->
      there c.manifest.c_pieces_arr.(p).p_geom_chunks
  | Some { ck_kind = 3; ck_arg0 = cell; _ } -> (
      match c.manifest.c_cells_arr.(cell) with
      | Some ci -> there ci.cl_geom_chunks
      | None -> false)
  | Some { ck_kind = 4; ck_arg0 = cell; _ } -> (
      match c.manifest.c_cells_arr.(cell) with
      | Some ci ->
          let ok = ref true in
          for i = 0 to ci.cl_tgeom_count - 1 do
            if not c.loaded.(ci.cl_geom_chunks.(i)) then ok := false
          done;
          !ok
      | None -> false)
  | _ -> true

let rec fetch_chunks t chunks =
  if t.closed then reject_msg "routing: closed"
  else
    let c = cells_exn t in
    let chunks = List.sort_uniq compare chunks in
    let todo =
      List.filter
        (fun ch -> not (c.loaded.(ch) || Int_tbl.mem c.pending ch))
        chunks
    in
    let waits =
      List.filter_map
        (fun ch ->
          Option.map (wait_loaded c.loaded ch) (Int_tbl.find_opt c.pending ch))
        chunks
    in
    if List.is_empty todo then Promise.all waits |> Promise.map ignore
    else if
      Option.is_some c.store
      && List.exists (fun ch -> Option.is_none c.keys.(ch)) todo
    then
      let ch = List.find (fun ch -> Option.is_none c.keys.(ch)) todo in
      reject_msg (Printf.sprintf "routing: chunk %d key not loaded" ch)
    else begin
      let range = Route_pack.chunk_range c.manifest in
      let parts = c.manifest.c_chunk_parts in
      let fetch_run (a, b, l) =
        let o = fst (range a) in
        let e = fst (range b) +. float (snd (range b)) in
        let part, part_base = Map_format.Parts.of_offset parts o in
        let url = Map_format.Parts.part_url c.chunks_url part in
        match c.store with
        | None ->
            fetch_range url (o -. part_base, int_of_float (e -. o))
            |> Promise.then_ (fun (buf : Typed_array.arrayBuffer Js.t) ->
                c.fetched <- c.fetched +. float buf##.byteLength;
                c.fetches <- c.fetches + 1;
                let rec slice_all acc = function
                  | [] -> Promise.resolve (List.rev acc)
                  | ch :: rest -> (
                      let off, len = range ch in
                      match slice_checked buf ~offset:(off -. o) ~len with
                      | Some s -> slice_all ((ch, s, false, false) :: acc) rest
                      | None ->
                          reject_msg
                            (Printf.sprintf
                               "routing: chunk %d range out of bounds (%d \
                                bytes)"
                               ch buf##.byteLength))
                in
                slice_all [] l)
        | Some s ->
            let items =
              List.map
                (fun ch ->
                  (chunk_key c ch, fst (range ch) -. part_base, snd (range ch)))
                l
            in
            fst
              (Store.fetch s ~url ~first:(o -. part_base)
                 ~last:(e -. 1. -. part_base)
                 items)
            |> Promise.then_ (fun (r : Store.fetched) ->
                c.fetched <- c.fetched +. float r.bytes;
                c.fetches <- c.fetches + 1;
                let rec collect acc l_ch l_buf =
                  match (l_ch, l_buf) with
                  | [], [] -> Promise.resolve (List.rev acc)
                  | ch :: rest_ch, (_, Some buf) :: rest_buf ->
                      (* Verified by Web Crypto in store_worker.js. *)
                      collect ((ch, buf, false, true) :: acc) rest_ch rest_buf
                  | ch :: _, (_, None) :: _ ->
                      reject_msg
                        (Printf.sprintf
                           "routing: chunk %d differs from the manifest on the \
                            server (the pack was rebuilt: reload the page)"
                           ch)
                  | _ -> reject_msg "routing: unexpected chunk count from store"
                in
                collect [] l r.chunks)
      in
      let stored, net =
        match c.store with
        | Some s -> List.partition (fun ch -> Store.has s (chunk_key c ch)) todo
        | None -> ([], todo)
      in
      let from_store =
        match c.store with
        | None -> Promise.resolve []
        | Some s ->
            let ver = Store.verify s in
            Promise.all
              (List.map
                 (fun ch ->
                   Store.get s (chunk_key c ch) ~length:(snd (range ch))
                   |> Promise.map (fun b -> (ch, b, ver)))
                 stored)
      in
      let count_stored (buf : Typed_array.arrayBuffer Js.t) =
        c.store_hits <- c.store_hits + 1;
        c.store_bytes <- c.store_bytes +. float buf##.byteLength
      in
      let by_kind =
        List.sort (fun (a, _, _, _) (b, _, _, _) ->
            let d = compare (chunk_kind c a) (chunk_kind c b) in
            if d <> 0 then d else compare a b)
      in
      (* What arrived and is not loaded yet. Each answer is loaded as it comes, for
       {!fetch_some}; what cannot be (its geometry is still on its way, or it is
       damaged) is left to [load_sorted], once everything is there. *)
      let waiting = ref [] in
      let arrived items =
        if t.closed then ()
        else
          waiting :=
            List.filter
              (fun (ch, buf, from_store, verified) ->
                if c.loaded.(ch) then begin
                  Int_tbl.remove c.pending ch;
                  false
                end
                else if not (geometry_there c ch) then true
                else
                  match load_chunk t ch buf ~verified with
                  | () ->
                      Int_tbl.remove c.pending ch;
                      if from_store then count_stored buf;
                      false
                  | exception Failure _ -> true)
              (by_kind (items @ !waiting))
      in
      let rec load_sorted sorted =
        if t.closed then reject_msg "routing: closed"
        else begin
          let retry = ref [] in
          let deferred = ref [] in
          let failed_kind = ref max_int in
          let error = ref None in
          List.iter
            (fun ((ch, buf, from_store, verified) as item) ->
              if Option.is_some !error then ()
              else if chunk_kind c ch > !failed_kind then
                deferred := item :: !deferred
              else begin
                Int_tbl.remove c.pending ch;
                if not c.loaded.(ch) then
                  if not from_store then
                    begin match load_chunk t ch buf ~verified with
                    | () -> ()
                    | exception Failure msg -> error := Some msg
                    end
                  else
                    match load_chunk t ch buf ~verified with
                    | () -> count_stored buf
                    | exception Failure msg ->
                        Console.console##warn
                          (Js.string
                             (Printf.sprintf
                                "routing: stored %s, fetching it again" msg));
                        Option.iter
                          (fun s -> Store.remove s [ chunk_key c ch ])
                          c.store;
                        if chunk_kind c ch < !failed_kind then
                          failed_kind := chunk_kind c ch;
                        retry := ch :: !retry
              end)
            sorted;
          match !error with
          | Some msg -> reject_msg msg
          | None ->
              if List.is_empty !retry then Promise.resolve ()
              else
                fetch_chunks t !retry
                |> Promise.then_ (fun () ->
                    let rest = List.rev !deferred in
                    if List.is_empty rest then Promise.resolve ()
                    else load_sorted rest)
        end
      in
      let from_net =
        Promise.all
          (List.map
             (fun run -> fetch_run run |> Promise.map arrived)
             (runs ~parts ~gap ~range (List.sort compare net)))
      in
      let from_store =
        from_store
        |> Promise.then_ (fun hits ->
            let found =
              List.filter_map
                (fun (ch, b, ver) -> Option.map (fun b -> (ch, b, true, ver)) b)
                hits
            in
            arrived found;
            let missed =
              List.filter_map
                (fun (ch, b, _) -> if Option.is_none b then Some ch else None)
                hits
            in
            Promise.all
              (List.map
                 (fun run -> fetch_run run |> Promise.map arrived)
                 (runs ~parts ~gap ~range (List.sort compare missed))))
      in
      let p =
        Promise.all [ from_store; from_net ]
        |> Promise.then_ (fun _ -> Promise.all waits)
        |> Promise.then_ (fun _ -> load_sorted (by_kind !waiting))
      in
      List.iter (fun ch -> Int_tbl.replace c.pending ch p) todo;
      ignore
        (Promise.catch
           (fun _ ->
             List.iter
               (fun ch ->
                 match Int_tbl.find_opt c.pending ch with
                 | Some q when q == p -> Int_tbl.remove c.pending ch
                 | _ -> ())
               todo;
             Promise.resolve ())
           p);
      p
    end

let fetch_needed t items =
  let pages =
    List.filter_map
      (function Need_page pg -> Some pg | Need_chunk _ -> None)
      items
  in
  let chunks =
    List.filter_map
      (function Need_chunk ch -> Some ch | Need_page _ -> None)
      items
  in
  let p_pages =
    if List.is_empty pages then Promise.resolve () else fetch_pages t pages
  in
  let p_chunks =
    if List.is_empty chunks then Promise.resolve () else fetch_chunks t chunks
  in
  Promise.all [ p_pages; p_chunks ] |> Promise.map ignore

let fetch_some t items ~after =
  let c = cells_exn t in
  let done_ = ref false in
  let progress =
    Promise.make (fun ~resolve ~reject:_ ->
        c.on_load <-
          (fun () ->
            if not !done_ then
              ignore
                (Dom_html.window##setTimeout
                   (Js.wrap_callback (fun () -> if not !done_ then resolve ()))
                   (Js.float after)))
          :: c.on_load)
  in
  let all = fetch_needed t items in
  let mark_done _ =
    done_ := true;
    Promise.resolve ()
  in
  ignore (Promise.then_ mark_done all |> Promise.catch mark_done);
  (all, Promise.race [ all; progress ])

let loads t = match t.cells with Some c -> c.loads | None -> 0

(* ---- Steps that may miss data ---- *)

let max_tries = 64
let min_retry_ms = 30.

let run ?(current = fun () -> true) ?(on_wait = ignore) t ~customize ~on_error
    step k =
  let failure = ref None in
  let fail e =
    let text =
      Js.Unsafe.fun_call Js.Unsafe.global##._String [| Promise.error_to_any e |]
    in
    on_error ~async:true ("routing: fetching routing data: " ^ Js.to_string text)
  in
  let rec loop async n before =
    let t0 = now () in
    match step () with
    | `Done v -> k async v
    | `Fetch _ when n >= max_tries ->
        on_error ~async
          "routing: exceeded cell fetch limit while resolving route"
    | `Fetch items ->
        let after = Float.max min_retry_ms (2. *. (now () -. t0)) in
        let all, some = fetch_some t items ~after in
        (* An answer that fails after [some] is settled is seen at the next one. *)
        ignore
          (Promise.catch
             (fun e ->
               failure := Some e;
               Promise.resolve ())
             all);
        on_wait 1;
        let done_ = ref false in
        let release () =
          if not !done_ then begin
            done_ := true;
            on_wait (-1)
          end
        in
        ignore
          (some
          |> Promise.map (fun () ->
              release ();
              if current () then
                match !failure with
                | Some e -> fail e
                | None -> (
                    match customize () with
                    | () ->
                        let l = loads t in
                        loop true (if l > before then 0 else n + 1) l
                    | exception Failure msg -> on_error ~async:true msg))
          |> Promise.catch (fun e ->
              release ();
              if current () then fail e;
              Promise.resolve ()))
  in
  loop false 0 (loads t)

let fetch_all t =
  let c = cells_exn t in
  let all_pages = List.init (Array.length c.manifest.c_pages) Fun.id in
  fetch_pages t all_pages
  |> Promise.then_ (fun () ->
      fetch_chunks t (List.init (Route_pack.chunk_count c.manifest) Fun.id))

let needed t =
  ensure_open t;
  let n = int_of_float t.out.{out_need_count} in
  if n <= 0 then []
  else begin
    let ptr = call_ptr t.exports "rt_cells_needed" [| num t.handle |] in
    check_views t;
    let a = u32_view (memory t.exports) ptr (2 * n) in
    List.init n (fun i ->
        let kind =
          int_of_float (Js.float_of_number (Typed_array.unsafe_get a (2 * i)))
        and id =
          int_of_float
            (Js.float_of_number (Typed_array.unsafe_get a ((2 * i) + 1)))
        in
        if kind = 0 then Need_page id else Need_chunk id)
  end

let loaded_cells t g =
  match t.cells with
  | None -> 0
  | Some c ->
      let m = c.manifest in
      let c0, nm =
        if g < 0 then (0, m.c_cells)
        else (m.c_group_first_cell.(g), m.c_group_cells.(g))
      in
      let n = ref 0 in
      for cell = c0 to c0 + nm - 1 do
        match m.c_cells_arr.(cell) with
        | Some ci when c.loaded.(ci.cl_chunk) -> incr n
        | _ -> ()
      done;
      !n

let loaded_pieces t g =
  match t.cells with
  | None -> 0
  | Some c ->
      let m = c.manifest in
      let p0, np =
        if g < 0 then (0, m.c_pieces)
        else (m.c_group_first_piece.(g), m.c_group_pieces.(g))
      in
      let n = ref 0 in
      for p = p0 to p0 + np - 1 do
        if c.loaded.(m.c_pieces_arr.(p).p_chunk) then incr n
      done;
      !n

let header t = t.header
let metric_count t = Array.length t.customized
let polyline_capacity t = int_of_float t.out.{out_poly_capacity}
let runtime_bytes t = int_of_float t.out.{out_bytes}
let memory_bytes t = (memory t.exports)##.byteLength
let views_made t = t.views

let is_customized t k =
  match t.cells with
  | Some _ -> true
  | None -> k >= 0 && k < Array.length t.customized && t.customized.(k)

let status t name args =
  ensure_open t;
  let s = int_of_float (call t.exports name args) in
  check_views t;
  s

let customize t k =
  match t.cells with
  | None ->
      let s = status t "rt_customize" [| num t.handle; int k |] in
      if s <> 0 then
        failwith
          (Printf.sprintf "routing: customisation of metric %d failed (%d)" k s);
      t.customized.(k) <- true
  | Some c ->
      let t0 = now () in
      let s = status t "rt_customize" [| num t.handle; int k |] in
      c.cell_ms <- now () -. t0;
      c.custom_cells <- int_of_float t.out.{out_custom_cells};
      if s <> 0 then
        failwith
          (Printf.sprintf "routing: customisation of metric %d failed (%d)" k s)

let snap t ~slot ~metric ~x ~y ~max_dist =
  t.snaps <- t.snaps + 1;
  status t "rt_snap"
    [| num t.handle; int slot; int metric; num x; num y; num max_dist |]

let route ?(cost_only = false) t ~metric =
  let s =
    status t "rt_route"
      [| num t.handle; int metric; int (if cost_only then 1 else 0) |]
  in
  (match t.cells with
  | Some c -> c.custom_cells <- int_of_float t.out.{out_custom_cells}
  | None -> ());
  s

let alternatives t ~metric ~max =
  let s = status t "rt_alternatives" [| num t.handle; int metric; int max |] in
  (s, if s = 0 then int_of_float t.out.{out_alternatives} else 0)

let snaps t = t.snaps
let alternative t i = status t "rt_alternative" [| num t.handle; int i |]
let record t i = t.out.{i}
let cost t = t.out.{out_cost}
let time t = t.out.{out_time}
let length_dm t = t.out.{out_length_dm}
let points t = int_of_float t.out.{out_points}
let path_arcs t = int_of_float t.out.{out_path_arcs}
let kind t = int_of_float t.out.{out_kind}
let queries t = int_of_float t.out.{out_queries}

type snapped = {
  found : bool;
  qx : float;
  qy : float;
  edge : int;
  seg : int;
  x : float;
  y : float;
  dist : float;
}

let snapped t slot =
  if slot <> 0 && slot <> 1 then invalid_arg "Routing.snapped: invalid slot";
  let r i = t.out.{out_snap + (snap_len * slot) + i} in
  {
    found = r 0 =. 1.;
    qx = r 2;
    qy = r 3;
    edge = int_of_float (r 4);
    seg = int_of_float (r 5);
    x = r 7;
    y = r 8;
    dist = r 9;
  }

let polyline t = t.poly
let polyline_xy t = t.poly_xy

let close t =
  if not t.closed then begin
    t.closed <- true;
    ignore (call t.exports "rt_close" [| num t.handle |]);
    t.out <- Bigarray.Array1.create Bigarray.float64 Bigarray.c_layout 0;
    t.poly <- new%js Typed_array.float32Array 0;
    t.poly_xy <- Bigarray.Array1.create Bigarray.float32 Bigarray.c_layout 0
  end

let open_any ?store exports (buf : Typed_array.arrayBuffer Js.t) ~url =
  let magic =
    Js.to_string
      (Js.Unsafe.fun_call
         (Js.Unsafe.pure_js_expr
            "(b => String.fromCharCode(...new Uint8Array(b, 0, Math.min(8, \
             b.byteLength))))")
         [| Js.Unsafe.inject buf |])
  in
  if not (String.equal magic Route_pack.cells_magic) then
    Promise.resolve (open_ exports buf)
  else Promise.resolve (open_cells ?store exports buf ~url)
