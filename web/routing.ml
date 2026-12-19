open Js_of_ocaml
module Route_pack = Map_format.Route_pack

type exports = Js.Unsafe.any

(* Indices of the result record: mirrors of routing-rs/cch/src/ffi.rs. *)
let abi_version = 3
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
let out_need_cell = 49
let out_custom_cells = 52
let out_need_count = 57

type float64s =
  (float, Bigarray.float64_elt, Bigarray.c_layout) Bigarray.Array1.t

module Int_tbl = Hashtbl.Make (Int)

type cells = {
  manifest : Route_pack.cells_manifest;
  chunks_url : string;
  loaded : bool array;  (** Per chunk. *)
  kind : int array;
      (** Per chunk, its loading rank: 0 geometry, 1 a T, 2 a cell, 3 defaults.
      *)
  pending : unit Promise.t Int_tbl.t;
  mutable fetched : float;  (** Bytes fetched (manifest included). *)
  mutable fetches : int;  (** HTTP requests. *)
  mutable cell_ms : float;  (** Last customisation: the cells' step. *)
  mutable t_ms : float;  (** ... and T's. *)
  mutable custom_cells : int;
  mutable hybrid : bool;
  store : Store.t option;
  keys : string array;  (** Store keys of the chunks ({!Store.routing_key}). *)
  mutable store_hits : int;
  mutable store_bytes : float;
}

type t = {
  exports : exports;
  header : Route_pack.header;
  cells : cells option;
  handle : float;  (** A pointer into the module's memory (a JS number). *)
  mutable closed : bool;
  mutable buffer : Typed_array.arrayBuffer Js.t;
      (** The memory the views are on. *)
  mutable out : float64s;
  mutable poly : Typed_array.float32Array Js.t;
  mutable poly_xy :
    (float, Bigarray.float32_elt, Bigarray.c_layout) Bigarray.Array1.t;
  mutable views : int;
  customized : bool array;
}

let num x = Js.Unsafe.inject (Js.number_of_float x)
let int i = num (float_of_int i)

let call (e : exports) name args : float =
  Js.float_of_number (Js.Unsafe.meth_call e name args : Js.number Js.t)

let memory (e : exports) : Typed_array.arrayBuffer Js.t =
  Js.Unsafe.get (Js.Unsafe.get e "memory") "buffer"

let instantiate (bytes : Typed_array.arrayBuffer Js.t) : exports Promise.t =
  let wasm = Js.Unsafe.get Js.Unsafe.global "WebAssembly" in
  Promise.of_any
    (Js.Unsafe.meth_call wasm "instantiate"
       [| Js.Unsafe.inject bytes; Js.Unsafe.inject (Js.Unsafe.obj [||]) |])
  |> Promise.map (fun r -> Js.Unsafe.get (Js.Unsafe.get r "instance") "exports")

(* The views, after rt_open, and again only if the memory was replaced. *)
let make_views t =
  let buf = memory t.exports in
  let out_ptr = int_of_float (call t.exports "rt_out" [| num t.handle |]) in
  let poly_ptr =
    int_of_float (call t.exports "rt_polyline" [| num t.handle |])
  in
  let out = new%js Typed_array.float64Array_inBuffer buf out_ptr out_len in
  t.buffer <- buf;
  t.out <- Bigarray.array1_of_genarray (Typed_array.to_genarray out);
  t.poly <-
    new%js Typed_array.float32Array_inBuffer
      buf poly_ptr
      (2 * int_of_float t.out.{out_poly_capacity});
  t.poly_xy <- Bigarray.array1_of_genarray (Typed_array.to_genarray t.poly);
  t.views <- t.views + 1

(* Also when the polyline arena moved: rt_route grows it on a cell handle (ABI 3), and
   then its capacity in the record changes. *)
let check_views t =
  if
    (not (Js.strict_equals (memory t.exports) t.buffer))
    || t.poly##.length <> 2 * int_of_float t.out.{out_poly_capacity}
  then make_views t

let now () = Js.to_float Performance.performance##now

(* Copies a buffer into the module (rt_alloc may grow the memory). *)
let copy_in exports (buf : Typed_array.arrayBuffer Js.t) =
  let len = buf##.byteLength in
  let ptr = call exports "rt_alloc" [| int len |] in
  if ptr =. 0. then failwith "routing: rt_alloc failed";
  let dst =
    new%js Typed_array.uint8Array_inBuffer
      (memory exports) (int_of_float ptr) len
  in
  dst##set_fromTypedArray (new%js Typed_array.uint8Array_fromBuffer buf) 0;
  (ptr, len)

let open_ exports (pack : Typed_array.arrayBuffer Js.t) =
  let header = Route_pack.read_header (Pack_source.of_array_buffer pack) in
  let ptr, len = copy_in exports pack in
  let handle = call exports "rt_open" [| num ptr; int len |] in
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
      buffer = memory exports;
      out = dummy;
      poly = new%js Typed_array.float32Array 0;
      poly_xy = Bigarray.Array1.create Bigarray.float32 Bigarray.c_layout 0;
      views = 0;
      customized = Array.make (Array.length header.h_profiles + 1) false;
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

(* ---- Cell packs (M8) ---- *)

let chunk_kinds (m : Route_pack.cells_manifest) =
  let k = Array.make (Route_pack.chunk_count m) 0 in
  Array.iteri
    (fun p ch -> k.(ch) <- (if Array.memq p m.c_group_t_part then 1 else 2))
    m.c_part_chunk;
  Array.iter (fun ch -> if ch >= 0 then k.(ch) <- 3) m.c_defaults_chunk;
  k

(* The hash64 of every chunk (section chunk_hash, low word first), as store keys. *)
let chunk_keys (src : Map_format.Container.source) n =
  let c =
    Map_format.Container.read ~magic:Route_pack.cells_magic
      ~version:Route_pack.cells_version src
  in
  let h = Map_format.Container.u32s c "chunk_hash" in
  if Bigarray.Array1.dim h <> 2 * n then
    raise (Map_format.Container.Format_error "chunk_hash: wrong size");
  Array.init n (fun i -> Store.routing_key ~lo:h.{2 * i} ~hi:h.{(2 * i) + 1})

let open_cells ?store exports (manifest : Typed_array.arrayBuffer Js.t)
    ~chunks_url =
  let src = Pack_source.of_array_buffer manifest in
  let m = Route_pack.read_cells_manifest src in
  let keys =
    match store with
    | Some _ -> chunk_keys src (Route_pack.chunk_count m)
    | None -> [||]
  in
  let header : Route_pack.header =
    {
      h_frame = m.c_frame;
      h_profiles = m.c_profiles;
      h_groups = m.c_metric_group;
      h_bytes = m.c_bytes;
      h_arcs = 0;
      h_edges = m.c_edges;
      h_shape_points = 0;
      h_segments = 0;
    }
  in
  let ptr, len = copy_in exports manifest in
  let handle = call exports "rt_cells_open" [| num ptr; int len |] in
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
            chunks_url;
            loaded = Array.make (Route_pack.chunk_count m) false;
            kind = chunk_kinds m;
            pending = Int_tbl.create 16;
            fetched = float len;
            fetches = 0;
            cell_ms = nan;
            t_ms = nan;
            custom_cells = 0;
            hybrid = false;
            store;
            keys;
            store_hits = 0;
            store_bytes = 0.;
          };
      handle;
      closed = false;
      buffer = memory exports;
      out = Bigarray.Array1.create Bigarray.float64 Bigarray.c_layout 0;
      poly = new%js Typed_array.float32Array 0;
      poly_xy = Bigarray.Array1.create Bigarray.float32 Bigarray.c_layout 0;
      views = 0;
      customized = Array.make (Array.length m.c_profiles + 1) false;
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

(* A load may grow the memory: views again (the polyline arena moves only in rt_route,
   ABI 3). *)
let load_chunk t chunk (buf : Typed_array.arrayBuffer Js.t) =
  let c = cells_exn t in
  let ptr, len = copy_in t.exports buf in
  let s =
    int_of_float
      (call t.exports "rt_cells_load"
         [| num t.handle; int chunk; num ptr; int len |])
  in
  make_views t;
  if s <> 0 then
    failwith (Printf.sprintf "routing: chunk %d rejected (%d)" chunk s);
  c.loaded.(chunk) <- true;
  Array.fill t.customized 0 (Array.length t.customized) false

let is_loaded t chunk =
  match t.cells with Some c -> c.loaded.(chunk) | None -> true

let part_loaded t p =
  match t.cells with
  | Some c -> c.loaded.(c.manifest.c_part_chunk.(p))
  | None -> true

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

(* [offset] is a float: the chunks file may pass 2 GiB, and ints are 32 bits here (France's
   offsets wrapped around, and the Range header became invalid: the whole 4.4 GB file was
   requested). *)
let fetch_range url (offset, len) =
  if len <= 0 then Promise.resolve (new%js Typed_array.arrayBuffer 0)
  else
    let init : Fetch.requestInit Js.t = Js.Unsafe.obj [||] in
    init##.headers :=
      Fetch.headers_of_list
        [
          ( "Range",
            Printf.sprintf "bytes=%.0f-%.0f" offset (offset +. float (len - 1))
          );
        ];
    Fetch.fetch_with_init (Js.string url) init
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
                   b##.byteLength offset (offset +. float len))
        else if b##.byteLength < len then
          reject_msg
            (Printf.sprintf "%s: truncated range (%d bytes, expected %d)" url
               b##.byteLength len)
        else Promise.resolve b)

(* Chunks closer than this in the file share a request (the bytes between them are
   fetched and dropped). Measured on Luxembourg (cch cell-fetch --gap): from 0 to 64 KiB,
   requests and bytes barely move, the related chunks being adjacent already. *)
let gap = 16384
let max_run = 4 * 1024 * 1024

(* Runs of chunks (sorted by offset) at most [gap] bytes apart and within [max_run]
   bytes total: one request each. *)
let runs m chunks =
  let range = Route_pack.chunk_range m in
  List.fold_left
    (fun acc ch ->
      let o, len = range ch in
      match acc with
      | (a, b, l) :: rest
        when o -. (fst (range b) +. float (snd (range b))) <=. float gap
             && o +. float len -. fst (range a) <=. float max_run ->
          (a, ch, ch :: l) :: rest
      | _ -> (ch, ch, [ ch ]) :: acc)
    []
    (List.sort
       (fun a b -> Float.compare (fst (range a)) (fst (range b)))
       chunks)
  |> List.rev_map (fun (a, b, l) -> (a, b, List.rev l))

(* Fetches and loads chunks, from the offline store when it has them (a chunk the
   runtime then refuses is removed from the store and fetched from the network), else by
   range: through the store's worker, which checks each chunk's hash before keeping it,
   or directly without a store. *)
let rec fetch_chunks t chunks =
  let c = cells_exn t in
  let chunks = List.sort_uniq compare chunks in
  let todo =
    List.filter
      (fun ch -> not (c.loaded.(ch) || Int_tbl.mem c.pending ch))
      chunks
  in
  let waits =
    List.filter_map (fun ch -> Int_tbl.find_opt c.pending ch) chunks
  in
  if List.is_empty todo then Promise.all waits |> Promise.map ignore
  else begin
    let range = Route_pack.chunk_range c.manifest in
    let fetch (a, b, l) =
      let o = fst (range a) in
      let e = fst (range b) +. float (snd (range b)) in
      match c.store with
      | None ->
          fetch_range c.chunks_url (o, int_of_float (e -. o))
          |> Promise.then_ (fun (buf : Typed_array.arrayBuffer Js.t) ->
              c.fetched <- c.fetched +. float buf##.byteLength;
              c.fetches <- c.fetches + 1;
              let rec slice_all acc = function
                | [] -> Promise.resolve (List.rev acc)
                | ch :: rest -> (
                    let off, len = range ch in
                    match slice_checked buf ~offset:(off -. o) ~len with
                    | Some s -> slice_all ((ch, s, false) :: acc) rest
                    | None ->
                        reject_msg
                          (Printf.sprintf
                             "routing: chunk %d range out of bounds (%d bytes)"
                             ch buf##.byteLength))
              in
              slice_all [] l)
      | Some s ->
          let items =
            List.map (fun ch -> (c.keys.(ch), fst (range ch), snd (range ch))) l
          in
          fst (Store.fetch s ~url:c.chunks_url ~first:o ~last:(e -. 1.) items)
          |> Promise.then_ (fun (r : Store.fetched) ->
              c.fetched <- c.fetched +. float r.bytes;
              c.fetches <- c.fetches + 1;
              let rec collect acc l_ch l_buf =
                match (l_ch, l_buf) with
                | [], [] -> Promise.resolve (List.rev acc)
                | ch :: rest_ch, (_, Some buf) :: rest_buf ->
                    collect ((ch, buf, false) :: acc) rest_ch rest_buf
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
    (* From the store first (a miss, evicted meanwhile, goes to the network). *)
    let stored, net =
      match c.store with
      | Some s -> List.partition (fun ch -> Store.has s c.keys.(ch)) todo
      | None -> ([], todo)
    in
    let from_store =
      match c.store with
      | None -> Promise.resolve []
      | Some s ->
          Promise.all
            (List.map
               (fun ch ->
                 Store.get s c.keys.(ch) ~length:(snd (range ch))
                 |> Promise.map (fun b -> (ch, b)))
               stored)
    in
    (* Load in dependency order (geometry -> T -> cells -> defaults). If a stored chunk
       fails to load, remove it from the store, defer any higher-kind chunks that may
       depend on it, refetch the bad chunk(s) from the network, then load the deferred
       chunks. *)
    let rec load_sorted sorted =
      let retry = ref [] in
      let deferred = ref [] in
      let failed_kind = ref max_int in
      let error = ref None in
      List.iter
        (fun ((ch, buf, from_store) as item) ->
          if Option.is_some !error then ()
          else if c.kind.(ch) > !failed_kind then deferred := item :: !deferred
          else begin
            Int_tbl.remove c.pending ch;
            if not c.loaded.(ch) then
              if not from_store then begin
                match load_chunk t ch buf with
                | () -> ()
                | exception Failure msg -> error := Some msg
              end
              else
                match load_chunk t ch buf with
                | () ->
                    c.store_hits <- c.store_hits + 1;
                    c.store_bytes <- c.store_bytes +. float buf##.byteLength
                | exception Failure msg ->
                    Console.console##warn
                      (Js.string
                         (Printf.sprintf
                            "routing: stored %s, fetching it again" msg));
                    Option.iter
                      (fun s -> Store.remove s [ c.keys.(ch) ])
                      c.store;
                    if c.kind.(ch) < !failed_kind then
                      failed_kind := c.kind.(ch);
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
    in
    let p =
      from_store
      |> Promise.then_ (fun hits ->
          let found =
            List.filter_map
              (fun (ch, b) -> Option.map (fun b -> (ch, b, true)) b)
              hits
          in
          let missed =
            List.filter_map
              (fun (ch, b) -> if Option.is_none b then Some ch else None)
              hits
          in
          Promise.all
            (List.map fetch
               (runs c.manifest (List.sort compare (net @ missed))))
          |> Promise.map (fun l -> found @ List.concat l))
      |> Promise.then_ (fun l -> Promise.all waits |> Promise.map (fun _ -> l))
      |> Promise.then_ (fun bufs ->
          load_sorted
            (List.sort
               (fun (a, _, _) (b, _, _) ->
                 let d = compare c.kind.(a) c.kind.(b) in
                 if d <> 0 then d else compare a b)
               bufs))
    in
    List.iter (fun ch -> Int_tbl.replace c.pending ch p) todo;
    (* A failure (offline, a refused chunk) must not leave the chunks pending forever. *)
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

(* The chunks part [p] needs: its group's T (for a cell) and their geometry. *)
let part_needs m p =
  let g =
    let rec find g =
      if g + 1 < m.Route_pack.c_groups && m.c_group_t_part.(g + 1) <= p then
        find (g + 1)
      else g
    in
    find 0
  in
  let t = Route_pack.t_part m g in
  (if t <> p then Route_pack.part_chunks m t else [])
  @ Route_pack.part_chunks m p

let fetch_part t p =
  let c = cells_exn t in
  fetch_chunks t (part_needs c.manifest p)

let fetch_group t g = fetch_part t (Route_pack.t_part (cells_exn t).manifest g)

let fetch_cells t cells =
  let c = cells_exn t in
  fetch_chunks t
    (List.concat_map
       (fun cell ->
         part_needs c.manifest (Route_pack.cell_part c.manifest cell))
       cells)

let fetch_defaults t k =
  let c = cells_exn t in
  match Route_pack.defaults_chunk c.manifest k with
  | None -> Promise.resolve ()
  | Some d ->
      fetch_chunks t
        (part_needs c.manifest
           (Route_pack.t_part c.manifest c.manifest.c_metric_group.(k))
        @ [ d ])

let need_cell t = int_of_float t.out.{out_need_cell}

let need_cells t =
  let n = int_of_float t.out.{out_need_count} in
  if n = 0 then [ need_cell t ]
  else begin
    let ptr =
      int_of_float (call t.exports "rt_cells_needed" [| num t.handle |])
    in
    check_views t;
    let a = new%js Typed_array.uint32Array_inBuffer (memory t.exports) ptr n in
    List.init n (fun i ->
        int_of_float (Js.float_of_number (Typed_array.unsafe_get a i)))
  end

let set_hybrid t on =
  let c = cells_exn t in
  let s =
    int_of_float
      (call t.exports "rt_cells_hybrid"
         [| num t.handle; int (if on then 1 else 0) |])
  in
  check_views t;
  if s = 0 then begin
    c.hybrid <- on;
    Array.fill t.customized 0 (Array.length t.customized) false
  end;
  s = 0

let header t = t.header
let metric_count t = Array.length t.customized
let polyline_capacity t = int_of_float t.out.{out_poly_capacity}
let runtime_bytes t = int_of_float t.out.{out_bytes}
let memory_bytes t = (memory t.exports)##.byteLength
let views_made t = t.views

let is_customized t k =
  k >= 0 && k < Array.length t.customized && t.customized.(k)

let status t name args =
  let s = int_of_float (call t.exports name args) in
  check_views t;
  s

let customize t k =
  (match t.cells with
  | None ->
      let s = status t "rt_customize" [| num t.handle; int k |] in
      if s <> 0 then
        failwith
          (Printf.sprintf "routing: customisation of metric %d failed (%d)" k s)
  | Some c ->
      let step i =
        let t0 = now () in
        let s =
          status t "rt_cells_customize" [| num t.handle; int k; int i |]
        in
        if s <> 0 then
          failwith
            (Printf.sprintf
               "routing: customisation of metric %d failed (%d, step %d)" k s i);
        now () -. t0
      in
      c.cell_ms <- step 1;
      c.custom_cells <- int_of_float t.out.{out_custom_cells};
      c.t_ms <- step 2);
  t.customized.(k) <- true

let snap t ~slot ~metric ~x ~y ~max_dist =
  status t "rt_snap"
    [| num t.handle; int slot; int metric; num x; num y; num max_dist |]

let route ?(cost_only = false) t ~metric =
  status t "rt_route"
    [| num t.handle; int metric; int (if cost_only then 1 else 0) |]

let record t i = t.out.{i}
let cost t = t.out.{out_cost}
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
    t.out <- Bigarray.Array1.create Bigarray.float64 Bigarray.c_layout 0
  end

let replace_ext url ext =
  let cut =
    match (String.index_opt url '?', String.index_opt url '#') with
    | Some q, Some h -> Some (min q h)
    | Some q, None -> Some q
    | None, Some h -> Some h
    | None, None -> None
  in
  match cut with
  | None -> Filename.remove_extension url ^ ext
  | Some i ->
      let base = String.sub url 0 i in
      let suffix = String.sub url i (String.length url - i) in
      Filename.remove_extension base ^ ext ^ suffix

let open_any ?store exports (buf : Typed_array.arrayBuffer Js.t) ~url ~hybrid =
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
  else begin
    let t =
      open_cells ?store exports buf ~chunks_url:(replace_ext url ".rchunks")
    in
    if hybrid && not (set_hybrid t true) then begin
      close t;
      reject_msg "routing: this cell pack has no hybrid defaults"
    end
    else Promise.resolve t
  end
