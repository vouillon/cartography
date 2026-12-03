open Js_of_ocaml
module Route_pack = Map_format.Route_pack

type exports = Js.Unsafe.any

(* Indices of the result record: mirrors of routing-rs/cch/src/ffi.rs. *)
let abi_version = 2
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

type float64s = (float, Bigarray.float64_elt, Bigarray.c_layout) Bigarray.Array1.t

type cells = {
  manifest : Route_pack.cells_manifest;
  chunks_url : string;
  loaded : bool array;  (** Per chunk. *)
  kind : int array;  (** Per chunk, its loading rank: 0 geometry, 1 a T, 2 a cell, 3 defaults. *)
  pending : (int, unit Promise.t) Hashtbl.t;
  mutable fetched : float;  (** Bytes fetched (manifest included). *)
  mutable fetches : int;  (** HTTP requests. *)
  mutable cell_ms : float;  (** Last customisation: the cells' step. *)
  mutable t_ms : float;  (** ... and T's. *)
  mutable custom_cells : int;
  mutable hybrid : bool;
}

type t = {
  exports : exports;
  header : Route_pack.header;
  cells : cells option;
  handle : float;  (** A pointer into the module's memory (a JS number). *)
  mutable buffer : Typed_array.arrayBuffer Js.t;  (** The memory the views are on. *)
  mutable out : float64s;
  mutable poly : Typed_array.float32Array Js.t;
  mutable poly_xy : (float, Bigarray.float32_elt, Bigarray.c_layout) Bigarray.Array1.t;
  mutable views : int;
  customized : bool array;
}

let num x = Js.Unsafe.inject (Js.number_of_float x)
let int i = num (float_of_int i)

let call (e : exports) name args : float =
  Js.float_of_number (Js.Unsafe.meth_call e name args : Js.number Js.t)

let memory (e : exports) : Typed_array.arrayBuffer Js.t = Js.Unsafe.get (Js.Unsafe.get e "memory") "buffer"

let instantiate (bytes : Typed_array.arrayBuffer Js.t) : exports Promise.t =
  let wasm = Js.Unsafe.get Js.Unsafe.global "WebAssembly" in
  Promise.of_any (Js.Unsafe.meth_call wasm "instantiate" [| Js.Unsafe.inject bytes; Js.Unsafe.inject (Js.Unsafe.obj [||]) |])
  |> Promise.map (fun r -> Js.Unsafe.get (Js.Unsafe.get r "instance") "exports")

(* The views, after rt_open, and again only if the memory was replaced. *)
let make_views t =
  let buf = memory t.exports in
  let out_ptr = int_of_float (call t.exports "rt_out" [| num t.handle |]) in
  let poly_ptr = int_of_float (call t.exports "rt_polyline" [| num t.handle |]) in
  let out = new%js Typed_array.float64Array_inBuffer buf out_ptr out_len in
  t.buffer <- buf;
  t.out <- Bigarray.array1_of_genarray (Typed_array.to_genarray out);
  t.poly <- new%js Typed_array.float32Array_inBuffer buf poly_ptr (2 * int_of_float t.out.{out_poly_capacity});
  t.poly_xy <- Bigarray.array1_of_genarray (Typed_array.to_genarray t.poly);
  t.views <- t.views + 1

let check_views t = if not (Js.strict_equals (memory t.exports) t.buffer) then make_views t

let now () = Js.to_float (Performance.performance##now)

(* Copies a buffer into the module (rt_alloc may grow the memory). *)
let copy_in exports (buf : Typed_array.arrayBuffer Js.t) =
  let len = buf##.byteLength in
  let ptr = call exports "rt_alloc" [| int len |] in
  if ptr = 0. then failwith "routing: rt_alloc failed";
  let dst = new%js Typed_array.uint8Array_inBuffer (memory exports) (int_of_float ptr) len in
  dst##set_fromTypedArray (new%js Typed_array.uint8Array_fromBuffer buf) 0;
  (ptr, len)

let open_ exports (pack : Typed_array.arrayBuffer Js.t) =
  let header = Route_pack.read_header (Pack_source.of_array_buffer pack) in
  let len = pack##.byteLength in
  let ptr = call exports "rt_alloc" [| int len |] in
  if ptr = 0. then failwith "routing: rt_alloc failed";
  (* rt_alloc may have grown the memory: take its buffer now. *)
  let dst = new%js Typed_array.uint8Array_inBuffer (memory exports) (int_of_float ptr) len in
  dst##set_fromTypedArray (new%js Typed_array.uint8Array_fromBuffer pack) 0;
  let handle = call exports "rt_open" [| num ptr; int len |] in
  if handle = 0. then
    failwith (Printf.sprintf "routing: rt_open rejected the pack (error %.0f)" (call exports "rt_error" [||]));
  let dummy = Bigarray.Array1.create Bigarray.float64 Bigarray.c_layout 0 in
  let t =
    {
      exports;
      header;
      cells = None;
      handle;
      buffer = memory exports;
      out = dummy;
      poly = new%js Typed_array.float32Array 0;
      poly_xy = Bigarray.Array1.create Bigarray.float32 Bigarray.c_layout 0;
      views = 0;
      customized = Array.make (Array.length header.h_profiles + 1) false;
    }
  in
  make_views t;
  if int_of_float t.out.{out_version} <> abi_version then
    failwith (Printf.sprintf "routing: runtime interface version %.0f, expected %d" t.out.{out_version} abi_version);
  t

(* ---- Cell packs (M8) ---- *)

let chunk_kinds (m : Route_pack.cells_manifest) =
  let k = Array.make (Route_pack.chunk_count m) 0 in
  Array.iteri (fun p ch -> k.(ch) <- (if Array.mem p m.c_group_t_part then 1 else 2)) m.c_part_chunk;
  Array.iter (fun ch -> if ch >= 0 then k.(ch) <- 3) m.c_defaults_chunk;
  k

let open_cells exports (manifest : Typed_array.arrayBuffer Js.t) ~chunks_url =
  let m = Route_pack.read_cells_manifest (Pack_source.of_array_buffer manifest) in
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
  if handle = 0. then
    failwith (Printf.sprintf "routing: rt_cells_open rejected the manifest (error %.0f)" (call exports "rt_error" [||]));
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
            pending = Hashtbl.create 16;
            fetched = float len;
            fetches = 0;
            cell_ms = nan;
            t_ms = nan;
            custom_cells = 0;
            hybrid = false;
          };
      handle;
      buffer = memory exports;
      out = Bigarray.Array1.create Bigarray.float64 Bigarray.c_layout 0;
      poly = new%js Typed_array.float32Array 0;
      poly_xy = Bigarray.Array1.create Bigarray.float32 Bigarray.c_layout 0;
      views = 0;
      customized = Array.make (Array.length m.c_profiles + 1) false;
    }
  in
  make_views t;
  if int_of_float t.out.{out_version} <> abi_version then
    failwith (Printf.sprintf "routing: runtime interface version %.0f, expected %d" t.out.{out_version} abi_version);
  t

let cells t = t.cells
let cells_exn t = match t.cells with Some c -> c | None -> invalid_arg "Routing: not a cell pack"

(* A load moves the polyline arena (and may grow the memory): views again. *)
let load_chunk t chunk (buf : Typed_array.arrayBuffer Js.t) =
  let c = cells_exn t in
  let ptr, len = copy_in t.exports buf in
  let s = int_of_float (call t.exports "rt_cells_load" [| num t.handle; int chunk; num ptr; int len |]) in
  make_views t;
  if s <> 0 then failwith (Printf.sprintf "routing: chunk %d rejected (%d)" chunk s);
  c.loaded.(chunk) <- true;
  Array.fill t.customized 0 (Array.length t.customized) false

let is_loaded t chunk = match t.cells with Some c -> c.loaded.(chunk) | None -> true

let part_loaded t p =
  match t.cells with Some c -> c.loaded.(c.manifest.c_part_chunk.(p)) | None -> true

let group_of_metric t k = match t.cells with Some c -> c.manifest.c_metric_group.(k) | None -> 0

let fetch_range url (offset, len) =
  let init : Fetch.requestInit Js.t = Js.Unsafe.obj [||] in
  init##.headers := Fetch.headers_of_list [ ("Range", Printf.sprintf "bytes=%d-%d" offset (offset + len - 1)) ];
  Fetch.fetch_with_init (Js.string url) init
  |> Promise.then_ (fun (resp : Fetch.response Js.t) ->
      let status = resp##.status in
      if status <> 206 && status <> 200 then
        Promise.reject (Promise.error_of_exn (Failure (Printf.sprintf "%s: HTTP %d" url status)))
      else Promise.map (fun b -> (b, status = 200)) resp##arrayBuffer)
  |> Promise.map (fun ((b : Typed_array.arrayBuffer Js.t), whole) -> if whole then b##slice offset (offset + len) else b)

(* Chunks closer than this in the file share a request (the bytes between them are
   fetched and dropped). Measured on Luxembourg (cch cell-fetch --gap): from 0 to 64 KiB,
   requests and bytes barely move, the related chunks being adjacent already. *)
let gap = 16384

(* Runs of chunks (sorted by offset) at most [gap] bytes apart: one request each. *)
let runs m chunks =
  let range = Route_pack.chunk_range m in
  List.fold_left
    (fun acc ch ->
      let o, _ = range ch in
      match acc with
      | (a, b, l) :: rest when o - (fst (range b) + snd (range b)) <= gap -> (a, ch, ch :: l) :: rest
      | _ -> (ch, ch, [ ch ]) :: acc)
    []
    (List.sort (fun a b -> compare (fst (range a)) (fst (range b))) chunks)
  |> List.rev_map (fun (a, b, l) -> (a, b, List.rev l))

let fetch_chunks t chunks =
  let c = cells_exn t in
  let chunks = List.sort_uniq compare chunks in
  let todo = List.filter (fun ch -> not (c.loaded.(ch) || Hashtbl.mem c.pending ch)) chunks in
  let waits = List.filter_map (fun ch -> Hashtbl.find_opt c.pending ch) chunks in
  if todo = [] then Promise.all waits |> Promise.map ignore
  else begin
    let range = Route_pack.chunk_range c.manifest in
    let fetch (a, b, l) =
      let o = fst (range a) in
      let e = fst (range b) + snd (range b) in
      fetch_range c.chunks_url (o, e - o)
      |> Promise.map (fun (buf : Typed_array.arrayBuffer Js.t) ->
          c.fetched <- c.fetched +. float buf##.byteLength;
          c.fetches <- c.fetches + 1;
          List.map
            (fun ch ->
              let off, len = range ch in
              (ch, buf##slice (off - o) (off - o + len)))
            l)
    in
    (* Loaded after the pending chunks they may need, geometry first, then T, the
       cells, the defaults (a part after its geometry, a cell after its T). *)
    let p =
      Promise.all (List.map fetch (runs c.manifest todo))
      |> Promise.then_ (fun l -> Promise.all waits |> Promise.map (fun _ -> List.concat l))
      |> Promise.map (fun bufs ->
          List.iter
            (fun (ch, buf) ->
              Hashtbl.remove c.pending ch;
              if not c.loaded.(ch) then load_chunk t ch buf)
            (List.sort (fun (a, _) (b, _) -> compare (c.kind.(a), a) (c.kind.(b), b)) bufs))
    in
    List.iter (fun ch -> Hashtbl.replace c.pending ch p) todo;
    p
  end

(* The chunks part [p] needs: its group's T (for a cell) and their geometry. *)
let part_needs m p =
  let g =
    let rec find g = if g + 1 < m.Route_pack.c_groups && m.c_group_t_part.(g + 1) <= p then find (g + 1) else g in
    find 0
  in
  let t = Route_pack.t_part m g in
  (if t <> p then Route_pack.part_chunks m t else []) @ Route_pack.part_chunks m p

let fetch_part t p =
  let c = cells_exn t in
  fetch_chunks t (part_needs c.manifest p)

let fetch_group t g = fetch_part t (Route_pack.t_part (cells_exn t).manifest g)

let fetch_cells t cells =
  let c = cells_exn t in
  fetch_chunks t (List.concat_map (fun cell -> part_needs c.manifest (Route_pack.cell_part c.manifest cell)) cells)

let fetch_defaults t k =
  let c = cells_exn t in
  match Route_pack.defaults_chunk c.manifest k with
  | None -> Promise.resolve ()
  | Some d -> fetch_chunks t (part_needs c.manifest (Route_pack.t_part c.manifest c.manifest.c_metric_group.(k)) @ [ d ])

let need_cell t = int_of_float t.out.{out_need_cell}

let need_cells t =
  let n = int_of_float t.out.{out_need_count} in
  if n = 0 then [ need_cell t ]
  else begin
    let ptr = int_of_float (call t.exports "rt_cells_needed" [| num t.handle |]) in
    check_views t;
    let a = new%js Typed_array.uint32Array_inBuffer (memory t.exports) ptr n in
    List.init n (fun i -> int_of_float (Js.float_of_number (Typed_array.unsafe_get a i)))
  end

let set_hybrid t on =
  let c = cells_exn t in
  let s = int_of_float (call t.exports "rt_cells_hybrid" [| num t.handle; int (if on then 1 else 0) |]) in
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
let is_customized t k = k >= 0 && k < Array.length t.customized && t.customized.(k)

let status t name args =
  let s = int_of_float (call t.exports name args) in
  check_views t;
  s

let customize t k =
  (match t.cells with
  | None ->
      let s = status t "rt_customize" [| num t.handle; int k |] in
      if s <> 0 then failwith (Printf.sprintf "routing: customisation of metric %d failed (%d)" k s)
  | Some c ->
      let step i =
        let t0 = now () in
        let s = status t "rt_cells_customize" [| num t.handle; int k; int i |] in
        if s <> 0 then failwith (Printf.sprintf "routing: customisation of metric %d failed (%d, step %d)" k s i);
        now () -. t0
      in
      c.cell_ms <- step 1;
      c.custom_cells <- int_of_float t.out.{out_custom_cells};
      c.t_ms <- step 2);
  t.customized.(k) <- true

let snap t ~slot ~metric ~x ~y ~max_dist =
  status t "rt_snap" [| num t.handle; int slot; int metric; num x; num y; num max_dist |]

let route ?(cost_only = false) t ~metric =
  status t "rt_route" [| num t.handle; int metric; int (if cost_only then 1 else 0) |]
let record t i = t.out.{i}
let cost t = t.out.{out_cost}
let length_dm t = t.out.{out_length_dm}
let points t = int_of_float t.out.{out_points}
let path_arcs t = int_of_float t.out.{out_path_arcs}
let kind t = int_of_float t.out.{out_kind}
let queries t = int_of_float t.out.{out_queries}

type snapped = { found : bool; qx : float; qy : float; edge : int; seg : int; x : float; y : float; dist : float }

let snapped t slot =
  let r i = t.out.{out_snap + (snap_len * slot) + i} in
  {
    found = r 0 = 1.;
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
  ignore (call t.exports "rt_close" [| num t.handle |]);
  t.out <- Bigarray.Array1.create Bigarray.float64 Bigarray.c_layout 0

let open_any exports (buf : Typed_array.arrayBuffer Js.t) ~url ~hybrid =
  let magic = Js.to_string (Js.Unsafe.fun_call (Js.Unsafe.pure_js_expr "(b => String.fromCharCode(...new Uint8Array(b, 0, Math.min(8, b.byteLength))))") [| Js.Unsafe.inject buf |]) in
  if magic <> Route_pack.cells_magic then Promise.resolve (open_ exports buf)
  else begin
    let t = open_cells exports buf ~chunks_url:(Filename.remove_extension url ^ ".rchunks") in
    if hybrid && not (set_hybrid t true) then failwith "routing: this cell pack has no hybrid defaults";
    Promise.resolve t
  end
