open Js_of_ocaml
module Route_pack = Map_format.Route_pack

type exports = Js.Unsafe.any

(* Indices of the result record: mirrors of routing-rs/cch/src/ffi.rs. *)
let abi_version = 1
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

type float64s = (float, Bigarray.float64_elt, Bigarray.c_layout) Bigarray.Array1.t

type cells = {
  manifest : Route_pack.cells_manifest;
  chunks_url : string;
  loaded : bool array;  (** Per part: 0 T, c + 1 cell c. *)
  pending : (int, unit Promise.t) Hashtbl.t;
  mutable fetched : float;  (** Bytes fetched (manifest included). *)
  mutable fetches : int;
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

let open_cells exports (manifest : Typed_array.arrayBuffer Js.t) ~chunks_url =
  let m = Route_pack.read_cells_manifest (Pack_source.of_array_buffer manifest) in
  let header : Route_pack.header =
    {
      h_frame = m.c_frame;
      h_profiles = m.c_profiles;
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
            loaded = Array.make (Array.length m.c_offsets - 1) false;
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
  t

let cells t = t.cells
let cells_exn t = match t.cells with Some c -> c | None -> invalid_arg "Routing: not a cell pack"

(* A load moves the polyline arena (and may grow the memory): views again. *)
let load_part t part (buf : Typed_array.arrayBuffer Js.t) =
  let c = cells_exn t in
  let ptr, len = copy_in t.exports buf in
  let s = int_of_float (call t.exports "rt_cells_load" [| num t.handle; int part; num ptr; int len |]) in
  make_views t;
  if s <> 0 then failwith (Printf.sprintf "routing: chunk %d rejected (%d)" part s);
  c.loaded.(part) <- true;
  Array.fill t.customized 0 (Array.length t.customized) false

let is_loaded t part = match t.cells with Some c -> c.loaded.(part) | None -> true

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

let fetch_part t part =
  let c = cells_exn t in
  if c.loaded.(part) then Promise.resolve ()
  else
    match Hashtbl.find_opt c.pending part with
    | Some p -> p
    | None ->
        let range = Route_pack.chunk_range c.manifest part in
        let p =
          fetch_range c.chunks_url range
          |> Promise.map (fun buf ->
              Hashtbl.remove c.pending part;
              c.fetched <- c.fetched +. float buf##.byteLength;
              c.fetches <- c.fetches + 1;
              if not c.loaded.(part) then load_part t part buf)
        in
        Hashtbl.replace c.pending part p;
        p

let fetch_cells t cells = Promise.all (List.map (fun c -> fetch_part t (c + 1)) cells) |> Promise.map ignore
let need_cell t = int_of_float t.out.{out_need_cell}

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
    fetch_part t 0 |> Promise.map (fun () -> t)
  end
