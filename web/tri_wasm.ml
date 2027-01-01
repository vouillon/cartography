open Js_of_ocaml

type t = {
  exports : Js.Unsafe.any;
  mutable in_bytes : int;
  mutable max_points : int;
  mutable max_indices : int;
  mutable max_features : int;
  mutable masks_owner : int;
}

type module_ = Js.Unsafe.any
type smoothing = { smooth_tier : int; smooth_classes : int array }

let abi_version = 5
let need_reserve = -12
let num i = Js.Unsafe.inject (Js.number_of_float (float_of_int i))

let call (e : Js.Unsafe.any) name args : int =
  int_of_float
    (Js.float_of_number (Js.Unsafe.meth_call e name args : Js.number Js.t))

let call_f64 (e : Js.Unsafe.any) name args : float =
  Js.float_of_number (Js.Unsafe.meth_call e name args : Js.number Js.t)

let memory e : Typed_array.arrayBuffer Js.t =
  Js.Unsafe.get (Js.Unsafe.get e "memory") "buffer"

let make_instance (instance : Js.Unsafe.any) =
  let exports = Js.Unsafe.get instance "exports" in
  let v = call exports "td_version" [||] in
  if v <> abi_version then
    failwith
      (Printf.sprintf "tricodec.wasm: interface version %d, expected %d" v
         abi_version);
  {
    exports;
    in_bytes = 0;
    max_points = 0;
    max_indices = 0;
    max_features = 0;
    masks_owner = -1;
  }

let compile (bytes : Typed_array.arrayBuffer Js.t) : module_ Promise.t =
  let wasm = Js.Unsafe.get Js.Unsafe.global "WebAssembly" in
  Promise.of_any
    (Js.Unsafe.meth_call wasm "compile" [| Js.Unsafe.inject bytes |])

let instantiate_module (m : module_) =
  let wasm = Js.Unsafe.get Js.Unsafe.global "WebAssembly" in
  Promise.of_any
    (Js.Unsafe.meth_call wasm "instantiate"
       [| m; Js.Unsafe.inject (Js.Unsafe.obj [||]) |])
  |> Promise.map make_instance

let instantiate (bytes : Typed_array.arrayBuffer Js.t) =
  let wasm = Js.Unsafe.get Js.Unsafe.global "WebAssembly" in
  Promise.of_any
    (Js.Unsafe.meth_call wasm "instantiate"
       [| Js.Unsafe.inject bytes; Js.Unsafe.inject (Js.Unsafe.obj [||]) |])
  |> Promise.map (fun r -> make_instance (Js.Unsafe.get r "instance"))

let load bytes =
  compile bytes
  |> Promise.then_ (fun m ->
      instantiate_module m |> Promise.map (fun t -> (t, m)))

let set_masks t ~owner ~buckets ~dashed ~has_offset ~smoothing =
  if t.masks_owner <> owner then begin
    let e = t.exports in
    ignore (Js.Unsafe.meth_call e "td_clear_masks" [||] : Js.Unsafe.any);
    let n = Array.length dashed in
    for key = 0 to n - 1 do
      if dashed.(key) then
        ignore
          (Js.Unsafe.meth_call e "td_set_dashed"
             [| num (key / buckets); num (key mod buckets) |]
            : Js.Unsafe.any)
    done;
    let m = Array.length has_offset in
    for key = 0 to m - 1 do
      if has_offset.(key) then
        ignore
          (Js.Unsafe.meth_call e "td_set_offset"
             [| num (key / buckets); num (key mod buckets) |]
            : Js.Unsafe.any)
    done;
    Option.iter
      (fun s ->
        Array.iter
          (fun cls ->
            ignore
              (Js.Unsafe.meth_call e "td_set_smooth"
                 [| num s.smooth_tier; num cls |]
                : Js.Unsafe.any))
          s.smooth_classes;
        (* A shared decoder may already have reserved unsmoothed buffers.
           Force the next decode to request room for expanded strokes. *)
        t.max_points <- 0)
      smoothing;
    t.masks_owner <- owner
  end

(* [n > k * l] without overflow (31-bit ints under wasm_of_ocaml). *)
let over n k l = l < max_int / k && n > k * l

let ensure_reserved t ~len ~points ~features ~indices =
  let e = t.exports in
  if
    len > t.in_bytes || points > t.max_points || indices > t.max_indices
    || features > t.max_features
  then begin
    (* Reserve with 1.5x headroom on grown dimensions so repeated reallocations
       during warmup are rare, keeping in_bytes large enough for td_reserve's
       plausibility ratios (8 points, 4 features, 12 indices per byte). *)
    let grow cur need =
      if need <= cur then cur else max need (cur + (cur / 2))
    in
    let max_points = grow t.max_points points
    and max_indices = grow t.max_indices indices
    and max_features = grow t.max_features features in
    let min_in =
      max
        ((max_points + 7) / 8)
        (max ((max_features + 3) / 4) ((max_indices + 11) / 12))
    in
    let in_bytes = max min_in (grow t.in_bytes len) in
    if
      call e "td_reserve"
        [| num in_bytes; num max_points; num max_indices; num max_features |]
      <> 1
    then
      raise
        (Map_format.Container.Format_error "tricodec.wasm: td_reserve failed");
    t.in_bytes <- in_bytes;
    t.max_points <- max_points;
    t.max_indices <- max_indices;
    t.max_features <- max_features
  end

let copy_input t (buf : Typed_array.arrayBuffer Js.t) ~pos ~len =
  if pos < 0 || len < 0 || pos + len > buf##.byteLength then
    raise
      (Map_format.Container.Format_error
         (Printf.sprintf "tricodec.wasm: slice %d+%d out of %d bytes" pos len
            buf##.byteLength));
  let e = t.exports in
  let mem = memory e in
  let input = call e "td_input" [||] in
  let dst = new%js Typed_array.uint8Array_inBuffer mem input len in
  dst##set_fromTypedArray (new%js Typed_array.uint8Array_inBuffer buf pos len) 0

let index_view t mem n : Typed_array.arrayBufferView Js.t * bool =
  let e = t.exports in
  let out = call e "td_indices" [||] in
  if call e "td_index_bytes" [||] = 4 then
    ( (new%js Typed_array.uint32Array_inBuffer mem out n
        :> Typed_array.arrayBufferView Js.t),
      true )
  else
    ( (new%js Typed_array.uint16Array_inBuffer mem out n
        :> Typed_array.arrayBufferView Js.t),
      false )

let decode t buf ~pos ~len ~points ~features ~indices =
  if
    points < 0 || features < 0 || indices < 0 || over points 8 len
    || over features 4 len || over indices 12 len
  then
    raise
      (Map_format.Container.Format_error
         (Printf.sprintf
            "tricodec.wasm: %d points, %d features and %d indices for a chunk \
             of %d bytes"
            points features indices len));
  ensure_reserved t ~len ~points ~features ~indices;
  copy_input t buf ~pos ~len;
  let e = t.exports in
  let n = call e "td_decode" [| num len |] in
  if n < 0 then
    raise
      (Map_format.Container.Format_error
         (Printf.sprintf "tricodec.wasm: decoding error %d" n));
  index_view t (memory e) n

let smooth_line t (src : Typed_array.float32Array Js.t) ~points =
  if points < 2 || points > max_int / 8 || points > src##.length / 2 then None
  else
    try
      (* The decoder is shared with synchronous uploads. Both consume their
         views immediately, before the next call can grow or reuse memory. *)
      ensure_reserved t ~len:(8 * points) ~points ~features:0 ~indices:0;
      let e = t.exports in
      let view name n =
        new%js Typed_array.float32Array_inBuffer
          (memory e) (call e name [||]) (2 * n)
      in
      let input = view "td_input" points in
      input##set_fromTypedArray (src##subarray 0 (2 * points)) 0;
      let n = call e "td_smooth_line" [| num points |] in
      if n < points then None
      else Some (view "td_points" n, view "td_distances" n)
    with Map_format.Container.Format_error _ -> None

type decoded = {
  tier : int;
  origin_x : float;
  origin_y : float;
  points : Typed_array.float32Array Js.t;
  point_count : int;
  padded_points : int;
  indices : Typed_array.arrayBufferView Js.t;
  index_count : int;
  wide : bool;
  group_count : int;
  groups : Typed_array.int32Array Js.t;
  source_ranges : Typed_array.int32Array Js.t;
      (* pre-smoothing first, count per group *)
  route_ranges : Typed_array.int32Array Js.t; (* flags, group, first, count *)
  group_boxes : Typed_array.float32Array Js.t;
  group_dist_shifts : Typed_array.int32Array Js.t;
  group_offset_ranges : Typed_array.int32Array Js.t;
  distances : (Typed_array.float32Array Js.t * int * int) option;
  offset_points : (Typed_array.float32Array Js.t * int * int) option;
  offset_slices : Typed_array.int32Array Js.t option;
  tall_rows : (Typed_array.uint8Array Js.t * int) option;
  slope_corners : (Typed_array.uint8Array Js.t * int) option;
  building_bases : (Typed_array.int16Array Js.t * int) option;
}

let pad_row n row_w = if n <= 0 then 0 else (n + row_w - 1) / row_w * row_w

let dist_row_w n =
  let rec go w = if w >= 1024 || w * w >= n then w else go (2 * w) in
  go 1

let decode_v3 t buf ~pos ~len ~points ~features =
  if points < 0 || features < 0 || over points 8 len || over features 4 len then
    raise
      (Map_format.Container.Format_error
         (Printf.sprintf
            "tricodec.wasm: %d points and %d features for a chunk of %d bytes"
            points features len));
  (* Heuristic initial index capacity: triangulations almost always have
     <= 3 * points indices. If a chunk exceeds this, td_decode_v3 returns
     NEED_RESERVE (-12) and we re-reserve without re-copying the input. *)
  let est_indices =
    let cap = if len < max_int / 12 then 12 * len else max_int in
    let tri = if points < max_int / 3 then 3 * points else cap in
    max t.max_indices (min cap tri)
  in
  ensure_reserved t ~len ~points ~features ~indices:est_indices;
  copy_input t buf ~pos ~len;
  let e = t.exports in
  let n =
    let r = call e "td_decode_v3" [| num len; num points; num features |] in
    if r = need_reserve then begin
      let req_p = call e "td_point_count" [||]
      and req_i = call e "td_index_count" [||]
      and req_f = call e "td_feature_count" [||] in
      if over req_p 8 len || over req_f 4 len || over req_i 12 len then
        raise
          (Map_format.Container.Format_error
             (Printf.sprintf
                "tricodec.wasm: implausible required counts %d/%d/%d for %d \
                 bytes"
                req_p req_f req_i len));
      ensure_reserved t ~len ~points:req_p ~features:req_f ~indices:req_i;
      call e "td_decode_v3" [| num len; num points; num features |]
    end
    else r
  in
  if n < 0 then
    raise
      (Map_format.Container.Format_error
         (Printf.sprintf "tricodec.wasm: decoding error %d" n));
  let mem = memory e in
  let np = call e "td_point_count" [||] in
  let padded_points = max 1024 (pad_row np 1024) in
  let gc = call e "td_group_count" [||] in
  let view, wide = index_view t mem n in
  let dist_count = call e "td_dist_count" [||] in
  let distances =
    if dist_count = 0 then None
    else
      let padded = pad_row dist_count (dist_row_w dist_count) in
      Some
        ( new%js Typed_array.float32Array_inBuffer
            mem
            (call e "td_distances" [||])
            (2 * padded),
          dist_count,
          padded )
  in
  let off_count = call e "td_offset_point_count" [||] in
  let offset_points =
    if off_count = 0 then None
    else
      let padded = pad_row off_count (dist_row_w off_count) in
      Some
        ( new%js Typed_array.float32Array_inBuffer
            mem
            (call e "td_offset_points" [||])
            (2 * padded),
          off_count,
          padded )
  in
  let slice_count = call e "td_offset_slice_count" [||] in
  let offset_slices =
    if slice_count = 0 then None
    else
      Some
        (new%js Typed_array.int32Array_inBuffer
           mem
           (call e "td_offset_slices" [||])
           (4 * slice_count))
  in
  {
    tier = call e "td_tier" [||];
    origin_x = call_f64 e "td_origin_x" [||];
    origin_y = call_f64 e "td_origin_y" [||];
    points =
      new%js Typed_array.float32Array_inBuffer
        mem (call e "td_points" [||]) (2 * padded_points);
    point_count = np;
    padded_points;
    indices = view;
    index_count = n;
    wide;
    group_count = gc;
    groups =
      new%js Typed_array.int32Array_inBuffer
        mem (call e "td_groups" [||]) (9 * gc);
    source_ranges =
      new%js Typed_array.int32Array_inBuffer
        mem
        (call e "td_source_ranges" [||])
        (2 * gc);
    route_ranges =
      new%js Typed_array.int32Array_inBuffer
        mem
        (call e "td_route_ranges" [||])
        (4 * call e "td_route_count" [||]);
    group_boxes =
      new%js Typed_array.float32Array_inBuffer
        mem
        (call e "td_group_boxes" [||])
        (4 * gc);
    group_dist_shifts =
      new%js Typed_array.int32Array_inBuffer
        mem
        (call e "td_group_dist_shifts" [||])
        gc;
    group_offset_ranges =
      new%js Typed_array.int32Array_inBuffer
        mem
        (call e "td_group_offset_ranges" [||])
        (2 * gc);
    distances;
    offset_points;
    offset_slices;
    tall_rows = None;
    slope_corners = None;
    building_bases = None;
  }
