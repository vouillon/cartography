open Js_of_ocaml

type t = {
  exports : Js.Unsafe.any;
  mutable in_bytes : int;
  mutable max_points : int;
  mutable max_indices : int;
  mutable max_features : int;
}

let abi_version = 3
let num i = Js.Unsafe.inject (Js.number_of_float (float_of_int i))

let call (e : Js.Unsafe.any) name args : int =
  int_of_float
    (Js.float_of_number (Js.Unsafe.meth_call e name args : Js.number Js.t))

let memory e : Typed_array.arrayBuffer Js.t =
  Js.Unsafe.get (Js.Unsafe.get e "memory") "buffer"

let instantiate (bytes : Typed_array.arrayBuffer Js.t) =
  let wasm = Js.Unsafe.get Js.Unsafe.global "WebAssembly" in
  Promise.of_any
    (Js.Unsafe.meth_call wasm "instantiate"
       [| Js.Unsafe.inject bytes; Js.Unsafe.inject (Js.Unsafe.obj [||]) |])
  |> Promise.map (fun r ->
      let exports = Js.Unsafe.get (Js.Unsafe.get r "instance") "exports" in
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
      })

(* [n > k * l] without overflow (31-bit ints under wasm_of_ocaml). *)
let over n k l = l < max_int / k && n > k * l

(* Reserves, copies the chunk to the input arena and decodes it: the number of indices.
   The counts (from the chunk's head and the manifest) are first bounded by what [len]
   bytes can hold, whatever the format (at most 8 points, 4 features and 12 indices per
   byte: [tricodec-rs/src/ffi.rs]), so that a hostile head cannot make the module
   reserve gigabytes; [td_reserve] checks the same. *)
let run t (buf : Typed_array.arrayBuffer Js.t) ~pos ~len ~points ~features
    ~indices =
  let e = t.exports in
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
  if
    len > t.in_bytes || points > t.max_points || indices > t.max_indices
    || features > t.max_features
  then begin
    (* Reserve with 1.5x headroom on grown dimensions so repeated reallocations
       during warmup are rare, keeping in_bytes large enough for td_reserve's
       plausibility ratios (8 points, 4 features, 12 indices per byte). *)
    let grow cur need = if need <= cur then cur else max need (cur + (cur / 2)) in
    let max_points = grow t.max_points points
    and max_indices = grow t.max_indices indices
    and max_features = grow t.max_features features in
    let min_in =
      max ((max_points + 7) / 8)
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
  end;
  let mem = memory e in
  let input = call e "td_input" [||] in
  let dst = new%js Typed_array.uint8Array_inBuffer mem input len in
  dst##set_fromTypedArray (new%js Typed_array.uint8Array_inBuffer buf pos len) 0;
  let n = call e "td_decode" [| num len |] in
  if n < 0 then
    raise
      (Map_format.Container.Format_error
         (Printf.sprintf "tricodec.wasm: decoding error %d" n));
  (mem, n)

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
  let mem, n = run t buf ~pos ~len ~points ~features ~indices in
  index_view t mem n

type decoded = {
  points : Typed_array.float32Array Js.t;
  point_count : int;
  indices : Typed_array.arrayBufferView Js.t;
  index_count : int;
  wide : bool;
}

let decode_v3 t buf ~pos ~len ~points ~features ~indices =
  let mem, n = run t buf ~pos ~len ~points ~features ~indices in
  let np = call t.exports "td_point_count" [||] in
  if np <> points || n <> indices then
    raise
      (Map_format.Container.Format_error
         (Printf.sprintf
            "tricodec.wasm: %d points and %d indices, expected %d and %d" np n
            points indices));
  let view, wide = index_view t mem n in
  {
    points =
      new%js Typed_array.float32Array_inBuffer
        mem
        (call t.exports "td_points" [||])
        (2 * np);
    point_count = np;
    indices = view;
    index_count = n;
    wide;
  }
