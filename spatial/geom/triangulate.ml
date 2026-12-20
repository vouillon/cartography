(* Earcut on integer coordinates: zero-FFI exact fast paths for triangles and
   strictly convex quads; general polygons (including holes and Morton Z-order
   indexing for n > 80) dispatch to the Rust kernel in kernels-rs/src/geom.rs. *)

module C = Geom.Coords
module P = Predicates

external rust_triangulate_polygon :
  Geom.int32s ->
  Geom.int32s ->
  int array ->
  (int[@untagged]) ->
  int array ->
  (int[@untagged]) ->
  (int[@untagged])
  = "caml_osmg_triangulate_polygon_byte" "caml_osmg_triangulate_polygon"
[@@noalloc]

external rust_triangulate_polygon_sub :
  Geom.int32s ->
  Geom.int32s ->
  (int[@untagged]) ->
  (int[@untagged]) ->
  int array ->
  (int[@untagged]) ->
  int array ->
  (int[@untagged]) ->
  (int[@untagged])
  = "caml_osmg_triangulate_polygon_sub_byte" "caml_osmg_triangulate_polygon_sub"
[@@noalloc]

external rust_triangulate_drain :
  int array -> (int[@untagged]) -> (int[@untagged])
  = "caml_osmg_triangulate_drain_byte" "caml_osmg_triangulate_drain"
[@@noalloc]

external rust_triangulate_single_ring_i32 :
  Geom.int32s ->
  Geom.int32s ->
  (int[@untagged]) ->
  (int[@untagged]) ->
  Geom.int32s ->
  (int[@untagged]) ->
  (int[@untagged])
  = "caml_osmg_triangulate_single_ring_i32_byte"
    "caml_osmg_triangulate_single_ring_i32"
[@@noalloc]

external rust_triangulate_drain_i32 :
  Geom.int32s -> (int[@untagged]) -> (int[@untagged])
  = "caml_osmg_triangulate_drain_i32_byte" "caml_osmg_triangulate_drain_i32"
[@@noalloc]

external row_error_tagged :
  int array -> int array -> int array -> int array -> (int[@untagged])
  = "caml_osmg_row_error_tagged_byte" "caml_osmg_row_error_tagged"
[@@noalloc]

external rust_triangulate_single_ring_i32_rel :
  Geom.int32s -> Geom.int32s -> int -> int -> Geom.int32s -> int -> int
  = "caml_osmg_triangulate_single_ring_i32_rel_byte"
    "caml_osmg_triangulate_single_ring_i32_rel"

external rust_triangulate_polygon_sub_rel :
  Geom.int32s -> Geom.int32s -> int -> int -> int array -> int -> int
  = "caml_osmg_triangulate_polygon_sub_rel_byte"
    "caml_osmg_triangulate_polygon_sub_rel"

let single_ring_i32 ~xs ~ys ~base ~len ~out ~pos =
  if len >= 512 then rust_triangulate_single_ring_i32_rel xs ys base len out pos
  else rust_triangulate_single_ring_i32 xs ys base len out pos

let drain_i32 ~out ~pos = rust_triangulate_drain_i32 out pos

let triangulate_rust ~offset (poly : Geom.Polygon.t) out =
  let n = Geom.Polygon.num_vertices poly in
  let nr = Geom.Polygon.num_rings poly in
  let pos = Geom.Ints.length out in
  let r =
    if n >= 512 then
      rust_triangulate_polygon_sub_rel poly.coords.xs poly.coords.ys 0 n
        poly.rings offset
    else begin
      let est = (3 * (n + (2 * nr))) + 16 in
      let buf = Geom.Ints.unsafe_ensure out est in
      rust_triangulate_polygon poly.coords.xs poly.coords.ys poly.rings offset
        buf pos
    end
  in
  if r >= 0 then Geom.Ints.unsafe_set_len out (pos + r)
  else begin
    let need = -r in
    let buf2 = Geom.Ints.unsafe_ensure out need in
    let written = rust_triangulate_drain buf2 pos in
    Geom.Ints.unsafe_set_len out (pos + written)
  end

let triangulate_rust_sub ~offset ~xs ~ys ~base ~len ~rings out =
  let nr = Array.length rings - 1 in
  let pos = Geom.Ints.length out in
  let r =
    if len >= 512 then
      rust_triangulate_polygon_sub_rel xs ys base len rings offset
    else begin
      let est = (3 * (len + (2 * nr))) + 16 in
      let buf = Geom.Ints.unsafe_ensure out est in
      rust_triangulate_polygon_sub xs ys base len rings offset buf pos
    end
  in
  if r >= 0 then Geom.Ints.unsafe_set_len out (pos + r)
  else begin
    let need = -r in
    let buf2 = Geom.Ints.unsafe_ensure out need in
    let written = rust_triangulate_drain buf2 pos in
    Geom.Ints.unsafe_set_len out (pos + written)
  end

let polygon_sub ?(offset = 0) ~xs ~ys ~base ~len ~rings out =
  let nr = Array.length rings - 1 in
  if nr > 0 then begin
    let r0 = Array.unsafe_get rings 0 in
    let r0_len = Array.unsafe_get rings 1 - r0 in
    if r0_len >= 3 then begin
      let module A = Bigarray.Array1 in
      if nr = 1 && r0_len = 3 then begin
        let p = base + r0 in
        let x0 = Int32.to_int (A.unsafe_get xs p)
        and y0 = Int32.to_int (A.unsafe_get ys p) in
        let x1 = Int32.to_int (A.unsafe_get xs (p + 1))
        and y1 = Int32.to_int (A.unsafe_get ys (p + 1)) in
        let x2 = Int32.to_int (A.unsafe_get xs (p + 2))
        and y2 = Int32.to_int (A.unsafe_get ys (p + 2)) in
        let o = P.orient x0 y0 x1 y1 x2 y2 in
        if o > 0 then begin
          Geom.Ints.add out (r0 + 1 + offset);
          Geom.Ints.add out (r0 + 2 + offset);
          Geom.Ints.add out (r0 + offset)
        end
        else if o < 0 then begin
          Geom.Ints.add out (r0 + 1 + offset);
          Geom.Ints.add out (r0 + offset);
          Geom.Ints.add out (r0 + 2 + offset)
        end
      end
      else if nr = 1 && r0_len = 4 then begin
        let p = base + r0 in
        let x0 = Int32.to_int (A.unsafe_get xs p)
        and y0 = Int32.to_int (A.unsafe_get ys p) in
        let x1 = Int32.to_int (A.unsafe_get xs (p + 1))
        and y1 = Int32.to_int (A.unsafe_get ys (p + 1)) in
        let x2 = Int32.to_int (A.unsafe_get xs (p + 2))
        and y2 = Int32.to_int (A.unsafe_get ys (p + 2)) in
        let x3 = Int32.to_int (A.unsafe_get xs (p + 3))
        and y3 = Int32.to_int (A.unsafe_get ys (p + 3)) in
        let o0 = P.orient x0 y0 x1 y1 x2 y2 in
        let o1 = P.orient x1 y1 x2 y2 x3 y3 in
        let o2 = P.orient x2 y2 x3 y3 x0 y0 in
        let o3 = P.orient x3 y3 x0 y0 x1 y1 in
        if o0 > 0 && o1 > 0 && o2 > 0 && o3 > 0 then begin
          Geom.Ints.add out (r0 + 2 + offset);
          Geom.Ints.add out (r0 + 3 + offset);
          Geom.Ints.add out (r0 + offset);
          Geom.Ints.add out (r0 + offset);
          Geom.Ints.add out (r0 + 1 + offset);
          Geom.Ints.add out (r0 + 2 + offset)
        end
        else if o0 < 0 && o1 < 0 && o2 < 0 && o3 < 0 then begin
          Geom.Ints.add out (r0 + 1 + offset);
          Geom.Ints.add out (r0 + offset);
          Geom.Ints.add out (r0 + 3 + offset);
          Geom.Ints.add out (r0 + 3 + offset);
          Geom.Ints.add out (r0 + 2 + offset);
          Geom.Ints.add out (r0 + 1 + offset)
        end
        else triangulate_rust_sub ~offset ~xs ~ys ~base ~len ~rings out
      end
      else triangulate_rust_sub ~offset ~xs ~ys ~base ~len ~rings out
    end
  end

let polygon ?(offset = 0) (poly : Geom.Polygon.t) out =
  let nr = Geom.Polygon.num_rings poly in
  if nr > 0 then begin
    let base = poly.rings.(0) in
    let r0_len = poly.rings.(1) - base in
    if r0_len >= 3 then begin
      (* Fast zero-FFI exact paths for triangles and strictly convex quads (most OSM buildings). *)
      if nr = 1 && r0_len = 3 then begin
        let c = poly.coords in
        let x0 = C.x c base and y0 = C.y c base in
        let x1 = C.x c (base + 1) and y1 = C.y c (base + 1) in
        let x2 = C.x c (base + 2) and y2 = C.y c (base + 2) in
        let o = P.orient x0 y0 x1 y1 x2 y2 in
        if o > 0 then begin
          Geom.Ints.add out (base + 1 + offset);
          Geom.Ints.add out (base + 2 + offset);
          Geom.Ints.add out (base + offset)
        end
        else if o < 0 then begin
          Geom.Ints.add out (base + 1 + offset);
          Geom.Ints.add out (base + offset);
          Geom.Ints.add out (base + 2 + offset)
        end
      end
      else if nr = 1 && r0_len = 4 then begin
        let c = poly.coords in
        let x0 = C.x c base and y0 = C.y c base in
        let x1 = C.x c (base + 1) and y1 = C.y c (base + 1) in
        let x2 = C.x c (base + 2) and y2 = C.y c (base + 2) in
        let x3 = C.x c (base + 3) and y3 = C.y c (base + 3) in
        let o0 = P.orient x0 y0 x1 y1 x2 y2 in
        let o1 = P.orient x1 y1 x2 y2 x3 y3 in
        let o2 = P.orient x2 y2 x3 y3 x0 y0 in
        let o3 = P.orient x3 y3 x0 y0 x1 y1 in
        if o0 > 0 && o1 > 0 && o2 > 0 && o3 > 0 then begin
          Geom.Ints.add out (base + 2 + offset);
          Geom.Ints.add out (base + 3 + offset);
          Geom.Ints.add out (base + offset);
          Geom.Ints.add out (base + offset);
          Geom.Ints.add out (base + 1 + offset);
          Geom.Ints.add out (base + 2 + offset)
        end
        else if o0 < 0 && o1 < 0 && o2 < 0 && o3 < 0 then begin
          Geom.Ints.add out (base + 1 + offset);
          Geom.Ints.add out (base + offset);
          Geom.Ints.add out (base + 3 + offset);
          Geom.Ints.add out (base + 3 + offset);
          Geom.Ints.add out (base + 2 + offset);
          Geom.Ints.add out (base + 1 + offset)
        end
        else triangulate_rust ~offset poly out
      end
      else triangulate_rust ~offset poly out
    end
  end

let indices poly =
  let out = Geom.Ints.create () in
  polygon poly out;
  Geom.Ints.to_array out
