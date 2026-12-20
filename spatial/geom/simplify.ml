module C = Geom.Coords

external rust_simplify_line :
  Geom.int32s ->
  Geom.int32s ->
  (float[@unboxed]) ->
  int array ->
  (int[@untagged]) = "caml_osmg_simplify_line_byte" "caml_osmg_simplify_line"
[@@noalloc]

external rust_simplify_ring :
  Geom.int32s ->
  Geom.int32s ->
  (float[@unboxed]) ->
  (int[@untagged]) ->
  int array ->
  (int[@untagged]) = "caml_osmg_simplify_ring_byte" "caml_osmg_simplify_ring"
[@@noalloc]

external rust_simplify_line_rel :
  Geom.int32s -> Geom.int32s -> float -> int array -> int
  = "caml_osmg_simplify_line_rel"

external rust_simplify_ring_rel :
  Geom.int32s -> Geom.int32s -> float -> int -> int array -> int
  = "caml_osmg_simplify_ring_rel"

external rust_simplify_line_tagged :
  int array ->
  int array ->
  (int[@untagged]) ->
  (int[@untagged]) ->
  (float[@unboxed]) ->
  int array ->
  (int[@untagged])
  = "caml_osmg_simplify_line_tagged_byte" "caml_osmg_simplify_line_tagged"
[@@noalloc]

external rust_simplify_ring_tagged :
  int array ->
  int array ->
  (int[@untagged]) ->
  (int[@untagged]) ->
  (float[@unboxed]) ->
  (int[@untagged]) ->
  int array ->
  (int[@untagged])
  = "caml_osmg_simplify_ring_tagged_byte" "caml_osmg_simplify_ring_tagged"
[@@noalloc]

let simplify_line_call xs ys n tol2 buf =
  if n >= 1024 then rust_simplify_line_rel xs ys tol2 buf
  else rust_simplify_line xs ys tol2 buf

let simplify_ring_call xs ys n tol2 keep_min buf =
  if n >= 1024 then rust_simplify_ring_rel xs ys tol2 keep_min buf
  else rust_simplify_ring xs ys tol2 keep_min buf

let idx_buf_dls : int array ref Domain.DLS.key =
  Domain.DLS.new_key (fun () -> ref (Array.make 128 0))

let scratch_idx n =
  let r = Domain.DLS.get idx_buf_dls in
  if Array.length !r < n then r := Array.make (max n (2 * Array.length !r)) 0;
  !r

let tol2_of tolerance =
  if tolerance <. 0. || Float.is_nan tolerance then
    invalid_arg "Simplify: negative tolerance";
  tolerance *. tolerance

let line ~tolerance (c : C.t) =
  let tol2 = tol2_of tolerance in
  let n = C.length c in
  if n <= 2 then Array.init n Fun.id
  else begin
    let buf = scratch_idx n in
    let k = simplify_line_call c.xs c.ys n tol2 buf in
    Array.sub buf 0 k
  end

let line_arrays ~tolerance xs ys ~off ~len =
  let tol2 = tol2_of tolerance in
  if
    off < 0 || len < 0
    || off + len > Array.length xs
    || off + len > Array.length ys
  then invalid_arg "Simplify.line_arrays";
  if len <= 2 then Array.init len Fun.id
  else if len >= 1024 then
    let c =
      Geom.Coords.of_arrays (Array.sub xs off len) (Array.sub ys off len)
    in
    let buf = scratch_idx len in
    let k = rust_simplify_line_rel c.xs c.ys tol2 buf in
    Array.sub buf 0 k
  else begin
    let buf = scratch_idx len in
    let k = rust_simplify_line_tagged xs ys off len tol2 buf in
    if k < 0 then invalid_arg "Coords.of_arrays: value out of int32 range";
    Array.sub buf 0 k
  end

type small_ring = Keep_minimum | Drop

let ring ?(small = Keep_minimum) ~tolerance (c : C.t) =
  let tol2 = tol2_of tolerance in
  let n = C.length c in
  if n < 3 then [||]
  else begin
    let buf = scratch_idx n in
    let keep_min = match small with Keep_minimum -> 1 | Drop -> 0 in
    let k = simplify_ring_call c.xs c.ys n tol2 keep_min buf in
    if k = 0 then [||] else Array.sub buf 0 k
  end

let ring_arrays ?(small = Keep_minimum) ~tolerance xs ys ~off ~len =
  let tol2 = tol2_of tolerance in
  if
    off < 0 || len < 0
    || off + len > Array.length xs
    || off + len > Array.length ys
  then invalid_arg "Simplify.ring_arrays";
  if len < 3 then [||]
  else if len >= 1024 then
    let c =
      Geom.Coords.of_arrays (Array.sub xs off len) (Array.sub ys off len)
    in
    let buf = scratch_idx len in
    let keep_min = match small with Keep_minimum -> 1 | Drop -> 0 in
    let k = rust_simplify_ring_rel c.xs c.ys tol2 keep_min buf in
    if k = 0 then [||] else Array.sub buf 0 k
  else begin
    let buf = scratch_idx len in
    let keep_min = match small with Keep_minimum -> 1 | Drop -> 0 in
    let k = rust_simplify_ring_tagged xs ys off len tol2 keep_min buf in
    if k < 0 then invalid_arg "Coords.of_arrays: value out of int32 range";
    if k = 0 then [||] else Array.sub buf 0 k
  end

let line_into ~tolerance (c : C.t) b =
  let tol2 = tol2_of tolerance in
  let n = C.length c in
  if n <= 2 then begin
    for i = 0 to n - 1 do
      Geom.Builder.add b (C.x c i) (C.y c i)
    done;
    Geom.Builder.end_part b
  end
  else begin
    let buf = scratch_idx n in
    let k = simplify_line_call c.xs c.ys n tol2 buf in
    for j = 0 to k - 1 do
      let i = Array.unsafe_get buf j in
      Geom.Builder.add b (C.x c i) (C.y c i)
    done;
    Geom.Builder.end_part b
  end

let polygon ?(small = Keep_minimum) ~tolerance (p : Geom.Polygon.t) b =
  let tol2 = tol2_of tolerance in
  let keep_min = match small with Keep_minimum -> 1 | Drop -> 0 in
  let add_ring (r : C.t) =
    let n = C.length r in
    if n < 3 then false
    else begin
      let buf = scratch_idx n in
      let k = simplify_ring_call r.xs r.ys n tol2 keep_min buf in
      if k = 0 then false
      else begin
        for j = 0 to k - 1 do
          let i = Array.unsafe_get buf j in
          Geom.Builder.add b (C.x r i) (C.y r i)
        done;
        Geom.Builder.end_part b;
        true
      end
    end
  in
  let nr = Geom.Polygon.num_rings p in
  if nr = 0 then false
  else if not (add_ring (Geom.Polygon.ring p 0)) then false
  else begin
    for k = 1 to nr - 1 do
      ignore (add_ring (Geom.Polygon.ring p k))
    done;
    Geom.Builder.end_polygon b;
    true
  end
