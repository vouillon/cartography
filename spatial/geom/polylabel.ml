module C = Geom.Coords

type label = { x : int; y : int; distance : float }

let seg_dist2 px py ax ay bx by =
  let dx = bx -. ax and dy = by -. ay in
  let t =
    if dx =. 0. && dy =. 0. then 0.
    else (((px -. ax) *. dx) +. ((py -. ay) *. dy)) /. ((dx *. dx) +. (dy *. dy))
  in
  let t = Float.max 0. (Float.min 1. t) in
  let qx = ax +. (t *. dx) -. px and qy = ay +. (t *. dy) -. py in
  (qx *. qx) +. (qy *. qy)

(* Signed distance, with point and polygon both relative to (ox, oy). *)
let signed_distance (p : Geom.Polygon.t) ox oy x y =
  let c = p.coords in
  let inside = ref false and best = ref infinity in
  for k = 0 to Geom.Polygon.num_rings p - 1 do
    let r0 = p.rings.(k) and r1 = p.rings.(k + 1) in
    let n = r1 - r0 in
    for i = 0 to n - 1 do
      let a = r0 + i and b = r0 + if i + 1 = n then 0 else i + 1 in
      let ax = float_of_int (C.x c a - ox)
      and ay = float_of_int (C.y c a - oy) in
      let bx = float_of_int (C.x c b - ox)
      and by = float_of_int (C.y c b - oy) in
      if
        (not (Bool.equal (ay >. y) (by >. y)))
        && x <. ((bx -. ax) *. (y -. ay) /. (by -. ay)) +. ax
      then inside := not !inside;
      best := Float.min !best (seg_dist2 x y ax ay bx by)
    done
  done;
  if !best =. 0. then 0. else if !inside then sqrt !best else -.sqrt !best

let distance_to_boundary p x y = signed_distance p 0 0 x y

let finish (p : Geom.Polygon.t) fx fy =
  (* Round, then make sure the integer point is strictly inside. *)
  let candidates =
    let x0 = Float.round fx and y0 = Float.round fy in
    let fl = Float.of_int in
    [ (x0, y0) ]
    @ List.concat_map
        (fun (dx, dy) -> [ (x0 +. fl dx, y0 +. fl dy) ])
        [ (1, 0); (-1, 0); (0, 1); (0, -1); (1, 1); (1, -1); (-1, 1); (-1, -1) ]
  in
  let inside (x, y) =
    match Predicates.point_in_polygon p (Float.to_int x) (Float.to_int y) with
    | Predicates.Inside -> true
    | Predicates.Outside | Predicates.Boundary -> false
  in
  let scored =
    List.filter_map
      (fun (x, y) ->
        if inside (x, y) then Some (x, y, distance_to_boundary p x y) else None)
      candidates
  in
  match scored with
  | [] -> None
  | first :: rest ->
      let x, y, d =
        List.fold_left
          (fun ((_, _, d) as b) ((_, _, d') as c) -> if d' >. d then c else b)
          first rest
      in
      Some { x = Float.to_int x; y = Float.to_int y; distance = d }

external rust_polylabel_search :
  Geom.int32s ->
  Geom.int32s ->
  int array ->
  (int[@untagged]) ->
  (int[@untagged]) ->
  (float[@unboxed]) ->
  (float[@unboxed]) ->
  (float[@unboxed]) ->
  (float[@unboxed]) ->
  (float[@unboxed]) ->
  float array ->
  unit = "caml_osmg_polylabel_search_byte" "caml_osmg_polylabel_search"
[@@noalloc]

external rust_polylabel_search_rel :
  Geom.int32s ->
  Geom.int32s ->
  int array ->
  int ->
  int ->
  float ->
  float ->
  float ->
  float ->
  float ->
  float array ->
  unit = "caml_osmg_polylabel_search_rel_byte" "caml_osmg_polylabel_search_rel"

external rust_polylabel_tagged :
  int array ->
  int array ->
  int array ->
  (int[@untagged]) ->
  (int[@untagged]) ->
  (float[@unboxed]) ->
  int array ->
  float array ->
  unit = "caml_osmg_polylabel_tagged_byte" "caml_osmg_polylabel_tagged"
[@@noalloc]

external rust_polylabel_tagged_rel :
  int array ->
  int array ->
  int array ->
  int ->
  int ->
  float ->
  int array ->
  float array ->
  unit = "caml_osmg_polylabel_tagged_rel_byte" "caml_osmg_polylabel_tagged_rel"

let polygon_tagged ?precision (xs : int array) (ys : int array)
    (rings : int array) ~r0 ~r1 =
  if r1 <= r0 || r0 < 0 || r1 >= Array.length rings then
    invalid_arg "Polylabel.polygon_tagged: invalid ring range";
  let v0 = Array.unsafe_get rings r0 and v1 = Array.unsafe_get rings r1 in
  let n = v1 - v0 in
  if n <= 0 then invalid_arg "Polylabel.polygon_tagged: empty polygon";
  if v0 < 0 || v1 > Array.length xs || v1 > Array.length ys then
    invalid_arg "Polylabel.polygon_tagged: vertex range out of bounds";
  let prec = match precision with Some e -> Float.max e 1e-3 | None -> -1. in
  let out_xy = [| 0; 0 |] and out_d = [| 0. |] in
  if n >= 256 then
    rust_polylabel_tagged_rel xs ys rings r0 r1 prec out_xy out_d
  else rust_polylabel_tagged xs ys rings r0 r1 prec out_xy out_d;
  {
    x = Array.unsafe_get out_xy 0;
    y = Array.unsafe_get out_xy 1;
    distance = Array.unsafe_get out_d 0;
  }

let polygon ?precision (p : Geom.Polygon.t) =
  let n = Geom.Polygon.num_vertices p in
  if n = 0 then invalid_arg "Polylabel.polygon: empty polygon";
  let outer = Geom.Polygon.ring p 0 in
  let bb = Predicates.bbox outer in
  let ox = bb.xmin and oy = bb.ymin in
  let w = float_of_int (bb.xmax - bb.xmin)
  and hgt = float_of_int (bb.ymax - bb.ymin) in
  let precision =
    match precision with
    | Some e -> Float.max e 1e-3
    | None -> Float.max 1. (Float.max w hgt /. 1000.)
  in
  let fallback () =
    let gx, gy = Measure.centroid p in
    match finish p gx gy with
    | Some l -> l
    | None -> (
        let rx = Float.to_int (Float.round gx)
        and ry = Float.to_int (Float.round gy) in
        match Predicates.point_in_polygon p rx ry with
        | Predicates.Outside ->
            { x = C.x p.coords 0; y = C.y p.coords 0; distance = 0. }
        | Predicates.Inside | Predicates.Boundary ->
            { x = rx; y = ry; distance = 0. })
  in
  let cell_size = Float.min w hgt in
  if cell_size <=. 0. then fallback ()
  else begin
    let gx, gy = Measure.centroid p in
    let out_xy = [| 0.; 0. |] in
    if n >= 256 then
      rust_polylabel_search_rel p.coords.xs p.coords.ys p.rings ox oy w hgt gx
        gy precision out_xy
    else
      rust_polylabel_search p.coords.xs p.coords.ys p.rings ox oy w hgt gx gy
        precision out_xy;
    match finish p (Array.unsafe_get out_xy 0) (Array.unsafe_get out_xy 1) with
    | Some l -> l
    | None -> fallback ()
  end
