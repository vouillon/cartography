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
      let ax = float_of_int (C.x c a - ox) and ay = float_of_int (C.y c a - oy) in
      let bx = float_of_int (C.x c b - ox) and by = float_of_int (C.y c b - oy) in
      if (not (Bool.equal (ay >. y) (by >. y))) && x <. ((bx -. ax) *. (y -. ay) /. (by -. ay)) +. ax
      then inside := not !inside;
      best := Float.min !best (seg_dist2 x y ax ay bx by)
    done
  done;
  if !best =. 0. then 0. else if !inside then sqrt !best else -.sqrt !best

let distance_to_boundary p x y = signed_distance p 0 0 x y

type cell = { cx : float; cy : float; h : float; d : float; max : float }

(* Binary max-heap on [max]. *)
module Heap = struct
  type t = { mutable a : cell array; mutable n : int }

  let create () = { a = [||]; n = 0 }

  let push q c =
    if q.n = Array.length q.a then q.a <- Array.append q.a (Array.make (max 16 q.n) c);
    let i = ref q.n in
    q.n <- q.n + 1;
    while !i > 0 && q.a.((!i - 1) / 2).max <. c.max do
      q.a.(!i) <- q.a.((!i - 1) / 2);
      i := (!i - 1) / 2
    done;
    q.a.(!i) <- c

  let pop q =
    let top = q.a.(0) in
    q.n <- q.n - 1;
    let last = q.a.(q.n) in
    let i = ref 0 and continue = ref (q.n > 0) in
    while !continue do
      let l = (2 * !i) + 1 in
      if l >= q.n then continue := false
      else begin
        let c = if l + 1 < q.n && q.a.(l + 1).max >. q.a.(l).max then l + 1 else l in
        if q.a.(c).max >. last.max then begin
          q.a.(!i) <- q.a.(c);
          i := c
        end
        else continue := false
      end
    done;
    if q.n > 0 then q.a.(!i) <- last;
    top
end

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

(* Precomputed flat edge arrays relative to (ox, oy), avoiding repeated C.x/C.y,
   float_of_int, subtraction, and seg_dist2 closure calls inside the Polylabel quadtree. *)
type edge_cache = {
  ne : int;
  eax : float array;
  eay : float array;
  eby : float array;
  edx : float array;
  edy : float array;
  elen2 : float array;
}

let build_edges (p : Geom.Polygon.t) ox oy =
  let c = p.coords in
  let nr = Geom.Polygon.num_rings p in
  let ne = p.rings.(nr) - p.rings.(0) in
  let eax = Array.make ne 0. in
  let eay = Array.make ne 0. in
  let eby = Array.make ne 0. in
  let edx = Array.make ne 0. in
  let edy = Array.make ne 0. in
  let elen2 = Array.make ne 0. in
  let w = ref 0 in
  for k = 0 to nr - 1 do
    let r0 = p.rings.(k) and r1 = p.rings.(k + 1) in
    let n = r1 - r0 in
    for i = 0 to n - 1 do
      let a = r0 + i and b = r0 + if i + 1 = n then 0 else i + 1 in
      let ax = float_of_int (C.x c a - ox) and ay = float_of_int (C.y c a - oy) in
      let bx = float_of_int (C.x c b - ox) and by = float_of_int (C.y c b - oy) in
      let dx = bx -. ax and dy = by -. ay in
      let idx = !w in
      Array.unsafe_set eax idx ax;
      Array.unsafe_set eay idx ay;
      Array.unsafe_set eby idx by;
      Array.unsafe_set edx idx dx;
      Array.unsafe_set edy idx dy;
      Array.unsafe_set elen2 idx ((dx *. dx) +. (dy *. dy));
      w := idx + 1
    done
  done;
  { ne; eax; eay; eby; edx; edy; elen2 }

let signed_distance_edges (ec : edge_cache) x y =
  let ne = ec.ne in
  let eax = ec.eax and eay = ec.eay and eby = ec.eby in
  let edx = ec.edx and edy = ec.edy and elen2 = ec.elen2 in
  let inside = ref false and best = ref infinity in
  for e = 0 to ne - 1 do
    let ax = Array.unsafe_get eax e and ay = Array.unsafe_get eay e in
    let by = Array.unsafe_get eby e in
    let dx = Array.unsafe_get edx e and dy = Array.unsafe_get edy e in
    if (not (Bool.equal (ay >. y) (by >. y))) && x <. (dx *. (y -. ay) /. dy) +. ax then
      inside := not !inside;
    let len2 = Array.unsafe_get elen2 e in
    let t = if len2 =. 0. then 0. else (((x -. ax) *. dx) +. ((y -. ay) *. dy)) /. len2 in
    let t = if t <. 0. then 0. else if t >. 1. then 1. else t in
    let qx = ax +. (t *. dx) -. x and qy = ay +. (t *. dy) -. y in
    let d2 = (qx *. qx) +. (qy *. qy) in
    if d2 <. !best then best := d2
  done;
  if !best =. 0. then 0. else if !inside then sqrt !best else -.sqrt !best

let polygon ?precision (p : Geom.Polygon.t) =
  let n = Geom.Polygon.num_vertices p in
  if n = 0 then invalid_arg "Polylabel.polygon: empty polygon";
  let outer = Geom.Polygon.ring p 0 in
  let bb = Predicates.bbox outer in
  let ox = bb.xmin and oy = bb.ymin in
  let w = float_of_int (bb.xmax - bb.xmin) and hgt = float_of_int (bb.ymax - bb.ymin) in
  let precision = match precision with Some e -> Float.max e 1e-3 | None -> Float.max 1. (Float.max w hgt /. 1000.) in
  let edges = build_edges p ox oy in
  let sqrt2 = sqrt 2. in
  let make cx cy h =
    let d = signed_distance_edges edges cx cy in
    { cx; cy; h; d; max = d +. (h *. sqrt2) }
  in
  let fallback () =
    let gx, gy = Measure.centroid p in
    match finish p gx gy with
    | Some l -> l
    | None ->
        let rx = Float.to_int (Float.round gx) and ry = Float.to_int (Float.round gy) in
        match Predicates.point_in_polygon p rx ry with
        | Predicates.Outside -> { x = C.x p.coords 0; y = C.y p.coords 0; distance = 0. }
        | Predicates.Inside | Predicates.Boundary -> { x = rx; y = ry; distance = 0. }
  in
  let cell_size = Float.min w hgt in
  if cell_size <=. 0. then fallback ()
  else begin
    let gx, gy = Measure.centroid p in
    let best = ref (make (gx -. float_of_int ox) (gy -. float_of_int oy) 0.) in
    let bbox_cell = make (w /. 2.) (hgt /. 2.) 0. in
    if bbox_cell.d >. !best.d then best := bbox_cell;
    let q = Heap.create () in
    let consider cx cy h =
      let c = make cx cy h in
      if c.max >. !best.d +. precision then Heap.push q c;
      if c.d >. !best.d then best := c
    in
    let h = cell_size /. 2. in
    let x = ref 0. in
    while !x <. w do
      let y = ref 0. in
      while !y <. hgt do
        consider (!x +. h) (!y +. h) h;
        y := !y +. cell_size
      done;
      x := !x +. cell_size
    done;
    let continue = ref true in
    while !continue && q.n > 0 do
      let c = Heap.pop q in
      if c.max -. !best.d <=. precision then continue := false
      else begin
        let h = c.h /. 2. in
        consider (c.cx -. h) (c.cy -. h) h;
        consider (c.cx +. h) (c.cy -. h) h;
        consider (c.cx -. h) (c.cy +. h) h;
        consider (c.cx +. h) (c.cy +. h) h
      end
    done;
    match finish p (!best.cx +. float_of_int ox) (!best.cy +. float_of_int oy) with
    | Some l -> l
    | None -> fallback ()
  end
