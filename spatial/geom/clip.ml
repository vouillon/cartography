module C = Geom.Coords
module B = Geom.Builder
module P = Predicates

type rect = { xmin : int; ymin : int; xmax : int; ymax : int }

(* round(n / d) for d > 0, halves rounded up. *)
let round_div n d =
  let q = if n >= 0 then n / d else -((-n + d - 1) / d) in
  let r = n - (q * d) in
  if 2 * r >= d then q + 1 else q

let small = 0x8000_0000 (* 2^31 *)

(* Value at parameter [t] of the coordinate going from [a0] to [a0 + da]
   while the other one goes from 0 to [dt] (dt > 0). *)
let interpolate a0 da t dt =
  if abs t < small && abs da < small then a0 + round_div (t * da) dt
  else a0 + Float.to_int (Float.round (float_of_int t *. float_of_int da /. float_of_int dt))

let crossing_x ax ay bx by x =
  if ax = bx then invalid_arg "Clip.crossing_x: vertical segment";
  if ax < bx || (ax = bx && ay <= by) then interpolate ay (by - ay) (x - ax) (bx - ax)
  else interpolate by (ay - by) (x - bx) (ax - bx)

let crossing_y ax ay bx by y =
  if ay = by then invalid_arg "Clip.crossing_y: horizontal segment";
  if ay < by || (ay = by && ax <= bx) then interpolate ax (bx - ax) (y - ay) (by - ay)
  else interpolate bx (ax - bx) (y - by) (ay - by)

let clamp (lo : int) (hi : int) (v : int) = if v < lo then lo else if v > hi then hi else v

(* ---------- Lines ---------- *)

(* Fractions num/den with den > 0. *)
let frac_lt n1 d1 n2 d2 = P.det_sign n1 d2 n2 d1 < 0

let add_distinct b x y =
  if B.part_length b = 0 || B.last_x b <> x || B.last_y b <> y then B.add b x y

let close_piece b = if B.part_length b >= 2 then B.end_part b else B.discard_part b

let line r c b =
  let n = C.length c in
  let open_piece = ref false in
  (* Point where the segment meets side [k] (0 left, 1 right, 2 bottom, 3 top). *)
  let side_point k x1 y1 x2 y2 =
    match k with
    | 0 -> (r.xmin, clamp r.ymin r.ymax (crossing_x x1 y1 x2 y2 r.xmin))
    | 1 -> (r.xmax, clamp r.ymin r.ymax (crossing_x x1 y1 x2 y2 r.xmax))
    | 2 -> (clamp r.xmin r.xmax (crossing_y x1 y1 x2 y2 r.ymin), r.ymin)
    | _ -> (clamp r.xmin r.xmax (crossing_y x1 y1 x2 y2 r.ymax), r.ymax)
  in
  for i = 0 to n - 2 do
    let x1 = C.x c i and y1 = C.y c i and x2 = C.x c (i + 1) and y2 = C.y c (i + 1) in
    let dx = x2 - x1 and dy = y2 - y1 in
    (* Liang-Barsky: t0 = n0/d0 entering, t1 = n1/d1 leaving. *)
    let n0 = ref 0 and d0 = ref 1 and e0 = ref (-1) in
    let n1 = ref 1 and d1 = ref 1 and e1 = ref (-1) in
    let reject = ref false in
    let side k p q =
      if p = 0 then (if q < 0 then reject := true)
      else begin
        let num, den = if p > 0 then (q, p) else (-q, -p) in
        if p < 0 then begin
          if frac_lt !n0 !d0 num den then begin
            n0 := num;
            d0 := den;
            e0 := k
          end
        end
        else if frac_lt num den !n1 !d1 then begin
          n1 := num;
          d1 := den;
          e1 := k
        end
      end
    in
    side 0 (-dx) (x1 - r.xmin);
    side 1 dx (r.xmax - x1);
    side 2 (-dy) (y1 - r.ymin);
    side 3 dy (r.ymax - y1);
    (* A zero-length segment inside has t0 = 0 < t1 = 1: kept (no-op). *)
    let empty = !reject || not (frac_lt !n0 !d0 !n1 !d1) in
    if empty then begin
      if !open_piece then close_piece b;
      open_piece := false
    end
    else begin
      let sx, sy = if !e0 < 0 then (x1, y1) else side_point !e0 x1 y1 x2 y2 in
      let ex, ey = if !e1 < 0 then (x2, y2) else side_point !e1 x1 y1 x2 y2 in
      if not (!open_piece && !e0 < 0) then begin
        if !open_piece then close_piece b;
        add_distinct b sx sy
      end;
      add_distinct b ex ey;
      open_piece := true;
      if !e1 >= 0 then begin
        close_piece b;
        open_piece := false
      end
    end
  done;
  if !open_piece then close_piece b

(* ---------- Polygons ---------- *)

(* A working ring: vertices and, for each vertex, the source of the edge
   arriving at it: an original edge index, or -1 for an edge lying on a
   side of the rectangle. *)
type work = { xs : Geom.Ints.t; ys : Geom.Ints.t; src : Geom.Ints.t }

let work () = { xs = Geom.Ints.create (); ys = Geom.Ints.create (); src = Geom.Ints.create () }

let push w x y s =
  Geom.Ints.add w.xs x;
  Geom.Ints.add w.ys y;
  Geom.Ints.add w.src s

let clear w =
  Geom.Ints.clear w.xs;
  Geom.Ints.clear w.ys;
  Geom.Ints.clear w.src

(* The four passes, split: the left and right ones depend only on the rectangle's
   [xmin] and [xmax] (cut points come from the original edges, and only the bottom and
   top passes clamp, to [xmin, xmax]), so the cells of a grid column share them. *)

let bbox_misses (bb : P.bbox) r =
  bb.xmax < r.xmin || bb.xmin > r.xmax || bb.ymax < r.ymin || bb.ymin > r.ymax

(* One Sutherland–Hodgman pass of the working ring [w] into [o] against [side]. *)
let pass r c side (w : work) (o : work) =
  let n = C.length c in
  let inside x y =
    match side with
    | 0 -> x >= r.xmin
    | 1 -> x <= r.xmax
    | 2 -> y >= r.ymin
    | _ -> y <= r.ymax
  in
  (* Cut point of the edge s -> e (arriving at e with source [source]). *)
  let cut sx sy ex ey source =
    let ax, ay, bx, by =
      if source >= 0 then
        let j = if source + 1 = n then 0 else source + 1 in
        (C.x c source, C.y c source, C.x c j, C.y c j)
      else (sx, sy, ex, ey)
    in
    match side with
    | 0 -> (r.xmin, crossing_x ax ay bx by r.xmin)
    | 1 -> (r.xmax, crossing_x ax ay bx by r.xmax)
    | 2 -> (clamp r.xmin r.xmax (crossing_y ax ay bx by r.ymin), r.ymin)
    | _ -> (clamp r.xmin r.xmax (crossing_y ax ay bx by r.ymax), r.ymax)
  in
  clear o;
  let m = Geom.Ints.length w.xs in
  for k = 0 to m - 1 do
    let s = if k = 0 then m - 1 else k - 1 in
    let sx = Geom.Ints.get w.xs s and sy = Geom.Ints.get w.ys s in
    let ex = Geom.Ints.get w.xs k and ey = Geom.Ints.get w.ys k in
    let source = Geom.Ints.get w.src k in
    let si = inside sx sy and ei = inside ex ey in
    if ei then begin
      if not si then begin
        let x, y = cut sx sy ex ey source in
        push o x y (-1)
      end;
      push o ex ey source
    end
    else if si then begin
      let x, y = cut sx sy ex ey source in
      push o x y source
    end
  done

(* The ring after the left and right passes ([r]'s [ymin] and [ymax] unused). *)
let x_clipped r c =
  let n = C.length c in
  let cur = work () and nxt = work () in
  for i = 0 to n - 1 do
    push cur (C.x c i) (C.y c i) (if i = 0 then n - 1 else i - 1)
  done;
  pass r c 0 cur nxt;
  pass r c 1 nxt cur;
  cur

(* The bottom and top passes of an [x_clipped] ring, then the output. *)
let finish_ring r c (w : work) b =
  let o1 = work () and o2 = work () in
  pass r c 2 w o1;
  pass r c 3 o1 o2;
  let w = o2 in
  (* Remove consecutive duplicates, cyclically. *)
  let m = Geom.Ints.length w.xs in
  let xs = Geom.Ints.create () and ys = Geom.Ints.create () in
  for k = 0 to m - 1 do
    let x = Geom.Ints.get w.xs k and y = Geom.Ints.get w.ys k in
    let l = Geom.Ints.length xs in
    if l = 0 || Geom.Ints.get xs (l - 1) <> x || Geom.Ints.get ys (l - 1) <> y then begin
      Geom.Ints.add xs x;
      Geom.Ints.add ys y
    end
  done;
  while
    Geom.Ints.length xs > 1
    && Geom.Ints.get xs 0 = Geom.Ints.get xs (Geom.Ints.length xs - 1)
    && Geom.Ints.get ys 0 = Geom.Ints.get ys (Geom.Ints.length ys - 1)
  do
    Geom.Ints.truncate xs (Geom.Ints.length xs - 1);
    Geom.Ints.truncate ys (Geom.Ints.length ys - 1)
  done;
  let out = C.of_arrays (Geom.Ints.to_array xs) (Geom.Ints.to_array ys) in
  if C.length out < 3 || P.ring_sign out = 0 then false
  else begin
    for k = 0 to C.length out - 1 do
      B.add b (C.x out k) (C.y out k)
    done;
    B.end_part b;
    true
  end

let ring r c b =
  let n = C.length c in
  if n < 3 then false
  else if bbox_misses (P.bbox c) r then false
  else finish_ring r c (x_clipped r c) b

(* ---------- A polygon over the cells of a grid column ---------- *)

type column_ring = { coords : C.t; bb : P.bbox; mutable clipped : work option }
type column = { cxmin : int; cxmax : int; rings : column_ring array }

let column ~xmin ~xmax (p : Geom.Polygon.t) =
  {
    cxmin = xmin;
    cxmax = xmax;
    rings =
      Array.init (Geom.Polygon.num_rings p) (fun k ->
          let c = Geom.Polygon.ring p k in
          let bb = if C.length c = 0 then { P.xmin = 0; ymin = 0; xmax = -1; ymax = -1 } else P.bbox c in
          { coords = c; bb; clipped = None });
  }

let column_ring r cr b =
  let c = cr.coords in
  if C.length c < 3 then false
  else if bbox_misses cr.bb r then false
  else begin
    let w =
      match cr.clipped with
      | Some w -> w
      | None ->
          let w = x_clipped r c in
          cr.clipped <- Some w;
          w
    in
    finish_ring r c w b
  end

let polygon_in_column r col b =
  if r.xmin <> col.cxmin || r.xmax <> col.cxmax then invalid_arg "Clip.polygon_in_column";
  let rings = col.rings in
  let nr = Array.length rings in
  if nr = 0 || not (column_ring r rings.(0) b) then false
  else begin
    for k = 1 to nr - 1 do
      ignore (column_ring r rings.(k) b)
    done;
    B.end_polygon b;
    true
  end

let polygon r (p : Geom.Polygon.t) b =
  let nr = Geom.Polygon.num_rings p in
  if nr = 0 || not (ring r (Geom.Polygon.ring p 0) b) then false
  else begin
    for k = 1 to nr - 1 do
      ignore (ring r (Geom.Polygon.ring p k) b)
    done;
    B.end_polygon b;
    true
  end
