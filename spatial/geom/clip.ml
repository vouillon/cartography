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
  else
    a0
    + Float.to_int
        (Float.round (float_of_int t *. float_of_int da /. float_of_int dt))

let crossing_x ax ay bx by x =
  if ax = bx then invalid_arg "Clip.crossing_x: vertical segment";
  if ax < bx || (ax = bx && ay <= by) then
    interpolate ay (by - ay) (x - ax) (bx - ax)
  else interpolate by (ay - by) (x - bx) (ax - bx)

let crossing_y ax ay bx by y =
  if ay = by then invalid_arg "Clip.crossing_y: horizontal segment";
  if ay < by || (ay = by && ax <= bx) then
    interpolate ax (bx - ax) (y - ay) (by - ay)
  else interpolate bx (ax - bx) (y - by) (ay - by)

let clamp (lo : int) (hi : int) (v : int) =
  if v < lo then lo else if v > hi then hi else v

(* ---------- Lines ---------- *)

(* Fractions num/den with den > 0. *)
let frac_lt n1 d1 n2 d2 = P.det_sign n1 d2 n2 d1 < 0

let add_distinct b x y =
  if B.part_length b = 0 || B.last_x b <> x || B.last_y b <> y then B.add b x y

let close_piece b =
  if B.part_length b >= 2 then B.end_part b else B.discard_part b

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
    let x1 = C.x c i
    and y1 = C.y c i
    and x2 = C.x c (i + 1)
    and y2 = C.y c (i + 1) in
    let dx = x2 - x1 and dy = y2 - y1 in
    (* Liang-Barsky: t0 = n0/d0 entering, t1 = n1/d1 leaving. *)
    let n0 = ref 0 and d0 = ref 1 and e0 = ref (-1) in
    let n1 = ref 1 and d1 = ref 1 and e1 = ref (-1) in
    let reject = ref false in
    let side k p q =
      if p = 0 then (if q < 0 then reject := true)
      else begin
        let num, den = if p > 0 then (q, p) else (-q, -p) in
        if p < 0 then
          begin if frac_lt !n0 !d0 num den then begin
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

let line_arrays r (xs : int array) (ys : int array) ~pos ~len b =
  if
    pos < 0 || len < 0
    || pos + len > Array.length xs
    || pos + len > Array.length ys
  then invalid_arg "Clip.line_arrays";
  let open_piece = ref false in
  let side_point k x1 y1 x2 y2 =
    match k with
    | 0 -> (r.xmin, clamp r.ymin r.ymax (crossing_x x1 y1 x2 y2 r.xmin))
    | 1 -> (r.xmax, clamp r.ymin r.ymax (crossing_x x1 y1 x2 y2 r.xmax))
    | 2 -> (clamp r.xmin r.xmax (crossing_y x1 y1 x2 y2 r.ymin), r.ymin)
    | _ -> (clamp r.xmin r.xmax (crossing_y x1 y1 x2 y2 r.ymax), r.ymax)
  in
  for i = 0 to len - 2 do
    let x1 = Array.unsafe_get xs (pos + i)
    and y1 = Array.unsafe_get ys (pos + i)
    and x2 = Array.unsafe_get xs (pos + i + 1)
    and y2 = Array.unsafe_get ys (pos + i + 1) in
    let dx = x2 - x1 and dy = y2 - y1 in
    let n0 = ref 0 and d0 = ref 1 and e0 = ref (-1) in
    let n1 = ref 1 and d1 = ref 1 and e1 = ref (-1) in
    let reject = ref false in
    let side k p q =
      if p = 0 then (if q < 0 then reject := true)
      else begin
        let num, den = if p > 0 then (q, p) else (-q, -p) in
        if p < 0 then
          begin if frac_lt !n0 !d0 num den then begin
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

external rust_clip_ring_x :
  Geom.int32s ->
  Geom.int32s ->
  (int[@untagged]) ->
  (int[@untagged]) ->
  (int[@untagged]) = "caml_osmg_clip_ring_x_byte" "caml_osmg_clip_ring_x"
[@@noalloc]

external rust_clip_ring_x_drain :
  int array -> int array -> int array -> (int[@untagged]) -> unit
  = "caml_osmg_clip_ring_x_drain_byte" "caml_osmg_clip_ring_x_drain"
[@@noalloc]

external rust_clip_ring_y_finish :
  Geom.int32s ->
  Geom.int32s ->
  int array ->
  int array ->
  int array ->
  rect ->
  int array ->
  int array ->
  (int[@untagged]) ->
  (int[@untagged])
  = "caml_osmg_clip_ring_y_finish_byte" "caml_osmg_clip_ring_y_finish"
[@@noalloc]

external rust_clip_ring_full :
  Geom.int32s ->
  Geom.int32s ->
  rect ->
  int array ->
  int array ->
  (int[@untagged]) ->
  (int[@untagged]) = "caml_osmg_clip_ring_full_byte" "caml_osmg_clip_ring_full"
[@@noalloc]

external rust_clip_out_drain :
  int array -> int array -> (int[@untagged]) -> (int[@untagged])
  = "caml_osmg_clip_out_drain_byte" "caml_osmg_clip_out_drain"
[@@noalloc]

external rust_clip_ring_x_rel : Geom.int32s -> Geom.int32s -> int -> int -> int
  = "caml_osmg_clip_ring_x_rel"

external rust_clip_ring_full_rel : Geom.int32s -> Geom.int32s -> rect -> int
  = "caml_osmg_clip_ring_full_rel"

(* An x-clipped working ring stored compactly in flat OCaml int arrays. *)
type work = { wxs : int array; wys : int array; wsrc : int array }

let bbox_misses (bb : P.bbox) r =
  bb.xmax < r.xmin || bb.xmin > r.xmax || bb.ymax < r.ymin || bb.ymin > r.ymax

let x_clipped r (c : C.t) =
  let m =
    if C.length c >= 512 then rust_clip_ring_x_rel c.xs c.ys r.xmin r.xmax
    else rust_clip_ring_x c.xs c.ys r.xmin r.xmax
  in
  if m = 0 then { wxs = [||]; wys = [||]; wsrc = [||] }
  else begin
    let wxs = Array.make m 0
    and wys = Array.make m 0
    and wsrc = Array.make m 0 in
    rust_clip_ring_x_drain wxs wys wsrc m;
    { wxs; wys; wsrc }
  end

let commit_clip b pos r =
  let bxs = B.unsafe_xs b and bys = B.unsafe_ys b in
  if r = 0 then false
  else if r > 0 then begin
    Geom.Ints.unsafe_set_len bxs (pos + r);
    Geom.Ints.unsafe_set_len bys (pos + r);
    B.end_part b;
    true
  end
  else begin
    let need = -r in
    let ox = Geom.Ints.unsafe_ensure bxs need in
    let oy = Geom.Ints.unsafe_ensure bys need in
    let written = rust_clip_out_drain ox oy pos in
    Geom.Ints.unsafe_set_len bxs (pos + written);
    Geom.Ints.unsafe_set_len bys (pos + written);
    B.end_part b;
    true
  end

let finish_ring r (c : C.t) (w : work) b =
  let wn = Array.length w.wxs in
  if wn = 0 then false
  else begin
    let bxs = B.unsafe_xs b and bys = B.unsafe_ys b in
    let pos = Geom.Ints.length bxs in
    let est = wn + 8 in
    let ox = Geom.Ints.unsafe_ensure bxs est in
    let oy = Geom.Ints.unsafe_ensure bys est in
    let res =
      rust_clip_ring_y_finish c.xs c.ys w.wxs w.wys w.wsrc r ox oy pos
    in
    commit_clip b pos res
  end

let ring r (c : C.t) b =
  let n = C.length c in
  if n < 3 then false
  else begin
    let bxs = B.unsafe_xs b and bys = B.unsafe_ys b in
    let pos = Geom.Ints.length bxs in
    let res =
      if n >= 512 then rust_clip_ring_full_rel c.xs c.ys r
      else begin
        let est = n + 8 in
        let ox = Geom.Ints.unsafe_ensure bxs est in
        let oy = Geom.Ints.unsafe_ensure bys est in
        rust_clip_ring_full c.xs c.ys r ox oy pos
      end
    in
    commit_clip b pos res
  end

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
          let bb =
            if C.length c = 0 then
              { P.xmin = 0; ymin = 0; xmax = -1; ymax = -1 }
            else P.bbox c
          in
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
  if r.xmin <> col.cxmin || r.xmax <> col.cxmax then
    invalid_arg "Clip.polygon_in_column";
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
