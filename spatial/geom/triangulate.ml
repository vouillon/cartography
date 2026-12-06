(* Earcut on integer coordinates. Nodes of the circular doubly linked lists
   live in parallel growable arrays; a node is an int, -1 is "none". *)

module C = Geom.Coords
module P = Predicates

type t =
  { mutable vi : int array (* vertex index in the polygon *)
  ; mutable x : int array
  ; mutable y : int array
  ; mutable prev : int array
  ; mutable next : int array
  ; mutable z : int array
  ; mutable prevz : int array
  ; mutable nextz : int array
  ; mutable count : int
  ; mutable out : Geom.Ints.t
  ; mutable offset : int
  ; mutable hashed : bool
  ; mutable minx : int
  ; mutable miny : int
  ; mutable size : int
  ; mutable budget : int
  }

let grow a n = Array.append a (Array.make (max n 16) (-1))

let ensure_z t cap =
  if Array.length t.z < cap then begin
    let sz = max cap (2 * max 16 (Array.length t.z)) in
    t.z <- Array.make sz 0;
    t.prevz <- Array.make sz (-1);
    t.nextz <- Array.make sz (-1)
  end

let new_node t i x y =
  if t.count = Array.length t.vi then begin
    let n = Array.length t.vi in
    t.vi <- grow t.vi n;
    t.x <- grow t.x n;
    t.y <- grow t.y n;
    t.prev <- grow t.prev n;
    t.next <- grow t.next n;
    if t.hashed then begin
      t.z <- grow t.z n;
      t.prevz <- grow t.prevz n;
      t.nextz <- grow t.nextz n
    end
  end;
  let p = t.count in
  t.count <- p + 1;
  Array.unsafe_set t.vi p i;
  Array.unsafe_set t.x p x;
  Array.unsafe_set t.y p y;
  Array.unsafe_set t.prev p (-1);
  Array.unsafe_set t.next p (-1);
  if t.hashed then begin
    Array.unsafe_set t.z p 0;
    Array.unsafe_set t.prevz p (-1);
    Array.unsafe_set t.nextz p (-1)
  end;
  p

let insert_node t i x y last =
  let p = new_node t i x y in
  if last < 0 then begin
    Array.unsafe_set t.prev p p;
    Array.unsafe_set t.next p p
  end
  else begin
    let nl = Array.unsafe_get t.next last in
    Array.unsafe_set t.next p nl;
    Array.unsafe_set t.prev p last;
    Array.unsafe_set t.prev nl p;
    Array.unsafe_set t.next last p
  end;
  p

let remove_node t p =
  let np = Array.unsafe_get t.next p and pp = Array.unsafe_get t.prev p in
  Array.unsafe_set t.prev np pp;
  Array.unsafe_set t.next pp np;
  if t.hashed then begin
    let pz = Array.unsafe_get t.prevz p and nz = Array.unsafe_get t.nextz p in
    if pz >= 0 then Array.unsafe_set t.nextz pz nz;
    if nz >= 0 then Array.unsafe_set t.prevz nz pz
  end

let equals t a b =
  Array.unsafe_get t.x a = Array.unsafe_get t.x b
  && Array.unsafe_get t.y a = Array.unsafe_get t.y b

let turn t a b c =
  P.orient (Array.unsafe_get t.x a) (Array.unsafe_get t.y a) (Array.unsafe_get t.x b)
    (Array.unsafe_get t.y b) (Array.unsafe_get t.x c) (Array.unsafe_get t.y c)

let emit t a b c =
  Geom.Ints.add t.out (Array.unsafe_get t.vi a + t.offset);
  Geom.Ints.add t.out (Array.unsafe_get t.vi b + t.offset);
  Geom.Ints.add t.out (Array.unsafe_get t.vi c + t.offset)

(* Circular list of ring [k] of [poly], CCW if [ccw], CW otherwise. *)
let linked_list t (poly : Geom.Polygon.t) k ccw =
  let r = Geom.Polygon.ring poly k in
  let base = poly.rings.(k) and n = C.length r in
  let s = P.ring_sign r in
  let forward = if ccw then s > 0 else s <= 0 in
  let last = ref (-1) in
  if forward then
    for j = 0 to n - 1 do
      last := insert_node t (base + j) (C.x r j) (C.y r j) !last
    done
  else
    for j = n - 1 downto 0 do
      last := insert_node t (base + j) (C.x r j) (C.y r j) !last
    done;
  if !last >= 0 && equals t !last t.next.(!last) then begin
    let l = !last in
    remove_node t l;
    last := t.next.(l)
  end;
  !last

(* Remove duplicate and collinear vertices between [start] and [end_]. *)
let filter_points t start end_ =
  if start < 0 then start
  else begin
    let end_ = ref (if end_ < 0 then start else end_) in
    let p = ref start and continue = ref true in
    while !continue do
      let again = ref false in
      if equals t !p t.next.(!p) || turn t t.prev.(!p) !p t.next.(!p) = 0 then begin
        let q = !p in
        remove_node t q;
        p := t.prev.(q);
        end_ := !p;
        if !p = t.next.(!p) then continue := false else again := true
      end
      else p := t.next.(!p);
      if !continue && (not !again) && !p = !end_ then continue := false
    done;
    !end_
  end

(* z-order of a point: coordinates scaled to 15 bits, bits interleaved. *)
let z_order t x y =
  let spread v =
    let v = (v lor (v lsl 8)) land 0x00FF00FF in
    let v = (v lor (v lsl 4)) land 0x0F0F0F0F in
    let v = (v lor (v lsl 2)) land 0x33333333 in
    (v lor (v lsl 1)) land 0x55555555
  in
  let sx = (x - t.minx) * 32767 / t.size and sy = (y - t.miny) * 32767 / t.size in
  spread sx lor (spread sy lsl 1)

let index_curve t start =
  ensure_z t (Array.length t.vi);
  let nodes = Geom.Ints.create () in
  let p = ref start in
  let continue = ref true in
  while !continue do
    t.z.(!p) <- z_order t t.x.(!p) t.y.(!p);
    Geom.Ints.add nodes !p;
    p := t.next.(!p);
    if !p = start then continue := false
  done;
  let a = Geom.Ints.to_array nodes in
  Array.stable_sort (fun u v -> Int.compare t.z.(u) t.z.(v)) a;
  let n = Array.length a in
  for k = 0 to n - 1 do
    t.prevz.(a.(k)) <- (if k = 0 then -1 else a.(k - 1));
    t.nextz.(a.(k)) <- (if k = n - 1 then -1 else a.(k + 1))
  done

(* p in the closed CCW triangle (a, b, c). *)
let point_in_triangle t a b c p =
  turn t a b p >= 0 && turn t b c p >= 0 && turn t c a p >= 0

let in_triangle_except_first t a b c p = (not (equals t a p)) && point_in_triangle t a b c p

let in_bbox t p x0 y0 x1 y1 = t.x.(p) >= x0 && t.x.(p) <= x1 && t.y.(p) >= y0 && t.y.(p) <= y1
let reflex_or_flat t p = turn t t.prev.(p) p t.next.(p) <= 0

let is_ear t ear =
  let a = t.prev.(ear) and b = ear and c = t.next.(ear) in
  if turn t a b c <= 0 then false
  else begin
    let x0 = min t.x.(a) (min t.x.(b) t.x.(c)) and x1 = max t.x.(a) (max t.x.(b) t.x.(c)) in
    let y0 = min t.y.(a) (min t.y.(b) t.y.(c)) and y1 = max t.y.(a) (max t.y.(b) t.y.(c)) in
    let p = ref t.next.(c) and ok = ref true in
    while !ok && !p <> a do
      if in_bbox t !p x0 y0 x1 y1 && in_triangle_except_first t a b c !p && reflex_or_flat t !p then
        ok := false;
      p := t.next.(!p)
    done;
    !ok
  end

let is_ear_hashed t ear =
  let a = t.prev.(ear) and b = ear and c = t.next.(ear) in
  if turn t a b c <= 0 then false
  else begin
    let x0 = min t.x.(a) (min t.x.(b) t.x.(c)) and x1 = max t.x.(a) (max t.x.(b) t.x.(c)) in
    let y0 = min t.y.(a) (min t.y.(b) t.y.(c)) and y1 = max t.y.(a) (max t.y.(b) t.y.(c)) in
    let minz = z_order t x0 y0 and maxz = z_order t x1 y1 in
    let blocks q =
      q <> a && q <> c && in_bbox t q x0 y0 x1 y1 && in_triangle_except_first t a b c q
      && reflex_or_flat t q
    in
    let p = ref t.prevz.(ear) and n = ref t.nextz.(ear) and ok = ref true in
    while !ok && !p >= 0 && t.z.(!p) >= minz && !n >= 0 && t.z.(!n) <= maxz do
      if blocks !p then ok := false;
      p := t.prevz.(!p);
      if !ok && blocks !n then ok := false;
      n := t.nextz.(!n)
    done;
    while !ok && !p >= 0 && t.z.(!p) >= minz do
      if blocks !p then ok := false;
      p := t.prevz.(!p)
    done;
    while !ok && !n >= 0 && t.z.(!n) <= maxz do
      if blocks !n then ok := false;
      n := t.nextz.(!n)
    done;
    !ok
  end

let intersects t p1 q1 p2 q2 =
  P.segments_intersect t.x.(p1) t.y.(p1) t.x.(q1) t.y.(q1) t.x.(p2) t.y.(p2) t.x.(q2) t.y.(q2)

let locally_inside t a b =
  if turn t t.prev.(a) a t.next.(a) > 0 then turn t a b t.next.(a) <= 0 && turn t a t.prev.(a) b <= 0
  else turn t a b t.prev.(a) > 0 || turn t a t.next.(a) b > 0

(* Is the midpoint of (a, b) inside the polygon? Exact, on doubled
   coordinates. *)
let middle_inside t a b =
  let mx = t.x.(a) + t.x.(b) and my = t.y.(a) + t.y.(b) in
  let p = ref a and inside = ref false and continue = ref true in
  while !continue do
    let q = t.next.(!p) in
    let py = 2 * t.y.(!p) and qy = 2 * t.y.(q) in
    if py > my <> (qy > my) then begin
      let o = P.orient (2 * t.x.(!p)) py (2 * t.x.(q)) qy mx my in
      if (py < qy && o > 0) || (py > qy && o < 0) then inside := not !inside
    end;
    p := q;
    if !p = a then continue := false
  done;
  !inside

let intersects_polygon t a b =
  let p = ref a and found = ref false and continue = ref true in
  while !continue do
    let q = t.next.(!p) in
    t.budget <- t.budget - 1;
    if t.vi.(!p) <> t.vi.(a) && t.vi.(q) <> t.vi.(a) && t.vi.(!p) <> t.vi.(b) && t.vi.(q) <> t.vi.(b)
       && intersects t !p q a b
    then begin
      found := true;
      continue := false
    end;
    p := q;
    if !p = a then continue := false
  done;
  !found

let is_valid_diagonal t a b =
  t.vi.(t.next.(a)) <> t.vi.(b)
  && t.vi.(t.prev.(a)) <> t.vi.(b)
  && (not (intersects_polygon t a b))
  && ((locally_inside t a b && locally_inside t b a && middle_inside t a b
      && (turn t t.prev.(a) a t.prev.(b) <> 0 || turn t a t.prev.(b) b <> 0))
     || (equals t a b && turn t t.prev.(a) a t.next.(a) < 0 && turn t t.prev.(b) b t.next.(b) < 0))

(* Link a and b with a bridge: splits one ring in two, or merges a hole
   into the outer ring. Returns b's copy. *)
let split_polygon t a b =
  let a2 = new_node t t.vi.(a) t.x.(a) t.y.(a) and b2 = new_node t t.vi.(b) t.x.(b) t.y.(b) in
  let an = t.next.(a) and bp = t.prev.(b) in
  t.next.(a) <- b;
  t.prev.(b) <- a;
  t.next.(a2) <- an;
  t.prev.(an) <- a2;
  t.next.(b2) <- a2;
  t.prev.(a2) <- b2;
  t.next.(bp) <- b2;
  t.prev.(b2) <- bp;
  b2

let cure_local_intersections t start =
  let p = ref start and start = ref start and continue = ref true in
  while !continue do
    let a = t.prev.(!p) and b = t.next.(t.next.(!p)) in
    if (not (equals t a b)) && intersects t a !p t.next.(!p) b && locally_inside t a b
       && locally_inside t b a
    then begin
      emit t a !p b;
      let q = !p in
      remove_node t q;
      remove_node t t.next.(q);
      p := b;
      start := b
    end;
    p := t.next.(!p);
    if !p = !start then continue := false
  done;
  filter_points t !p (-1)

let rec earcut_linked t ear pass =
  if ear >= 0 then begin
    if pass = 0 && t.hashed then index_curve t ear;
    let ear = ref ear and stop = ref ear and finished = ref false in
    while (not !finished) && t.prev.(!ear) <> t.next.(!ear) do
      let pv = t.prev.(!ear) and nx = t.next.(!ear) in
      if if t.hashed then is_ear_hashed t !ear else is_ear t !ear then begin
        emit t pv !ear nx;
        remove_node t !ear;
        ear := t.next.(nx);
        stop := t.next.(nx)
      end
      else begin
        ear := nx;
        if !ear = !stop then begin
          (match pass with
          | 0 -> earcut_linked t (filter_points t !ear (-1)) 1
          | 1 ->
              let e = cure_local_intersections t (filter_points t !ear (-1)) in
              earcut_linked t e 2
          | _ -> split_earcut t !ear);
          finished := true
        end
      end
    done
  end

and split_earcut t start =
  let a = ref start and finished = ref false in
  while not !finished do
    let b = ref t.next.(t.next.(!a)) in
    while (not !finished) && !b <> t.prev.(!a) do
      if t.budget <= 0 then finished := true
      else if t.vi.(!a) <> t.vi.(!b) && is_valid_diagonal t !a !b then begin
        let c = split_polygon t !a !b in
        let a' = filter_points t !a t.next.(!a) in
        let c' = filter_points t c t.next.(c) in
        earcut_linked t a' 0;
        earcut_linked t c' 0;
        finished := true
      end
      else b := t.next.(!b)
    done;
    if not !finished then begin
      a := t.next.(!a);
      if !a = start then finished := true
    end
  done

let leftmost t start =
  let p = ref start and best = ref start and continue = ref true in
  while !continue do
    if t.x.(!p) < t.x.(!best) || (t.x.(!p) = t.x.(!best) && t.y.(!p) < t.y.(!best)) then best := !p;
    p := t.next.(!p);
    if !p = start then continue := false
  done;
  !best

let sector_contains_sector t m p =
  turn t t.prev.(m) m t.prev.(p) > 0 && turn t t.next.(p) m t.next.(m) > 0

(* Eberly's bridge from the leftmost vertex [hole] of a hole to a visible
   vertex of the outer ring. *)
let find_hole_bridge t hole outer =
  let hx = t.x.(hole) and hy = t.y.(hole) in
  if equals t hole outer then Some outer
  else begin
    let result = ref None and qx = ref neg_infinity and m = ref (-1) and other = ref (-1) in
    let p = ref outer and continue = ref true in
    while !continue do
      let pn = t.next.(!p) in
      if equals t hole pn then begin
        result := Some pn;
        continue := false
      end
      else if hy <= t.y.(!p) && hy >= t.y.(pn) && t.y.(pn) <> t.y.(!p) then begin
        (* Downward edge crossing the ray's line: the crossing is at or left
           of the hole vertex iff the hole vertex is not right of the edge. *)
        let o = turn t !p pn hole in
        if o >= 0 then begin
          let xf =
            float_of_int t.x.(!p)
            +. float_of_int (hy - t.y.(!p))
               *. float_of_int (t.x.(pn) - t.x.(!p))
               /. float_of_int (t.y.(pn) - t.y.(!p))
          in
          if o = 0 then begin
            (* The hole touches this edge: bridge to its left endpoint. *)
            result := Some (if t.x.(!p) < t.x.(pn) then !p else pn);
            continue := false
          end
          else if xf > !qx then begin
            qx := xf;
            if t.x.(!p) < t.x.(pn) then begin
              m := !p;
              other := pn
            end
            else begin
              m := pn;
              other := !p
            end
          end
        end
      end;
      p := pn;
      if !p = outer then continue := false
    done;
    match !result with
    | Some _ as r -> r
    | None when !m < 0 -> None
    | None ->
        let m0 = !m and o = !other in
        let mx = t.x.(m0) and my = t.y.(m0) in
        (* Exact test of p in the triangle (hole, ray crossing I, m0). I lies
           on the edge (o, m0) at height hy, strictly left of the hole. *)
        let i_is_m = my = hy in
        let in_tri p =
          let py = t.y.(p) in
          let o_im = if i_is_m then 0 else turn t m0 o p in
          (* orient(m0, I, p) = orient(m0, o, p); orient(I, m0, p) = -that *)
          let horiz = Int.compare py hy in
          if hy < my then
            (* triangle (hole, m0, I) *)
            turn t hole m0 p >= 0 && o_im >= 0 && horiz >= 0
          else
            (* triangle (I, m0, hole) *)
            -o_im >= 0 && turn t m0 hole p >= 0 && -horiz >= 0
        in
        let tan_num = ref 1 and tan_den = ref 0 (* +infinity *) in
        let best = ref m0 and p = ref m0 and continue = ref true in
        while !continue do
          let px = t.x.(!p) and py = t.y.(!p) in
          if hx >= px && px >= mx && hx <> px && in_tri !p then begin
            let num = abs (hy - py) and den = hx - px in
            let c = P.det_sign num !tan_den !tan_num den in
            if locally_inside t !p hole
               && (c < 0
                  || (c = 0
                     && (px > t.x.(!best) || (px = t.x.(!best) && sector_contains_sector t !best !p))))
            then begin
              best := !p;
              tan_num := num;
              tan_den := den
            end
          end;
          p := t.next.(!p);
          if !p = m0 then continue := false
        done;
        Some !best
  end

let eliminate_hole t hole outer =
  match find_hole_bridge t hole outer with
  | None -> outer
  | Some bridge ->
      let bridge_reverse = split_polygon t bridge hole in
      ignore (filter_points t bridge_reverse t.next.(bridge_reverse));
      filter_points t bridge t.next.(bridge)

let compare_holes t a b =
  let c = Int.compare t.x.(a) t.x.(b) in
  if c <> 0 then c
  else
    let c = Int.compare t.y.(a) t.y.(b) in
    if c <> 0 then c
    else
      let slope p =
        let n = t.next.(p) in
        float_of_int (t.y.(n) - t.y.(p)) /. float_of_int (t.x.(n) - t.x.(p))
      in
      Float.compare (slope a) (slope b)

let empty_out = Geom.Ints.create ~capacity:0 ()

let scratch_dls : t Domain.DLS.key =
  Domain.DLS.new_key (fun () ->
      let cap = 64 in
      { vi = Array.make cap (-1)
      ; x = Array.make cap 0
      ; y = Array.make cap 0
      ; prev = Array.make cap (-1)
      ; next = Array.make cap (-1)
      ; z = [||]
      ; prevz = [||]
      ; nextz = [||]
      ; count = 0
      ; out = empty_out
      ; offset = 0
      ; hashed = false
      ; minx = 0
      ; miny = 0
      ; size = 0
      ; budget = 0
      })

let polygon ?(offset = 0) (poly : Geom.Polygon.t) out =
  let nr = Geom.Polygon.num_rings poly in
  let n = Geom.Polygon.num_vertices poly in
  if nr > 0 then begin
    let base = poly.rings.(0) in
    let r0_len = poly.rings.(1) - base in
    if r0_len >= 3 then begin
      (* Fast zero-allocation exact paths for triangles and strictly convex quads (most OSM buildings). *)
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
        else begin
          let t = Domain.DLS.get scratch_dls in
          t.count <- 0;
          t.out <- out;
          t.offset <- offset;
          t.hashed <- false;
          t.minx <- 0;
          t.miny <- 0;
          t.size <- 0;
          t.budget <- (200 * n) + 100_000;
          let outer = linked_list t poly 0 true in
          if outer >= 0 && t.next.(outer) <> t.prev.(outer) then earcut_linked t outer 0;
          t.out <- empty_out
        end
      end
      else begin
        let cap = n + (2 * nr) + 16 in
        let t = Domain.DLS.get scratch_dls in
        if Array.length t.vi < cap then begin
          let sz = max cap (2 * Array.length t.vi) in
          t.vi <- Array.make sz (-1);
          t.x <- Array.make sz 0;
          t.y <- Array.make sz 0;
          t.prev <- Array.make sz (-1);
          t.next <- Array.make sz (-1)
        end;
        t.count <- 0;
        t.out <- out;
        t.offset <- offset;
        t.hashed <- false;
        t.minx <- 0;
        t.miny <- 0;
        t.size <- 0;
        t.budget <- (200 * n) + 100_000;
        let outer = linked_list t poly 0 true in
        if outer >= 0 && t.next.(outer) <> t.prev.(outer) then begin
          let outer =
            if nr = 1 then outer
            else begin
              let holes = ref [] in
              for k = 1 to nr - 1 do
                if poly.rings.(k + 1) - poly.rings.(k) >= 3 then begin
                  let l = linked_list t poly k false in
                  if l >= 0 then holes := leftmost t l :: !holes
                end
              done;
              let holes = List.stable_sort (compare_holes t) (List.rev !holes) in
              List.fold_left (fun outer h -> eliminate_hole t h outer) outer holes
            end
          in
          if n > 80 then begin
            let b = P.bbox poly.coords in
            t.minx <- b.xmin;
            t.miny <- b.ymin;
            t.size <- max (b.xmax - b.xmin) (b.ymax - b.ymin);
            if t.size > 0 then begin
              ensure_z t (Array.length t.vi);
              for i = 0 to t.count - 1 do
                Array.unsafe_set t.prevz i (-1);
                Array.unsafe_set t.nextz i (-1)
              done;
              t.hashed <- true
            end
          end;
          earcut_linked t outer 0
        end;
        t.out <- empty_out
      end
    end
  end

let indices poly =
  let out = Geom.Ints.create () in
  polygon poly out;
  Geom.Ints.to_array out
