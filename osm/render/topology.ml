(* Polygons kept valid by the tiers: holes sharing edges merged, and Douglas–Peucker
   results repaired. See topology.mli. *)

module Pr = Spatial_geom.Predicates

type ring = int array * int array

(* ---- Validity ---- *)

(* Two different rings of a polygon meeting (touching or crossing), [None]: undecided
   within the work budget (pairs of edges examined, [64 n + 1024]). A sweep over the edges
   sorted by their smallest [x], each compared with the earlier ones whose [x] range
   reaches it; edges of the same ring are not compared. *)
let rings_meet (rings : ring array) =
  let n = Array.fold_left (fun n (xs, _) -> n + Array.length xs) 0 rings in
  let er = Array.make n 0 and ea = Array.make n 0 and eb = Array.make n 0 in
  let ex = Array.make (2 * n) 0 and ey = Array.make (2 * n) 0 in
  let x0 = Array.make n 0 and x1 = Array.make n 0 and y0 = Array.make n 0 and y1 = Array.make n 0 in
  let e = ref 0 in
  Array.iteri
    (fun r (xs, ys) ->
      let m = Array.length xs in
      for i = 0 to m - 1 do
        let j = if i = m - 1 then 0 else i + 1 in
        let k = !e in
        er.(k) <- r;
        ea.(k) <- 2 * k;
        eb.(k) <- (2 * k) + 1;
        ex.(2 * k) <- xs.(i);
        ey.(2 * k) <- ys.(i);
        ex.((2 * k) + 1) <- xs.(j);
        ey.((2 * k) + 1) <- ys.(j);
        x0.(k) <- min xs.(i) xs.(j);
        x1.(k) <- max xs.(i) xs.(j);
        y0.(k) <- min ys.(i) ys.(j);
        y1.(k) <- max ys.(i) ys.(j);
        incr e
      done)
    rings;
  let order = Array.init n Fun.id in
  Array.sort (fun a b -> Int.compare x0.(a) x0.(b)) order;
  let active = Array.make n 0 and m = ref 0 and budget = ref ((64 * n) + 1024) in
  let exception Found of bool option in
  try
    Array.iter
      (fun k ->
        let w = ref 0 in
        for i = 0 to !m - 1 do
          let f = active.(i) in
          if x1.(f) >= x0.(k) then begin
            active.(!w) <- f;
            incr w;
            if er.(f) <> er.(k) && y1.(f) >= y0.(k) && y0.(f) <= y1.(k) then begin
              decr budget;
              if !budget < 0 then raise (Found None);
              if Pr.segments_intersect ex.(ea.(f)) ey.(ea.(f)) ex.(eb.(f)) ey.(eb.(f)) ex.(ea.(k)) ey.(ea.(k)) ex.(eb.(k)) ey.(eb.(k))
              then raise (Found (Some true))
            end
          end
        done;
        m := !w;
        active.(!m) <- k;
        incr m)
      order;
    Some false
  with Found r -> r

(* Where a point is against a ring (vertices [idx.(0 .. m - 1)] of [xs], [ys]): 1 inside, 0
   on the boundary, -1 outside. Crossing number, half-open on [y], exact orientation. *)
let locate xs ys idx m px py =
  let inside = ref false and boundary = ref false and i = ref 0 in
  while (not !boundary) && !i < m do
    let a = idx.(!i) and b = idx.(if !i + 1 = m then 0 else !i + 1) in
    let ax = xs.(a) and ay = ys.(a) and bx = xs.(b) and by = ys.(b) in
    if Pr.on_segment px py ax ay bx by then boundary := true
    else if ay > py <> (by > py) then begin
      let o = Pr.orient ax ay bx by px py in
      if (ay < by && o > 0) || (ay > by && o < 0) then inside := not !inside
    end;
    incr i
  done;
  if !boundary then 0 else if !inside then 1 else -1

(* Intervals [lo.(i), hi.(i)] (on y) bucketed by bands of equal height, for the intervals
   that may hold a given y: those of its band. The height is such that there are at most
   4 n entries and 2 n + 1 bands. *)
module Bands = struct
  type t = { ylo : int; h : int; nb : int; start : int array; items : int array }

  let build lo hi n =
    if n = 0 then { ylo = 0; h = 1; nb = 0; start = [| 0 |]; items = [||] }
    else begin
      let ylo = ref max_int and yhi = ref min_int and span = ref 0 in
      for i = 0 to n - 1 do
        ylo := min !ylo lo.(i);
        yhi := max !yhi hi.(i);
        span := !span + (hi.(i) - lo.(i))
      done;
      let ylo = !ylo in
      let h = 1 + max (!span / (2 * n)) ((!yhi - ylo) / (2 * n)) in
      let nb = ((!yhi - ylo) / h) + 1 in
      let start = Array.make (nb + 1) 0 in
      for i = 0 to n - 1 do
        for b = (lo.(i) - ylo) / h to (hi.(i) - ylo) / h do
          start.(b + 1) <- start.(b + 1) + 1
        done
      done;
      for b = 1 to nb do
        start.(b) <- start.(b) + start.(b - 1)
      done;
      let fill = Array.sub start 0 nb and items = Array.make start.(nb) 0 in
      for i = 0 to n - 1 do
        for b = (lo.(i) - ylo) / h to (hi.(i) - ylo) / h do
          items.(fill.(b)) <- i;
          fill.(b) <- fill.(b) + 1
        done
      done;
      { ylo; h; nb; start; items }
    end

  let iter t y f =
    let d = y - t.ylo in
    if d >= 0 && d / t.h < t.nb then
      let b = d / t.h in
      for k = t.start.(b) to t.start.(b + 1) - 1 do
        f t.items.(k)
      done
end

(* {!locate} against one ring, for many points: its edges in bands. *)
type locator = { lxs : int array; lys : int array; lidx : int array; lm : int; bands : Bands.t }

let locator xs ys idx m =
  let lo = Array.make m 0 and hi = Array.make m 0 in
  for i = 0 to m - 1 do
    let a = idx.(i) and b = idx.(if i + 1 = m then 0 else i + 1) in
    lo.(i) <- min ys.(a) ys.(b);
    hi.(i) <- max ys.(a) ys.(b)
  done;
  { lxs = xs; lys = ys; lidx = idx; lm = m; bands = Bands.build lo hi m }

(* As {!locate}: only the edges whose [y] range holds [py] count, and those are in its band. *)
let locate_in l px py =
  let inside = ref false and boundary = ref false in
  Bands.iter l.bands py (fun i ->
      if not !boundary then begin
        let a = l.lidx.(i) and b = l.lidx.(if i + 1 = l.lm then 0 else i + 1) in
        let ax = l.lxs.(a) and ay = l.lys.(a) and bx = l.lxs.(b) and by = l.lys.(b) in
        if Pr.on_segment px py ax ay bx by then boundary := true
        else if ay > py <> (by > py) then begin
          let o = Pr.orient ax ay bx by px py in
          if (ay < by && o > 0) || (ay > by && o < 0) then inside := not !inside
        end
      end);
  if !boundary then 0 else if !inside then 1 else -1

(* Where the first vertex of every hole is, against the outer ring and against the holes
   whose box holds it: [f r q w] for hole [r], ring [q] ([0]: the outer ring) and [w] as
   {!locate}, called for [q = 0] and for every hole [q <> r] whose box holds the vertex
   (outside the others). Rings are [idx.(k)] of [xs], [ys]; a ring's locator is built
   when it is first asked about a point (a ring of few vertices is walked instead). Near
   linear: no hole is compared with every other one. *)
let hole_places xs ys (idx : int array array) f =
  let nr = Array.length idx in
  if nr > 1 then begin
    let x0 = Array.make nr 0 and x1 = Array.make nr 0 and y0 = Array.make nr 0 and y1 = Array.make nr 0 in
    Array.iteri
      (fun q k ->
        let a = ref max_int and b = ref min_int and c = ref max_int and d = ref min_int in
        Array.iter
          (fun v ->
            a := min !a xs.(v);
            b := max !b xs.(v);
            c := min !c ys.(v);
            d := max !d ys.(v))
          k;
        x0.(q) <- !a;
        x1.(q) <- !b;
        y0.(q) <- !c;
        y1.(q) <- !d)
      idx;
    let locs = Array.make nr None in
    let where q px py =
      let k = idx.(q) in
      let m = Array.length k in
      if m <= 32 then locate xs ys k m px py
      else
        let l =
          match locs.(q) with
          | Some l -> l
          | None ->
              let l = locator xs ys k m in
              locs.(q) <- Some l;
              l
        in
        locate_in l px py
    in
    (* The holes' boxes in bands, by their [y] range. *)
    let holes = Bands.build (Array.sub y0 1 (nr - 1)) (Array.sub y1 1 (nr - 1)) (nr - 1) in
    for r = 1 to nr - 1 do
      let p = idx.(r).(0) in
      let px = xs.(p) and py = ys.(p) in
      f r 0 (where 0 px py);
      Bands.iter holes py (fun i ->
          let q = i + 1 in
          if q <> r && x0.(q) <= px && px <= x1.(q) && y0.(q) <= py && py <= y1.(q) then f r q (where q px py))
    done
  end

(* Consecutive repeated vertices removed, and the closing one. *)
let distinct (xs, ys) =
  let n = Array.length xs in
  let k = Array.make n 0 and m = ref 0 in
  for i = 0 to n - 1 do
    if !m = 0 || xs.(k.(!m - 1)) <> xs.(i) || ys.(k.(!m - 1)) <> ys.(i) then begin
      k.(!m) <- i;
      incr m
    end
  done;
  let m = if !m > 1 && xs.(k.(0)) = xs.(k.(!m - 1)) && ys.(k.(0)) = ys.(k.(!m - 1)) then !m - 1 else !m in
  (Array.init m (fun i -> xs.(k.(i))), Array.init m (fun i -> ys.(k.(i))))

(* Hole [r]'s first vertex strictly inside ring 0 and strictly outside every other hole. *)
let nesting_ok (rings : ring array) =
  let n = Array.fold_left (fun n (xs, _) -> n + Array.length xs) 0 rings in
  let xs = Array.make n 0 and ys = Array.make n 0 and o = ref 0 in
  let idx =
    Array.map
      (fun (rx, ry) ->
        let m = Array.length rx in
        Array.blit rx 0 xs !o m;
        Array.blit ry 0 ys !o m;
        let k = Array.init m (fun i -> !o + i) in
        o := !o + m;
        k)
      rings
  in
  let ok = ref true in
  hole_places xs ys idx (fun _ q w -> if (q = 0 && w <> 1) || (q > 0 && w <> -1) then ok := false);
  !ok

let valid (rings : ring array) =
  let rings = Array.map distinct rings in
  Array.for_all (fun (xs, _) -> Array.length xs >= 3) rings
  && Array.for_all (fun (xs, ys) -> Pr.ring_self_intersects_arrays xs ys (Array.length xs) = Some false) rings
  && (Array.length rings < 2 || (rings_meet rings = Some false && nesting_ok rings))

(* ---- Merging rings that share edges ---- *)

type merge = Unchanged | Merged of ring array | Refused

(* A vertex as one int: the pair of coordinates, injective for 32-bit longitudes and
   31-bit latitudes (wrapping into the sign bit is fine: only equality is used). *)
let key x y = ((x + 0x8000_0000) lsl 31) lor (y + 0x4000_0000)

let cross ax ay bx by = Pr.det_sign ax by ay bx

module Edge_tbl = Hashtbl.Make (struct
  type t = int * int

  let equal (a, b) (c, d) = a = c && b = d
  let hash (a, b) = Hashtbl.hash (a * 31 + b)
end)

module Int_tbl = Hashtbl.Make (Int)

let merge_shared_edges (rings : ring array) =
  let nr = Array.length rings in
  if nr < 2 then Unchanged
  else begin
    (* A vertex of two different rings, else nothing to merge. *)
    let total = Array.fold_left (fun n (xs, _) -> n + Array.length xs) 0 rings in
    let keys = Array.make total 0 and owner = Array.make total 0 in
    let p = ref 0 in
    Array.iteri
      (fun r (xs, ys) ->
        Array.iteri
          (fun i x ->
            keys.(!p) <- key x ys.(i);
            owner.(!p) <- r;
            incr p)
          xs)
      rings;
    let order = Array.init total Fun.id in
    Array.sort (fun a b -> Int.compare keys.(a) keys.(b)) order;
    let shared = ref false in
    for i = 1 to total - 1 do
      if keys.(order.(i)) = keys.(order.(i - 1)) && owner.(order.(i)) <> owner.(order.(i - 1)) then shared := true
    done;
    if not !shared then Unchanged
    else begin
      (* Rings oriented with the polygon on their left: the outer ring counter-clockwise,
         the holes clockwise (as assembly makes them; the rings not merged are returned as
         given). *)
      let original = rings in
      let rings =
        Array.mapi
          (fun r ((xs, ys) as ring) ->
            let s = Pr.ring_sign_arrays xs ys (Array.length xs) in
            let want = if r = 0 then 1 else -1 in
            if s = want || s = 0 then ring
            else
              let n = Array.length xs in
              (Array.init n (fun i -> xs.(n - 1 - i)), Array.init n (fun i -> ys.(n - 1 - i))))
          rings
      in
      if Array.exists (fun (xs, ys) -> Pr.ring_sign_arrays xs ys (Array.length xs) = 0) rings then Refused
      else begin
        (* Directed edges, numbered ring by ring. *)
        let first = Array.make (nr + 1) 0 in
        Array.iteri (fun r (xs, _) -> first.(r + 1) <- first.(r) + Array.length xs) rings;
        let m = first.(nr) in
        let ering = Array.make m 0 and ex0 = Array.make m 0 and ey0 = Array.make m 0 in
        let ex1 = Array.make m 0 and ey1 = Array.make m 0 in
        Array.iteri
          (fun r (xs, ys) ->
            let n = Array.length xs in
            for i = 0 to n - 1 do
              let e = first.(r) + i and j = if i = n - 1 then 0 else i + 1 in
              ering.(e) <- r;
              ex0.(e) <- xs.(i);
              ey0.(e) <- ys.(i);
              ex1.(e) <- xs.(j);
              ey1.(e) <- ys.(j)
            done)
          rings;
        let tbl = Edge_tbl.create 64 in
        let k0 e = key ex0.(e) ey0.(e) and k1 e = key ex1.(e) ey1.(e) in
        let exception Refuse in
        try
          for e = 0 to m - 1 do
            let k = (k0 e, k1 e) in
            (* The same edge twice in the same direction: overlapping rings. *)
            if Edge_tbl.mem tbl k then raise Refuse;
            Edge_tbl.add tbl k e
          done;
          (* Each edge cancelled against its reverse in another ring; rings joined. *)
          let parent = Array.init nr Fun.id in
          let rec find r = if parent.(r) = r then r else find parent.(r) in
          let gone = Array.make m false and any = ref false in
          for e = 0 to m - 1 do
            if not gone.(e) then
              match Edge_tbl.find_opt tbl (k1 e, k0 e) with
              | Some f when not gone.(f) ->
                  (* An edge walked there and back by one ring: a spike. *)
                  if ering.(f) = ering.(e) then raise Refuse;
                  gone.(e) <- true;
                  gone.(f) <- true;
                  any := true;
                  let a = find ering.(e) and b = find ering.(f) in
                  if a <> b then parent.(max a b) <- min a b
              | _ -> ()
          done;
          if not !any then Unchanged
          else begin
            let comp = Array.init nr find in
            let size = Array.make nr 0 in
            Array.iter (fun c -> size.(c) <- size.(c) + 1) comp;
            (* The edges left, by start vertex. *)
            let out = Int_tbl.create 64 in
            for e = 0 to m - 1 do
              if (not gone.(e)) && size.(comp.(ering.(e))) > 1 then Int_tbl.add out (k0 e) e
            done;
            (* The successor of each edge left: at its end vertex, the edge leaving it with
               the smallest counter-clockwise turn from the way back (the same direction
               last). The sectors outside the polygon (holes, outside) are kept apart: two
               holes touching at a point stay two rings; an outer ring pinched at a point
               is one ring touching itself there. *)
            let succ = Array.make m (-1) and taken = Array.make m false in
            for e = 0 to m - 1 do
              if (not gone.(e)) && size.(comp.(ering.(e))) > 1 then begin
                let vx = ex1.(e) and vy = ey1.(e) in
                let rx = ex0.(e) - vx and ry = ey0.(e) - vy in
                let half f =
                  let dx = ex1.(f) - vx and dy = ey1.(f) - vy in
                  let c = cross rx ry dx dy in
                  if c > 0 then 0
                  else if c < 0 then 1
                  else if Pr.det_sign rx dx (-ry) dy < 0 then 1 (* rx dx + ry dy < 0: the way back's opposite *)
                  else 2
                in
                let before f g =
                  let hf = half f and hg = half g in
                  if hf <> hg then hf < hg
                  else hf < 2 && cross (ex1.(f) - vx) (ey1.(f) - vy) (ex1.(g) - vx) (ey1.(g) - vy) > 0
                in
                let best =
                  List.fold_left
                    (fun b f -> if b < 0 || before f b then f else b)
                    (-1)
                    (List.filter (fun f -> comp.(ering.(f)) = comp.(ering.(e))) (Int_tbl.find_all out (key vx vy)))
                in
                if best < 0 || taken.(best) then raise Refuse;
                taken.(best) <- true;
                succ.(e) <- best
              end
            done;
            (* The cycles, each from its first edge. *)
            let seen = Array.make m false in
            let cycles = Array.make nr [] in
            for e = 0 to m - 1 do
              if (not gone.(e)) && size.(comp.(ering.(e))) > 1 && not seen.(e) then begin
                let xs = ref [] and ys = ref [] and f = ref e in
                while not seen.(!f) do
                  seen.(!f) <- true;
                  xs := ex0.(!f) :: !xs;
                  ys := ey0.(!f) :: !ys;
                  f := succ.(!f)
                done;
                if !f <> e then raise Refuse;
                let c = comp.(ering.(e)) in
                cycles.(c) <- (Array.of_list (List.rev !xs), Array.of_list (List.rev !ys)) :: cycles.(c)
              end
            done;
            let sign (xs, ys) = Pr.ring_sign_arrays xs ys (Array.length xs) in
            (* The outer ring's component must give one counter-clockwise ring (the new
               outer ring) and clockwise ones; a component of holes only clockwise ones (a
               counter-clockwise one would be an island inside the merged hole). *)
            let outer = ref original.(0) and holes = ref [] in
            for r = 0 to nr - 1 do
              let c = comp.(r) in
              if size.(c) = 1 then (if r > 0 then holes := original.(r) :: !holes)
              else if c = r then begin
                let cs = List.rev cycles.(c) in
                let ccw = List.filter (fun x -> sign x > 0) cs and cw = List.filter (fun x -> sign x < 0) cs in
                if List.length ccw + List.length cw <> List.length cs then raise Refuse;
                if c = 0 then begin
                  match ccw with [ o ] -> outer := o | _ -> raise Refuse
                end
                else if ccw <> [] then raise Refuse;
                holes := List.rev_append cw !holes
              end
            done;
            Merged (Array.of_list (!outer :: List.rev !holes))
          end
        with Refuse -> Refused
      end
    end
  end

(* ---- Repairing a simplified polygon ---- *)

type polygon = { rings : int array; px : int array; py : int array; ox : int array; oy : int array }

(* Squared distance from vertex [p] to the segment [a, b] in the simplification's
   coordinates ([px], [py]), as the Douglas–Peucker kernel computes it. *)
let dist2 t p a b =
  let ax = t.px.(a) and ay = t.py.(a) in
  let dx = float (t.px.(b) - ax) and dy = float (t.py.(b) - ay) in
  let qx = float (t.px.(p) - ax) and qy = float (t.py.(p) - ay) in
  let d2 = (dx *. dx) +. (dy *. dy) and s = (dx *. qx) +. (dy *. qy) in
  if d2 = 0. || s <= 0. then (qx *. qx) +. (qy *. qy)
  else if s >= d2 then
    let ux = qx -. dx and uy = qy -. dy in
    (ux *. ux) +. (uy *. uy)
  else
    let c = (dx *. qy) -. (dy *. qx) in
    c *. c /. d2

let ring_of t =
  let n = Array.length t.px in
  let r = Array.make n 0 in
  for k = 0 to Array.length t.rings - 2 do
    for v = t.rings.(k) to t.rings.(k + 1) - 1 do
      r.(v) <- k
    done
  done;
  r

(* The vertex after [v] on its ring. *)
let next t ringix v =
  let k = ringix.(v) in
  if v + 1 = t.rings.(k + 1) then t.rings.(k) else v + 1

(* The kept vertex after kept vertex [v] on its ring. *)
let next_kept t ringix keep v =
  let w = ref (next t ringix v) in
  while not keep.(!w) do
    w := next t ringix !w
  done;
  !w

(* Kept vertices of each ring, in order. *)
let kept_rings t keep =
  Array.init
    (Array.length t.rings - 1)
    (fun k ->
      let l = ref [] in
      for v = t.rings.(k + 1) - 1 downto t.rings.(k) do
        if keep.(v) then l := v :: !l
      done;
      Array.of_list !l)

(* The segments in conflict, as their first (kept) vertex: two segments touching or
   crossing (two consecutive ones of a ring: folding back onto each other); every segment
   of a ring of fewer than 3 kept vertices; and when there is no such conflict, for a hole
   whose first vertex is outside the outer ring or inside another hole, the segments of
   that ring whose stretch (the segment and the vertices it replaces) has a box holding
   the vertex. [None] when there is no conflict. Exact; segments found through a grid. *)
let conflicts t ringix keep =
  let ks = kept_rings t keep in
  let nr = Array.length ks in
  let bad = Array.make (Array.length t.px) false and any = ref false in
  let mark v =
    bad.(v) <- true;
    any := true
  in
  Array.iter (fun k -> if Array.length k < 3 then Array.iter mark k) ks;
  let ns = Array.fold_left (fun n k -> n + Array.length k) 0 ks in
  (* Segment s: kept vertex sa.(s) to sb.(s), position sj.(s) of [sn.(s)] in ring sr.(s). *)
  let sa = Array.make ns 0 and sb = Array.make ns 0 and sr = Array.make ns 0 in
  let sj = Array.make ns 0 and sn = Array.make ns 0 in
  let s = ref 0 in
  Array.iteri
    (fun r k ->
      let m = Array.length k in
      Array.iteri
        (fun j v ->
          sa.(!s) <- v;
          sb.(!s) <- k.(if j + 1 = m then 0 else j + 1);
          sr.(!s) <- r;
          sj.(!s) <- j;
          sn.(!s) <- m;
          incr s)
        k)
    ks;
  if ns > 0 then begin
    let ox = t.ox and oy = t.oy in
    let gx0 = ref max_int and gy0 = ref max_int and gx1 = ref min_int and gy1 = ref min_int and len = ref 0 in
    for s = 0 to ns - 1 do
      let a = sa.(s) and b = sb.(s) in
      gx0 := min !gx0 (min ox.(a) ox.(b));
      gx1 := max !gx1 (max ox.(a) ox.(b));
      gy0 := min !gy0 (min oy.(a) oy.(b));
      gy1 := max !gy1 (max oy.(a) oy.(b));
      len := !len + max (abs (ox.(b) - ox.(a))) (abs (oy.(b) - oy.(a)))
    done;
    (* Cells about as large as a segment, at most 2^20 a side. *)
    let extent = max (!gx1 - !gx0) (!gy1 - !gy0) in
    let c = max 1 (max (!len / ns) ((extent lsr 20) + 1)) in
    let ncols = ((!gx1 - !gx0) / c) + 1 and nrows = ((!gy1 - !gy0) / c) + 1 in
    (* Entries (cell, segment) packed in one int when they fit, sorted. *)
    let sbits =
      let b = ref 1 in
      while 1 lsl !b < ns do
        incr b
      done;
      !b
    in
    let packed = (nrows * ncols) lsr (61 - sbits) = 0 in
    let cells = ref (Array.make (2 * ns) 0) and nc = ref 0 in
    let segs = ref (if packed then [||] else Array.make (2 * ns) 0) in
    let add_cell col row s =
      if !nc = Array.length !cells then begin
        let grow a = Array.append a (Array.make (Array.length a) 0) in
        cells := grow !cells;
        if not packed then segs := grow !segs
      end;
      let key = (row * ncols) + col in
      if packed then !cells.(!nc) <- (key lsl sbits) lor s
      else begin
        !cells.(!nc) <- key;
        !segs.(!nc) <- s
      end;
      incr nc
    in
    for s = 0 to ns - 1 do
      let a = sa.(s) and b = sb.(s) in
      let ax = ox.(a) - !gx0 and ay = oy.(a) - !gy0 and bx = ox.(b) - !gx0 and by = oy.(b) - !gy0 in
      let xlo = min ax bx and xhi = max ax bx and ylo = min ay by and yhi = max ay by in
      let c0 = xlo / c and c1 = xhi / c in
      if c0 = c1 then
        for row = ylo / c to yhi / c do
          add_cell c0 row s
        done
      else
        (* Column by column, the rows the segment crosses over the column's closed [x]
           range (one unit of margin): a crossing at a real point of the column is then in
           a cell of both segments. *)
        let slope = float (by - ay) /. float (bx - ax) in
        for col = c0 to c1 do
          let u0 = max xlo (col * c) and u1 = min xhi ((col + 1) * c) in
          let y u = float ay +. (slope *. float (u - ax)) in
          let ya = y u0 and yb = y u1 in
          let lo = max ylo (int_of_float (Float.floor (Float.min ya yb)) - 1) in
          let hi = min yhi (int_of_float (Float.ceil (Float.max ya yb)) + 1) in
          for row = lo / c to hi / c do
            add_cell col row s
          done
        done
    done;
    let n = !nc in
    let cell_of, seg_of =
      if packed then begin
        let a = Array.sub !cells 0 n in
        Array.sort Int.compare a;
        ((fun i -> a.(i) lsr sbits), fun i -> a.(i) land ((1 lsl sbits) - 1))
      end
      else begin
        let ks = !cells and ss = !segs in
        let o = Array.init n Fun.id in
        Array.sort (fun i j -> if ks.(i) <> ks.(j) then Int.compare ks.(i) ks.(j) else Int.compare ss.(i) ss.(j)) o;
        ((fun i -> ks.(o.(i))), fun i -> ss.(o.(i)))
      end
    in
    let adjacent s u =
      sr.(s) = sr.(u)
      &&
      let m = sn.(s) in
      sj.(u) = (if sj.(s) + 1 = m then 0 else sj.(s) + 1) || sj.(s) = if sj.(u) + 1 = m then 0 else sj.(u) + 1
    in
    let test s u =
      if s <> u && not (bad.(sa.(s)) && bad.(sa.(u))) then begin
        let a = sa.(s) and b = sb.(s) and c = sa.(u) and d = sb.(u) in
        let hit =
          if adjacent s u then
            (* Folding back at the shared vertex. *)
            let p, v, q = if b = c then (a, b, d) else (c, a, b) in
            Pr.orient ox.(p) oy.(p) ox.(v) oy.(v) ox.(q) oy.(q) = 0
            && Pr.det_sign (ox.(v) - ox.(p)) (ox.(q) - ox.(v)) (-(oy.(v) - oy.(p))) (oy.(q) - oy.(v)) < 0
          else Pr.segments_intersect ox.(a) oy.(a) ox.(b) oy.(b) ox.(c) oy.(c) ox.(d) oy.(d)
        in
        if hit then begin
          mark a;
          mark c
        end
      end
    in
    let i = ref 0 in
    while !i < n do
      let j = ref (!i + 1) in
      while !j < n && cell_of !j = cell_of !i do
        incr j
      done;
      for p = !i to !j - 1 do
        for q = p + 1 to !j - 1 do
          test (seg_of p) (seg_of q)
        done
      done;
      i := !j
    done;
    (* Nesting, when nothing crosses. *)
    if (not !any) && nr > 1 then begin
      (* Per ring, the boxes of its stretches (a segment and the vertices it replaces), in
         bands; built when the ring is first needed. *)
      let stretches = Array.make nr None in
      let stretch_boxes q =
        match stretches.(q) with
        | Some b -> b
        | None ->
            let k = ks.(q) in
            let m = Array.length k in
            let bx0 = Array.make m 0 and bx1 = Array.make m 0 and by0 = Array.make m 0 and by1 = Array.make m 0 in
            let has = Array.make m false in
            Array.iteri
              (fun j v ->
                let w = k.(if j + 1 = m then 0 else j + 1) in
                by0.(j) <- oy.(v);
                by1.(j) <- oy.(v);
                if next t ringix v <> w then begin
                  has.(j) <- true;
                  let x0 = ref (min ox.(v) ox.(w)) and x1 = ref (max ox.(v) ox.(w)) in
                  let y0 = ref (min oy.(v) oy.(w)) and y1 = ref (max oy.(v) oy.(w)) in
                  let u = ref (next t ringix v) in
                  while !u <> w do
                    x0 := min !x0 ox.(!u);
                    x1 := max !x1 ox.(!u);
                    y0 := min !y0 oy.(!u);
                    y1 := max !y1 oy.(!u);
                    u := next t ringix !u
                  done;
                  bx0.(j) <- !x0;
                  bx1.(j) <- !x1;
                  by0.(j) <- !y0;
                  by1.(j) <- !y1
                end)
              k;
            let b = (Bands.build by0 by1 m, bx0, bx1, by0, by1, has) in
            stretches.(q) <- Some b;
            b
      in
      let pocket q px py =
        (* The segments of ring q whose stretch's box holds the point. *)
        let bands, bx0, bx1, by0, by1, has = stretch_boxes q in
        let found = ref false in
        Bands.iter bands py (fun j ->
            if has.(j) && bx0.(j) <= px && px <= bx1.(j) && by0.(j) <= py && py <= by1.(j) then begin
              mark ks.(q).(j);
              found := true
            end);
        (* Nothing to refine: the source was not nested either; flag the hole whole. *)
        if not !found then Array.iter mark ks.(q)
      in
      hole_places ox oy ks (fun r q w ->
          if (q = 0 && w <> 1) || (q > 0 && w <> -1) then begin
            let p = ks.(r).(0) in
            pocket q ox.(p) oy.(p)
          end)
    end
  end;
  if !any then Some bad else None

(* Douglas–Peucker on the stretch from kept vertex [a] to kept vertex [b] (all the vertices
   between them dropped): the vertices farther than the tolerance kept, recursively. *)
let dp_stretch t ringix keep ~tol2 a b =
  let stack = ref [ (a, b) ] in
  while !stack <> [] do
    match !stack with
    | [] -> ()
    | (u, w) :: rest ->
        stack := rest;
        let best = ref (-1) and best_d = ref (-1.) and v = ref (next t ringix u) in
        while !v <> w do
          let d = dist2 t !v u w in
          if d > tol2 && d > !best_d then begin
            best_d := d;
            best := !v
          end;
          v := next t ringix !v
        done;
        if !best >= 0 then begin
          keep.(!best) <- true;
          stack := (u, !best) :: (!best, w) :: !stack
        end
  done

(* Refines the segment from kept vertex [a]: its dropped vertex farthest from it kept,
   then the two stretches simplified again with the tolerance. [false]: nothing to add
   (an edge of the source). *)
let refine t ringix keep ~tol2 a =
  let b = next_kept t ringix keep a in
  let best = ref (-1) and best_d = ref (-1.) and v = ref (next t ringix a) in
  while !v <> b do
    let d = dist2 t !v a b in
    if d > !best_d then begin
      best_d := d;
      best := !v
    end;
    v := next t ringix !v
  done;
  if !best < 0 then false
  else begin
    keep.(!best) <- true;
    dp_stretch t ringix keep ~tol2 a !best;
    dp_stretch t ringix keep ~tol2 !best b;
    true
  end

type outcome = Valid | Repaired of int | Source_invalid | Stuck

let repair t ~tolerance keep =
  let tol2 = tolerance *. tolerance in
  let ringix = ring_of t in
  let all = Array.make (Array.length t.px) true in
  (* The source: the quick test, then the exact one if that fails. *)
  let source =
    Array.init
      (Array.length t.rings - 1)
      (fun k ->
        let a = t.rings.(k) and n = t.rings.(k + 1) - t.rings.(k) in
        (Array.sub t.ox a n, Array.sub t.oy a n))
  in
  if (not (valid source)) && Option.is_some (conflicts t ringix all) then Source_invalid
  else begin
    let before = Array.fold_left (fun n k -> if k then n + 1 else n) 0 keep in
    let rec loop first =
      match conflicts t ringix keep with
      | None ->
          if first then Valid else Repaired (Array.fold_left (fun n k -> if k then n + 1 else n) 0 keep - before)
      | Some bad ->
          let progress = ref false in
          Array.iteri (fun v b -> if b && keep.(v) && refine t ringix keep ~tol2 v then progress := true) bad;
          if !progress then loop false else Stuck
    in
    loop true
  end
