(* Polygons kept valid by the tiers: holes sharing edges merged, and Douglas–Peucker
   results repaired. See topology.mli. *)

module Pr = Spatial_geom.Predicates

let min (a : int) (b : int) = if a <= b then a else b
let max (a : int) (b : int) = if a >= b then a else b

let int_hash (x : int) =
  let h = x * 0x1e3779b97f4a7c15 in
  h lxor (h lsr 32) land max_int

type ring = int array * int array

(* ---- Validity ---- *)

external rust_rings_meet : ring array -> (int[@untagged])
  = "caml_osmg_rings_meet_byte" "caml_osmg_rings_meet"
[@@noalloc]

external rust_rings_meet_rel : ring array -> int = "caml_osmg_rings_meet_rel"

(* Two different rings of a polygon meeting (touching or crossing), [None]: undecided
   within the work budget (pairs of edges examined, [64 n + 1024]). A sweep over the edges
   sorted by their smallest [x], each compared with the earlier ones whose [x] range
   reaches it; edges of the same ring are not compared. *)
let rings_meet (rings : ring array) =
  let nr = Array.length rings in
  let total = ref 0 in
  for i = 0 to nr - 1 do
    total := !total + Array.length (fst (Array.unsafe_get rings i))
  done;
  let r =
    if !total >= 512 then rust_rings_meet_rel rings else rust_rings_meet rings
  in
  match r with 0 -> Some false | 1 -> Some true | _ -> None

(* Where a point is against a ring (vertices [idx.(0 .. m - 1)] of [xs], [ys]): 1 inside, 0
   on the boundary, -1 outside. Crossing number, half-open on [y], exact orientation. *)
let locate xs ys idx m px py =
  let inside = ref false and boundary = ref false and i = ref 0 in
  while (not !boundary) && !i < m do
    let a = idx.(!i) and b = idx.(if !i + 1 = m then 0 else !i + 1) in
    let ax = xs.(a) and ay = ys.(a) and bx = xs.(b) and by = ys.(b) in
    if Pr.on_segment px py ax ay bx by then boundary := true
    else if not (Bool.equal (ay > py) (by > py)) then begin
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
  type t = {
    ylo : int;
    h : int;
    nb : int;
    start : int array;
    items : int array;
  }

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
type locator = {
  lxs : int array;
  lys : int array;
  lidx : int array;
  lm : int;
  bands : Bands.t;
}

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
        let ax = l.lxs.(a)
        and ay = l.lys.(a)
        and bx = l.lxs.(b)
        and by = l.lys.(b) in
        if Pr.on_segment px py ax ay bx by then boundary := true
        else if not (Bool.equal (ay > py) (by > py)) then begin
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
    let x0 = Array.make nr 0
    and x1 = Array.make nr 0
    and y0 = Array.make nr 0
    and y1 = Array.make nr 0 in
    Array.iteri
      (fun q k ->
        let a = ref max_int
        and b = ref min_int
        and c = ref max_int
        and d = ref min_int in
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
    let holes =
      Bands.build (Array.sub y0 1 (nr - 1)) (Array.sub y1 1 (nr - 1)) (nr - 1)
    in
    for r = 1 to nr - 1 do
      let p = idx.(r).(0) in
      let px = xs.(p) and py = ys.(p) in
      f r 0 (where 0 px py);
      Bands.iter holes py (fun i ->
          let q = i + 1 in
          if
            q <> r
            && x0.(q) <= px
            && px <= x1.(q)
            && y0.(q) <= py
            && py <= y1.(q)
          then f r q (where q px py))
    done
  end

(* Consecutive repeated vertices removed, and the closing one. *)
let distinct ((xs : int array), (ys : int array)) =
  let n = Array.length xs in
  if n <= 1 then (xs, ys)
  else begin
    let ok = ref true in
    let px = ref (Array.unsafe_get xs (n - 1)) in
    let py = ref (Array.unsafe_get ys (n - 1)) in
    let i = ref 0 in
    while !ok && !i < n do
      let x = Array.unsafe_get xs !i and y = Array.unsafe_get ys !i in
      if x = !px && y = !py then ok := false
      else begin
        px := x;
        py := y;
        incr i
      end
    done;
    if !ok then (xs, ys)
    else begin
      let k = Array.make n 0 and m = ref 0 in
      for i = 0 to n - 1 do
        if
          !m = 0
          || Array.unsafe_get xs (Array.unsafe_get k (!m - 1))
             <> Array.unsafe_get xs i
          || Array.unsafe_get ys (Array.unsafe_get k (!m - 1))
             <> Array.unsafe_get ys i
        then begin
          Array.unsafe_set k !m i;
          incr m
        end
      done;
      let m =
        if
          !m > 1
          && Array.unsafe_get xs (Array.unsafe_get k 0)
             = Array.unsafe_get xs (Array.unsafe_get k (!m - 1))
          && Array.unsafe_get ys (Array.unsafe_get k 0)
             = Array.unsafe_get ys (Array.unsafe_get k (!m - 1))
        then !m - 1
        else !m
      in
      ( Array.init m (fun i -> Array.unsafe_get xs (Array.unsafe_get k i)),
        Array.init m (fun i -> Array.unsafe_get ys (Array.unsafe_get k i)) )
    end
  end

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
  hole_places xs ys idx (fun _ q w ->
      if (q = 0 && w <> 1) || (q > 0 && w <> -1) then ok := false);
  !ok

(* Strictly convex simple quadrilateral check in pure OCaml (zero FFI, zero
   allocation). Four strictly same-sign turns guarantee distinct consecutive
   vertices, no spikes, non-zero area, and no self-intersection. *)
let[@inline] is_strictly_convex_4 xs ys =
  let x0 = Array.unsafe_get xs 0 and y0 = Array.unsafe_get ys 0 in
  let x1 = Array.unsafe_get xs 1 and y1 = Array.unsafe_get ys 1 in
  let x2 = Array.unsafe_get xs 2 and y2 = Array.unsafe_get ys 2 in
  let x3 = Array.unsafe_get xs 3 and y3 = Array.unsafe_get ys 3 in
  let dx0 = x1 - x0 and dy0 = y1 - y0 in
  let dx1 = x2 - x1 and dy1 = y2 - y1 in
  let dx2 = x3 - x2 and dy2 = y3 - y2 in
  let dx3 = x0 - x3 and dy3 = y0 - y3 in
  let lim = 1_000_000_000 in
  if
    abs dx0 < lim
    && abs dy0 < lim
    && abs dx1 < lim
    && abs dy1 < lim
    && abs dx2 < lim
    && abs dy2 < lim
    && abs dx3 < lim
    && abs dy3 < lim
  then
    let c0 = (dx0 * dy1) - (dy0 * dx1) in
    let c1 = (dx1 * dy2) - (dy1 * dx2) in
    let c2 = (dx2 * dy3) - (dy2 * dx3) in
    let c3 = (dx3 * dy0) - (dy3 * dx0) in
    (c0 > 0 && c1 > 0 && c2 > 0 && c3 > 0)
    || (c0 < 0 && c1 < 0 && c2 < 0 && c3 < 0)
  else false

let valid (rings : ring array) =
  if Array.length rings = 1 then
    let rxs, rys = Array.unsafe_get rings 0 in
    let rn = Array.length rxs in
    if rn = 3 then
      let x0 = Array.unsafe_get rxs 0 and y0 = Array.unsafe_get rys 0 in
      let x1 = Array.unsafe_get rxs 1 and y1 = Array.unsafe_get rys 1 in
      let x2 = Array.unsafe_get rxs 2 and y2 = Array.unsafe_get rys 2 in
      Pr.orient x0 y0 x1 y1 x2 y2 <> 0
    else if rn = 4 && is_strictly_convex_4 rxs rys then true
    else
      let xs, ys = distinct (rxs, rys) in
      let n = Array.length xs in
      n >= 3
      &&
      match Pr.ring_self_intersects_arrays xs ys n with
      | Some false -> true
      | _ -> false
  else
    let rings = Array.map distinct rings in
    Array.for_all (fun (xs, _) -> Array.length xs >= 3) rings
    && Array.for_all
         (fun (xs, ys) ->
           match Pr.ring_self_intersects_arrays xs ys (Array.length xs) with
           | Some false -> true
           | _ -> false)
         rings
    && (Array.length rings < 2
       || (match rings_meet rings with Some false -> true | _ -> false)
          && nesting_ok rings)

(* ---- Merging rings that share edges ---- *)

type merge = Unchanged | Merged of ring array | Refused

(* A vertex as one int: the pair of coordinates, injective for 32-bit longitudes and
   31-bit latitudes (wrapping into the sign bit is fine: only equality is used). *)
let key x y = ((x + 0x8000_0000) lsl 31) lor (y + 0x4000_0000)
let cross ax ay bx by = Pr.det_sign ax by ay bx

module Edge_tbl = Hashtbl.Make (struct
  type t = int * int

  let equal ((a : int), (b : int)) ((c : int), (d : int)) = a = c && b = d
  let hash (a, b) = int_hash ((a * 31) + b)
end)

module Int_tbl = Hashtbl.Make (struct
  type t = int

  let equal = Int.equal
  let hash = int_hash
end)

let merge_shared_edges (rings : ring array) =
  let nr = Array.length rings in
  if nr < 2 then Unchanged
  else begin
    (* A vertex of two different rings, else nothing to merge. *)
    let total =
      Array.fold_left (fun n (xs, _) -> n + Array.length xs) 0 rings
    in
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
    Int_sort.sort_by_key order keys total;
    let shared = ref false in
    for i = 1 to total - 1 do
      if
        keys.(order.(i)) = keys.(order.(i - 1))
        && owner.(order.(i)) <> owner.(order.(i - 1))
      then shared := true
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
              ( Array.init n (fun i -> xs.(n - 1 - i)),
                Array.init n (fun i -> ys.(n - 1 - i)) ))
          rings
      in
      if
        Array.exists
          (fun (xs, ys) -> Pr.ring_sign_arrays xs ys (Array.length xs) = 0)
          rings
      then Refused
      else begin
        (* Directed edges, numbered ring by ring. *)
        let first = Array.make (nr + 1) 0 in
        Array.iteri
          (fun r (xs, _) -> first.(r + 1) <- first.(r) + Array.length xs)
          rings;
        let m = first.(nr) in
        let ering = Array.make m 0
        and ex0 = Array.make m 0
        and ey0 = Array.make m 0 in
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
              if (not gone.(e)) && size.(comp.(ering.(e))) > 1 then
                Int_tbl.add out (k0 e) e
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
                  else if Pr.det_sign rx dx (-ry) dy < 0 then 1
                    (* rx dx + ry dy < 0: the way back's opposite *)
                  else 2
                in
                let before f g =
                  let hf = half f and hg = half g in
                  if hf <> hg then hf < hg
                  else
                    hf < 2
                    && cross
                         (ex1.(f) - vx)
                         (ey1.(f) - vy)
                         (ex1.(g) - vx)
                         (ey1.(g) - vy)
                       > 0
                in
                let best =
                  List.fold_left
                    (fun b f -> if b < 0 || before f b then f else b)
                    (-1)
                    (List.filter
                       (fun f -> comp.(ering.(f)) = comp.(ering.(e)))
                       (Int_tbl.find_all out (key vx vy)))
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
              if (not gone.(e)) && size.(comp.(ering.(e))) > 1 && not seen.(e)
              then begin
                let xs = ref [] and ys = ref [] and f = ref e in
                while not seen.(!f) do
                  seen.(!f) <- true;
                  xs := ex0.(!f) :: !xs;
                  ys := ey0.(!f) :: !ys;
                  f := succ.(!f)
                done;
                if !f <> e then raise Refuse;
                let c = comp.(ering.(e)) in
                cycles.(c) <-
                  (Array.of_list (List.rev !xs), Array.of_list (List.rev !ys))
                  :: cycles.(c)
              end
            done;
            let sign (xs, ys) = Pr.ring_sign_arrays xs ys (Array.length xs) in
            (* The outer ring's component must give one counter-clockwise ring (the new
               outer ring) and clockwise ones; a component of holes only clockwise ones (a
               counter-clockwise one would be an island inside the merged hole). *)
            let outer = ref original.(0) and holes = ref [] in
            for r = 0 to nr - 1 do
              let c = comp.(r) in
              if size.(c) = 1 then (
                if r > 0 then holes := original.(r) :: !holes)
              else if c = r then begin
                let cs = List.rev cycles.(c) in
                let ccw = List.filter (fun x -> sign x > 0) cs
                and cw = List.filter (fun x -> sign x < 0) cs in
                if List.length ccw + List.length cw <> List.length cs then
                  raise Refuse;
                (if c = 0 then
                   begin match ccw with
                   | [ o ] -> outer := o
                   | _ -> raise Refuse
                   end
                 else match ccw with [] -> () | _ -> raise Refuse);
                holes := List.rev_append cw !holes
              end
            done;
            Merged (Array.of_list (!outer :: List.rev !holes))
          end
        with Refuse -> Refused
      end
    end
  end

(* The pairs of segments [s] (vertex [sa.(s)] to [sb.(s)] of [ox], [oy], [0 <= s < ns])
   that may meet: [test s u] for every two segments in a common cell of a uniform grid
   (cells about as large as a segment), maybe more than once. Every two segments that
   meet are tested. *)
let segment_pairs ox oy sa sb ns test =
  if ns > 0 then begin
    let gx0 = ref max_int
    and gy0 = ref max_int
    and gx1 = ref min_int
    and gy1 = ref min_int
    and len = ref 0 in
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
      let ax = ox.(a) - !gx0
      and ay = oy.(a) - !gy0
      and bx = ox.(b) - !gx0
      and by = oy.(b) - !gy0 in
      let xlo = min ax bx
      and xhi = max ax bx
      and ylo = min ay by
      and yhi = max ay by in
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
    if packed then begin
      let a = !cells in
      Int_sort.sort_range a 0 n;
      let mask = (1 lsl sbits) - 1 in
      let i = ref 0 in
      while !i < n do
        let c0 = Array.unsafe_get a !i lsr sbits in
        let j = ref (!i + 1) in
        while !j < n && Array.unsafe_get a !j lsr sbits = c0 do
          incr j
        done;
        for p = !i to !j - 1 do
          let sp = Array.unsafe_get a p land mask in
          for q = p + 1 to !j - 1 do
            test sp (Array.unsafe_get a q land mask)
          done
        done;
        i := !j
      done
    end
    else begin
      let ks = !cells and ss = !segs in
      let o = Array.init n Fun.id in
      Int_sort.sort_by_key2 o ks ss n;
      let i = ref 0 in
      while !i < n do
        let c0 = Array.unsafe_get ks (Array.unsafe_get o !i) in
        let j = ref (!i + 1) in
        while !j < n && Array.unsafe_get ks (Array.unsafe_get o !j) = c0 do
          incr j
        done;
        for p = !i to !j - 1 do
          let sp = Array.unsafe_get ss (Array.unsafe_get o p) in
          for q = p + 1 to !j - 1 do
            test sp (Array.unsafe_get ss (Array.unsafe_get o q))
          done
        done;
        i := !j
      done
    end
  end

(* ---- Validity on a grid: point contacts allowed ---- *)

(* The vertices of a snapped ring kept by the cleanup, as indices into it: a vertex equal
   to the previous one is dropped, and so is the tip of a spike (a vertex whose two
   neighbours are equal: an edge walked there and back), again until none is left, across
   the ring's closing too. The first vertex of each run of equal ones is kept.
   With [into], each vertex dropped is recorded there as merged into a vertex kept at
   that moment ([into.(i)], an index of the ring): a repeated vertex into the one it
   repeats, a spike's tip and the vertex that closes the spike into the spike's base. *)
let clean ?into (xs : int array) (ys : int array) =
  let n = Array.length xs in
  let k = Array.make n 0 and m = ref 0 in
  let same i j = xs.(i) = xs.(j) && ys.(i) = ys.(j) in
  let merge v w = match into with Some a -> a.(v) <- w | None -> () in
  for i = 0 to n - 1 do
    if !m > 0 && same k.(!m - 1) i then merge i k.(!m - 1)
    else if !m >= 2 && same k.(!m - 2) i then begin
      merge k.(!m - 1) k.(!m - 2);
      merge i k.(!m - 2);
      decr m
    end
    else begin
      k.(!m) <- i;
      incr m
    end
  done;
  let s = ref 0 and changed = ref true in
  while !changed && !m - !s >= 2 do
    changed := false;
    if same k.(!s) k.(!m - 1) then begin
      merge k.(!m - 1) k.(!s);
      decr m;
      changed := true
    end
    else if !m - !s >= 3 && same k.(!m - 2) k.(!s) then begin
      merge k.(!m - 1) k.(!m - 2);
      decr m;
      changed := true
    end
    else if !m - !s >= 3 && same k.(!m - 1) k.(!s + 1) then begin
      merge k.(!s) k.(!s + 1);
      incr s;
      changed := true
    end
  done;
  if !s = 0 && !m = n then k else Array.sub k !s (!m - !s)

let is_clean_ring (xs : int array) (ys : int array) =
  let n = Array.length xs in
  if n <= 1 then true
  else if n = 2 then
    not
      (Array.unsafe_get xs 0 = Array.unsafe_get xs 1
      && Array.unsafe_get ys 0 = Array.unsafe_get ys 1)
  else begin
    let ok = ref true in
    let x_prev = ref (Array.unsafe_get xs (n - 1)) in
    let y_prev = ref (Array.unsafe_get ys (n - 1)) in
    let x_prev2 = ref (Array.unsafe_get xs (n - 2)) in
    let y_prev2 = ref (Array.unsafe_get ys (n - 2)) in
    let i = ref 0 in
    while !ok && !i < n do
      let x = Array.unsafe_get xs !i and y = Array.unsafe_get ys !i in
      if (x = !x_prev && y = !y_prev) || (x = !x_prev2 && y = !y_prev2) then
        ok := false
      else begin
        x_prev2 := !x_prev;
        y_prev2 := !y_prev;
        x_prev := x;
        y_prev := y;
        incr i
      end
    done;
    !ok
  end

let clean_ring_opt xs ys =
  if is_clean_ring xs ys then None else Some (clean xs ys)

let clean_ring xs ys =
  if is_clean_ring xs ys then Array.init (Array.length xs) Fun.id
  else clean xs ys

let clean_ring_into xs ys =
  let n = Array.length xs in
  let into = Array.make n (-1) in
  let kept = clean ~into xs ys in
  (* Positions in [kept]; a vertex dropped follows its merges to a vertex kept (each
     merge is into a vertex kept at the time, dropped later if at all: no cycle). *)
  let pos = Array.make n (-1) in
  Array.iteri (fun j i -> pos.(i) <- j) kept;
  let rec find i = if pos.(i) >= 0 then pos.(i) else find into.(i) in
  (kept, if Array.length kept = 0 then [||] else Array.init n find)

type grid_defect =
  | Degenerate of int
  | Cross of int * int * int * int
  | Overlap of int * int * int * int
  | T_junction of int * int * int * int
  | Interleave of int * int * int * int
  | Nesting of int * int * int * int
  | Contact of int * int * int * int

(* Whether [p] lies on the closed segment [a, b], given [o = orient a b p]. *)
let on_closed o ax ay bx by px py =
  o = 0
  && min ax bx <= px
  && px <= max ax bx
  && min ay by <= py
  && py <= max ay by

let grid_defects xs ys (rings : int array array) f =
  let nr = Array.length rings in
  let ring_xy r =
    ( Array.map (fun v -> xs.(v)) rings.(r),
      Array.map (fun v -> ys.(v)) rings.(r) )
  in
  let live =
    Array.init nr (fun r ->
        let m = Array.length rings.(r) in
        m >= 3
        &&
        let rx, ry = ring_xy r in
        Pr.ring_sign_arrays rx ry m <> 0)
  in
  Array.iteri (fun r l -> if not l then f (Degenerate r)) live;
  let found = ref false in
  let report d =
    (match d with Contact _ -> () | _ -> found := true);
    f d
  in
  (* Segment s: vertex sa.(s) to sb.(s), position sj.(s) of [sn.(s)] in ring sr.(s). *)
  let ns = ref 0 in
  Array.iteri (fun r k -> if live.(r) then ns := !ns + Array.length k) rings;
  let ns = !ns in
  let sa = Array.make ns 0 and sb = Array.make ns 0 and sr = Array.make ns 0 in
  let sj = Array.make ns 0 and sn = Array.make ns 0 in
  let s = ref 0 in
  Array.iteri
    (fun r k ->
      if live.(r) then begin
        let m = Array.length k in
        Array.iteri
          (fun j v ->
            sa.(!s) <- v;
            sb.(!s) <- k.(if j + 1 = m then 0 else j + 1);
            sr.(!s) <- r;
            sj.(!s) <- j;
            sn.(!s) <- m;
            incr s)
          k
      end)
    rings;
  let succ s = if sj.(s) + 1 = sn.(s) then s - sj.(s) else s + 1 in
  let seen = ref None in
  let test s u =
    if s <> u then begin
      let s, u = if s < u then (s, u) else (u, s) in
      let a = sa.(s) and b = sb.(s) and c = sa.(u) and d = sb.(u) in
      let ax = xs.(a) and ay = ys.(a) and bx = xs.(b) and by = ys.(b) in
      let cx = xs.(c) and cy = ys.(c) and dx = xs.(d) and dy = ys.(d) in
      let o1 = Pr.orient ax ay bx by cx cy
      and o2 = Pr.orient ax ay bx by dx dy in
      let o3 = Pr.orient cx cy dx dy ax ay
      and o4 = Pr.orient cx cy dx dy bx by in
      let r1 = sr.(s) and j1 = sj.(s) and r2 = sr.(u) and j2 = sj.(u) in
      let once d =
        let k = (s * ns) + u in
        match !seen with
        | None ->
            let tbl = Int_tbl.create 16 in
            Int_tbl.add tbl k ();
            seen := Some tbl;
            report d
        | Some tbl ->
            if not (Int_tbl.mem tbl k) then begin
              Int_tbl.add tbl k ();
              report d
            end
      in
      if o1 * o2 < 0 && o3 * o4 < 0 then once (Cross (r1, j1, r2, j2))
      else if o1 = 0 && o2 = 0 then begin
        (* Collinear: an overlap of positive length, or one point in common (an end of
           both, a shared vertex: a contact, checked at the vertex). *)
        let key x y = if ax <> bx then x else y in
        let lo1 = min (key ax ay) (key bx by)
        and hi1 = max (key ax ay) (key bx by) in
        let lo2 = min (key cx cy) (key dx dy)
        and hi2 = max (key cx cy) (key dx dy) in
        if max lo1 lo2 < min hi1 hi2 then once (Overlap (r1, j1, r2, j2))
      end
      else if (succ s = u || succ u = s) && sr.(s) = sr.(u) then ()
        (* Consecutive and not collinear: they share their common vertex only. *)
      else begin
        let at_end (px : int) (py : int) (ux : int) (uy : int) (vx : int)
            (vy : int) =
          (px = ux && py = uy) || (px = vx && py = vy)
        in
        let t_at px py o ux uy vx vy =
          on_closed o ux uy vx vy px py && not (at_end px py ux uy vx vy)
        in
        if
          t_at cx cy o1 ax ay bx by || t_at dx dy o2 ax ay bx by
          || t_at ax ay o3 cx cy dx dy || t_at bx by o4 cx cy dx dy
        then once (T_junction (r1, j1, r2, j2))
      end
    end
  in
  segment_pairs xs ys sa sb ns test;
  (* The passes of the rings through every point where two vertices coincide: two passes
     cross there when each separates the other's two directions. *)
  let order = Array.init ns Fun.id in
  let vkey s = key xs.(sa.(s)) ys.(sa.(s)) in
  let keys = Array.init ns vkey in
  Int_sort.sort_by_key order keys ns;
  let prev s = if sj.(s) = 0 then s + sn.(s) - 1 else s - 1 in
  let i = ref 0 in
  while !i < ns do
    let j = ref (!i + 1) in
    while !j < ns && keys.(order.(!j)) = keys.(order.(!i)) do
      incr j
    done;
    if !j - !i > 1 then begin
      let v = sa.(order.(!i)) in
      let px = xs.(v) and py = ys.(v) in
      (* Direction from the point, as a half-turn (0: (0, pi), 1: [pi, 2 pi)) from [a],
         then ordered by orientation. *)
      let half (ax, ay) (x, y) =
        let ux = ax - px and uy = ay - py and wx = x - px and wy = y - py in
        let c = Pr.det_sign ux wy uy wx in
        if c > 0 then 0
        else if c < 0 then 1
        else if Pr.det_sign ux wx (-uy) wy > 0 then -1
        else 1
      in
      let before a p q =
        let hp = half a p and hq = half a q in
        hp < hq
        || (hp = hq && Pr.orient px py (fst p) (snd p) (fst q) (snd q) > 0)
      in
      for p = !i to !j - 1 do
        for q = p + 1 to !j - 1 do
          let s = order.(p) and u = order.(q) in
          let pt v = (xs.(v), ys.(v)) in
          let a = pt sa.(prev s)
          and b = pt sb.(s)
          and c = pt sa.(prev u)
          and d = pt sb.(u) in
          let ha = half a b and hc = half a c and hd = half a d in
          let r1 = sr.(s) and j1 = sj.(s) and r2 = sr.(u) and j2 = sj.(u) in
          (* A direction shared with [a] or [b] is an overlap, found above. *)
          let same x y =
            half a x = half a y
            && Pr.orient px py (fst x) (snd x) (fst y) (snd y) = 0
          in
          if ha >= 0 && hc >= 0 && hd >= 0 && not (same b c || same b d) then
            begin if not (Bool.equal (before a c b) (before a d b)) then
              report (Interleave (r1, j1, r2, j2))
            else report (Contact (r1, j1, r2, j2))
            end
          else report (Contact (r1, j1, r2, j2))
        done
      done
    end;
    i := !j
  done;
  (* Nesting, when nothing else is wrong: the midpoint of each hole's first edge (off every
     other ring, as no edge crosses, overlaps or ends on another) strictly inside the outer
     ring and outside the other holes. Doubled coordinates, the midpoint first. *)
  if (not !found) && nr > 1 && live.(0) then begin
    let lv =
      List.filter (fun r -> live.(r)) (List.init nr Fun.id) |> Array.of_list
    in
    let nl = Array.length lv in
    if nl > 1 then begin
      let total =
        Array.fold_left (fun n r -> n + Array.length rings.(r) + 1) 0 lv
      in
      let x2 = Array.make total 0 and y2 = Array.make total 0 and o = ref 0 in
      let idx =
        Array.map
          (fun r ->
            let k = rings.(r) in
            let m = Array.length k in
            let base = !o in
            x2.(base) <- xs.(k.(0)) + xs.(k.(1));
            y2.(base) <- ys.(k.(0)) + ys.(k.(1));
            for i = 1 to m do
              let v = k.(if i = m then 0 else i) in
              x2.(base + i) <- 2 * xs.(v);
              y2.(base + i) <- 2 * ys.(v)
            done;
            o := base + m + 1;
            Array.init (m + 1) (fun i -> base + i))
          lv
      in
      hole_places x2 y2 idx (fun h q w ->
          if (q = 0 && w <> 1) || (q > 0 && w <> -1) then
            report
              (Nesting (lv.(h), lv.(q), x2.(idx.(h).(0)), y2.(idx.(h).(0)))))
    end
  end

(* Each ring cleaned, as indices of [xs], [ys]. *)
let cleaned (rings : ring array) =
  let total = Array.fold_left (fun n (rx, _) -> n + Array.length rx) 0 rings in
  let xs = Array.make total 0 and ys = Array.make total 0 and o = ref 0 in
  let idx =
    Array.map
      (fun (rx, ry) ->
        let m = Array.length rx in
        Array.blit rx 0 xs !o m;
        Array.blit ry 0 ys !o m;
        let base = !o in
        o := !o + m;
        Array.map (fun i -> base + i) (clean_ring rx ry))
      rings
  in
  (xs, ys, idx)

let valid_on_grid_clean_defects rx ry =
  let n = Array.length rx in
  let exception Invalid in
  let idx = [| Array.init n Fun.id |] in
  try
    grid_defects rx ry idx (function
      | Contact _ | Degenerate _ -> ()
      | _ -> raise Invalid);
    true
  with Invalid -> false

let valid_on_grid_unclean rx ry =
  let kept = clean rx ry in
  let m = Array.length kept in
  let kx =
    Array.init m (fun i -> Array.unsafe_get rx (Array.unsafe_get kept i))
  in
  let ky =
    Array.init m (fun i -> Array.unsafe_get ry (Array.unsafe_get kept i))
  in
  if
    m >= 3
    &&
    match Pr.ring_self_intersects_arrays kx ky m with
    | Some false -> true
    | _ -> false
  then true
  else
    let exception Invalid in
    try
      grid_defects rx ry [| kept |] (function
        | Contact _ | Degenerate _ -> ()
        | _ -> raise Invalid);
      true
    with Invalid -> false

let valid_on_grid (rings : ring array) =
  (* Zero-allocation fast path for single-ring polygons (99%+ of calls). *)
  if Array.length rings = 1 then begin
    let rx, ry = Array.unsafe_get rings 0 in
    let n = Array.length rx in
    if is_clean_ring rx ry then
      if
        n >= 3
        &&
        match Pr.ring_self_intersects_arrays rx ry n with
        | Some false -> true
        | _ -> false
      then true
      else valid_on_grid_clean_defects rx ry
    else valid_on_grid_unclean rx ry
  end
  else begin
    let xs, ys, idx = cleaned rings in
    let exception Invalid in
    (* Valid in the strict sense (the sweeps of {!valid}) implies valid on the grid. *)
    valid
      (Array.map
         (fun k ->
           (Array.map (fun v -> xs.(v)) k, Array.map (fun v -> ys.(v)) k))
         idx)
    ||
      try
        grid_defects xs ys idx (function
          | Contact _ | Degenerate _ -> ()
          | _ -> raise Invalid);
        true
      with Invalid -> false
  end

(* ---- Repairing a simplified polygon ---- *)

type polygon = {
  rings : int array;
  px : int array;
  py : int array;
  ox : int array;
  oy : int array;
}

(* Squared distance from vertex [p] to the segment [a, b] in the simplification's
   coordinates ([px], [py]), as the Douglas–Peucker kernel computes it. *)
let dist2 t p a b =
  let ax = t.px.(a) and ay = t.py.(a) in
  let dx = float (t.px.(b) - ax) and dy = float (t.py.(b) - ay) in
  let qx = float (t.px.(p) - ax) and qy = float (t.py.(p) - ay) in
  let d2 = (dx *. dx) +. (dy *. dy) and s = (dx *. qx) +. (dy *. qy) in
  if d2 =. 0. || s <=. 0. then (qx *. qx) +. (qy *. qy)
  else if s >=. d2 then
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
    let adjacent s u =
      sr.(s) = sr.(u)
      &&
      let m = sn.(s) in
      (sj.(u) = if sj.(s) + 1 = m then 0 else sj.(s) + 1)
      || sj.(s) = if sj.(u) + 1 = m then 0 else sj.(u) + 1
    in
    let test s u =
      if s <> u && not (bad.(sa.(s)) && bad.(sa.(u))) then begin
        let a = sa.(s) and b = sb.(s) and c = sa.(u) and d = sb.(u) in
        let hit =
          if adjacent s u then
            (* Folding back at the shared vertex. *)
            let p, v, q = if b = c then (a, b, d) else (c, a, b) in
            Pr.orient ox.(p) oy.(p) ox.(v) oy.(v) ox.(q) oy.(q) = 0
            && Pr.det_sign
                 (ox.(v) - ox.(p))
                 (ox.(q) - ox.(v))
                 (-(oy.(v) - oy.(p)))
                 (oy.(q) - oy.(v))
               < 0
          else
            Pr.segments_intersect ox.(a) oy.(a) ox.(b) oy.(b) ox.(c) oy.(c)
              ox.(d) oy.(d)
        in
        if hit then begin
          mark a;
          mark c
        end
      end
    in
    segment_pairs ox oy sa sb ns test;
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
            let bx0 = Array.make m 0
            and bx1 = Array.make m 0
            and by0 = Array.make m 0
            and by1 = Array.make m 0 in
            let has = Array.make m false in
            Array.iteri
              (fun j v ->
                let w = k.(if j + 1 = m then 0 else j + 1) in
                by0.(j) <- oy.(v);
                by1.(j) <- oy.(v);
                if next t ringix v <> w then begin
                  has.(j) <- true;
                  let x0 = ref (min ox.(v) ox.(w))
                  and x1 = ref (max ox.(v) ox.(w)) in
                  let y0 = ref (min oy.(v) oy.(w))
                  and y1 = ref (max oy.(v) oy.(w)) in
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
            if
              has.(j)
              && bx0.(j) <= px
              && px <= bx1.(j)
              && by0.(j) <= py
              && py <= by1.(j)
            then begin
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
  let rec go = function
    | [] -> ()
    | (u, w) :: rest ->
        let best = ref (-1)
        and best_d = ref (-1.)
        and v = ref (next t ringix u) in
        while !v <> w do
          let d = dist2 t !v u w in
          if d >. tol2 && d >. !best_d then begin
            best_d := d;
            best := !v
          end;
          v := next t ringix !v
        done;
        if !best >= 0 then begin
          keep.(!best) <- true;
          go ((u, !best) :: (!best, w) :: rest)
        end
        else go rest
  in
  go [ (a, b) ]

(* Refines the segment from kept vertex [a]: its dropped vertex farthest from it kept,
   then the two stretches simplified again with the tolerance. [false]: nothing to add
   (an edge of the source). *)
let refine t ringix keep ~tol2 a =
  let b = next_kept t ringix keep a in
  let best = ref (-1) and best_d = ref (-1.) and v = ref (next t ringix a) in
  while !v <> b do
    let d = dist2 t !v a b in
    if d >. !best_d then begin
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

(* On a grid ([ox], [oy] grid points, consecutive ones maybe equal): the segments in
   conflict in the rings of the vertices kept once cleaned ({!clean_ring}, as the tiers
   clean them after snapping), as the kept vertices to refine: for a segment of a cleaned
   ring, every kept vertex from its start to its end (those the cleanup removed
   included). Conflicts are the defects of {!grid_defects} (contacts allowed; a ring
   cleaned to fewer than 3 vertices or to no area is not one: the tiers drop it); for a
   hole misplaced, the segments of the ring it is found against whose stretch has a box
   holding its test point. *)
let conflicts_grid t ringix keep =
  let ks = kept_rings t keep in
  let ox = t.ox and oy = t.oy in
  let cl =
    Array.map
      (fun k ->
        clean_ring
          (Array.map (fun v -> ox.(v)) k)
          (Array.map (fun v -> oy.(v)) k))
      ks
  in
  let rings = Array.mapi (fun r c -> Array.map (fun p -> ks.(r).(p)) c) cl in
  let bad = Array.make (Array.length t.px) false and any = ref false in
  let mark v =
    bad.(v) <- true;
    any := true
  in
  let mark_seg r j =
    let c = cl.(r) and k = ks.(r) in
    let m = Array.length c and nk = Array.length k in
    let p0 = c.(j) and p1 = if j + 1 = m then c.(0) + nk else c.(j + 1) in
    for p = p0 to p1 - 1 do
      mark k.(p mod nk)
    done
  in
  let mark_vertex r j =
    let m = Array.length cl.(r) in
    mark_seg r (if j = 0 then m - 1 else j - 1);
    mark_seg r j
  in
  let nesting = ref [] in
  grid_defects ox oy rings (function
    | Degenerate _ -> ()
    | Cross (r, j, q, i) | Overlap (r, j, q, i) | T_junction (r, j, q, i) ->
        mark_seg r j;
        mark_seg q i
    | Interleave (r, j, q, i) ->
        mark_vertex r j;
        mark_vertex q i
    | Nesting (h, q, x2, y2) -> nesting := (h, q, x2, y2) :: !nesting
    | Contact _ -> ());
  (* A hole misplaced: the stretches of the ring it is found against whose box (over the
     vertices they replace) holds its test point (doubled coordinates). *)
  let stretches = Array.make (Array.length ks) None in
  let stretch_boxes q =
    match stretches.(q) with
    | Some b -> b
    | None ->
        let k = ks.(q) in
        let m = Array.length k in
        let bx0 = Array.make m 0
        and bx1 = Array.make m 0
        and by0 = Array.make m 0
        and by1 = Array.make m 0 in
        let has = Array.make m false in
        Array.iteri
          (fun j v ->
            let w = k.(if j + 1 = m then 0 else j + 1) in
            by0.(j) <- 2 * oy.(v);
            by1.(j) <- 2 * oy.(v);
            if next t ringix v <> w then begin
              has.(j) <- true;
              let x0 = ref (min ox.(v) ox.(w))
              and x1 = ref (max ox.(v) ox.(w)) in
              let y0 = ref (min oy.(v) oy.(w))
              and y1 = ref (max oy.(v) oy.(w)) in
              let u = ref (next t ringix v) in
              while !u <> w do
                x0 := min !x0 ox.(!u);
                x1 := max !x1 ox.(!u);
                y0 := min !y0 oy.(!u);
                y1 := max !y1 oy.(!u);
                u := next t ringix !u
              done;
              bx0.(j) <- 2 * !x0;
              bx1.(j) <- 2 * !x1;
              by0.(j) <- 2 * !y0;
              by1.(j) <- 2 * !y1
            end)
          k;
        let b = (Bands.build by0 by1 m, bx0, bx1, by0, by1, has) in
        stretches.(q) <- Some b;
        b
  in
  List.iter
    (fun (h, q, x2, y2) ->
      let bands, bx0, bx1, by0, by1, has = stretch_boxes q in
      let found = ref false in
      Bands.iter bands y2 (fun j ->
          if
            has.(j)
            && bx0.(j) <= x2
            && x2 <= bx1.(j)
            && by0.(j) <= y2
            && y2 <= by1.(j)
          then begin
            mark ks.(q).(j);
            found := true
          end);
      (* Nothing to refine: flag both rings whole. *)
      if not !found then begin
        Array.iter mark ks.(h);
        Array.iter mark ks.(q)
      end)
    !nesting;
  if !any then Some bad else None

type outcome = Valid | Repaired of int | Source_invalid | Stuck

(* The vertex before [v] on its ring. *)
let prev t ringix v =
  let k = ringix.(v) in
  if v = t.rings.(k) then t.rings.(k + 1) - 1 else v - 1

let prev_kept t ringix keep v =
  let w = ref (prev t ringix v) in
  while not keep.(!w) do
    w := prev t ringix !w
  done;
  !w

let repair ?(on_grid = false) ?(check_source = true) ?max_rounds t ~tolerance
    keep =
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
  let conflicts = if on_grid then conflicts_grid else conflicts in
  let source_invalid =
    check_source
    &&
    if on_grid then Option.is_some (conflicts t ringix all)
    else (not (valid source)) && Option.is_some (conflicts t ringix all)
  in
  if source_invalid then Source_invalid
  else begin
    let before = Array.fold_left (fun n k -> if k then n + 1 else n) 0 keep in
    let refine_all bad =
      let progress = ref false in
      Array.iteri
        (fun v b ->
          if b && keep.(v) && refine t ringix keep ~tol2 v then progress := true)
        bad;
      !progress
    in
    (* On the grid, the cleanup can remove a stretch whose segments are all edges of the
       source (a spike of kept vertices): when no segment marked can be refined, its
       neighbours are marked too, then every segment of the rings concerned. *)
    let widen bad =
      let wider = Array.copy bad in
      Array.iteri
        (fun v b ->
          if b && keep.(v) then begin
            wider.(next_kept t ringix keep v) <- true;
            wider.(prev_kept t ringix keep v) <- true
          end)
        bad;
      if refine_all wider then true
      else begin
        let rings = Array.make (Array.length t.rings - 1) false in
        Array.iteri (fun v b -> if b then rings.(ringix.(v)) <- true) bad;
        refine_all (Array.mapi (fun v k -> k && rings.(ringix.(v))) keep)
      end
    in
    let rec loop first rounds =
      match conflicts t ringix keep with
      | None ->
          if first then Valid
          else
            Repaired
              (Array.fold_left (fun n k -> if k then n + 1 else n) 0 keep
              - before)
      | Some _
        when match max_rounds with Some m -> rounds >= m | None -> false ->
          Stuck
      | Some bad ->
          if refine_all bad || (on_grid && widen bad) then
            loop false (rounds + 1)
          else Stuck
    in
    loop true 0
  end
