open Bigarray
module Table = Hashtbl.Make (Int)

type roads = { xy : Map_pack.float32s; vertices : Map_pack.int32s }

let bytes r = 4 * (Array1.dim r.xy + Array1.dim r.vertices)

let copy xy first n =
  let dst = Array1.create float32 c_layout (2 * n) in
  Array1.blit (Array1.sub xy (2 * first) (2 * n)) dst;
  dst

(* Both smoothers preserve every input vertex and every break verbatim.
   Coordinates here are still chunk-local, before adding a large origin. *)
let locate (src : Map_pack.float32s) source_first source_count
    (xy : Map_pack.float32s) =
  let vertices = Array1.create int32 c_layout source_count in
  let n = Array1.dim xy / 2 and j = ref 0 in
  for i = 0 to source_count - 1 do
    let p = 2 * (source_first + i) in
    while
      !j < n
      && not
           (Float.equal src.{p} xy.{2 * !j}
           && Float.equal src.{p + 1} xy.{(2 * !j) + 1})
    do
      incr j
    done;
    vertices.{i} <- Int32.of_int !j;
    incr j
  done;
  if !j = n then Some vertices else None

let roads points ~source_first ~source_count ~first ~count =
  let xy = copy points first count in
  Option.map
    (fun vertices -> { xy; vertices })
    (locate points source_first source_count xy)

type t = {
  source : Map_pack.float32s;
  fallback : roads;
  lengths : Map_pack.float32s;  (** {!Dash.arc_lengths} of the fallback. *)
  starts : int list Table.t;
  seen : unit Table.t;
  replacements : float array option array;
  mutable matched : int;
}

(* The full tier has a 10 cm grid. Allow half a cell plus rounding of
   frame-relative f32 coordinates. A hash hit alone never identifies an edge. *)
let tolerance = 0.12
let key x y = x * 65599 lxor y
let cell x = int_of_float (Float.floor x)

let create source ~points xy =
  if points < 2 then None
  else
    let source = copy source 0 points in
    let xy = copy xy 0 (Array1.dim xy / 2) in
    Option.map
      (fun vertices ->
        let n = Array1.dim xy / 2 in
        let lengths = Array1.create float32 c_layout (2 * n) in
        Dash.arc_lengths xy ~first:0 ~count:n lengths ~pos:0;
        let starts = Table.create points in
        for i = 1 to points - 2 do
          let x = source.{2 * i} and y = source.{(2 * i) + 1} in
          for u = cell (x -. tolerance) to cell (x +. tolerance) do
            for v = cell (y -. tolerance) to cell (y +. tolerance) do
              let k = key u v in
              Table.replace starts k
                (i :: Option.value ~default:[] (Table.find_opt starts k))
            done
          done
        done;
        {
          source;
          fallback = { xy; vertices };
          lengths;
          starts;
          seen = Table.create 8;
          replacements = Array.make (points - 1) None;
          matched = 0;
        })
      (locate source 0 points xy)

let matched t = t.matched

let endpoint t slot =
  let start = slot = 0 in
  Option.map
    (fun line ->
      let i = if start then 0 else Array.length line - 2 in
      (line.(i), line.(i + 1)))
    t.replacements.(if start then 0 else Array.length t.replacements - 1)

(* Clip the displayed span to the projections of the snapped endpoints on
   the source chord. Interior route vertices always need a complete match. *)
let clip x y p q lo hi =
  let step = if p < q then 1 else -1 in
  let ax = x p and ay = y p in
  let dx = x q -. ax and dy = y q -. ay in
  let len2 = (dx *. dx) +. (dy *. dy) in
  let along i = (((x i -. ax) *. dx) +. ((y i -. ay) *. dy)) /. len2 in
  let rec locate i u =
    let j = i + step in
    if j <> q && along j <. u then locate j u
    else
      let a = along i and b = along j in
      let k = if b <=. a then 0. else (u -. a) /. (b -. a) in
      let interp f = f i +. (k *. (f j -. f i)) in
      (i, interp x, interp y)
  in
  let i, x0, y0 = locate p lo and j, x1, y1 = locate p hi in
  let last = 2 * (abs (j - i) + 1) in
  Array.init (last + 2) (function
    | 0 -> x0
    | 1 -> y0
    | k when k = last -> x1
    | k when k = last + 1 -> y1
    | k ->
        let a = i + (step * (k / 2)) in
        if k mod 2 = 0 then x a else y a)

let add_chunk t ~index ~origin_x ~origin_y groups =
  if Table.mem t.seen index then false
  else begin
    Table.add t.seen index ();
    let before = t.matched and last = Array.length t.replacements - 1 in
    let near a b = Float.abs (a -. b) <=. tolerance in
    List.iter
      (fun { xy; vertices } ->
        let n = Array1.dim vertices in
        let at i = Int32.to_int vertices.{i} in
        let x j = xy.{2 * j} +. origin_x
        and y j = xy.{(2 * j) + 1} +. origin_y in
        let store s line =
          t.replacements.(s) <- Some line;
          t.matched <- t.matched + 1
        in
        let try_end s p q =
          let ax = x p and ay = y p and bx = x q and by = y q in
          let dx = bx -. ax and dy = by -. ay in
          let len2 = (dx *. dx) +. (dy *. dy) in
          let project k partial exact =
            let u = t.source.{2 * k} and v = t.source.{(2 * k) + 1} in
            if
              near u (if exact =. 0. then ax else bx)
              && near v (if exact =. 0. then ay else by)
            then exact
            else if not partial then nan
            else
              let f = (((u -. ax) *. dx) +. ((v -. ay) *. dy)) /. len2 in
              if
                f >=. 0. && f <=. 1.
                && near u (ax +. (f *. dx))
                && near v (ay +. (f *. dy))
              then f
              else nan
          in
          if len2 >. 0. then begin
            let lo = project s (s = 0) 0.
            and hi = project (s + 1) (s = last) 1. in
            if lo <. hi then store s (clip x y p q lo hi)
          end
        in
        for i = 0 to n - 1 do
          let p = at i in
          if not (Map_pack.is_break xy.{2 * p}) then begin
            let ax = x p and ay = y p in
            let adjacent f =
              if i + 1 < n && not (Map_pack.is_break xy.{2 * at (i + 1)}) then
                f (at (i + 1));
              if i > 0 && not (Map_pack.is_break xy.{2 * at (i - 1)}) then
                f (at (i - 1))
            in
            (* The first point may be anywhere on its segment. For a route
             of two points neither endpoint need be a vertex. *)
            if
              Option.is_none t.replacements.(0)
              && (last = 0 || (near ax t.source.{2} && near ay t.source.{3}))
            then
              adjacent (fun q ->
                  if Option.is_none t.replacements.(0) then try_end 0 q p);
            match Table.find_opt t.starts (key (cell ax) (cell ay)) with
            | None -> ()
            | Some candidates ->
                List.iter
                  (fun s ->
                    let a = 2 * s in
                    if
                      s > 0
                      && Option.is_none t.replacements.(s)
                      && near ax t.source.{a}
                      && near ay t.source.{a + 1}
                    then
                      adjacent (fun q ->
                          if Option.is_none t.replacements.(s) then
                            if s = last then try_end s p q
                            else if
                              near (x q) t.source.{a + 2}
                              && near (y q) t.source.{a + 3}
                            then
                              let dir = if q > p then 1 else -1 in
                              store s
                                (Array.init
                                   (2 * (abs (p - q) + 1))
                                   (fun k ->
                                     let j = p + (dir * (k / 2)) in
                                     if k mod 2 = 0 then x j else y j))))
                  candidates
          end
        done)
      groups;
    t.matched > before
  end

let polyline t =
  let { xy; vertices } = t.fallback in
  let at i = Int32.to_int vertices.{i} in
  let n = ref 1 in
  Array.iteri
    (fun i span ->
      n :=
        !n
        +
        match span with
        | Some a -> (Array.length a / 2) - 1
        | None -> at (i + 1) - at i)
    t.replacements;
  let dst = Array1.create float32 c_layout (2 * !n) and pos = ref 0 in
  let dist = Array1.create float32 c_layout (2 * !n) in
  let total = t.lengths.{1} in
  let set_dist p s =
    dist.{p} <- s;
    dist.{p + 1} <- total
  in
  Array.iteri
    (fun i span ->
      match span with
      | Some a ->
          (* Replace the shared endpoint too, including when the preceding
           span used its fallback. Never append a connector across a turn. *)
          Array.iteri (fun k x -> dst.{!pos + k} <- x) a;
          let s0 = t.lengths.{2 * at i} and s1 = t.lengths.{2 * at (i + 1)} in
          let m = Array.length a / 2 in
          let along = Array.make m 0. in
          for k = 1 to m - 1 do
            along.(k) <-
              along.(k - 1)
              +. Float.hypot
                   (a.(2 * k) -. a.((2 * k) - 2))
                   (a.((2 * k) + 1) -. a.((2 * k) - 1))
          done;
          let len = along.(m - 1) in
          Array.iteri
            (fun k u ->
              let f = if len >. 0. then u /. len else 0. in
              set_dist (!pos + (2 * k)) (s0 +. (f *. (s1 -. s0))))
            along;
          pos := !pos + Array.length a - 2
      | None ->
          let a = at i and b = at (i + 1) in
          let start = if i = 0 then 0 else 2 in
          for k = start to (2 * (b - a)) + 1 do
            dst.{!pos + k} <- xy.{(2 * a) + k};
            dist.{!pos + k} <- t.lengths.{(2 * a) + k}
          done;
          pos := !pos + (2 * (b - a)))
    t.replacements;
  (dst, dist)
