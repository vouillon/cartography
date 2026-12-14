(* Earcut on corpora of polygons, coverage checked exactly.

   1. Fixed inputs (data/*.rings, always run): polygons that once came out covered
      wrongly; each must be covered exactly (no clockwise triangle, the triangles'
      doubled areas adding up to |outer| - sum |holes|).

   2. A directory of JSON polygons ({"outer": [[x, y], ...], "holes": [[[x, y], ...],
      ...]}, coordinates in degrees, rings not closed), named by the environment
      variable OSM_NG_TRI_CORPUS (skipped when unset): the regression polygons of a
      float ear-clipper whose inputs are land cover clipped to tiles by
      Sutherland-Hodgman. Coordinates are rounded to 1e-7 degree. For each polygon:
      the triangulation's coverage, checked exactly, and the defects of its rings,
      both on the rounded integers and on the doubles (exact predicates on the
      doubles scaled by a power of two per axis), so that what rounding does is
      measured too. Prints a summary; with OSM_NG_TRI_CORPUS_VERBOSE=1 one line per
      polygon not covered exactly. Fails only if a polygon whose rings meet at points
      at most (no crossing, no overlapping edges, no hole outside its outer ring, no
      zero-area ring) is not covered exactly, when OSM_NG_TRI_CORPUS_STRICT=1. *)

open Spatial_geom

(* ---------- A minimal JSON reader (objects, arrays, numbers, strings, literals) ---------- *)

type json =
  | Num of float
  | Str of string
  | Arr of json list
  | Obj of (string * json) list
  | Lit

let parse_json s =
  let n = String.length s in
  let i = ref 0 in
  let rec ws () =
    if
      !i < n && (s.[!i] = ' ' || s.[!i] = '\n' || s.[!i] = '\r' || s.[!i] = '\t')
    then (
      incr i;
      ws ())
  in
  let expect c =
    ws ();
    if !i >= n || s.[!i] <> c then
      failwith (Printf.sprintf "json: '%c' expected at %d" c !i);
    incr i
  in
  let rec value () =
    ws ();
    if !i >= n then failwith "json: end of input";
    match s.[!i] with
    | '{' ->
        incr i;
        ws ();
        if s.[!i] = '}' then (
          incr i;
          Obj [])
        else
          let rec fields acc =
            let k =
              match value () with Str k -> k | _ -> failwith "json: key"
            in
            expect ':';
            let v = value () in
            ws ();
            if s.[!i] = ',' then (
              incr i;
              fields ((k, v) :: acc))
            else (
              expect '}';
              Obj (List.rev ((k, v) :: acc)))
          in
          fields []
    | '[' ->
        incr i;
        ws ();
        if s.[!i] = ']' then (
          incr i;
          Arr [])
        else
          let rec items acc =
            let v = value () in
            ws ();
            if s.[!i] = ',' then (
              incr i;
              items (v :: acc))
            else (
              expect ']';
              Arr (List.rev (v :: acc)))
          in
          items []
    | '"' ->
        incr i;
        let b = Buffer.create 16 in
        while s.[!i] <> '"' do
          if s.[!i] = '\\' then (
            Buffer.add_char b s.[!i + 1];
            i := !i + 2)
          else (
            Buffer.add_char b s.[!i];
            incr i)
        done;
        incr i;
        Str (Buffer.contents b)
    | 't' | 'f' | 'n' ->
        while !i < n && s.[!i] >= 'a' && s.[!i] <= 'z' do
          incr i
        done;
        Lit
    | _ ->
        let j = !i in
        while
          !i < n
          &&
          match s.[!i] with
          | '0' .. '9' | '-' | '+' | '.' | 'e' | 'E' -> true
          | _ -> false
        do
          incr i
        done;
        Num (float_of_string (String.sub s j (!i - j)))
  in
  value ()

let ring_of_json = function
  | Arr pts ->
      Array.of_list
        (List.map
           (function
             | Arr [ Num x; Num y ] -> (x, y)
             | _ -> failwith "json: coordinate pair")
           pts)
  | _ -> failwith "json: ring"

let polygon_of_file path =
  let s = In_channel.with_open_bin path In_channel.input_all in
  match parse_json s with
  | Obj fields ->
      let outer = ring_of_json (List.assoc "outer" fields) in
      let holes =
        match List.assoc_opt "holes" fields with
        | Some (Arr hs) -> List.map ring_of_json hs
        | _ -> []
      in
      outer :: holes
  | _ -> failwith "json: object expected"

(* ---------- Exact predicates on integers below 2^55 ---------- *)

(* Sign of a*b - c*d for |a|, |b|, |c|, |d| < 2^56: 28-bit limbs (the low one
   non-negative), the difference normalised so that only its top limb is signed. *)
let det_sign a b c d =
  if abs a lor abs b lor abs c lor abs d < 1 lsl 30 then compare (a * b) (c * d)
  else begin
    let m = (1 lsl 28) - 1 in
    let a1 = a asr 28 and a0 = a land m and b1 = b asr 28 and b0 = b land m in
    let c1 = c asr 28 and c0 = c land m and d1 = d asr 28 and d0 = d land m in
    let h = (a1 * b1) - (c1 * d1) in
    let mid = (a1 * b0) + (a0 * b1) - ((c1 * d0) + (c0 * d1)) in
    let l = (a0 * b0) - (c0 * d0) in
    let mid = mid + (l asr 28) and l = l land m in
    let h = h + (mid asr 28) and mid = mid land m in
    if h <> 0 then compare h 0 else if mid lor l <> 0 then 1 else 0
  end

let orient ax ay bx by cx cy = det_sign (bx - ax) (cy - ay) (by - ay) (cx - ax)

(* Sign of the dot product (b - a) . (c - a). *)
let dot_sign ax ay bx by cx cy = det_sign (bx - ax) (cx - ax) (ay - by) (cy - ay)
let between a b c = if a <= b then a <= c && c <= b else b <= c && c <= a

(* ---------- Defects of a polygon's rings ---------- *)

type defects = {
  mutable consecutive : int;
      (** a vertex equal to the next one (closing included) *)
  mutable repeat : bool;
      (** a ring passes through the same point twice (not consecutively) *)
  mutable self_touch : bool;
      (** a vertex of a ring on an edge of the same ring (not at a vertex) *)
  mutable spike : bool;  (** an edge going back along the previous one *)
  mutable outer_hole : bool;  (** a hole and the outer ring meet at a point *)
  mutable hole_hole : bool;  (** two holes meet at a point *)
  mutable overlap : bool;  (** two edges share a stretch of positive length *)
  mutable cross : bool;  (** two edges cross properly *)
  mutable outside : bool;
      (** a hole not inside the outer ring, or inside another hole *)
  mutable degenerate : bool;
      (** a ring of fewer than 3 distinct points or of zero area *)
  mutable unchecked : bool;  (** coordinates out of the exact range *)
}

let no_defects () =
  {
    consecutive = 0;
    repeat = false;
    self_touch = false;
    spike = false;
    outer_hole = false;
    hole_hole = false;
    overlap = false;
    cross = false;
    outside = false;
    degenerate = false;
    unchecked = false;
  }

(* Only point contacts (and repeated or spike vertices, which are point contacts of a
   ring with itself): what a triangulator splicing at shared points should cover. *)
let point_contacts_only d =
  not (d.overlap || d.cross || d.outside || d.degenerate || d.unchecked)

let is_valid d =
  point_contacts_only d && d.consecutive = 0
  && not (d.repeat || d.self_touch || d.spike || d.outer_hole || d.hole_hole)

let labels d =
  List.filter_map
    (fun (b, s) -> if b then Some s else None)
    [
      (d.consecutive > 0, "consecutive");
      (d.repeat, "repeat");
      (d.self_touch, "self-touch");
      (d.spike, "spike");
      (d.outer_hole, "outer-hole");
      (d.hole_hole, "hole-hole");
      (d.overlap, "overlap");
      (d.cross, "cross");
      (d.outside, "outside");
      (d.degenerate, "degenerate");
      (d.unchecked, "unchecked");
    ]

(* Doubled signed area of a ring, exact when the coordinates are below 2^31. *)
let area2 (xs, ys) = Predicates.signed_area2 (Geom.Coords.of_arrays xs ys)

(* Point in ring (crossing number, exact): -1 outside, 0 on the boundary, 1 inside. *)
let point_in_ring (xs, ys) px py =
  let n = Array.length xs in
  let inside = ref false and boundary = ref false in
  for i = 0 to n - 1 do
    let j = if i + 1 = n then 0 else i + 1 in
    let ax = xs.(i) and ay = ys.(i) and bx = xs.(j) and by = ys.(j) in
    if orient ax ay bx by px py = 0 && between ax bx px && between ay by py then
      boundary := true
    else if ay > py <> (by > py) then begin
      let o = orient ax ay bx by px py in
      if (by > ay && o > 0) || (by < ay && o < 0) then inside := not !inside
    end
  done;
  if !boundary then 0 else if !inside then 1 else -1

(* The rings without consecutive repeated points (closing included). *)
let dedup d (xs, ys) =
  let n = Array.length xs in
  let keep = ref [] in
  for i = n - 1 downto 0 do
    let j = if i + 1 = n then 0 else i + 1 in
    if xs.(i) = xs.(j) && ys.(i) = ys.(j) && n > 1 then
      d.consecutive <- d.consecutive + 1
    else keep := i :: !keep
  done;
  let k = Array.of_list !keep in
  (Array.map (fun i -> xs.(i)) k, Array.map (fun i -> ys.(i)) k)

let classify ~small (rings : (int array * int array) list) =
  let d = no_defects () in
  let limit = 1 lsl 54 in
  if
    List.exists
      (fun (xs, ys) ->
        Array.exists (fun v -> abs v >= limit) xs
        || Array.exists (fun v -> abs v >= limit) ys)
      rings
  then (
    d.unchecked <- true;
    d)
  else begin
    let rings = Array.of_list (List.map (dedup d) rings) in
    Array.iter
      (fun (xs, _) -> if Array.length xs < 3 then d.degenerate <- true)
      rings;
    if small then
      Array.iter
        (fun r ->
          if Array.length (fst r) >= 3 && area2 r = 0 then d.degenerate <- true)
        rings;
    (* spikes and repeated points within a ring *)
    Array.iter
      (fun (xs, ys) ->
        let n = Array.length xs in
        if n >= 3 then begin
          for i = 0 to n - 1 do
            let p = (i + n - 1) mod n and q = (i + 1) mod n in
            if
              orient xs.(p) ys.(p) xs.(i) ys.(i) xs.(q) ys.(q) = 0
              && dot_sign xs.(i) ys.(i) xs.(p) ys.(p) xs.(q) ys.(q) > 0
            then d.spike <- true
          done;
          let pts = Array.init n (fun i -> (xs.(i), ys.(i))) in
          Array.sort compare pts;
          for i = 1 to n - 1 do
            if pts.(i) = pts.(i - 1) then d.repeat <- true
          done
        end)
      rings;
    (* the passes of the rings through each point where they meet: a vertex (its
       neighbours) or the inside of an edge (its ends) *)
    let passes = Hashtbl.create 16 in
    let add_pass x y p =
      Hashtbl.replace passes (x, y)
        (p :: Option.value ~default:[] (Hashtbl.find_opt passes (x, y)))
    in
    (* edge pairs, swept by x *)
    let edges =
      Array.concat
        (Array.to_list
           (Array.mapi
              (fun r (xs, ys) ->
                let n = Array.length xs in
                if n < 3 then [||]
                else
                  Array.init n (fun i ->
                      let j = if i + 1 = n then 0 else i + 1 in
                      ( min xs.(i) xs.(j),
                        r,
                        i,
                        n,
                        xs.(i),
                        ys.(i),
                        xs.(j),
                        ys.(j) )))
              rings))
    in
    Array.sort compare edges;
    let ne = Array.length edges in
    for e = 0 to ne - 1 do
      let _, r1, i1, n1, ax, ay, bx, by = edges.(e) in
      let xmax1 = max ax bx and ymin1 = min ay by and ymax1 = max ay by in
      let f = ref (e + 1) in
      while
        !f < ne
        &&
        let x0, _, _, _, _, _, _, _ = edges.(!f) in
        x0 <= xmax1
      do
        let _, r2, i2, n2, cx, cy, dx, dy = edges.(!f) in
        incr f;
        let adjacent =
          r1 = r2 && (i2 = (i1 + 1) mod n1 || i1 = (i2 + 1) mod n2)
        in
        if (not adjacent) && max cy dy >= ymin1 && min cy dy <= ymax1 then begin
          let o1 = orient ax ay bx by cx cy and o2 = orient ax ay bx by dx dy in
          let o3 = orient cx cy dx dy ax ay and o4 = orient cx cy dx dy bx by in
          if o1 * o2 < 0 && o3 * o4 < 0 then d.cross <- true
          else if o1 = 0 && o2 = 0 then begin
            (* collinear: overlap of positive length, or one point in common *)
            let key x y = if ax <> bx then x else y in
            let lo1 = min (key ax ay) (key bx by)
            and hi1 = max (key ax ay) (key bx by) in
            let lo2 = min (key cx cy) (key dx dy)
            and hi2 = max (key cx cy) (key dx dy) in
            let lo = max lo1 lo2 and hi = min hi1 hi2 in
            if lo < hi then d.overlap <- true
            else if lo = hi then
              begin if r1 <> r2 then
                if r1 = 0 || r2 = 0 then d.outer_hole <- true
                else d.hole_hole <- true
              end
          end
          else begin
            let on px py ux uy vx vy o =
              o = 0 && between ux vx px && between uy vy py
            in
            let touches =
              on cx cy ax ay bx by o1 || on dx dy ax ay bx by o2
              || on ax ay cx cy dx dy o3 || on bx by cx cy dx dy o4
            in
            (* an endpoint inside the other edge: that edge passes through the point *)
            let inner px py ux uy vx vy o =
              on px py ux uy vx vy o
              && not ((px = ux && py = uy) || (px = vx && py = vy))
            in
            if inner cx cy ax ay bx by o1 then add_pass cx cy (ax, ay, bx, by);
            if inner dx dy ax ay bx by o2 then add_pass dx dy (ax, ay, bx, by);
            if inner ax ay cx cy dx dy o3 then add_pass ax ay (cx, cy, dx, dy);
            if inner bx by cx cy dx dy o4 then add_pass bx by (cx, cy, dx, dy);
            if touches then
              begin if r1 = r2 then begin
                (* at a vertex of both: a repeated point (counted above); else on an edge *)
                let at_vertex =
                  (ax = cx && ay = cy)
                  || (ax = dx && ay = dy)
                  || (bx = cx && by = cy)
                  || (bx = dx && by = dy)
                in
                if not at_vertex then d.self_touch <- true
              end
              else if r1 = 0 || r2 = 0 then d.outer_hole <- true
              else d.hole_hole <- true
              end
          end
        end
      done
    done;
    (* every vertex at a point where rings meet adds its pass *)
    let seen = Hashtbl.create 64 in
    Array.iter
      (fun (xs, ys) ->
        Array.iteri
          (fun i x ->
            let k = (x, ys.(i)) in
            Hashtbl.replace seen k
              (1 + Option.value ~default:0 (Hashtbl.find_opt seen k)))
          xs)
      rings;
    Array.iter
      (fun (xs, ys) ->
        let n = Array.length xs in
        if n >= 3 then
          Array.iteri
            (fun i x ->
              let y = ys.(i) in
              if Hashtbl.find seen (x, y) > 1 || Hashtbl.mem passes (x, y) then begin
                let p = (i + n - 1) mod n and q = (i + 1) mod n in
                add_pass x y (xs.(p), ys.(p), xs.(q), ys.(q))
              end)
            xs)
      rings;
    (* two passes cross at the point when each separates the other's two directions *)
    Hashtbl.iter
      (fun (px, py) ps ->
        let ps = Array.of_list ps in
        (* angle of direction (x, y) - p measured counter-clockwise from direction a:
           compared by half-turn, then by orientation; [None] when along a *)
        let rel (ax, ay) (x, y) =
          let c = orient px py ax ay x y and dt = dot_sign px py ax ay x y in
          if c = 0 && dt > 0 then None
          else Some ((if c > 0 then 0 else 1), (x, y))
        in
        let lt (h1, (x1, y1)) (h2, (x2, y2)) =
          h1 < h2 || (h1 = h2 && orient px py x1 y1 x2 y2 > 0)
        in
        let eq (h1, (x1, y1)) (h2, (x2, y2)) =
          h1 = h2 && orient px py x1 y1 x2 y2 = 0
        in
        for i = 0 to Array.length ps - 1 do
          for j = i + 1 to Array.length ps - 1 do
            let ux, uy, vx, vy = ps.(i) and sx, sy, tx, ty = ps.(j) in
            match
              ( rel (ux, uy) (vx, vy),
                rel (ux, uy) (sx, sy),
                rel (ux, uy) (tx, ty) )
            with
            | Some v, Some s', Some t when not (eq v s' || eq v t) ->
                if lt s' v <> lt t v then d.cross <- true
            | _ -> ()
          done
        done)
      passes;
    (* nesting: each hole has a vertex strictly inside the outer ring and outside the
       other holes, or lies on their boundaries only *)
    let nr = Array.length rings in
    if nr > 1 && Array.length (fst rings.(0)) >= 3 then
      for h = 1 to nr - 1 do
        let xs, ys = rings.(h) in
        let n = Array.length xs in
        if n >= 3 then begin
          let decided = ref false in
          let i = ref 0 in
          while (not !decided) && !i < n do
            let loc = point_in_ring rings.(0) xs.(!i) ys.(!i) in
            if loc <> 0 then begin
              decided := true;
              if loc < 0 then d.outside <- true
            end;
            incr i
          done;
          for g = 1 to nr - 1 do
            if g <> h && Array.length (fst rings.(g)) >= 3 then begin
              let decided = ref false and i = ref 0 in
              while (not !decided) && !i < n do
                let loc = point_in_ring rings.(g) xs.(!i) ys.(!i) in
                if loc <> 0 then begin
                  decided := true;
                  if loc > 0 then d.outside <- true
                end;
                incr i
              done
            end
          done
        end
      done;
    d
  end

(* ---------- Coverage ---------- *)

type coverage = {
  want : int;
  got : int;
  abs_got : int;
  clockwise : int;
  zero : int;
  triangles : int;
}

let coverage rings =
  let p =
    Geom.Polygon.of_lists
      (List.map
         (fun (xs, ys) -> Array.to_list (Array.map2 (fun x y -> (x, y)) xs ys))
         rings)
  in
  let c = p.coords in
  let module C = Geom.Coords in
  let tris = Triangulate.indices p in
  let n = C.length c in
  let got = ref 0 and abs_got = ref 0 and cw = ref 0 and zero = ref 0 in
  for t = 0 to (Array.length tris / 3) - 1 do
    let a = tris.(3 * t)
    and b = tris.((3 * t) + 1)
    and e = tris.((3 * t) + 2) in
    if a < 0 || a >= n || b < 0 || b >= n || e < 0 || e >= n then
      failwith "triangle index out of range";
    let ax = C.x c a and ay = C.y c a in
    let s =
      ((C.x c b - ax) * (C.y c e - ay)) - ((C.x c e - ax) * (C.y c b - ay))
    in
    got := !got + s;
    abs_got := !abs_got + abs s;
    if s < 0 then incr cw else if s = 0 then incr zero
  done;
  let want =
    List.fold_left
      (fun (k, acc) r ->
        let a = abs (area2 r) in
        (k + 1, if k = 0 then a else acc - a))
      (0, 0) rings
    |> snd
  in
  {
    want;
    got = !got;
    abs_got = !abs_got;
    clockwise = !cw;
    zero = !zero;
    triangles = Array.length tris / 3;
  }

let exact c = c.clockwise = 0 && c.got = c.want

(* ---------- Fixed inputs ---------- *)

(* One polygon per paragraph, one ring per line: "x0 y0 x1 y1 ...", the outer ring first. *)
let read_rings path =
  let lines = In_channel.with_open_bin path In_channel.input_lines in
  let polys = ref [] and cur = ref [] in
  let flush () =
    if !cur <> [] then (
      polys := List.rev !cur :: !polys;
      cur := [])
  in
  List.iter
    (fun l ->
      let l = String.trim l in
      if l = "" then flush ()
      else if l.[0] <> '#' then begin
        let v =
          Array.of_list
            (List.map int_of_string
               (List.filter (( <> ) "") (String.split_on_char ' ' l)))
        in
        let n = Array.length v / 2 in
        cur :=
          ( Array.init n (fun i -> v.(2 * i)),
            Array.init n (fun i -> v.((2 * i) + 1)) )
          :: !cur
      end)
    lines;
  flush ();
  List.rev !polys

let fixed_inputs dir =
  let files =
    Sys.readdir dir |> Array.to_list
    |> List.filter (fun f -> Filename.check_suffix f ".rings")
    |> List.sort compare
  in
  let failed = ref 0 in
  List.iter
    (fun f ->
      List.iteri
        (fun k rings ->
          let d = classify ~small:true rings in
          let c = coverage rings in
          let ok = exact c in
          if not ok then incr failed;
          Printf.printf
            "%s polygon %d: %d rings, %d triangles, want %d got %d (|got| %d), \
             clockwise %d, zero %d [%s]: %s\n\
             %!"
            f k (List.length rings) c.triangles c.want c.got c.abs_got
            c.clockwise c.zero
            (String.concat " " (labels d))
            (if ok then "exact" else "NOT EXACT"))
        (read_rings (Filename.concat dir f)))
    files;
  !failed

(* ---------- The JSON corpus ---------- *)

(* Doubles to integers: per axis, the power of two that makes every coordinate an
   integer (orientation signs do not change under a positive scaling of an axis). *)
let exact_ints (rings : (float * float) array list) =
  let k_of v = if v = 0. then 0 else 53 - snd (Float.frexp v) in
  let kx = ref 0 and ky = ref 0 in
  List.iter
    (Array.iter (fun (x, y) ->
         kx := max !kx (k_of x);
         ky := max !ky (k_of y)))
    rings;
  let conv k v = int_of_float (Float.ldexp v k) in
  List.map
    (fun r ->
      ( Array.map (fun (x, _) -> conv !kx x) r,
        Array.map (fun (_, y) -> conv !ky y) r ))
    rings

let rounded (rings : (float * float) array list) =
  let conv v = int_of_float (Float.round (v *. 1e7)) in
  List.map
    (fun r ->
      (Array.map (fun (x, _) -> conv x) r, Array.map (fun (_, y) -> conv y) r))
    rings

(* The pieces of a polygon clipped (Clip, Sutherland-Hodgman) on square cells of [k]
   cells across its box, the grid shifted by [frac] of a cell. *)
let shatter rings ~k ~frac =
  let p =
    Geom.Polygon.of_lists
      (List.map
         (fun (xs, ys) -> Array.to_list (Array.map2 (fun x y -> (x, y)) xs ys))
         rings)
  in
  let b = Predicates.bbox p.coords in
  let side = max 1 ((max (b.xmax - b.xmin) (b.ymax - b.ymin) + k - 1) / k) in
  let shift = int_of_float (frac *. float_of_int side) in
  let x0 = b.xmin - shift and y0 = b.ymin - shift in
  let pieces = ref [] in
  for i = 0 to (b.xmax - x0) / side do
    let col =
      Clip.column ~xmin:(x0 + (i * side)) ~xmax:(x0 + ((i + 1) * side)) p
    in
    for j = 0 to (b.ymax - y0) / side do
      let r =
        {
          Clip.xmin = x0 + (i * side);
          xmax = x0 + ((i + 1) * side);
          ymin = y0 + (j * side);
          ymax = y0 + ((j + 1) * side);
        }
      in
      let bl = Geom.Builder.create () in
      if Clip.polygon_in_column r col bl then begin
        let q = Geom.Multi_polygon.polygon (Geom.Builder.multi_polygon bl) 0 in
        let rings =
          List.map
            (fun l ->
              (Array.of_list (List.map fst l), Array.of_list (List.map snd l)))
            (Geom.Polygon.to_lists q)
        in
        pieces := rings :: !pieces
      end
    done
  done;
  List.rev !pieces

(* A digest of the triangles of each polygon, to compare two builds of the triangulator. *)
let digest_out =
  lazy (Option.map open_out (Sys.getenv_opt "OSM_NG_TRI_CORPUS_DIGEST"))

let digest name rings =
  match Lazy.force digest_out with
  | None -> ()
  | Some oc ->
      let p =
        Geom.Polygon.of_lists
          (List.map
             (fun (xs, ys) ->
               Array.to_list (Array.map2 (fun x y -> (x, y)) xs ys))
             rings)
      in
      let t = Triangulate.indices p in
      Printf.fprintf oc "%s %s %s\n" name
        (Digest.to_hex
           (Digest.string
              (String.concat "," (Array.to_list (Array.map string_of_int t)))))
        (match labels (classify ~small:true rings) with
        | [] -> "valid"
        | l -> String.concat "+" l)

let corpus dir =
  let verbose = Sys.getenv_opt "OSM_NG_TRI_CORPUS_VERBOSE" = Some "1" in
  let strict = Sys.getenv_opt "OSM_NG_TRI_CORPUS_STRICT" = Some "1" in
  let files =
    Sys.readdir dir |> Array.to_list
    |> List.filter (fun f -> Filename.check_suffix f ".json")
    |> List.sort compare
  in
  let total = ref 0
  and n_exact = ref 0
  and cw_total = ref 0
  and zero_total = ref 0
  and over_total = ref 0 in
  let by_kind = Hashtbl.create 16 and fail_by_kind = Hashtbl.create 16 in
  let bump t k =
    Hashtbl.replace t k (1 + Option.value ~default:0 (Hashtbl.find_opt t k))
  in
  let float_valid_int_invalid = ref 0 and float_invalid_int_valid = ref 0 in
  let rounding_changes = Hashtbl.create 16 in
  let contacts_only = ref 0 and contacts_only_exact = ref 0 in
  let t_tri = ref 0. in
  let pieces = ref 0
  and pieces_exact = ref 0
  and piece_fail = Hashtbl.create 16 in
  let kept = ref [] in
  List.iter
    (fun f ->
      let fr = polygon_of_file (Filename.concat dir f) in
      incr total;
      let ir = rounded fr in
      kept :=
        Geom.Polygon.of_lists
          (List.map
             (fun (xs, ys) ->
               Array.to_list (Array.map2 (fun x y -> (x, y)) xs ys))
             ir)
        :: !kept;
      let di = classify ~small:true ir in
      let df = classify ~small:false (exact_ints fr) in
      if is_valid df && not (is_valid di) then incr float_valid_int_invalid;
      if (not (is_valid df)) && is_valid di then incr float_invalid_int_valid;
      List.iter2
        (fun (s, bf) (_, bi) ->
          if bf && not bi then bump rounding_changes (s ^ " removed by rounding");
          if bi && not bf then bump rounding_changes (s ^ " made by rounding"))
        (List.map
           (fun s -> (s, List.mem s (labels df)))
           [
             "consecutive";
             "repeat";
             "self-touch";
             "spike";
             "outer-hole";
             "hole-hole";
             "overlap";
             "cross";
             "outside";
             "degenerate";
           ])
        (List.map
           (fun s -> (s, List.mem s (labels di)))
           [
             "consecutive";
             "repeat";
             "self-touch";
             "spike";
             "outer-hole";
             "hole-hole";
             "overlap";
             "cross";
             "outside";
             "degenerate";
           ]);
      let kind =
        match labels di with [] -> "valid" | l -> String.concat "+" l
      in
      bump by_kind kind;
      digest f ir;
      if point_contacts_only di then
        List.iter
          (fun (k, frac) ->
            List.iteri
              (fun pi piece ->
                incr pieces;
                let name = Printf.sprintf "%s/k%d/f%.2f/%d" f k frac pi in
                digest name piece;
                let c = coverage piece in
                if not (exact c) then begin
                  let dp = classify ~small:true piece in
                  let kind =
                    match labels dp with
                    | [] -> "valid"
                    | l -> String.concat "+" l
                  in
                  bump piece_fail kind;
                  if verbose then
                    Printf.printf
                      "  piece %s: %d rings, want %d got %d, clockwise %d [%s]\n\
                       %!"
                      name (List.length piece) c.want c.got c.clockwise kind;
                  match Sys.getenv_opt "OSM_NG_TRI_CORPUS_DUMP" with
                  | Some d ->
                      let oc =
                        open_out
                          (Filename.concat d
                             (String.map
                                (fun ch -> if ch = '/' then '_' else ch)
                                name
                             ^ ".rings"))
                      in
                      List.iter
                        (fun (xs, ys) ->
                          output_string oc
                            (String.concat " "
                               (Array.to_list
                                  (Array.mapi
                                     (fun i x ->
                                       Printf.sprintf "%d %d" x ys.(i))
                                     xs)));
                          output_char oc '\n')
                        piece;
                      close_out oc
                  | None -> ()
                end
                else incr pieces_exact)
              (shatter ir ~k ~frac))
          [
            (2, 0.);
            (3, 0.);
            (5, 0.);
            (8, 0.);
            (13, 0.);
            (2, 0.37);
            (3, 0.37);
            (5, 0.37);
            (8, 0.37);
            (13, 0.37);
            (21, 0.37);
          ];
      let t0 = Sys.time () in
      let c = coverage ir in
      t_tri := !t_tri +. (Sys.time () -. t0);
      cw_total := !cw_total + c.clockwise;
      zero_total := !zero_total + c.zero;
      over_total := !over_total + (c.abs_got - c.want);
      if point_contacts_only di then incr contacts_only;
      if exact c then begin
        incr n_exact;
        if point_contacts_only di then incr contacts_only_exact
      end
      else begin
        bump fail_by_kind kind;
        if verbose then
          Printf.printf
            "  %s: %d rings, want %d got %d (|got| %d, %+.3e), clockwise %d, \
             zero %d [%s] (doubles: [%s])\n\
             %!"
            f (List.length ir) c.want c.got c.abs_got
            (float_of_int (c.abs_got - c.want) /. float_of_int (max 1 c.want))
            c.clockwise c.zero kind
            (String.concat "+" (labels df))
      end)
    files;
  let dump name t =
    Printf.printf "%s:\n" name;
    Hashtbl.fold (fun k v acc -> (v, k) :: acc) t []
    |> List.sort compare |> List.rev
    |> List.iter (fun (v, k) -> Printf.printf "  %5d  %s\n" v k)
  in
  Printf.printf
    "corpus %s: %d polygons, %d covered exactly (no clockwise triangle, area \
     exact); %d clockwise and %d zero-area triangles in all; |triangles| - \
     area, summed: %d (doubled 1e-7 degree units); triangulation %.2f s cpu\n"
    dir !total !n_exact !cw_total !zero_total !over_total !t_tri;
  Printf.printf
    "rings meeting at points at most (no crossing, overlap, misplaced hole, \
     zero-area ring): %d, of which covered exactly %d\n"
    !contacts_only !contacts_only_exact;
  Printf.printf
    "valid on the doubles, invalid after rounding: %d; invalid on the doubles, \
     valid after rounding: %d\n"
    !float_valid_int_invalid !float_invalid_int_valid;
  dump "defects after rounding (all polygons)" by_kind;
  dump "defects after rounding (polygons not covered exactly)" fail_by_kind;
  dump "defects changed by rounding (polygons)" rounding_changes;
  Printf.printf
    "those polygons clipped on square grids (Clip, 2 to 21 cells across, two \
     offsets): %d pieces, %d covered exactly\n"
    !pieces !pieces_exact;
  dump "defects of the pieces not covered exactly" piece_fail;
  (* OSM_NG_TRI_CORPUS_REPEAT=n: the whole polygons triangulated n more times, the
     fastest pass printed (a timing less exposed to the machine's load). *)
  (match
     Option.bind (Sys.getenv_opt "OSM_NG_TRI_CORPUS_REPEAT") int_of_string_opt
   with
  | Some n ->
      let best = ref infinity in
      for _ = 1 to n do
        let t0 = Sys.time () in
        List.iter (fun p -> ignore (Triangulate.indices p)) !kept;
        best := Float.min !best (Sys.time () -. t0)
      done;
      Printf.printf
        "triangulation of the %d polygons, fastest of %d passes: %.3f s cpu\n"
        (List.length !kept) n !best
  | None -> ());
  if strict && !contacts_only_exact < !contacts_only then begin
    Printf.printf
      "FAIL: %d polygons with point contacts only not covered exactly\n"
      (!contacts_only - !contacts_only_exact);
    exit 1
  end

let () =
  let data = if Array.length Sys.argv > 1 then Sys.argv.(1) else "data" in
  let failed = fixed_inputs data in
  (match Sys.getenv_opt "OSM_NG_TRI_CORPUS" with
  | None | Some "" -> print_endline "SKIP corpus: OSM_NG_TRI_CORPUS not set"
  | Some dir -> corpus dir);
  if failed > 0 then begin
    Printf.printf "FAIL: %d fixed polygons not covered exactly\n" failed;
    exit 1
  end
