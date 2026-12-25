module C = Geom.Coords
module B = Geom.Builder
module P = Predicates

module Int_tbl = Hashtbl.Make (struct
  type t = int

  let equal (a : int) (b : int) = a = b
  let hash (x : int) = x * 2685821657736338717 land max_int
end)

module Pair_tbl = Hashtbl.Make (struct
  type t = int * int

  let equal (a1, b1) (a2, b2) = a1 = a2 && b1 = b2
  let hash (a, b) = a * 73856093 lxor (b * 19349663) land max_int
end)

let compare_pair (a1, b1) (a2, b2) =
  let c = compare a1 a2 in
  if c <> 0 then c else compare b1 b2

let compare_triple (a1, b1, c1) (a2, b2, c2) =
  let c = compare a1 a2 in
  if c <> 0 then c
  else
    let c = compare b1 b2 in
    if c <> 0 then c else compare c1 c2

type way = { id : int; first_node : int; last_node : int; coords : C.t }
type side = Left | Right | Bottom | Top

type diagnostic =
  | Invalid_rectangle
  | Duplicate_way of { way : int }
  | Short_way of { way : int }
  | Branching_node of { node : int; incoming : int list; outgoing : int list }
  | Dangling_end of {
      node : int;
      at_start : bool;
      x : int;
      y : int;
      side : side;
      distance : int;
    }
  | Crossing_extension of { node : int }
  | Unmatched_exit of { x : int; y : int }
  | Broken_walk of { x : int; y : int }
  | Walk_orientation of { x : int; y : int }
  | Degenerate_ring of { node : int }
  | Island_on_land of { node : int }
  | Water_in_water of { node : int }

let kind = function
  | Walk_orientation _ -> "walk-orientation"
  | Invalid_rectangle -> "invalid-rectangle"
  | Duplicate_way _ -> "duplicate-way"
  | Short_way _ -> "short-way"
  | Branching_node _ -> "branching-node"
  | Dangling_end _ -> "dangling-end"
  | Crossing_extension _ -> "crossing-extension"
  | Unmatched_exit _ -> "unmatched-exit"
  | Broken_walk _ -> "broken-walk"
  | Degenerate_ring _ -> "degenerate-ring"
  | Island_on_land _ -> "island-on-land"
  | Water_in_water _ -> "water-in-water"

let side_name = function
  | Left -> "left"
  | Right -> "right"
  | Bottom -> "bottom"
  | Top -> "top"

let ids l = String.concat "," (List.map string_of_int l)

let pp_diagnostic ppf d =
  let f = Format.fprintf in
  match d with
  | Invalid_rectangle -> f ppf "invalid rectangle"
  | Duplicate_way { way } -> f ppf "duplicate way %d" way
  | Short_way { way } -> f ppf "way %d has fewer than 2 vertices" way
  | Branching_node { node; incoming; outgoing } ->
      f ppf "node %d: ways in [%s], ways out [%s]" node (ids incoming)
        (ids outgoing)
  | Dangling_end { node; at_start; x; y; side; distance } ->
      f ppf
        "chain %s at node %d (%d,%d) inside the rectangle: extended to the %s \
         side over %d"
        (if at_start then "starts" else "ends")
        node x y (side_name side) distance
  | Crossing_extension { node } ->
      f ppf "the extension at node %d meets a coastline" node
  | Unmatched_exit { x; y } ->
      f ppf "exit at (%d,%d) followed by another exit" x y
  | Broken_walk { x; y } ->
      f ppf "piece entering at (%d,%d) on no closed walk: dropped" x y
  | Walk_orientation { x; y } ->
      f ppf "border walk through (%d,%d) is counter-clockwise: dropped" x y
  | Degenerate_ring { node } -> f ppf "degenerate ring at node %d" node
  | Island_on_land { node } ->
      f ppf "island at node %d not in water: dropped" node
  | Water_in_water { node } ->
      f ppf "water ring at node %d inside water: dropped" node

type background = Walk | Sea | Land

type stats = {
  ways : int;
  chains : int;
  closed : int;
  rings : int;
  outside : int;
  pieces : int;
  crossings : int;
  dangling : int;
  walk_rings : int;
  islands : int;
  lakes : int;
  background : background;
}

type result = {
  sea : Geom.Multi_polygon.t;
  stats : stats;
  diagnostics : diagnostic list;
}

(* ---- Growable vertex lists ---- *)

module V = struct
  type t = { xs : Geom.Ints.t; ys : Geom.Ints.t }

  let create () = { xs = Geom.Ints.create (); ys = Geom.Ints.create () }
  let length v = Geom.Ints.length v.xs
  let x v i = Geom.Ints.get v.xs i
  let y v i = Geom.Ints.get v.ys i

  (* Appends, skipping a consecutive duplicate. *)
  let add v x y =
    let n = length v in
    if
      n = 0
      || Geom.Ints.get v.xs (n - 1) <> x
      || Geom.Ints.get v.ys (n - 1) <> y
    then begin
      Geom.Ints.add v.xs x;
      Geom.Ints.add v.ys y
    end

  (* As a ring: drops the closing vertices equal to the first. *)
  let unclose v =
    while
      length v > 1 && x v 0 = x v (length v - 1) && y v 0 = y v (length v - 1)
    do
      let n = length v - 1 in
      Geom.Ints.truncate v.xs n;
      Geom.Ints.truncate v.ys n
    done

  let to_arrays v = (Geom.Ints.to_array v.xs, Geom.Ints.to_array v.ys)
end

(* ---- Stitching ---- *)

type chain = {
  start_node : int;
  end_node : int;
  closed : bool;
  xs : int array;  (** Closed: without the closing vertex. *)
  ys : int array;
}

let table_add t k v =
  Int_tbl.replace t k (v :: Option.value ~default:[] (Int_tbl.find_opt t k))

let stitch (ways : way array) diag =
  (* Duplicates and short ways out; ways in id order (deterministic results). *)
  let seen = Int_tbl.create 16 in
  let ways =
    Array.to_list ways
    |> List.stable_sort (fun (a : way) b -> compare a.id b.id)
    |> List.filter (fun (w : way) ->
        if Int_tbl.mem seen w.id then (
          diag (Duplicate_way { way = w.id });
          false)
        else begin
          Int_tbl.add seen w.id ();
          if C.length w.coords < 2 then (
            diag (Short_way { way = w.id });
            false)
          else true
        end)
    |> Array.of_list
  in
  let n = Array.length ways in
  let outgoing = Int_tbl.create ((2 * n) + 1)
  and incoming = Int_tbl.create ((2 * n) + 1) in
  for i = n - 1 downto 0 do
    table_add outgoing ways.(i).first_node i;
    table_add incoming ways.(i).last_node i
  done;
  let degree t node =
    List.length (Option.value ~default:[] (Int_tbl.find_opt t node))
  in
  (* Branching nodes, in order of first appearance. *)
  let reported = Int_tbl.create 16 in
  Array.iter
    (fun (w : way) ->
      List.iter
        (fun node ->
          if
            (not (Int_tbl.mem reported node))
            && (degree outgoing node > 1 || degree incoming node > 1)
          then begin
            Int_tbl.add reported node ();
            let ids t =
              List.map
                (fun i -> ways.(i).id)
                (Option.value ~default:[] (Int_tbl.find_opt t node))
            in
            diag
              (Branching_node
                 { node; incoming = ids incoming; outgoing = ids outgoing })
          end)
        [ w.first_node; w.last_node ])
    ways;
  let used = Array.make n false in
  let chains = ref [] in
  let follow w0 =
    let v = V.create () in
    let append (w : way) =
      for k = 0 to C.length w.coords - 1 do
        V.add v (C.x w.coords k) (C.y w.coords k)
      done
    in
    used.(w0) <- true;
    append ways.(w0);
    let start = ways.(w0).first_node in
    let rec go node =
      if node = start then (node, true)
      else
        match
          List.find_opt
            (fun i -> not used.(i))
            (Option.value ~default:[] (Int_tbl.find_opt outgoing node))
        with
        | None -> (node, false)
        | Some i ->
            used.(i) <- true;
            append ways.(i);
            go ways.(i).last_node
    in
    let end_node, closed = go ways.(w0).last_node in
    if closed then V.unclose v;
    let xs, ys = V.to_arrays v in
    chains := { start_node = start; end_node; closed; xs; ys } :: !chains
  in
  let starts phase =
    Array.iteri
      (fun i (w : way) -> if (not used.(i)) && phase w.first_node then follow i)
      ways
  in
  starts (fun node -> degree incoming node = 0);
  starts (fun node -> degree incoming node < degree outgoing node);
  starts (fun _ -> true);
  (n, List.rev !chains)

(* ---- The rectangle's border ---- *)

type rect = Clip.rect = { xmin : int; ymin : int; xmax : int; ymax : int }

let on_border r x y = x = r.xmin || x = r.xmax || y = r.ymin || y = r.ymax
let inside r x y = r.xmin <= x && x <= r.xmax && r.ymin <= y && y <= r.ymax

(* Side of a border point, each corner belonging to the side that starts there
   clockwise; perimeter position clockwise from the top-left corner. *)
let border_side r x y =
  if y = r.ymax && x < r.xmax then Top
  else if x = r.xmax && y > r.ymin then Right
  else if y = r.ymin && x > r.xmin then Bottom
  else Left

let position r x y =
  let w = r.xmax - r.xmin and h = r.ymax - r.ymin in
  match border_side r x y with
  | Top -> x - r.xmin
  | Right -> w + (r.ymax - y)
  | Bottom -> w + h + (r.xmax - x)
  | Left -> (2 * w) + h + (y - r.ymin)

(* The clockwise direction of the border at a side. *)
let tangent = function
  | Top -> (1, 0)
  | Right -> (0, -1)
  | Bottom -> (-1, 0)
  | Left -> (0, 1)

(* Corners clockwise from the top-left, with their positions. *)
let corners r =
  let w = r.xmax - r.xmin and h = r.ymax - r.ymin in
  [|
    (0, r.xmin, r.ymax);
    (w, r.xmax, r.ymax);
    (w + h, r.xmax, r.ymin);
    ((2 * w) + h, r.xmin, r.ymin);
  |]

(* The border points of an inside point (feet of the perpendiculars on the four
   sides), nearest first; ties: left, right, bottom, top. *)
let border_feet r x y =
  [
    (x - r.xmin, Left, r.xmin, y);
    (r.xmax - x, Right, r.xmax, y);
    (y - r.ymin, Bottom, x, r.ymin);
    (r.ymax - y, Top, x, r.ymax);
  ]
  |> List.stable_sort (fun (d, _, _, _) (d', _, _, _) -> compare d d')

(* ---- Rings for nesting ---- *)

type ring_kind = Walk_ring | Rect_ring | Island | Lake

type ring = {
  kind : ring_kind;
  coords : C.t;
  bbox : P.bbox;
  area : float;  (** Absolute. *)
  node : int;  (** For diagnostics. *)
}

let make_ring kind node xs ys =
  let coords = C.of_arrays xs ys in
  {
    kind;
    coords;
    bbox = P.bbox coords;
    area = Float.abs (P.signed_area2_float coords);
    node;
  }

(* The ring [inner] lies inside [outer]: decided at the first vertex, or else edge
   midpoint, of [inner] not on the boundary of [outer]. *)
let contains outer inner =
  P.bbox_contains outer.bbox inner.bbox
  &&
  let c = inner.coords in
  let n = C.length c in
  let rec vertices i =
    if i = n then midpoints 0
    else
      match P.point_in_ring outer.coords (C.x c i) (C.y c i) with
      | P.Inside -> true
      | Outside -> false
      | Boundary -> vertices (i + 1)
  and midpoints i =
    if i = n then false
    else
      let j = if i + 1 = n then 0 else i + 1 in
      match
        P.midpoint_in_ring outer.coords (C.x c i) (C.y c i) (C.x c j) (C.y c j)
      with
      | P.Inside -> true
      | Outside -> false
      | Boundary -> midpoints (i + 1)
  in
  vertices 0

(* ---- Background when no piece crosses the rectangle ---- *)

(* The side of (px, py) at the vertex v between the segments (u, v) and (v, w), the
   nearest point of the coastline being v: water (on the right) or land; [None] if the
   point is on both lines. *)
let vertex_side px py (ux, uy) (vx, vy) (wx, wy) =
  let turn = P.orient ux uy vx vy wx wy in
  let l1 = P.orient ux uy vx vy px py and l2 = P.orient vx vy wx wy px py in
  if l1 = 0 && l2 = 0 then None
  else
    let on_land = if turn >= 0 then l1 > 0 && l2 > 0 else l1 > 0 || l2 > 0 in
    Some (not on_land)

let segment_side px py (ax, ay) (bx, by) =
  let s = P.orient ax ay bx by px py in
  if s = 0 then None else Some (s < 0)

(* The nearest segment of a polyline (closed: with the closing segment) to (px, py):
   (squared distance, segment index, where), where = 0 inside the segment, 1 at its
   start, 2 at its end (first segment of least distance). *)
let nearest_segment ~closed xs ys px py =
  let n = Array.length xs in
  let segs = if closed then n else n - 1 in
  let best = ref None in
  let fx = float px and fy = float py in
  for k = 0 to segs - 1 do
    let k' = if k + 1 = n then 0 else k + 1 in
    let ax = float xs.(k) and ay = float ys.(k) in
    let bx = float xs.(k') and by = float ys.(k') in
    let dx = bx -. ax and dy = by -. ay in
    let l2 = (dx *. dx) +. (dy *. dy) in
    let t =
      if l2 =. 0. then 0. else (((fx -. ax) *. dx) +. ((fy -. ay) *. dy)) /. l2
    in
    let where, qx, qy =
      if t <=. 0. then (1, ax, ay)
      else if t >=. 1. then (2, bx, by)
      else (0, ax +. (t *. dx), ay +. (t *. dy))
    in
    let d = ((fx -. qx) *. (fx -. qx)) +. ((fy -. qy) *. (fy -. qy)) in
    match !best with
    | Some (d', _, _) when d' <=. d -> ()
    | _ -> best := Some (d, k, where)
  done;
  !best

let side_of_nearest ~closed xs ys px py (d, k, where) =
  let n = Array.length xs in
  let pt i =
    let i = ((i mod n) + n) mod n in
    (xs.(i), ys.(i))
  in
  let a = pt k and b = pt (k + 1) in
  let side =
    match where with
    | 1 when closed || k > 0 -> vertex_side px py (pt (k - 1)) a b
    | 2 when closed || k + 2 < n -> vertex_side px py a b (pt (k + 2))
    | _ -> segment_side px py a b
  in
  (d, side)

(* The nearest segment and whether (px, py) is on its water side ([None]: undecided,
   the point on the line). At an end of an open polyline, the side of the segment. *)
let nearest_side ~closed xs ys px py =
  Option.map
    (side_of_nearest ~closed xs ys px py)
    (nearest_segment ~closed xs ys px py)

(* Water at (px, py), outside every piece: inside the smallest closed chain containing
   the point, or on the side of the nearest coastline segment. [None] if the point is
   on a coastline. *)
let water_at chains px py =
  let on_line = ref false in
  let innermost = ref None in
  List.iter
    (fun ch ->
      if ch.closed && Array.length ch.xs >= 3 then begin
        let c = C.of_arrays ch.xs ch.ys in
        match P.point_in_ring c px py with
        | P.Inside -> (
            let a = Float.abs (P.signed_area2_float c) in
            match !innermost with
            | Some (a', _) when a' <=. a -> ()
            | _ -> innermost := Some (a, P.ring_sign c < 0))
        | Boundary -> on_line := true
        | Outside -> ()
      end)
    chains;
  if !on_line then None
  else
    match !innermost with
    | Some (_, water) -> Some water
    | None ->
        let best = ref None in
        List.iter
          (fun ch ->
            match nearest_side ~closed:ch.closed ch.xs ch.ys px py with
            | Some (d, side) -> (
                match !best with
                | Some (d', _) when d' <=. d -> ()
                | _ -> best := Some (d, side))
            | None -> ())
          chains;
        Option.join (Option.map snd !best)

(* ---- The algorithm ---- *)

type kind = Entry | Exit

let kind_equal a b =
  match (a, b) with Entry, Entry | Exit, Exit -> true | _ -> false

let kind_rank = function Exit -> 0 | Entry -> 1

type event = {
  pos : int;
  rank : int;
      (** 0: along the border backwards, 1: into the rectangle, 2: forwards. *)
  rx : int;  (** The direction of the piece at the border point. *)
  ry : int;
  ekind : kind;
  piece : int;
}

let compare_events a b =
  let c = compare a.pos b.pos in
  if c <> 0 then c
  else
    let c = compare a.rank b.rank in
    if c <> 0 then c
    else
      let c = if a.rank = 1 then -P.det_sign a.rx b.ry a.ry b.rx else 0 in
      if c <> 0 then c
      else
        let c = compare (kind_rank a.ekind) (kind_rank b.ekind) in
        if c <> 0 then c else compare a.piece b.piece

(* Cut points are rounded: two crossings less than a unit apart can land on the same
   point, and the order of the pieces there (by direction) is then not the true one (a
   spike of the coastline poking into the rectangle by a unit gives an entry and an
   exit with the same point and direction). Along the border, entries and exits
   alternate in valid data: within a group of events at the same point, if they do
   not alternate with the event before the group, entries and exits are interleaved
   (each kind keeping its order). The pieces concerned bound no area there. *)
let alternate events =
  let ne = Array.length events in
  let i = ref 0 in
  while !i < ne do
    let j = ref (!i + 1) in
    while !j < ne && events.(!j).pos = events.(!i).pos do
      incr j
    done;
    let len = !j - !i in
    if len > 1 && len < ne then begin
      let prev = events.((!i + ne - 1) mod ne).ekind in
      let group = Array.sub events !i len in
      let alternates = ref true and k = ref prev in
      Array.iter
        (fun e ->
          if kind_equal e.ekind !k then alternates := false;
          k := e.ekind)
        group;
      if not !alternates then begin
        let exits =
          List.filter (fun e -> kind_equal e.ekind Exit) (Array.to_list group)
        in
        let entries =
          List.filter (fun e -> kind_equal e.ekind Entry) (Array.to_list group)
        in
        let rec weave want xs es =
          match (want, xs, es) with
          | _, [], l | _, l, [] -> l
          | Exit, x :: xs, es -> x :: weave Entry xs es
          | Entry, xs, e :: es -> e :: weave Exit xs es
        in
        List.iteri
          (fun k e -> events.(!i + k) <- e)
          (weave (if kind_equal prev Exit then Entry else Exit) exits entries)
      end
    end;
    i := !j
  done

let sea ?background (r : Clip.rect) (ways : way array) =
  let diagnostics = ref [] in
  let diag d = diagnostics := d :: !diagnostics in
  let empty_stats =
    {
      ways = 0;
      chains = 0;
      closed = 0;
      rings = 0;
      outside = 0;
      pieces = 0;
      crossings = 0;
      dangling = 0;
      walk_rings = 0;
      islands = 0;
      lakes = 0;
      background = Land;
    }
  in
  if r.xmin >= r.xmax || r.ymin >= r.ymax then
    {
      sea = Geom.Multi_polygon.empty;
      stats = empty_stats;
      diagnostics = [ Invalid_rectangle ];
    }
  else begin
    let nways, chains = stitch ways diag in
    (* Pieces (vertex arrays, entering first) and rings inside. *)
    let pieces = ref []
    and rings = ref []
    and outside = ref 0
    and dangling = ref 0
    and crossings = ref 0 in
    let extensions = ref [] in
    (* The segment from (x, y) to (bx, by) meets a coastline segment not incident to
       (x, y), or an earlier extension. *)
    let meets x y bx by =
      List.exists
        (fun ch ->
          let n = Array.length ch.xs in
          let segs = if ch.closed then n else n - 1 in
          let rec go k =
            k < segs
            &&
            let k' = if k + 1 = n then 0 else k + 1 in
            let ax = ch.xs.(k)
            and ay = ch.ys.(k)
            and cx = ch.xs.(k')
            and cy = ch.ys.(k') in
            (not ((ax = x && ay = y) || (cx = x && cy = y)))
            && P.segments_intersect x y bx by ax ay cx cy
            || go (k + 1)
          in
          go 0)
        chains
      || List.exists
           (fun (ex, ey, fx, fy) -> P.segments_intersect x y bx by ex ey fx fy)
           !extensions
    in
    let b = B.create () in
    List.iter
      (fun ch ->
        let n = Array.length ch.xs in
        let all_inside = ref true in
        let first_out = ref (-1) in
        for i = n - 1 downto 0 do
          if not (inside r ch.xs.(i) ch.ys.(i)) then begin
            all_inside := false;
            first_out := i
          end
        done;
        if ch.closed && !all_inside then begin
          let ring = make_ring Island ch.start_node ch.xs ch.ys in
          let sign = if n >= 3 then P.ring_sign ring.coords else 0 in
          if sign = 0 then diag (Degenerate_ring { node = ch.start_node })
          else
            rings :=
              { ring with kind = (if sign > 0 then Island else Lake) } :: !rings
        end
        else begin
          (* The line to clip: a closed chain opened at a vertex outside. *)
          let line =
            if ch.closed then
              let s = !first_out in
              C.of_arrays
                (Array.init (n + 1) (fun i -> ch.xs.((s + i) mod n)))
                (Array.init (n + 1) (fun i -> ch.ys.((s + i) mod n)))
            else C.of_arrays ch.xs ch.ys
          in
          B.clear b;
          Clip.line r line b;
          let ml = B.multi_line b in
          let np = Geom.Multi_line.num_parts ml in
          if np = 0 then incr outside
          else
            for k = 0 to np - 1 do
              let part = Geom.Multi_line.part ml k in
              let m = C.length part in
              let v = V.create () in
              let extend ~at_start x y =
                let node = if at_start then ch.start_node else ch.end_node in
                let feet = border_feet r x y in
                let free =
                  List.find_opt
                    (fun (_, _, bx, by) -> not (meets x y bx by))
                    feet
                in
                let distance, side, bx, by =
                  match free with Some f -> f | None -> List.hd feet
                in
                diag (Dangling_end { node; at_start; x; y; side; distance });
                if Option.is_none free then diag (Crossing_extension { node });
                extensions := (x, y, bx, by) :: !extensions;
                incr dangling;
                (bx, by)
              in
              let sx = C.x part 0 and sy = C.y part 0 in
              if on_border r sx sy then incr crossings
              else begin
                let bx, by = extend ~at_start:true sx sy in
                V.add v bx by
              end;
              for i = 0 to m - 1 do
                V.add v (C.x part i) (C.y part i)
              done;
              let ex = C.x part (m - 1) and ey = C.y part (m - 1) in
              if on_border r ex ey then incr crossings
              else begin
                let bx, by = extend ~at_start:false ex ey in
                V.add v bx by
              end;
              pieces := V.to_arrays v :: !pieces
            done
        end)
      chains;
    (* A piece leaving the rectangle where it entered and bounding no area (a spike
       whose two cut points round to the same point, e.g. a vertex a unit inside the
       border) is dropped: its entry and exit cannot be ordered, and it changes no
       water. *)
    let degenerate (xs, ys) =
      let m = Array.length xs in
      m < 2
      || xs.(0) = xs.(m - 1)
         && ys.(0) = ys.(m - 1)
         && P.ring_sign (C.of_arrays xs ys) = 0
    in
    let pieces =
      Array.of_list
        (List.filter (fun p -> not (degenerate p)) (List.rev !pieces))
    in
    let np = Array.length pieces in
    (* Border events. *)
    let event ekind p =
      let xs, ys = pieces.(p) in
      let m = Array.length xs in
      let i, j = match ekind with Entry -> (0, 1) | Exit -> (m - 1, m - 2) in
      let x = xs.(i) and y = ys.(i) in
      let side = border_side r x y in
      let rx = xs.(j) - x and ry = ys.(j) - y in
      let tx, ty = tangent side in
      let rank =
        if P.det_sign tx ry ty rx <> 0 then 1
        else if (tx * rx) + (ty * ry) < 0 then 0
        else 2
      in
      { pos = position r x y; rank; rx; ry; ekind; piece = p }
    in
    let events =
      Array.init (2 * np) (fun k ->
          event (if k mod 2 = 0 then Entry else Exit) (k / 2))
    in
    Array.stable_sort compare_events events;
    let ne = Array.length events in
    alternate events;
    (* For each event index, the index of the next entry clockwise (strictly after). *)
    let next_entry = Array.make ne (-1) in
    (* Two backward passes: the second one wraps around. *)
    let nxt = ref (-1) in
    for _ = 0 to 1 do
      for k = ne - 1 downto 0 do
        next_entry.(k) <- !nxt;
        if kind_equal events.(k).ekind Entry then nxt := k
      done
    done;
    let exit_index = Array.make np 0 and entry_index = Array.make np 0 in
    Array.iteri
      (fun k e ->
        match e.ekind with
        | Entry -> entry_index.(e.piece) <- k
        | Exit -> exit_index.(e.piece) <- k)
      events;
    let succ = Array.make np (-1) in
    for p = 0 to np - 1 do
      let i = exit_index.(p) in
      let j = next_entry.(i) in
      succ.(p) <- events.(j).piece;
      (* Unmatched exit: the next event is another exit. *)
      let k = (i + 1) mod ne in
      if kind_equal events.(k).ekind Exit && k <> i then begin
        let xs, ys = pieces.(p) in
        let m = Array.length xs in
        diag (Unmatched_exit { x = xs.(m - 1); y = ys.(m - 1) })
      end
    done;
    (* Cycles of the successor graph. *)
    let state = Array.make np 0 (* 0 new, 1 on the current path, 2 done *) in
    let on_cycle = Array.make np false in
    for p0 = 0 to np - 1 do
      if state.(p0) = 0 then begin
        let path = ref [] and p = ref p0 in
        while state.(!p) = 0 do
          state.(!p) <- 1;
          path := !p :: !path;
          p := succ.(!p)
        done;
        if state.(!p) = 1 then begin
          (* A new cycle through !p. *)
          let q = ref !p in
          on_cycle.(!q) <- true;
          q := succ.(!q);
          while !q <> !p do
            on_cycle.(!q) <- true;
            q := succ.(!q)
          done
        end;
        List.iter (fun q -> state.(q) <- 2) !path
      end
    done;
    let corners = corners r in
    let walk_rings = ref [] and done_ = Array.make np false in
    for p0 = 0 to np - 1 do
      if not on_cycle.(p0) then begin
        let xs, ys = pieces.(p0) in
        diag (Broken_walk { x = xs.(0); y = ys.(0) })
      end
      else if not done_.(p0) then begin
        let v = V.create () in
        let p = ref p0 in
        let continue = ref true in
        while !continue do
          done_.(!p) <- true;
          let xs, ys = pieces.(!p) in
          Array.iteri (fun k x -> V.add v x ys.(k)) xs;
          let i = exit_index.(!p) in
          let q = succ.(!p) in
          let j = entry_index.(q) in
          let te = events.(i).pos and tn = events.(j).pos in
          let add_corners pred =
            Array.iter (fun (c, x, y) -> if pred c then V.add v x y) corners
          in
          if j > i then add_corners (fun c -> te < c && c < tn)
          else begin
            add_corners (fun c -> c > te);
            add_corners (fun c -> c < tn)
          end;
          p := q;
          if q = p0 then continue := false
        done;
        V.unclose v;
        let xs, ys = V.to_arrays v in
        if Array.length xs >= 3 then begin
          let ring = make_ring Walk_ring 0 xs ys in
          (* Water on the right: clockwise. A zero area ring is a coastline running back
             along itself or along the border; a counter-clockwise one is an error. *)
          match P.ring_sign ring.coords with
          | -1 -> walk_rings := ring :: !walk_rings
          | 0 -> ()
          | _ ->
              let xs, ys = pieces.(p0) in
              diag (Walk_orientation { x = xs.(0); y = ys.(0) })
        end
      end
    done;
    let walk_rings = List.rev !walk_rings in
    let rings = List.rev !rings in
    (* Background without pieces. *)
    let background =
      if np > 0 then Walk
      else
        match background with
        | Some true -> Sea
        | Some false -> Land
        | None ->
            if List.is_empty chains then Land
            else
              let candidates =
                [
                  (r.xmin, r.ymin);
                  (r.xmax, r.ymin);
                  (r.xmax, r.ymax);
                  (r.xmin, r.ymax);
                ]
              in
              let rec decide = function
                | [] -> Land
                | (x, y) :: rest -> (
                    match water_at chains x y with
                    | Some true -> Sea
                    | Some false -> Land
                    | None -> decide rest)
              in
              decide candidates
    in
    let rect_rings =
      match background with
      | Sea ->
          [
            make_ring Rect_ring 0
              [| r.xmin; r.xmax; r.xmax; r.xmin |]
              [| r.ymin; r.ymin; r.ymax; r.ymax |];
          ]
      | Walk | Land -> []
    in
    (* Nesting of the closed rings. *)
    let all = Array.of_list (walk_rings @ rect_rings @ rings) in
    let parent k =
      let ring = all.(k) in
      let best = ref (-1) in
      Array.iteri
        (fun c cand ->
          if
            c <> k && cand.area >. ring.area
            && (!best < 0 || cand.area <. all.(!best).area)
            && contains cand ring
          then best := c)
        all;
      !best
    in
    let is_water k =
      match k with Walk_ring | Rect_ring | Lake -> true | Island -> false
    in
    let holes = Array.make (Array.length all) [] in
    let lakes = ref [] and islands = ref 0 in
    Array.iteri
      (fun k ring ->
        match ring.kind with
        | Island ->
            let p = parent k in
            if p >= 0 && is_water all.(p).kind then begin
              incr islands;
              holes.(p) <- ring :: holes.(p)
            end
            else diag (Island_on_land { node = ring.node })
        | Lake ->
            let p = parent k in
            if p >= 0 && is_water all.(p).kind then
              diag (Water_in_water { node = ring.node })
            else lakes := k :: !lakes
        | Walk_ring | Rect_ring -> ())
      all;
    let lakes = List.rev !lakes in
    (* Output: water rings counter-clockwise, holes clockwise. *)
    let out = B.create () in
    let add_ring ~ccw ring =
      let c = ring.coords in
      let n = C.length c in
      let reverse = not (Bool.equal (P.ring_sign c > 0) ccw) in
      for k = 0 to n - 1 do
        let i = if reverse then n - 1 - k else k in
        B.add out (C.x c i) (C.y c i)
      done;
      B.end_part out
    in
    let nwater = List.length walk_rings + List.length rect_rings in
    let polygons = List.init nwater Fun.id @ lakes in
    List.iter
      (fun k ->
        add_ring ~ccw:true all.(k);
        List.iter (add_ring ~ccw:false) (List.rev holes.(k));
        B.end_polygon out)
      polygons;
    let closed = List.length (List.filter (fun ch -> ch.closed) chains) in
    {
      sea = B.multi_polygon out;
      stats =
        {
          ways = nways;
          chains = List.length chains;
          closed;
          rings = List.length rings;
          outside = !outside;
          pieces = np;
          crossings = !crossings;
          dangling = !dangling;
          walk_rings = List.length walk_rings;
          islands = !islands;
          lakes = List.length lakes;
          background;
        };
      diagnostics = List.rev !diagnostics;
    }
  end

(* ---- Grid split ---- *)

let fdiv a b = if a >= 0 then a / b else -((-a + b - 1) / b)
let cdiv a b = -(fdiv (-a) b)

let append_polygon out (p : Geom.Polygon.t) =
  for k = 0 to Geom.Polygon.num_rings p - 1 do
    let c = Geom.Polygon.ring p k in
    for i = 0 to C.length c - 1 do
      B.add out (C.x c i) (C.y c i)
    done;
    B.end_part out
  done;
  B.end_polygon out

let split ~cell (mp : Geom.Multi_polygon.t) =
  if cell <= 0 then invalid_arg "Coastline.split: cell <= 0";
  let cells = Pair_tbl.create 64 in
  let builder key =
    match Pair_tbl.find_opt cells key with
    | Some b -> b
    | None ->
        let b = B.create () in
        Pair_tbl.add cells key b;
        b
  in
  let tmp = B.create () in
  let rec go (p : Geom.Polygon.t) =
    let bb = P.bbox (Geom.Polygon.ring p 0) in
    let i0 = fdiv bb.xmin cell and i1 = cdiv bb.xmax cell - 1 in
    let j0 = fdiv bb.ymin cell and j1 = cdiv bb.ymax cell - 1 in
    let i1 = max i0 i1 and j1 = max j0 j1 in
    if i0 = i1 && j0 = j1 then append_polygon (builder (i0, j0)) p
    else begin
      let halves =
        if i1 - i0 >= j1 - j0 then
          let mid = (i0 + i1 + 1) / 2 in
          [
            {
              xmin = bb.xmin;
              xmax = mid * cell;
              ymin = bb.ymin;
              ymax = bb.ymax;
            };
            {
              xmin = mid * cell;
              xmax = bb.xmax;
              ymin = bb.ymin;
              ymax = bb.ymax;
            };
          ]
        else
          let mid = (j0 + j1 + 1) / 2 in
          [
            {
              xmin = bb.xmin;
              xmax = bb.xmax;
              ymin = bb.ymin;
              ymax = mid * cell;
            };
            {
              xmin = bb.xmin;
              xmax = bb.xmax;
              ymin = mid * cell;
              ymax = bb.ymax;
            };
          ]
      in
      List.iter
        (fun h ->
          B.clear tmp;
          if Clip.polygon h p tmp then
            go (Geom.Multi_polygon.polygon (B.multi_polygon tmp) 0))
        halves
    end
  in
  for k = 0 to Geom.Multi_polygon.num_polygons mp - 1 do
    go (Geom.Multi_polygon.polygon mp k)
  done;
  Pair_tbl.fold (fun key b acc -> (key, B.multi_polygon b) :: acc) cells []
  |> List.sort (fun ((i, j), _) ((i', j'), _) -> compare_pair (j, i) (j', i'))

let area2 (mp : Geom.Multi_polygon.t) =
  let s = ref 0 in
  for k = 0 to Geom.Multi_polygon.num_polygons mp - 1 do
    s := !s + P.polygon_area2 (Geom.Multi_polygon.polygon mp k)
  done;
  !s

(* ---- Grid assembly ---- *)

type grid = { rect : rect; cell : int; i0 : int; j0 : int; i1 : int; j1 : int }

let grid (r : rect) ~cell =
  if cell <= 0 then invalid_arg "Coastline.grid: cell <= 0";
  let i0 = fdiv r.xmin cell and j0 = fdiv r.ymin cell in
  {
    rect = r;
    cell;
    i0;
    j0;
    i1 = max i0 (cdiv r.xmax cell - 1);
    j1 = max j0 (cdiv r.ymax cell - 1);
  }

let cell_rect g i j =
  {
    xmin = max (i * g.cell) g.rect.xmin;
    xmax = min ((i + 1) * g.cell) g.rect.xmax;
    ymin = max (j * g.cell) g.rect.ymin;
    ymax = min ((j + 1) * g.cell) g.rect.ymax;
  }

(* The closed segment (a, b) meets the closed rectangle: the boxes overlap and the
   segment's line leaves corners on both sides (or on it). *)
let touches (c : rect) ax ay bx by =
  max ax bx >= c.xmin
  && min ax bx <= c.xmax
  && max ay by >= c.ymin
  && min ay by <= c.ymax
  &&
  let o x y = P.orient ax ay bx by x y in
  let s1 = o c.xmin c.ymin
  and s2 = o c.xmax c.ymin
  and s3 = o c.xmax c.ymax
  and s4 = o c.xmin c.ymax in
  not
    ((s1 > 0 && s2 > 0 && s3 > 0 && s4 > 0)
    || (s1 < 0 && s2 < 0 && s3 < 0 && s4 < 0))

(* Ids of fragments and of their cut ends. A fragment is named after its way and its
   first vertex, so that fragments sort like the ways they come from; cut ends get
   negative node ids that no other end shares (the end flag keeps the end of one
   fragment apart from the start of another at the same vertex). Extension ways have
   negative ids from -1; their border ends get ids from [min_int]. *)
let id_bias = 1 lsl 24
let vertex_bits = 20
let fragment_id way v = ((way + id_bias) lsl vertex_bits) lor v

let cut_node way v ~at_end =
  let fid = fragment_id way v in
  let raw = (fid lsl 1) lor if at_end then 1 else 0 in
  if raw >= 0 then -(1 + raw)
  else
    (* Negative [fid] (way < -id_bias): keep bit 62 and bit 59 set so the result is
       always strictly negative and disjoint from positive OSM ids and [border_node]. *)
    min_int lor (1 lsl 59) lor (raw land ((1 lsl 59) - 1))

let border_node k = min_int + k
let way_of_fragment id = (id asr vertex_bits) - id_bias
let antimeridian = 1_800_000_000
let world_lon = 3_600_000_000

(* Synthetic node/way ids for antimeridian splits: positive synthetic way ids above
   2^38 keep [fragment_id] positive and preserve [way_of_fragment] round-tripping. *)
let antimeridian_node wid seg ~east =
  -((wid lsl 12) + (seg lsl 1) + (if east then 1 else 0) + (1 lsl 40))

let antimeridian_way_id wid part =
  if part = 0 then wid else (wid lsl 4) + part + (1 lsl 38)

let split_antimeridian (w : way) =
  let c = w.coords in
  let n = C.length c in
  if n < 2 then [ w ]
  else
    let rec has_jump k =
      k < n - 1
      && (abs (C.x c (k + 1) - C.x c k) > antimeridian || has_jump (k + 1))
    in
    if not (has_jump 0) then [ w ]
    else begin
      let parts = ref [] in
      let part_idx = ref 0 in
      let xs = ref [ C.x c 0 ] and ys = ref [ C.y c 0 ] in
      let cur_first = ref w.first_node in
      for k = 0 to n - 2 do
        let ax = C.x c k
        and ay = C.y c k
        and bx = C.x c (k + 1)
        and by = C.y c (k + 1) in
        let dx = bx - ax in
        if dx < -antimeridian then begin
          (* Eastbound crossing: ax > 0 -> +180°, then -180° -> bx < 0. *)
          let dx_u = dx + world_lon in
          let y_cut =
            ay
            + Float.to_int
                (Float.round
                   (float (by - ay) *. float (antimeridian - ax) /. float dx_u))
          in
          xs := antimeridian :: !xs;
          ys := y_cut :: !ys;
          let ax_arr = Array.of_list (List.rev !xs)
          and ay_arr = Array.of_list (List.rev !ys) in
          parts :=
            {
              id = antimeridian_way_id w.id !part_idx;
              first_node = !cur_first;
              last_node = antimeridian_node w.id k ~east:true;
              coords = C.of_arrays ax_arr ay_arr;
            }
            :: !parts;
          incr part_idx;
          cur_first := antimeridian_node w.id k ~east:false;
          xs := [ bx; -antimeridian ];
          ys := [ by; y_cut ]
        end
        else if dx > antimeridian then begin
          (* Westbound crossing: ax < 0 -> -180°, then +180° -> bx > 0. *)
          let dx_u = dx - world_lon in
          let y_cut =
            ay
            + Float.to_int
                (Float.round
                   (float (by - ay) *. float (-antimeridian - ax) /. float dx_u))
          in
          xs := -antimeridian :: !xs;
          ys := y_cut :: !ys;
          let ax_arr = Array.of_list (List.rev !xs)
          and ay_arr = Array.of_list (List.rev !ys) in
          parts :=
            {
              id = antimeridian_way_id w.id !part_idx;
              first_node = !cur_first;
              last_node = antimeridian_node w.id k ~east:false;
              coords = C.of_arrays ax_arr ay_arr;
            }
            :: !parts;
          incr part_idx;
          cur_first := antimeridian_node w.id k ~east:true;
          xs := [ bx; antimeridian ];
          ys := [ by; y_cut ]
        end
        else begin
          xs := bx :: !xs;
          ys := by :: !ys
        end
      done;
      let ax_arr = Array.of_list (List.rev !xs)
      and ay_arr = Array.of_list (List.rev !ys) in
      parts :=
        {
          id = antimeridian_way_id w.id !part_idx;
          first_node = !cur_first;
          last_node = w.last_node;
          coords = C.of_arrays ax_arr ay_arr;
        }
        :: !parts;
      List.rev !parts
    end

let fragments g (w : way) =
  let c = w.coords in
  let n = C.length c in
  if n < 2 then []
  else begin
    if n > 1 lsl vertex_bits then
      invalid_arg "Coastline.fragments: way with too many vertices";
    let cell = g.cell in
    let x0 = C.x c 0 and y0 = C.y c 0 in
    let xmin = ref x0 and xmax = ref x0 and ymin = ref y0 and ymax = ref y0 in
    for k = 1 to n - 1 do
      let x = C.x c k and y = C.y c k in
      if x < !xmin then xmin := x;
      if x > !xmax then xmax := x;
      if y < !ymin then ymin := y;
      if y > !ymax then ymax := y
    done;
    let w_lo_i = max g.i0 (cdiv !xmin cell - 1)
    and w_hi_i = min g.i1 (fdiv !xmax cell) in
    let w_lo_j = max g.j0 (cdiv !ymin cell - 1)
    and w_hi_j = min g.j1 (fdiv !ymax cell) in
    if w_hi_i < w_lo_i || w_hi_j < w_lo_j then []
    else if
      w_lo_i = w_hi_i && w_lo_j = w_hi_j
      &&
      let r = cell_rect g w_lo_i w_lo_j in
      !xmin >= r.xmin && !xmax <= r.xmax && !ymin >= r.ymin && !ymax <= r.ymax
    then
      [
        ( (w_lo_i, w_lo_j),
          {
            id = fragment_id w.id 0;
            first_node = w.first_node;
            last_node = w.last_node;
            coords = c;
          } );
      ]
    else begin
      let pairs = ref [] in
      for k = n - 2 downto 0 do
        let ax = C.x c k
        and ay = C.y c k
        and bx = C.x c (k + 1)
        and by = C.y c (k + 1) in
        (* A coordinate on a grid line touches the cells on both sides. *)
        let lo_i = max g.i0 (cdiv (min ax bx) cell - 1)
        and hi_i = min g.i1 (fdiv (max ax bx) cell) in
        let lo_j = max g.j0 (cdiv (min ay by) cell - 1)
        and hi_j = min g.j1 (fdiv (max ay by) cell) in
        for j = hi_j downto lo_j do
          for i = hi_i downto lo_i do
            if touches (cell_rect g i j) ax ay bx by then
              pairs := (j, i, k) :: !pairs
          done
        done
      done;
      let pairs = Array.of_list !pairs in
      Array.stable_sort compare_triple pairs;
      (* Maximal runs of consecutive segments in a cell. *)
      let out = ref [] in
      let emit i j a b =
        let first_node =
          if a = 0 then w.first_node else cut_node w.id a ~at_end:false
        in
        let last_node =
          if b + 1 = n - 1 then w.last_node
          else cut_node w.id (b + 1) ~at_end:true
        in
        out :=
          ( (i, j),
            {
              id = fragment_id w.id a;
              first_node;
              last_node;
              coords = C.sub c ~pos:a ~len:(b - a + 2);
            } )
          :: !out
      in
      let np = Array.length pairs in
      let s = ref 0 in
      while !s < np do
        let j, i, a = pairs.(!s) in
        let e = ref !s in
        while
          !e + 1 < np
          &&
          let j', i', k' = pairs.(!e + 1) in
          j' = j && i' = i
          && k'
             =
             let _, _, k = pairs.(!e) in
             k + 1
        do
          incr e
        done;
        let _, _, b = pairs.(!e) in
        emit i j a b;
        s := !e + 1
      done;
      List.rev !out
    end
  end

(* -- The global step: chain ends -- *)

type summary = {
  sid : int;
  sfirst : int;
  slast : int;
  vertices : int;
  fx : int;
  fy : int;
  lx : int;
  ly : int;
  any_inside : bool;
  any_outside : bool;
  near_d : float;
  near_side : int;
  near_end : int;
  sx : int;
  sy : int;
  px : int;
  py : int;
}

let side_code = function Some true -> 1 | Some false -> 0 | None -> -1

let summary_arrays (r : rect) ~id ~first_node ~last_node (xs : int array)
    (ys : int array) n =
  let any_inside = ref false and any_outside = ref false in
  for k = 0 to n - 1 do
    if inside r (Array.unsafe_get xs k) (Array.unsafe_get ys k) then
      any_inside := true
    else any_outside := true
  done;
  let xs_use, ys_use =
    if n = Array.length xs && n = Array.length ys then (xs, ys)
    else (Array.sub xs 0 n, Array.sub ys 0 n)
  in
  let near_d, near_side, near_end =
    match nearest_segment ~closed:false xs_use ys_use r.xmin r.ymin with
    | Some ((_, k, where) as hit) ->
        let d, side =
          side_of_nearest ~closed:false xs_use ys_use r.xmin r.ymin hit
        in
        (* At the way's first or last vertex, the side depends on the next way. *)
        let near_end =
          if where = 1 && k = 0 then 1
          else if where = 2 && k = n - 2 then 2
          else 0
        in
        (d, side_code side, near_end)
    | None -> (infinity, -1, 0)
  in
  let vx i = if n > 0 then Array.unsafe_get xs (max 0 (min (n - 1) i)) else 0 in
  let vy i = if n > 0 then Array.unsafe_get ys (max 0 (min (n - 1) i)) else 0 in
  {
    sid = id;
    sfirst = first_node;
    slast = last_node;
    vertices = n;
    fx = vx 0;
    fy = vy 0;
    lx = vx (n - 1);
    ly = vy (n - 1);
    any_inside = !any_inside;
    any_outside = !any_outside;
    near_d;
    near_side;
    near_end;
    sx = vx 1;
    sy = vy 1;
    px = vx (n - 2);
    py = vy (n - 2);
  }

let summary (r : rect) (w : way) =
  let xs, ys = C.to_arrays w.coords in
  summary_arrays r ~id:w.id ~first_node:w.first_node ~last_node:w.last_node xs
    ys (Array.length xs)

type dangling = {
  node : int;
  at_start : bool;
  x : int;
  y : int;
  feet : (int * side * int * int) list;
}

type ends = {
  erect : rect;
  e_ways : int;
  e_chains : int;
  e_closed : int;
  e_outside : int;
  crosses : bool;
  dangling : dangling array;
  fallback : bool;
  ediagnostics : diagnostic list;
}

type summary_chain = {
  sc_start_node : int;
  sc_end_node : int;
  sc_closed : bool;
  sc_fx : int;
  sc_fy : int;
  sc_lx : int;
  sc_ly : int;
  sc_members : int array;
}

(* Stitch way summaries directly without allocating per-way Bigarray stubs. *)
let stitch_summaries (summaries : summary array) diag =
  let seen = Int_tbl.create (max 16 (Array.length summaries)) in
  let sorted = Array.copy summaries in
  Array.stable_sort (fun (a : summary) b -> Int.compare a.sid b.sid) sorted;
  let ways_rev = ref [] in
  for k = 0 to Array.length sorted - 1 do
    let s = Array.unsafe_get sorted k in
    if Int_tbl.mem seen s.sid then diag (Duplicate_way { way = s.sid })
    else begin
      Int_tbl.add seen s.sid ();
      if s.vertices < 2 then diag (Short_way { way = s.sid })
      else ways_rev := s :: !ways_rev
    end
  done;
  let ways = Array.of_list (List.rev !ways_rev) in
  let n = Array.length ways in
  let outgoing = Int_tbl.create ((2 * n) + 1)
  and incoming = Int_tbl.create ((2 * n) + 1) in
  for i = n - 1 downto 0 do
    table_add outgoing ways.(i).sfirst i;
    table_add incoming ways.(i).slast i
  done;
  let degree t node =
    List.length (Option.value ~default:[] (Int_tbl.find_opt t node))
  in
  let reported = Int_tbl.create 16 in
  for i = 0 to n - 1 do
    let s = Array.unsafe_get ways i in
    let check_node node =
      if
        (not (Int_tbl.mem reported node))
        && (degree outgoing node > 1 || degree incoming node > 1)
      then begin
        Int_tbl.add reported node ();
        let ids t =
          List.map
            (fun idx -> ways.(idx).sid)
            (Option.value ~default:[] (Int_tbl.find_opt t node))
        in
        diag
          (Branching_node
             { node; incoming = ids incoming; outgoing = ids outgoing })
      end
    in
    check_node s.sfirst;
    check_node s.slast
  done;
  let used = Array.make n false in
  let chains = ref [] in
  let follow w0 =
    let s0 = ways.(w0) in
    let members = ref [ s0.sid ] in
    let last_s = ref s0 in
    used.(w0) <- true;
    let start = s0.sfirst in
    let rec go node =
      if node = start then (node, true)
      else
        match
          List.find_opt
            (fun i -> not used.(i))
            (Option.value ~default:[] (Int_tbl.find_opt outgoing node))
        with
        | None -> (node, false)
        | Some i ->
            used.(i) <- true;
            let si = ways.(i) in
            members := si.sid :: !members;
            last_s := si;
            go si.slast
    in
    let end_node, closed = go s0.slast in
    let sl = !last_s in
    chains :=
      {
        sc_start_node = start;
        sc_end_node = end_node;
        sc_closed = closed;
        sc_fx = s0.fx;
        sc_fy = s0.fy;
        sc_lx = sl.lx;
        sc_ly = sl.ly;
        sc_members = Array.of_list (List.rev !members);
      }
      :: !chains
  in
  let starts phase =
    for i = 0 to n - 1 do
      if (not used.(i)) && phase ways.(i).sfirst then follow i
    done
  in
  starts (fun node -> degree incoming node = 0);
  starts (fun node -> degree incoming node < degree outgoing node);
  starts (fun _ -> true);
  (n, ways, List.rev !chains)

let ends (r : rect) (summaries : summary array) =
  let diagnostics = ref [] in
  let diag d = diagnostics := d :: !diagnostics in
  let nways, ways, chains = stitch_summaries summaries diag in
  let by_id = Int_tbl.create (max 16 nways) in
  for i = 0 to nways - 1 do
    let s = Array.unsafe_get ways i in
    Int_tbl.add by_id s.sid s
  done;
  let outside = ref 0 and crosses = ref false and dangling = ref [] in
  List.iter
    (fun (ch : summary_chain) ->
      let any_in = ref false and any_out = ref false in
      for k = 0 to Array.length ch.sc_members - 1 do
        let s = Int_tbl.find by_id (Array.unsafe_get ch.sc_members k) in
        if s.any_inside then any_in := true;
        if s.any_outside then any_out := true
      done;
      if not !any_in then incr outside;
      if !any_in && !any_out then crosses := true;
      if not ch.sc_closed then begin
        let check ~at_start x y =
          if inside r x y && not (on_border r x y) then begin
            crosses := true;
            dangling :=
              {
                node = (if at_start then ch.sc_start_node else ch.sc_end_node);
                at_start;
                x;
                y;
                feet = border_feet r x y;
              }
              :: !dangling
          end
        in
        check ~at_start:true ch.sc_fx ch.sc_fy;
        check ~at_start:false ch.sc_lx ch.sc_ly
      end)
    chains;
  (* The fallback: the side of the nearest segment to the rectangle's corner (ties: the
     smallest way id); at a way's end vertex, with the segment of the adjacent way of
     its chain. *)
  let nearest =
    Array.fold_left
      (fun best s ->
        match best with
        | Some b
          when b.near_d <. s.near_d || (b.near_d =. s.near_d && b.sid <= s.sid)
          ->
            best
        | _ -> if s.near_d <. infinity && s.vertices >= 2 then Some s else best)
      None summaries
  in
  let fallback =
    match nearest with
    | None -> false
    | Some s -> (
        let x = r.xmin and y = r.ymin in
        let adj_neighbor ~want_pred target_id =
          let found = ref None in
          List.iter
            (fun (ch : summary_chain) ->
              if Option.is_none !found then
                let m = ch.sc_members in
                let k = Array.length m in
                for i = 0 to k - 1 do
                  if Array.unsafe_get m i = target_id then
                    if want_pred then
                      begin if i > 0 then
                        found := Some (Array.unsafe_get m (i - 1))
                      else if ch.sc_closed && k > 0 then
                        found := Some (Array.unsafe_get m (k - 1))
                      end
                    else if i + 1 < k then
                      found := Some (Array.unsafe_get m (i + 1))
                    else if ch.sc_closed && k > 0 then
                      found := Some (Array.unsafe_get m 0)
                done)
            chains;
          Option.bind !found (Int_tbl.find_opt by_id)
        in
        let side =
          match s.near_end with
          | 1 -> (
              match adj_neighbor ~want_pred:true s.sid with
              | Some p -> vertex_side x y (p.px, p.py) (s.fx, s.fy) (s.sx, s.sy)
              | None -> segment_side x y (s.fx, s.fy) (s.sx, s.sy))
          | 2 -> (
              match adj_neighbor ~want_pred:false s.sid with
              | Some q -> vertex_side x y (s.px, s.py) (s.lx, s.ly) (q.sx, q.sy)
              | None -> segment_side x y (s.px, s.py) (s.lx, s.ly))
          | _ -> (
              match s.near_side with
              | 1 -> Some true
              | 0 -> Some false
              | _ -> None)
        in
        match side with Some true -> true | Some false | None -> false)
  in
  {
    erect = r;
    e_ways = nways;
    e_chains = List.length chains;
    e_closed =
      List.length
        (List.filter (fun (ch : summary_chain) -> ch.sc_closed) chains);
    e_outside = !outside;
    crosses = !crosses;
    dangling = Array.of_list (List.rev !dangling);
    fallback;
    ediagnostics = List.rev !diagnostics;
  }

let blocked e (w : way) =
  let c = w.coords in
  let n = C.length c in
  let nd = Array.length e.dangling in
  if n < 2 || nd = 0 then []
  else begin
    let bb = P.bbox c in
    let out = ref [] in
    for di = 0 to nd - 1 do
      let d = Array.unsafe_get e.dangling di in
      let x = d.x and y = d.y in
      let rec check_feet fi = function
        | [] -> ()
        | (_, _, bx, by) :: rest ->
            if
              max x bx >= bb.xmin
              && min x bx <= bb.xmax
              && max y by >= bb.ymin
              && min y by <= bb.ymax
              &&
              let rec go k =
                k < n - 1
                &&
                let ax = C.x c k
                and ay = C.y c k
                and cx = C.x c (k + 1)
                and cy = C.y c (k + 1) in
                (not ((ax = x && ay = y) || (cx = x && cy = y)))
                && P.segments_intersect x y bx by ax ay cx cy
                || go (k + 1)
              in
              go 0
            then out := (di, fi) :: !out;
            check_feet (fi + 1) rest
      in
      check_feet 0 d.feet
    done;
    List.rev !out
  end

type foot_entry = {
  f_di : int;
  f_fi : int;
  f_coord : int; (* y for horizontal feet, x for vertical feet *)
  f_lo : int; (* min x for horizontal, min y for vertical *)
  f_hi : int; (* max x for horizontal, max y for vertical *)
  f_x : int;
  f_y : int;
  f_bx : int;
  f_by : int;
}

type blocker = {
  h_feet : foot_entry array; (* sorted by f_coord = y *)
  v_feet : foot_entry array; (* sorted by f_coord = x *)
}

let make_blocker (e : ends) =
  let hs = ref [] and vs = ref [] in
  Array.iteri
    (fun di (d : dangling) ->
      let x = d.x and y = d.y in
      List.iteri
        (fun fi (_, side, bx, by) ->
          match side with
          | Left | Right ->
              hs :=
                {
                  f_di = di;
                  f_fi = fi;
                  f_coord = y;
                  f_lo = min x bx;
                  f_hi = max x bx;
                  f_x = x;
                  f_y = y;
                  f_bx = bx;
                  f_by = by;
                }
                :: !hs
          | Bottom | Top ->
              vs :=
                {
                  f_di = di;
                  f_fi = fi;
                  f_coord = x;
                  f_lo = min y by;
                  f_hi = max y by;
                  f_x = x;
                  f_y = y;
                  f_bx = bx;
                  f_by = by;
                }
                :: !vs)
        d.feet)
    e.dangling;
  let cmp a b = Int.compare a.f_coord b.f_coord in
  let h_feet = Array.of_list !hs and v_feet = Array.of_list !vs in
  Array.sort cmp h_feet;
  Array.sort cmp v_feet;
  { h_feet; v_feet }

let lower_bound_foot (arr : foot_entry array) v =
  let lo = ref 0 and hi = ref (Array.length arr) in
  while !lo < !hi do
    let m = (!lo + !hi) lsr 1 in
    if (Array.unsafe_get arr m).f_coord < v then lo := m + 1 else hi := m
  done;
  !lo

let blocker_may_hit (blk : blocker) ~xmin ~ymin ~xmax ~ymax =
  let h = blk.h_feet in
  let nh = Array.length h in
  let rec scan_h idx =
    if idx >= nh then false
    else
      let f = Array.unsafe_get h idx in
      if f.f_coord > ymax then false
      else if f.f_hi >= xmin && f.f_lo <= xmax then true
      else scan_h (idx + 1)
  in
  if nh > 0 && scan_h (lower_bound_foot h ymin) then true
  else
    let v = blk.v_feet in
    let nv = Array.length v in
    let rec scan_v idx =
      if idx >= nv then false
      else
        let f = Array.unsafe_get v idx in
        if f.f_coord > xmax then false
        else if f.f_hi >= ymin && f.f_lo <= ymax then true
        else scan_v (idx + 1)
    in
    nv > 0 && scan_v (lower_bound_foot v xmin)

let blocked_indexed (blk : blocker) (w : way) =
  let c = w.coords in
  let n = C.length c in
  if n < 2 || (Array.length blk.h_feet = 0 && Array.length blk.v_feet = 0) then
    []
  else begin
    let bb = P.bbox c in
    let out = ref [] in
    let test_foot (f : foot_entry) =
      let x = f.f_x and y = f.f_y and bx = f.f_bx and by = f.f_by in
      let rec go k =
        k < n - 1
        &&
        let ax = C.x c k
        and ay = C.y c k
        and cx = C.x c (k + 1)
        and cy = C.y c (k + 1) in
        (not ((ax = x && ay = y) || (cx = x && cy = y)))
        && P.segments_intersect x y bx by ax ay cx cy
        || go (k + 1)
      in
      if go 0 then out := (f.f_di, f.f_fi) :: !out
    in
    let h = blk.h_feet in
    let nh = Array.length h in
    let idx = ref (lower_bound_foot h bb.ymin) in
    while !idx < nh && (Array.unsafe_get h !idx).f_coord <= bb.ymax do
      let f = Array.unsafe_get h !idx in
      if f.f_hi >= bb.xmin && f.f_lo <= bb.xmax then test_foot f;
      incr idx
    done;
    let v = blk.v_feet in
    let nv = Array.length v in
    let idx = ref (lower_bound_foot v bb.xmin) in
    while !idx < nv && (Array.unsafe_get v !idx).f_coord <= bb.xmax do
      let f = Array.unsafe_get v !idx in
      if f.f_hi >= bb.ymin && f.f_lo <= bb.ymax then test_foot f;
      incr idx
    done;
    !out
  end

type extension = {
  dnode : int;
  dat_start : bool;
  dx : int;
  dy : int;
  side : side;
  distance : int;
  bx : int;
  by : int;
  crossing : bool;
}

let extend e blocked =
  let is_blocked = Pair_tbl.create 16 in
  List.iter (fun k -> Pair_tbl.replace is_blocked k ()) blocked;
  let diagnostics = ref [] in
  let chosen = ref [] in
  let exts =
    Array.to_list
      (Array.mapi
         (fun di (d : dangling) ->
           let free =
             List.find_opt
               (fun (fi, (_, _, bx, by)) ->
                 (not (Pair_tbl.mem is_blocked (di, fi)))
                 && not
                      (List.exists
                         (fun (ex, ey, fx, fy) ->
                           P.segments_intersect d.x d.y bx by ex ey fx fy)
                         !chosen))
               (List.mapi (fun i f -> (i, f)) d.feet)
           in
           let distance, side, bx, by =
             match free with Some (_, f) -> f | None -> List.hd d.feet
           in
           diagnostics :=
             Dangling_end
               {
                 node = d.node;
                 at_start = d.at_start;
                 x = d.x;
                 y = d.y;
                 side;
                 distance;
               }
             :: !diagnostics;
           if Option.is_none free then
             diagnostics := Crossing_extension { node = d.node } :: !diagnostics;
           chosen := (d.x, d.y, bx, by) :: !chosen;
           {
             dnode = d.node;
             dat_start = d.at_start;
             dx = d.x;
             dy = d.y;
             side;
             distance;
             bx;
             by;
             crossing = Option.is_none free;
           })
         e.dangling)
  in
  (exts, List.rev !diagnostics)

let extension_way k x =
  let id = -(k + 1) in
  if x.dat_start then
    {
      id;
      first_node = border_node k;
      last_node = x.dnode;
      coords = C.of_arrays [| x.bx; x.dx |] [| x.by; x.dy |];
    }
  else
    {
      id;
      first_node = x.dnode;
      last_node = border_node k;
      coords = C.of_arrays [| x.dx; x.bx |] [| x.dy; x.by |];
    }

(* -- One cell -- *)

type cell_result = {
  crossed : bool;
  water : Geom.Multi_polygon.t;
  water_on_land : Geom.Multi_polygon.t;
  sides : bool array;
  cstats : stats;
  cdiagnostics : diagnostic list;
  land_diagnostics : diagnostic list;
}

let in_multi_polygon (mp : Geom.Multi_polygon.t) x y =
  let rec go k =
    k < Geom.Multi_polygon.num_polygons mp
    && ((match P.point_in_polygon (Geom.Multi_polygon.polygon mp k) x y with
          | P.Outside -> false
          | P.Inside | P.Boundary -> true)
       || go (k + 1))
  in
  go 0

let own_diagnostics =
  List.filter (function
    | Duplicate_way _ | Short_way _ | Branching_node _ -> false
    | _ -> true)

let cell_sea g i j ways =
  let r = cell_rect g i j in
  let res = sea ~background:true r ways in
  let crossed = res.stats.pieces > 0 in
  (* Water along a side: at three points (a coastline touching the side at one of them
     does not decide it). *)
  let water x y = in_multi_polygon res.sea x y in
  let side f =
    let n = List.length (List.filter Fun.id (List.map f [ 1; 2; 3 ])) in
    n >= 2
  in
  let at a b k = a + ((b - a) * k / 4) in
  let land_res = if crossed then res else sea ~background:false r ways in
  {
    crossed;
    water = res.sea;
    water_on_land = land_res.sea;
    sides =
      [|
        side (fun k -> water r.xmin (at r.ymin r.ymax k));
        side (fun k -> water r.xmax (at r.ymin r.ymax k));
        side (fun k -> water (at r.xmin r.xmax k) r.ymin);
        side (fun k -> water (at r.xmin r.xmax k) r.ymax);
      |];
    cstats =
      (if crossed then res.stats
       else { res.stats with lakes = land_res.stats.lakes });
    cdiagnostics = own_diagnostics res.diagnostics;
    land_diagnostics = own_diagnostics land_res.diagnostics;
  }

(* -- Cells without coastline -- *)

let fill g ~cells ~background =
  let nrows = g.j1 - g.j0 + 1 in
  let rows = Array.make nrows [] in
  for k = Array.length cells - 1 downto 0 do
    let i, j, s = cells.(k) in
    rows.(j - g.j0) <- (i, s) :: rows.(j - g.j0)
  done;
  (* A row's status at its lower and upper lines, from its first cell (its west side
     when the free run before it reaches the rectangle's border). *)
  let line ~upper = function
    | [] -> None
    | (i, (s : bool array)) :: _ ->
        Some (if i > g.i0 then s.(0) else if upper then s.(3) else s.(2))
  in
  let empty_row j =
    let rec below j' =
      if j' < 0 then above (j + 1)
      else
        match line ~upper:true rows.(j') with
        | Some s -> s
        | None -> below (j' - 1)
    and above j' =
      if j' >= nrows then background
      else
        match line ~upper:false rows.(j') with
        | Some s -> s
        | None -> above (j' + 1)
    in
    below (j - 1)
  in
  (* Resolve horizontal side-agreement conflicts (broken coastline cell where
     west cell's east side disagrees with east cell's west side) via vertical
     neighbors in adjacent rows so a single broken cell cannot flip a whole band. *)
  let row_status_at j' col ~upper =
    let rec scan prev_east = function
      | [] -> prev_east
      | (i, (s : bool array)) :: rest ->
          if col < i then
            match prev_east with Some e -> Some e | None -> Some s.(0)
          else if col = i then Some (if upper then s.(3) else s.(2))
          else scan (Some s.(1)) rest
    in
    scan None rows.(j')
  in
  let resolve_gap j col west_e east_w =
    if Bool.equal west_e east_w then west_e
    else
      match if j > 0 then row_status_at (j - 1) col ~upper:true else None with
      | Some v -> v
      | None -> (
          match
            if j + 1 < nrows then row_status_at (j + 1) col ~upper:false
            else None
          with
          | Some v -> v
          | None -> west_e)
  in
  let runs = ref [] in
  let emit j a b water =
    if water && a <= b then runs := (j + g.j0, a, b) :: !runs
  in
  for j = 0 to nrows - 1 do
    match rows.(j) with
    | [] -> emit j g.i0 g.i1 (empty_row j)
    | (i, s) :: rest ->
        emit j g.i0 (i - 1) s.(0);
        let rec go prev (ps : bool array) = function
          | [] -> emit j (prev + 1) g.i1 ps.(1)
          | (i, s) :: rest ->
              if prev + 1 <= i - 1 then
                emit j (prev + 1) (i - 1)
                  (resolve_gap j (prev + 1) ps.(1) s.(0));
              go i s rest
        in
        go i s rest
  done;
  let corner = match rows.(0) with [] -> empty_row 0 | (_, s) :: _ -> s.(0) in
  (List.rev !runs, corner)

let cell_ring g i j =
  let r = cell_rect g i j in
  let b = B.create () in
  List.iter
    (fun (x, y) -> B.add b x y)
    [ (r.xmin, r.ymin); (r.xmax, r.ymin); (r.xmax, r.ymax); (r.xmin, r.ymax) ];
  B.end_part b;
  B.end_polygon b;
  B.multi_polygon b

(* -- All of it, in memory -- *)

type grid_stats = {
  gways : int;
  gchains : int;
  gclosed : int;
  goutside : int;
  gdangling : int;
  cells : int;
  filled : int;
  gpieces : int;
  gcrossings : int;
  gwalk_rings : int;
  grings : int;
  gislands : int;
  glakes : int;
  gbackground : background;
}

type grid_result = {
  cells_water : ((int * int) * Geom.Multi_polygon.t) list;
  gstats : grid_stats;
  gdiagnostics : diagnostic list;
}

let sea_grid (r : rect) ~cell (ways : way array) =
  let g = grid r ~cell in
  if r.xmin >= r.xmax || r.ymin >= r.ymax then
    {
      cells_water = [];
      gstats =
        {
          gways = 0;
          gchains = 0;
          gclosed = 0;
          goutside = 0;
          gdangling = 0;
          cells = 0;
          filled = 0;
          gpieces = 0;
          gcrossings = 0;
          gwalk_rings = 0;
          grings = 0;
          gislands = 0;
          glakes = 0;
          gbackground = Land;
        };
      gdiagnostics = [ Invalid_rectangle ];
    }
  else begin
    let ways =
      let needs_split = ref false in
      for k = 0 to Array.length ways - 1 do
        let c = ways.(k).coords in
        for m = 0 to C.length c - 2 do
          if abs (C.x c (m + 1) - C.x c m) > antimeridian then
            needs_split := true
        done
      done;
      if not !needs_split then ways
      else
        Array.of_list (List.concat_map split_antimeridian (Array.to_list ways))
    in
    let e = ends r (Array.map (summary r) ways) in
    let exts, xdiag =
      extend e (List.concat_map (blocked e) (Array.to_list ways))
    in
    let all =
      Array.append ways (Array.of_list (List.mapi extension_way exts))
    in
    let by_cell = Pair_tbl.create 64 in
    Array.iter
      (fun w ->
        List.iter
          (fun ((i, j), f) ->
            Pair_tbl.replace by_cell (j, i)
              (f :: Option.value ~default:[] (Pair_tbl.find_opt by_cell (j, i))))
          (fragments g w))
      all;
    let keys =
      List.sort compare_pair
        (Pair_tbl.fold (fun k _ acc -> k :: acc) by_cell [])
    in
    let results =
      List.map
        (fun (j, i) ->
          ( (i, j),
            cell_sea g i j
              (Array.of_list (List.rev (Pair_tbl.find by_cell (j, i)))) ))
        keys
    in
    let crossed = List.filter (fun (_, c) -> c.crossed) results in
    let runs, corner =
      fill g
        ~cells:
          (Array.of_list
             (List.map (fun ((i, j), c) -> (i, j, c.sides)) crossed))
        ~background:e.fallback
    in
    let in_runs = Pair_tbl.create 64 in
    List.iter
      (fun (j, a, b) ->
        for i = a to b do
          Pair_tbl.replace in_runs (i, j) ()
        done)
      runs;
    let others = Pair_tbl.create 64 in
    List.iter
      (fun (k, c) -> if not c.crossed then Pair_tbl.replace others k c)
      results;
    let filled =
      List.concat_map
        (fun (j, a, b) ->
          List.init
            (b - a + 1)
            (fun k ->
              let i = a + k in
              match Pair_tbl.find_opt others (i, j) with
              | Some c -> ((i, j), c.water)
              | None -> ((i, j), cell_ring g i j)))
        runs
    in
    let coast =
      List.filter_map
        (fun (k, c) ->
          let w =
            if c.crossed then Some c.water
            else if Pair_tbl.mem in_runs k then None
            else Some c.water_on_land
          in
          match w with
          | Some w when Geom.Multi_polygon.num_polygons w > 0 -> Some (k, w)
          | _ -> None)
        results
    in
    let cells_water =
      List.sort
        (fun ((i, j), _) ((i', j'), _) -> compare_pair (j, i) (j', i'))
        (coast @ filled)
    in
    let sum f = List.fold_left (fun s (_, c) -> s + f c.cstats) 0 results in
    {
      cells_water;
      gstats =
        {
          gways = e.e_ways;
          gchains = e.e_chains;
          gclosed = e.e_closed;
          goutside = e.e_outside;
          gdangling = Array.length e.dangling;
          cells = List.length results;
          filled = List.length filled;
          gpieces = sum (fun s -> s.pieces);
          gcrossings = sum (fun s -> s.crossings);
          gwalk_rings = sum (fun s -> s.walk_rings);
          grings = sum (fun s -> s.rings);
          gislands = sum (fun s -> s.islands);
          glakes = sum (fun s -> s.lakes);
          gbackground =
            (if e.crosses then Walk else if corner then Sea else Land);
        };
      gdiagnostics =
        e.ediagnostics @ xdiag
        @ List.concat_map
            (fun (k, c) ->
              if c.crossed || Pair_tbl.mem in_runs k then c.cdiagnostics
              else c.land_diagnostics)
            results;
    }
  end
