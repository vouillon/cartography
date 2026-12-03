module C = Geom.Coords
module B = Geom.Builder
module P = Predicates

type way = { id : int; first_node : int; last_node : int; coords : C.t }
type side = Left | Right | Bottom | Top

type diagnostic =
  | Invalid_rectangle
  | Duplicate_way of { way : int }
  | Short_way of { way : int }
  | Branching_node of { node : int; incoming : int list; outgoing : int list }
  | Dangling_end of { node : int; at_start : bool; x : int; y : int; side : side; distance : int }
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

let side_name = function Left -> "left" | Right -> "right" | Bottom -> "bottom" | Top -> "top"
let ids l = String.concat "," (List.map string_of_int l)

let pp_diagnostic ppf d =
  let f = Format.fprintf in
  match d with
  | Invalid_rectangle -> f ppf "invalid rectangle"
  | Duplicate_way { way } -> f ppf "duplicate way %d" way
  | Short_way { way } -> f ppf "way %d has fewer than 2 vertices" way
  | Branching_node { node; incoming; outgoing } ->
      f ppf "node %d: ways in [%s], ways out [%s]" node (ids incoming) (ids outgoing)
  | Dangling_end { node; at_start; x; y; side; distance } ->
      f ppf "chain %s at node %d (%d,%d) inside the rectangle: extended to the %s side over %d"
        (if at_start then "starts" else "ends")
        node x y (side_name side) distance
  | Crossing_extension { node } -> f ppf "the extension at node %d meets a coastline" node
  | Unmatched_exit { x; y } -> f ppf "exit at (%d,%d) followed by another exit" x y
  | Broken_walk { x; y } -> f ppf "piece entering at (%d,%d) on no closed walk: dropped" x y
  | Walk_orientation { x; y } ->
      f ppf "border walk through (%d,%d) is counter-clockwise: dropped" x y
  | Degenerate_ring { node } -> f ppf "degenerate ring at node %d" node
  | Island_on_land { node } -> f ppf "island at node %d not in water: dropped" node
  | Water_in_water { node } -> f ppf "water ring at node %d inside water: dropped" node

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

type result = { sea : Geom.Multi_polygon.t; stats : stats; diagnostics : diagnostic list }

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
    if n = 0 || Geom.Ints.get v.xs (n - 1) <> x || Geom.Ints.get v.ys (n - 1) <> y then begin
      Geom.Ints.add v.xs x;
      Geom.Ints.add v.ys y
    end

  (* As a ring: drops the closing vertices equal to the first. *)
  let unclose v =
    while length v > 1 && x v 0 = x v (length v - 1) && y v 0 = y v (length v - 1) do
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

let table_add t k v = Hashtbl.replace t k (v :: Option.value ~default:[] (Hashtbl.find_opt t k))

let stitch (ways : way array) diag =
  (* Duplicates and short ways out; ways in id order (deterministic results). *)
  let seen = Hashtbl.create 16 in
  let ways =
    Array.to_list ways
    |> List.stable_sort (fun (a : way) b -> compare a.id b.id)
    |> List.filter (fun (w : way) ->
        if Hashtbl.mem seen w.id then (
          diag (Duplicate_way { way = w.id });
          false)
        else begin
          Hashtbl.add seen w.id ();
          if C.length w.coords < 2 then (
            diag (Short_way { way = w.id });
            false)
          else true
        end)
    |> Array.of_list
  in
  let n = Array.length ways in
  let outgoing = Hashtbl.create (2 * n + 1) and incoming = Hashtbl.create (2 * n + 1) in
  for i = n - 1 downto 0 do
    table_add outgoing ways.(i).first_node i;
    table_add incoming ways.(i).last_node i
  done;
  let degree t node = List.length (Option.value ~default:[] (Hashtbl.find_opt t node)) in
  (* Branching nodes, in order of first appearance. *)
  let reported = Hashtbl.create 16 in
  Array.iter
    (fun (w : way) ->
      List.iter
        (fun node ->
          if (not (Hashtbl.mem reported node)) && (degree outgoing node > 1 || degree incoming node > 1)
          then begin
            Hashtbl.add reported node ();
            let ids t =
              List.map (fun i -> ways.(i).id) (Option.value ~default:[] (Hashtbl.find_opt t node))
            in
            diag (Branching_node { node; incoming = ids incoming; outgoing = ids outgoing })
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
          List.find_opt (fun i -> not used.(i)) (Option.value ~default:[] (Hashtbl.find_opt outgoing node))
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
  let starts phase = Array.iteri (fun i (w : way) -> if (not used.(i)) && phase w.first_node then follow i) ways in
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
let tangent = function Top -> (1, 0) | Right -> (0, -1) | Bottom -> (-1, 0) | Left -> (0, 1)

(* Corners clockwise from the top-left, with their positions. *)
let corners r =
  let w = r.xmax - r.xmin and h = r.ymax - r.ymin in
  [| (0, r.xmin, r.ymax); (w, r.xmax, r.ymax); (w + h, r.xmax, r.ymin); ((2 * w) + h, r.xmin, r.ymin) |]

(* The border points of an inside point (feet of the perpendiculars on the four
   sides), nearest first; ties: left, right, bottom, top. *)
let border_feet r x y =
  [ (x - r.xmin, Left, r.xmin, y); (r.xmax - x, Right, r.xmax, y); (y - r.ymin, Bottom, x, r.ymin);
    (r.ymax - y, Top, x, r.ymax) ]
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
  { kind; coords; bbox = P.bbox coords; area = Float.abs (P.signed_area2_float coords); node }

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
      match P.midpoint_in_ring outer.coords (C.x c i) (C.y c i) (C.x c j) (C.y c j) with
      | P.Inside -> true
      | Outside -> false
      | Boundary -> midpoints (i + 1)
  in
  vertices 0

(* ---- Background when no piece crosses the rectangle ---- *)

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
        | P.Inside ->
            let a = Float.abs (P.signed_area2_float c) in
            (match !innermost with
             | Some (a', _) when a' <= a -> ()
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
        (* Nearest segment: (distance, chain, segment index, where), where = 0 inside the
           segment, 1 at its start, 2 at its end. *)
        let best = ref None in
        let fx = float px and fy = float py in
        List.iter
          (fun ch ->
            let n = Array.length ch.xs in
            let segs = if ch.closed then n else n - 1 in
            for k = 0 to segs - 1 do
              let k' = if k + 1 = n then 0 else k + 1 in
              let ax = float ch.xs.(k) and ay = float ch.ys.(k) in
              let bx = float ch.xs.(k') and by = float ch.ys.(k') in
              let dx = bx -. ax and dy = by -. ay in
              let l2 = (dx *. dx) +. (dy *. dy) in
              let t = if l2 = 0. then 0. else (((fx -. ax) *. dx) +. ((fy -. ay) *. dy)) /. l2 in
              let where, qx, qy =
                if t <= 0. then (1, ax, ay) else if t >= 1. then (2, bx, by) else (0, ax +. (t *. dx), ay +. (t *. dy))
              in
              let d = ((fx -. qx) *. (fx -. qx)) +. ((fy -. qy) *. (fy -. qy)) in
              match !best with
              | Some (d', _, _, _) when d' <= d -> ()
              | _ -> best := Some (d, ch, k, where)
            done)
          chains;
        Option.bind !best (fun (_, ch, k, where) ->
            let n = Array.length ch.xs in
            let pt i =
              let i = ((i mod n) + n) mod n in
              (ch.xs.(i), ch.ys.(i))
            in
            let left (ax, ay) (bx, by) = P.orient ax ay bx by px py in
            let a = pt k and b = pt (k + 1) in
            let vertex u v w =
              let turn = (let ux, uy = u and vx, vy = v and wx, wy = w in P.orient ux uy vx vy wx wy) in
              let l1 = left u v and l2 = left v w in
              if l1 = 0 && l2 = 0 then None
              else
                let on_land = if turn >= 0 then l1 > 0 && l2 > 0 else l1 > 0 || l2 > 0 in
                Some (not on_land)
            in
            match where with
            | 1 when ch.closed || k > 0 -> vertex (pt (k - 1)) a b
            | 2 when ch.closed || k + 2 < n -> vertex a b (pt (k + 2))
            | _ ->
                let s = left a b in
                if s = 0 then None else Some (s < 0))

(* ---- The algorithm ---- *)

type kind = Entry | Exit

type event = {
  pos : int;
  rank : int;  (** 0: along the border backwards, 1: into the rectangle, 2: forwards. *)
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
        let c = compare (a.ekind = Entry) (b.ekind = Entry) in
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
          if e.ekind = !k then alternates := false;
          k := e.ekind)
        group;
      if not !alternates then begin
        let exits = List.filter (fun e -> e.ekind = Exit) (Array.to_list group) in
        let entries = List.filter (fun e -> e.ekind = Entry) (Array.to_list group) in
        let rec weave want xs es =
          match (want, xs, es) with
          | _, [], l | _, l, [] -> l
          | Exit, x :: xs, es -> x :: weave Entry xs es
          | Entry, xs, e :: es -> e :: weave Exit xs es
        in
        List.iteri
          (fun k e -> events.(!i + k) <- e)
          (weave (if prev = Exit then Entry else Exit) exits entries)
      end
    end;
    i := !j
  done

let sea (r : Clip.rect) (ways : way array) =
  let diagnostics = ref [] in
  let diag d = diagnostics := d :: !diagnostics in
  let empty_stats =
    {
      ways = 0; chains = 0; closed = 0; rings = 0; outside = 0; pieces = 0; crossings = 0; dangling = 0;
      walk_rings = 0; islands = 0; lakes = 0; background = Land;
    }
  in
  if r.xmin >= r.xmax || r.ymin >= r.ymax then
    { sea = Geom.Multi_polygon.empty; stats = empty_stats; diagnostics = [ Invalid_rectangle ] }
  else begin
    let nways, chains = stitch ways diag in
    (* Pieces (vertex arrays, entering first) and rings inside. *)
    let pieces = ref [] and rings = ref [] and outside = ref 0 and dangling = ref 0 and crossings = ref 0 in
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
            && (let k' = if k + 1 = n then 0 else k + 1 in
                let ax = ch.xs.(k) and ay = ch.ys.(k) and cx = ch.xs.(k') and cy = ch.ys.(k') in
                (not ((ax = x && ay = y) || (cx = x && cy = y)))
                && P.segments_intersect x y bx by ax ay cx cy
               || go (k + 1))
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
          else rings := { ring with kind = (if sign > 0 then Island else Lake) } :: !rings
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
                let free = List.find_opt (fun (_, _, bx, by) -> not (meets x y bx by)) feet in
                let distance, side, bx, by = match free with Some f -> f | None -> List.hd feet in
                diag (Dangling_end { node; at_start; x; y; side; distance });
                if free = None then diag (Crossing_extension { node });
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
    let pieces = Array.of_list (List.rev !pieces) in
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
        if P.det_sign tx ry ty rx <> 0 then 1 else if (tx * rx) + (ty * ry) < 0 then 0 else 2
      in
      { pos = position r x y; rank; rx; ry; ekind; piece = p }
    in
    let events =
      Array.init (2 * np) (fun k -> event (if k mod 2 = 0 then Entry else Exit) (k / 2))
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
        if events.(k).ekind = Entry then nxt := k
      done
    done;
    let exit_index = Array.make np 0 and entry_index = Array.make np 0 in
    Array.iteri
      (fun k e -> match e.ekind with Entry -> entry_index.(e.piece) <- k | Exit -> exit_index.(e.piece) <- k)
      events;
    let succ = Array.make np (-1) in
    for p = 0 to np - 1 do
      let i = exit_index.(p) in
      let j = next_entry.(i) in
      succ.(p) <- events.(j).piece;
      (* Unmatched exit: the next event is another exit. *)
      let k = (i + 1) mod ne in
      if events.(k).ekind = Exit && k <> i then begin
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
          let add_corners pred = Array.iter (fun (c, x, y) -> if pred c then V.add v x y) corners in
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
      else if chains = [] then Land
      else
        let candidates = [ (r.xmin, r.ymin); (r.xmax, r.ymin); (r.xmax, r.ymax); (r.xmin, r.ymax) ] in
        let rec decide = function
          | [] -> Land
          | (x, y) :: rest -> (
              match water_at chains x y with Some true -> Sea | Some false -> Land | None -> decide rest)
        in
        decide candidates
    in
    let rect_rings =
      if background = Sea then
        [ make_ring Rect_ring 0 [| r.xmin; r.xmax; r.xmax; r.xmin |] [| r.ymin; r.ymin; r.ymax; r.ymax |] ]
      else []
    in
    (* Nesting of the closed rings. *)
    let all = Array.of_list (walk_rings @ rect_rings @ rings) in
    let parent k =
      let ring = all.(k) in
      let best = ref (-1) in
      Array.iteri
        (fun c cand ->
          if c <> k && cand.area > ring.area && (!best < 0 || cand.area < all.(!best).area)
             && contains cand ring
          then best := c)
        all;
      !best
    in
    let is_water k = match k with Walk_ring | Rect_ring | Lake -> true | Island -> false in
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
            if p >= 0 && is_water all.(p).kind then diag (Water_in_water { node = ring.node })
            else lakes := k :: !lakes
        | Walk_ring | Rect_ring -> ())
      all;
    let lakes = List.rev !lakes in
    (* Output: water rings counter-clockwise, holes clockwise. *)
    let out = B.create () in
    let add_ring ~ccw ring =
      let c = ring.coords in
      let n = C.length c in
      let reverse = (P.ring_sign c > 0) <> ccw in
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
let cdiv a b = -fdiv (-a) b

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
  let cells = Hashtbl.create 64 in
  let builder key =
    match Hashtbl.find_opt cells key with
    | Some b -> b
    | None ->
        let b = B.create () in
        Hashtbl.add cells key b;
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
          [ { xmin = bb.xmin; xmax = mid * cell; ymin = bb.ymin; ymax = bb.ymax };
            { xmin = mid * cell; xmax = bb.xmax; ymin = bb.ymin; ymax = bb.ymax } ]
        else
          let mid = (j0 + j1 + 1) / 2 in
          [ { xmin = bb.xmin; xmax = bb.xmax; ymin = bb.ymin; ymax = mid * cell };
            { xmin = bb.xmin; xmax = bb.xmax; ymin = mid * cell; ymax = bb.ymax } ]
      in
      List.iter
        (fun h ->
          B.clear tmp;
          if Clip.polygon h p tmp then go (Geom.Multi_polygon.polygon (B.multi_polygon tmp) 0))
        halves
    end
  in
  for k = 0 to Geom.Multi_polygon.num_polygons mp - 1 do
    go (Geom.Multi_polygon.polygon mp k)
  done;
  Hashtbl.fold (fun key b acc -> (key, B.multi_polygon b) :: acc) cells []
  |> List.sort (fun ((i, j), _) ((i', j'), _) -> compare (j, i) (j', i'))

let area2 (mp : Geom.Multi_polygon.t) =
  let s = ref 0 in
  for k = 0 to Geom.Multi_polygon.num_polygons mp - 1 do
    s := !s + P.polygon_area2 (Geom.Multi_polygon.polygon mp k)
  done;
  !s
