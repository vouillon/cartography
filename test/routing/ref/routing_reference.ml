(* Naive reference implementation of the routing graph extraction rules.
   Deliberately simple: lists, Hashtbls, one literal step per rule. *)

type edge = {
  way : int;
  source : int;
  target : int;
  length_dm : int;
  shape : (int * int) list;
  times : (int option * int option) array;
}

type graph = { vertices : (int * int * int) list; edges : edge list }
type node = { id : int; lon : int; lat : int; tags : (string * string) list }
type way = { wid : int; refs : int list; wtags : (string * string) list }

(* ---------- Tags ---------- *)

(* [tag tags k]: the value of key [k]; the smallest value (byte order) if the
   key occurs several times. *)
let tag tags k =
  List.fold_left
    (fun acc (k', v) ->
      if not (String.equal k k') then acc
      else
        match acc with
        | None -> Some v
        | Some v0 -> if String.compare v v0 < 0 then Some v else acc)
    None tags

let has_key tags k = List.exists (fun (k', _) -> String.equal k k') tags

let tag_in tags k set =
  match tag tags k with Some v -> List.mem v set | None -> false

(* ---------- Profiles ---------- *)

type profile = Car | Bicycle | Foot

let profiles = [| Car; Bicycle; Foot |]

type decision = Denied | Allowed | Undecided

let denied_values =
  [
    "no";
    "private";
    "agricultural";
    "forestry";
    "emergency";
    "psv";
    "military";
    "delivery";
  ]

let allowed_values =
  [
    "yes";
    "permissive";
    "designated";
    "destination";
    "customers";
    "official";
    "permit";
  ]

let access_keys = function
  | Car -> [ "motorcar"; "motor_vehicle"; "vehicle"; "access" ]
  | Bicycle -> [ "bicycle"; "vehicle"; "access" ]
  | Foot -> [ "foot"; "access" ]

let decision p tags =
  let rec go = function
    | [] -> Undecided
    | k :: rest -> (
        match tag tags k with
        | Some v when List.mem v denied_values -> Denied
        | Some v when List.mem v allowed_values -> Allowed
        | _ -> go rest)
  in
  go (access_keys p)

let speed_table = function
  | Car ->
      [
        ("motorway", 110);
        ("motorway_link", 60);
        ("trunk", 90);
        ("trunk_link", 50);
        ("primary", 70);
        ("primary_link", 45);
        ("secondary", 60);
        ("secondary_link", 40);
        ("tertiary", 50);
        ("tertiary_link", 35);
        ("unclassified", 40);
        ("residential", 30);
        ("living_street", 10);
        ("service", 15);
        ("road", 30);
        ("ferry", 10);
      ]
  | Bicycle ->
      [
        ("trunk", 18);
        ("trunk_link", 18);
        ("primary", 18);
        ("primary_link", 18);
        ("secondary", 18);
        ("secondary_link", 18);
        ("tertiary", 18);
        ("tertiary_link", 18);
        ("unclassified", 18);
        ("residential", 18);
        ("road", 15);
        ("living_street", 10);
        ("service", 15);
        ("track", 12);
        ("path", 12);
        ("cycleway", 18);
        ("footway", 6);
        ("pedestrian", 6);
        ("ferry", 10);
      ]
  | Foot ->
      [
        ("trunk", 5);
        ("trunk_link", 5);
        ("primary", 5);
        ("primary_link", 5);
        ("secondary", 5);
        ("secondary_link", 5);
        ("tertiary", 5);
        ("tertiary_link", 5);
        ("unclassified", 5);
        ("residential", 5);
        ("road", 5);
        ("living_street", 5);
        ("service", 5);
        ("track", 5);
        ("path", 5);
        ("cycleway", 5);
        ("footway", 5);
        ("pedestrian", 5);
        ("bridleway", 5);
        ("steps", 3);
        ("ferry", 10);
      ]

(* ---------- maxspeed ---------- *)

let is_digit c = c >= '0' && c <= '9'

(* Value of a non-empty run of ASCII digits, saturated at 1_000_000_000 (any
   saturated value is far out of the accepted range, in km/h or mph). *)
let digits_value s =
  let cap = 1_000_000_000 in
  let n = ref 0 in
  String.iter
    (fun c ->
      let d = Char.code c - Char.code '0' in
      if !n < cap then n := min cap ((!n * 10) + d))
    s;
  !n

let parse_maxspeed s =
  let in_range n = if n >= 1 && n <= 300 then Some n else None in
  if s = "none" then None
  else if s = "walk" then in_range 5
  else
    let len = String.length s in
    (* number of leading digits *)
    let i = ref 0 in
    while !i < len && is_digit s.[!i] do
      incr i
    done;
    let nd = !i in
    if nd = 0 then None
    else
      let n = digits_value (String.sub s 0 nd) in
      let rest = String.sub s nd (len - nd) in
      let unit_ =
        if String.length rest > 0 && rest.[0] = ' ' then
          String.sub rest 1 (String.length rest - 1)
        else rest
      in
      if rest = "" then in_range n
      else if unit_ = "mph" then
        in_range (Float.to_int (Float.round (float n *. 1.609344)))
      else if unit_ = "km/h" || unit_ = "kmh" || unit_ = "kph" then in_range n
      else None

(* ---------- Way speeds ---------- *)

let fwd_set = [ "yes"; "true"; "1" ]
let bwd_set = [ "-1"; "reverse" ]
let closed_set = [ "reversible"; "alternating" ]
let both_set = [ "no"; "false"; "0" ]

(* direction as (forward allowed, backward allowed) *)
let car_direction tags cls =
  match tag tags "oneway" with
  | Some o when List.mem o fwd_set -> (true, false)
  | Some o when List.mem o bwd_set -> (false, true)
  | Some o when List.mem o closed_set -> (false, false)
  | Some o when List.mem o both_set -> (true, true)
  | _ ->
      if
        tag_in tags "junction" [ "roundabout"; "circular" ]
        || cls = "motorway" || cls = "motorway_link"
      then (true, false)
      else (true, true)

let bicycle_direction tags cls =
  match tag tags "oneway:bicycle" with
  | Some o when List.mem o fwd_set -> (true, false)
  | Some o when List.mem o bwd_set -> (false, true)
  | Some o when List.mem o closed_set -> (false, false)
  | Some o when List.mem o both_set -> (true, true)
  | _ ->
      let opposite = [ "opposite"; "opposite_lane"; "opposite_track" ] in
      if
        List.exists
          (fun k -> tag_in tags k opposite)
          [ "cycleway"; "cycleway:left"; "cycleway:right"; "cycleway:both" ]
      then (true, true)
      else car_direction tags cls

let foot_direction tags =
  match tag tags "oneway:foot" with
  | Some o when List.mem o fwd_set -> (true, false)
  | Some o when List.mem o bwd_set -> (false, true)
  | Some o when List.mem o closed_set -> (false, false)
  | _ -> (true, true)

let profile_speed tags p =
  let closed = (None, None) in
  (* 1. *)
  if tag tags "area" = Some "yes" then closed
  else
    (* 2. *)
    let cls =
      if tag tags "route" = Some "ferry" then Some "ferry"
      else tag tags "highway"
    in
    match cls with
    | None -> closed
    | Some cls -> (
        (* 3. *)
        match List.assoc_opt cls (speed_table p) with
        | None -> closed
        | Some class_speed ->
            (* 4. *)
            if decision p tags = Denied then closed
            else
              (* 5. *)
              let maxspeed =
                if cls = "ferry" then None
                else Option.bind (tag tags "maxspeed") parse_maxspeed
              in
              let speed =
                match (p, maxspeed) with
                | Car, Some m -> m
                | Car, None -> class_speed
                | Bicycle, Some m -> min class_speed m
                | Bicycle, None -> class_speed
                | Foot, _ -> class_speed
              in
              (* 6. *)
              let f, b =
                match p with
                | Car -> car_direction tags cls
                | Bicycle -> bicycle_direction tags cls
                | Foot -> foot_direction tags
              in
              ((if f then Some speed else None), if b then Some speed else None)
        )

let profile_speeds tags = Array.map (profile_speed tags) profiles

let routable speeds =
  Array.exists (fun (f, b) -> Option.is_some f || Option.is_some b) speeds

(* ---------- Barriers ---------- *)

let blocked_set = function
  | Car ->
      [
        "bollard";
        "block";
        "bus_trap";
        "chain";
        "cycle_barrier";
        "debris";
        "fence";
        "full-height_turnstile";
        "hedge";
        "jersey_barrier";
        "kissing_gate";
        "log";
        "motorcycle_barrier";
        "stile";
        "turnstile";
        "wall";
      ]
  | Bicycle ->
      [
        "fence";
        "full-height_turnstile";
        "hedge";
        "kissing_gate";
        "stile";
        "turnstile";
        "wall";
      ]
  | Foot -> [ "fence"; "hedge"; "wall" ]

let is_barrier tags = has_key tags "barrier"

let blocks p tags =
  if not (is_barrier tags) then false
  else
    match decision p tags with
    | Denied -> true
    | Allowed -> false
    | Undecided -> tag_in tags "barrier" (blocked_set p)

let node_blocks tags = Array.map (fun p -> blocks p tags) profiles

(* ---------- Graph ---------- *)

let distance_m lon1 lat1 lon2 lat2 =
  let r = 6371008.8 in
  let rad x = float_of_int x *. 1e-7 *. Float.pi /. 180. in
  let p1 = rad lat1 and p2 = rad lat2 in
  let dp = p2 -. p1 and dl = rad lon2 -. rad lon1 in
  let s1 = sin (dp /. 2.) and s2 = sin (dl /. 2.) in
  let a = (s1 *. s1) +. (cos p1 *. cos p2 *. s2 *. s2) in
  2. *. r *. asin (sqrt a)

let time_ds length_dm s = ((length_dm * 36) + (5 * s)) / (10 * s)

let of_elements ~nodes ~ways =
  let node_tbl : (int, node) Hashtbl.t = Hashtbl.create 1024 in
  List.iter (fun (n : node) -> Hashtbl.replace node_tbl n.id n) nodes;
  let located id = Hashtbl.mem node_tbl id in
  let coords id =
    let n = Hashtbl.find node_tbl id in
    (n.lon, n.lat)
  in
  let barrier id =
    match Hashtbl.find_opt node_tbl id with
    | Some n -> is_barrier n.tags
    | None -> false
  in
  let node_blocks_p p id =
    match Hashtbl.find_opt node_tbl id with
    | Some n -> blocks p n.tags
    | None -> false
  in
  (* routable ways with their speeds *)
  let routable_ways =
    List.filter_map
      (fun w ->
        let speeds = profile_speeds w.wtags in
        if routable speeds then Some (w, speeds) else None)
      ways
  in
  (* uses(n) over all route rows *)
  let uses : (int, int) Hashtbl.t = Hashtbl.create 1024 in
  List.iter
    (fun (w, _) ->
      List.iter
        (fun n ->
          let c = Option.value (Hashtbl.find_opt uses n) ~default:0 in
          Hashtbl.replace uses n (c + 1))
        w.refs)
    routable_ways;
  let uses_of n = Option.value (Hashtbl.find_opt uses n) ~default:0 in
  let edges = ref [] in
  List.iter
    (fun (w, speeds) ->
      let rows = Array.of_list w.refs in
      let nrows = Array.length rows in
      let loc = Array.map located rows in
      let vertex_row =
        Array.init nrows (fun r ->
            loc.(r)
            && (uses_of rows.(r) >= 2
               || barrier rows.(r)
               || r = 0
               || r = nrows - 1
               || (r > 0 && not loc.(r - 1))
               || (r < nrows - 1 && not loc.(r + 1))))
      in
      (* inclusive running count of vertex rows *)
      let number = Array.make nrows 0 in
      let count = ref 0 in
      for r = 0 to nrows - 1 do
        if vertex_row.(r) then incr count;
        number.(r) <- !count
      done;
      (* hops, in seq order: first row index *)
      let hops = ref [] in
      for r = 0 to nrows - 2 do
        if loc.(r) && loc.(r + 1) && rows.(r) <> rows.(r + 1) then
          hops := r :: !hops
      done;
      let hops = List.rev !hops in
      (* group hops by the number of their first row, keeping hop order *)
      let groups : (int, int list) Hashtbl.t = Hashtbl.create 16 in
      let order = ref [] in
      List.iter
        (fun r ->
          let k = number.(r) in
          match Hashtbl.find_opt groups k with
          | None ->
              order := k :: !order;
              Hashtbl.replace groups k [ r ]
          | Some l -> Hashtbl.replace groups k (r :: l))
        hops;
      List.iter
        (fun k ->
          let hs = List.rev (Hashtbl.find groups k) in
          (* consecutive check *)
          let rec check = function
            | a :: (b :: _ as rest) ->
                if b <> a + 1 then
                  failwith "routing_reference: non-consecutive hops";
                check rest
            | _ -> ()
          in
          check hs;
          let first = List.hd hs in
          let last = List.nth hs (List.length hs - 1) in
          let source = rows.(first) and target = rows.(last + 1) in
          let shape =
            coords source :: List.map (fun r -> coords rows.(r + 1)) hs
          in
          let length_m =
            List.fold_left
              (fun acc r ->
                let lon1, lat1 = coords rows.(r)
                and lon2, lat2 = coords rows.(r + 1) in
                acc +. distance_m lon1 lat1 lon2 lat2)
              0.0 hs
          in
          let length_dm = Float.to_int (Float.round (length_m *. 10.)) in
          let times =
            Array.mapi
              (fun i p ->
                let fs, bs = speeds.(i) in
                let ok =
                  (not (node_blocks_p p source)) && not (node_blocks_p p target)
                in
                let t = function
                  | Some s when ok -> Some (time_ds length_dm s)
                  | _ -> None
                in
                (t fs, t bs))
              profiles
          in
          edges :=
            { way = w.wid; source; target; length_dm; shape; times } :: !edges)
        (List.rev !order))
    routable_ways;
  let edges = List.rev !edges in
  let seen : (int, unit) Hashtbl.t = Hashtbl.create 1024 in
  let vertices = ref [] in
  let add id =
    if not (Hashtbl.mem seen id) then begin
      Hashtbl.replace seen id ();
      let lon, lat = coords id in
      vertices := (id, lon, lat) :: !vertices
    end
  in
  List.iter
    (fun e ->
      add e.source;
      add e.target)
    edges;
  { vertices = List.rev !vertices; edges }

(* ---------- PBF ---------- *)

let of_pbf path =
  let nodes = ref [] and ways = ref [] in
  Osm_pbf.Reader.with_file path (fun r ->
      Osm_pbf.Reader.iter ~domains:1 r (fun (b : Osm_pbf.Block.t) ->
          let strings =
            Array.init (Osm_pbf.Block.string_count b) (Osm_pbf.Block.string b)
          in
          let tags_of (t : Osm_pbf.Block.tags) i =
            let lo = Int32.to_int t.offsets.{i}
            and hi = Int32.to_int t.offsets.{i + 1} in
            List.init (hi - lo) (fun j ->
                ( strings.(Int32.to_int t.keys.{lo + j}),
                  strings.(Int32.to_int t.values.{lo + j}) ))
          in
          let ns = b.nodes in
          for i = 0 to Osm_pbf.Block.node_count b - 1 do
            nodes :=
              {
                id = Int64.to_int ns.ids.{i};
                lon = Int32.to_int ns.lons.{i};
                lat = Int32.to_int ns.lats.{i};
                tags = tags_of ns.tags i;
              }
              :: !nodes
          done;
          let ws = b.ways in
          for i = 0 to Osm_pbf.Block.way_count b - 1 do
            let lo = Int32.to_int ws.ref_offsets.{i}
            and hi = Int32.to_int ws.ref_offsets.{i + 1} in
            let refs =
              List.init (hi - lo) (fun j -> Int64.to_int ws.refs.{lo + j})
            in
            ways :=
              { wid = Int64.to_int ws.ids.{i}; refs; wtags = tags_of ws.tags i }
              :: !ways
          done));
  of_elements ~nodes:(List.rev !nodes) ~ways:(List.rev !ways)
