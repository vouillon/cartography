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

type way = {
  wid : int;
  refs : int list;
  wtags : (string * string) list;
  signed : bool;
}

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

(* Class, speed without a limit, percentage of the limit driven (0: the limit only caps
   the speed). *)
let car_classes =
  [
    ("motorway", 110, 92);
    ("motorway_link", 55, 75);
    ("trunk", 85, 90);
    ("trunk_link", 40, 70);
    ("primary", 65, 85);
    ("primary_link", 30, 70);
    ("secondary", 55, 80);
    ("secondary_link", 25, 70);
    ("tertiary", 40, 75);
    ("tertiary_link", 20, 70);
    ("unclassified", 30, 70);
    ("residential", 25, 65);
    ("road", 30, 70);
    ("living_street", 10, 0);
    ("service", 15, 0);
  ]

let speed_table = function
  | Car -> ("ferry", 10) :: List.map (fun (c, s, _) -> (c, s)) car_classes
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
      (* In tenths of km/h. *)
      [
        ("trunk", 45);
        ("trunk_link", 45);
        ("primary", 45);
        ("primary_link", 45);
        ("secondary", 45);
        ("secondary_link", 45);
        ("tertiary", 45);
        ("tertiary_link", 45);
        ("unclassified", 45);
        ("residential", 45);
        ("road", 45);
        ("living_street", 45);
        ("service", 45);
        ("track", 45);
        ("path", 45);
        ("cycleway", 45);
        ("footway", 45);
        ("pedestrian", 45);
        ("bridleway", 45);
        ("steps", 30);
        ("ferry", 100);
      ]

(* Greatest speed by value of a key: (key, value, car, bicycle, foot in
   tenths), 0 for no effect. *)
let slow_values =
  [
    ("surface", "cement", 80, 0, 0);
    ("surface", "compacted", 80, 14, 0);
    ("surface", "fine_gravel", 80, 14, 0);
    ("surface", "paving_stones", 60, 16, 0);
    ("surface", "concrete:lanes", 0, 16, 0);
    ("surface", "concrete:plates", 0, 16, 0);
    ("surface", "metal", 60, 10, 0);
    ("surface", "metal_grid", 0, 10, 0);
    ("surface", "bricks", 60, 0, 0);
    ("surface", "grass", 40, 8, 0);
    ("surface", "wood", 40, 16, 0);
    ("surface", "woodchips", 0, 14, 0);
    ("surface", "sett", 40, 12, 0);
    ("surface", "grass_paver", 40, 8, 0);
    ("surface", "gravel", 40, 12, 40);
    ("surface", "unpaved", 40, 12, 0);
    ("surface", "ground", 40, 10, 0);
    ("surface", "dirt", 40, 10, 0);
    ("surface", "pebblestone", 40, 14, 40);
    ("surface", "tartan", 40, 0, 0);
    ("surface", "cobblestone", 30, 8, 0);
    ("surface", "unhewn_cobblestone", 30, 10, 0);
    ("surface", "cobblestone:flattened", 0, 10, 0);
    ("surface", "clay", 30, 8, 0);
    ("surface", "earth", 20, 10, 0);
    ("surface", "stone", 20, 8, 0);
    ("surface", "rock", 20, 8, 0);
    ("surface", "rocky", 20, 0, 0);
    ("surface", "sand", 20, 4, 30);
    ("surface", "mud", 10, 4, 30);
    ("smoothness", "intermediate", 80, 0, 0);
    ("smoothness", "bad", 40, 0, 0);
    ("smoothness", "very_bad", 20, 0, 0);
    ("smoothness", "horrible", 10, 0, 0);
    ("smoothness", "very_horrible", 5, 0, 0);
    ("smoothness", "impassable", 5, 0, 0);
    ("tracktype", "grade1", 60, 0, 0);
    ("tracktype", "grade2", 40, 14, 0);
    ("tracktype", "grade3", 30, 12, 0);
    ("tracktype", "grade4", 25, 10, 0);
    ("tracktype", "grade5", 20, 4, 0);
    ("sac_scale", "mountain_hiking", 0, 0, 40);
    ("sac_scale", "demanding_mountain_hiking", 0, 0, 30);
    ("sac_scale", "alpine_hiking", 0, 0, 20);
    ("sac_scale", "demanding_alpine_hiking", 0, 0, 10);
    ("sac_scale", "difficult_alpine_hiking", 0, 0, 10);
  ]

let slowed p tags speed =
  List.fold_left
    (fun speed (k, v, car, bicycle, foot) ->
      let top = match p with Car -> car | Bicycle -> bicycle | Foot -> foot in
      if top > 0 && tag tags k = Some v then min speed top else speed)
    speed slow_values

(* [p]% of [v], rounded to nearest. *)
let percentage p v = Float.to_int (Float.round (float (p * v) /. 100.))
let yes = [ "yes"; "true"; "1" ]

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
      let opposite =
        [ "opposite"; "opposite_lane"; "opposite_track"; "opposite_share_busway" ]
      in
      if
        List.exists
          (fun k -> tag_in tags k opposite)
          [ "cycleway"; "cycleway:left"; "cycleway:right"; "cycleway:both" ]
      then (true, true)
      else
        let cf, cb = car_direction tags cls in
        let side_dir k =
          if
            tag_in tags k [ "track"; "lane"; "share_busway"; "shared_lane" ]
          then
            match tag tags (k ^ ":oneway") with
            | Some o when List.mem o fwd_set -> (true, false)
            | Some o when List.mem o bwd_set -> (false, true)
            | Some o when List.mem o both_set -> (true, true)
            | _ -> (false, false)
          else (false, false)
        in
        let lf, lb = side_dir "cycleway:left"
        and rf, rb = side_dir "cycleway:right" in
        (cf || lf || rf, cb || lb || rb)

let foot_direction tags =
  match tag tags "oneway:foot" with
  | Some o when List.mem o fwd_set -> (true, false)
  | Some o when List.mem o bwd_set -> (false, true)
  | Some o when List.mem o closed_set -> (false, false)
  | _ -> (true, true)

let car_speed tags cls limit =
  let _, free, part = List.find (fun (c, _, _) -> c = cls) car_classes in
  let s =
    match limit with
    | None -> free
    | Some m when part = 0 -> min m free
    | Some m when m <= 30 -> max 1 (percentage 80 m)
    | Some m -> percentage part m
  in
  slowed Car tags s

let bicycle_speed tags cls ~car_dirs:(car_f, car_b) ~bike_dirs:(bike_f, bike_b)
    ~forward limit =
  let table = List.assoc cls (speed_table Bicycle) in
  let known k = tag tags k <> None in
  let s =
    if tag tags "bicycle" = Some "dismount" then min table 4
    else
      let wish =
        if tag_in tags "bicycle_road" yes || tag_in tags "cyclestreet" yes then
          18
        else if
          List.mem cls [ "path"; "footway"; "pedestrian" ]
          && tag_in tags "bicycle" [ "designated"; "official" ]
        then 18
        else if
          List.mem cls [ "footway"; "pedestrian" ] && tag_in tags "bicycle" yes
        then 12
        else if cls = "track" && (known "surface" || known "tracktype") then 18
        else if cls = "path" && known "surface" && tag_in tags "bicycle" yes
        then 18
        else table
      in
      let serves key v =
        if v = "opposite_track" then not (if forward then car_f else car_b)
        else
          let own_way =
            match tag tags (key ^ ":oneway") with
            | Some o when List.mem o fwd_set -> Some forward
            | Some o when List.mem o bwd_set -> Some (not forward)
            | Some o when List.mem o closed_set -> Some false
            | Some o when List.mem o both_set -> Some true
            | _ -> None
          in
          let only_one = (not bike_f) || not bike_b in
          match (key, own_way) with
          | ("cycleway:left" | "cycleway:right"), Some s -> s
          | "cycleway:left", None -> only_one || not forward
          | "cycleway:right", None -> only_one || forward
          | _ -> true
      in
      let own_track =
        List.exists
          (fun k ->
            match tag tags k with
            | Some (("track" | "opposite_track") as v) -> serves k v
            | _ -> false)
          [ "cycleway"; "cycleway:left"; "cycleway:right"; "cycleway:both" ]
      in
      if own_track then wish
      else
        let s = slowed Bicycle tags wish in
        let part =
          match tag tags "smoothness" with
          | Some "intermediate" -> 90
          | Some "bad" -> 70
          | Some "very_bad" -> 40
          | Some ("horrible" | "very_horrible" | "impassable") -> 30
          | _ -> 100
        in
        max 4 (percentage part s)
  in
  match limit with Some m -> min m s | None -> s

let way_class tags =
  if tag tags "route" = Some "ferry" then Some "ferry" else tag tags "highway"

let rec profile_speed tags p =
  let closed = (None, None) in
  match way_class tags with
  | None -> closed
  | Some _ when tag tags "area" = Some "yes" -> closed
  | Some cls when not (List.mem_assoc cls (speed_table p)) -> closed
  | Some _
    when match decision p tags with
         | Denied -> true
         | Allowed -> false
         | Undecided -> p <> Car && tag_in tags "motorroad" yes ->
      closed
  | Some cls ->
      let f, b =
        match p with
        | Car -> car_direction tags cls
        | Bicycle -> bicycle_direction tags cls
        | Foot -> foot_direction tags
      in
      let car_dirs =
        if p = Bicycle then
          let cf, cb = profile_speed tags Car in
          (Option.is_some cf, Option.is_some cb)
        else (false, false)
      in
      let speed ~forward own =
        if cls = "ferry" then 100
        else
          let limit =
            match Option.bind (tag tags own) parse_maxspeed with
            | Some m -> Some m
            | None -> Option.bind (tag tags "maxspeed") parse_maxspeed
          in
          match p with
          | Car -> 10 * car_speed tags cls limit
          | Bicycle ->
              10
              * bicycle_speed tags cls ~car_dirs ~bike_dirs:(f, b) ~forward
                  limit
          | Foot -> slowed Foot tags (List.assoc cls (speed_table Foot))
      in
      ( (if f then Some (speed ~forward:true "maxspeed:forward") else None),
        if b then Some (speed ~forward:false "maxspeed:backward") else None )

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

(* ---------- Delays ---------- *)

(* How busy a way is: its rank among the roads and the delay to cross it. *)
let traffic tags =
  let rank =
    match tag tags "highway" with
    | _ when tag tags "route" = Some "ferry" -> 0
    | Some ("motorway" | "motorway_link" | "trunk" | "trunk_link") -> 4
    | Some ("primary" | "primary_link") -> 3
    | Some ("secondary" | "secondary_link") -> 2
    | Some ("tertiary" | "tertiary_link") -> 1
    | _ -> 0
  in
  match profile_speed tags Car with
  | None, None -> (0, 0)
  | _ when rank = 0 -> (0, 0)
  | f, b ->
      let one_way = f = None || b = None in
      let times c (num, den) d = if c then d * num / den else d in
      let lanes =
        match tag tags "lanes" with
        | Some l when l <> "" && String.for_all is_digit l ->
            let n = digits_value l in
            if n <= 2 then 2 else if n = 3 then 3 else 4
        | _ -> 2
      in
      let limit = Option.bind (tag tags "maxspeed") parse_maxspeed in
      let limit = Option.value limit ~default:50 in
      ( rank,
        List.assoc rank [ (1, 40); (2, 80); (3, 150); (4, 250) ]
        |> times one_way (1, 2)
        |> times (lanes = 4 || (one_way && lanes = 3)) (3, 2)
        |> times (limit >= 70) (3, 2)
        |> times (limit <= 30) (1, 2) )

type control = Light of int | Stop | Give_way | Level_crossing

let control tags =
  match tag tags "highway" with
  | Some "traffic_signals" ->
      if tag_in tags "traffic_signals" [ "blinker"; "blink_mode"; "emergency" ]
      then None
      else
        let turns =
          List.filter
            (fun turn -> tag_in tags ("red_turn:" ^ turn ^ ":bicycle") yes)
            [ "right"; "straight"; "left" ]
        in
        Some (Light (List.length turns))
  | Some "stop" -> Some Stop
  | Some "give_way" -> Some Give_way
  | _ ->
      if tag tags "railway" = Some "level_crossing" then Some Level_crossing
      else None

let is_light tags =
  match control tags with Some (Light _) -> true | _ -> false

let has_signals tags = tag tags "crossing" = Some "traffic_signals"

let is_marked tags =
  match tag tags "crossing" with
  | Some v -> not (List.mem v [ "no"; "unmarked"; "informal" ])
  | None -> tag tags "highway" = Some "crossing"

let control_delay p tags =
  match (p, control tags) with
  | Foot, _ | _, None -> 0
  | Car, Some (Light _) -> 120
  | Car, Some Stop -> 50
  | Car, Some Give_way -> 20
  | Bicycle, Some (Light n) -> List.nth [ 120; 80; 50; 20 ] n
  | Bicycle, Some (Stop | Give_way) -> 0
  | _, Some Level_crossing -> 50

(* Whether the control of the [i]-th node of an edge holds back the travel in direction
   [forward]; [before], [after]: metres to both ends; [one_way]: the direction of the
   traffic when it has only one. *)
let holds tags ~forward ~one_way ~at_end ~before ~after =
  match control tags with
  | None -> false
  | Some Level_crossing -> true
  | Some c -> (
      let known k =
        match tag tags k with
        | Some ("forward" | "backward" | "both") as v -> v
        | _ -> None
      in
      let direction =
        match known "traffic_signals:direction" with
        | Some _ as d -> d
        | None -> known "direction"
      in
      match (direction, one_way) with
      | Some "both", _ -> true
      | Some d, _ -> d = "forward" = forward
      | None, Some f -> f = forward
      | None, None ->
          at_end
          || (match c with Light _ -> min before after > 40. | _ -> false)
          || after <= before = forward)

(* ---------- What cyclists avoid ---------- *)

(* Class, stress, whether there are cars. *)
let stress_classes =
  let link (c, s) = [ (c, s, true); (c ^ "_link", s, true) ] in
  List.concat_map link
    [ ("trunk", 300); ("primary", 200); ("secondary", 140); ("tertiary", 70) ]
  @ [
      ("unclassified", 40, true);
      ("road", 40, true);
      ("residential", 20, true);
      ("service", 20, true);
      ("living_street", 10, true);
      ("track", 10, false);
      ("path", 10, false);
      ("footway", 30, false);
      ("pedestrian", 30, false);
      ("cycleway", 0, false);
    ]

(* Percent of the time, riding forward or backward. *)
let way_stress ~signed tags ~forward =
  let is k v = tag tags k = Some v in
  let cls = Option.value (way_class tags) ~default:"" in
  match List.find_opt (fun (c, _, _) -> c = cls) stress_classes with
  | None -> 0
  | Some (_, stress, cars) ->
      let car_f, car_b = profile_speed tags Car in
      let bike_f, bike_b = profile_speed tags Bicycle in
      let base =
        if not cars then
          if
            List.mem cls [ "path"; "footway"; "pedestrian" ]
            && (is "bicycle" "designated" || is "bicycle" "official")
          then 5
          else stress
        else if
          (car_f = None && car_b = None)
          || tag_in tags "bicycle_road" yes
          || tag_in tags "cyclestreet" yes
        then min 10 stress
        else
          let limit = Option.bind (tag tags "maxspeed") parse_maxspeed in
          let limit = Option.value limit ~default:50 in
          let stress =
            if limit >= 70 then stress * 3 / 2
            else if limit <= 30 then stress * 3 / 5
            else stress
          in
          let wide =
            match tag tags "lanes" with
            | Some l when l <> "" && String.for_all is_digit l ->
                let n = digits_value l in
                let lanes = if n <= 2 then 2 else if n = 3 then 3 else 4 in
                lanes >= if car_f = None || car_b = None then 3 else 4
            | _ -> false
          in
          min 300 (if wide then stress * 5 / 4 else stress)
      in
      (* Does the value of this key hold for this direction? *)
      let serves key v =
        if
          List.mem v
            [ "opposite_track"; "opposite_lane"; "opposite_share_busway" ]
        then (if forward then car_f else car_b) = None
        else
          let own_way =
            match tag tags (key ^ ":oneway") with
            | Some o when List.mem o fwd_set -> Some forward
            | Some o when List.mem o bwd_set -> Some (not forward)
            | Some o when List.mem o closed_set -> Some false
            | Some o when List.mem o both_set -> Some true
            | _ -> None
          in
          let only_one = bike_f = None || bike_b = None in
          match (key, own_way) with
          | ("cycleway:left" | "cycleway:right"), Some serves -> serves
          | "cycleway:left", None -> only_one || not forward
          | "cycleway:right", None -> only_one || forward
          | _ -> true
      in
      let values =
        List.filter_map
          (fun k ->
            match tag tags k with Some v when serves k v -> Some v | _ -> None)
          [ "cycleway"; "cycleway:left"; "cycleway:right"; "cycleway:both" ]
      in
      let one_of l = List.exists (fun v -> List.mem v l) values in
      let rough =
        List.exists
          (fun (k, v, _, bicycle, _) ->
            k = "surface" && bicycle > 0 && bicycle <= 10 && is k v)
          slow_values
        || tag_in tags "smoothness"
             [ "bad"; "very_bad"; "horrible"; "very_horrible"; "impassable" ]
      in
      let rough = if rough then 20 else 0 in
      let stress =
        if one_of [ "track"; "opposite_track" ] then base * 15 / 100
        else if one_of [ "lane"; "opposite_lane" ] then (base * 2 / 5) + rough
        else if one_of [ "share_busway"; "opposite_share_busway" ] then
          (base / 2) + rough
        else if one_of [ "shared_lane" ] then (base * 9 / 10) + rough
        else if one_of [ "separate" ] || is "bicycle" "use_sidepath" then
          max 100 base + rough
        else base + rough
      in
      if signed then stress * 2 / 3 else stress

(* The costs of a time by bicycle, balanced and safe. *)
let bicycle_costs ~stress ~controls ~to_cross time =
  let riding = max 0 (time - controls - to_cross) in
  let extra = (riding * stress) + (200 * to_cross) in
  (* Halves go up. *)
  (time + ((extra + 200) / 400), time + ((extra + 50) / 100))

(* ---------- Graph ---------- *)

let distance_m lon1 lat1 lon2 lat2 =
  let r = 6371008.8 in
  let rad x = float_of_int x *. 1e-7 *. Float.pi /. 180. in
  let p1 = rad lat1 and p2 = rad lat2 in
  let dp = p2 -. p1 and dl = rad lon2 -. rad lon1 in
  let s1 = sin (dp /. 2.) and s2 = sin (dl /. 2.) in
  let a = (s1 *. s1) +. (cos p1 *. cos p2 *. s2 *. s2) in
  2. *. r *. asin (sqrt a)

(* [s]: tenths of km/h. *)
let time_ds length_dm s = ((length_dm * 360) + (5 * s)) / (10 * s)

(* ---------- Slopes ---------- *)

let is_ferry tags = tag tags "route" = Some "ferry"

(* On a bridge or in a tunnel. *)
let is_bridge tags =
  let on k ground =
    match tag tags k with None -> false | Some v -> not (List.mem v ground)
  in
  (not (is_ferry tags))
  && (on "bridge" [ "no"; "boardwalk"; "low_water_crossing" ]
     || on "tunnel" [ "no"; "building_passage"; "culvert" ])

(* The heights every 20 m at most along [shape], ends included: [from], [until] at them. *)
let heights_along ~height shape ~length_m ~from ~until =
  let shape = Array.of_list shape in
  let hop i =
    let lon1, lat1 = shape.(i) and lon2, lat2 = shape.(i + 1) in
    distance_m lon1 lat1 lon2 lat2
  in
  let hops = Array.init (Array.length shape - 1) hop in
  let total = Array.fold_left ( +. ) 0. hops in
  let count = int_of_float (ceil (length_m /. 20.)) in
  let place d =
    let rec go i d =
      if i = Array.length hops - 1 || d <= hops.(i) then (i, d /. hops.(i))
      else go (i + 1) (d -. hops.(i))
    in
    let i, q = go 0 d in
    let mix a b = a + int_of_float (Float.round (q *. float (b - a))) in
    let lon1, lat1 = shape.(i) and lon2, lat2 = shape.(i + 1) in
    height ~lon:(mix lon1 lon2) ~lat:(mix lat1 lat2)
  in
  List.init (count + 1) (fun i ->
      if i = 0 then from
      else if i = count then until
      else place (total *. float i /. float count))

(* The heights [step] metres apart averaged along the edge, as if it went on beyond its
   ends turned upside down: they do not move, nor does a constant slope. *)
let averaged ~step heights =
  let h = Array.of_list heights in
  let n = Array.length h - 1 in
  let rec beyond i =
    if i < 0 then (2. *. h.(0)) -. beyond (-i)
    else if i > n then (2. *. h.(n)) -. beyond ((2 * n) - i)
    else h.(i)
  in
  let reach = int_of_float (ceil (180. /. step)) in
  let around = List.init ((2 * reach) + 1) (fun k -> k - reach) in
  let weight k = exp (-.((float k *. step /. 60.) ** 2.) /. 2.) in
  let sum f = List.fold_left (fun acc k -> acc +. f k) 0. around in
  List.init (n + 1) (fun i ->
      if n < 2 then h.(i)
      else sum (fun k -> weight k *. beyond (i + k)) /. sum weight)

(* [(metres, slope)] of the parts of an edge; none where a height is missing. *)
let slopes ~height tags shape ~length_dm ~from ~until =
  let length_m = float length_dm /. 10. in
  if length_dm = 0 || is_ferry tags then []
  else
    let heights =
      if is_bridge tags then [ from; until ]
      else heights_along ~height shape ~length_m ~from ~until
    in
    let step = length_m /. float (List.length heights - 1) in
    let rec runs current = function
      | [] -> [ current ]
      | h :: rest when Float.is_nan h -> current :: runs [] rest
      | h :: rest -> runs (h :: current) rest
    in
    runs [] heights
    |> List.concat_map (fun run ->
        let rec pairs = function
          | h :: (h' :: _ as rest) ->
              let slope = (h' -. h) /. step in
              (step, Float.min 0.4 (Float.max (-0.4) slope)) :: pairs rest
          | _ -> []
        in
        if run = [] then [] else pairs (averaged ~step (List.rev run)))

let swiss_minutes_per_km slope =
  let s = 10. *. slope in
  [
    14.271;
    3.6992;
    2.5922;
    -1.4384;
    0.32105;
    0.81542;
    -0.090261;
    -0.20757;
    0.010192;
    0.028588;
    -0.00057466;
    -0.0021842;
    1.5176e-5;
    8.6894e-5;
    -1.3584e-7;
    -1.4026e-6;
  ]
  |> List.mapi (fun i c -> c *. (s ** float i))
  |> List.fold_left ( +. ) 0.

let walking slope = swiss_minutes_per_km slope /. swiss_minutes_per_km 0.

(* Seconds per metre on foot. *)
let foot_pace speed slope =
  let kmh = float speed /. 10. in
  let pace = 0.8 *. walking slope in
  if speed >= 45 then pace *. 4.5 /. kmh else Float.max pace (3.6 /. kmh)

let bicycle_speed kmh slope =
  let flat = float kmh /. 3.6 in
  let weight = 85. *. 9.81 and air = 0.33 in
  let rolling = (75. /. flat) -. (air *. flat *. flat) in
  let power =
    if slope >= 0.04 then 160.
    else if slope >= 0. then 75. +. (85. *. slope /. 0.04)
    else if slope >= -0.03 then 75. *. (1. +. (slope /. 0.03))
    else 0.
  in
  let force = (weight *. slope /. sqrt (1. +. (slope *. slope))) +. rolling in
  (* Newton from above the only root. *)
  let rec newton k v =
    if k = 0 then v
    else
      let f = (air *. (v ** 3.)) +. (force *. v) -. power
      and f' = (3. *. air *. v *. v) +. force in
      newton (k - 1) (v -. (f /. f'))
  in
  let ride = newton 200 50. in
  let push = Float.min flat (4. /. 3.6) /. walking slope in
  if slope >= 0. then Float.max push (Float.min flat ride)
  else
    let kmh = float kmh in
    let most =
      flat *. (1. +. (0.5 *. Float.max 0. (Float.min 1. ((kmh -. 6.) /. 12.))))
    in
    let most =
      if slope >= -0.1 then most
      else
        let push = Float.min flat (4. /. 3.6 /. walking slope) in
        let q = Float.min 1. ((-0.1 -. slope) /. 0.2) in
        ((1. -. q) *. most) +. (q *. push)
    in
    Float.min most (Float.max flat ride)

(* Straight between the whole percents. *)
let bicycle_pace kmh slope =
  let x = 100. *. slope in
  let low = floor x in
  let at percent = 1. /. bicycle_speed kmh (percent /. 100.) in
  if x = low then at low
  else (at low *. (low +. 1. -. x)) +. (at (low +. 1.) *. (x -. low))

let sloped p speed time slopes =
  let pace =
    match p with Bicycle -> bicycle_pace (speed / 10) | _ -> foot_pace speed
  in
  let extra =
    List.map (fun (m, slope) -> m *. (pace slope -. pace 0.)) slopes
    |> List.fold_left ( +. ) 0.
  in
  (* Halves go up. *)
  max (min time 1) (time + int_of_float (Float.round ((10. *. extra) +. 1e-6)))

(* The heights of the vertices inside bridges, given the edges [(way, source, target,
   length_dm)] of the bridges: as many linear equations, solved by elimination. *)
let inside_bridges bridges ~on_ground ~ground =
  let bridges = List.filter (fun (_, a, b, _) -> a <> b) bridges in
  let at node =
    List.concat_map
      (fun (way, a, b, l) ->
        let near = 10. /. float (max 1 l) in
        (if a = node then [ (way, b, near) ] else [])
        @ if b = node then [ (way, a, near) ] else [])
      bridges
  in
  let nodes =
    List.concat_map (fun (_, a, b, _) -> [ a; b ]) bridges
    |> List.sort_uniq compare
    |> List.filter (fun node ->
        let ways = List.map (fun (way, _, _) -> way) (at node) in
        (not (on_ground node))
        || List.length (List.sort_uniq compare ways) < List.length ways)
  in
  let inside node = List.mem node nodes in
  (* One bridge at a time. *)
  let rec spread group =
    let next =
      List.concat_map (fun n -> List.map (fun (_, o, _) -> o) (at n)) group
      |> List.filter inside |> List.append group |> List.sort_uniq compare
    in
    if List.length next = List.length group then group else spread next
  in
  let heights group =
    let group = Array.of_list group in
    let n = Array.length group in
    let index node =
      List.find_opt (fun i -> group.(i) = node) (List.init n Fun.id)
    in
    let m = Array.make_matrix n (n + 1) 0. in
    let known = ref false in
    Array.iteri
      (fun i node ->
        List.iter
          (fun (_, other, near) ->
            match index other with
            | Some j ->
                m.(i).(i) <- m.(i).(i) +. near;
                m.(i).(j) <- m.(i).(j) -. near
            | None ->
                let h = ground other in
                if not (Float.is_nan h) then begin
                  known := true;
                  m.(i).(i) <- m.(i).(i) +. near;
                  m.(i).(n) <- m.(i).(n) +. (near *. h)
                end)
          (at node))
      group;
    if not !known then List.init n (fun i -> (group.(i), nan))
    else begin
      for k = 0 to n - 1 do
        for i = 0 to n - 1 do
          if i <> k then begin
            let q = m.(i).(k) /. m.(k).(k) in
            if q <> 0. then
              for j = k to n do
                m.(i).(j) <- m.(i).(j) -. (q *. m.(k).(j))
              done
          end
        done
      done;
      List.init n (fun i -> (group.(i), m.(i).(n) /. m.(i).(i)))
    end
  in
  let rec all done_ = function
    | [] -> []
    | node :: rest when List.mem node done_ -> all done_ rest
    | node :: rest ->
        let group = spread [ node ] in
        heights group @ all (group @ done_) rest
  in
  all [] nodes

let of_elements ?height ~nodes ~ways () =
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
  let tags_of id = (Hashtbl.find node_tbl id).tags in
  let metres a b =
    let lon1, lat1 = coords a and lon2, lat2 = coords b in
    distance_m lon1 lat1 lon2 lat2
  in
  (* Metres along the edge [nodes] from its start to its [i]-th node. *)
  let along nodes i =
    let d = ref 0. in
    for k = 1 to i do
      d := !d +. metres nodes.(k - 1) nodes.(k)
    done;
    !d
  in
  (* Every end of every edge: vertex -> tags of the way, whether a light is near, whether
     one was just passed by those who arrive, and which end of which edge, filled by a first pass over the edges. *)
  let ends = Hashtbl.create 1024 in
  (* The edges of bridges, and the vertices with another edge, by the same pass. *)
  let bridges = ref [] and on_ground = Hashtbl.create 1024 in
  let raised = Hashtbl.create 16 in
  let height_at height id =
    match Hashtbl.find_opt raised id with
    | Some h -> h
    | None ->
        let lon, lat = coords id in
        height ~lon ~lat
  in
  let last_of a = Array.length a - 1 in
  (* A light holds the traffic back at the end [i] of the edge. *)
  let lit nodes i =
    let found = ref false in
    Array.iteri
      (fun k n ->
        let t = tags_of n in
        if
          (is_light t || (k <> i && has_signals t))
          && Float.abs (along nodes i -. along nodes k) <= 30.
        then found := true)
      nodes;
    !found
  in
  (* The nodes that hold back the travel along an edge, in its order: (index, metres from
     the source). *)
  let held speeds nodes ~forward =
    let n = last_of nodes in
    let one_way =
      let car = speeds.(0) and bicycle = speeds.(1) in
      match if car = (None, None) then bicycle else car with
      | Some _, None -> Some true
      | None, Some _ -> Some false
      | _ -> None
    in
    let list =
      List.init (n + 1) (fun k -> if forward then k else n - k)
      |> List.filter_map (fun k ->
          let t = tags_of nodes.(k) in
          if control t = None then None
          else
            let before = along nodes k and total = along nodes n in
            if
              holds t ~forward ~one_way
                ~at_end:(k = 0 || k = n)
                ~before ~after:(total -. before)
            then Some (k, before)
            else None)
    in
    (list, one_way)
  in
  (* Those who arrive by this edge in this direction have just passed a light. *)
  let passed_light speeds nodes ~forward =
    let held, one_way = held speeds nodes ~forward in
    let arrival = if forward then last_of nodes else 0 in
    one_way <> Some (not forward)
    && List.exists
         (fun (k, at) ->
           k <> arrival
           && is_light (tags_of nodes.(k))
           && Float.abs (along nodes arrival -. at) <= 30.)
         held
  in
  let delay p wtags speeds nodes ~edge ~forward =
    let n = last_of nodes in
    let held, _ = held speeds nodes ~forward in
    let held =
      List.map
        (fun (k, at) -> (k, at, control_delay p (tags_of nodes.(k))))
        held
    in
    let first = if forward then 0 else n in
    let light_before =
      List.exists
        (fun (_, _, passed, name) -> passed && name <> (edge, first))
        (Hashtbl.find_all ends nodes.(first))
    in
    let rec charge seen = function
      | [] -> 0
      | (k, at, d) :: rest ->
          let excess =
            List.fold_left
              (fun d' (at', seen_d) ->
                if Float.abs (at -. at') <= 30. then min d' (d - seen_d) else d')
              d seen
          in
          (if k = first then 0
           else if
             light_before
             && is_light (tags_of nodes.(k))
             && Float.abs (at -. along nodes first) <= 30.
           then 0
           else max 0 excess)
          + charge ((at, d) :: seen) rest
    in
    let controls = charge [] held in
    let arrival = if forward then n else 0 in
    let vertex = nodes.(arrival) in
    let around = Hashtbl.find_all ends vertex in
    let lit_for_dir =
      List.exists
        (fun (k, at, _) ->
          is_light (tags_of nodes.(k))
          && Float.abs (along nodes arrival -. at) <= 30.)
        held
      || Array.exists
           (fun k ->
             k <> arrival
             && has_signals (tags_of nodes.(k))
             && Float.abs (along nodes arrival -. along nodes k) <= 30.)
           (Array.init (n + 1) Fun.id)
    in
    (* The busiest road with two ends here at least as busy: it passes through. *)
    let busiest =
      match
        List.map (fun (t, _, _, _) -> traffic t) around
        |> List.sort (fun a b -> compare b a)
      with
      | _ :: second :: _ -> second
      | _ -> (0, 0)
    in
    let to_cross =
      if p = Car || fst busiest <= fst (traffic wtags) then 0
      else if p = Bicycle && lit_for_dir then 0
      else
        let t = tags_of vertex in
        let d = snd busiest in
        let d = if is_marked t then d / 2 else d in
        let d = if tag_in t "crossing:island" yes then d / 2 else d in
        if
          is_light t || has_signals t
          || List.exists (fun (_, lit, _, _) -> lit) around
        then min d 100
        else d
    in
    (controls, to_cross)
  in
  let edges = ref [] in
  let each_edge ~first_pass (w, speeds) =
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
        let nodes =
          Array.of_list (source :: List.map (fun r -> rows.(r + 1)) hs)
        in
        let edge = (w.wid, k) in
        let times () =
          let slopes =
            match height with
            | None -> []
            | Some height ->
                slopes ~height w.wtags shape ~length_dm
                  ~from:(height_at height source)
                  ~until:(height_at height target)
          in
          let costs i p =
            let fs, bs = speeds.(i) in
            let ok =
              (not (node_blocks_p p source)) && not (node_blocks_p p target)
            in
            let t forward = function
              | Some s when ok ->
                  let controls, to_cross =
                    delay p w.wtags speeds nodes ~edge ~forward
                  in
                  let time = time_ds length_dm s + controls + to_cross in
                  let time =
                    if p = Car || height = None then time
                    else
                      List.map
                        (fun (m, slope) ->
                          (m, if forward then slope else -.slope))
                        slopes
                      |> sloped p s time
                  in
                  let stress = way_stress ~signed:w.signed w.wtags ~forward in
                  Some (time, bicycle_costs ~stress ~controls ~to_cross time)
              | _ -> None
            in
            (t true fs, t false bs)
          in
          let pick f (a, b) = (Option.map f a, Option.map f b) in
          let car = costs 0 Car
          and bicycle = costs 1 Bicycle
          and foot = costs 2 Foot in
          [|
            pick fst car;
            pick (fun (_, (balanced, _)) -> balanced) bicycle;
            pick fst foot;
            pick fst bicycle;
            pick (fun (_, (_, safe)) -> safe) bicycle;
          |]
        in
        if first_pass then begin
          if is_bridge w.wtags then
            bridges := (w.wid, source, target, length_dm) :: !bridges
          else
            List.iter
              (fun v -> Hashtbl.replace on_ground v ())
              [ source; target ];
          let n = last_of nodes in
          let add i ~forward =
            Hashtbl.add ends nodes.(i)
              ( w.wtags,
                lit nodes i,
                passed_light speeds nodes ~forward,
                (edge, i) )
          in
          add 0 ~forward:false;
          add n ~forward:true
        end
        else
          edges :=
            { way = w.wid; source; target; length_dm; shape; times = times () }
            :: !edges)
      (List.rev !order)
  in
  List.iter (each_edge ~first_pass:true) routable_ways;
  Option.iter
    (fun height ->
      inside_bridges !bridges ~on_ground:(Hashtbl.mem on_ground)
        ~ground:(fun id ->
          let lon, lat = coords id in
          height ~lon ~lat)
      |> List.iter (fun (id, h) -> Hashtbl.replace raised id h))
    height;
  List.iter (each_edge ~first_pass:false) routable_ways;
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

(* ---------- Turn restrictions ---------- *)

type relation = {
  rid : int;
  rtags : (string * string) list;
  members : (string * int * string) list; (* node, way or relation; id; role *)
}

(* An edge as it is driven: its way and the points from its start to its end. *)
type driven = int * (int * int) list
type restriction = { relation : int; only : bool; turn : driven list }

let car_restriction tags =
  let vehicles = [ "motorcar"; "motor_vehicle"; "vehicle" ] in
  let value =
    match
      List.filter (has_key tags)
        [
          "restriction:motorcar";
          "restriction:motor_vehicle";
          "restriction:vehicle";
          "restriction";
        ]
    with
    | [] -> ""
    | k :: _ -> Option.get (tag tags k)
  in
  let except =
    match tag tags "except" with
    | None -> []
    | Some v ->
        String.map (fun c -> if c = ',' then ';' else c) v
        |> String.split_on_char ';' |> List.map String.trim
  in
  let has prefix =
    String.length value >= String.length prefix
    && String.sub value 0 (String.length prefix) = prefix
  in
  let u_turn = String.ends_with ~suffix:"_u_turn" value in
  if tag tags "type" <> Some "restriction" then None
  else if List.exists (fun v -> List.mem v except) vehicles then None
  else if has "no_" then Some (false, u_turn)
  else if has "only_" then Some (true, u_turn)
  else None

let turn_restrictions ~relations (g : graph) =
  let edges_of = Hashtbl.create 1024 in
  List.iter (fun e -> Hashtbl.add edges_of e.way e) (List.rev g.edges);
  (* The edges of a way in its order, each both ways: (number, against?, from, to, open to
     cars, as driven). *)
  let directed way =
    Hashtbl.find_all edges_of way
    |> List.mapi (fun i e ->
        let along, against = e.times.(0) in
        [
          (i, false, e.source, e.target, along <> None, (way, e.shape));
          (i, true, e.target, e.source, against <> None, (way, List.rev e.shape));
        ])
    |> List.concat
  in
  let from_ (_, _, a, _, _, _) = a
  and to_ (_, _, _, b, _, _) = b
  and is_open (_, _, _, _, o, _) = o
  and driven (_, _, _, _, _, d) = d
  and name (i, r, _, _, _, (way, _)) = (way, i, r) in
  (* The shortest path from one node to another by some ways: every path of one edge, then
     of two, ..., the first by name if there are several. *)
  let path ways a b =
    let steps = List.filter is_open (List.concat_map directed ways) in
    let rec go seen paths =
      let longer =
        List.concat_map
          (fun p ->
            let at = match p with [] -> a | s :: _ -> to_ s in
            List.filter
              (fun s -> from_ s = at && not (List.mem (to_ s) seen))
              steps
            |> List.map (fun s -> s :: p))
          paths
        |> List.sort (fun p q ->
            compare (List.rev_map name p) (List.rev_map name q))
      in
      let arrived = List.filter (fun p -> to_ (List.hd p) = b) longer in
      match (arrived, longer) with
      | p :: _, _ -> Some (List.rev p)
      | [], [] -> None
      | [], _ ->
          (* The first path to each node is enough. *)
          let ends = List.map (fun p -> to_ (List.hd p)) longer in
          let first =
            List.filteri
              (fun i p ->
                not
                  (List.mem
                     (to_ (List.hd p))
                     (List.filteri (fun j _ -> j < i) ends)))
              longer
          in
          go (ends @ seen) first
    in
    if a = b then None else go [ a ] [ [] ]
  in
  let of_relation r =
    match car_restriction r.rtags with
    | None -> []
    | Some (only, u_turn) ->
        let ids kind role =
          List.filter_map
            (fun (k, id, ro) -> if k = kind && ro = role then Some id else None)
            r.members
        in
        let from = List.sort_uniq compare (ids "way" "from")
        and into = List.sort_uniq compare (ids "way" "to")
        and via_nodes = ids "node" "via"
        and via = ids "way" "via" in
        let in_graph w = directed w <> [] in
        if not (List.for_all in_graph (from @ into @ via)) then []
        else
          let turns f t =
            let arriving = List.filter is_open (directed f)
            and leaving = List.filter is_open (directed t) in
            match (via, via_nodes) with
            | [], [ v ] ->
                let passes =
                  List.length
                    (List.filter (fun s -> from_ s = v) (directed f))
                in
                List.concat_map
                  (fun a ->
                    List.filter_map
                      (fun c ->
                        let i, r, _, _, _, _ = a and j, r', _, _, _, _ = c in
                        let round = i = j && r <> r' in
                        let keep =
                          if f <> t || passes < 2 then true
                          else if u_turn then round
                          else not round
                        in
                        if to_ a = v && from_ c = v && keep then Some [ a; c ]
                        else None)
                      leaving)
                  arriving
            | first :: _, [] ->
                let nodes w = List.map from_ (directed w) in
                let last = List.nth via (List.length via - 1) in
                let via_nodes_all = List.concat_map nodes via in
                let f_nodes = nodes f and t_nodes = nodes t in
                let starts_on_first =
                  List.exists (fun n -> List.mem n (nodes first)) f_nodes
                and ends_on_last =
                  List.exists (fun n -> List.mem n (nodes last)) t_nodes
                in
                let start_pool =
                  if starts_on_first then nodes first else via_nodes_all
                and goal_pool =
                  if ends_on_last then nodes last else via_nodes_all
                in
                List.concat_map
                  (fun a ->
                    List.concat_map
                      (fun c ->
                        if
                          List.mem (to_ a) start_pool
                          && List.mem (from_ c) goal_pool
                        then
                          match path via (to_ a) (from_ c) with
                          | None -> []
                          | Some p -> [ (a :: p) @ [ c ] ]
                        else [])
                      leaving)
                  arriving
            | _ -> []
          in
          List.concat_map (fun f -> List.concat_map (turns f) into) from
          |> List.map (fun p ->
              { relation = r.rid; only; turn = List.map driven p })
  in
  List.concat_map of_relation relations |> List.sort compare

(* ---------- PBF ---------- *)

let relations_of_pbf path =
  let all = ref [] in
  Osm_pbf.Reader.with_file path (fun r ->
      Osm_pbf.Reader.iter ~domains:1 r (fun (b : Osm_pbf.Block.t) ->
          let str i = Osm_pbf.Block.string b (Int32.to_int i) in
          let rs = b.relations in
          for i = 0 to Osm_pbf.Block.relation_count b - 1 do
            let range (o : (int32, _, _) Bigarray.Array1.t) f =
              let lo = Int32.to_int o.{i} and hi = Int32.to_int o.{i + 1} in
              List.init (hi - lo) (fun j -> f (lo + j))
            in
            let rtags =
              range rs.tags.offsets (fun j ->
                  (str rs.tags.keys.{j}, str rs.tags.values.{j}))
            in
            if
              List.mem_assoc "type" rtags
              && tag rtags "type" = Some "restriction"
            then
              all :=
                {
                  rid = Int64.to_int rs.ids.{i};
                  rtags;
                  members =
                    range rs.member_offsets (fun j ->
                        ( [| "node"; "way"; "relation" |].(rs.member_types.{j}),
                          Int64.to_int rs.member_ids.{j},
                          str rs.member_roles.{j} ));
                }
                :: !all
          done));
  List.rev !all

let of_pbf ?height path =
  let nodes = ref [] and ways = ref [] in
  let signed = Hashtbl.create 1024 in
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
              {
                wid = Int64.to_int ws.ids.{i};
                refs;
                wtags = tags_of ws.tags i;
                signed = false;
              }
              :: !ways
          done;
          let rs = b.relations in
          for i = 0 to Osm_pbf.Block.relation_count b - 1 do
            if List.mem ("route", "bicycle") (tags_of rs.tags i) then
              for
                j = Int32.to_int rs.member_offsets.{i}
                to Int32.to_int rs.member_offsets.{i + 1} - 1
              do
                if rs.member_types.{j} = 1 then
                  Hashtbl.replace signed (Int64.to_int rs.member_ids.{j}) ()
              done
          done));
  let ways =
    ref (List.map (fun w -> { w with signed = Hashtbl.mem signed w.wid }) !ways)
  in
  of_elements ?height ~nodes:(List.rev !nodes) ~ways:(List.rev !ways) ()
