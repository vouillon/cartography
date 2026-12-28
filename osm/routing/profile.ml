type tags = (string * string) list
type direction = Forward | Backward
type speeds = { forward : int option; backward : int option }
type t = { name : string; way : tags -> speeds; blocks : tags -> bool }

let find (tags : tags) (k : string) =
  let rec go acc = function
    | [] -> acc
    | (k', v) :: rest ->
        if not (String.equal k' k) then go acc rest
        else
          let acc =
            match acc with
            | Some v' when String.compare v' v <= 0 -> acc
            | _ -> Some v
          in
          go acc rest
  in
  go None tags

(* ---- maxspeed ---- *)

let digits s =
  String.length s > 0
  && String.for_all (function '0' .. '9' -> true | _ -> false) s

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
  let number s = if digits s then Some (digits_value s) else None in
  let with_unit unit =
    let n = String.length s and u = String.length unit in
    if n > u && String.equal (String.sub s (n - u) u) unit then
      let s = String.sub s 0 (n - u) in
      let s =
        if String.length s > 0 && Char.equal s.[String.length s - 1] ' ' then
          String.sub s 0 (String.length s - 1)
        else s
      in
      number s
    else None
  in
  match s with
  | "none" -> None
  | "walk" -> Some 5
  | _ -> (
      match number s with
      | Some n -> in_range n
      | None -> (
          match with_unit "mph" with
          | Some n ->
              in_range (Float.to_int (Float.round (float n *. 1.609344)))
          | None ->
              List.find_map with_unit [ "km/h"; "kmh"; "kph" ]
              |> Fun.flip Option.bind in_range))

(* ---- Tags in slots ---- *)

(* The tags of an element that the rules read, by position in a list of keys: each rule
   names its slot. *)
type slots = string option array

let slot (s : slots) i = Array.unsafe_get s i
let is_yes = function Some ("yes" | "true" | "1") -> true | _ -> false
let decision (s : slots) keys = Osm_base.Access.decision (slot s) keys

(* ---- Ways ---- *)

let way_keys =
  [|
    "route";
    "highway";
    "area";
    "maxspeed";
    "oneway";
    "junction";
    "motorcar";
    "motor_vehicle";
    "vehicle";
    "access";
    "bicycle";
    "oneway:bicycle";
    "cycleway";
    "cycleway:left";
    "cycleway:right";
    "cycleway:both";
    "foot";
    "oneway:foot";
    "maxspeed:forward";
    "maxspeed:backward";
    "surface";
    "smoothness";
    "tracktype";
    "sac_scale";
    "bicycle_road";
    "cyclestreet";
    "lanes";
    "bridge";
    "tunnel";
    "cycleway:left:oneway";
    "cycleway:right:oneway";
    "motorroad";
  |]

let s_route = 0
let s_highway = 1
let s_area = 2
let s_maxspeed = 3
let s_oneway = 4
let s_junction = 5
let s_bicycle = 10
let s_oneway_bicycle = 11
let s_cycleway = 12
let s_cycleway_left = 13
let s_cycleway_right = 14
let s_cycleway_both = 15

let s_cycleways =
  [ s_cycleway; s_cycleway_left; s_cycleway_right; s_cycleway_both ]

let s_oneway_foot = 17
let s_maxspeed_forward = 18
let s_maxspeed_backward = 19
let s_surface = 20
let s_smoothness = 21
let s_tracktype = 22
let s_sac_scale = 23
let s_bicycle_road = 24
let s_cyclestreet = 25
let s_lanes = 26
let s_bridge = 27
let s_tunnel = 28
let s_cycleway_left_oneway = 29
let s_cycleway_right_oneway = 30
let s_motorroad = 31
let car_access = [ 6; 7; 8; 9 ]
let bike_access = [ 10; 8; 9 ]
let foot_access = [ 16; 9 ]

(* The open directions, forward then backward. *)
type directions = bool * bool

let closed = { forward = None; backward = None }

(* [None] for other values. *)
let oneway_rule v : directions option =
  match v with
  | Some ("yes" | "true" | "1") -> Some (true, false)
  | Some ("-1" | "reverse") -> Some (false, true)
  | Some ("reversible" | "alternating") -> Some (false, false)
  | Some ("no" | "false" | "0") -> Some (true, true)
  | _ -> None

let car_directions s cls =
  match oneway_rule (slot s s_oneway) with
  | Some d -> d
  | None -> (
      match (slot s s_junction, cls) with
      | Some ("roundabout" | "circular"), _ | _, ("motorway" | "motorway_link")
        ->
          (true, false)
      | _ -> (true, true))

let is_opposite s i =
  match slot s i with
  | Some
      ("opposite" | "opposite_lane" | "opposite_track" | "opposite_share_busway")
    ->
      true
  | _ -> false

let is_bike_facility = function
  | Some ("track" | "lane" | "share_busway" | "shared_lane") -> true
  | _ -> false

let bike_directions s cls =
  match oneway_rule (slot s s_oneway_bicycle) with
  | Some d -> d
  | None ->
      if List.exists (is_opposite s) s_cycleways then (true, true)
      else
        let cf, cb = car_directions s cls in
        let side_dir tag oneway_tag =
          if is_bike_facility (slot s tag) then
            Option.value
              (oneway_rule (slot s oneway_tag))
              ~default:(false, false)
          else (false, false)
        in
        let lf, lb = side_dir s_cycleway_left s_cycleway_left_oneway
        and rf, rb = side_dir s_cycleway_right s_cycleway_right_oneway in
        (cf || lf || rf, cb || lb || rb)

let foot_directions s =
  match slot s s_oneway_foot with
  | Some ("no" | "false" | "0") -> (true, true)
  | v -> Option.value (oneway_rule v) ~default:(true, true)

(* ---- Speeds ---- *)

let percent p v = ((v * p) + 50) / 100

(* The speed driven without a limit in the tags: OSRM's (profiles/car.lua), except on
   motorways and their links, where it keeps to 90 and 45. *)
let car_class_speed = function
  | "motorway" -> 110
  | "trunk" -> 85
  | "primary" -> 65
  | "secondary" | "motorway_link" -> 55
  | "trunk_link" | "tertiary" -> 40
  | "primary_link" | "unclassified" | "road" -> 30
  | "secondary_link" | "residential" -> 25
  | "tertiary_link" -> 20
  | "service" -> 15
  | "living_street" | "ferry" -> 10
  | _ -> 0

(* The part of the limit driven, in percent, between the stops: OSRM takes 80 everywhere,
   GraphHopper 90 (CarAverageSpeedParser); here the large roads are nearer to the limit
   than the small ones, with their bends, parked cars and side streets. *)
let car_limit_percent = function
  | "motorway" -> 92
  | "trunk" -> 90
  | "primary" -> 85
  | "secondary" -> 80
  | "tertiary" | "motorway_link" -> 75
  | "residential" -> 65
  | _ -> 70

let car_limited cls m =
  match cls with
  | "service" | "living_street" -> min m (car_class_speed cls)
  | _ -> max 1 (percent (if m <= 30 then 80 else car_limit_percent cls) m)

let no_cap = max_int

(* Caps of OSRM's car.lua. *)
let car_surface_cap = function
  | "cement" | "compacted" | "fine_gravel" -> 80
  | "paving_stones" | "metal" | "bricks" -> 60
  | "grass" | "wood" | "sett" | "grass_paver" | "gravel" | "unpaved" | "ground"
  | "dirt" | "pebblestone" | "tartan" ->
      40
  | "cobblestone" | "unhewn_cobblestone" | "clay" -> 30
  | "earth" | "stone" | "rocky" | "rock" | "sand" -> 20
  | "mud" -> 10
  | _ -> no_cap

let car_smoothness_cap = function
  | "intermediate" -> 80
  | "bad" -> 40
  | "very_bad" -> 20
  | "horrible" -> 10
  | "very_horrible" | "impassable" -> 5
  | _ -> no_cap

let car_tracktype_cap = function
  | "grade1" -> 60
  | "grade2" -> 40
  | "grade3" -> 30
  | "grade4" -> 25
  | "grade5" -> 20
  | _ -> no_cap

let cap table = function None -> no_cap | Some v -> table v

(* The speeds of bicycles, by class, surface, tracktype and smoothness, are near those of
   GraphHopper (BikeCommonAverageSpeedParser): 18 km/h on a good road. *)
let bike_class_speed = function
  | "trunk" | "trunk_link" | "primary" | "primary_link" | "secondary"
  | "secondary_link" | "tertiary" | "tertiary_link" | "unclassified"
  | "residential" | "cycleway" ->
      18
  | "road" | "service" -> 15
  | "track" | "path" -> 12
  | "living_street" | "ferry" -> 10
  | "footway" | "pedestrian" -> 6
  | _ -> 0

let bike_surface_cap = function
  | "paving_stones" | "concrete:lanes" | "concrete:plates" | "wood" -> 16
  | "compacted" | "fine_gravel" | "pebblestone" | "woodchips" -> 14
  | "sett" | "unpaved" | "gravel" -> 12
  | "cobblestone:flattened" | "unhewn_cobblestone" | "dirt" | "earth" | "ground"
  | "metal" | "metal_grid" ->
      10
  | "cobblestone" | "grass" | "grass_paver" | "clay" | "rock" | "stone" -> 8
  | "mud" | "sand" -> 4
  | _ -> no_cap

let bike_tracktype_cap = function
  | "grade2" -> 14
  | "grade3" -> 12
  | "grade4" -> 10
  | "grade5" -> 4
  | _ -> no_cap

let bike_smoothness_percent = function
  | Some "intermediate" -> 90
  | Some "bad" -> 70
  | Some "very_bad" -> 40
  | Some ("horrible" | "very_horrible" | "impassable") -> 30
  | _ -> 100

(* Pushing the bicycle. *)
let bike_min_speed = 4

let cycleway_directions_dir s i v ~(car : speeds) ~(bike_dirs : directions) :
    directions =
  match v with
  | "opposite_track" | "opposite_lane" | "opposite_share_busway" ->
      (Option.is_none car.forward, Option.is_none car.backward)
  | _ -> (
      let side own ~right =
        match oneway_rule (slot s own) with
        | Some d -> d
        | None ->
            if (not (fst bike_dirs)) || not (snd bike_dirs) then (true, true)
            else (right, not right)
      in
      match i with
      | i when i = s_cycleway_left -> side s_cycleway_left_oneway ~right:false
      | i when i = s_cycleway_right -> side s_cycleway_right_oneway ~right:true
      | _ -> (true, true))

let bike_speed s cls class_speed ~car ~bike_dirs ~dir =
  match slot s s_bicycle with
  | Some "dismount" -> min class_speed bike_min_speed
  | bicycle ->
      let designated =
        match bicycle with
        | Some ("designated" | "official") -> true
        | _ -> false
      in
      let base =
        if is_yes (slot s s_bicycle_road) || is_yes (slot s s_cyclestreet) then
          18
        else
          match cls with
          | ("path" | "footway" | "pedestrian") when designated -> 18
          | ("footway" | "pedestrian") when is_yes bicycle -> 12
          | "track"
            when Option.is_some (slot s s_surface)
                 || Option.is_some (slot s s_tracktype) ->
              18
          | "path" when is_yes bicycle && Option.is_some (slot s s_surface) ->
              18
          | _ -> class_speed
      in
      (* The surface is the carriageway's, not that of a separated cycle track
         serving this travel direction. *)
      let pick = match dir with Forward -> fst | Backward -> snd in
      let on_track i =
        match slot s i with
        | Some (("track" | "opposite_track") as v) ->
            pick (cycleway_directions_dir s i v ~car ~bike_dirs)
        | _ -> false
      in
      if List.exists on_track s_cycleways then base
      else
        base
        |> min (cap bike_surface_cap (slot s s_surface))
        |> min (cap bike_tracktype_cap (slot s s_tracktype))
        |> percent (bike_smoothness_percent (slot s s_smoothness))
        |> max bike_min_speed

(* On foot, in tenths of km/h. *)
let foot_class_speed = function
  | "trunk" | "trunk_link" | "primary" | "primary_link" | "secondary"
  | "secondary_link" | "tertiary" | "tertiary_link" | "unclassified"
  | "residential" | "road" | "living_street" | "service" | "track" | "path"
  | "cycleway" | "footway" | "pedestrian" | "bridleway" ->
      45
  | "steps" -> 30
  | "ferry" -> 100
  | _ -> 0

(* 5 km/h by Valhalla's factors (pedestriancost.cc: 90%, 80%, 65%, 40%, 25%, 15%), to the
   nearest km/h. *)
let foot_sac_cap = function
  | "mountain_hiking" -> 40
  | "demanding_mountain_hiking" -> 30
  | "alpine_hiking" -> 20
  | "demanding_alpine_hiking" | "difficult_alpine_hiking" -> 10
  | _ -> no_cap

(* 5 km/h by OSRM's factors (foot.lua: 0.75 and 0.5), to the nearest km/h; it also slows
   down on fine gravel. *)
let foot_surface_cap = function
  | "gravel" | "pebblestone" -> 40
  | "mud" | "sand" -> 30
  | _ -> no_cap

(* ---- What cyclists would rather avoid ---- *)

(* In percent of the time spent there: 100 is a road that they would take only to save half
   of the time. The orders of magnitude are those of BRouter (trekking.brf: cost by metre
   1 on a cycleway, 1.3 unclassified, 1.4 tertiary, 1.6 secondary, 3 primary, 10 trunk) and
   of CycleStreets (a busy road is twice as long as a cycle track, a quiet street a third
   longer), for the safe profile; the balanced one counts a quarter of them. *)
let class_stress = function
  | "trunk" | "trunk_link" -> 300
  | "primary" | "primary_link" -> 200
  | "secondary" | "secondary_link" -> 140
  | "tertiary" | "tertiary_link" -> 70
  | "unclassified" | "road" -> 40
  (* The pedestrians there. *)
  | "footway" | "pedestrian" -> 30
  | "residential" | "service" -> 20
  | "living_street" | "track" | "path" -> 10
  | _ -> 0

let max_stress = 300

(* Where cars do not go, or behind bicycles. *)
let calm_stress = 10

(* Beside a cycle track mapped as a way of its own, compulsory or not: also what is asked of
   a street, which has it for a reason. *)
let beside_track_stress = 100
let rough_stress = 20

(* The part of the stress that remains, in percent, with a cycle track or lane: Valhalla's
   (bicyclecost.cc, use_roads = 0), and half for a bus lane. *)
let cycleway_percent = function
  | "track" | "opposite_track" -> 15
  | "lane" | "opposite_lane" -> 40
  | "share_busway" | "opposite_share_busway" -> 50
  | "shared_lane" -> 90
  | _ -> 100

(* The directions of travel for which there is a cycleway, given the tag [i] and its value:
   the side of the road where one drives on the right. *)
let cycleway_directions s i v ~(car : speeds) ~(bicycle : speeds) : directions =
  cycleway_directions_dir s i v ~car
    ~bike_dirs:(Option.is_some bicycle.forward, Option.is_some bicycle.backward)

let is_rough s =
  cap bike_surface_cap (slot s s_surface) <= 10
  || bike_smoothness_percent (slot s s_smoothness) <= 70

(* Forward, backward. *)
let stress s cls ~(car : speeds) ~(bicycle : speeds) ~maxspeed ~is_wide =
  let calm =
    (Option.is_none car.forward && Option.is_none car.backward)
    || is_yes (slot s s_bicycle_road)
    || is_yes (slot s s_cyclestreet)
  in
  let base = class_stress cls in
  let base =
    match (cls, slot s s_bicycle) with
    | ("path" | "footway" | "pedestrian"), Some ("designated" | "official") -> 5
    | ("path" | "footway" | "pedestrian" | "track" | "cycleway"), _ -> base
    | _ when calm -> min calm_stress base
    | _ ->
        let base =
          match maxspeed with
          | Some m when m >= 70 -> base * 3 / 2
          | Some m when m <= 30 -> base * 3 / 5
          | _ -> base
        in
        min max_stress (if is_wide then base * 5 / 4 else base)
  in
  let rough = if is_rough s then rough_stress else 0 in
  let along pick =
    let kept, separate =
      List.fold_left
        (fun ((kept, separate) as acc) i ->
          match slot s i with
          | Some v when pick (cycleway_directions s i v ~car ~bicycle) ->
              ( min kept (cycleway_percent v),
                separate || String.equal v "separate" )
          | _ -> acc)
        (100, false) s_cycleways
    in
    let separate =
      separate
      || match slot s s_bicycle with Some "use_sidepath" -> true | _ -> false
    in
    if kept < 100 then (base * kept / 100) + if kept = 15 then 0 else rough
    else (if separate then max beside_track_stress base else base) + rough
  in
  (along fst, along snd)

(* On the signed cycle routes, which are chosen for that. *)
let signed_stress d = d * 2 / 3

(* The delay to cross a busy road, once more and twice more. *)
let crossing_stress = 200

let cost_ds ~aversion ~stress ~delay ~crossing time =
  let motion = max 0 (time - delay) in
  time
  + ((aversion * ((stress * motion) + (crossing_stress * crossing))) + 5000)
    / 10000

(* ---- Traffic to cross ---- *)

(* The delay of a pedestrian or cyclist who crosses or joins the road where nothing helps,
   in deciseconds. Order of the mean wait for a gap of the Highway Capacity Manual,
   (e^qt - qt - 1) / q, with a gap t of 8 to 9 s and a flow q of 250 (tertiary), 500, 700
   and 900 vehicles an hour (trunk): 3, 8, 14 and 23 s. *)
let crossing_ds = function 1 -> 40 | 2 -> 80 | 3 -> 150 | 4 -> 250 | _ -> 0

let traffic_rank = function
  | "motorway" | "motorway_link" | "trunk" | "trunk_link" -> 4
  | "primary" | "primary_link" -> 3
  | "secondary" | "secondary_link" -> 2
  | "tertiary" | "tertiary_link" -> 1
  | _ -> 0

let is_one_way (car : speeds) =
  Option.is_none car.forward || Option.is_none car.backward

(* At least 4 lanes, 3 one way. *)
let is_wide s car =
  let lanes =
    match slot s s_lanes with
    | Some v when digits v ->
        let n = digits_value v in
        if n <= 2 then 2 else if n = 3 then 3 else 4
    | _ -> 2
  in
  lanes >= if is_one_way car then 3 else 4

(* 1000 * rank + delay, so that the busier of two roads has the greater value. A road closed
   to cars has no traffic. *)
let traffic cls (car : speeds) ~maxspeed ~is_wide =
  match (traffic_rank cls, car) with
  | 0, _ | _, { forward = None; backward = None } -> 0
  | rank, _ ->
      let delay = crossing_ds rank in
      (* One direction to watch at a time. *)
      let delay = if is_one_way car then delay / 2 else delay in
      let delay = if is_wide then delay * 3 / 2 else delay in
      let delay =
        match maxspeed with
        | Some m when m >= 70 -> delay * 3 / 2
        | Some m when m <= 30 -> delay / 2
        | _ -> delay
      in
      (1000 * rank) + delay

let traffic_rank_of t = t / 1000
let traffic_delay_ds t = t mod 1000

(* ---- A way ---- *)

type slope = Ground | Bridge | Level

type way = {
  car : speeds;
  bicycle : speeds;
  foot : speeds;
  traffic : int;
  flow : int;
  slope : slope;
  stress : int * int;
}

let closed_way =
  {
    car = closed;
    bicycle = closed;
    foot = closed;
    traffic = 0;
    flow = 3;
    slope = Ground;
    stress = (0, 0);
  }

let flow car bicycle =
  match (car, bicycle) with
  | { forward = Some _; backward = None }, _
  | { forward = None; backward = None }, { forward = Some _; backward = None }
    ->
      1
  | { forward = None; backward = Some _ }, _
  | { forward = None; backward = None }, { forward = None; backward = Some _ }
    ->
      2
  | _ -> 3

(* Not what lies on the ground: a boardwalk, the ford of a low water crossing, a passage
   through a building; nor the road above a culvert. *)
let slope s ~is_ferry =
  if is_ferry then Level
  else
    match (slot s s_bridge, slot s s_tunnel) with
    | ( (None | Some ("no" | "boardwalk" | "low_water_crossing")),
        (None | Some ("no" | "building_passage" | "culvert")) ) ->
        Ground
    | _ -> Bridge

let tenths { forward; backward } =
  let tenths = Option.map (( * ) 10) in
  { forward = tenths forward; backward = tenths backward }

let way_of_slots s =
  let cls =
    match slot s s_route with
    | Some "ferry" -> Some "ferry"
    | _ -> slot s s_highway
  in
  match (cls, slot s s_area) with
  | None, _ | _, Some "yes" -> closed_way
  | Some cls, _ ->
      let is_ferry = String.equal cls "ferry" in
      let limit i =
        if is_ferry then None else Option.bind (slot s i) parse_maxspeed
      in
      let maxspeed = limit s_maxspeed in
      let either i = match limit i with None -> maxspeed | Some _ as m -> m in
      let motorroad = is_yes (slot s s_motorroad) in
      let speeds ?(default_deny = false) access class_speed directions speed =
        let denied =
          match decision s access with
          | Some false -> true
          | Some true -> false
          | None -> default_deny
        in
        if class_speed = 0 || denied then closed
        else
          let f, b = directions () in
          {
            forward =
              (if f then Some (speed Forward (f, b) (either s_maxspeed_forward))
               else None);
            backward =
              (if b then
                 Some (speed Backward (f, b) (either s_maxspeed_backward))
               else None);
          }
      in
      let car_base = car_class_speed cls in
      let car =
        speeds car_access car_base
          (fun () -> car_directions s cls)
          (fun _ _ limit ->
            if is_ferry then car_base
            else
              (match limit with
                | None -> car_base
                | Some m -> car_limited cls m)
              |> min (cap car_surface_cap (slot s s_surface))
              |> min (cap car_smoothness_cap (slot s s_smoothness))
              |> min (cap car_tracktype_cap (slot s s_tracktype)))
      in
      let bike_base = bike_class_speed cls in
      let bicycle =
        speeds ~default_deny:motorroad bike_access bike_base
          (fun () -> bike_directions s cls)
          (fun dir bike_dirs limit ->
            if is_ferry then bike_base
            else
              min
                (bike_speed s cls bike_base ~car ~bike_dirs ~dir)
                (Option.value limit ~default:no_cap))
      in
      let foot_base = foot_class_speed cls in
      let foot =
        speeds ~default_deny:motorroad foot_access foot_base
          (fun () -> foot_directions s)
          (fun _ _ _ ->
            if is_ferry then foot_base
            else
              foot_base
              |> min (cap foot_sac_cap (slot s s_sac_scale))
              |> min (cap foot_surface_cap (slot s s_surface)))
      in
      let is_wide = is_wide s car in
      {
        car = tenths car;
        bicycle = tenths bicycle;
        foot;
        traffic = traffic cls car ~maxspeed ~is_wide;
        flow = flow car bicycle;
        slope = slope s ~is_ferry;
        stress =
          (if is_ferry then (0, 0)
           else stress s cls ~car ~bicycle ~maxspeed ~is_wide);
      }

(* ---- Nodes ---- *)

let node_keys =
  [|
    "barrier";
    "motorcar";
    "motor_vehicle";
    "vehicle";
    "access";
    "bicycle";
    "foot";
    "highway";
    "railway";
    "crossing";
    "crossing:island";
    "traffic_signals";
    "traffic_signals:direction";
    "direction";
    "red_turn:right:bicycle";
    "red_turn:straight:bicycle";
    "red_turn:left:bicycle";
  |]

let n_barrier = 0
let n_highway = 7
let n_railway = 8
let n_crossing = 9
let n_island = 10
let n_signals = 11
let n_signals_direction = 12
let n_direction = 13
let n_red_turns = [ 14; 15; 16 ]

let car_barrier_blocked = function
  | "bollard" | "block" | "bus_trap" | "chain" | "cycle_barrier" | "debris"
  | "fence" | "full-height_turnstile" | "hedge" | "jersey_barrier"
  | "kissing_gate" | "log" | "motorcycle_barrier" | "stile" | "turnstile"
  | "wall" ->
      true
  | _ -> false

let bike_barrier_blocked = function
  | "fence" | "full-height_turnstile" | "hedge" | "kissing_gate" | "stile"
  | "turnstile" | "wall" ->
      true
  | _ -> false

let foot_barrier_blocked = function
  | "fence" | "hedge" | "wall" -> true
  | _ -> false

let barrier_bits s =
  match slot s n_barrier with
  | None -> 0
  | Some b ->
      let bit i access blocked =
        let closes =
          match decision s access with Some ok -> not ok | None -> blocked b
        in
        if closes then 1 lsl i else 0
      in
      2
      lor bit 2 [ 1; 2; 3; 4 ] car_barrier_blocked
      lor bit 3 [ 5; 3; 4 ] bike_barrier_blocked
      lor bit 4 [ 6; 4 ] foot_barrier_blocked

let control s =
  match slot s n_highway with
  | Some "traffic_signals" -> (
      match slot s n_signals with
      | Some ("blinker" | "blink_mode" | "emergency") -> 0
      | _ ->
          1 + List.length (List.filter (fun i -> is_yes (slot s i)) n_red_turns)
      )
  | Some "stop" -> 5
  | Some "give_way" -> 6
  | _ -> ( match slot s n_railway with Some "level_crossing" -> 7 | _ -> 0)

let direction_code = function
  | Some "forward" -> 1
  | Some "backward" -> 2
  | Some "both" -> 3
  | _ -> 0

let node_flags_of_slots s =
  let control = control s in
  let direction =
    match (control, direction_code (slot s n_signals_direction)) with
    | (0 | 7), _ -> 0
    | _, 0 -> direction_code (slot s n_direction)
    | _, d -> d
  in
  let island = is_yes (slot s n_island) in
  let marked, signals =
    match slot s n_crossing with
    | Some "traffic_signals" -> (true, true)
    | Some ("no" | "unmarked" | "informal") -> (false, false)
    | Some _ -> (true, false)
    | None -> (
        match slot s n_highway with
        | Some "crossing" -> (true, false)
        | _ -> (false, false))
  in
  let bit i b = if b then 1 lsl i else 0 in
  barrier_bits s lor (control lsl 5) lor (direction lsl 8) lor bit 10 marked
  lor bit 11 signals lor bit 12 island

(* ---- Profiles over lists of tags ---- *)

let slots_of_tags keys tags = Array.map (find tags) keys

let profile name speeds barrier_bit =
  {
    name;
    way = (fun tags -> speeds (way_of_slots (slots_of_tags way_keys tags)));
    blocks =
      (fun tags ->
        node_flags_of_slots (slots_of_tags node_keys tags)
        land (1 lsl barrier_bit)
        <> 0);
  }

let car = profile "car" (fun w -> w.car) 2
let bicycle = profile "bicycle" (fun w -> w.bicycle) 3
let foot = profile "foot" (fun w -> w.foot) 4
let all = [ car; bicycle; foot ]

type metric = { metric : string; profile : t; aversion : int }

let metric ?(aversion = 0) metric profile = { metric; profile; aversion }
let bicycle_fast = metric "bicycle_fast" bicycle

let metrics =
  [
    metric "car" car;
    metric "bicycle" bicycle ~aversion:25;
    metric "foot" foot;
    bicycle_fast;
    metric "bicycle_safe" bicycle ~aversion:100;
  ]

let time_metric m = if m.aversion = 0 then m else bicycle_fast

let routable tags =
  let w = way_of_slots (slots_of_tags way_keys tags) in
  List.exists
    (fun s -> Option.is_some s.forward || Option.is_some s.backward)
    [ w.car; w.bicycle; w.foot ]

let time_ds ~length_dm ~speed = ((length_dm * 360) + (5 * speed)) / (10 * speed)
