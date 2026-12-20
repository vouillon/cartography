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

let closed = { forward = None; backward = None }

let is_denied = function
  | "no" | "private" | "agricultural" | "forestry" | "emergency" | "psv"
  | "military" | "delivery" ->
      true
  | _ -> false

let is_allowed = function
  | "yes" | "permissive" | "designated" | "destination" | "customers"
  | "official" | "permit" ->
      true
  | _ -> false

(* [Some true] allowed, [Some false] denied, [None] undecided. *)
let decision keys tags =
  let rec go = function
    | [] -> None
    | k :: ks -> (
        match find tags k with
        | Some v when is_denied v -> Some false
        | Some v when is_allowed v -> Some true
        | _ -> go ks)
  in
  go keys

(* ---- maxspeed ---- *)

let digits s =
  String.length s > 0
  && String.for_all (function '0' .. '9' -> true | _ -> false) s

let parse_maxspeed s =
  let in_range n = if n >= 1 && n <= 300 then Some n else None in
  let number s =
    if digits s && String.length s <= 9 then Some (int_of_string s) else None
  in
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

(* ---- Ways ---- *)

let fwd s = { forward = Some s; backward = None }
let bwd s = { forward = None; backward = Some s }
let both s = { forward = Some s; backward = Some s }

(* The oneway value sets; [None] for other values. *)
let oneway_rule v s =
  match v with
  | Some ("yes" | "true" | "1") -> Some (fwd s)
  | Some ("-1" | "reverse") -> Some (bwd s)
  | Some ("reversible" | "alternating") -> Some closed
  | Some ("no" | "false" | "0") -> Some (both s)
  | _ -> None

let vehicle_direction tags cls s =
  match oneway_rule (find tags "oneway") s with
  | Some d -> d
  | None ->
      let is_roundabout =
        match find tags "junction" with
        | Some ("roundabout" | "circular") -> true
        | _ -> false
      in
      if
        is_roundabout
        || String.equal cls "motorway"
        || String.equal cls "motorway_link"
      then fwd s
      else both s

let mem_str (x : string) xs = List.exists (String.equal x) xs

let assoc_str (x : string) xs =
  let rec go = function
    | [] -> None
    | (k, v) :: rest -> if String.equal k x then Some v else go rest
  in
  go xs

let profile ~name ~speeds ~access_keys ~speed ~direction ~blocked =
  let way tags =
    let cls =
      match find tags "route" with
      | Some "ferry" -> Some "ferry"
      | _ -> find tags "highway"
    in
    match cls with
    | None -> closed
    | Some cls -> (
        match find tags "area" with
        | Some "yes" -> closed
        | _ -> (
            match assoc_str cls speeds with
            | None -> closed
            | Some class_speed -> (
                match decision access_keys tags with
                | Some false -> closed
                | _ ->
                    let maxspeed =
                      if String.equal cls "ferry" then None
                      else Option.bind (find tags "maxspeed") parse_maxspeed
                    in
                    direction tags cls (speed class_speed maxspeed))))
  in
  let blocks tags =
    match find tags "barrier" with
    | None -> false
    | Some b -> (
        match decision access_keys tags with
        | Some ok -> not ok
        | None -> mem_str b blocked)
  in
  { name; way; blocks }

let car =
  profile ~name:"car"
    ~speeds:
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
    ~access_keys:[ "motorcar"; "motor_vehicle"; "vehicle"; "access" ]
    ~speed:(fun s m -> Option.value m ~default:s)
    ~direction:vehicle_direction
    ~blocked:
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

let bicycle =
  profile ~name:"bicycle"
    ~speeds:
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
    ~access_keys:[ "bicycle"; "vehicle"; "access" ]
    ~speed:(fun s m -> match m with Some m -> min s m | None -> s)
    ~direction:(fun tags cls s ->
      match oneway_rule (find tags "oneway:bicycle") s with
      | Some d -> d
      | None ->
          if
            List.exists
              (fun k ->
                match find tags k with
                | Some ("opposite" | "opposite_lane" | "opposite_track") -> true
                | _ -> false)
              [ "cycleway"; "cycleway:left"; "cycleway:right"; "cycleway:both" ]
          then both s
          else vehicle_direction tags cls s)
    ~blocked:
      [
        "fence";
        "full-height_turnstile";
        "hedge";
        "kissing_gate";
        "stile";
        "turnstile";
        "wall";
      ]

let foot =
  profile ~name:"foot"
    ~speeds:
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
    ~access_keys:[ "foot"; "access" ]
    ~speed:(fun s _ -> s)
    ~direction:(fun tags _ s ->
      match find tags "oneway:foot" with
      | Some ("yes" | "true" | "1") -> fwd s
      | Some ("-1" | "reverse") -> bwd s
      | Some ("reversible" | "alternating") -> closed
      | _ -> both s)
    ~blocked:[ "fence"; "hedge"; "wall" ]

let all = [ car; bicycle; foot ]

let routable tags =
  List.exists
    (fun p ->
      let s = p.way tags in
      Option.is_some s.forward || Option.is_some s.backward)
    all

let time_ds ~length_dm ~speed_kmh =
  ((length_dm * 36) + (5 * speed_kmh)) / (10 * speed_kmh)

let way_keys =
  [|
    "route";
    (* 0 *)
    "highway";
    (* 1 *)
    "area";
    (* 2 *)
    "maxspeed";
    (* 3 *)
    "oneway";
    (* 4 *)
    "junction";
    (* 5 *)
    "motorcar";
    (* 6 *)
    "motor_vehicle";
    (* 7 *)
    "vehicle";
    (* 8 *)
    "access";
    (* 9 *)
    "bicycle";
    (* 10 *)
    "oneway:bicycle";
    (* 11 *)
    "cycleway";
    (* 12 *)
    "cycleway:left";
    (* 13 *)
    "cycleway:right";
    (* 14 *)
    "cycleway:both";
    (* 15 *)
    "foot";
    (* 16 *)
    "oneway:foot";
    (* 17 *)
  |]

let car_class_speed = function
  | "motorway" -> 110
  | "motorway_link" | "secondary" -> 60
  | "trunk" -> 90
  | "trunk_link" | "tertiary" -> 50
  | "primary" -> 70
  | "primary_link" -> 45
  | "secondary_link" | "unclassified" -> 40
  | "tertiary_link" -> 35
  | "residential" | "road" -> 30
  | "service" -> 15
  | "living_street" | "ferry" -> 10
  | _ -> 0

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

let foot_class_speed = function
  | "trunk" | "trunk_link" | "primary" | "primary_link" | "secondary"
  | "secondary_link" | "tertiary" | "tertiary_link" | "unclassified"
  | "residential" | "road" | "living_street" | "service" | "track" | "path"
  | "cycleway" | "footway" | "pedestrian" | "bridleway" ->
      5
  | "steps" -> 3
  | "ferry" -> 10
  | _ -> 0

let rec decision_slots (s : string option array) = function
  | [] -> None
  | i :: rest -> (
      match Array.unsafe_get s i with
      | Some v when is_denied v -> Some false
      | Some v when is_allowed v -> Some true
      | _ -> decision_slots s rest)

let vehicle_dir_slots (s : string option array) cls sp =
  match oneway_rule (Array.unsafe_get s 4) sp with
  | Some d -> d
  | None ->
      let is_roundabout =
        match Array.unsafe_get s 5 with
        | Some ("roundabout" | "circular") -> true
        | _ -> false
      in
      if
        is_roundabout
        || String.equal cls "motorway"
        || String.equal cls "motorway_link"
      then fwd sp
      else both sp

let is_opposite_cycleway = function
  | Some ("opposite" | "opposite_lane" | "opposite_track") -> true
  | _ -> false

let bike_dir_slots (s : string option array) cls sp =
  match oneway_rule (Array.unsafe_get s 11) sp with
  | Some d -> d
  | None ->
      if
        is_opposite_cycleway (Array.unsafe_get s 12)
        || is_opposite_cycleway (Array.unsafe_get s 13)
        || is_opposite_cycleway (Array.unsafe_get s 14)
        || is_opposite_cycleway (Array.unsafe_get s 15)
      then both sp
      else vehicle_dir_slots s cls sp

let foot_dir_slots (s : string option array) sp =
  match Array.unsafe_get s 17 with
  | Some ("yes" | "true" | "1") -> fwd sp
  | Some ("-1" | "reverse") -> bwd sp
  | Some ("reversible" | "alternating") -> closed
  | _ -> both sp

let car_access_slots = [ 6; 7; 8; 9 ]
let bike_access_slots = [ 10; 8; 9 ]
let foot_access_slots = [ 16; 9 ]

let way_from_slots (s : string option array) =
  let cls =
    match Array.unsafe_get s 0 with
    | Some "ferry" -> Some "ferry"
    | _ -> Array.unsafe_get s 1
  in
  match cls with
  | None -> (closed, closed, closed)
  | Some cls -> (
      match Array.unsafe_get s 2 with
      | Some "yes" -> (closed, closed, closed)
      | _ ->
          let is_ferry = String.equal cls "ferry" in
          let ms_parsed = ref false in
          let ms_val = ref None in
          let get_ms () =
            if not !ms_parsed then begin
              ms_parsed := true;
              if not is_ferry then
                match Array.unsafe_get s 3 with
                | Some v -> ms_val := parse_maxspeed v
                | None -> ()
            end;
            !ms_val
          in
          let is_denied_slots slots =
            match decision_slots s slots with Some false -> true | _ -> false
          in
          let car_sp =
            let base = car_class_speed cls in
            if base = 0 || is_denied_slots car_access_slots then closed
            else
              let sp = match get_ms () with Some m -> m | None -> base in
              vehicle_dir_slots s cls sp
          in
          let bike_sp =
            let base = bike_class_speed cls in
            if base = 0 || is_denied_slots bike_access_slots then closed
            else
              let sp =
                match get_ms () with Some m -> min base m | None -> base
              in
              bike_dir_slots s cls sp
          in
          let foot_sp =
            let base = foot_class_speed cls in
            if base = 0 || is_denied_slots foot_access_slots then closed
            else foot_dir_slots s base
          in
          (car_sp, bike_sp, foot_sp))

let barrier_keys =
  [|
    "barrier";
    (* 0 *)
    "motorcar";
    (* 1 *)
    "motor_vehicle";
    (* 2 *)
    "vehicle";
    (* 3 *)
    "access";
    (* 4 *)
    "bicycle";
    (* 5 *)
    "foot";
    (* 6 *)
  |]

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

let car_b_access_slots = [ 1; 2; 3; 4 ]
let bike_b_access_slots = [ 5; 3; 4 ]
let foot_b_access_slots = [ 6; 4 ]

let barrier_flags_from_slots (s : string option array) =
  match Array.unsafe_get s 0 with
  | None -> -1
  | Some b ->
      let check access_slots default_blocked =
        match decision_slots s access_slots with
        | Some ok -> not ok
        | None -> default_blocked b
      in
      let c = if check car_b_access_slots car_barrier_blocked then 4 else 0 in
      let bi =
        if check bike_b_access_slots bike_barrier_blocked then 8 else 0
      in
      let f =
        if check foot_b_access_slots foot_barrier_blocked then 16 else 0
      in
      2 lor c lor bi lor f
