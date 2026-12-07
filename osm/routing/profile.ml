type tags = (string * string) list
type direction = Forward | Backward
type speeds = { forward : int option; backward : int option }
type t = { name : string; way : tags -> speeds; blocks : tags -> bool }

let min (a : int) (b : int) = if a <= b then a else b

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
  | "no" | "private" | "agricultural" | "forestry" | "emergency" | "psv" | "military" | "delivery" ->
      true
  | _ -> false

let is_allowed = function
  | "yes" | "permissive" | "designated" | "destination" | "customers" | "official" | "permit" ->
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

let digits s = String.length s > 0 && String.for_all (function '0' .. '9' -> true | _ -> false) s

let parse_maxspeed s =
  let in_range n = if n >= 1 && n <= 300 then Some n else None in
  let number s = if digits s && String.length s <= 9 then Some (int_of_string s) else None in
  let with_unit unit =
    let n = String.length s and u = String.length unit in
    if n > u && String.equal (String.sub s (n - u) u) unit then
      let s = String.sub s 0 (n - u) in
      let s =
        if String.length s > 0 && s.[String.length s - 1] = ' ' then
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
          | Some n -> in_range (Float.to_int (Float.round (float n *. 1.609344)))
          | None ->
              List.find_map with_unit [ "km/h"; "kmh"; "kph" ] |> Fun.flip Option.bind in_range))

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
      if is_roundabout || String.equal cls "motorway" || String.equal cls "motorway_link" then
        fwd s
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
        ("motorway", 110); ("motorway_link", 60); ("trunk", 90); ("trunk_link", 50);
        ("primary", 70); ("primary_link", 45); ("secondary", 60); ("secondary_link", 40);
        ("tertiary", 50); ("tertiary_link", 35); ("unclassified", 40); ("residential", 30);
        ("living_street", 10); ("service", 15); ("road", 30); ("ferry", 10);
      ]
    ~access_keys:[ "motorcar"; "motor_vehicle"; "vehicle"; "access" ]
    ~speed:(fun s m -> Option.value m ~default:s)
    ~direction:vehicle_direction
    ~blocked:
      [
        "bollard"; "block"; "bus_trap"; "chain"; "cycle_barrier"; "debris"; "fence";
        "full-height_turnstile"; "hedge"; "jersey_barrier"; "kissing_gate"; "log";
        "motorcycle_barrier"; "stile"; "turnstile"; "wall";
      ]

let bicycle =
  profile ~name:"bicycle"
    ~speeds:
      [
        ("trunk", 18); ("trunk_link", 18); ("primary", 18); ("primary_link", 18);
        ("secondary", 18); ("secondary_link", 18); ("tertiary", 18); ("tertiary_link", 18);
        ("unclassified", 18); ("residential", 18); ("road", 15); ("living_street", 10);
        ("service", 15); ("track", 12); ("path", 12); ("cycleway", 18); ("footway", 6);
        ("pedestrian", 6); ("ferry", 10);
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
      [ "fence"; "full-height_turnstile"; "hedge"; "kissing_gate"; "stile"; "turnstile"; "wall" ]

let foot =
  profile ~name:"foot"
    ~speeds:
      [
        ("trunk", 5); ("trunk_link", 5); ("primary", 5); ("primary_link", 5);
        ("secondary", 5); ("secondary_link", 5); ("tertiary", 5); ("tertiary_link", 5);
        ("unclassified", 5); ("residential", 5); ("road", 5); ("living_street", 5);
        ("service", 5); ("track", 5); ("path", 5); ("cycleway", 5); ("footway", 5);
        ("pedestrian", 5); ("bridleway", 5); ("steps", 3); ("ferry", 10);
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

let time_ds ~length_dm ~speed_kmh = ((length_dm * 36) + (5 * speed_kmh)) / (10 * speed_kmh)
