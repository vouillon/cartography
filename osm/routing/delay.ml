type travel = { all : int; near_start : int }

type t = {
  car_forward : travel;
  car_backward : travel;
  bicycle_forward : travel;
  bicycle_backward : travel;
  approach_source : bool;
  approach_target : bool;
  lit_source : bool;
  lit_target : bool;
  lit_forward : bool;
  lit_backward : bool;
}

let no_delay = { all = 0; near_start = 0 }

let none =
  {
    car_forward = no_delay;
    car_backward = no_delay;
    bicycle_forward = no_delay;
    bicycle_backward = no_delay;
    approach_source = false;
    approach_target = false;
    lit_source = false;
    lit_target = false;
    lit_forward = false;
    lit_backward = false;
  }

(* An approach light without a direction is at most this far from its junction. *)
let approach_m = 40.

(* Lights nearer than this are those of one junction. *)
let same_junction_m = 30.
let control flags = (flags lsr 5) land 7
let direction flags = (flags lsr 8) land 3
let is_light c = c >= 1 && c <= 4
let has_signals flags = flags land (1 lsl 11) <> 0

(* The mean wait at a light which is red half of a cycle of 80 s is 10 s (Webster: red^2 /
   (2 * cycle)), and stopping and starting again takes a few more. OSRM and Valhalla only
   count 2 s. With one, two or three red_turn tags, fewer cyclists wait. A stop sign costs
   the stop, a give-way sign the braking; cyclists have the delay of the road to cross
   instead. *)
let car_ds = function
  | 1 | 2 | 3 | 4 -> 120
  | 5 -> 50
  | 6 -> 20
  | 7 -> 50
  | _ -> 0

let bicycle_ds = function
  | 1 -> 120
  | 2 -> 80
  | 3 -> 50
  | 4 -> 20
  | 7 -> 50
  | _ -> 0

(* A node of the edge with a control, in metres from its source. *)
type event = {
  index : int;
  at : float;
  control : int;
  forward : bool;
  backward : bool;
}

let event ~flow ~length ~len ~index ~at flags =
  let control = control flags in
  let forward, backward =
    match direction flags with
    | _ when control = 7 -> (true, true)
    | 1 -> (true, false)
    | 2 -> (false, true)
    | 3 -> (true, true)
    | _ when flow <> 3 -> (flow = 1, flow = 2)
    | _ ->
        let before = at and after = length -. at in
        if
          index = 0
          || index = len - 1
          || (is_light control && Float.min before after >. approach_m)
        then (true, true)
        else (after <=. before, after >. before)
  in
  { index; at; control; forward; backward }

let near a b = Float.abs (a -. b) <=. same_junction_m

(* The delays of the events in the order of travel; [start]: the index of the first node,
   at [start_at]. *)
let sum cost ~start ~start_at events =
  let rec go acc passed = function
    | [] -> acc
    | e :: rest ->
        let cost = cost e.control in
        let passed = List.filter (fun (at, _) -> near e.at at) passed in
        let paid = List.fold_left (fun m (_, c) -> Int.max m c) 0 passed in
        let due = if e.index = start then 0 else Int.max 0 (cost - paid) in
        go
          {
            all = acc.all + due;
            near_start =
              (acc.near_start
              + if is_light e.control && near e.at start_at then due else 0);
          }
          ((e.at, cost) :: passed) rest
  in
  go no_delay [] events

let of_edge ~flow ~flags ~lons ~lats ~len =
  let any = ref 0 in
  for i = 0 to len - 1 do
    any := !any lor flags.(i)
  done;
  if control !any = 0 && not (has_signals !any) then none
  else begin
    let at = Array.make len 0. in
    for i = 1 to len - 1 do
      at.(i) <-
        at.(i - 1) +. Geo.distance_m lons.(i - 1) lats.(i - 1) lons.(i) lats.(i)
    done;
    let length = at.(len - 1) in
    let events = ref [] in
    let lit_source = ref false
    and lit_target = ref false
    and sig_source = ref false
    and sig_target = ref false in
    for i = len - 1 downto 0 do
      let f = flags.(i) in
      let c = control f in
      if c <> 0 then
        events := event ~flow ~length ~len ~index:i ~at:at.(i) f :: !events;
      if is_light c && near at.(i) 0. then lit_source := true;
      if has_signals f && i > 0 && near at.(i) 0. then begin
        lit_source := true;
        sig_source := true
      end;
      if is_light c && near at.(i) length then lit_target := true;
      if has_signals f && i < len - 1 && near at.(i) length then begin
        lit_target := true;
        sig_target := true
      end
    done;
    let forward = List.filter (fun e -> e.forward) !events
    and backward = List.rev (List.filter (fun e -> e.backward) !events) in
    (* Those who arrive at the end [index] have just passed a light. *)
    let approach events ~index ~at =
      List.exists
        (fun e -> e.index <> index && is_light e.control && near e.at at)
        events
    in
    let lit_dir events ~at sig_near =
      sig_near
      || List.exists (fun e -> is_light e.control && near e.at at) events
    in
    let last = len - 1 in
    {
      car_forward = sum car_ds ~start:0 ~start_at:0. forward;
      car_backward = sum car_ds ~start:last ~start_at:length backward;
      bicycle_forward = sum bicycle_ds ~start:0 ~start_at:0. forward;
      bicycle_backward = sum bicycle_ds ~start:last ~start_at:length backward;
      approach_source = flow <> 1 && approach backward ~index:0 ~at:0.;
      approach_target = flow <> 2 && approach forward ~index:last ~at:length;
      lit_source = !lit_source;
      lit_target = !lit_target;
      lit_forward = lit_dir forward ~at:length !sig_target;
      lit_backward = lit_dir backward ~at:0. !sig_source;
    }
  end

let light_crossing_ds = 100

let crossing ~traffic ~flags ~lit =
  let delay = Profile.traffic_delay_ds traffic in
  let half i d = if flags land (1 lsl i) <> 0 then d / 2 else d in
  let delay = delay |> half 10 |> half 12 in
  let delay =
    if lit || is_light (control flags) || has_signals flags then
      Int.min light_crossing_ds delay
    else delay
  in
  traffic - Profile.traffic_delay_ds traffic + delay

let crossing_ds ~traffic ~crossing =
  if Profile.traffic_rank_of crossing > Profile.traffic_rank_of traffic then
    Profile.traffic_delay_ds crossing
  else 0

let total travel ~approaches ~own =
  travel.all
  - if approaches > if own then 1 else 0 then travel.near_start else 0
