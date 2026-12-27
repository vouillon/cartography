(** Travel modes: from the tags of a way, whether it may be used in each
    direction and at what speed; from the tags of a node, whether it blocks the
    way.

    Rules (ported in spirit from the old [profile_car.ml] /
    [profile_pedestrian.ml]):
    - [area=yes] is never routable. The class of a way is ["ferry"] for
      [route=ferry], else its [highway] value; a class outside the profile's
      speed table is closed.
    - Access: the profile's access keys, most specific first (car: [motorcar],
      [motor_vehicle], [vehicle], [access]; bicycle: [bicycle], [vehicle],
      [access]; foot: [foot], [access]); the first one whose value is a known
      denial ([no], [private], [agricultural], [forestry], [emergency], [psv],
      [military], [delivery]) closes the way, a known permission ([yes],
      [permissive], [designated], [destination], [customers], [official],
      [permit]) opens it, other values are skipped. Default: open.
    - Speed: in tenths of km/h, the speed driven between the stops ({!Delay} has
      the stops); the sources of the values are in [profile.ml]. Speed limits:
      [maxspeed:forward] or [maxspeed:backward] in its direction, else
      [maxspeed] (["50"], ["30 mph"], ["50 km/h"], ["walk"] = 5; ["none"] and
      unparsable values ignored). Ferries: 10 km/h, whatever the other tags.
    - Speed of cars: 65% (residential) to 92% (motorway) of the limit, 80% up to
      30 km/h; without a limit, the class speed. [service] and [living_street]
      ways: the class speed, or the limit if lower. Then capped according to
      [surface], [smoothness] and [tracktype].
    - Speed of bicycles: the class speed; 18 on [bicycle_road] and
      [cyclestreet], and on paths and footways designated to bicycles; 12 on
      footways where they are allowed; on tracks and allowed paths, that of the
      surface when it is known. Then capped according to [surface] and
      [tracktype] and lowered according to [smoothness], but not below 4 (also
      the speed of [bicycle=dismount]), nor where a [cycleway=track] has its own
      surface. The limit caps it.
    - Speed on foot: 4.5, steps 3, less on a rough [surface] or with a
      [sac_scale]. No speed limit.
    - Direction: [oneway] = [yes]/[true]/[1] forward only, [-1]/[reverse]
      backward only, [reversible]/[alternating] closed, [no]/[false]/[0] both;
      otherwise implied forward by [junction=roundabout|circular] and (cars)
      [highway=motorway|motorway_link]. Bicycles: [oneway:bicycle] first, then
      [cycleway*=opposite*] makes it two-way, then the general rule. Foot: only
      [oneway:foot].
    - Barriers: a node with a [barrier] tag blocks a profile if its access tags
      (same keys) deny it, does not if they permit it, and otherwise according
      to the barrier value: cars are stopped by bollards, blocks, chains,
      stiles, turnstiles, kissing gates, cycle barriers, ..., bicycles by
      stiles, turnstiles, kissing gates, fences, walls, hedges, pedestrians by
      fences, walls and hedges. Gates, lift gates, cattle grids, toll booths...
      are passable unless access tags say otherwise.

    When a key occurs several times on an element, the smallest value is used.
*)

type tags = (string * string) list
type direction = Forward | Backward

type speeds = { forward : int option; backward : int option }
(** Speeds in tenths of km/h; [None]: closed in that direction. *)

type t = {
  name : string;
      (** ["car"], ["bicycle"], ["foot"]: used in the names of columns. *)
  way : tags -> speeds;
  blocks : tags -> bool;  (** For node tags. *)
}

val car : t
val bicycle : t
val foot : t

val all : t list
(** [car; bicycle; foot]. *)

type metric = {
  metric : string;  (** Its name in the graph and in the packs. *)
  profile : t;
  aversion : int;
      (** How much of the [stress] of the ways counts, in percent. *)
}
(** What a route minimises: the travel time, plus what the traffic on the way is
    worth avoiding ({!cost_ds}). *)

val metrics : metric list
(** The choices of the user, in the order of the packs: [car]; [bicycle],
    balanced; [foot]; [bicycle_fast], the time alone; [bicycle_safe]. *)

val time_metric : metric -> metric
(** That with the travel time of the same mode ([aversion] = 0). *)

val routable : tags -> bool
(** Open to some profile in some direction. *)

val parse_maxspeed : string -> int option
(** km/h, between 1 and 300. *)

val time_ds : length_dm:int -> speed:int -> int
(** Travel time in deciseconds, rounded to nearest. *)

val find : tags -> string -> string option
(** The value of a key (the smallest one if repeated). *)

(** {1 All profiles at once}

    The extraction reads the tags into an array with one slot per key of
    {!way_keys} or {!node_keys}, holding the smallest value of the key, if any.
    The profiles above are the same functions over lists of tags. *)

type slope =
  | Ground
  | Bridge  (** Or a tunnel ([bridge], [tunnel]). *)
  | Level  (** A ferry. *)

type way = {
  car : speeds;
  bicycle : speeds;
  foot : speeds;
  traffic : int;
      (** What it costs a pedestrian or a cyclist to cross or join this road:
          [1000 * rank + delay] in deciseconds, so that the busier of two roads
          has the greater value. Rank: 4 for motorways and trunk roads, 3
          primary, 2 secondary, 1 tertiary, links included; 0, and no delay, for
          the others and where cars are not allowed. Delay: 25, 15, 8, 4 s;
          halved on a one-way road (one direction to watch); half more from 4
          [lanes] (3 one way); half more from 70 km/h, halved up to 30. *)
  flow : int;
      (** The directions of the traffic: 1 forward only, 2 backward only, 3
          both; that of the cars, or of the bicycles where there are none. *)
  slope : slope;  (** How its heights are found ({!Slope}). *)
  stress : int * int;
      (** Forward, backward: what cyclists would give not to ride there, in
          percent of the time spent; from 0, on cycleways, to 320. By class:
          trunk 300, primary 200, secondary 140, tertiary 70, unclassified 40,
          residential and service 20; half more from 70 km/h, 3/5 up to 30, a
          quarter more from 4 [lanes] (3 one way), 300 at most; 10 without cars
          and on [bicycle_road] and [cyclestreet]. What remains with a cycle
          track: 15%, lane 40%, bus lane 50%, shared lane 90%, in the direction
          of its side ([cycleway:left], [:right], as where one drives on the
          right; [:oneway] there, [opposite_*]). At least 100 where the cycle
          track is another way ([cycleway=separate], [bicycle=use_sidepath]).
          Footways 30, paths and tracks 10, 5 if designated. A rough surface
          adds 20. *)
}

val way_keys : string array
val way_of_slots : string option array -> way

val signed_stress : int -> int
(** The [stress] of a way of a signed cycle route. *)

val cost_ds :
  aversion:int -> stress:int -> delay:int -> crossing:int -> int -> int
(** The cost of an arc given its travel time, all in deciseconds: the time
    outside of its delays, multiplied according to the [stress] of the way, and
    three times the delay to cross a busy road ([crossing], included in
    [delay]), for an [aversion] of 100%. Never less than the time. *)

val traffic_rank_of : int -> int
val traffic_delay_ds : int -> int
val node_keys : string array

val node_flags_of_slots : string option array -> int
(** What a node does to the traffic, in bits (0: nothing):
    - 1: it has a [barrier]; 2, 3, 4: which blocks cars, bicycles, pedestrians;
    - 5 to 7: 1 to 4: a traffic light, plus the number of
      [red_turn:right|straight|left:bicycle=yes] (not those which only blink or
      serve emergency vehicles); 5: [highway=stop]; 6: [highway=give_way]; 7:
      [railway=level_crossing];
    - 8 and 9: the direction which the light or the sign holds back
      ([traffic_signals:direction], [direction]): 1 forward, 2 backward, 3 both,
      0 not told;
    - 10: a marked pedestrian crossing; 11: with traffic lights; 12: with an
      island.

    Bit 0 is left to the extraction. *)
