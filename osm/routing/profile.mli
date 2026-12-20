(** Routing profiles: from the tags of a way, whether it may be used in each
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
    - Speed: the class speed; [maxspeed] (["50"], ["30 mph"], ["50 km/h"],
      ["walk"] = 5; ["none"] and unparsable values ignored) replaces it for cars
      and caps it for bicycles, except on ferries. Foot ignores [maxspeed].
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
(** Speeds in km/h; [None]: closed in that direction. *)

type t = {
  name : string;
      (** ["car"], ["bicycle"], ["foot"]: used in column and metric names. *)
  way : tags -> speeds;
  blocks : tags -> bool;  (** For node tags. *)
}

val car : t
val bicycle : t
val foot : t

val all : t list
(** [car; bicycle; foot]. *)

val routable : tags -> bool
(** Open to some profile in some direction. *)

val parse_maxspeed : string -> int option
(** km/h, between 1 and 300. *)

val time_ds : length_dm:int -> speed_kmh:int -> int
(** Travel time in deciseconds, rounded to nearest. *)

val find : tags -> string -> string option
(** The value of a key (the smallest one if repeated). *)

val way_keys : string array
(** The 18 tag keys consulted by [car], [bicycle] and [foot] way evaluation. *)

val way_from_slots : string option array -> speeds * speeds * speeds
(** Evaluates [(car, bicycle, foot)] speeds directly from an 18-slot array
    indexed by {!way_keys}, where each slot holds the smallest value for that
    key if present. *)

val barrier_keys : string array
(** The 7 tag keys consulted by [car], [bicycle] and [foot] barrier evaluation.
*)

val barrier_flags_from_slots : string option array -> int
(** Evaluates barrier flags directly from a 7-slot array indexed by
    {!barrier_keys}. Returns [-1] when [barrier] is absent; otherwise returns
    [2 lor (car_blocked lsl 2) lor (bicycle_blocked lsl 3) lor (foot_blocked lsl
     4)]. *)
