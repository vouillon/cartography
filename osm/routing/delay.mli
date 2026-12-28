(** Delays at the nodes of an edge, in deciseconds: traffic lights, signs, level
    crossings, and the traffic to cross where a small road meets a busy one.

    An arc bears the delays of the nodes it passes, the one where it arrives
    included, the one where it starts excluded. Nodes are described by
    {!Profile.node_flags_of_slots}.

    {b In which direction.} A light or a sign holds back the direction of its
    [direction] tag. Without one, on a one-way road, the traffic of the road; on
    a two-way road, the travel towards the nearest end of the edge, the junction
    for which it is likely there (for a light, if this end is within 40 m; else
    both directions). At an end of the edge, both directions arriving there. A
    level crossing holds back both.

    {b One junction, one delay.} The lights of a junction are several nodes: one
    per approach, one per carriageway. Along an edge, a node is charged only for
    what exceeds the delays of the nodes passed less than 30 m before, the start
    of the edge included. A light less than 30 m after the start is free as well
    if an edge arriving there, other than this one, has a light in its last 30
    m. *)

type travel = {
  all : int;
  near_start : int;
      (** The part of [all] for the lights less than 30 m after the start. *)
}

type t = {
  car_forward : travel;
  car_backward : travel;
  bicycle_forward : travel;
  bicycle_backward : travel;
  approach_source : bool;
      (** Those who arrive at this end by this edge pass a light in the last 30
          m, not counting the end itself. *)
  approach_target : bool;
  lit_source : bool;
      (** A light holds the traffic back at this end: there is one there or on
          the edge within 30 m. A crossing with signals counts if it is not at
          the very end. *)
  lit_target : bool;
  lit_forward : bool;
      (** A light facing forward travel is at or within 30 m of the target end
          (or a signalized crossing before the end). *)
  lit_backward : bool;
      (** A light facing backward travel is at or within 30 m of the source end
          (or a signalized crossing after the start). *)
}

val of_edge :
  flow:int ->
  flags:int array ->
  lons:int array ->
  lats:int array ->
  len:int ->
  t
(** The controls (lights, signs, level crossings) of the edge whose nodes are
    the first [len] elements of the arrays; [flow] is {!Profile.way}'s. *)

val total : travel -> approaches:int -> own:bool -> int
(** The delay of an arc, given the number of ends of edges with an [approach]
    light at the vertex where it starts, and whether its own edge is one of
    them. *)

(** {1 Crossing a busy road} *)

val crossing : traffic:int -> flags:int -> lit:bool -> int
(** What a vertex costs to those who come by a smaller road:
    [1000 * rank + delay], given its flags and whether a light holds the traffic
    back there; the delay is halved by a marked crossing, halved by an island,
    and at most 10 s with lights.

    [traffic] is that of the busiest road passing through: the second greatest
    {!Profile.way} [traffic] of the ends of edges at the vertex (a road passing
    through has two ends there, a loop too). So a road which only ends there, or
    goes on as a smaller one, is not to be crossed: where a primary road becomes
    secondary, a side street has a secondary road to cross, and the secondary
    road nothing. *)

val crossing_ds : traffic:int -> crossing:int -> int
(** The delay to add to an arc of a road with this [traffic] arriving at a
    vertex with this [crossing]: 0 unless a road of higher rank passes there. *)
