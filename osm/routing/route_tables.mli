(** The tables of the routing graph, stored under [routing/] (all sorted, see
    each). Per-profile columns are named after the profile: [car_fwd_speed],
    [car_blocked], ..., those of the costs after the metric: [car_fwd_ds],
    [bicycle_safe_fwd_ds], ... *)

open Engine

module Ways : sig
  (** Routable ways and their speeds. Sorted by [way], unique. *)

  val path : string
  val def : Table.def
  val way : int E.t

  val speed : Profile.t -> Profile.direction -> int E.t
  (** Tenths of km/h, null when closed. *)

  val traffic : int E.t

  val flow : int E.t
  (** See {!Profile.way}. *)

  val slope : int E.t
  (** {!Slope.kind_code}. *)

  val stress : Profile.direction -> int E.t
  (** See {!Profile.way}; {!Profile.signed_stress} on the signed cycle routes.
  *)

  val table : Db.t -> Table.t
end

module Points : sig
  (** The located nodes of routable ways, in way order, with what cutting needs.
      Sorted by [way], [piece], [seq]. *)

  val path : string
  val def : Table.def
  val way : int E.t
  val seq : int E.t
  val node : int E.t
  val lon : int E.t
  val lat : int E.t

  val is_vertex : bool E.t
  (** The way is cut here. *)

  val piece : int E.t
  (** Number of the edge of the way that starts here or runs through here. *)

  val next_node : int E.t
  val next_lon : int E.t
  val next_lat : int E.t

  val flags : int E.t
  (** {!Profile.node_flags_of_slots}. *)

  val next_flags : int E.t

  val hop_out : bool E.t
  (** A hop starts here: the next node of the way is located and is another
      node. *)

  val hop_in : bool E.t
  val blocked : Profile.t -> bool E.t
  val table : Db.t -> Table.t
end

module Vertices : sig
  (** Sorted by [vertex] (dense, from 0, in Hilbert order of the coordinates),
      unique; also unique on [node]. *)

  val path : string
  val def : Table.def
  val vertex : int E.t
  val node : int E.t
  val lon : int E.t
  val lat : int E.t
  val blocked : Profile.t -> bool E.t

  val crossing : int E.t
  (** What is to be crossed here ({!Delay.crossing}). *)

  val approaches : int E.t
  (** The number of ends of edges here with a light just before
      ({!Delay.total}). *)

  val table : Db.t -> Table.t
end

module Edges : sig
  (** Sorted by [source], [way], [piece]. *)

  val path : string
  val def : Table.def
  val source : int E.t
  val target : int E.t
  val way : int E.t
  val piece : int E.t
  val source_node : int E.t
  val target_node : int E.t
  val length_dm : int E.t

  val cost : Profile.metric -> Profile.direction -> int E.t
  (** {!Profile.cost_ds}: deciseconds, delays included, [Forward] from source to
      target; null when closed. *)

  val lons : int list E.t

  val lats : int list E.t
  (** The shape, source first, target last. *)

  val table : Db.t -> Table.t
end

module Restrictions : sig
  (** The turn restrictions of the car: sequences of edges, each open, from the
      edge before the turn to the one after it ({!Restriction.sequences}).
      Sorted by [relation], [number]. *)

  val path : string
  val def : Table.def
  val relation : int E.t

  val number : int E.t
  (** Of the sequence among those of the relation, from 0. *)

  val only : bool E.t
  (** The last edge is the only one allowed after the others, instead of the one
      forbidden. *)

  val ways : int list E.t

  val pieces : int list E.t
  (** With [ways], the edges: {!Edges.way}, {!Edges.piece}. *)

  val reversed : int list E.t
  (** For each edge, 1 if it is followed from target to source, else 0. *)

  val table : Db.t -> Table.t
end
