(** The routing pack of an extract ({!Map_format.Route_pack}): the routing graph, one CCH
    topology per profile group, the edge shapes projected in the map's frame, and the
    segments to snap to.

    Built from the tables of {!Route_tables} ([routing/vertices], [routing/edges]) and a
    frame (the map pack's, so that routes overlay the map exactly). The CCH topologies
    come from the Rust builder ([routing-rs], [cch build --open]), given as a function. *)

open Engine

type stats = {
  graph : Graph_file.stats;
  edges : int;  (** Edges with at least one arc. *)
  shape_points : int;
  segments : int;
}

val build :
  frame:Map_format.Map_pack.frame ->
  groups:string ->
  cch:(string -> open_:string list -> string) ->
  vertices:Table.t ->
  edges:Table.t ->
  Map_format.Route_pack.t * stats
(** [groups] is the profile group spec ({!Map_format.Route_pack.parse_groups}, e.g.
    ["car;bicycle,foot,length"]). [cch graph_file ~open_] returns the OSMCCH file of the
    topology of the arcs of an OSMGRAPH file open to some profile of [open_] (all as
    strings).
    @raise Failure on a bad group spec. *)

val hilbert_order : float array -> float array -> int array
(** [hilbert_order xs ys]: the indices of the points sorted by the key of an order-16
    Hilbert curve over their bounding box (ties: by index). *)
