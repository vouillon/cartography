(** The routing pack of an extract ({!Map_format.Route_pack}): the routing graph, its CCH
    topology, the edge shapes projected in the map's frame, and the segments to snap to.

    Built from the tables of {!Route_tables} ([routing/vertices], [routing/edges]) and a
    frame (the map pack's, so that routes overlay the map exactly). The CCH topology
    comes from the Rust builder ([routing-rs], [cch build]), given as a function. *)

open Engine

type stats = {
  graph : Graph_file.stats;
  edges : int;  (** Edges with at least one arc. *)
  shape_points : int;
  segments : int;
}

val build :
  frame:Map_format.Map_pack.frame ->
  cch:(string -> string) ->
  vertices:Table.t ->
  edges:Table.t ->
  Map_format.Route_pack.t * stats
(** [cch graph_file] returns the OSMCCH file of an OSMGRAPH file (both as strings). *)

val hilbert_order : float array -> float array -> int array
(** [hilbert_order xs ys]: the indices of the points sorted by the key of an order-16
    Hilbert curve over their bounding box (ties: by index). *)
