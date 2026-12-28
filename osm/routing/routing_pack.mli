(** The routing pack of an extract ({!Map_format.Route_pack}): the routing
    graph, one CCH topology per profile group, the edge shapes projected in the
    map's frame, and the segments to snap to.

    Built from the tables of {!Route_tables} ([routing/vertices],
    [routing/edges]) and a frame (the map pack's, so that routes overlay the map
    exactly). The CCH topologies come from the Rust builder ([routing-rs],
    [cch build --open]), given as a function. *)

open Engine

type stats = {
  graph : Graph_file.stats;
  edges : int;  (** Edges with at least one arc. *)
  shape_points : int;
  segments : int;
}

type sizes = {
  file_bytes : int;
  graph_bytes : int;
  cch_bytes : int list;  (** Per group. *)
}

val default_groups : string
(** ["car;bicycle,foot,bicycle_fast,bicycle_safe"]. *)

type turns = {
  arc_edge : string;
      (** Of the graph: [2 e + r] of each arc, 32-bit little-endian integers. *)
  restrictions : string;
      (** The turn restrictions, as [cch build --restrictions] reads them. *)
  copies : string;
      (** Prefix of the files to write: the vertex of each copy of a vertex
          ([copies ^ ".copy_of"]) and the arcs next to them
          ([copies ^ ".copy_arcs"]), 32-bit integers. *)
}
(** The files with which a topology is to obey turn restrictions. *)

val write :
  ?restrictions:Table.t ->
  ?on_before_cch:(unit -> unit) ->
  frame:Map_format.Map_pack.frame ->
  groups:string ->
  cch:
    (threads:int ->
    graph:string ->
    open_:string list ->
    turns:turns option ->
    string ->
    unit) ->
  vertices:Table.t ->
  edges:Table.t ->
  tmp:string ->
  string ->
  stats * sizes
(** [write ~frame ~groups ~cch ~vertices ~edges ~tmp file] writes the pack to
    [file], streamed: the bytes of {!Map_format.Route_pack.to_bytes} without
    holding the pack in memory. [groups] is the profile group spec
    ({!Map_format.Route_pack.parse_groups}, e.g. {!default_groups}).
    [cch ~threads ~graph ~open_ ~turns out] writes to [out] the OSMCCH file of
    the topology of the arcs of the OSMGRAPH file [graph] open to some profile
    of [open_], using at most [threads] worker threads, and the copies of
    vertices that [turns] asks for. The [restrictions]
    ({!Route_tables.Restrictions}; default: none) are those of the car: only the
    topology of a group of the car alone obeys them. [cch] is called after the
    graph is written and released, so that a builder run as another process has
    the memory. When several groups fit within the memory budget on >= 8
    domains, they run concurrently with [threads] split proportionally so total
    threads never exceed {!Engine.Config.domains}. The graph and the topologies
    are temporary files [tmp ^ ".graph"] and [tmp ^ ".<group>.cch"], removed at
    the end.

    Memory: the graph's arrays while it is built (about 70 bytes per arc), then
    the arcs' edges, the shapes in 0.1 m [int32] grid units and one [int64] per
    snapping segment (streamed out of core above the memory budget).
    @raise Failure on a bad group spec. *)

val build :
  ?restrictions:Table.t ->
  frame:Map_format.Map_pack.frame ->
  groups:string ->
  cch:
    (string ->
    open_:string list ->
    restrictions:string option ->
    string * string * string) ->
  vertices:Table.t ->
  edges:Table.t ->
  unit ->
  Map_format.Route_pack.t * stats
(** {!write} to a temporary file, read back: for tests and small extracts.
    [cch graph ~open_ ~restrictions] takes and returns the files' contents: the
    topology, and the two of the copies (used only with [restrictions]). *)

val quantise : float -> float
(** [quantise v]: the multiple of 0.1 nearest to the frame coordinate [v] (as a
    float, before its float32 rounding; 0, never -0). *)

val quantise_grid : float -> int32
(** [quantise_grid v]: the exact integer multiple of 0.1 m nearest to the frame
    coordinate [v], as stored in [OSMROUTE] v5 [shape_xy] and [OSMRGEOM] cell
    geometry chunks.
    @raise Invalid_argument if [v] is non-finite or outside [int32] grid range.
*)

val hilbert_order : float array -> float array -> int array
(** [hilbert_order xs ys]: the indices of the points sorted by the key of an
    order-16 Hilbert curve over their bounding box (ties: by index). *)
