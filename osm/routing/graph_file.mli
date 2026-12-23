(** Export of the routing graph in the OSMGRAPH format of [routing-rs] (see
    [routing-rs/cch/src/graph.rs]): a directed graph in CSR form with vertex
    coordinates and one [u32] attribute per edge.

    Each edge of [routing/edges] gives up to two directed edges, source to
    target and target to source, kept when open for at least one profile.
    Attributes: [length_dm], and one metric per profile named after it ([car],
    [bicycle], [foot]): the travel time in deciseconds, or [0xFFFFFFFF] (the
    CCH's infinity) where that profile may not use the edge in that direction.
    Nodes are the vertices of [routing/vertices], by dense id; that table maps
    them back to OSM node ids. *)

open Engine

type stats = {
  nodes : int;
  arcs : int;
  length_dm : int;
  open_arcs : (string * int) list;
}
(** [length_dm]: total over the undirected edges. [open_arcs]: per profile. *)

type int32s = (int32, Bigarray.int32_elt, Bigarray.c_layout) Bigarray.Array1.t
type int64s = (int64, Bigarray.int64_elt, Bigarray.c_layout) Bigarray.Array1.t

val write : string -> vertices:Table.t -> edges:Table.t -> stats
(** [write file ~vertices ~edges] (tables of {!Route_tables}): streams the
    OSMGRAPH file to [file]. Uses the fast in-memory parallel CSR builder when
    it fits within the memory budget, and automatically switches to a
    vertex-striped out-of-core CSR writer (bit-for-bit identical) when the CSR
    arrays exceed the budget. *)

val write_striped :
  ?stripe_bytes:int -> string -> vertices:Table.t -> edges:Table.t -> stats
(** Like {!write}, with an optional [stripe_bytes] cap forcing striped
    out-of-core CSR construction (primarily for testing and memory-bounded
    exports). *)

val write_with_edge_map :
  ?stripe_bytes:int ->
  arc_edge_file:string ->
  vertices:Table.t ->
  edges:Table.t ->
  string ->
  stats * int32s * int
(** [write_with_edge_map ~arc_edge_file ~vertices ~edges graph_file] streams the
    OSMGRAPH file to [graph_file] and raw little-endian [u32] [arc_edge] values
    to [arc_edge_file], returning [(stats, edge_rows, arc_count)]. Bounds peak
    memory via vertex-striped out-of-core CSR construction when above the memory
    budget. *)

val write_node_ids : string -> vertices:Table.t -> unit
(** [write_node_ids file ~vertices] writes the OSM node id of each vertex, in
    vertex order, as little-endian 64-bit integers: what [cch build --nodes]
    reads to recognise the vertices of the previous build
    ([routing-rs/cch-build/src/partition.rs]). *)

(** {1 In memory} *)

type t = {
  lon : int32s;
  lat : int32s;  (** Per node (vertex id), 1e-7 degree. *)
  first_out : int64s;  (** CSR offsets, [nodes + 1]. *)
  head : int32s;  (** Per arc. *)
  length : int32s;  (** Per arc: [length_dm] of its edge. *)
  metrics : (string * int32s) list;
      (** Per profile, per arc; [-1l] ([0xFFFFFFFF]): closed. *)
  arc_edge : int32s;
      (** Per arc: [2 e + r] (unsigned 32-bit), [e] the edge it comes from
          (numbered below), [r = 1] when the arc runs from the edge's target to
          its source. *)
  edge_rows : int32s;
      (** The edges: rows of [routing/edges] (positions in table order) that
          gave at least one arc, in table order (unsigned 32-bit). *)
  total_length_dm : int;  (** Over all rows of [routing/edges]. *)
}

val build : vertices:Table.t -> edges:Table.t -> t
(** Arcs are grouped by tail; within a tail, in table order of their edges, the
    forward arc first. *)

val output : out_channel -> t -> unit
(** Writes the OSMGRAPH file (streamed: no copy of the arrays). *)

val stats : t -> stats
