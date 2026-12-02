(** Export of the routing graph in the OSMGRAPH format of [routing-rs] (see
    [routing-rs/cch/src/graph.rs]): a directed graph in CSR form with vertex coordinates
    and one [u32] attribute per edge.

    Each edge of [routing/edges] gives up to two directed edges, source to target and
    target to source, kept when open for at least one profile. Attributes: [length_dm],
    and one metric per profile named after it ([car], [bicycle], [foot]): the travel time
    in deciseconds, or [0xFFFFFFFF] (the CCH's infinity) where that profile may not use
    the edge in that direction. Nodes are the vertices of [routing/vertices], by dense id;
    that table maps them back to OSM node ids. *)

open Engine

type stats = { nodes : int; arcs : int; length_dm : int; open_arcs : (string * int) list }
(** [length_dm]: total over the undirected edges. [open_arcs]: per profile. *)

val write : string -> vertices:Table.t -> edges:Table.t -> stats
(** [write file ~vertices ~edges] (tables of {!Route_tables}). *)
