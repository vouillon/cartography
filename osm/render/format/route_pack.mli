(** The routing pack (M7; format 3, M8: one topology per profile group):
    everything the browser needs to route on an extract, offline, in one file.
    Built by [osmq routing-pack], read by the Rust runtime
    ([routing-rs/cch/src/pack.rs], which validates it) and, for its header, by
    the OCaml client.

    A {!Container} with magic ["OSMROUTE"], version 3, and these sections:

    {v
    name         type  elements    contents
    frame        f64   8           the frame of the map pack ({!Map_pack.frame}): the
                                   shapes below are in the same coordinates
    profiles     u8    bytes       profile names, each followed by '\n'; profile k
                                   routes on the metric edge:<name> of the graph
    graph        u8    bytes       an OSMGRAPH file (routing-rs/cch/src/graph.rs): CSR
                                   arcs, vertex lon/lat, edge:length_dm, one travel
                                   time metric (deciseconds) per profile
    groups       u32   metrics     the profile group of each metric (the profiles, then
                                   the length metric): groups are 0 .. G-1, each with
                                   at least one profile
    cch:<g>      u8    bytes       per group g, an OSMCCH file
                                   (routing-rs/cch/src/topology.rs): the CCH topology of
                                   the arcs open to some profile of the group, on the
                                   vertices of those arcs, in the graph's vertex and arc
                                   ids (vertices outside it have no rank), built by
                                   `cch build --open P1,P2`
    arc_edge     u32   per arc     2 e + r: arc of the graph -> its edge e (below); r = 0
                                   when the arc runs along e's shape, 1 against it
    shape_first  u32   edges + 1   offsets of each edge's points in shape_xy
    shape_xy     f32   2 per pt    edge shapes (x, y), frame coordinates (Mercator metres
                                   from the origin, as the map pack's line_xy) rounded to
                                   the nearest multiple of 0.1 (the float32 nearest to
                                   n / 10 for an integer n: the cell pack, format 6,
                                   stores n); the first point is the edge's source
                                   vertex, the last its target
    snap_seg     u32   per seg     the segments that can be snapped to, in Hilbert order
                                   of their midpoints: a segment is named by the index in
                                   shape_xy of its first point (its second point is the
                                   next one, of the same edge)
    v}

    {b Edges} are the rows of [routing/edges] that give at least one arc (open
    to some profile in some direction), in table order; an edge gives at most
    two arcs (one per direction). The segments of every such edge are in
    [snap_seg]; which profiles may snap to an edge follows from the metrics of
    its arcs (the runtime derives it: open in some direction, in the largest
    strongly connected component of the profile's graph), and so does the
    snapping tree, built at load time over [snap_seg] in that order.

    Metric k routes on the topology of its group. The length metric (decimetres)
    is defined on the arcs of its group (open to one of its profiles): with the
    default groups [car;bicycle,foot,length] it measures the walking and cycling
    network, the one a "shortest" route is wanted on, and costs no topology of
    its own. Vertex, arc and edge ids are the graph's for every group, so
    snapping, edge ids and shapes are shared.

    Nested files ([graph], [cch:<g>]) are whole files of their own formats:
    payloads are 64-byte aligned, so their own sections stay aligned and are
    used in place. Packs of an older format are refused with a message saying to
    rebuild them. *)

type float32s = Container.float32s
type int32s = Container.int32s

type t = {
  frame : Map_pack.frame;
  profiles : string array;
  graph : string;  (** The OSMGRAPH file. *)
  groups : int array;  (** Group of each metric (profiles, then length). *)
  cchs : string array;  (** The OSMCCH file of each group. *)
  arc_edge : int32s;
  shape_first : int32s;
  shape_xy : float32s;
  snap_seg : int32s;
}

val magic : string
val version : int
val to_bytes : t -> bytes

type header = {
  h_frame : Map_pack.frame;
  h_profiles : string array;
  h_groups : int array;  (** Group of each metric. *)
  h_bytes : int;  (** File length. *)
  h_arcs : int;
  h_edges : int;
  h_shape_points : int;
  h_segments : int;
}

val read_header : Container.source -> header
(** What the client needs before handing the bytes to the runtime: the frame (to
    check it against the map's) and the profile names. Checks the container and
    the sizes of the sections it reports.
    @raise Container.Format_error *)

val read : Container.source -> t
(** The whole pack (tests). Checks section sizes and offsets, not the nested
    files.
    @raise Container.Format_error *)

val parse_groups : string -> string array -> int array
(** [parse_groups spec profiles]: the group of each metric from a spec such as
    ["car;bicycle,foot,length"]: groups separated by [;], profiles by [,];
    [length] names the group of the length metric (default: the last group).
    Every profile in exactly one group, every group with a profile.
    @raise Failure otherwise. *)

(** {1 The routing pack in cells (format 6, M8, M10)}

    Per profile group, its topology cut along its separator tree into cells
    (contiguous rank ranges of whole subtrees, sized by bytes) and the skeleton
    T above them; the edge geometry in chunks of its own, one per set of parts
    that need it (an edge's part in each group it belongs to), stored once
    (format 5; format 4 had a copy per group) next to the first part needing it,
    its edges in Hilbert order and its shapes on the 0.1 grid as BP32 deltas
    (format 6; format 5 had float32 shapes and a segment index): what the first
    group fetches together is contiguous, a later group fetches the chunks it
    shares from there (routing-rs/cch/src/cells.rs documents every section). Two
    files: the manifest [NAME.rcells], read here, and the chunks [NAME.rchunks],
    each a byte range given by the manifest, loaded by the runtime
    ([rt_cells_load]) after a hash check: a part after its geometry chunks, a
    cell after its group's T. Written by [cch cells PACK.routing NAME] (or
    [osmq routing-pack --cells]) from a monolithic pack, which stays the
    reference. *)

val cells_magic : string

val cells_version : int
(** 6. The manifest's [sizes] 10 to 12 give the versions of the geometry chunks
    (6), of the other chunks (6: compact skeletons, cells and defaults; 5
    before) and the manifest's revision (1); another value is refused (an older
    pack: cut it again; a later one: update the viewer). *)

type cells_manifest = {
  c_frame : Map_pack.frame;
  c_profiles : string array;
  c_metric_group : int array;  (** Group of each metric. *)
  c_groups : int;
  c_group_t_part : int array;
      (** The T part of each group (its cells follow). *)
  c_group_first_cell : int array;
  c_group_cells : int array;
  c_cells : int;  (** All groups. *)
  c_edges : int;
  c_points : int;  (** Shape points of the whole pack. *)
  c_max_edge_points : int;
  c_hybrid : bool;  (** The pack has the default contributions of the cells. *)
  c_offsets : float array;  (** Chunk byte offsets, chunks + 1. *)
  c_part_chunk : int array;  (** Routing chunk of each part. *)
  c_part_geom : int array array;  (** Geometry chunks (ids) of each part. *)
  c_geom_chunk : int array;
      (** Chunk of geometry chunk [q] for group [g], at [q * c_groups + g] (the
          same chunk for every group needing it); -1: none (the group does not
          need it). *)
  c_defaults_chunk : int array;
      (** Chunk of each metric's defaults, -1: none. *)
  c_bbox : float array;
      (** Per cell: min x, min y, max x, max y of its snappable segments. *)
  c_box_first : int array;
      (** Per cell, its first box in [c_boxes] (cells + 1). *)
  c_boxes : float array;
      (** Boxes covering each cell's snappable segments (as [c_bbox]). *)
  c_mask : int array;
      (** Per cell: the metrics of its group that may snap in it (bit set). *)
  c_cell_nodes : int array;
  c_cell_boundary : int array;
  c_bytes : int;  (** Manifest length. *)
}

val read_cells_manifest : Container.source -> cells_manifest
(** @raise Container.Format_error
      (with a message saying to rebuild an older pack) *)

val chunk_count : cells_manifest -> int

val chunk_range : cells_manifest -> int -> float * int
(** [chunk_range m chunk]: byte offset and length of a chunk in the chunks file.
    The offset is a float: a country's chunks file passes 2 GiB (France: 4.4
    GB), beyond the 32-bit ints of the browser build. *)

val t_part : cells_manifest -> int -> int
(** The T part of a group. *)

val cell_part : cells_manifest -> int -> int
(** The part of a cell (index over all groups). *)

val part_group : cells_manifest -> int -> int

val part_chunks : cells_manifest -> int -> int list
(** The chunks a part needs, in loading order: its group's copies of its
    geometry chunks, then its routing chunk (not its group's T); consecutive in
    the chunks file. *)

val defaults_chunk : cells_manifest -> int -> int option
(** The chunk of the hybrid defaults of metric [k] (fetched only in the hybrid
    mode, for the metric in use), if the pack has them. *)

val cells_in_box :
  cells_manifest -> int -> float -> float -> float -> float -> int list
(** [cells_in_box m g x0 y0 x1 y1]: the cells of group [g] one of whose segment
    boxes (a k-d split of its snappable segments) meets the box (frame
    coordinates). *)
