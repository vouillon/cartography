(** The routing pack of M7: everything the browser needs to route on an extract, offline,
    in one file. Built by [osmq routing-pack], read by the Rust runtime
    ([routing-rs/cch/src/pack.rs], which validates it) and, for its header, by the OCaml
    client.

    A {!Container} with magic ["OSMROUTE"], version 1, and these sections:

    {v
    name         type  elements    contents
    frame        f64   8           the frame of the map pack ({!Map_pack.frame}): the
                                   shapes below are in the same coordinates
    profiles     u8    bytes       profile names, each followed by '\n'; profile k
                                   routes on the metric edge:<name> of the graph
    graph        u8    bytes       an OSMGRAPH file (routing-rs/cch/src/graph.rs): CSR
                                   arcs, vertex lon/lat, edge:length_dm, one travel
                                   time metric (deciseconds) per profile
    cch          u8    bytes       an OSMCCH file (routing-rs/cch/src/topology.rs): the
                                   CCH topology of that graph, built by `cch build`
    arc_edge     u32   per arc     2 e + r: arc of the graph -> its edge e (below); r = 0
                                   when the arc runs along e's shape, 1 against it
    shape_first  u32   edges + 1   offsets of each edge's points in shape_xy
    shape_xy     f32   2 per pt    edge shapes (x, y), frame coordinates (Mercator metres
                                   from the origin, as the map pack's line_xy); the first
                                   point is the edge's source vertex, the last its target
    snap_seg     u32   per seg     the segments that can be snapped to, in Hilbert order
                                   of their midpoints: a segment is named by the index in
                                   shape_xy of its first point (its second point is the
                                   next one, of the same edge)
    v}

    {b Edges} are the rows of [routing/edges] that give at least one arc (open to some
    profile in some direction), in table order; an edge gives at most two arcs (one per
    direction). The segments of every such edge are in [snap_seg]; which profiles may
    snap to an edge follows from the metrics of its arcs (the runtime derives it), and
    so does the snapping tree, built at load time over [snap_seg] in that order.

    Nested files ([graph], [cch]) are whole files of their own formats: payloads are
    64-byte aligned, so their own sections stay aligned and are used in place. *)

type float32s = Container.float32s
type int32s = Container.int32s

type t = {
  frame : Map_pack.frame;
  profiles : string array;
  graph : string;  (** The OSMGRAPH file. *)
  cch : string;  (** The OSMCCH file. *)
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
  h_bytes : int;  (** File length. *)
  h_arcs : int;
  h_edges : int;
  h_shape_points : int;
  h_segments : int;
}

val read_header : Container.source -> header
(** What the client needs before handing the bytes to the runtime: the frame (to check
    it against the map's) and the profile names. Checks the container and the sizes of
    the sections it reports.
    @raise Container.Format_error *)

val read : Container.source -> t
(** The whole pack (tests). Checks section sizes and offsets, not the nested files.
    @raise Container.Format_error *)

(** {1 Version 2: the routing pack in cells (M8)}

    The CCH is cut along its separator tree into cells (contiguous rank ranges of whole
    subtrees) and the skeleton T above them (routing-rs/cch/src/cells.rs documents
    every section). Two files: the manifest [NAME.rcells], read here, and the chunks
    [NAME.rchunks]: chunk 0 is T, chunk [c + 1] is cell [c], each a byte range given by
    the manifest, loaded by the runtime ([rt_cells_load]) after a hash check. Written by
    [cch cells PACK.routing NAME] (or [osmq routing-pack --cells N]) from a version-1
    pack, which stays the reference. *)

val cells_magic : string

type cells_manifest = {
  c_frame : Map_pack.frame;
  c_profiles : string array;
  c_ranks : int;  (** Graph vertices. *)
  c_cells : int;
  c_t_nodes : int;
  c_t_arcs : int;
  c_edges : int;
  c_points : int;  (** Shape points of the whole pack. *)
  c_max_edge_points : int;
  c_hybrid : bool;  (** T carries the default contributions of the cells. *)
  c_offsets : float array;
      (** Chunk byte offsets: T, cells, then (hybrid packs) the defaults of each metric,
          end. *)
  c_bbox : float array;  (** Per cell: min x, min y, max x, max y of its snappable segments. *)
  c_mask : int array;  (** Per cell: the metrics that may snap in it (bit set). *)
  c_cell_nodes : int array;
  c_cell_boundary : int array;
  c_bytes : int;  (** Manifest length. *)
}

val read_cells_manifest : Container.source -> cells_manifest
(** @raise Container.Format_error *)

val chunk_range : cells_manifest -> int -> int * int
(** [chunk_range m part]: byte offset and length of chunk [part] (0: T, [c + 1]: cell
    [c], then the defaults) in the chunks file. *)

val defaults_part : cells_manifest -> int -> int option
(** The chunk of the hybrid defaults of metric [k] (fetched only in the hybrid mode,
    for the metric in use), if the pack has them. *)

val cells_in_box : cells_manifest -> float -> float -> float -> float -> int list
(** Cells whose segment box meets the box [x0 y0 x1 y1] (frame coordinates). *)
