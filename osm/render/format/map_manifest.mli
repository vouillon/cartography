(** The manifest of a chunked map (M6b): everything the client needs before fetching
    any geometry, in one small file. The geometry is in one data file ([data]), a
    sequence of {!Map_chunk}s, each at an offset that is a multiple of 64.

    {b Tiers.} The map is stored several times, once per zoom tier: tier [t] holds the
    features of the classes visible somewhere in [\[min_zoom, max_zoom)], simplified
    with a tolerance tied to the size of a pixel at [max_zoom] (the last tier is the
    full data). The client draws one tier at a time.

    {b Chunks and the tree.} The features of a tier, in Hilbert order, are cut into
    consecutive chunks of about the same size. Chunk [k] of a tier is the leaf [k] of a
    packed R-tree over the chunks' boxes: level 1 bounds groups of [fanout]
    consecutive chunks, level 2 groups of [fanout] level-1 nodes, and so on up to a root
    of at most [fanout] nodes, so that every node covers a contiguous range of chunks (a
    contiguous byte range of the data file). The manifest stores the levels above the
    chunks; {!search} walks them.

    A {!Container} with magic ["OSMMAP\000\000"], version 1, and these sections:

    {v
    name         type  elements       contents
    frame        f64   8              as Map_pack
    background   f32   4              as Map_pack
    class_names  u8    bytes          as Map_pack
    layers       i32   8 per layer    cls, kind, pass, z, bucket, 0, 0, 0 (drawing order)
    paints       f32   12 per layer   as Map_pack
    meta         f64   8              fanout, triangles (0/1), rings (0/1), data length,
                                      buckets, layer_step, coded (0/1), 0
    data_file    u8    bytes          name of the data file, relative to the manifest
    tiers        f64   8 per tier     min_zoom, max_zoom, tolerance_m, grid_m,
                                      chunk_first, chunk_count, level_first, level_count
    chunks       f64   8 per chunk    offset, length, min_x, min_y, max_x, max_y,
                                      features, points
    chunk_hash   u8    16 per chunk   BLAKE2b-128 of the chunk's bytes
    levels       i32   2 per level    node_first, node_count (levels 1 and up of every
                                      tier, bottom-up)
    nodes        f64   4 per node     min_x, min_y, max_x, max_y
    v}

    Boxes are frame coordinates (Mercator metres from the frame's origin). Offsets and
    lengths are bytes, stored as [f64] (exact up to 2{^ 53}; an OCaml [int] in the
    browser holds 31 bits). *)

type box = Map_chunk.box

type layer = {
  cls : int;
  bucket : int;
      (** The layering bucket (0: ground level, 1 and up: bridges and higher layers). *)
  kind : Map_pack.kind;
  pass : Map_pack.pass;
  z : int;  (** The drawing order: layers are sorted by [z]. *)
  paint : Map_pack.paint;
}

type tier = {
  min_zoom : float;
  max_zoom : float;  (** [infinity] for the last tier. *)
  tolerance_m : float;  (** Simplification tolerance, Mercator metres (0: none). *)
  grid_m : float;  (** Cell of the grid oversized features are cut on, Mercator metres. *)
  chunk_first : int;
  chunk_count : int;
}

type chunk = {
  offset : float;  (** In the data file, a multiple of 64. *)
  length : int;
  box : box;
  features : int;
  points : int;
  hash : string;  (** 16 bytes. *)
}

type t = {
  frame : Map_pack.frame;
  background : Map_pack.colour;
  classes : string array;
  layers : layer array;
  buckets : int;  (** Layering buckets: [0 .. buckets - 1]. *)
  layer_step : int;  (** A layer of bucket [b] is drawn at its style [z] plus [b * layer_step]. *)
  triangles : bool;  (** The chunks have triangle indices (section [indices]). *)
  coded : bool;
      (** The chunks have coded triangles (sections [tri_topology], [tri_bits],
          {!Tri_codec}); a map may have both, and rings too ([--fill all]). *)
  rings : bool;  (** The chunks have rings (stencil-then-cover fills). *)
  fanout : int;
  tiers : tier array;
  chunks : chunk array;  (** Tier by tier. *)
  nodes : box array array array;
      (** [nodes.(tier).(l - 1)]: the boxes of level [l >= 1] of the tier's tree; the last
          level has at most [fanout] boxes (none when the tier has at most [fanout]
          chunks). *)
  data : string;
  data_length : float;
}

val magic : string
val version : int

val levels : fanout:int -> box array -> box array array
(** The levels above some leaf boxes: level 1 bounds groups of [fanout] leaves, and so
    on until a level of at most [fanout] boxes. *)

val to_bytes : t -> bytes

val read : Container.source -> t
(** Reads and {!check}s a manifest. @raise Container.Format_error *)

val check : t -> unit
(** Section sizes, layers sorted by [z] with valid classes and buckets, tiers
    contiguous and covering the chunks in order, chunks in increasing non-overlapping
    64-aligned ranges within [data_length], hashes of 16 bytes, node levels of the
    sizes {!levels} gives (their boxes are not recomputed: see {!check_tree}).
    @raise Container.Format_error otherwise. *)

val check_tree : t -> unit
(** Every node box is the union of its children's boxes. @raise Container.Format_error *)

(** {1 Selection} *)

val search : t -> tier:int -> box -> int list
(** The chunks of a tier whose box intersects the query box (indices into [chunks]),
    increasing: a walk of the tree from its top level. *)

val brute_force : t -> tier:int -> box -> int list
(** Same, by scanning the tier's chunks (the oracle of {!search}). *)

val tier_of_chunk : t -> int -> int
