(** The triangles of a chunk's filled areas without indices (M6c): ported from
    the connectivity part of [~/mountains/Corine/clc_codec.ml].

    {b Idea.} A triangulation of a polygon with no vertex inside it is a binary
    tree hanging from a boundary edge: the triangle on an edge [(L.(i), L.(j))]
    of the boundary walk [L] has its apex at [L.(k)], and the triangles left of
    [(i, k)] and right of [(k, j)] are its two subtrees. Its preorder, two bits
    per triangle (has a left child, has a right one), gives every apex: [k] is
    [i + 1] plus the size of the left subtree. A component with holes is first
    cut along one interior edge per extra boundary loop (an edge joining two
    loops not yet joined: earcut's bridges are such edges), which makes it a
    disc whose walk goes round every loop, along both sides of each cut.

    {b Here} the vertices are the chunk's points, which are not reordered: a
    feature's walks are written as runs of consecutive points (up or down), so
    the coding works whatever the triangulation does with the rings (vertices
    left out by earcut's filters, bridges between coincident vertices, rings
    stored in either direction). What it needs (else the feature falls back to
    explicit indices, {!failure}): no triangle repeating a point, every directed
    edge in at most one triangle (one winding, at most two triangles per edge),
    every point of a triangle on the boundary of the triangulation, and each
    connected component a disc once cut.

    {b Streams} (sections [tri_topology] and [tri_bits] of {!Map_chunk}): for
    every feature of every group with triangles ([index_count > 0]), in order,
    in [tri_topology] (unsigned LEB128 varints; [z] marks a zigzagged signed
    value):
    {v
    h = 0                     no triangle
    h = 4 m  (m >= 3)         coded, one component whose walk is the feature's points
                              0, 1, ..., m - 1 (a simple ring stored as it is walked)
    h = 4 C + 2  (C >= 1)     coded, C components; per component:
        R                     runs of its walk (R >= 1), then per run:
          z(start - cursor)   first point, relative to the feature's first point, minus
                              the cursor (0 at each feature, then where the last run
                              would have gone on: start + len)
          z(len)              len > 0: points start, start + 1, ...;
                              len < 0: start, start - 1, ... (|len| points)
    h = 2 T + 1  (T >= 1)     explicit: T triangles, 3 T varints (points relative to the
                              feature's first point)
    v}
    and in [tri_bits], per coded component, its [m - 2] triangles ([m]: its
    walk's length) in the preorder of the tree on the edge from the walk's last
    point to its first, two bits each (1: a left child, 2: a right one), four to
    a byte from the low bits up, with no gap between components or features. The
    triangle on the walk positions [(i, j)] with apex [k] is
    [(L.(i), L.(k), L.(j))]: wound as the original triangles.

    A feature's triangles go to its group's range of the index buffer, features
    in order, components in order (explicit ones as written). The decoded
    triangles are the encoded ones as a set, each with the same winding (maybe
    starting from another of its vertices), in another order.

    The encoder runs natively (it keys edges on 63-bit integers); the decoder
    also in the browser (both builds). *)

(** {1 Encoding} *)

type failure =
  | Repeated_vertex  (** A triangle has the same point twice. *)
  | Shared_edge
      (** A directed edge in two triangles: overlap, or windings that differ. *)
  | Interior_vertex  (** A point all of whose triangles close around it. *)
  | Open_boundary
      (** The boundary edges do not form closed loops (a non-manifold point). *)
  | Not_a_disc
      (** A component is not a disc once cut (or its triangles do not fill it).
      *)
  | Against_walk
      (** A triangle wound against the walk, or two on one walk edge. *)
  | Round_trip  (** The decoded triangles differ (a bug: never seen). *)

val failure_name : failure -> string
val failures : failure list

type writer
(** The two streams of one chunk, being written. *)

type fast_walk_i32_fn =
  (int32, Bigarray.int32_elt, Bigarray.c_layout) Bigarray.Array1.t ->
  int ->
  int ->
  int array ->
  int
(** Optional native fast-path hook for {!add_feature_i32_sub}: given
    [(tris, off, nt, masks_buf)], writes [nt] 2-bit masks into
    [masks_buf.(0 .. nt - 1)] and returns [1] (forward walk), [-1] (reversed
    walk), or [0] (fall back to general encoder). *)

type encode_general_i32_fn =
  (int32, Bigarray.int32_elt, Bigarray.c_layout) Bigarray.Array1.t ->
  int ->
  int ->
  int array ->
  int array ->
  int array ->
  int
(** Optional native general encoder for {!add_feature_i32_sub}: given
    [(tris, off, len, masks_buf, walk_offs, walk_verts)], writes masks and
    flattened walks and returns [ncomp > 0] on success, negative failure code
    [-1 .. -6], or [0] to fall back to OCaml. *)

type encode_general_arr_fn =
  int array -> int -> int -> int array -> int array -> int array -> int
(** Optional native general encoder for {!add_feature_sub} on an [int array]
    slice. *)

val writer :
  ?fast_walk_i32:fast_walk_i32_fn ->
  ?encode_general_i32:encode_general_i32_fn ->
  ?encode_general_arr:encode_general_arr_fn ->
  unit ->
  writer

val add_feature : writer -> int array -> failure option
(** [add_feature w tris]: appends a feature, given its triangles (three points
    per triangle, relative to the feature's first point, all [>= 0]): coded, or
    explicit when it cannot be ([Some reason]). Each coded feature is decoded
    again and compared (a mismatch gives [Some Round_trip] and explicit
    indices). *)

val add_feature_sub : writer -> int array -> int -> int -> failure option
(** [add_feature_sub w tris off len]: {!add_feature} on the slice
    [tris.(off .. off + len - 1)], avoiding copies on the fast paths. *)

val add_feature_i32_sub :
  writer ->
  (int32, Bigarray.int32_elt, Bigarray.c_layout) Bigarray.Array1.t ->
  int ->
  int ->
  failure option
(** [add_feature_i32_sub w tris off len]: {!add_feature} on an off-heap [int32]
    Bigarray slice, avoiding copies on the fast paths. *)

val topology : writer -> string

val bits : writer -> string
(** The streams (the last byte of the bits padded with zeros). *)

val encode_feature : int array -> (int array list * int list, failure) result
(** The coding of one feature: per component its walk (points), and the masks of
    all its components in order. For tests. *)

(** {1 Decoding} *)

val decode_bytes : Map_chunk.t -> bytes
(** The index buffer of a chunk: [Map_chunk.triangle_count * 3] indices,
    little-endian [u16] when the chunk has at most {!Map_chunk.max_u16_points}
    points, else [u32]. Every index is checked to be within its feature's
    points.
    @raise Container.Format_error
      on any malformed stream (never another exception). *)

val decode : Map_chunk.t -> Map_chunk.indices
(** The same as a Bigarray ([U16] or [U32]), as {!Map_chunk.indices}, written
    directly (in the browser, a typed array). *)
