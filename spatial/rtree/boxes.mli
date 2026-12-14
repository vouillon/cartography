(** Boxes in blocked struct-of-arrays pages, and the node-scan kernel.

    A page is 4096 bytes: 1024 little-endian [int32] words holding 256 boxes as
    four arrays, [min_x[256] min_y[256] max_x[256] max_y[256]]. A sequence of
    boxes (one level of a tree) fills consecutive pages: box [i] is slot
    [i mod 256] of page [i / 256].

    An empty box (padding, or a node whose children are all empty) has
    [min = 0x7fffffff] and [max = -0x80000000] on both axes: it intersects no
    valid query box (coordinates of 10{^ -7} degree are within [±1.8e9]).

    Boxes are closed: [(min_x, min_y, max_x, max_y)] contains the points with
    [min_x <= x <= max_x] and [min_y <= y <= max_y]. *)

type words = Engine_buffer.int32s

val page_bytes : int
(** 4096. *)

val page_words : int
(** 1024. *)

val per_page : int
(** 256. *)

val empty_min : int
val empty_max : int

val pages_for : int -> int
(** Pages needed for [n] boxes. *)

val set : words -> page:int -> int -> int -> int -> int -> int -> unit
(** [set w ~page i min_x min_y max_x max_y] writes box [i] of the sequence
    starting at page [page]. *)

val min_x : words -> page:int -> int -> int
val min_y : words -> page:int -> int -> int
val max_x : words -> page:int -> int -> int
val max_y : words -> page:int -> int -> int
val is_empty : words -> page:int -> int -> bool

val intersecting :
  words ->
  page:int ->
  first:int ->
  count:int ->
  int ->
  int ->
  int ->
  int ->
  int array ->
  int
(** The kernel. [intersecting w ~page ~first ~count qx0 qy0 qx1 qy1 out]: writes
    to [out.(0 ..)] the indices [i] in [\[first, first + count)] of the boxes of
    the sequence starting at [page] that intersect the query box
    [(qx0, qy0, qx1, qy1)], in increasing order, and returns how many. The boxes
    [first .. first + count - 1] must lie in one page
    ([first mod 256 + count <= 256]) and [out] must have room for [count]
    indices. This loop is the seam for a SIMD implementation: it reads four
    contiguous [int32] arrays and does four comparisons per box. *)
