(** The file of a packed R-tree: one mappable file per indexed table.

    {1 Layout}

    The file is a sequence of 4096-byte pages of little-endian [int32] words.

    {v
    page 0                header (below)
    for each tier t:      its levels, top (root) first, each starting on a page:
                            level l: pages_for(count_l) pages of boxes (see Boxes)
                          then, for an explicit tier, its row ids: ceil(n / 1024) pages
                            of int32
    v}

    Header words:
    {v
    0, 1    magic "OSMNGRTR"
    2       version (1)
    3       words per page (1024)
    4       leaf_rows R: table rows per leaf page
    5       fanout B (a power of 2, 2 to 256)
    6, 7    table rows (low 31 bits, high bits)
    8       number of tiers T (1 to 8)
    9       threshold: largest extent of a tier-0 feature (2^31 - 1: no other tier)
    10      ratio between the extent bounds of successive tiers
    11      checksum of the pages after the header
    12      checksum of the header (words 0 to 1023, this one taken as 0)
    13      number of pages of the file
    14      length in bytes of the spec string
    16 + 40 t   tier t: kind (0 implicit, 1 explicit), number n of level-0 boxes,
                first page of the row ids, number of levels L, then for each level
                l = 0 (bottom) .. L - 1: first page, number of boxes
    512 ..  the spec string (bytes, padded with zeros)
    v}

    Tier 0 is implicit: its level-0 box [p] is the bounding box of the tier-0
    rows [p * R .. (p + 1) * R - 1] of the table (rows are not listed: the leaf
    pages are the table). The other tiers are explicit: level-0 box [i] is the
    box of the row [ids.(i)], in increasing row order. In every tier, box [j] of
    level [l + 1] bounds the boxes [j * B .. (j + 1) * B - 1] of level [l]; the
    top level has at most [B] boxes (it is the root node). A tier with no box
    has no level.

    Checksums: FNV-1a (on 63-bit ints) over the 32-bit words, then a final
    xor-shift-multiply mix, truncated to 31 bits. *)

type level = { first_page : int; count : int }

type tier = {
  explicit : bool;
  entries : int;  (** Boxes of level 0. *)
  levels : level array;  (** Bottom-up: [levels.(0)] is level 0. *)
  ids_page : int;  (** First page of the row ids (explicit tiers). *)
}

type header = {
  leaf_rows : int;
  fanout : int;
  table_rows : int;
  threshold : int;
  ratio : int;
  tiers : tier array;
  spec : string;
  pages : int;
}

type t = { header : header; words : Boxes.words }

val no_threshold : int
(** [2{^31} - 1]. *)

(** {1 Writing} *)

type level_boxes = {
  x0 : int array;
  y0 : int array;
  x1 : int array;
  y1 : int array;
}
(** Boxes of a level, as four arrays of the same length (empty boxes allowed).
*)

type tier_data = {
  tier_explicit : bool;
  tier_levels : level_boxes array;
  ids : int array;
}
(** Levels bottom-up; [ids] for an explicit tier (as many as level-0 boxes). *)

val write :
  string ->
  leaf_rows:int ->
  fanout:int ->
  table_rows:int ->
  threshold:int ->
  ratio:int ->
  spec:string ->
  tier_data array ->
  int
(** Writes the file (into a temporary file renamed into place) and returns its
    size in bytes. *)

(** {1 Reading} *)

exception Invalid of string

val open_ : string -> t
(** Maps the file and verifies it: magic, version, checksums, sizes, every level
    and id page within the file, level counts consistent with the fanout, row
    ids increasing and below the table rows.
    @raise Invalid if anything is wrong (truncated, corrupted, not an index). *)

val id : t -> tier -> int -> int
(** [id f tier i]: the row of box [i] of level 0 of an explicit tier. *)

val bytes : t -> int
