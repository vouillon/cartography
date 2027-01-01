(** The manifest of a chunked map (M6b): everything the client needs before
    fetching any geometry, in one small file. The geometry is in one data file
    ([data]), a sequence of {!Map_chunk}s, each at an offset that is a multiple
    of 64.

    {b Tiers.} The map is stored several times, once per zoom tier: tier [t]
    holds the features of the classes visible somewhere in
    [\[min_zoom, max_zoom)], simplified with a tolerance tied to the size of a
    pixel at [max_zoom] (the last tier is the full data). The client draws one
    tier at a time.

    {b Chunks and the tree.} The features of a tier, in Hilbert order, are cut
    into consecutive chunks of about the same size. Chunk [k] of a tier is the
    leaf [k] of a packed R-tree over the chunks' boxes: level 1 bounds groups of
    [fanout] consecutive chunks, level 2 groups of [fanout] level-1 nodes, and
    so on up to a root of at most [fanout] nodes, so that every node covers a
    contiguous range of chunks (a contiguous byte range of the data file). The
    manifest stores the levels above the chunks; {!search} walks them.

    {b Labels} (M9, {!Map_labels}): each tier also has label chunks, stored
    after all the geometry chunks (the [chunks] of every tier, then the label
    chunks of every tier), with their own tree; the label classes (names and
    styles) are in the manifest.

    {b Pages} (version 5, M10): a country has tens of thousands of chunks
    (France 86,656, 7.1 MB of chunk records), too many for one manifest fetched
    before the first frame. A tier (or label tier) of more than 256 chunks keeps
    its chunk records in {e pages} of an {e index file} ([NAME.mapidx], next to
    the manifest, fetched by range like the data file): one page per node of
    level [L] of its tree (256 chunks at fanout 16, [L = 2]), holding the
    records of those chunks and the boxes of the levels below [L] under that
    node. The manifest keeps the tree from level [L] up (the pages' boxes), each
    page's byte range and content hash, and the chunk records of the small
    tiers. A client loads the pages its view meets ({!missing_pages}) before it
    can look for chunks there; chunk numbers are global as before, so they are
    known without the pages.

    {b Content hashes} ({!content_hash}): the hashes of the chunks and pages, 16
    bytes each, are BLAKE2b-128 (manifest versions 6 and 7) or SHA-256/128, the
    first 16 bytes of their SHA-256 (version 8, December 11, 2026). The offline
    store of the browser (web/store_worker.js) checks fetched bytes against
    them.

    A {!Container} with magic ["OSMMAP\000\000"], version 8 (a map of chunk
    format 3, SHA-256/128), 7 (format 3, BLAKE2b-128) or 6 (format 2,
    BLAKE2b-128), and these sections:

    {v
    name         type  elements       contents
    frame        f64   8              as Map_pack
    background   f32   4              as Map_pack
    class_names  u8    bytes          as Map_pack
    layers       i32   8 per layer    cls, kind, pass, z, bucket, flags, dash_w,
                                      gap_w (drawing order; flags, version 10:
                                      bit 0 round dashes, bit 1 an ornament;
                                      dash_w, gap_w, version 11: in 1/256ths
                                      of a width, else 0)
    paints       f32   12 per layer   as Map_pack (with fade_zoom); version 10: slots
                                      10 and 11 dash_px and gap_px (0, 0: solid)
    meta         f64   8              fanout, index length, chunk format (2 or 3), data
                                      length, buckets, layer_step, 0, 0
    data_file    u8    bytes          name of the data file, relative to the manifest
    index_file   u8    bytes          name of the index file ("" without pages)
    tiers        f64   12 per tier    min_zoom, max_zoom, tolerance_m, grid_m,
                                      chunk_first, chunk_count, level_first, level_count
                                      (levels stored), page_level (0: no pages),
                                      page_first, page_count, inline_first (its first
                                      record in chunks; -1 with pages)
    chunks       f64   8 per chunk    offset, length, min_x, min_y, max_x, max_y,
                                      features, points (chunks of the tiers without
                                      pages, in order); version 7: 9 per chunk, then
                                      prefix (the length of the geometry prefix of a
                                      format-3 geometry chunk; the length otherwise)
    chunk_hash   u8    16 per chunk   the hash of the chunk's first [prefix] bytes
                                      (the whole chunk but in the geometry chunks of
                                      versions 7 and 8: their geometry prefix)
    tail_hash    u8    16 per chunk   versions 7 and 8 only: the hash of the chunk's
                                      bytes after its prefix (of [""] for a label chunk)
    pages        f64   4 per page     offset and length in the index file, first chunk,
                                      chunk count
    page_hash    u8    16 per page    the hash of the page's bytes
    label_names  u8    bytes          label class names, each followed by '\n'
    label_styles f32   16 per class   Map_labels.style_floats
    label_tiers  f64   8 per tier     chunk_first, chunk_count (label chunks, in
                                      chunks), level_first, level_count, page_level,
                                      page_first, page_count, inline_first
    levels       i32   2 per level    node_first, node_count (the stored levels of every
                                      tier, bottom-up: from 1, or from the page level
                                      with pages; then those of every label tier)
    nodes        f64   4 per node     min_x, min_y, max_x, max_y
    patterns     f32   8 per pattern  version 13, when a layer has a pattern: layer,
                                      kind, spacing_px, row_px, size_px,
                                      thickness_px, angle, stagger (below)
    offsets      f32   6 per offset   version 13, when a stroke has an offset: layer,
                                      ref_k, px, ref metres, ref min_px, ref max_px
    v}

    A page: a {!Container} with magic ["OSMMPAGE"], version 1 (of a version 6
    manifest) or 2 (versions 7 and 8): [head] (f64 8: 1 for labels else 0, tier,
    first chunk, chunk count, page level, 0, 0, 0), [chunks] and [chunk_hash]
    (its chunks' records, as above; version 2 also [tail_hash]), [nodes] (f64 4
    per node: the levels 1 to [L - 1] of its subtree, bottom-up).

    Version 1 (M6b, M6c) said which fill sections its chunks had (explicit
    indices, coded triangles, rings); version 2 chunks always have coded
    triangles ({!Map_chunk}); version 3 adds the labels (the geometry chunks are
    those of version 2); version 4 (M9, second round) adds the fade of a layer
    ([fade_zoom] in [paints]), one-way arrows (pass 4) and the one-way bit of
    the layering buckets (below), with the same chunk format; version 5 (M10)
    the pages, with the same chunks (a version 4 manifest converts without
    touching the data file: [osmq map-index]); version 6 records the format of
    its geometry chunks ([meta] slot 2: 2, {!Map_chunk}, or 3, {!Map_chunk_v3});
    version 7 (December 8, 2026, the chunks of format 3 in their compact layout)
    the length of each chunk's geometry prefix and the hash of its tail: a
    format-3 map is written as version 7, a format-2 map still as version 6;
    version 8 (December 11, 2026) is version 7 with SHA-256/128 content hashes
    instead of BLAKE2b-128, the same sections: osmq writes format-3 maps as
    version 8, format-2 maps as version 6 (unchanged), and [osmq map-index]
    keeps a map's hash (version 7 stays 7). Version 10 (December 15, 2026) is
    version 9 with dashed strokes ({!Map_pack.dash}: the paint's slots 10 and 11
    and the layer's flags, written 0 and not read before) and with the label
    sets and icons optional (their sections present when the map has them): a
    format-3 map with a dashed layer is written as version 10. Version 11
    (December 15, 2026, later) is version 10 with least lengths of the dashes
    and gaps in widths of their stroke ([Map_pack.dash.dash_w], [gap_w]: the
    layer's slots 6 and 7, in 1/256ths of a width, written 0 and not read
    before): a map with such a dash is written as version 11, and a version 10
    map is read with its dashes in pixels alone ([dash_w = gap_w = 0]). Version
    12 (December 16, 2026) is version 11 with a third value per label set in
    [label_sets], the stored size its chunks were merged for
    ([label_set.set_chunk_bytes]): a map whose label sets were merged is written
    as version 12; the chunk records and the chunks are as in version 11, so a
    version 11 map is read as before (its sets' [set_chunk_bytes] 0). Version 13
    (December 16, 2026) is version 12 with area patterns ({!Map_pack.pattern},
    drawn by {!Pattern}): an optional section [patterns] (f32, 8 per layer with
    a pattern, by increasing layer: the layer's index, kind (1 hatch, 2 dots, 3
    bars, 4 crosses), spacing_px, row_px, size_px, thickness_px, angle, stagger
    (0 or 1)), present when a layer has a pattern: a map with one is written as
    version 13; a map of an older version has no pattern. Version 13 also has
    strokes beside their lines ({!Map_pack.offset}): an optional section
    [offsets] (f32, 6 per stroke with an offset, by increasing layer: the
    layer's index, ref_k, px, then the reference width's metres, min_px and
    max_px), present when a stroke has an offset; a map of an older version has
    none. Format-2 maps have no dashes (their style table is the style's without
    them, so they stay version 6, byte for byte). {!read} reads version 5 as
    version 6 with chunk format 2, and rejects versions 1 to 4 with a message
    saying to rebuild (or convert) the map, a version 6 map of format 3 (its
    chunks have the older layout) with a message saying to rebuild it, and a
    chunk format other than 2 and 3 (version 6) or 3 (versions 7 and 8).

    {b Buckets.} A layer's [bucket] (and a chunk group's) is a layering level in
    bits 0 and 1 (0: ground, 1 and up: bridges and higher layers, drawn
    [level * layer_step] above) and a one-way bit (4: the lines run in their
    direction of travel, and the road may have an arrows layer); see
    [Osm_render.Layering].

    Boxes are frame coordinates (Mercator metres from the frame's origin).
    Offsets and lengths are bytes, stored as [f64] (exact up to 2{^ 53}; an
    OCaml [int] in the browser holds 31 bits). *)

type box = Map_chunk.box

type layer = {
  cls : int;
  bucket : int;
      (** The layering bucket: {!level} (0: ground level, 1 and up: bridges and
          higher layers) and the one-way bit ({!oneway}). *)
  kind : Map_pack.kind;
  pass : Map_pack.pass;
  z : int;  (** The drawing order: layers are sorted by [z]. *)
  paint : Map_pack.paint;
}

type tier = {
  min_zoom : float;
  max_zoom : float;  (** [infinity] for the last tier. *)
  tolerance_m : float;
      (** Simplification tolerance, Mercator metres (0: none). *)
  grid_m : float;
      (** Cell of the grid oversized features are cut on, Mercator metres: its
          width (format 2, cells in degrees, taller than wide away from the
          equator), its side (format 3, square cells on the tier's grid).
          Informational: no reader depends on it. *)
  chunk_first : int;
  chunk_count : int;
}

type page = {
  labels : bool;  (** A page of label chunks. *)
  tier : int;
  first : int;  (** Its chunks: [first .. first + count - 1] of [chunks]. *)
  count : int;
  offset : float;  (** In the index file, a multiple of 64. *)
  length : int;
  hash : string;  (** The hash of its bytes (16 bytes, {!content_hash}). *)
}
(** A page of the index file (see "Pages" above). *)

type chunk = {
  offset : float;  (** In the data file, a multiple of 64. *)
  length : int;
  prefix : int;
      (** The bytes drawing needs, from [offset]: the geometry prefix of a chunk
          of format 3 ({!Map_chunk_v3}), [length] for the other chunks. *)
  box : box;
  features : int;  (** Labels, for a label chunk. *)
  points : int;
  hash : string;
      (** 16 bytes: the hash of the chunk's first [prefix] bytes
          ({!content_hash}). *)
  tail_hash : string;
      (** 16 bytes: the hash of its bytes after [prefix] ([""] hashed when there
          are none). *)
}

type label_tier = { label_first : int; label_count : int }
(** The label chunks of a tier (or of a label set): a range of [chunks], after
    every geometry chunk. *)

type label_set = {
  set_tier : int;  (** The tier it belongs to. *)
  set_min_zoom : float;
      (** The client loads it from this zoom (0: with the tier). *)
  set_chunk_bytes : int;
      (** Version 12: the stored size its chunks were merged for (pieces of
          consecutive rows, cut by size and at jumps, then merged in their order
          into chunks of about that size, at most 1.1 times it:
          [Osm_render.Chunk_build.options.poi_label_bytes]); 0: not merged (a
          map of version 9 to 11). Information only: a client reads the chunks
          the same way. *)
}
(** A label set (version 9): label chunks of a tier besides its own (label tier
    [k] of a tier [k]), loaded with the tier from a zoom: the points of interest
    (and the house numbers, in the set of zoom 16.5, December 15, 2026). *)

type icon = {
  icon_name : string;
  view : box;  (** The view box of its path. *)
  mutable path : string;
      (** SVG path data (filled, nonzero), in the view box's units; [""] until
          {!set_icon_paths}, with an [icons_file]. *)
  icon_px : float;
      (** Its side on the map, CSS pixels (the view box's larger side). *)
  icon_halo_px : float;  (** The halo stroked around it. *)
}

type label_extras = {
  sets : label_set array;  (** Label tiers [Array.length tiers ..], in order. *)
  icons : icon array;
  class_icon : int array;  (** Per label class: its icon, or [-1]. *)
  class_pass : int array;
      (** Per label class: 0, placed in the first pass; 1, in the second, in the
          room the first left ({!Label_place}). The classes of the second pass
          are the points of interest (each with an icon) and, since December 15,
          2026, the house numbers (no icon; maps written before have only
          classes with an icon there, which readers before that date required).
      *)
  icons_file : string;
      (** The file holding the paths of the icons, next to the manifest; [""]:
          they are in the manifest. *)
}
(** Version 9 (December 12, 2026): the points of interest. [no_extras] in
    versions 5 to 8. *)

val no_extras : label_extras
val has_extras : label_extras -> bool

(** The hash of the chunks and pages of a map, 16 bytes. *)
type content_hash =
  | Blake2b_128
      (** BLAKE2b with a 16-byte digest (OCaml's [Digest.BLAKE128]): versions 5
          to 7. *)
  | Sha256_128  (** The first 16 bytes of SHA-256: version 8. *)

type paging = {
  level : int array;
      (** Per tier, the page level of its tree: 0, its chunks are in the
          manifest; [L >= 1], in pages of [fanout{^ L}] chunks, one per node of
          level [L]. Empty: every tier inline. *)
  label_level : int array;  (** The same for the label tiers. *)
  pages : page array;  (** Geometry tiers in order, then label tiers. *)
  loaded : bool array;
      (** Per page: its chunks and nodes are in [chunks] and [nodes]. *)
  index : string;
      (** The index file, relative to the manifest ([""]: no page). *)
  index_length : float;
}

type t = {
  frame : Map_pack.frame;
  background : Map_pack.colour;
  classes : string array;
  layers : layer array;
  buckets : int;  (** Layering buckets: [0 .. buckets - 1]. *)
  layer_step : int;
      (** A layer of bucket [b] is drawn at its style [z] plus [b * layer_step].
      *)
  fanout : int;
  tiers : tier array;
  chunks : chunk array;
      (** Tier by tier, then the label chunks tier by tier. *)
  nodes : box array array array;
      (** [nodes.(tier).(l - 1)]: the boxes of level [l >= 1] of the tier's
          tree; the last level has at most [fanout] boxes (none when the tier
          has at most [fanout] chunks). *)
  label_classes : Map_labels.style array;
  label_tiers : label_tier array;  (** One per tier. *)
  label_nodes : box array array array;
      (** The trees of the label chunks, as [nodes]. *)
  data : string;
  data_length : float;
  data_parts : float array;
      (** Version 15: strictly increasing cut points [B_1, B_2, ...] splitting
          [data] at chunk boundaries into [NAME.chunks], [NAME.001.chunks], ...;
          empty when unsplit. *)
  chunk_format : int;
      (** Of the geometry chunks: 2 ({!Map_chunk}) or 3 ({!Map_chunk_v3}). *)
  content_hash : content_hash;  (** [Sha256_128] only with chunk format 3. *)
  paging : paging;
      (** The pages. Until a page is loaded ({!load_page}), its chunks are
          placeholders (length 0, empty box, no hash) and its tree's nodes below
          the page level are empty boxes, so {!search} skips them;
          {!missing_pages} names the pages a query needs. *)
  extras : label_extras;
      (** Version 9: label sets and icons; [no_extras] before. *)
}

val magic : string

val version : int
(** The latest: 16. *)

val version_of :
  ?extras:bool ->
  ?dashes:bool ->
  ?dash_widths:bool ->
  ?merged_sets:bool ->
  ?patterns:bool ->
  ?offsets:bool ->
  ?label_ext:bool ->
  ?data_parts:bool ->
  ?icons_file:bool ->
  chunk_format:int ->
  content_hash:content_hash ->
  unit ->
  int
(** The version a map is written as: 6 (format 2), 7 (format 3, BLAKE2b-128), 8
    (format 3, SHA-256/128), with label sets or icons ([extras]) 9 (format 3,
    SHA-256/128), with a dashed layer ([dashes]) 10 (format 3, SHA-256/128), and
    with a dash with lengths in widths ([dash_widths]) 11 (format 3,
    SHA-256/128), with label sets merged up to a stored size ([merged_sets]: a
    set's [set_chunk_bytes] not 0) 12 (format 3, SHA-256/128), with an area
    pattern ([patterns]) or a stroke beside its line ([offsets]) 13 (format 3,
    SHA-256/128), with extended label styles ([label_ext]) 14 (format 3,
    SHA-256/128), with multi-part data cut points ([data_parts]) 15 (format 3,
    SHA-256/128), with the icons in another file ([icons_file]) 16 (format 3,
    SHA-256/128).
    @raise Invalid_argument
      for format 2 with SHA-256/128, or extras, dashes, patterns, offsets,
      extended label styles or data parts otherwise. *)

val has_data_parts : t -> bool
(** The data file is split into multiple parts (written as version 15). *)

val has_icons_file : t -> bool
(** The paths of the icons are in another file (written as version 16). *)

val icon_paths : label_extras -> string
(** The contents of that file: the paths, each followed by a newline. *)

val scale_icons : float -> t -> t
(** The icons at this size, relative to that of the map. *)

val set_icon_paths : t -> string -> unit
(** Fills in the paths of the icons from that file.
    @raise Container.Format_error when it is not for these icons. *)

val has_dashes : t -> bool
(** A layer has a dash. *)

val has_patterns : t -> bool
(** A layer has an area pattern (written as version 13). *)

val has_offsets : t -> bool
(** A stroke has an offset (written as version 13). *)

val has_label_ext : t -> bool
(** A label class uses manifest v14 extended typography (written as version 14).
*)

val has_merged_sets : label_extras -> bool
(** A label set has a [set_chunk_bytes] (written as version 12). *)

val has_dash_widths : t -> bool
(** A layer has a dash with a least length in widths ([dash_w] or [gap_w] not
    0). *)

val empty_hash : content_hash -> string
(** The hash of [""]: the tail hash of a chunk without tail. *)

val content_hash_name : content_hash -> string
(** ["BLAKE2b-128"], ["SHA-256/128"]. *)

val chunk_formats : int list
(** The geometry chunk formats this code reads: 2 and 3. *)

val page_magic : string

val page_version : int
(** The latest: 2 (version 1 in a version 6 manifest). *)

val unpaged : paging
(** No page: every tier's chunks in the manifest (what {!paginate} starts from).
*)

val page_level : t -> int -> int
val label_page_level : t -> int -> int

val level : int -> int
(** The layering level of a bucket ([bucket land 3]). *)

val oneway : int -> bool
(** The one-way bit of a bucket ([bucket land 4]). *)

val levels : fanout:int -> box array -> box array array
(** The levels above some leaf boxes: level 1 bounds groups of [fanout] leaves,
    and so on until a level of at most [fanout] boxes. *)

val to_bytes : t -> bytes
(** The manifest file: the chunks of the tiers without pages, the pages' table
    and the levels from the page level up.
    @raise Invalid_argument for dash widths that are not finite. *)

val paginate :
  ?page_chunks:int ->
  ?mapi:(int -> (int -> string * string) -> (string * string) array) ->
  digest:(content_hash -> string -> string) ->
  t ->
  index:string ->
  t * string
(** [paginate ~digest t ~index] cuts every tier (and label tier) of more than
    [page_chunks] chunks (default 256; rounded up to a power of the fanout) into
    pages: the manifest to write ({!to_bytes}, every page marked loaded) and the
    bytes of the index file (named [index], next to the manifest; no index file,
    [""], when no tier has pages). [t] has every chunk. The pages are hashed
    with [digest t.content_hash] (the build's implementation is
    [Osm_render.Map_digest.digest]: this library has no SHA-256). *)

val page_bytes : t -> int -> bytes
(** A page's bytes (its chunks must be known). *)

val load_page : t -> int -> Container.source -> unit
(** Reads a page (the bytes at its range of the index file) and fills its chunks
    and nodes in [t]: checks its head against the manifest, its chunks (aligned,
    in order, within the data file, not overlapping the chunks before) and its
    tree (its levels recomputed from its chunks' boxes, their top equal to its
    box in the manifest). Does not check its hash ({!page_hash_ok}).
    @raise Container.Format_error *)

val page_hash_ok :
  digest:(content_hash -> string -> string) -> t -> page -> string -> bool
(** The bytes hash to the page's hash (with [digest t.content_hash]). *)

val load_index :
  digest:(content_hash -> string -> string) -> t -> Container.source -> unit
(** Loads every page not loaded from the whole index file, hashes checked
    ({!page_hash_ok}). *)

val complete : t -> bool
(** Every page is loaded. *)

val read : Container.source -> t
(** Reads and {!check}s a manifest (no page loaded).
    @raise Container.Format_error, also on a manifest of an older format version
*)

val read_version4 : Container.source -> t
(** Reads a manifest of version 4 (every chunk in it): the same map without
    pages. *)

val check : t -> unit
(** Section sizes, layers sorted by [z] with valid classes and buckets, tiers
    contiguous and covering the chunks in order, chunks in increasing
    non-overlapping 64-aligned ranges within [data_length], hashes of 16 bytes,
    a geometry prefix shorter than the chunk (format 3's geometry chunks) or the
    chunk, node levels of the sizes {!levels} gives (their boxes are not
    recomputed: see {!check_tree}), SHA-256/128 hashes only with chunk format 3,
    dashes only on the strokes (outline, casing, inline) of a map of format 3
    with SHA-256/128 hashes, finite, [gap_px > 0], [dash_px >= 0] ([> 0] unless
    round), a period of at most 1024 pixels, [dash_w] and [gap_w] between 0 and
    64 widths; patterns only on the fills of such a map, finite, a spacing
    between 2 and 256 pixels (and a row, for grids), a size above 0 and at most
    the spacing, a thickness between 0 and 256 (above 0 for bars and crosses),
    an angle between -360 and 360 degrees; offsets only on the strokes of such a
    map, finite, [ref_k] between -4 and 4, [px] between -64 and 64 pixels, a
    reference width of 0 to 1000 metres, [0 <= min_px <= max_px <= 256].
    @raise Container.Format_error otherwise. *)

val check_tree : t -> unit
(** Every node box is the union of its children's boxes.
    @raise Container.Format_error *)

(** {1 Selection} *)

val search : t -> tier:int -> box -> int list
(** The chunks of a tier whose box intersects the query box (indices into
    [chunks]), increasing: a walk of the tree from its top level. *)

val brute_force : t -> tier:int -> box -> int list
(** Same, by scanning the tier's chunks (the oracle of {!search}). *)

val search_labels : t -> tier:int -> box -> int list
(** The label chunks of a label tier (a tier's own, or a label set: [tier] is
    the label tier's index) whose box intersects the query box (indices into
    [chunks]), increasing. *)

val brute_force_labels : t -> tier:int -> box -> int list

val pages_in : t -> labels:bool -> tier:int -> box -> int list
(** The pages of a tier (geometry or labels) whose box meets the query box. []
    for a tier without pages. *)

val missing_pages : t -> labels:bool -> tier:int -> box -> int list
(** Those of {!pages_in} not loaded. *)

val page_of_chunk : t -> int -> int option
val is_label_chunk : t -> int -> bool

val tier_of_chunk : t -> int -> int
(** The tier of a geometry or label chunk (of a label set: the set's tier). *)

val label_tier_of_chunk : t -> int -> int
(** The label tier of a label chunk: [k < Array.length tiers] for tier [k]'s
    own, else a label set.
    @raise Invalid_argument for a geometry chunk. *)

val label_tier_tier : t -> int -> int
(** The tier of a label tier. *)

val label_tier_min_zoom : t -> int -> float
(** The zoom a label tier is loaded from: 0 for a tier's own, the set's
    otherwise. *)

val label_tiers_of : t -> tier:int -> int list
(** The label tiers of a tier: its own, then its label sets. *)

val class_icon : t -> int -> int
(** The icon of a label class, [-1]: none (versions before 9 too). *)

val class_pass : t -> int -> int
(** The pass of a label class: 0 or 1. *)

val icons_of_classes : t -> int array option
(** [class_icon] of the extras, for {!Map_labels.check}; [None] before version
    9. *)

val check_path : string -> string -> unit
(** [check_path name d]: SVG path data as {!check} accepts it for an icon (the
    commands of SVG paths, a whole number of argument groups each, finite
    numbers, arc flags of one digit, a move first, at most 16 kB).
    @raise Container.Format_error *)

val check_labels : t -> int -> Map_labels.t -> unit
(** [check_labels t i l]: the label chunk [i] read as [l] is as the manifest
    says: {!Map_labels.check} with its classes and icons, its tier that of its
    label tier, its labels of the first pass in a tier's own label chunks, of
    the second (points of interest) in a label set's.
    @raise Container.Format_error *)
