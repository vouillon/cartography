(** A chunked map (M6b): the manifest and the data file of an extract
    ({!Map_format.Map_manifest}, {!Map_format.Map_chunk}).

    First, the lines that meet end to end are joined ({!Line_merge}, unless
    [join_lines] is off): with one-way keys for the tiers that draw arrows (the
    last), without for the others ({!Tiers.directed}).

    For each tier ({!Tiers}): the tier table is built, then read in its order
    (Hilbert key, then OSM type, id and piece), with the triangles of the filled
    areas computed by an engine row function ({!Build.triangles}, the same as
    the M6a pack); features are projected to the frame (Mercator metres from the
    origin of {!Build.frame_of_extent}, which the manifest gives: a client
    places routing packs built for another origin by the difference) and cut
    into chunks of about the target size (at most 65,535 points, beyond which
    indices would not fit in 16 bits; a single larger feature gets a chunk of
    its own, with 32-bit indices), estimated from their points and triangles;
    where, see {!build}. The triangles are coded ({!Map_format.Tri_codec}); each
    feature is decoded again right after it is coded and compared with the
    triangulation (a mismatch would keep it as explicit indices, counted as
    [Round_trip] in [explicit_features]). A chunk is therefore a contiguous run
    of the tier's features, and a leaf of the tier's tree in the manifest. Each
    chunk is written at the next multiple of 64 bytes of the data file; its hash
    is BLAKE2b-128 of its bytes.

    Then the labels ({!Labels}, unless [labels] is off): their sources once
    ([render/labels]), then per tier the table [render/labels<k>], read in its
    order (Hilbert key of the label, OSM type, id, piece) and cut into label
    chunks ({!Map_format.Map_labels}) of about [label_bytes], written after
    every geometry chunk; the manifest gives each tier its label chunks and
    their tree (a label chunk's box there is its points' box grown by the reach
    of its texts, {!Labels.reach}), and the label classes ({!Label_style}).

    {b Format v3} ([format_v3]): the tiers are built on the grid of each tier's
    quantum (10, 10, 1 and 0.1 m; {!Tiers.build} [~grid]): the triangulation
    runs on the grid points, triangles of zero area are dropped ({!fill_stats}),
    and each chunk is encoded in format v3 directly ({!Map_format.Map_chunk_v3})
    from the grid integers, its origin the middle of their bounds and its box
    theirs. The layout of each group comes from the classes and the features'
    [closed] flags: a class with a stroke whose features in the chunk are all
    rings, [Closed]; a fill alone, [Raw] (one part per feature, its rings one
    run); else [Open], an outline's ring then storing its closing vertex. The
    GPU points unpacked are those of format 2's layout ({!point_layout}), and
    the chunks' sizes are estimated alike. The label chunks are of format 2
    ({!Map_format.Map_labels}: points on the tier's grid, compact, deflated),
    cut as the geometry chunks are, for sizes in format 1's bytes (at jumps too:
    {!jump}, the margin in Mercator metres, the boxes those of the manifest: the
    labels' points grown by their reach); a map of format 2 keeps label chunks
    of format 1, filled up to the size, as before.

    The output depends only on the database's tables and the options: the same
    input gives byte-identical files. Two builds of a map from OSM data some
    weeks apart have many chunks in common, byte for byte (format v3), which the
    client does not fetch again: their coordinates are from the same origin
    ({!options.origin}), and the chunks are cut where the rows' ids say
    ({!Content_cuts}), not where the rows before them end. [osmq map-diff] tells
    how many. *)

open Engine

type options = {
  target_bytes : int;
      (** Chunk size to aim for (default 128 KB; format v3: from 0.75 to 1.2 of
          it, {!Content_cuts}). *)
  fanout : int;  (** Of the chunk tree (default 16). *)
  tiers : Tiers.tier array;  (** Default {!Tiers.defaults}. *)
  join_lines : bool;
      (** Join the lines that meet end to end ({!Line_merge}) before the tiers
          (default [true]): the table [render/lines]. *)
  labels : bool;
      (** Labels (default [true]); without, every tier has no label chunk. *)
  label_bytes : int;  (** Label chunk size to aim for (default 32 kB). *)
  format_v3 : bool;  (** Emit geometry chunks in format v3 (default [false]). *)
  check_fills : bool;
      (** The coverage oracle on every fill's triangles ({!fill_stats}; default
          [false]: it costs about 2% of a build, Luxembourg;
          [osmq render-chunks] turns it on with [--format-v3]). Without it,
          [fills] counts only the features filled and the fallback's rows, and
          format v3 still drops the zero-area triangles. *)
  pois : bool;
      (** Points of interest ({!Pois}, {!Poi_style}; default [false]; format v3
          only): two label sets of the last tier, a manifest of version 9. The
          house numbers then go to the second set (placed after the points of
          interest), out of the last tier's own label chunks. *)
  poi_label_bytes : int;
      (** The stored size of the label sets' chunks (default 8 kB; December 16,
          2026). Their rows are first cut into pieces of about as many of format
          1's bytes (as [label_bytes]) and at jumps, then consecutive pieces are
          merged into chunks, cut between two pieces as the pieces are between
          two rows ({!Content_cuts}, the size of a piece its stored length, its
          hash its first row's), for chunks of about {!merge_target} and at most
          {!merged_max} bytes ({!label_cut}); the manifest gives
          [poi_label_bytes] per set ([Map_manifest.label_set.set_chunk_bytes],
          version 12). Before, the pieces were the chunks: 8 kB of format 1's
          bytes, about 2 kB stored for points of interest and 1.2 kB with house
          numbers. *)
  drop_intermediate : bool;
      (** Drop intermediate [render/*] tables as soon as their last consumer
          finishes (default [false]). *)
  origin : (float * float) option;
      (** The frame's origin, Mercator metres (default [None]: the centre of the
          extent rounded to 100 km, {!Build.frame_of_extent}). *)
  part_bytes : int option;
      (** Optional maximum byte size per data part file (default [None]: one
          monolithic [.chunks] file). When [Some limit], chunks are written
          directly into part files ([NAME.chunks], [NAME.001.chunks], ...) at
          chunk boundaries identical to {!Map_format.Parts.plan_cuts}, recording
          the cut points in [Map_manifest.data_parts] without a post-build copy.
      *)
}

val default_options : options

type fill_stats = {
  filled : int array;  (** Per class: features with a fill, triangulated. *)
  zero_area : int array;
      (** Triangles of zero area (exactly, on the coordinates triangulated):
          dropped in format v3, kept in format 2. *)
  uncovered : int array;
      (** Features whose triangles do not cover their polygons exactly: a
          triangle wound clockwise, or the triangles' area other than the
          polygons' (outer rings minus holes); earcut covers a simple polygon
          with its holes inside exactly. *)
  area2 : int array;
      (** Twice the polygons' area, in the units triangulated (format 2: 1e-7
          degree; v3: grid units). *)
  area2_error : int array;
      (** Twice the sum over features of |triangles' area - polygons' area|. *)
  fallback : int array;
      (** Format v3: rows triangulated with the fallback for polygons that
          snapping made invalid ({!Tiers.snap_full}, the tier table's
          [fallback_triangles]). *)
  fallback_uncovered : int array;
      (** Of those, the rows not covered exactly. *)
  overdrawn : int array;
      (** Features whose triangles' areas, each counted positive, add up to more
          than twice their polygons' area: drawn far beyond them (earcut over
          crossing rings, say). A safety net: counted, not changed. *)
}

type tier_stats = {
  tier : Tiers.stats;
  chunks : int;
  jump_cuts : int;
      (** Chunks cut before a row that would have grown their box too much,
          short of the target size (see {!build}). *)
  bytes : int;  (** Sum of the chunks' lengths. *)
  chunk_sizes : int array;  (** Sorted. *)
  features : int;
  points : int;  (** Including closing and break points. *)
  triangles : int;
  point_bytes : int;
  feature_bytes : int;
  coded_bytes : int;  (** Sections [tri_topology] and [tri_bits]. *)
  coded_features : int;  (** Features with triangles, coded. *)
  explicit_features : (Map_format.Tri_codec.failure * int) list;
      (** Features with triangles the codec left as explicit indices, by reason.
      *)
  tier_seconds : float;
      (** CPU of the tier table (classification, simplification, sort). *)
  chunk_seconds : float;
      (** CPU of the chunks, triangulation included, all domains. *)
  chunk_wall_seconds : float;
      (** Wall-clock time of the chunks: scan, triangulation, encoding and
          writing. *)
  triangulation_seconds : float;
      (** Wall-clock time of the triangulation calls, summed over the domains
          running them. *)
  oracle_seconds : float;
      (** Time in the coverage oracle (or, without it, the zero-area drop),
          summed over the domains. *)
  fills : fill_stats;
      (** With format v3, the tier table's snapping counts are in [tier.snap].
      *)
}

type label_cut = {
  pieces : int;  (** The pieces merged into the chunk (1: one alone). *)
  piece_bytes : int;  (** The sum of their stored lengths. *)
  next_piece_bytes : int;
      (** The stored length of the piece after the chunk (0 at the end of the
          set, or after a chunk written alone, [fallback]). *)
  barrier : bool;  (** That piece's first row is a jump away ({!jump}). *)
  fallback : bool;
      (** A piece written alone because the chunk merged from it and its
          neighbours was longer than {!merged_max}. *)
}
(** Why a label set's chunk ends where it does: the piece after it was a jump
    away ([barrier]), or the set ended ([next_piece_bytes = 0]), or it is where
    {!Content_cuts} cuts: the chunk holds enough, or that piece did not fit. *)

val merge_target : int -> int
(** The size a label set's chunks are cut around, for a [poi_label_bytes]: 11/12
    of it (as large on average as when they were filled up to it). *)

val merged_max : int -> int
(** The most that the pieces merged into one chunk hold, stored: 1.1 times
    [poi_label_bytes]. *)

type label_stats = {
  labels : int;  (** Labels (pieces) of the tier. *)
  label_points : int;
  label_chunks : int;
  label_chunk_bytes : int;
  text_bytes : int;
  label_jump_cuts : int;
      (** Format v3: pieces cut at a jump ({!jump}); the label chunks of a tier
          are its pieces. *)
  label_target : int;
      (** Label sets: the stored size the chunks are for ([poi_label_bytes]); 0
          for a tier's own label chunks (not merged). *)
  label_pieces : int;  (** The pieces cut (before merging). *)
  label_merge_jumps : int;  (** Merges stopped by a jump. *)
  label_fallbacks : int;  (** Chunks written alone ({!label_cut.fallback}). *)
  label_cuts : label_cut array;
      (** Label sets: per chunk, in order (empty for a tier's own). *)
}

type stats = {
  lines : Line_merge.stats option;
      (** With [join_lines]: the tiers with arrows' lines ({!Tiers.directed}).
      *)
  coarse_lines : Line_merge.stats option;
      (** The other tiers': joined without one-way keys. *)
  line_seconds : float;  (** CPU of joining the lines. *)
  line_memory : Memory.usage;
      (** {!Engine.Memory.peak} of joining the lines (meaningful when the caller
          called {!Engine.Memory.track}); the peak is reset after it, so that a
          peak taken after [build] is that of the tiers and chunks. *)
  tiers : tier_stats array;
  label_sources : Labels.stats option;  (** With [labels]. *)
  label_seconds : float;
      (** CPU of the labels: sources, tier tables and chunks. *)
  label_tiers : label_stats array;
      (** Per label tier: the tiers', then the label sets'. *)
  poi_sources : Pois.stats option;  (** With [pois]. *)
}

val build :
  ?options:options ->
  ?keep_caches:bool ->
  Db.t ->
  Build.tables ->
  manifest:string ->
  data:string ->
  Map_format.Map_manifest.t * stats
(** Writes the data file, the manifest (whose [data] is the data file's base
    name, so both go to the same directory) and its index file
    ({!write_manifest}), and the tier tables [render/tier<k>] (and with
    [join_lines], [render/lines] and [render/line_chains], and their
    [_undirected] versions; with [labels], the tables of {!Labels}) to the
    database.

    The chunks of a tier are runs of its table's rows, in the table's order (by
    key, {!Tiers.Feature.hilbert}: a Hilbert curve in Web Mercator). In format
    v3, {!Content_cuts} says where they are cut: among the rows before which the
    run holds from 0.75 to 1.2 of [target_bytes] (an estimate of its bytes, its
    triangles counted from its vertices and rings) and at most
    {!Map_format.Map_chunk.max_u16_points} points, before the one of least hash
    of OSM type, id and piece. In format 2 a run is cut when the next row would
    take it over [target_bytes] or that number of points. In both, it is also
    cut, short of these, before a row that would grow the run's box too much (a
    jump of the curve over a region without data): when the run's box, grown to
    the row's nearest point and then by a square of 2048 pixels at the tier's
    detail zoom, would be more than twice as large in area as without it
    ({!jump}).

    Format v3's rows are encoded in parallel by segments, runs of rows of at
    most four times [target_bytes] vertices (65,536 for small targets; a row
    counts for four more) that end a chunk; they are cut by the same rule, on
    their vertices. All these cuts depend on the rows alone, in order: not on
    the number of domains nor on the memory budget. *)

val jump :
  margin:float ->
  float * float * float * float ->
  float * float * float * float ->
  bool
(** [jump ~margin b r]: whether a chunk of box [b] (min x, min y, max x, max y)
    is cut before a row of box [r] (see {!build}): the box grown to [r]'s
    nearest point and by [margin] would be more than twice as large in area as
    [b] grown by [margin]. *)

val jump_margin : format_v3:bool -> index:int -> Tiers.tier -> float
(** The margin of {!jump} for tier [index], in the units of the rows'
    coordinates (format 2: Mercator metres; format 3: grid units of
    {!v3_quantum}). *)

val v3_quantum : int -> float
(** The quantum of a tier in format v3, Mercator metres: 10, 10, 1, 1, then 0.1.
*)

val point_layout : cls:int -> closed:bool -> int array -> int
(** [point_layout ~cls ~closed parts]: the number of points a feature takes in a
    chunk: rings of a class with a stroke and polylines are followed by a break
    point, rings are closed again when the class has a stroke. *)

val write_manifest :
  Map_format.Map_manifest.t -> manifest:string -> Map_format.Map_manifest.t
(** Writes a map's manifest ([manifest]) and its index file of pages (the same
    name with the extension [.mapidx], next to it;
    {!Map_format.Map_manifest.paginate}) from a manifest holding every chunk:
    the manifest written, every page loaded. No index file when no tier has
    pages (one left by an earlier build is removed). *)
