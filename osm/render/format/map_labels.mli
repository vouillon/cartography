(** Labels of a chunked map (M9): the names to draw, stored apart from the
    geometry in {e label chunks} of the data file of a map ({!Map_manifest}: per
    tier, their own range of chunks and their own tree), fetched by HTTP range
    like geometry chunks.

    Why apart: the geometry chunks are unchanged by labels (their bytes, boxes
    and the Rust decoder), a label chunk's box can bound whole label paths
    without stretching the boxes of the geometry chunks, and the client places
    labels only once the label chunks of a view are all in (small, fetched
    before the geometry of the tier).

    {b Classes and styles.} A label has a class, an index into the manifest's
    label classes ({!style}): what it is (a city, a primary road, a lake), how
    it is drawn (size, weight, colours, halo) and placed (at a point, or along a
    line). The client has no style of its own.

    {b A label} is a text (UTF-8, OSM [name], or [ref] for motorways and trunks
    without a name), an anchor or a path, a priority (higher first: the client
    places labels greedily in decreasing priority, then increasing id), and the
    zooms it is drawn at ([\[min_zoom, max_zoom)]). Its id is the OSM element it
    comes from: a place node, an area, or the smallest way of a chain of named
    ways ([osm_type] says which), and [piece] numbers the pieces of a long path
    (from 0). Each label is stored once per tier, in one chunk.

    A {!Container} with magic ["OSMLABEL"], version 1, and these sections:

    {v
    name      type  elements      contents
    chunk     f64   8             tier, origin_x, origin_y, min_x, min_y, max_x, max_y, 0
    labels    i32   8 per label   cls, priority, min_zoom * 100, max_zoom * 100 (10000:
                                  none), text_first, text_length, point_first,
                                  point_count
    label_id  f64   2 per label   OSM id, piece * 4 + osm type (0 node, 1 way,
                                  2 relation)
    points    f32   2 per point   x, y relative to the origin (frame coordinates)
    text      u8    bytes         the texts, UTF-8, one after the other
    v}

    A point label has one point (its anchor: a place node, or a point inside an
    area, the pole of inaccessibility); a line label has its path (at least two
    points), simplified for its tier. The box bounds every point of every label.
*)

type float32s = Container.float32s

(** {1 Styles} *)

type placement = Point | Line

type shield = {
  fill : Map_pack.colour;
  border : Map_pack.colour;
  border_px : float;  (** Border stroke width, CSS pixels (0: none). *)
  pad_x : float;  (** Horizontal inner padding around text, CSS pixels. *)
  pad_y : float;  (** Vertical inner padding around text, CSS pixels. *)
  radius_px : float;  (** Pill corner radius, CSS pixels. *)
}

type style = {
  name : string;  (** E.g. ["city"], ["road_primary"]. *)
  placement : placement;
  size_px : float;  (** Font size, CSS pixels. *)
  bold : bool;
  italic : bool;
  colour : Map_pack.colour;
  halo : Map_pack.colour;
  halo_px : float;  (** Halo width around the glyphs, CSS pixels. *)
  repeat_px : float;
      (** Line labels: the spacing of repeated labels along a path, and the
          least distance between two placed labels of the same text and class
          (point labels too, CSS pixels). *)
  max_angle : float;
      (** Line labels: the largest turn of the path under the text, degrees
          (summed over a window of the text's height). *)
  padding_px : float;  (** Around the text's box for collisions. *)
  uppercase : bool;
      (** Render label text in uppercase (e.g. country, state, ocean). *)
  tracking_px : float;
      (** Extra letter spacing between characters, CSS pixels (0: none). *)
  wrap_chars : int;
      (** Multi-line wrapping target in code points (0: no manifest wrap). *)
  offset_px : float;
      (** Line labels: perpendicular normal offset from the path, CSS pixels (0:
          on the line; positive: above the left-to-right reading direction). *)
  shield : shield option;
      (** Optional coloured pill/badge behind text (e.g. road [ref] shields). *)
}

val has_ext : style -> bool
(** [true] when [s] uses any manifest v14 extended typography field. *)

val scale_text : float -> style -> style
(** The style with its text (and shield) so many times larger. *)

val plain_style : style -> style
(** Strips manifest v14 extended typography fields (for format-2 manifests). *)

(** {1 Chunks} *)

type label = {
  cls : int;
  priority : int;
  min_zoom : float;
  max_zoom : float;  (** [infinity]: none. *)
  text : string;
      (** UTF-8, valid, not empty; empty in format 2 for a label of a class with
          an icon (a point of interest drawn as an icon alone, manifest version
          9). *)
  osm_type : int;  (** 0 node, 1 way, 2 relation. *)
  id : float;  (** The OSM id. *)
  piece : int;
  point_first : int;
  point_count : int;
}

type t = {
  tier : int;
  origin_x : float;
  origin_y : float;
  box : Map_chunk.box;  (** Of the points, frame coordinates. *)
  labels : label array;
  points : float32s;
}

val magic : string
val version : int

val to_bytes_with :
  blit:(bytes -> int -> Container.payload -> unit) -> t -> bytes

val to_bytes : t -> bytes

val read : Container.source -> t
(** Reads and {!check}s a label chunk.
    @raise Container.Format_error *)

val check : ?classes:int -> ?icons:int array -> t -> unit
(** Section sizes, every label's points within [points] (one for a point label,
    at least one), its text within [text], valid UTF-8 and not empty (but for a
    class with an icon in [icons], the icon of each class or [-1]:
    {!Map_manifest}'s [class_icon]); coordinates finite; zooms in order;
    [osm_type] and [piece] in range; with [classes], classes below it.
    @raise Container.Format_error otherwise. *)

(** {1 Format 2}

    The label chunks of maps of chunk format 3
    ([osmq render-chunks --format-v3]): the same labels, their points on the
    grid of the tier's quantum, the fields packed, the whole deflated ("Map
    Chunk Format v3", §6). As stored in the data file:

    {v
    offset  size     field
    0       8        magic "OSMLABEL"
    8       4        version: u32 = 2
    12      varint   R: uleb128, the length of the body once inflated
    ...     the rest a raw deflate stream (RFC 1951, no header), inflating to the R
                     bytes of the body exactly, nothing after it
    v}

    The manifest's record of the chunk is unchanged: its [length] (and [prefix])
    the stored bytes, its hash theirs. [R] is at most 1032 times the deflate
    stream's length (deflate's largest ratio): a reader refuses more before it
    inflates, and stops inflating at [R] bytes.

    The body (unsigned LEB128 varints; [N] labels, [P] points, [P] the sum of
    the point counts):

    {v
    tier         u8
    quantum      f64        the grid's step, Mercator metres (Chunk_build.v3_quantum)
    origin       2 varints  zigzag x, y on the grid (frame coordinates / quantum)
    N            varint
    cls          N bytes
    priority     N varints
    min_zoom     N varints  zoom * 100
    max_zoom     N varints  zoom * 100, 10000: none
    text_length  N varints  at least 1 (0: an icon alone, for a class with an icon,
                            manifest version 9, December 12, 2026)
    point_count  N varints  at least 1
    type_piece   N varints  piece * 4 + OSM type (0 node, 1 way, 2 relation)
    id           N varints  the OSM id, below 2^53
    anchors      varint length, then a Rice32 stream of 2 N values: per label, the
                 zigzag x and y deltas of its first point from the first point of the
                 label before (of the first label: from the origin)
    deltas       varint length, then a Rice32 stream of 2 (P - N) values: the zigzag
                 deltas of every other point from the point before it
    text         the texts, one after the other, to the end of the body
    v}

    The origin is the middle of the points' box on the grid
    ([(min + max) asr 1]). Read, a chunk is a {!t} as format 1's: [origin_x] the
    origin times the quantum, the points [(x - origin) * quantum] in [float32],
    the box that of the points as read; a label's [point_first] the sum of the
    counts before it. Grid coordinates are at most [2^28] in magnitude. *)

val version_2 : int

val zigzag : int -> int
(** [2 v] for [v >= 0], [-2 v - 1] below. *)

val stored_version : Container.source -> int
(** The version of a label chunk (its magic checked).
    @raise Container.Format_error *)

val body_v2_with :
  ?icons:int array ->
  encode_rice_zigzag:(int array -> string) ->
  tier:int ->
  quantum:float ->
  label array ->
  xs:int array ->
  ys:int array ->
  string
(** Like {!body_v2}, using [encode_rice_zigzag] for the anchor and delta Rice
    streams (e.g. a SIMD encoder matching {!Rice32.encode_zigzag}). *)

val body_v2_sub :
  ?icons:int array ->
  encode_rice_zigzag:(int array -> int -> string) ->
  tier:int ->
  quantum:float ->
  label array ->
  point_firsts:int array ->
  point_counts:int array ->
  nl:int ->
  xs:int array ->
  ys:int array ->
  np:int ->
  anchors:int array ->
  deltas:int array ->
  string
(** Like {!body_v2_with}, encoding prefix slices of caller-owned reusable arrays
    with separate [point_firsts] / [point_counts] arrays to avoid copying
    {!label} records or allocating per-chunk coordinate scratch. *)

val body_v2 :
  ?icons:int array ->
  tier:int ->
  quantum:float ->
  label array ->
  xs:int array ->
  ys:int array ->
  string
(** The body of a chunk of format 2: the labels (their texts, fields and point
    counts; [point_first] must follow from the counts) and their points on the
    grid ([xs], [ys]).
    @raise Invalid_argument
      on values the format cannot hold (an empty text but for a class with an
      icon in [icons], as {!check}). *)

val stored_v2 : body:string -> deflated:string -> string
(** The chunk as stored, given its body and the body deflated (raw, no header).
*)

val deflated_v2 : Container.source -> int * int
(** [(r, pos)]: the length of the body and where its deflate stream starts, to
    the chunk's end; checks the magic, version 2, and
    [r <= 1032 * (length - pos)].
    @raise Container.Format_error *)

val read_body_v2 : ?icons:int array -> string -> t
(** Reads (inflated) and {!check}s a body: every count against the bytes left
    before it is used, the varints and Rice streams strictly (no trailing
    bytes), the texts ending with the body.
    @raise Container.Format_error *)

val read_v2 :
  ?icons:int array ->
  inflate:(length:int -> string -> string) ->
  Container.source ->
  t
(** {!deflated_v2}, [inflate] (exactly [length] bytes from the deflate stream,
    else {!Container.Format_error}), {!read_body_v2}. *)

val read_any :
  ?icons:int array ->
  ?inflate:(length:int -> string -> string) ->
  Container.source ->
  t
(** A label chunk of version 1 ({!read}, no empty text) or 2 ({!read_v2}, which
    needs [inflate]; [icons] as {!check}). *)

val compare_label : label -> label -> int
(** The placement order: decreasing [priority], then increasing [osm_type],
    [id], [piece] (a total order on the labels of a tier, whose ids and pieces
    are unique). *)

(** {1 Styles in the manifest} *)

val style_floats : style -> float array
(** 16 floats, as in the manifest's [label_styles] section: size, bold, italic,
    placement, halo_px, repeat_px, max_angle, padding_px, colour (4), halo (4).
*)

val style_of_floats : name:string -> (int -> float) -> style
(** The inverse; [(int -> float)] gives the 16 floats.
    @raise Container.Format_error
      on invalid values (negative or non-finite sizes). *)
