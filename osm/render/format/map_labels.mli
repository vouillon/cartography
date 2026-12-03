(** Labels of a chunked map (M9): the names to draw, stored apart from the geometry in
    {e label chunks} of the data file of a map ({!Map_manifest}: per tier, their own
    range of chunks and their own tree), fetched by HTTP range like geometry chunks.

    Why apart: the geometry chunks are unchanged by labels (their bytes, boxes and the
    Rust decoder), a label chunk's box can bound whole label paths without stretching
    the boxes of the geometry chunks, and the client places labels only once the label
    chunks of a view are all in (small, fetched before the geometry of the tier).

    {b Classes and styles.} A label has a class, an index into the manifest's label
    classes ({!style}): what it is (a city, a primary road, a lake), how it is drawn
    (size, weight, colours, halo) and placed (at a point, or along a line). The client has
    no style of its own.

    {b A label} is a text (UTF-8, OSM [name], or [ref] for motorways and trunks without
    a name), an anchor or a path, a priority (higher first: the client places labels
    greedily in decreasing priority, then increasing id), and the zooms it is drawn at
    ([\[min_zoom, max_zoom)]). Its id is the OSM element it comes from: a place node, an
    area, or the smallest way of a chain of named ways ([osm_type] says which), and
    [piece] numbers the pieces of a long path (from 0). Each label is stored once per
    tier, in one chunk.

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

    A point label has one point (its anchor: a place node, or a point inside an area, the
    pole of inaccessibility); a line label has its path (at least two points), simplified
    for its tier. The box bounds every point of every label. *)

type float32s = Container.float32s

(** {1 Styles} *)

type placement = Point | Line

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
      (** Line labels: the spacing of repeated labels along a path, and the least
          distance between two placed labels of the same text and class (point labels
          too, CSS pixels). *)
  max_angle : float;
      (** Line labels: the largest turn of the path under the text, degrees (summed over
          a window of the text's height). *)
  padding_px : float;  (** Around the text's box for collisions. *)
}

(** {1 Chunks} *)

type label = {
  cls : int;
  priority : int;
  min_zoom : float;
  max_zoom : float;  (** [infinity]: none. *)
  text : string;  (** UTF-8, valid, not empty. *)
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

val to_bytes : t -> bytes

val read : Container.source -> t
(** Reads and {!check}s a label chunk. @raise Container.Format_error *)

val check : ?classes:int -> t -> unit
(** Section sizes, every label's points within [points] (one for a point label, at least
    one), its text within [text], valid UTF-8 and not empty; coordinates finite;
    zooms in order; [osm_type] and [piece] in range; with [classes], classes below it.
    @raise Container.Format_error otherwise. *)

val compare_label : label -> label -> int
(** The placement order: decreasing [priority], then increasing [osm_type], [id],
    [piece] (a total order on the labels of a tier, whose ids and pieces are unique). *)

(** {1 Styles in the manifest} *)

val style_floats : style -> float array
(** 16 floats, as in the manifest's [label_styles] section: size, bold, italic,
    placement, halo_px, repeat_px, max_angle, padding_px, colour (4), halo (4). *)

val style_of_floats : name:string -> (int -> float) -> style
(** The inverse; [(int -> float)] gives the 16 floats. @raise Container.Format_error on
    invalid values (negative or non-finite sizes). *)
