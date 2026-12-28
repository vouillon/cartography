(** The labels of a chunked map (M9), at build time, with the engine: what to
    name, where, and per tier, for {!Chunk_build} to write as label chunks
    ({!Map_format.Map_labels}).

    {b Sources} (classes, texts, zooms and priorities: {!Label_style}):
    - {e places}: nodes of [geometry/points] with a [place] and a [name], at the
      node, from the zoom at which they stand apart from the places of higher
      priority ({!isolate});
    - {e areas}: named polygons of the {!Style} classes water, park and wood, at
      the pole of inaccessibility of their largest polygon
      ({!Spatial_geom.Polylabel}), from the zoom at which the area is about 80
      by 80 pixels;
    - {e lines}: named roads (by {!Style} class, [ref] for motorways), rivers
      and streams, as {e chains}: the ways of one label class and text joined
      end to end ({!Line_merge}, keyed by the class and a 60-bit hash of the
      text, on bucket 0 so that a road joins across its bridges and tunnels),
      one label per chain, named by its smallest way.

    Only [name] is used ([name:xx] would be a per-language build or a client
    choice among texts shipped together; not done). Points of interest (maps of
    format 3) are rows of their own table ({!Pois}), cut into label chunks of
    their own.

    {b Tables}: [render/label_ways] (the named ways), [render/label_chains]
    (their chains, {!Line_merge.places}) and [render/labels] (every label at
    full detail, sorted by Hilbert key, type and id); per tier
    [render/labels<k>]: the labels whose zooms meet the tier's (with a margin of
    0.5 levels, beyond the loader's hysteresis), line paths simplified at a
    pixel of the tier's detail zoom (kept exact in a tier without
    simplification, to stay on its roads when overzoomed), dropped when shorter
    than a guess of their text's width at the tier's most detailed zoom, and cut
    into pieces of at most 1024 pixels at the detail zoom ([piece] numbers
    them). Every UDF is a pure function of its row: the tables, hence the files,
    are the same on any number of domains. *)

open Engine

(** [render/labels]. *)
module Label : sig
  val def : Table.def
  val cls : int E.t
  val priority : int E.t
  val min_zoom : float E.t
  val max_zoom : float E.t
  val text : string E.t

  val osm_type : int E.t
  (** 0 node, 1 way, 2 relation. *)

  val osm_id : int E.t

  val lons : int list E.t
  (** 1e-7 degrees. *)

  val lats : int list E.t
  val hilbert : int E.t
end

(** [render/labels<k>]: as {!Label}, with [piece]. *)
module Tier : sig
  val def : Table.def
  val cls : int E.t
  val priority : int E.t
  val min_zoom : float E.t
  val max_zoom : float E.t
  val text : string E.t
  val osm_type : int E.t
  val osm_id : int E.t
  val piece : int E.t
  val lons : int list E.t
  val lats : int list E.t

  val hilbert : int E.t
  (** The key the table is sorted by, as the tier tables' ({!Tiers.box_key}: a
      Hilbert curve in Web Mercator) of the box of the piece's points; not
      {!Label.hilbert} (in 1e-7 degree, which orders [render/labels]). *)
end

type stats = {
  places : int;
  areas : int;
  ways : int;  (** Named ways with a line label. *)
  chains : int;  (** Chains of two ways or more. *)
  lines : int;  (** Line labels (one per chain). *)
  rows : int;
}

val materialize :
  ?sort:bool -> ?keep_cache:bool -> Db.t -> Build.tables -> Table.t * stats
(** Writes [render/label_ways], [render/label_chains] and [render/labels]; the
    last (sorted by Hilbert key, type and id when [sort] is true, the default).
    Clears {!Build.cached_polygon_classes} unless [keep_cache] is true. *)

val materialize_split :
  ?keep_cache:bool ->
  coarse_max_zoom:float ->
  Db.t ->
  Build.tables ->
  (Table.t * Table.t * Table.t) * stats
(** Writes [render/labels_coarse]
    ([cls <> housenumber && min_zoom < coarse_max_zoom]), [render/labels_main]
    ([cls <> housenumber], exact original order) and [render/labels_hn]
    ([cls = housenumber]) in a single pass so label tiers scan only their
    relevant subset with bit-identical row order. *)

val query :
  ?where:bool Engine.E.t ->
  ?also:(Table.t * bool Engine.E.t) list ->
  ?early:(Table.t * bool Engine.E.t) list ->
  Table.t ->
  Tiers.tier ->
  Q.t
(** The sorted label-tier query of {!build} without materialising a table to
    disk. *)

val query_tables :
  ?where:bool Engine.E.t ->
  ?also:(Table.t * bool Engine.E.t) list ->
  ?early:(Table.t * bool Engine.E.t) list ->
  Table.t list ->
  Tiers.tier ->
  Q.t
(** Like {!query}, reading from the union of several disjoint {!Label} tables
    without altering the sort key. *)

val build :
  ?path:string ->
  ?where:bool Engine.E.t ->
  ?also:(Table.t * bool Engine.E.t) list ->
  ?early:(Table.t * bool Engine.E.t) list ->
  Db.t ->
  Table.t ->
  index:int ->
  Tiers.tier ->
  Table.t
(** [render/labels<index>] (or [path]) from [render/labels] (or another table of
    {!Label}: [render/pois]), for a tier, the rows of [where] only, sorted by
    {!Tier.hilbert} (then type, id, piece): the label chunks are runs of it, cut
    by size. [also]: tables of {!Label} whose rows (those of its filter) are
    added (the house numbers of [render/labels] in a label set of [render/pois],
    December 15, 2026); then the order is also by class. [early]: the same,
    whatever their zooms (points of interest that a theme shows before their
    [min_zoom]). *)

val is_poi : int -> bool
(** A label class of a point of interest: [Label_style.count] and above
    ({!Poi_style}). *)

val placement : int -> Map_format.Map_labels.placement
(** Of a label class, a point of interest's too. *)

val bounds : int array -> int array -> int * int * int * int
(** [(min x, min y, max x, max y)] of points. *)

val area_anchor :
  int array -> int array -> int array -> int array -> (int * int * float) option
(** [area_anchor lons lats rings polygons]: the pole of inaccessibility of the
    largest polygon of an area (by its outer ring; lon and lat, 1e-7 degrees)
    and the area of the whole, square Mercator metres; [None] without a polygon.
*)

val area_anchor_views :
  Engine.Slice.Int_list.view ->
  Engine.Slice.Int_list.view ->
  Engine.Slice.Int_list.view ->
  Engine.Slice.Int_list.view ->
  int ->
  (int * int * float) option
(** Like {!area_anchor}, reading row [row] directly from
    {!Engine.Slice.Int_list} views into per-domain scratch buffers without
    allocating intermediate arrays. *)

val area_anchor_views_min :
  min_area_m2:float ->
  Engine.Slice.Int_list.view ->
  Engine.Slice.Int_list.view ->
  Engine.Slice.Int_list.view ->
  Engine.Slice.Int_list.view ->
  int ->
  [ `Empty | `Too_small | `Anchor of int * int * float ]
(** Like {!area_anchor_views}, returning [`Too_small] before running
    {!Spatial_geom.Polylabel} when the total area in square Mercator metres is
    strictly below [min_area_m2]. *)

val margin : float
val in_tier : Tiers.tier -> min_zoom:float -> max_zoom:float -> bool

val tier_pieces :
  Tiers.tier ->
  cls:int ->
  text:string ->
  int array ->
  int array ->
  (int array * int array) list
(** The pieces of a label in a tier (lons, lats in 1e-7 degrees), as above. *)

val text_key : string -> int

(** {1 Density of places} *)

val isolation_px : float
(** 110: a place label of a class with a floor ({!Label_style}) appears once
    every place label of higher priority shown at that zoom is at least this
    many pixels away. *)

type place_input = {
  id : int;
  priority : int;
  floor : float;  (** The earliest zoom. *)
  latest : float;  (** The latest zoom (the class's [min_zoom]). *)
  until : float;  (** Its [max_zoom]. *)
  x : float;
  y : float;  (** Mercator metres. *)
}

val isolate : place_input array -> float array
(** The zoom each place label appears from, in the order given: by decreasing
    priority (then increasing id), a place's zoom is the least zoom [z >= floor]
    such that no place done before it is within [isolation_px] pixels at a zoom
    in [\[z_h, min (z_sep, until_h))] (shown and still too close), capped at
    [latest] and rounded up to 0.05. Independent of the order of the array. *)

(** {1 Label chunks} *)

val reach :
  Tiers.tier -> cls:int -> min_zoom:float -> text:string -> float * float
(** How far (Mercator metres, on each axis) a label's text may reach beyond its
    points at the most zoomed-out zoom the tier draws it at: a label chunk's box
    in the manifest is its points' box grown by its labels' reaches, so that the
    client's selection of label chunks by view (with its small margin) finds the
    labels whose text reaches into the view, even when their anchor is outside
    it. *)

val compile_reach_into :
  Tiers.tier ->
  cls:int ->
  min_zoom:float ->
  text:string ->
  lx0:float ->
  ly0:float ->
  lx1:float ->
  ly1:float ->
  float array ->
  float array ->
  float array ->
  float array ->
  int ->
  unit
(** Like {!reach}, precomputing per-class zoom scales for [tr] and writing
    [(lx0 -. rx, ly0 -. ry, lx1 +. rx, ly1 +. ry)] directly into four unboxed
    float arrays at index [k] with zero tuple allocation. Thread-safe. *)
