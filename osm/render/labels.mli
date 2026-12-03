(** The labels of a chunked map (M9), at build time, with the engine: what to name, where,
    and per tier, for {!Chunk_build} to write as label chunks ({!Map_format.Map_labels}).

    {b Sources} (classes, texts, zooms and priorities: {!Label_style}):
    - {e places}: nodes of [geometry/points] with a [place] and a [name], at the node;
    - {e areas}: named polygons of the {!Style} classes water, park and wood, at the pole
      of inaccessibility of their largest polygon ({!Spatial_geom.Polylabel}), from the
      zoom at which the area is about 80 by 80 pixels;
    - {e lines}: named roads (by {!Style} class, [ref] for motorways), rivers and
      streams, as {e chains}: the ways of one label class and text joined end to end
      ({!Line_merge}, keyed by the class and a 60-bit hash of the text, on bucket 0 so
      that a road joins across its bridges and tunnels), one label per chain, named by
      its smallest way.

    Only [name] is used ([name:xx] would be a per-language build or a client choice
    among texts shipped together; not done). Points of interest are not labelled.

    {b Tables}: [render/label_ways] (the named ways), [render/label_chains] (their chains,
    {!Line_merge.places}) and [render/labels] (every label at full detail, sorted by
    Hilbert key, type and id); per tier [render/labels<k>]: the labels whose zooms meet
    the tier's (with a margin of 0.5 levels, beyond the loader's hysteresis), line paths
    simplified at a pixel of the tier's detail zoom, dropped when shorter than a guess of
    their text's width at the tier's most detailed zoom, and cut into pieces of at most
    1024 pixels at the detail zoom ([piece] numbers them). Every UDF is a pure function
    of its row: the tables, hence the files, are the same on any number of domains. *)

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
end

type stats = {
  places : int;
  areas : int;
  ways : int;  (** Named ways with a line label. *)
  chains : int;  (** Chains of two ways or more. *)
  lines : int;  (** Line labels (one per chain). *)
  rows : int;
}

val materialize : Db.t -> Build.tables -> Table.t * stats
(** Writes [render/label_ways], [render/label_chains] and [render/labels]; the last. *)

val build : Db.t -> Table.t -> index:int -> Tiers.tier -> Table.t
(** [render/labels<index>] from [render/labels], for a tier. *)

val margin : float
val in_tier : Tiers.tier -> min_zoom:float -> max_zoom:float -> bool

val tier_pieces : Tiers.tier -> cls:int -> text:string -> int array -> int array -> (int array * int array) list
(** The pieces of a label in a tier (lons, lats in 1e-7 degrees), as above. *)

val text_key : string -> int
