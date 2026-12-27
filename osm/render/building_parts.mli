(** The parts of the buildings ([building:part]): which buildings are drawn by
    them, and from where to where each of them goes. *)

open Engine

type t

val none : t

val find : Build.tables -> t
(** Reads the parts in memory, then the buildings near them. A building is drawn
    by its parts when they cover most of it. A part without height takes that of
    its building. Partitions into longitude bands when the part count is large
    and spills roof steps to a temporary file above the in-memory threshold so
    Planet builds stay bounded in heap. *)

val find_with : ?band_limit:int -> ?step_spill:int -> Build.tables -> t
(** Like {!find}, with explicit longitude-band part limit and roof-step spill
    threshold (for tests). *)

val cls : t -> int E.t -> int E.t
(** The class of a polygon ({!Osm_geometry.Feature_tables.Polygons}) from that
    of its tags. *)

val bucket : t -> cls:int E.t -> int E.t -> int E.t

val remap_poly :
  t -> cls:int E.t -> bucket:int E.t -> Q.t -> Q.t * int E.t * int E.t
(** Fused batch remap of polygon [cls] and [bucket] in a single pass without
    per-row string decoding; returns the original expressions unchanged when [t]
    has no building parts. *)

val steps : Build.tables -> t -> Q.t
(** The roofs that are not flat, made of steps over their part: areas with the
    columns of {!Markings}. *)

val place : t -> int E.t
(** The key by which the pieces of a roof are sorted in a map, from their
    columns ["hilbert"], ["osm_type"] and ["osm_id"]: the same one for all of
    them. *)

val metal_roof :
  (string -> string option) -> Map_format.Building_height.metal option
(** From the tags of a building: a roof of gold or of old, green copper, by its
    material or else by its colour. *)
