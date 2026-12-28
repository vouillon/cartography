(** Markings on the ground that OSM describes without drawing them: the lines of
    the sports pitches, at the size of the rules in the rectangle of the pitch,
    and the pedestrian crossings of the roads; and the dykes that a road runs
    on. They are line features of the last tier ({!Tiers}), of the classes
    ["pitch_marking"], ["crossing"] and ["dyke"]. *)

open Engine

(** The columns of the sources of {!Tiers}. *)

val def : Table.def
val cls : int E.t
val bucket : int E.t
val osm_type : string E.t
val osm_id : int E.t
val lons : int list E.t
val lats : int list E.t
val parts : int list E.t
val polygons : int list E.t
val min_lon : int E.t
val min_lat : int E.t
val max_lon : int E.t
val max_lat : int E.t
val hilbert : int E.t

val empty : unit -> Q.t
(** No feature. *)

val set_feature :
  Record.t ->
  cls:int ->
  bucket:int ->
  osm_type:string ->
  osm_id:int ->
  int array ->
  int array ->
  int array ->
  unit

val pitches : Build.tables -> Q.t
(** One feature per pitch ([leisure=pitch]) whose [sport] is known, whose
    outline is close to a rectangle and whose size suits the sport: nothing is
    drawn otherwise. *)

val crossings : lines:Table.t option -> Build.tables -> Q.t
(** A stroke of a few metres along the road at each node [highway=crossing] said
    to have stripes, on a road at ground level: the client draws stripes over
    the width of the road ({!Style.crossing_widths}). None at a junction. When
    [lines] ([render/lines]) is supplied, reuses its classified geometry instead
    of re-scanning and re-classifying [t.lines]. *)

val dykes : Build.tables -> Q.t
(** The dykes ([man_made=dyke]) that are something else too, more than half of
    them: a road, mostly. The way has the class of the road; this is the dyke
    under it. The others are of the class ["dyke"] by themselves. *)

val striped : Style.tags -> bool
(** The tags of a crossing node say that it has stripes: [crossing:markings]
    when present, else [crossing_ref] or the kind of the crossing. *)

val court : sport:string -> float -> float -> (float * float) list list option
(** The lines of a pitch [length] by [width] metres ([length >= width]), from
    its centre: along the length, then across. *)

val rectangle :
  (float * float) array ->
  ((float * float) * (float * float) * float * float) option
(** The least rectangle around a ring, when the ring fills it: its centre, the
    direction of its length, its length and its width. *)
