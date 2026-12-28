(** The points of interest of a chunked map ({!Poi_style}; maps of format 3), at
    build time: the table [render/pois], rows of {!Labels.Label} (one per point
    of interest, a point label of its category's class), cut per set into label
    chunks by {!Chunk_build}.

    {b Sources}: the nodes of [geometry/points] and the areas of
    [geometry/polygons] whose tags give a category ({!Poi_style.classify}), with
    their name (or without, for the categories drawn unnamed). A node labelled
    as a place, and a named area labelled as water, a park or a wood, are left
    out. An area is anchored at the pole of inaccessibility of its largest
    polygon ({!Labels.area_anchor}).

    {b Duplicates} (in the order of type and id, so that the result does not
    depend on how the work is cut):
    - a node lying in the box of an area of the same category, grown by 30 m, is
      dropped when their names are equal or one of them has none.

    Row fields: [priority] {!Poi_style.priority} plus {!Poi_style.detail},
    [min_zoom] the group's zoom ({!Poi_style.group_zoom}), [max_zoom] none (for
    a landmark, the zooms of {!Poi_style.landmark_zooms} instead: its row of
    {!landmarks} is the one of the map), [text] the name or [""] (an icon
    alone). *)

open Engine

type stats = {
  nodes : int;  (** Points of interest from nodes, before the duplicates. *)
  areas : int;
  unnamed : int array;
      (** Per group (1 to 3): elements of a category left out for want of a
          name. *)
  places : int;  (** Nodes of a category left out: labelled as places. *)
  labelled_areas : int;
      (** Areas of a category left out: labelled as water, a park or a wood. *)
  dropped_nodes : int;  (** Nodes in an area of their category. *)
  rows : int;
  per_category : (int * int * int) array;
      (** Per category: rows, named rows, rows from areas (after the
          duplicates). *)
  unnamed_parkings : int array;
      (** Unnamed parking areas kept, of at least 0, 500, 1,000, 2,500 and 5,000
          square metres on the ground. *)
}

val path : string
(** ["render/pois"]. *)

val materialize : ?sort:bool -> Db.t -> Build.tables -> Table.t * stats
(** Writes [render/pois] (sorted by {!Labels.Label.hilbert}, type, id when
    [sort] is true, the default). *)

val materialize_split :
  Db.t -> Build.tables -> (Table.t * Table.t * Table.t * Table.t) * stats
(** Single-pass split of {!materialize} ([~sort:false]) into
    [(set0, set1, landmarks_raw, early)] tables ([render/pois_set0],
    [render/pois_set1], [render/pois_lm_raw], [render/pois_early]) so
    {!landmarks} and each POI label set scan only their matching rows with
    bit-identical output. *)

val landmarks_path : string
(** ["render/landmarks"]. *)

val landmark_expr : bool Engine.E.t
(** The rows of {!Labels.Label} of a landmark ({!Poi_style.is_landmark}). *)

val early_expr : bool Engine.E.t
(** The rows of the other categories that a theme shows below zoom 14
    ({!Map_format.Map_theme.label_zoom}). *)

val landmarks : Db.t -> Table.t -> Table.t
(** [render/landmarks], from the table of {!materialize}: its landmarks, each
    with the [min_zoom] from which it stands clear ({!Labels.isolate}, twice as
    far apart as the names of places) of those of its kind of higher priority:
    the highest summits and passes, the best known stations and airports first.
*)

val landmark_zooms :
  cls:int array ->
  priority:int array ->
  earliest:float array ->
  latest:float array ->
  osm_type:int array ->
  osm_id:int array ->
  lon:int array ->
  lat:int array ->
  float array
(** The pure core of {!landmarks}, for tests. *)

val dedup :
  cat:int array ->
  named:bool array ->
  text:string array ->
  osm_type:int array ->
  osm_id:int array ->
  lon:int array ->
  lat:int array ->
  box:(int * int * int * int) array ->
  int array * (int * int) array * int * int
(** The pure core of the duplicates, for tests: the inputs in any order; the
    indices kept, in the order of type and id, with their anchors (lon, lat),
    the nodes dropped and 0 (no stops merged). [box] (lon, lat, lon, lat, 1e-7
    degrees) is the area's box, the point for a node ([osm_type] 0). *)
