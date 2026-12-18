(** The points of interest of a chunked map ({!Poi_style}; maps of format 3), at build
    time: the table [render/pois], rows of {!Labels.Label} (one per point of interest, a
    point label of its category's class), cut per set into label chunks by {!Chunk_build}.

    {b Sources}: the nodes of [geometry/points] and the areas of [geometry/polygons} whose
    tags give a category ({!Poi_style.classify}), with their name (or without, for the
    categories drawn unnamed). A node labelled as a place, and a named area labelled as
    water, a park or a wood, are left out. An area is anchored at the pole of
    inaccessibility of its largest polygon ({!Labels.area_anchor}).

    {b Duplicates} (one aggregate over every point of interest, in the order of type and
    id, so that the result does not depend on how the work is cut):
    - a node lying in the box of an area of the same category, grown by 30 m, is dropped
      when their names are equal or one of them has none;
    - bus stops and tram stops of the same name within 100 m of each other are one: the
      stops are taken by type and id, each joins the first group whose first stop is
      within 100 m and has its name, else starts a group; a group is drawn at the mean of
      its stops, under the id of its first.

    Row fields: [priority] {!Poi_style.priority}, [min_zoom] the group's zoom
    ({!Poi_style.group_zoom}), [max_zoom] none, [text] the name or [""] (an icon alone). *)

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
  merged_stops : int;  (** Stops merged into another. *)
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
    indices kept, in the order of type and id, with their anchors (lon, lat; the
    mean of a group of stops), the nodes dropped and the stops merged. [box]
    (lon, lat, lon, lat, 1e-7 degrees) is the area's box, the point for a node
    ([osm_type] 0). *)
