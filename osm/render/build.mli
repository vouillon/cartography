(** The map pack of an extract ({!Map_format.Map_pack}), built from the feature
    tables of [geometry/] ({!Osm_geometry.Feature_tables}) by engine queries:

    + the features are classified: a [style_class] column computed from their
      tags ({!Style.classify}); features without a class are dropped;
    + the extent of the bulk of the filled areas gives the frame (the Mercator
      origin);
    + areas with a fill get their coordinates projected and their multipolygon
      triangulated ({!Spatial_geom.Triangulate}) by row functions;
    + lines, coastlines and the rings of areas with a stroke (outlines,
      boundaries) are projected into one stream of polylines;
    + both streams are sorted by class then Hilbert key, and appended to the
      buffers of the pack, which records the range of each class: the layers of
      {!Style.classes} become the batches, sorted by [z]. *)

open Engine
open Map_format

type tables = {
  polygons : Table.t;
  lines : Table.t;
  coastlines : Table.t;
  sea : Table.t;
  points : Table.t;
}
(** Bound to the declarations of {!Osm_geometry.Feature_tables}. [sea]
    (geometry/sea) is drawn with the filled polygons; {!tables_of_db} gives an
    empty one for a database assembled without it. [points] (geometry/points)
    gives the place labels ({!Labels}). *)

val tables_of_db : Db.t -> tables

val route_flags : tables -> int -> int
(** [route_flags t way_id]: bitmask of active route relations covering [way_id]
    from [base/rel_tags] + [base/rel_members] (bit 0 = bicycle/mtb route, bit 1
    = hiking/foot route; proposed routes excluded). Returns [0] when no base
    relation tables are available. *)

val route_networks : tables -> int -> int
(** The same bits, with the networks of the routes ({!network_rank}). *)

val join_flags : int -> int -> int
(** Of a way on two routes: the bits of both, with the widest networks. *)

val network_rank : int -> cycle:bool -> int option
(** The least rank ({!Map_format.Route_sign.rank}: the widest network) of the
    cycle or hiking routes, if any, from {!route_networks}. A section of a long
    route has at least the rank of the route. *)

val route_class : int -> cycle:bool -> int
(** The {!Style} class of its line, from {!route_networks}; -1: no such route.
*)

val long_river_class : tables -> int -> int
(** The class of the line of the long river a way is part of
    ({!Style.long_river}, {!River_length}); -1: none. *)

type route_sign = {
  cycle : bool;  (** A cycle route, else a hiking route. *)
  rank : int;  (** Of its network ({!Map_format.Route_sign.rank}). *)
  sign : string;  (** {!Map_format.Route_sign.to_string}. *)
  name : string;  (** {!Map_format.Route_sign.route_name}. *)
}

val sign_of_tags : (string * string) list -> route_sign option
(** The sign of a route relation: the waymark of a hiking route ([osmc:symbol]),
    else its [ref]; the [ref] of a cycle route, else its waymark. [None] when it
    is not a route of {!route_flags} (or a [superroute] of them), or has
    neither. *)

val route_signs : tables -> int -> route_sign list
(** [route_signs t way_id]: the signs of the marked routes covering a way, by
    rank, each once; several routes may have the same sign. A section of a long
    route has the number and the name of the route, and the signs of all the
    routes it is part of. *)

val clear_routes : unit -> unit
(** Release the cached route flags and signs tables once geometry and label
    extraction have finished. *)

(** {1 The queries} *)

val style_class :
  Style.geometry -> string list E.t -> string list E.t -> int E.t
(** {!Style.classify} of the tags of a row ([-1]: no class). *)

val classified_polygons : tables -> Q.t
(** The polygons with a class: their columns and [style_class]. *)

val extent : tables -> (int * int * int * int) option
(** [min_lon, min_lat, max_lon, max_lat] of the bulk of the data: from the 0.1th
    to the 99.9th percentile of the centres of the classified areas with a fill,
    on each axis (a window query ranking them). Lines, boundaries and the few
    areas reaching far beyond the extract (a river and its banks flowing out of
    it, a maritime boundary) are left out. The frame's origin is its centre, and
    the client's initial view fits it. [None] when there is no filled area. *)

val poly_flag_area_label : int
(** Bit 7 ([0x80]) of {!cached_polygon_classes}: named polygon whose style class
    has an area label. *)

val poly_flag_maybe_poi : int
(** Bit 0 ([0x01]) of {!cached_polygon_flags}: polygon matching
    {!Poi_style.compile}. *)

val poly_flag_hn_unnamed : int
(** Bit 1 ([0x02]) of {!cached_polygon_flags}: unnamed polygon carrying
    [addr:housenumber]. *)

val poly_flag_poi_labelled : int
(** Bit 2 ([0x04]) of {!cached_polygon_flags}: polygon whose style class has a
    non-building, non-landuse area label (suppressing an area POI when named).
*)

val poly_flag_building_detail : int
(** Bit 7 ([0x80]) of {!cached_polygon_flags}: polygon with [building:part] or
    an above-ground building with a sloped/domed roof or glass facade material.
*)

val poly_decode_building : int -> int
(** The bucket of a building ({!Map_format.Building_height}) in a byte of
    {!cached_polygon_flags}. *)

val poly_decode_style : int -> int
(** Decodes the {!Style} class id ([-1] when unclassified) from a cached byte.
*)

val cached_polygon_classes : Table.t -> Engine_buffer.uint8s option
(** Cached 1-byte-per-row classification of [polygons] populated by {!extent}:
    bits 0..6 hold the compact area class code ([127] = unclassified, decoded
    via {!poly_decode_style}) and bit 7 marks {!poly_flag_area_label}. *)

val cached_polygon_flags : Table.t -> Engine_buffer.uint8s option
(** Cached 1-byte-per-row label/POI flags of [polygons] populated by {!extent}:
    {!poly_flag_maybe_poi}, {!poly_flag_hn_unnamed} and
    {!poly_flag_poi_labelled}. *)

val clear_polygon_classes : unit -> unit
(** Releases the cached polygon classification buffer. *)

val point_flag_crossing : int
(** Bit 0 ([0x01]) of {!point_flags}: node with [highway=crossing]. *)

val point_flag_place : int
(** Bit 1 ([0x02]) of {!point_flags}: node with [place] or [natural] and [name]
    or [int_name]. *)

val point_flag_fixed : int
(** Bit 2 ([0x04]) of {!point_flags}: node with [highway=motorway_junction] or
    unnamed [addr:housenumber]. *)

val point_flag_maybe_poi : int
(** Bit 3 ([0x08]) of {!point_flags}: node matching {!Poi_style.compile}. *)

val point_flag_search_place : int
(** Bit 4 ([0x10]) of {!point_flags}: named node with [place] or [railway]. *)

val point_flags : Table.t -> Engine_buffer.uint8s option
(** Cached 1-byte-per-row bitmask of [points] populated lazily on first use in a
    single parallel tags-only scan, allowing {!Markings.crossings},
    {!Labels.places}, {!Labels.fixed_point_labels}, {!Pois.nodes}, and
    {!Places.extract} to skip >85% of point rows before decoding tags. *)

val clear_point_flags : unit -> unit
(** Releases the cached point flags buffer. *)

val fills : tables -> frame:Map_pack.frame -> Q.t
(** The polygons of classes with a fill: [style_class], [osm_type], [osm_id],
    projected [xs], [ys] (float lists, relative to the origin), [rings] and
    [triangles] (vertex indices, three per triangle), sorted by [style_class]
    then Hilbert key. *)

val strokes : tables -> frame:Map_pack.frame -> Q.t
(** The polylines of classes with a stroke: [style_class], [hilbert], [xs],
    [ys], [parts] (offsets of the parts in [xs], as
    {!Osm_geometry.Feature_tables.Polygons.rings}, with the final offset) and
    [closed] (rings: the first point is repeated at the end), sorted by
    [style_class] then [hilbert]. *)

val triangles : int list -> int list -> int list -> int list -> int list
(** [triangles lons lats rings polygons]: the row function behind [triangles] in
    {!fills}: {!Spatial_geom.Triangulate} of each polygon of the multipolygon,
    on the integer coordinates, as indices into its vertices. *)

val triangles_arrays :
  int array -> int array -> int array -> int array -> int array
(** Array-native version of {!triangles}, avoiding intermediate list
    allocations. *)

val triangles_sub_i32_into :
  lons:Engine_buffer.int32s ->
  lats:Engine_buffer.int32s ->
  v_off:int ->
  nv:int ->
  rings:Engine_buffer.int32s ->
  r_off:int ->
  nr_len:int ->
  polys:Slice.Int_list.view ->
  poly_row:int ->
  out:Engine_buffer.int32s ref ->
  out_len:int ref ->
  unit
(** Appends the triangulated vertex indices (local to [0 .. nv - 1]) of a
    feature stored in off-heap [int32] Bigarrays directly into [out] (growing
    [out] as needed), passing [lons]/[lats] directly to earcut without copying.
*)

(** {1 Projection} *)

val origin_step : float
(** 100 km (Mercator metres). *)

val frame_of_extent :
  ?origin:[ `Stable | `Centre | `At of float * float ] ->
  min_lon:int ->
  min_lat:int ->
  max_lon:int ->
  max_lat:int ->
  unit ->
  Map_pack.frame
(** Coordinates in 1e-7 degree; origins in Mercator metres.
    - [`Stable] (the default; chunked maps): the centre of the extent rounded to
      a multiple of {!origin_step} on each axis. Every coordinate of a map is
      relative to the origin, so two builds share chunks only if they have the
      same one, and the centre moves by some metres from one extract of a region
      to the next. This origin can still change when the centre is that close to
      the middle between two multiples; [`At] then keeps the previous one. It is
      at most 50 km per axis from the centre: the clients' float32 coordinates
      relative to it (routes, tracks, metro lines) are as fine as those of a
      slightly larger region. With the origin of Web Mercator itself, which
      would never change, they would be 0.5 m apart at 50 degrees north.
    - [`Centre] (the M6a pack, whose points are all float32 from its origin):
      the centre rounded to the metre.
    - [`At (x, y)]: that origin.

    @raise Invalid_argument if [`At] is not finite. *)

val project : Map_pack.frame -> lon:int -> lat:int -> float * float
(** Mercator metres relative to the origin (float64, before rounding to
    float32). *)

(** {1 The pack} *)

type stats = {
  features : int array;  (** Per class. *)
  fill_vertices : int;
  triangles : int;
  line_points : int;  (** Including the break points. *)
  segments : int;
  batches : int;
  farthest : float;
      (** The largest coordinate (absolute value, Mercator metres from the
          origin): its float32 spacing bounds the rounding of the pack's
          coordinates. *)
}

val pack : tables -> Map_pack.t * stats
