(** Tag rules: which tags are stored, which elements are features, which closed
    ways are areas, and how the tags of multipolygon relations are decided.

    The rules are plain functions on tags (lists of [(key, value)]), and also
    expressions over the tag lists of a feature table ({!Feature_tables}), so
    that queries and styling code use the same definitions.

    {1 Stored and significant keys}

    - A {e discarded} key is never stored and never makes a feature: editor and
      import bookkeeping ({!discarded}). Exact keys: [created_by],
      [converted_by], [source], [source_ref], [time], [attribution], [note],
      [fixme], [FIXME], [todo], [comment], [odbl], [history], [import],
      [import_uuid]. Prefixes: [source:], [note:], [fixme:], [FIXME:], [odbl:],
      [openGeoDB:], [tiger:], [gnis:], [NHD:], [nhd:], [KSJ2:], [yh:], [osak:],
      [naptan:], [lacounty:], [linz:], [LINZ:], [geobase:], [canvec:].
    - An {e insignificant} key is stored but does not by itself make a feature:
      [ele], [layer], [area], [type]. (A node with only [ele] is a survey point
      without meaning on a map; a relation with only [type] is an old-style
      multipolygon.)
    - A {e significant} key is any other key.

    An element (node, way, relation) is a feature when it has at least one
    significant tag. Its stored tags are all its non-discarded tags.

    {1 Closed ways: area or line}

    A way is closed when its first and last node references are equal and it has
    at least 4 references. A closed way is an area when:
    + [area=yes] (or [1], [true]): area; [area=no] (or [0], [false]): line,
      whatever else;
    + otherwise, when one of its tags [(k, v)] is in the table below (and
      [v <> "no"]);
    + otherwise it is a line.

    {v
    key                 values making an area
    building            any
    building:part       any
    landuse             any
    amenity             any
    leisure             any but track, slipway
    natural             any but coastline, cliff, ridge, arete, tree_row, earth_bank,
                        valley, gorge, strait
    place, shop, tourism, historic, military, office, craft, boundary, sport,
    geological, water, wetland, area:highway, golf
                        any
    aeroway             any but runway, taxiway
    man_made            any but embankment, pipeline, cutline, dyke, breakwater, groyne,
                        goods_conveyor
    power               any but line, minor_line, cable
    waterway            riverbank, dock, boatyard, dam
    highway             services, rest_area, platform
    railway             platform, station, turntable
    public_transport    platform, station
    v}
    The table follows osm2pgsql's polygon keys and GDAL's
    [closed_ways_are_polygons], with osm2pgsql's exceptions for linear values.
    So a roundabout ([highway=*], [junction=roundabout]), a fence or a closed
    [natural=tree_row] stays a line, and [highway=pedestrian] is an area only
    with [area=yes].

    Coastlines ([natural=coastline]) are neither: they go to their own table,
    closed or not.

    {1 Relations}

    - The relations assembled as areas are those with [type=multipolygon] or
      [type=boundary].
    - Their tags are their own stored tags. An old-style multipolygon (no
      significant tag of its own) takes the tags common to its outer member ways
      (members with a role other than [inner], which carry tags), as a key-value
      intersection, keeping [type]; when no outer way carries tags, nothing is
      lifted.
    - A member way with a role other than [inner] is {e absorbed} by the
      relation when it has no {e independent} tag: no significant tag that the
      relation (after lifting) does not also have with the same value, and the
      relation is emitted (it has a significant tag and gave a polygon). An
      absorbed way is not emitted on its own (neither line nor polygon): the
      relation's polygon stands for it, including for boundary ways tagged like
      their boundary relation. An untagged member way is never a feature anyway.
*)

open Engine

type tags = (string * string) list

val discarded : string -> bool
val significant : string -> bool

val is_feature : tags -> bool
(** Has a significant tag. *)

val is_area : tags -> bool
(** The tags of a closed way make it an area (rules above; [natural=coastline]
    is not an area). *)

val is_coastline : tags -> bool

type way_kind = Line | Area | Coastline

val way_kind : tags -> closed:bool -> way_kind

val way_kind_name : way_kind -> string
(** ["line"], ["area"], ["coastline"]. *)

val is_area_relation_type : string -> bool
(** ["multipolygon"] or ["boundary"]. *)

val lift : own:tags -> outer:tags list -> tags * bool
(** The tags of a relation from its own tags and those of its outer member ways
    (one list per way, empty for untagged ways), and whether they were lifted
    (old-style). Sorted by key. *)

val has_independent_tags : way:tags -> relation:tags -> bool

(** {1 As expressions}

    Over tags stored as two parallel lists (keys, values). *)

val kept_key : string E.t -> bool E.t
(** Not discarded. *)

val significant_key : string E.t -> bool E.t

val any_significant : string list E.t -> bool E.t
(** On a key list. *)

val way_kind_expr : string list E.t -> string list E.t -> bool E.t -> string E.t
(** [way_kind_expr keys values closed]: {!way_kind_name}. *)

val compile_way_kind :
  keys:Slice.String_list_codes.codes ->
  values:Slice.String_list_codes.codes ->
  int ->
  closed:bool ->
  string
(** Zero-allocation {!way_kind_name} over dictionary-coded tag slices. *)

val has_independent_tags_expr :
  string list E.t ->
  string list E.t ->
  string list E.t ->
  string list E.t ->
  bool E.t
(** [has_independent_tags_expr way_keys way_values relation_keys
     relation_values]. *)

val tag : string -> string list E.t -> string list E.t -> string E.t
(** [tag key keys values]: the value of a key, null when absent. For styling:
    [Rules.tag "building" Polygons.tag_keys Polygons.tag_values]. *)

val zip : string list -> string list -> tags
