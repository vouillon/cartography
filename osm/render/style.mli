(** The style of M6a: a small table of hard-coded style classes (PLAN §9.3,
    "compiled style classes").

    A class says which features it takes (a predicate on their tags) and how to
    draw them: a list of layers, each a fill or a stroke at a [z] (drawing
    order) with a minimum zoom. The table is plain data: {!Build} classifies the
    features with it through an engine query and exports the layers into the map
    pack ({!Map_format.Map_pack}, section [batches]), so the client has no style
    of its own.

    Classification: a feature gets the first class of its geometry (in table
    order) whose predicate holds; features with no class are not drawn. Areas
    come from [geometry/polygons]; lines from [geometry/lines] and
    [geometry/coastlines]. An area class may also stroke its rings (building
    outlines, administrative boundaries). *)

open Map_format

type tags = (string * string) list
type geometry = Area | Line
type layer = { pass : Map_pack.pass; z : int; paint : Map_pack.paint }

type style_class = {
  name : string;
  geometry : geometry;
  select : tags -> bool;
  layers : layer list;
}

val classes : style_class array
(** In classification order; a class id is its index. *)

val vocabulary : (string * string) list
(** The tags that the conditions of the classes test, for the tests. *)

val count : int
val name : int -> string

val road_of_lanes : string -> string
(** The road class of a class of roads with cycle lanes (["minor_lanes"],
    ["minor_lane_right"], ["minor_lane_left"]: ["minor"]), drawn as that road
    plus its lanes; any other name unchanged. *)

val classify : geometry -> tags -> int
(** The class id of a feature, or [-1] when it has none. *)

val line_values : string -> string list
(** The values of the key that the predicates of the line classes test (in no
    particular order): ["highway"] gives the kinds of roads and paths drawn. *)

val compile_classifier :
  geometry ->
  keys:Engine.Slice.String_list_codes.codes ->
  values:Engine.Slice.String_list_codes.codes ->
  int ->
  int
(** Zero-allocation {!classify} over dictionary-coded tag slices. *)

val track_class : tags -> int -> int
(** The class of the track laid in a road mapped as one way with it
    ([highway=tertiary] and [railway=tram]), given the class of the way: it is
    stored as a second line ({!Line_merge.track_id}). [-1] when there is none.
*)

val compile_track_class :
  keys:Engine.Slice.String_list_codes.codes ->
  values:Engine.Slice.String_list_codes.codes ->
  int ->
  int ->
  int
(** {!track_class} of a row and its class, over dictionary-coded tag slices. *)

val long_river : int -> int
(** The class of the line of a river of this length in metres ({!River_length}),
    below {!river_zoom}: a second line of its ways
    ({!Line_merge.long_river_id}). [-1]: too short. *)

val is_long_river : int -> bool

val tunnel_zoom : float
(** Where the large roads in tunnels get a drawing of their own
    (["tunnel_major"]). *)

val low_tunnel : tags -> int -> int
(** The class of the second line ({!Line_merge.low_tunnel_id}) of a large road
    in a tunnel, given its own class: drawn as the road below {!tunnel_zoom}.
    [-1] for the others (slip roads included). *)

val compile_low_tunnel :
  keys:Engine.Slice.String_list_codes.codes ->
  values:Engine.Slice.String_list_codes.codes ->
  int ->
  int ->
  int
(** {!low_tunnel} of a row and its class, over dictionary-coded tag slices. *)

val is_low_tunnel : int -> bool

val least_long_river : int
(** The least length with a class. *)

val river_zoom : float
(** The least zoom of all the rivers. *)

val route_class : cycle:bool -> int -> int
(** The class of the lines of the marked routes of a network
    ({!Map_format.Route_sign.rank}). *)

val has_fill : int -> bool
(** The class has a [Fill] layer (its polygons are triangulated). *)

val has_stroke : int -> bool
(** The class has a stroke layer: for an area class, its rings are also stored
    as lines. *)

val ornament : layer -> bool
(** The layer is an ornament: dashes only ([Map_pack.dash.ornament]), an area
    pattern ([Map_pack.paint.pattern]) or a stroke beside its line
    ([Map_pack.paint.offset]: drawn on it, it would be misplaced). *)

val cycleway_z : int
(** The [z] of the cycleways: over the roads. *)

val undashed : layer list -> layer list
(** The layers of a class as drawn without dashes, patterns nor offsets (map
    packs, format-2 chunked maps: their files have none): the ornaments left
    out, the other layers solid. *)

val index : string -> int
(** The class of a name. *)

val crossing_widths : Map_pack.width array
(** The widths of the roads that have pedestrian crossings: a crossing (class
    ["crossing"]) is a stroke along the road, over its whole width, and its
    bucket is the index of that width. *)

val crossing_bucket : int -> int
(** The bucket of the crossings of a road of this class, [-1] when none is drawn
    on it. *)

val is_building : int -> bool

val compile_building_bucket :
  id:Engine.Slice.Int.view ->
  keys:Engine.Slice.String_list_codes.codes ->
  values:Engine.Slice.String_list_codes.codes ->
  int ->
  int
(** The bucket of the building of a row ({!Map_format.Building_height}): its
    height from its tags, its tone (0 to 3) from its OSM id. *)

val background : Map_pack.colour
(** The colour of land where nothing is drawn: neutral. The sea is drawn by the
    class ["sea"] (the pieces of geometry/sea), when the database was assembled
    with them. *)
