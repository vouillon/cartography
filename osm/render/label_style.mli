(** The label classes of the map (M9): what gets a label, how it is drawn and
    from which zoom, as plain data, like {!Style} for the geometry. Exported to
    the manifest ({!Map_format.Map_labels.style}), so the client has no style of
    its own.

    {b Places} (nodes with [place] and [name]): country, state, city, town,
    village, suburb, hamlet, neighbourhood, locality, island; capitals
    ([capital=yes] or [2]) show earlier. {b Areas} with a [name]: water (the
    {!Style} class ["water"]) and parks and woods (["park"], ["wood"]), at a
    point inside (pole of inaccessibility), from the zoom at which they are
    large enough. {b Lines}: named roads (by {!Style} class; motorways and
    trunks by [ref] when they have one, else [name]), rivers, canals and
    streams, along the road.

    {b Density} (M9, second round): a place label of a class with a [floor_zoom]
    below its [min_zoom] appears from the zoom at which no place label of higher
    priority shown at that zoom is closer than a fixed distance in pixels
    ({!Labels.isolation_px}), but never before [floor_zoom] nor after
    [min_zoom]: an isolated village shows from zoom 9, villages in a dense
    region from 12 as before. So density is decided per label at build time, by
    rank among its neighbours, and a label never comes and goes as the zoom
    moves (it is shown from one zoom up).

    Priorities (higher placed first): places above roads above rivers above
    areas, by class, then within a class by population (places), length (lines)
    or area (areas). *)

type kind = Place | Area | Road | Waterway

type t = {
  style : Map_format.Map_labels.style;
  kind : kind;
  min_zoom : float;
      (** Default, and the latest zoom a place of the class appears at; areas
          compute theirs from their size. *)
  floor_zoom : float;
      (** Places: the earliest zoom (see Density); others: [min_zoom]. *)
  max_zoom : float;  (** [infinity]: none. *)
  base : int;  (** Priority of the class; labels add at most 99,999. *)
}

val classes : t array
(** A label class is its index. *)

val count : int

val index : string -> int
(** @raise Not_found *)

val route_signs : (int * bool * int) list
(** The classes of the signs of marked routes: the class, whether of cycle
    routes, the greatest rank of their networks ({!Map_format.Route_sign.rank}).
*)

val styles : unit -> Map_format.Map_labels.style array

val place_class : Style.tags -> int option
(** The class of a node's place label, from its tags ([place], [name]). *)

val area_class : int -> int option
(** The label class of an area of a {!Style} class (water, parks, woods). *)

val line_class : int -> int option
(** The label class of a line of a {!Style} class (roads, rivers, streams).
    [None] for the classes of roads in tunnels (["tunnel_major"],
    ["tunnel_minor"]), whose label class depends on the road: see
    {!line_label_class}. *)

val line_label_class : Style.tags -> int option
(** The label class of a line from its tags: {!line_class} of its {!Style}
    class, except for a road in a tunnel, which gets the label class of a road
    of the same [highway] value outside a tunnel (a tunnelled [primary] is a
    [road_primary], not a [road_major]). *)

val compile_line_class :
  keys:Engine.Slice.String_list_codes.codes ->
  values:Engine.Slice.String_list_codes.codes ->
  int ->
  int ->
  int
(** [compile_line_class ~keys ~values sc row]: {!line_label_class} over
    dictionary-coded tag slices, given the {!Style} class [sc] of the row; [-1]
    for none. Zero-allocation; looks at the row's tags for the tunnel classes
    only. *)

val text : ?lang:string -> cls:int -> Style.tags -> string option
(** The text of a label of class [cls] for an element's tags. A name is
    [name:<lang>] when [~lang] is given and the tag present, else [name], else
    [int_name]. By class: house numbers [addr:housenumber]; motorway junctions
    [ref] first, then the name; major roads ([road_major]): motorways
    ([highway=motorway] or [motorway_link]) [ref] first, then the name, others
    (trunks) the name first, then [ref]; primary, secondary and tertiary roads
    the name, else [ref]; other classes the name only. [None] when empty or not
    valid UTF-8. Leading and trailing blanks removed; [;]-separated refs keep
    their first value. *)

val compile_text :
  lang:string option ->
  keys:Engine.Slice.String_list_codes.codes ->
  values:Engine.Slice.String_list_codes.codes ->
  cls:int ->
  int ->
  string option
(** Zero-allocation {!text} over dictionary-coded tag slices (apply it to
    [~lang ~keys ~values] once per batch). *)

val shield_class : Style.tags -> int option
(** The road [ref] shield label class ([ref_motorway], [ref_trunk],
    [ref_primary], [ref_secondary]) for a highway way, or [None]. *)

val shield_text : Style.tags -> string option
(** The first cleaned [ref] value suitable for a road shield (non-empty valid
    UTF-8, at most 12 code points), or [None]. *)

val compile_shield :
  keys:Engine.Slice.String_list_codes.codes ->
  values:Engine.Slice.String_list_codes.codes ->
  int ->
  int ->
  (int * string) option
(** [compile_shield ~keys ~values sc row]: zero-allocation road shield
    [(cls, ref_text)] for a classified line row, or [None]. *)

val compile_name :
  lang:string option ->
  keys:Engine.Slice.String_list_codes.codes ->
  values:Engine.Slice.String_list_codes.codes ->
  int ->
  string option
(** Zero-allocation name lookup ([name:<lang>], [name], [int_name]) without
    [ref] fallback, used alongside road shields. *)

val place_priority : cls:int -> Style.tags -> int
(** The base of the class plus a population term (and a capital bonus). *)

val place_min_zoom : cls:int -> Style.tags -> float
(** Capitals of cities show from zoom 4 instead of the class's 6. *)

val place_floor_zoom : cls:int -> Style.tags -> float
(** The class's [floor_zoom] (3 for capitals of cities). *)

val area_min_zoom : cls:int -> area_m2:float -> float
(** The zoom from which an area of [area_m2] square Mercator metres is at least
    80 by 80 pixels (6,400 square pixels), never below the class's minimum. *)

val size_priority : cls:int -> float -> int
(** The base plus a term growing with a size ([log2] of a length in metres or of
    an area in square metres), below 99,999. *)
