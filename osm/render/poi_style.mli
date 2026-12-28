(** The points of interest of the map (December 12, 2026, first milestone):
    which nodes and areas are drawn as an icon with their name, in which
    category, from which zoom, and the icons, as plain data like {!Label_style}.
    Maps of format 3 only ([osmq render-chunks --format-v3]); a map of format 2
    has none.

    {b Categories.} Each category is a label class of its own (its colour, its
    icon), after the classes of {!Label_style}: class [Label_style.count + c]
    for category [c]. A category belongs to a group, which gives the zoom it
    shows from:
    - group 1, landmarks and major transport: zoom 14 (railway stations,
      airports, hospitals, universities, museums, castles, attractions,
      stadiums, peaks, viewpoints, town halls, monuments);
    - group 2, civic and major everyday places: zoom 15.5 (metro entrances and
      tram stops, bus stations, schools, police, post offices, hotels,
      supermarkets, pharmacies, places of worship, parkings...);
    - group 3, everyday amenities: zoom 17 (restaurants, cafés, bars, banks,
      cash machines, doctors, bus stops, toilets, drinking water, food shops,
      holiday rentals...). Other named shops and offices, street furniture
      (benches, waste baskets, post boxes, defibrillators...), information
      boards, unnamed memorials and the like are not points of interest here.

    {b Attractions.} [tourism=attraction] says that a place is worth a visit,
    not what it is, so it does not give the icon when a more precise category
    matches (Notre-Dame de Paris is a place of worship and an attraction). It
    promotes the place to group 1 instead: a place of worship, theatre, library,
    gallery, manor, tower or memorial that is also an attraction is in a group 1
    twin of its category ([major_theatre]...), with the same icon. A place with
    no other category, or whose category has no twin (a restaurant), is an
    [attraction]. A tree stays a tree.

    {b Names.} A point of interest is drawn with its [name]. Without one, it is
    dropped, but for a few categories drawn as an icon alone ([unnamed]):
    toilets, drinking water, cash machines and public parkings ([access] not
    [private], [customers], [no], [permit], [delivery]) mapped as areas of at
    least 2,500 square metres on the ground (about 100 cars: Luxembourg has
    6,357 unnamed public parking areas, 248 of that size).

    {b Not twice.} A node that is labelled as a place (it has a
    {!Label_style.place_class}) and a named area that is labelled as water, a
    park or a wood ({!Label_style.area_class}) are not points of interest (their
    label is there already).

    {b Order} (the second pass of the placement, {!Map_format.Label_place}): by
    group, then the category's rank in its group (its order in {!categories}),
    then named before unnamed, then the larger areas first (nodes last), then
    type and id: {!priority}; then the house numbers (below). *)

type category = {
  name : string;  (** The label class is ["poi_" ^ name]. *)
  group : int;  (** 1, 2 or 3. *)
  colour : int;  (** [0xRRGGBB], of the text and the icon. *)
  icon : string;  (** A name of {!icons}. *)
  unnamed : bool;  (** Drawn as an icon alone when it has no name. *)
  icon_px : float;
      (** Icon size in CSS pixels (default 15, compact 6.5..12). *)
  icon_halo_px : float;  (** Icon halo width in CSS pixels (default 1.5). *)
}

val categories : category array
val count : int

val index : string -> int
(** The category of a name.
    @raise Not_found *)

val classify : named:bool -> Style.tags -> int
(** The category of an element ([-1]: none), from its tags: the categories its
    tags match ([Some k = v] pairs, and [shop] for the food shops), the one of
    the least group, then of the least index; [-1] when it has no name and the
    category is not drawn unnamed (or a parking not public). *)

val compile :
  keys:Engine.Slice.String_list_codes.codes ->
  values:Engine.Slice.String_list_codes.codes ->
  int ->
  bool
(** A filter on dictionary-coded tag slices: [false] for the rows {!classify}
    surely gives [-1] (no tag of the table), without decoding the row. *)

val compile_classifier :
  keys:Engine.Slice.String_list_codes.codes ->
  values:Engine.Slice.String_list_codes.codes ->
  named:bool ->
  int ->
  int * int
(** Compiled {!classify} over dictionary-coded tag slices without decoding rows
    into [(string * string) list]. Returns [(cat, cat_if_named)] where [cat] is
    identical to [classify ~named] and [cat_if_named] is identical to
    [classify ~named:true]. *)

val compile_tree_detail :
  keys:Engine.Slice.String_list_codes.codes ->
  values:Engine.Slice.String_list_codes.codes ->
  int ->
  int
(** Compiled {!detail} for [tree] rows over dictionary-coded tag slices. *)

val unnamed_parking_m2 : float
(** 2,500. *)

val large_parking : area_m2:float -> lat:int -> bool
(** An area of [area_m2] square Mercator metres at the latitude [lat] (1e-7
    degrees) covers at least {!unnamed_parking_m2} on the ground. *)

val label_text : cat:int -> name:string -> (String.t * string) list -> string
(** Name with elevation for saddles and peaks *)

val group_zoom : int -> float
(** The zoom a group shows from: 14, 15.5, 17. *)

val priority : cat:int -> group:int -> named:bool -> ground_m2:float -> int
(** The order of the placement's second pass (higher first):
    [900,000 - 100,000 group - 1,000 rank], the rank the category's in its
    group, [+ 500] if named, [+ 1,000 log2 (ground_m2 / 1,000)] between 0 and
    6,000 for an area of [ground_m2] square metres on the ground ([0.] for a
    node). A large area passes a few ranks of its group (64,000 square metres:
    six), never a group: the groups' ranges are apart (group 1, 782,000 to
    806,500; group 2, from 669,000 to 706,500; group 3, below 606,500 and above
    the house numbers' 100,000). *)

val detail : cat:int -> (string * string) list -> int
(** Added to the priority of a point of interest: the kind and size of a tree
    ({!Map_format.Trees.code}, below 500: it stays within its category's); the
    rank of a landmark ({!is_landmark}) in its category, below 500 too: the
    elevation of a summit or a pass (a [mountain_pass] before the other
    saddles), what is known of a station or an airport (Wikidata, IATA and ICAO
    codes, number of tags); 0 for any other. *)

(** {1 Landmarks}

    The summits, passes, railway stations and airports show before the other
    points of interest of their group: each from the zoom where it stands clear
    of those of its kind of higher priority ({!Pois.landmarks}). *)

val is_landmark : int -> bool

val first_landmark_zoom : float
(** The least of the zooms of {!landmark_zooms}. *)

val landmark_zooms : cat:int -> detail:int -> float * float
(** Of a landmark of that {!detail}: the least zoom it may show from, however
    isolated, and the zoom it shows from in any case (equal when nothing is
    known of it: the group's). *)

(** {1 Sets of label chunks}

    The points of interest are stored in label chunks of their own, apart from
    the other labels, in two {e label sets} of the last tier: groups 1 and 2,
    loaded with the tier; group 3, loaded from zoom 16.5. The house numbers
    ({!Label_style}, zoom 17) are in the second set too (December 15, 2026):
    placed in the second pass after every point of interest (their priority,
    100,000, is below every point of interest's), so a house number never takes
    the room of a point of interest. The other label chunks are those of a map
    without points of interest, but the last tier's, which lack the house
    numbers. After these two, one set per earlier tier reaching past
    {!first_landmark_zoom} holds again the landmarks that show at the zooms of
    that tier. *)

val set_count : int

val set_of_zoom : float -> int
(** The set of a point of interest of that [min_zoom]: 0 below 17, else 1. *)

val set_bounds : int -> float * float
(** The [min_zoom] of the rows of a set: \[lo, hi). *)

val set_load_zoom : int -> float
(** The zoom a set is loaded from: 0 and 16.5. *)

(** {1 Classes and icons} *)

val styles : unit -> Map_format.Map_labels.style array
(** The label classes of the categories, in order. *)

val icons : (string * (float * float * float * float) * string) array
(** Name, view box (min x, min y, width, height) and SVG path data of each icon:
    Maki and Temaki (CC0 1.0), see poi_icons.tsv. *)

val icon_index : string -> int
(** @raise Not_found *)

val icon_px : float
(** The side of an icon on the map, CSS pixels: 15. *)

val icon_halo_px : float
(** Its halo: 1.5. *)

val gap_px : float
(** Between the icon and its text: 1. *)

val class_icons : unit -> int array
(** The icon of each category (index into {!icons}). *)

val manifest_icons : unit -> Map_format.Map_manifest.icon array * int array
(** Deduplicated manifest icons (one per [(icon, icon_px)] pair used by
    {!categories}) and the manifest icon index of each category. *)

val reach_px : cat:int -> text:string -> float * float
(** How far a point of interest's icon and text may reach from its anchor, CSS
    pixels, on each axis (a guess from the text's length, as {!Labels.reach}).
*)
