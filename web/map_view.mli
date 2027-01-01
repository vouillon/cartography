(** A map without an interface, for an application.

    The map draws the ground, its names, the routes, and moves under the
    fingers. Panels, buttons and drawings over the map belong to the
    application. The map stays flat, with the north up.

    The application must show "© OpenStreetMap contributors", with a link to
    https://www.openstreetmap.org/copyright: the map does not.

    The records that only the map makes are [private]: they may have other
    fields later, so their patterns should end with [; _]. *)

open Js_of_ocaml

type position = { lon : float; lat : float }
(** Degrees, WGS 84. *)

type insets = { top : float; right : float; bottom : float; left : float }
(** The part of the map covered by the interface, in CSS pixels. *)

type theme = Map_format.Map_theme.t =
  | General
  | Outdoor  (** With the marked hiking routes. *)
  | Cycling  (** With the marked cycle routes. *)
  | Dark
  | Calm  (** Quiet colours, and fewer places: routes and markers stand out. *)
  | Calm_dark

type font = { regular : string list; bold : string list }
(** The addresses of the files of a font, by weight: several when each has a
    part of the characters. Its letters and digits must be at least 0.18 em
    wide. *)

type t

val create :
  ?font:font ->
  ?icon_scale:float ->
  ?insets:insets ->
  data:string ->
  assets:string ->
  theme:theme ->
  centre:position ->
  zoom:float ->
  Dom_html.divElement Js.t ->
  t Promise.t
(** [create ~data ~assets ~theme ~centre ~zoom container] fills the [container]
    with a map and follows its size. The [centre] is that of the part that is
    not covered by the [insets], which are null by default.

    [data] is the address of the manifest of the map, ["https://.../idf.map"]
    for example. The other files of the map, and those of the road network, are
    next to it, with the names they were built with: they refer to each other.
    [assets] is the address of the directory of the programs of the engine: what
    the package installs in [share/cartography]. They must come from the origin
    of the page, because a browser does not start a worker from another one.

    [font] is that of the names. The fonts of the system replace it for the
    characters that it does not have, and when it cannot be fetched.
    [icon_scale] is the size of the icons of the places, relative to that of the
    map.

    The promise is resolved once the map can be moved, and rejected when it
    cannot be shown (no WebGL2, no data, no programs): nothing is then left in
    the container. The container must have a CSS [position] and a size. It can
    be put in another page without any effect on the map. Once it has the focus,
    by a press or the tab key, the arrow keys move the map, [+] and [-] zoom. A
    map is never freed: create only one, and move it from page to page.

    Each of {!on_view}, {!on_tap} and {!on_long_press} replaces the function
    given before. *)

val set_theme : t -> theme -> unit

(** {1 View} *)

type view = private {
  centre : position;
  zoom : float;  (** Web Mercator zoom level, for 256 pixel tiles. *)
  south_west : position;
  north_east : position;
}
(** The centre and the corners are those of the part that is not covered. *)

val view : t -> view

val on_view : t -> (view -> unit) -> unit
(** Called when the map stops moving, first where it was created, after
    {!set_insets} and when the size of the container changes. *)

val set_insets : t -> insets -> unit
(** Does not move the map, but changes its {!type-view}. The other functions of
    this section work in the part that is not covered. *)

val fly_to : t -> ?zoom:float -> position -> unit
(** The zoom does not change by default. From afar, the map jumps there. *)

val fit : t -> position list -> unit
(** Shows all these positions, as close as possible up to zoom 17. *)

val zoom_by : t -> float -> unit
(** By this number of zoom levels, negative to see more. *)

(** {1 What the user touches} *)

type element = Node | Way | Relation

type osm_id = { element : element; id : int64 }
(** An object of OpenStreetMap. *)

type place = private { osm : osm_id; name : string; at : position }

type target =
  | Place of place
  | Alternative of int
      (** Its rank, from 0 for the second path of the last {!show_routes}. *)
  | Ground of position

val on_tap : t -> (target -> unit) -> unit
(** Called 0.3 s after the tap, if it is not the first of two: these zoom. *)

val on_long_press : t -> (position -> unit) -> unit
(** Or the right button of a mouse. *)

(** {1 What the application adds} *)

val set_markers : t -> (position * Dom_html.element Js.t) list -> unit
(** Elements that follow their position, by the middle of their bottom edge.
    They replace the former ones; an element that stays is not rebuilt. They
    keep their clicks, but a drag from them moves the map, a pinch or the wheel
    zooms: no field to edit there, nor anything that scrolls. The map sets their
    CSS [position], [top], [left], [transform] and [pointer-events]. *)

val hide_names : t -> osm_id list -> unit
(** Draws neither the names nor the icons of these objects, because markers
    already show them: they cannot be touched either. They replace the former
    ones, which are drawn again. *)

(** {1 Routes} *)

type cycling_style = Fast | Balanced | Quiet
type profile = Foot | Bicycle of cycling_style | Car

type route = private {
  duration : float;  (** Seconds. *)
  length : float;  (** Metres. *)
  path : position array;
}

type itinerary = private {
  route : route;
  alternatives : route list;  (** At most two. *)
}

type failure =
  | No_route
  | Outside_map  (** One of the positions is not within its bounds. *)
  | Data_unavailable
      (** It cannot be fetched, and the next call tries again; or it does not
          have this profile. *)

val itinerary :
  t ->
  profile ->
  origin:position ->
  destination:position ->
  (itinerary, failure) result Promise.t
(** The recommended route and its alternatives. Computed in the browser, without
    drawing anything: the application asks for several profiles to compare them.

    The path starts and ends on the nearest roads. *)

val show_routes : t -> position array list -> unit
(** Draws the first path over the others, two at most, instead of the former
    ones: those of an {!type-itinerary}, or of any other source. [[]] draws
    nothing, nor does a path of one position, which keeps its rank. When the
    user prefers an {!Alternative}, the application calls this function again
    with this one first: the map does not remember any choice. *)

type line_colours = { inside : int; edge : int }
(** [0xRRGGBB]. *)

type route_colours = { first : line_colours; others : line_colours }
(** Of the route, and of its alternatives. *)

val set_route_colours : t -> route_colours -> unit
(** At first, the route is violet and its alternatives grey: to be seen on any
    {!type-theme}. The arrows on the route are always white. *)
