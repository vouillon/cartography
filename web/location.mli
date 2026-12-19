(** Live user location (GPS fix, accuracy radius, and compass/course direction)
    plus the recenter / follow state machine. *)

open Js_of_ocaml

type t

val create :
  frame:Map_format.Map_pack.frame ->
  cam:Camera.t ->
  on_change:(unit -> unit) ->
  on_center:(lon:float -> lat:float -> min_zoom:float -> unit) ->
  on_toast:(string -> unit) ->
  t
(** Creates the SVG location overlay and location tracker. Does not prompt for
    geolocation permission until {!recenter} is called (or {!start_if_granted}
    sees permission is already granted). *)

val set_button : t -> Dom_html.buttonElement Js.t -> unit
(** Attaches the recenter button so its active/locating state and accuracy
    tooltip stay in sync with GPS state. *)

val start_if_granted : t -> unit
(** Passively starts watching position and compass when geolocation permission
    has already been granted, without centering the camera. *)

val recenter : t -> unit
(** Centers the map on the current location and enables follow mode, requesting
    geolocation (and iOS compass permission) on first use. *)

val on_user_pan : t -> unit
(** Leaves follow mode when the user pans the map manually, while keeping the
    live location marker visible. *)

val update_overlay : t -> unit
(** Updates the SVG marker (position, accuracy circle radius, heading cone) for
    the current camera. Called once per rendered frame. *)

val set_mock :
  t ->
  lon:float ->
  lat:float ->
  accuracy_m:float ->
  heading:float option ->
  unit
(** Sets a synthetic fix (for tests and desktop verification). *)

val clear : t -> unit
(** Clears any active location fix and hides the marker. *)

val hud_line : t -> string list
(** Optional GPS summary line for the debug HUD. *)
