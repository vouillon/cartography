(** A GPX track opened by the user (one at a time): its line on the map, its
    waypoints, and a panel with its length, climb and elevation profile. Kept in
    the browser until removed, so that a reload does not lose it. *)

open Js_of_ocaml

type t

val create :
  cam:Camera.t ->
  frame:Map_format.Map_pack.frame ->
  overlays:Overlay.t ->
  keep:bool ->
  fit:(panel:Dom_html.element Js.t -> float * float * float * float -> unit) ->
  lookup:(fx:float -> fy:float -> (float * int) option) ->
  on_open:(unit -> unit) ->
  request:(unit -> unit) ->
  toast:(string -> unit) ->
  t
(** [keep]: restore the track of the last visit, and keep the next. [fit]: shows
    these bounds beside the panel. [lookup]: the terrain's height, for a file
    without heights. [on_open]: the panel opens. *)

val choose_file : t -> unit
(** The browser's file dialog. *)

val close : t -> unit
(** The panel only: the track stays on the map. *)

val pick :
  t -> float * float -> [ `Track | `Waypoint of string * float * float ] option
(** What is at a point of the screen; a waypoint's name, longitude, latitude. *)

val show : t -> unit
(** Opens the panel. *)

val refresh : t -> unit
(** The terrain in memory changed. *)

val update : t -> unit
(** Each frame. *)

val export :
  name:string ->
  frame:Map_format.Map_pack.frame ->
  height:(fx:float -> fy:float -> float option) ->
  (float * float) list ->
  unit
(** Downloads a line (frame coordinates) as a GPX file. *)
