(** The gestures on the map: drag to pan, wheel, pinch or double click to zoom,
    two fingers or the right button to turn and tilt; and the clicks and long
    presses, for what is on the map.

    They move the camera themselves, and start the motions that follow them
    ({!Motion}). *)

open Js_of_ocaml

type point = float * float
(** CSS pixels, from the top left corner of the canvas. *)

(** What a press on something drawn over the map drags instead of the map. *)
type grip =
  | Handle of (point -> unit)
      (** Follows the pointer; a press on it is no click on the map. *)
  | Line of (point -> point -> unit)
      (** A click on it is one on the map; once the pointer has moved from
          there, the function is given its position, and what it returns then
          follows it. *)

type t = {
  mutable gesturing : bool;  (** Active pointer pan/pinch on the map. *)
  mutable turning : bool;  (** By a gesture in progress. *)
  mutable pitch : float;  (** Wanted; the camera's follows. *)
}

val create : unit -> t

val double_tap_ms : float
(** A finger that taps twice within this time zooms. *)

type actions = {
  redraw : unit -> unit;  (** At the next frame. *)
  on_pan : unit -> unit;  (** The user leaves the place that was followed. *)
  on_view : unit -> unit;
      (** The view is changing; for a turn or a tilt, once it is over. *)
  on_release : unit -> unit;
      (** No pointer holds the map any more: a click ends so too. *)
  on_click : touch:bool -> point -> unit;
  on_long_press : point -> unit;  (** Or a click of the right button. *)
  on_undo : unit -> unit;
      (** The last click was the first of two, or the long press none: the
          finger was moving. *)
  on_hover : point -> unit;  (** The mouse moves, no button pressed. *)
  grip : mouse:bool -> point -> grip option;
      (** What is under a pointer, a mouse or a finger. *)
}
(** What the gestures ask for. *)

val install :
  ?turns:bool ->
  canvas:Dom_html.canvasElement Js.t ->
  cam:Camera.t ->
  motion:Motion.t ->
  t ->
  actions ->
  unit
(** Listens to the canvas, for as long as the page. [turns] (default [true]):
    whether the map can be turned and tilted. When it cannot, a press of the
    right button only is a long press. *)
