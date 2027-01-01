(** Elements over the map that keep their clicks: a drag that starts on them, a
    pinch with a finger on them, or the wheel, is for the map. *)

open Js_of_ocaml

val install :
  Dom_html.divElement Js.t ->
  canvas:Dom_html.canvasElement Js.t ->
  motion:Motion.t ->
  unit
(** The first argument contains these elements; the other ones are those of
    {!Gestures.install}. Listens to them and to the window, for as long as the
    page. Not for an element that needs to be dragged or scrolled itself, or
    whose text is selected. *)
