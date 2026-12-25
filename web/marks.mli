(** The marks at a point of the map, above the labels: the position, the stars
    of the favourites, the pin, the numbers of the metro lines. Drawn in the
    canvas, not by elements of the page: these are shown with its frames, that
    Chrome on Android holds to 60 a second ({!Frame_clock}), and could be a
    frame away from the map. *)

open Js_of_ocaml

type t

type image
(** A picture, drawn once by the 2D canvas for each [devicePixelRatio]. *)

val create : Gl.ctx -> Camera.t -> request:(unit -> unit) -> t
(** [request]: another frame. With [hud=0] in the URL, nothing is shown. *)

val hidden : bool
(** With [hud=0] in the URL. *)

val dark : unit -> bool
(** The page is in its dark theme. *)

val changed : t -> unit
(** Something moved other than the camera: another frame. *)

val image :
  left:float ->
  top:float ->
  right:float ->
  bottom:float ->
  (Dom_html.canvasRenderingContext2D Js.t -> dpr:float -> unit) ->
  image
(** The function draws in CSS pixels around the origin, which is put at the
    point; the bounds include the shadow. *)

val free : image -> unit
(** Releases the GPU texture cached for an image, if any. *)

val shadow :
  Dom_html.canvasRenderingContext2D Js.t ->
  dpr:float ->
  dy:float ->
  sigma:float ->
  float ->
  unit
(** The shadow of what is drawn next: black, of the opacity given (0 for none),
    as [drop-shadow(0 dy sigma)]. *)

type path

val path : string -> path
(** Of the [d] of an SVG path. *)

val stroke : Dom_html.canvasRenderingContext2D Js.t -> path -> unit
val fill : Dom_html.canvasRenderingContext2D Js.t -> path -> unit

val put : t -> image -> ?angle:float -> x:float -> y:float -> unit -> unit
(** At a point of the screen (CSS pixels), turned clockwise by [angle] degrees,
    in the next {!draw}: above those put before. *)

val disc :
  t ->
  fill:Map_format.Map_pack.colour ->
  stroke:Map_format.Map_pack.colour ->
  width:float ->
  x:float ->
  y:float ->
  float ->
  unit
(** A disc of that radius, with its outline. *)

val draw : t -> unit
(** On the screen, and forgets them. *)
