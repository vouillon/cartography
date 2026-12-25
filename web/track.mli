(** The GPX traces opened by the user: their lines and waypoints on the map,
    each in its colour, a list to show, hide and delete them, and a panel with
    the length, climb and elevation profile of one. Kept in the browser
    ({!Trace_store}) until deleted. *)

open Js_of_ocaml

type t
type trace

val create :
  marks:Marks.t ->
  cam:Camera.t ->
  frame:Map_format.Map_pack.frame ->
  overlays:Overlay.t ->
  keep:bool ->
  fit:(?panel:Dom_html.element Js.t -> float * float * float * float -> unit) ->
  lookup:(fx:float -> fy:float -> (float * int) option) ->
  on_open:(unit -> unit) ->
  request:(unit -> unit) ->
  toast:(string -> unit) ->
  t
(** [keep]: restore the traces of the last visit, keep the next ones, and take
    the files that other apps give. [fit]: shows these bounds (beside the
    panel). [lookup]: the terrain's height, for a file without heights.
    [on_open]: the panel opens. *)

val open_list : t -> unit
(** The list of the traces, where files are added. *)

val close : t -> unit
(** The panel only: the trace stays on the map. *)

val shrink : t -> unit
(** The panel to its main lines, on a phone ({!Sheet}). *)

val pick :
  t ->
  float * float ->
  [ `Track of trace | `Waypoint of string * float * float ] option
(** What is at a point of the screen; a waypoint's name, longitude, latitude. *)

val show : t -> trace -> unit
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
