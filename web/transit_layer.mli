(** The metro, light rail and tram lines of the map ([<stem>.transit.json],
    written by [osmq render-chunks] or [osmq map-extras]), each in its own
    colour with its number at its ends. Hidden unless chosen; the file is read
    the first time they are shown. *)

type t

val create :
  cam:Camera.t ->
  frame:Map_format.Map_pack.frame ->
  overlays:Overlay.t ->
  map_url:string ->
  request:(unit -> unit) ->
  toast:(string -> unit) ->
  t

val visible : t -> bool
val set_visible : t -> bool -> unit

val when_available : t -> (unit -> unit) -> unit
(** Calls back once if the map has such a file. *)

val update : t -> Marks.t -> unit
(** Each frame: also puts the numbers of the lines. *)
