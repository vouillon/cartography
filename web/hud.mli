(** The overlay in the top left corner: zoom, frame time, draw calls, counts,
    errors. *)

type t

val create : unit -> t
(** Appends it to the page (hidden by default). *)

val set_visible : t -> bool -> unit
(** Shows or hides the HUD element. *)

val record_frame : t -> float -> unit
(** The time of one frame, in milliseconds (CPU time to issue it). *)

val average_ms : t -> float
(** Over the last 60 frames (or fewer). *)

val frames : t -> int

val show :
  ?lines:string list -> t -> zoom:float -> Renderer.stats -> info:string -> unit
(** Also lists [lines] (routing) and the errors recorded by {!Gl}. *)

val show_errors : t -> unit
(** Only the errors recorded by {!Gl.report} (when the map could not start). *)
