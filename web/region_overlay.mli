(** The regions kept for offline use, tinted and outlined over the map at low
    zoom (an SVG element above the canvas, moved with the camera). Fully shown
    up to z8.5, then fading out until z9.5: closer, a region fills the view. *)

type t

type shape = (float * float) array list
(** The rings of a region, holes included, in frame coordinates. *)

val create : unit -> t
val set_regions : t -> shape list -> unit

val update : t -> Camera.t -> unit
(** Each frame, and after {!set_regions}. *)
