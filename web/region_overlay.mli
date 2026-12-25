(** The regions kept for offline use, tinted and outlined over the map at low
    zoom, in the canvas. Fully shown up to z8.5, then fading out until z9.5:
    closer, a region fills the view. *)

type t

type shape = (float * float) array list
(** The rings of a region, holes included, in frame coordinates. *)

val create : Gl.ctx -> Line_program.t -> request:(unit -> unit) -> t
(** [request]: another frame. *)

val set_regions : t -> shape list -> unit

val prepare : t -> Camera.t -> unit
(** Each frame, before anything is drawn on the screen (a phone would have to
    save it): their coverage, in a target of its own. *)

val draw : t -> dark:bool -> unit
(** What was prepared, on the screen. *)
