(** The font of the names: the same on the page and in the worker that measures
    and draws them. *)

val css : Map_format.Map_labels.style -> dpr:float -> string
(** That of a 2D context. *)
