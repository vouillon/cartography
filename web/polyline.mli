(** Lines on the map. *)

type t = { points : int; point : int -> float * float }
(** The number of its points, and each of them. *)

val nearest : t -> float * float -> within:float -> (int * float) option
(** The point ending the segment nearest to this one, and its distance: less
    than [within]. *)
