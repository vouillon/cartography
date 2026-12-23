(** The height of a building, in the bucket of its features in the last tier:
    the client gives each building a shadow of its length, on the ground and on
    lower roofs. *)

val levels : int
(** 8: 0 when the height is not known, else 1 (a ground floor) to 7 (a tower).
*)

val level : float -> int
(** The level of a height in metres. *)

val of_tags : height:string option -> storeys:string option -> int
(** From the values of [height] (metres, a unit may follow) or else of
    [building:levels]; 0 when neither can be read. *)

val shadow : int -> float
(** The length of the shadow at a level from 1, in shadows of an ordinary house
    (level 2: 1). It grows more slowly than the height: the shadow of a tower
    must not hide the streets around it. *)
