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

val buckets : int
(** 16, the most a map file can hold: a level, and a tone, so that the roofs of
    a block are not all of one colour. Most heights are not known (95% of the
    buildings of Île-de-France): 4 tones there, 2 for the levels 1 to 5, 1 for
    the last two. *)

val bucket : level:int -> tone:int -> int
(** [tone]: from 0 to 3. The buckets 0 to 7 are the levels, as in the maps made
    before the tones. *)

val level_of_bucket : int -> int

val shade_of_bucket : int -> float
(** From -1. (the darkest roof) to 1. (the lightest). *)

val shadow : int -> float
(** The length of the shadow at a level from 1, in shadows of an ordinary house
    (level 2: 1). It grows more slowly than the height: the shadow of a tower
    must not hide the streets around it. *)
