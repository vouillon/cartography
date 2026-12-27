(** The height of a building, in the bucket of its features in the last tier:
    the client gives each building a shadow of its length, on the ground and on
    lower roofs. *)

val levels : int
(** 8: 0 when the height is not known, else 1 (a ground floor) to 7 (a tower).
*)

val level : float -> int
(** The level of a height in metres. *)

val number : string -> float option
(** The number at the start, below 1000. *)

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

val metres : int -> float
(** The height a building is drawn with in 3D, from the level 1. *)

(** {1 The parts of a building}

    A building whose parts are mapped ([building:part]) is drawn flat as any
    other, but with its height the parts are, each from its base to its top. *)

val with_parts : string -> string
(** The class of the buildings of this class drawn by their parts. *)

val has_parts : string -> bool
(** Whether a class is one of those. *)

val part_classes : string list
(** Those of the parts, by the height of their base, and of their slopes. *)

val heights : float array
(** From 0: those of the bases and the tops of the parts, by level. *)

val nearest : float -> int
(** The level nearest to a height, from 1. *)

val part_levels : base:float -> top:float -> int * int
(** The levels of the base and the top of a part from its heights in metres. *)

val part_of_levels : ?glass:bool -> int * int -> string * int
(** The class and the bucket of a part. Those of glass may start a level lower.
*)

val glass : string -> string
(** The class of the parts of glass, from that of a part or a slope. *)

val is_glass : string -> bool

type metal = Gold | Copper

val of_metal : metal -> string -> string
(** The class of the slopes of a roof of this metal; others, and those above 115
    metres, are unchanged. *)

val metal : string -> metal option

val hidden_part : string
(** The class of a part that is all slopes, not drawn itself. *)

val slope : piece:int -> level:int -> string * int
(** The class and the bucket of a piece of a roof that is not flat, between the
    heights [level - 1] and [level]. Its first edge is its low one, along the
    slope's level: the height of the others follows from their distance to it,
    the furthest being at the top. *)

val open_slope : level:int -> string * int
(** The same for the whole level of a slope that has no walls under it
    ([wall=no]). *)

val is_open : string -> bool

val piece : n:int -> int -> int
(** [piece ~n i]: the [i]-th part of a level cut in [n]: 1, 2 or 4. *)

val filling : int
(** The piece of a flat block hidden inside a slope, for its walls. *)

val slope_piece : string -> int option
(** From the class. *)

val part_extent : cls:string -> bucket:int -> (float * float) option
(** The base and the top of a part; [None] for the other classes. *)

val flat_class : string -> string
(** The class whose colours it has. *)
