(** Hilbert curve keys.

    Nearby keys are nearby points, so sorting features by the key of a representative
    point gives a spatially coherent order. *)

val key : order:int -> int -> int -> int
(** [key ~order x y] is the position of [(x, y)] along the Hilbert curve filling the
    square [\[0, 2{^order})²]. [order] is at most 31, so keys fit in 62 bits. *)

val key_reference : order:int -> int -> int -> int
(** {!key} computed one level at a time, as before it read a table: for tests. *)

val coords : order:int -> int -> int * int
(** The inverse of {!key}. *)

val of_lon_lat : int -> int -> int
(** The key of a point given as longitude and latitude in units of 10{^ -7} degree (the
    OSM fixed-point coordinates), on a curve of order 31. *)

val expr : int Engine.E.t -> int Engine.E.t -> int Engine.E.t
(** {!of_lon_lat} as an expression, named ["hilbert"] in plans. *)
