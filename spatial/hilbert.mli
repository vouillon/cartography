(** Hilbert curve keys.

    Nearby keys are nearby points, so sorting features by the key of a
    representative point gives a spatially coherent order. *)

val key : order:int -> int -> int -> int
(** [key ~order x y] is the position of [(x, y)] along the Hilbert curve filling
    the square [\[0, 2{^order})²]. [order] is at most 31, so keys fit in 62
    bits. *)

val key_reference : order:int -> int -> int -> int
(** {!key} computed one level at a time, as before it read a table: for tests.
*)

val coords : order:int -> int -> int * int
(** The inverse of {!key}. *)

val of_lon_lat : int -> int -> int
(** The key of a point given as longitude and latitude in units of 10{^ -7}
    degree (the OSM fixed-point coordinates), on a curve of order 31.
    Coordinates outside [[-180°, 180°] × [-90°, 90°]] are clamped to the
    boundary. *)

val of_mercator : float -> float -> int
(** The key of a point given in Web Mercator metres (EPSG:3857, sphere of radius
    6,378,137 m), on a curve of order 31 filling the square world
    [[-pi R, pi R]²]: its cells are squares on the screen at every latitude (1.9
    cm of Mercator plane), where those of {!of_lon_lat} are 2 x 10{^ -7} degree
    of longitude by 10{^ -7} of latitude, [2 cos lat] times as wide as tall on a
    Mercator screen. A coordinate outside the square (a latitude beyond
    +-85.0511 degrees) is clamped to its edge. *)

val expr : int Engine.E.t -> int Engine.E.t -> int Engine.E.t
(** {!of_lon_lat} as an expression, named ["hilbert"] in plans. *)
