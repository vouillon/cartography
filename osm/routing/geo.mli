(** Distances on the sphere, for coordinates in units of 1e-7 degree. *)

val distance_m : int -> int -> int -> int -> float
(** [distance_m lon1 lat1 lon2 lat2]: haversine distance in metres (radius
    6371008.8 m). *)

val length_dm : int list -> int list -> int
(** [length_dm lons lats]: length of the polyline, the sum of {!distance_m} over
    its segments in order, in decimetres, rounded to nearest. *)

val length_dm_arrays : int array -> int array -> int
(** Same as {!length_dm}, directly over arrays. *)

val length_dm_sub : int array -> int array -> len:int -> int
(** Same as {!length_dm_arrays} over the first [len] elements of the arrays. *)
