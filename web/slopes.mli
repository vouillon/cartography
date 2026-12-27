(** The roofs that are not flat: the height and the light of their corners,
    worked out when a chunk is loaded ({!Map_format.Building_height.slope}). *)

type group = {
  first : int;  (** Its first point, in the chunk. *)
  count : int;
  base : float;  (** Metres. *)
  top : float;
  flat : bool;  (** All at the top. *)
}

val corners : get:(int -> float) -> ground:float -> group list -> Bytes.t
(** [get]: the coordinates of the points of the chunk, as they are uploaded.
    [ground]: metres on the ground per unit. Four bytes per point, group after
    group: the part of the way from the base to the top, then the normal (east,
    north, up, from -1 to 1; down instead of up for a face completed by the wall
    under it, that takes its light). Faces turned about the same way are lit as
    a round surface. *)
