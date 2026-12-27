(** Where the ground is read for each building, in the view tilted: at one
    place, near its middle, so that its roof is level on a slope. The parts of a
    building and the faces of its roof have the same place, those of a row of
    houses their own. Worked out when a chunk is loaded. *)

type kind =
  | Whole  (** A building without parts. *)
  | Standing  (** A part on the ground. *)
  | Raised  (** A part above the ground, or a roof that is not flat. *)
  | Face  (** The face of such a roof. *)

type group = { first : int; count : int; kind : kind }

val unit_ : float
(** 0.25: of the places, in the units of the points. *)

val places : get:(int -> float) -> group list -> Bytes.t
(** [get]: the coordinates of the points of the chunk. For each point, group
    after group, the place of its building: two signed 16-bit integers, times
    {!unit_}. *)
