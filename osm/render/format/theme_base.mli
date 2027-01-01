(** What the themes share. *)

val hex : ?a:float -> int -> Map_pack.colour
(** [0xRRGGBB]; opaque unless [a] says otherwise. *)

val road_of_lanes : string -> string
(** The class of a road, from that of its lanes or of one of them. *)
