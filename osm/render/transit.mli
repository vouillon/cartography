(** The metro, light rail and tram lines of a map, from the route relations
    ([base/rel_tags], [base/rel_members]) and the ways of [geometry/lines], each
    with its reference and colour. Written beside the map, and drawn over it by
    the client on demand. *)

open Engine

type mode = Metro | Light_rail | Tram

type line = {
  mode : mode;
  label : string;  (** Its [ref], or its name; may be empty. *)
  colour : (int * int * int) option;
  paths : (int * int) array list;
      (** Longitude and latitude in 1e-7 degree; every track once. *)
  ends : (int * int) list;  (** Of its longer routes. *)
}

val parse_colour : string -> (int * int * int) option
(** [#rgb], [#rrggbb] or one of the basic colour names. *)

val extract : Db.t -> Build.tables -> line list

val write_json : Db.t -> Build.tables -> string -> int
(** [{"version":1,"lines":[{"mode":0..2,"ref":..,"colour":"#rrggbb"
     or"","ends":[lon,lat,...],"paths":[[lon,lat,dlon,dlat,...]...]}...]}], in
    1e-5 degree; returns the number of lines. Without any, no file is written,
    and an older one is removed. *)
