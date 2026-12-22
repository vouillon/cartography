(** The places a map can be searched for (cities to hamlets, neighbourhoods,
    railway stations), from the named nodes of [geometry/points], each with the
    administrative area it is in. Written beside the map, and read by the client
    when the search opens. *)

type kind = City | Town | Village | Suburb | Station | Hamlet | Neighbourhood

type place = {
  name : string;
  lon : float;
  lat : float;
  kind : kind;
  population : int;  (** 0: unknown. *)
  area : string;
      (** The department (admin_level 6) or else the region (4) around it; empty
          if none. *)
}

val extract : Build.tables -> place list
(** The most important first: by kind, then population. *)

val write_json : Build.tables -> string -> int
(** [{"version":1,"areas":[name...],"places":[[name,lon,lat,kind,area]...]}],
    [kind] being the rank of the constructor and [area] an index or -1; returns
    the number of places. *)
