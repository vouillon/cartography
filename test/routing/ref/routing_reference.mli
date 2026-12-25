(** Naive reference implementation of the routing graph extraction rules. *)

type edge = {
  way : int;
  source : int;  (** OSM node id *)
  target : int;  (** OSM node id *)
  length_dm : int;
  shape : (int * int) list;
      (** (lon, lat) in 1e-7 degree, source first, target last *)
  times : (int option * int option) array;
      (** The costs by car, by bicycle, on foot, by bicycle (fast), by bicycle
          (safe): (forward = source->target, backward), deciseconds; None =
          closed. *)
}

type graph = {
  vertices : (int * int * int) list;
      (** (OSM node id, lon, lat), any order, each node once *)
  edges : edge list;  (** any order *)
}

type node = { id : int; lon : int; lat : int; tags : (string * string) list }

type way = {
  wid : int;
  refs : int list;
  wtags : (string * string) list;
  signed : bool;  (** In a relation [route=bicycle]. *)
}

val of_elements :
  ?height:(lon:int -> lat:int -> float) ->
  nodes:node list ->
  ways:way list ->
  unit ->
  graph
(** The rules applied to these elements (nodes and ways in any order; a ref to
    an id not in [nodes] is an unlocated node). [height]: metres at a place
    (1e-7 degree), nan if unknown; without it, the ground is flat. *)

val of_pbf : ?height:(lon:int -> lat:int -> float) -> string -> graph
(** [of_elements] on every node and way of the file. *)

val profile_speeds : (string * string) list -> (int option * int option) array
(** Per profile (car, bicycle, foot): the way's (forward, backward) speeds in
    tenths of km/h, for unit tests. *)

val way_stress : signed:bool -> (string * string) list -> forward:bool -> int
(** What cyclists would give not to ride there, in percent of the time. *)

val node_blocks : (string * string) list -> bool array
(** Per profile: whether a node with these tags blocks it. *)

val parse_maxspeed : string -> int option

(** {1 Turn restrictions} *)

type relation = {
  rid : int;
  rtags : (string * string) list;
  members : (string * int * string) list;
      (** ["node"], ["way"] or ["relation"]; id; role. *)
}

type driven = int * (int * int) list
(** An edge as a car follows it: its way, and its points from the first it
    passes to the last. *)

type restriction = { relation : int; only : bool; turn : driven list }

val turn_restrictions : relations:relation list -> graph -> restriction list
(** Sorted. *)

val relations_of_pbf : string -> relation list
(** Those of [type=restriction] of the file. *)
