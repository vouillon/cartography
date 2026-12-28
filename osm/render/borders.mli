(** The administrative borders at sea are not drawn: they follow the limit of
    the territorial waters, and would double the coast. A border is the outline
    of an area; its edges that a way tagged [maritime=yes] also has are left
    out, and what is left is drawn as lines of the same class and identifier. *)

open Engine

type t
(** The borders with an edge at sea. *)

val none : t

val find : Build.tables -> t
(** Kept for the next call on the same tables. *)

val is_empty : t -> bool

val at_sea :
  t -> cls:int E.t -> osm_type:string E.t -> osm_id:int E.t -> bool E.t
(** Whether the area is to be replaced by its {!lines}. *)

val lines : Build.tables -> t -> Q.t
(** What is left of these borders, with the columns of {!Markings}. None for a
    border wholly at sea. *)

val cut :
  at_sea:(int * int -> int * int -> bool) ->
  int array ->
  int array ->
  int array ->
  (int array * int array * int array) option
(** The runs of edges not at sea of closed rings (longitudes, latitudes, start
    of each ring and end of the last; the closing vertex may be missing), as the
    parts of a line. [None]: no edge at sea. A run goes through the first vertex
    of its ring when the edges on both sides are left. *)
