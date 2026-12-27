(** What the access tags of a way or of a node say, for the routing profiles and
    for the drawing of the private ways: one rule, so that the map shows as
    closed what the routes avoid. *)

val is_denied : string -> bool
(** A known denial: [no], [private], [agricultural], [forestry], [emergency],
    [psv], [military], [delivery]. *)

val is_allowed : string -> bool
(** A known permission: [yes], [permissive], [designated], [destination],
    [customers], [official], [permit]. *)

val denied_values : string list

val decision : ('k -> string option) -> 'k list -> bool option
(** [decision find keys]: the first of [keys] (most specific first) with a known
    value decides: [Some true] allowed, [Some false] denied, [None] undecided.
*)

(** {1 The keys of each mode, most specific first} *)

val car : string list
val bicycle : string list
val foot : string list
