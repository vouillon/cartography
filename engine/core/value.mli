(** Dynamically typed values, for printing and for tests. *)

type t =
  | Null
  | Int of int
  | Float of float
  | Bool of bool
  | String of string
  | List of t list

val of_typed : 'a Type.t -> 'a -> t

val compare : t -> t -> int
(** The engine's order: [Null] first, then as {!Type.compare}. *)

val to_string : t -> string
