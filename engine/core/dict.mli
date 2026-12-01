(** String dictionaries: the storage of [string] columns.

    A dictionary maps each distinct string to a dense code. It only grows, so a code, once
    given, stays valid. Codes carry no order: comparing two strings for order always
    compares the strings. Two columns can compare codes for equality only when they share
    the same dictionary. *)

type t

val create : unit -> t

val add : t -> string -> int
(** The code of the string, adding it if needed. *)

val find : t -> string -> int option

val get : t -> int -> string
(** @raise Invalid_argument if the code is not in the dictionary. *)

val size : t -> int
