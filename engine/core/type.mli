(** Logical column types.

    A logical type says what a value means, not how it is stored: an [int]
    column may be stored with any width, a [string] column is always
    dictionary-encoded. The type parameter is the OCaml type of one value. *)

type _ t =
  | Int : int t  (** 63-bit OCaml integers. *)
  | Float : float t
  | Bool : bool t
  | String : string t
  | List : 'a t -> 'a list t  (** Lists of non-null elements. *)

type any = Any : 'a t -> any
type ('a, 'b) eq = ('a, 'b) Stdlib.Type.eq = Equal : ('a, 'a) eq

val equal : 'a t -> 'b t -> ('a, 'b) eq option
(** [equal a b] is [Some Equal] when [a] and [b] are the same type. *)

val to_string : _ t -> string
(** For error messages: ["int"], ["string list"], ... *)

val compare : 'a t -> 'a -> 'a -> int
(** The engine's total order on values: [Float.compare] on floats (so NaN is
    equal to itself), byte order on strings, lexicographic order on lists. *)
