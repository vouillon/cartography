(** Reading the unpacked form of a chunk ({!Chunk_unpack}), which comes from a
    patch and is not trusted: anything wrong raises {!Container.Format_error},
    and no more is allocated than what is left to read could give. *)

type reader

val reader : string -> reader

val left : reader -> int
(** Bytes. *)

val pos : reader -> int
val byte : reader -> int

val get : reader -> int
(** An unsigned LEB128 value. *)

val get64 : reader -> int64
(** An unsigned LEB128 value as [int64]. *)

val signed : reader -> int
(** A zigzag one. *)

val signed64 : reader -> int64
(** A zigzag-encoded signed 64-bit value. *)

val values : reader -> int -> (reader -> 'a) -> 'a array
(** [values r n f]: [n] values of a byte at least each, refused if there are
    fewer bytes left. *)

val bytes : reader -> int -> string

val finish : reader -> unit
(** @raise Container.Format_error unless all was read. *)
