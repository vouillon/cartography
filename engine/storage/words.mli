(** Growable buffers of 64-bit words, where pages are encoded before being
    written. *)

type t

val create : unit -> t
val acquire : unit -> t
val release : t -> unit
val trim_pool : unit -> unit
val clear : t -> unit
val length : t -> int
val push : t -> int64 -> unit

val reserve : t -> int -> int
(** [reserve w n] appends [n] words (contents unspecified) and returns the
    position of the first. Buffers obtained by {!buffer} before are invalidated.
*)

val buffer : t -> Engine_buffer.int64s
(** The underlying buffer; its first {!length} words are the contents. *)

val output : Out_channel.t -> t -> unit
(** Writes the contents, little-endian. *)
