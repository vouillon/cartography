(** Off-heap typed buffers.

    A buffer is a one-dimensional C-layout [Bigarray]. Its data lives outside
    the OCaml heap and is never moved by the GC, so kernels (OCaml or Rust)
    can work on its raw data pointer. The types are plain aliases: any
    [Bigarray.Array1] function applies. *)

type ('a, 'b) t = ('a, 'b, Bigarray.c_layout) Bigarray.Array1.t

type int32s = (int32, Bigarray.int32_elt) t
type int64s = (int64, Bigarray.int64_elt) t
type uint8s = (int, Bigarray.int8_unsigned_elt) t
type float64s = (float, Bigarray.float64_elt) t

(** Element kinds, re-exported from [Bigarray]. *)

val int32 : (int32, Bigarray.int32_elt) Bigarray.kind
val int64 : (int64, Bigarray.int64_elt) Bigarray.kind
val uint8 : (int, Bigarray.int8_unsigned_elt) Bigarray.kind
val float64 : (float, Bigarray.float64_elt) Bigarray.kind

val create : ('a, 'b) Bigarray.kind -> int -> ('a, 'b) t
(** [create kind n] allocates [n] elements. The contents are uninitialised. *)

val init : ('a, 'b) Bigarray.kind -> int -> (int -> 'a) -> ('a, 'b) t
(** [init kind n f] has element [i] equal to [f i]. *)

val length : (_, _) t -> int

val sub : ('a, 'b) t -> pos:int -> len:int -> ('a, 'b) t
(** [sub b ~pos ~len] shares its data with [b] (no copy).
    @raise Invalid_argument if the range is not within [b]. *)

val check_range : (_, _) t -> pos:int -> len:int -> unit
(** Checks that [pos, pos + len) is a valid range of the buffer, before a
    kernel accesses it without bounds checks.
    @raise Invalid_argument otherwise. *)
