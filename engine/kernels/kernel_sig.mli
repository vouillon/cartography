(** The signature shared by every implementation of the kernels.

    A kernel works on the range [\[pos, pos + len)] of its buffers and raises
    [Invalid_argument] if that range is out of bounds. *)

module type S = sig
  val sum_int32 : Engine_buffer.int32s -> pos:int -> len:int -> int
  (** Sum of the elements. Exact for [len < 2{^31}], which keeps the sum
      within 63 bits. *)

  val delta_decode_int64 : Engine_buffer.int64s -> pos:int -> len:int -> unit
  (** In-place inclusive prefix sum, i.e. delta decoding with the first
      element as base: element [i] becomes the sum of elements [pos..i].
      Arithmetic wraps modulo 2{^64}. *)

  val radix_sort :
    Engine_buffer.int64s ->
    Engine_buffer.int32s ->
    Engine_buffer.int64s ->
    Engine_buffer.int32s ->
    len:int ->
    bits:int ->
    unit
  (** [radix_sort keys idx tmp_keys tmp_idx ~len ~bits] sorts the first [len] pairs
      [(keys.{i}, idx.{i})] by key, the key read as an unsigned 64-bit integer, of which
      only the low [bits] bits (0 to 64) may be non-zero. The sort is stable: pairs with
      equal keys keep their order. The result is in [keys] and [idx]; [tmp_keys] and
      [tmp_idx], of at least [len] elements, are scratch space. *)
end
