(** The Rust chunk decoder ([tricodec-rs], compiled to [data/tricodec.wasm],
    interface version 3): from the chunk's bytes as fetched (format 3: its
    geometry prefix), the same indices as {!Map_format.Tri_codec.decode} and,
    for a chunk of format 3, the same points as
    {!Map_format.Map_chunk_v3.to_chunk}. See [tricodec-rs/src/ffi.rs] for the
    export table and the memory protocol: only [td_reserve] grows the module's
    memory, so the views made after it stay valid until the next one. *)

open Js_of_ocaml

type t

val instantiate : Typed_array.arrayBuffer Js.t -> t Promise.t
(** @raise Failure (in the promise) if the module's interface version differs.
*)

val decode :
  t ->
  Typed_array.arrayBuffer Js.t ->
  pos:int ->
  len:int ->
  points:int ->
  features:int ->
  indices:int ->
  Typed_array.arrayBufferView Js.t * bool
(** [decode t buf ~pos ~len ~points ~features ~indices]: the index buffer of the
    chunk of format 2 at bytes [pos .. pos + len - 1] of [buf] ([points],
    [features]: its numbers of points and features; [indices]: of indices, three
    per triangle of its groups), as a view of the module's memory (valid until
    the next call) and whether its indices are [u32] (else [u16]).
    @raise Map_format.Container.Format_error
      on a decoding error, or counts more than [len] bytes can hold (checked
      before the module reserves anything). *)

type decoded = {
  points : Typed_array.float32Array Js.t;
      (** [2 * point_count] floats: x, y. *)
  point_count : int;
  indices : Typed_array.arrayBufferView Js.t;
      (** [Uint32Array] if [wide], else [Uint16Array]. *)
  index_count : int;
  wide : bool;
}
(** Views of the module's memory, valid until the next call. *)

val decode_v3 :
  t ->
  Typed_array.arrayBuffer Js.t ->
  pos:int ->
  len:int ->
  points:int ->
  features:int ->
  indices:int ->
  decoded
(** A chunk of format 3 in one call (§5.3 of "Map Chunk Format v3"): its points
    and indices from its geometry prefix ([pos .. pos + len - 1]; [points],
    [features], [indices]: their numbers, from its head,
    {!Map_format.Map_chunk_v3.read_head}).
    @raise Map_format.Container.Format_error
      on a decoding error, if the counts differ, or if they are more than [len]
      bytes can hold. *)
