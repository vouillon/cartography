(** The Rust decoder of coded triangles ([tricodec-rs], compiled to
    [data/tricodec.wasm]): the same output as {!Map_format.Tri_codec.decode}, from the
    chunk's bytes as fetched. See [tricodec-rs/src/ffi.rs] for the export table and the
    memory protocol: only [td_reserve] grows the module's memory, so the views made
    after it stay valid until the next one. *)

open Js_of_ocaml

type t

val instantiate : Typed_array.arrayBuffer Js.t -> t Promise.t
(** @raise Failure (in the promise) if the module's interface version differs. *)

val decode :
  t -> Typed_array.arrayBuffer Js.t -> pos:int -> len:int ->
  points:int -> features:int -> indices:int ->
  Typed_array.arrayBufferView Js.t * bool
(** [decode t buf ~pos ~len ~indices]: the index buffer of the chunk at bytes
    [pos .. pos + len - 1] of [buf] ([indices]: its number of indices, three per
    triangle of its groups), as a view of the module's memory (valid until the next
    call) and whether its indices are [u32] (else [u16]).
    @raise Map_format.Container.Format_error on a decoding error. *)
