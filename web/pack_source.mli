(** A {!Map_format.Container.source} over a browser [ArrayBuffer] (the body of a
    [fetch]): each section is a typed array view into the buffer
    ([new Float32Array(buffer, offset, count)]), wrapped as a Bigarray without
    copy. *)

open Js_of_ocaml

val of_array_buffer :
  Typed_array.arrayBuffer Js.t -> Map_format.Container.source

val shares_buffer :
  Typed_array.arrayBuffer Js.t ->
  (float, Bigarray.float32_elt, Bigarray.c_layout) Bigarray.Array1.t ->
  int option
(** [Some offset] when the Bigarray is a view of this buffer (its typed array's
    [buffer] is the same object), at that byte offset: the evidence that reading
    did not copy. *)
