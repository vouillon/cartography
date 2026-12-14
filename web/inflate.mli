(** Raw deflate (RFC 1951) inflated by the browser, with
    [DecompressionStream('deflate-raw')]: the label chunks of format 2
    ({!Map_format.Map_labels}). No wasm or OCaml inflater. *)

open Js_of_ocaml

val raw : Typed_array.uint8Array Js.t -> length:int -> string Promise.t
(** The [length] bytes the deflate stream in the array inflates to. The stream
    is read a piece at a time and cancelled as soon as it gives more than
    [length] bytes (so a hostile stream costs at most [length] bytes and its
    last piece); the promise is rejected then, if it ends short of [length], or
    if the browser finds the stream invalid (truncated, or bytes after its end).
    The array is not kept. *)

val supported : unit -> bool
(** [DecompressionStream] exists here. *)
