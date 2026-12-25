(** Raw deflate (RFC 1951) decompression in pure OCaml: synchronous, no browser
    [DecompressionStream] or JS-to-Wasm copies. Output size is bounded and must
    match [length] exactly. *)

val raw : ?pos:int -> ?len:int -> length:int -> string -> string
(** Inflates the raw deflate stream in [s] from [pos] (default 0) of [len] bytes
    (default the rest of [s]) into a string of exactly [length] bytes.
    @raise Container.Format_error
      if the stream is corrupt, truncated, or does not inflate to [length]
      bytes. *)
