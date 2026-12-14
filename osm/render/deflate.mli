(** Raw deflate (RFC 1951, no zlib or gzip header), through zlib ([camlzip]):
    the compression of label chunks of format 2 ({!Map_format.Map_labels}),
    inflated in the browser by [DecompressionStream('deflate-raw')]. Build side
    and tests only: the client does not link zlib. *)

val deflate_raw : level:int -> string -> string
(** [level] 0 to 9. The bytes depend on zlib's version (they are the same on any
    machine with the same zlib). *)

val inflate_raw : length:int -> string -> string
(** Exactly [length] bytes from a whole raw deflate stream.
    @raise Map_format.Container.Format_error
      if the stream is invalid, inflates to another length, or has bytes after
      its end. *)
