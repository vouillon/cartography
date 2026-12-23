(** The patch of a chunk: how to make its unpacked form ({!Chunk_unpack}) from
    those of a few chunks of an older map, its {e references}. Made by
    [osmq map-patch], applied by the client when it updates a downloaded region
    ([web/patch_worker.ml]). {!Patch_set} says which chunk each patch is of and
    its references.

    Layout ([uleb]: unsigned LEB128):

    {v
    size      uleb   bytes of the unpacked chunk
    payload   uleb   bytes of the payload once inflated
    ops       uleb   bytes of the operations, the first part of the payload
    the rest         the payload, a raw deflate stream (RFC 1951)
    v}

    The payload is the operations, then the literals. The operations, over the
    references one after the other: [literals] uleb, a number of bytes copied
    from the literals; then, unless it was the last operation, [move] zigzag,
    from the end of the copy before (0 at first) to the start of this one, and
    [length] uleb, the bytes copied from there.

    {b Trust.} A patch proves nothing: what it makes is a chunk only if its
    bytes, packed again, have the hash that the new manifest gives. A corrupt
    patch, or the wrong references, is an error here or a wrong hash there; the
    sizes are bounded before anything is allocated. *)

val max_size : int
(** Of an unpacked chunk, and of a payload: 16 MB. *)

type header = {
  size : int;
  payload : int;
  ops : int;
  pos : int;  (** Where the deflate stream starts, to the end of the patch. *)
}

val header : string -> header
(** @raise Container.Format_error *)

val apply : header -> references:string list -> payload:string -> string
(** The unpacked chunk, given the payload inflated.
    @raise Container.Format_error
      unless the operations are valid and give exactly [size] bytes, with all of
      the payload. *)

val to_string :
  size:int ->
  ops:string ->
  literals:string ->
  deflate:(string -> string) ->
  string
(** The patch.
    @raise Invalid_argument beyond {!max_size}. *)
