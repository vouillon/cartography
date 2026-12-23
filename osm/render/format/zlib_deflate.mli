(** zlib's compressor at level 6 (raw deflate, a window of 32 kB, memory level
    8, the default strategy, the whole input given at once), written again in
    OCaml: {!raw} gives the very bytes zlib gives, hence those of the label
    chunks ({!Map_labels}, "Format 2"), which [osmq render-chunks] deflates with
    the C library.

    Why: the client rebuilds a label chunk from its body ({!Chunk_patch}), and
    the chunk's content hash is that of its deflated bytes. The browser's own
    compressor makes other bytes. With the same bytes, the hash of the manifest
    proves a rebuilt chunk as it proves a downloaded one, and the offline store
    needs no other rule.

    Checked against zlib 1.3.2; other implementations of its interface (zlib-ng)
    make other bytes. Nothing depends on it silently: [osmq map-patch] rebuilds
    every chunk with this code before it writes a patch, and leaves out (and
    counts) those that do not come out the same. *)

val raw : string -> string
