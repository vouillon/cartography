(** The content hashes of the chunked maps
    ({!Map_format.Map_manifest.content_hash}), 16 bytes: BLAKE2b-128 (OCaml's
    [Digest.BLAKE128]) or SHA-256/128 (the first 16 bytes of SHA-256, computed
    by the Rust kernel {!Engine_kernels.Sha256}). *)

val digest : Map_format.Map_manifest.content_hash -> string -> string
(** The [digest] argument of {!Map_format.Map_manifest.paginate} and
    {!Map_format.Map_manifest.load_index}. *)

val substring :
  Map_format.Map_manifest.content_hash -> string -> pos:int -> len:int -> string
