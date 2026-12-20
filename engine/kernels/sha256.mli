(** SHA-256 (FIPS 180-4) in Rust ([kernels-rs/src/sha256.rs]: portable, or the
    SHA extensions of x86-64 when the CPU has them). The content hash of the
    chunked maps of manifest version 8 is its first 16 bytes
    ([Osm_render.Map_digest]). *)

val string : string -> string
(** The 32-byte digest. *)

val substring : string -> pos:int -> len:int -> string
(** Of [len] bytes from [pos].
    @raise Invalid_argument outside the string. *)

val substring_portable : string -> pos:int -> len:int -> string
(** The same without the SHA extensions (tests, measurements). *)
