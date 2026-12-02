(** The kernels the engine calls: the OCaml reference or the Rust implementation, chosen
    globally (default: [OSMNG_KERNELS=rust] in the environment selects Rust, otherwise
    OCaml). Both compute the same results; tests check it. *)

type impl = Ocaml | Rust

val set : impl -> unit
val current : unit -> impl

val radix_sort :
  Engine_buffer.int64s ->
  Engine_buffer.int32s ->
  Engine_buffer.int64s ->
  Engine_buffer.int32s ->
  len:int ->
  bits:int ->
  unit
(** See {!Kernel_sig.S.radix_sort}. *)
