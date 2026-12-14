(** The kernels the engine calls: the OCaml reference or the Rust
    implementation, chosen globally (default: Rust unless [OSMNG_KERNELS=ocaml]
    is set in the environment). Both compute the same results; tests check it.
*)

type impl = Ocaml | Rust

val set : impl -> unit
val current : unit -> impl

include Kernel_sig.S
