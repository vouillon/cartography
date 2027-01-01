(** Files read whole. *)

open Js_of_ocaml

val buffer : string -> Typed_array.arrayBuffer Js.t Promise.t
(** Rejected with the address and the status when it is not there. *)

val text : string -> string Promise.t
(** Likewise. *)

val both : 'a Promise.t -> 'b Promise.t -> ('a * 'b) Promise.t
(** Rejected as soon as one of them is. *)

val reject : string -> 'a Promise.t
(** With this message. *)
