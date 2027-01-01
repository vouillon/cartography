(** The font of the names: the same on the page and in the worker that measures
    and draws them. *)

open Js_of_ocaml

val css : Map_format.Map_labels.style -> dpr:float -> string
(** That of a 2D context: the font given to {!load}, then those of the system.
*)

type t = {
  regular : Typed_array.arrayBuffer Js.t list;
  bold : Typed_array.arrayBuffer Js.t list;
}
(** The contents of its files, by weight. The placement of the names supposes
    that no letter nor digit is narrower than 0.18 em. *)

val load : t -> unit Promise.t
(** For the page, or the worker, that calls it: each has its own fonts. All the
    files, or none when one of them is refused. *)

val to_message : t -> Js.Unsafe.any
(** For [postMessage]: the page and the worker may be compiled differently. *)

val of_message : Js.Unsafe.any -> t
