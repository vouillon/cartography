(** On a phone, a panel at the bottom of the screen (its style is in
    [index.html]): dragging its handle shrinks it to its main lines
    ([data-collapsed]), opens it again, or closes it. The space it takes is the
    [--sheet] length of the page, which keeps the buttons of the map above it.
    Elsewhere the handle is hidden, and the panel stays as it is. *)

open Js_of_ocaml

type t

val attach : Dom_html.divElement Js.t -> close:(unit -> unit) -> t
(** Once the panel has its contents; adds the handle to it. *)

val collapse : t -> bool -> unit
val on_phone : unit -> bool
