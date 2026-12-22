(** A panel in the middle of the screen over a dimmed map, with a title and a
    close button; Escape or a press outside closes it. *)

open Js_of_ocaml

type t

val create : ?on_close:(unit -> unit) -> id:string -> title:string -> unit -> t

val body : t -> Dom_html.divElement Js.t
(** To fill. *)

val is_open : t -> bool
val show : t -> unit
val close : t -> unit
