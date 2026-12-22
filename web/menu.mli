(** The menu of the top left corner: a button and the list it opens. *)

open Js_of_ocaml

type t

val create : unit -> t

val item :
  t ->
  id:string ->
  icon:string ->
  label:string ->
  (unit -> unit) ->
  Dom_html.buttonElement Js.t
(** Adds an entry at the end ([icon]: SVG); choosing it closes the menu. *)

val set_note : Dom_html.buttonElement Js.t -> string -> unit
(** A second line under the label of an entry. *)

val on_open : t -> (unit -> unit) -> unit
