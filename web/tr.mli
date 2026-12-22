(** The language of the interface: French when the browser asks for it first
    ([lang=fr] or [lang=en] in the address to choose), else English. The English
    texts in the code are the keys. *)

val french : bool

val s : string -> string
(** The text in the language of the interface; the English one when there is no
    translation ([web/test/translations.py] looks for those). *)

val f : string -> string list -> string
(** The same for a text with a [%s] for each value. *)

val num : string -> string
(** A number as printed by [Printf], with the decimal sign of the language. *)

val init : unit -> unit
(** Gives the page its language. *)
