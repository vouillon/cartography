(** A message that stays, with a button to reload the page: an installed app has
    no other. *)

val show : ?dismissable:bool -> ?on_dismiss:(unit -> unit) -> string -> unit
(** One at a time: does nothing when there is one. [dismissable] (the default):
    with a button to close it. *)

val reload : unit -> unit
