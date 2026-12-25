(** A message that stays, with a button to reload the page: an installed app has
    no other. *)

val show : ?dismissable:bool -> ?on_dismiss:(unit -> unit) -> string -> unit
(** One at a time: does nothing when there is one, but that one which is not
    [dismissable] replaces one which is. [dismissable] (the default): with a
    button to close it. *)

val before_reload : (unit -> unit) ref
(** Called when the user, or the page, reloads through this module: to keep what
    the page would lose. *)

val reload : unit -> unit
