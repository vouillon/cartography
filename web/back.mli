(** The browser's Back button (Android's too) closes what is open over the map,
    the last opened first, before it leaves the page.

    While something is open, the page has one more entry in the history, removed
    once all is closed. *)

val init : unit -> unit

val set : string -> bool -> (unit -> unit) -> unit
(** [set key is_open close]: the panel [key] was opened or closed; to call at
    each change (again without one does nothing). [close] must call this in
    turn. *)

val replace_hash : string -> unit
(** Changes the fragment of the page's address ([#...]), in the same entry. *)

val moved : unit -> bool
(** On [hashchange]: whether the address is another than the page left it, that
    is, whether the user changed it. *)
