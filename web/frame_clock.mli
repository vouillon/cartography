(** The clock of the frames.

    Chrome on Android holds the animation frames of a page to 60 a second on a
    screen of 120 Hz, but for those of a touch (since its version 145). Those of
    a worker are not: one keeps the time, and the page draws at its ticks. What
    is drawn then only reaches the screen at that rate from a canvas that was
    handed over ([transferControlToOffscreen]). *)

val wanted : unit -> bool
(** Chrome on Android; [frameclock=worker] or [frameclock=page] in the address
    decide otherwise, for the tests. *)

val use_worker : unit -> unit
(** From now on. The animation frames of the page are used until the first tick,
    and again if the worker fails. *)

val request : (float -> unit) -> unit
(** Calls the function once at the next frame, with its time as
    [requestAnimationFrame] does. *)

val page_moves : unit -> unit
(** The frame being drawn also places an element of the page over the map. The
    next one is an animation frame of the page: what is drawn then is shown
    together with the elements, else up to two refreshes of the screen apart. *)
