(** The clock of the frames.

    Chrome on Android holds the animation frames of a page to 60 a second on a
    screen of 120 Hz, but for those of a touch (since its version 145). Those of
    a worker are not: one keeps the time, and the page draws at its ticks. What
    is drawn then only reaches the screen at that rate from a canvas that was
    handed over ([transferControlToOffscreen]). *)

val wanted : unit -> bool
(** Chrome on Android, but if the ticks of the worker came at 60 a second in the
    last week too; [frameclock=worker] or [frameclock=page] in the address
    decide otherwise, for the tests. *)

val use_worker : unit -> unit
(** From now on. The animation frames of the page are used until the first tick,
    and again if the worker fails. *)

val request : (float -> unit) -> unit
(** Calls the function once at the next frame, with its time as
    [requestAnimationFrame] does. *)
