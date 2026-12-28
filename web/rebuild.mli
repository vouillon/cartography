(** When to build again the bridges, tunnels and cables of the tilted view,
    whose chunks and heights change all along a move. *)

type t

val make : unit -> t

val due : t -> fast:bool -> bool
(** Always, unless [fast] (the view moves): then at most every 220 ms, and less
    often if a build takes long (a twentieth of the time, up to a second), and
    not in the frame of another's. *)

val run : t -> (unit -> 'a) -> 'a
(** Builds, timed. *)

val slice : t -> first:bool -> fast:bool -> (unit -> bool) -> bool
(** A build in steps, [f] doing one ([true]: that was the last): some 3 ms of
    them, or all unless [fast]. Whether it is finished; to call again at the
    next frame otherwise. [first]: it starts. *)
