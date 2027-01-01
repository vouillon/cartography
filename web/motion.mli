(** The camera's motion after input: a fling ({!Inertia.Fling}) or a wheel
    notch's ease ({!Inertia.Wheel}) applied to the {!Camera}, stepped once per
    animation frame by the page ([main.ml]: a frame is requested again only
    while {!step} says something moves, so the page idles as soon as the motion
    ends).

    Limits: a fling stops on an axis where the view centre would leave the map's
    extent (a drag can still take it there, as before), and its zoom stops at
    the camera's zoom limits. *)

type t

val create :
  Camera.t -> extent:float * float * float * float -> Inertia.config -> t
(** [extent]: [(min_x, min_y, max_x, max_y)] in frame coordinates. *)

val config : t -> Inertia.config

val active : t -> bool
(** A fling or an ease is in progress. *)

val flinging : t -> bool
(** A fling is in progress. *)

val fling : t -> time:float -> Inertia.Fling.t -> anchor:float * float -> unit
(** Starts a fling whose clock starts at [time] (ms, the clock of
    [performance.now()]); a zoom fling keeps the screen point [anchor] in place.
    Ends a wheel ease at its target. *)

val wheel_notch : t -> time:float -> float * float -> float -> unit
(** [wheel_notch m ~time p dz]: a notch at the screen point [p]: adds [dz] to
    the ease's target (from the current zoom when none is in progress), anchored
    at what is under [p] now. Stops a fling. *)

val zoom_by : t -> time:float -> float * float -> float -> unit
(** {!wheel_notch}, or the whole zoom at once when nothing is eased. *)

val easing : t -> bool
(** A wheel ease is in progress. *)

val gliding : t -> bool
(** {!move_to} is in progress. *)

val target_zoom : t -> float
(** That of the camera once the ease or {!move_to} in progress ends. *)

val turning : t -> bool
(** {!move_to} is changing the bearing. *)

val move_to :
  ?bearing:float ->
  t ->
  time:float ->
  duration_ms:float ->
  cx:float ->
  cy:float ->
  zoom:float ->
  unit
(** [move_to m ~time ~duration_ms ~cx ~cy ~zoom]: smoothly eases the camera to
    [(cx, cy, zoom)], and to [bearing] the shortest way (default: that of the
    camera, or of the move in progress), over [duration_ms] milliseconds (or
    snaps at once when inertia is disabled or [duration_ms <= 0]). Stops any
    fling or wheel ease. *)

val stop : t -> unit
(** Stops everything where it is (a press; a scripted move). *)

val finish : t -> unit
(** Stops a fling where it is and ends an ease at its target (a direct zoom; the
    window resized or hidden). *)

val step : t -> float -> bool
(** [step m ts]: advances to the animation frame's time [ts] (the time since the
    previous step, capped at {!Inertia.max_step}); whether something still
    moves. *)
