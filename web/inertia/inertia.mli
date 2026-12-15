(** Inertia: what the map does after the input stops. A pan keeps going at the
    pointer's velocity on release and slows down (a {e fling}), a pinch does the
    same for its pan and its zoom rate, and a wheel notch eases the zoom to its
    target instead of jumping. Pure code (no browser), shared by the viewer
    ([web/main.ml], through [web/motion.ml]) and the native tests
    ([test/inertia/]).

    Units: times in milliseconds (the clock of [performance.now()] and of
    events' [timeStamp]), distances in CSS pixels, zoom in zoom levels;
    velocities per millisecond.

    {b Frame-rate independence.} Every motion is a function of the time elapsed,
    integrated in closed form: stepping by 8 ms (120 Hz) or by 33 ms (30 fps),
    or by irregular steps, travels the same distance and ends at the same time,
    up to rounding. The caller caps each step at {!max_step} so that a stalled
    frame slows the motion down rather than teleports the map. *)

(** {1 Constants}

    All in one place; the values and why are in [inertia.ml]. *)

val pan_decay : float
(** Time constant of a pan fling (ms). *)

val pinch_decay : float
(** Time constant of a pinch fling, its pan and its zoom (ms). *)

val wheel_ease : float
(** Duration of a wheel notch's ease (ms). *)

val window : float
(** Velocity: samples of the last [window] ms before the latest. *)

val stale : float
(** Velocity: none when the latest sample is older than this at the release. *)

val min_span : float
(** Velocity: none from samples spanning less than this (ms). *)

val min_speed : float
(** No pan fling below this speed (px/ms). *)

val max_speed : float
(** Pan speeds are capped at this (px/ms). *)

val stop_speed : float
(** The pan speed's offset: a fling decays towards [-stop_speed] and ends when
    its speed reaches 0 (px/ms). *)

val min_zoom_rate : float
(** No zoom fling below this rate (zoom levels per ms). *)

val max_zoom_rate : float
(** Zoom rates are capped at this (zoom levels per ms). *)

val stop_zoom_rate : float
(** The zoom rate's offset, as {!stop_speed}. *)

val pinch_grace : float
(** Two fingers lifted within this time (ms) of each other end a pinch: the
    pinch's velocity, measured at the first lift, is the one that flings. *)

val max_step : float
(** The longest time step the caller integrates (ms). *)

val wheel_notch_px : float
(** A pixel-mode wheel event with [|deltaY|] at least this is a notch. *)

val wheel_burst : float
(** Wheel events within this time (ms) of a direct (trackpad) one are direct. *)

type config = {
  enabled : bool;  (** [false]: no fling, no easing (the URL's [inertia=0]). *)
  pan_tau : float;  (** {!pan_decay}, or the URL's [flingdecay=MS]. *)
  pinch_tau : float;  (** {!pinch_decay}, or [pinchdecay=MS]. *)
  ease_ms : float;  (** {!wheel_ease}, or [wheelease=MS] (0: no easing). *)
}

val default : config

(** {1 Velocity estimation} *)

module Velocity : sig
  type t
  (** Samples of a position in three components (x, y in CSS pixels; z, a zoom)
      over time. *)

  val create : unit -> t
  val clear : t -> unit

  val add : t -> time:float -> float -> float -> float -> unit
  (** [add v ~time x y z]: the position at [time]. A sample older than the
      latest is ignored (events out of order); one at the latest's time replaces
      it. Samples more than {!window} ms older than the latest are dropped. *)

  val estimate : t -> release:float -> (float * float * float) option
  (** The velocity per ms: the slope of a least-squares line through the samples
      of the last {!window} ms. [None] when the latest sample is more than
      {!stale} ms older than [release] (the pointer was still), or the samples
      span less than {!min_span} ms. *)

  val last_time : t -> float option
end

(** {1 Decay} *)

module Decay : sig
  (** One component of a fling: [v' = -(v + c) / tau] (with [c] of the sign of
      [v]), an exponential decay towards [-c] which stops when [v] reaches 0:
      after [tau * ln (1 + |v0| / |c|)], having moved
      [v0 * tau - c * tau * ln (1 + |v0| / |c|)]. *)

  type t

  val create : v:float -> c:float -> tau:float -> t
  (** [c] is a magnitude ([>= 0]; [0]: a pure exponential that never stops). *)

  val advance : t -> float -> float
  (** [advance d dt]: the displacement over the next [dt] ms (exact: stepping by
      any partition of a time moves by the same total). *)

  val speed : t -> float
  val stopped : t -> bool
  val stop : t -> unit

  val remaining : t -> float
  (** Time left until it stops (ms). *)

  val distance : v:float -> c:float -> tau:float -> float
  (** The total displacement of [create ~v ~c ~tau]. *)
end

(** {1 Flings} *)

module Fling : sig
  type t

  val pan : config -> float * float -> t option
  (** A pan fling from a velocity (px/ms, screen axes); [None] under
      {!min_speed} or when disabled. The speed is capped at {!max_speed}. *)

  val pinch : config -> float * float * float -> t option
  (** A pinch fling: pan (px/ms) and zoom rate (zoom/ms), each kept only above
      its threshold; decays with [pinch_tau]. *)

  val step : t -> float -> float * float * float
  (** [step f dt]: the pan (dx, dy, CSS pixels: what was under (x, y) goes to (x
      \+ dx, y + dy)) and zoom change over [dt] ms. *)

  val stop_x : t -> unit
  val stop_y : t -> unit
  val stop_zoom : t -> unit
  val moving : t -> bool
  val remaining : t -> float
end

(** {1 Wheel} *)

module Wheel : sig
  type mode = Pixel | Line | Page  (** The event's [deltaMode]. *)

  val pixels : mode -> float -> float
  (** A delta in CSS pixels (a line 33 px, a page 800 px). *)

  val zoom_delta : mode -> float -> float
  (** The zoom change of a [deltaY]: [-pixels / 400] (zoom +1 for -400 px). *)

  type kind =
    | Notch  (** A mouse wheel's step: eased. *)
    | Direct
        (** A trackpad's stream of small deltas, or a pinch: applied now. *)

  type classifier

  val classifier : unit -> classifier

  val classify :
    classifier ->
    time:float ->
    mode ->
    dx:float ->
    dy:float ->
    ctrl:bool ->
    kind
  (** Direct: [ctrl] (a trackpad pinch: browsers send it as a wheel event with
      [ctrlKey]), any horizontal delta, a pixel-mode [|dy|] under
      {!wheel_notch_px} that is not a multiple of 4.000244140625 (Chrome on
      macOS's wheel quantum), and any event within {!wheel_burst} ms of a direct
      one (a trackpad's momentum may send larger deltas). Notch: a line- or
      page-mode delta, or a pixel delta of at least {!wheel_notch_px}. *)

  type ease

  val ease : config -> from:float -> target:float -> ease
  (** From zoom [from] to [target] over [ease_ms] (ease-out cubic). *)

  val retarget : ease -> float -> unit
  (** A new target, from the current value, over a full [ease_ms]. *)

  val target : ease -> float
  val value : ease -> float

  val step : ease -> float -> float
  (** [step e dt]: the zoom after [dt] more ms; exactly the target once done. *)

  val finished : ease -> bool
end
