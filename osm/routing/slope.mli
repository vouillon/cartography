(** The time that slopes add to the edges, by bicycle and on foot.

    The heights of the ground ({!Dem}) are read every 20 m or less along an
    edge, then averaged along it with a Gaussian of {!along_m}, both ends
    keeping theirs: a road is smoother than the hillside that it follows. Each
    step then takes the time of its slope ({!foot_pace}, {!bicycle_pace}): it is
    not that of the mean slope, a climb and a descent do not cancel. A flat edge
    keeps {!Profile.time_ds}. Where a height is not known, the ground counts as
    flat.

    The time of an edge only depends on this edge and on the ground around,
    except inside a bridge ({!between_ends}). *)

val along_m : float
(** Standard deviation of the average, in metres. *)

type piece = { metres : float; slope : float }
(** Of an edge, in its direction; the slope is height / length. *)

val kind_code : Profile.slope -> int
val kind_of_code : int -> Profile.slope

val pieces :
  height:(lon:int -> lat:int -> float) ->
  Profile.slope ->
  length_dm:int ->
  lons:int array ->
  lats:int array ->
  source:float ->
  target:float ->
  piece list
(** [source] and [target]: the heights of the ends, nan if not known. Empty:
    flat all along. Bridges and tunnels are straight from one end to the other,
    ferries flat. *)

val foot_factor : float -> float
(** The time to walk up (or down, if negative) a slope, relative to the flat. *)

val foot_pace : speed:int -> float -> float
(** Seconds per metre on a slope, for a speed on the flat in tenths of km/h. *)

val bicycle_pace : speed:int -> float -> float

val time_ds :
  (speed:int -> float -> float) ->
  backward:bool ->
  speed:int ->
  time:int ->
  piece list ->
  int
(** [time], that of the edge if flat with its delays, and what the slopes add or
    take: at least 1, unless it was 0. *)

type profile

val profile_of_edge :
  height:(lon:int -> lat:int -> float) ->
  Profile.slope ->
  length_dm:int ->
  lons:int array ->
  lats:int array ->
  source:float ->
  target:float ->
  profile
(** Unboxed equivalent of {!pieces} for hot loops. *)

val time_ds_of_profile :
  (speed:int -> float -> float) ->
  backward:bool ->
  speed:int ->
  time:int ->
  profile ->
  int

val foot_time_ds_of_profile :
  backward:bool -> speed:int -> time:int -> profile -> int

val bicycle_time_ds_of_profile :
  backward:bool -> speed:int -> time:int -> profile -> int

(** {1 Heights of the vertices on bridges and in tunnels} *)

type bridge = {
  way : int;
  source : int;
  target : int;  (** Nodes. *)
  length_dm : int;
}

val between_ends :
  bridge list ->
  on_ground:(int -> bool) ->
  ground:(int -> float) ->
  (int * float) list
(** The vertices inside of bridges and tunnels cut in several edges, with their
    heights, interpolated between the ends of the bridge along its edges. A
    vertex is inside if it is not [on_ground] (no other way leaves from it) or
    if one way of the bridge passes through it. *)
