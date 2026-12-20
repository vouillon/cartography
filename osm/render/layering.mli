(** Layering (M6b): bridges drawn over what they cross; and (M9) one-way roads
    apart.

    A line feature of a {e layered} class (roads, paths, railways) gets a
    {e level} from its [layer] and [bridge] tags: its [layer] value when it is
    an integer, else 1 for a bridge, else 0; at most 2, and a negative value is
    the underpass level ({!underpass_level}, below level 0; tunnels of vehicle
    roads and railways have their own classes, drawn under buildings, and are
    not layered). Every other feature is at level 0.

    A road of a {e directed} class (motorway to service) that is one-way
    ({!oneway}) also gets the one-way bit (4) in its bucket:
    [bucket = level + 4] (else [level]). Its line runs in the direction of
    travel ({!Line_merge} reverses [oneway=-1] ways and joins one-way ways head
    to tail only), and its class's [Arrows] layer (from {!Style}) is drawn for
    the one-way buckets only. Why a bucket rather than a flag per feature: the
    chunk format and the decoders stay as they are, and a draw group of one-way
    roads is a contiguous range of points for the arrows pass; the price is one
    more draw group per road class in chunks that have both kinds (measured in
    the report of M9's second round).

    A layer of a layered class at [z] in the style is drawn, for a bucket of
    level [l] (-1 for the underpass level), at [z + (l + 1) * step]: every
    level-1 road (casings, then inlines) above every level-0 road, rail and
    path, and so on. Casings of levels above 0 (bridges) are darker; layered
    classes without a casing (paths, railways) get a dark edge and a light deck
    under their inline there. The draw calls grow only by the buckets actually
    present in a chunk. *)

val levels : int
(** 4: levels 0, 1, 2 and the underpass level. *)

val underpass_level : int
(** 3: the level of the features of a layered class with a negative [layer],
    drawn below level 0. *)

val oneway_bit : int
(** 4. *)

val contraflow_bit : int
(** 8: set alongside {!oneway_bit} when a one-way road allows two-way cycling
    ([oneway:bicycle=no] or an opposite cycleway). *)

val buckets : int
(** 16: levels [0 .. 3], [4 .. 7] (one-way), and [12 .. 15] (one-way with
    two-way cycling). *)

val step : int
(** 50: more than the span of the z's of the layers of the layered classes (48
    .. 80), so that the levels do not interleave. *)

val layered : int -> bool
(** The class is layered. *)

val directed : int -> bool
(** The class is a road whose one-way ways get the one-way bit. *)

val beside : int -> bool
(** The class is a line class with a stroke beside its line
    ({!Map_format.Map_pack.offset}), on one side or both: its lines are not cut
    into runs ({!Tiers}), whose free ends would show a notch on a bend. *)

val sided : int -> bool
(** The class is a line class with a stroke beside its line, on one side
    ({!Map_format.Map_pack.offset}: a cycle lane on the right or left of a road,
    a cliff's ticks), not mirrored by the same stroke on the other side (lanes
    on both sides): its lines keep their direction ({!Line_merge} joins them
    head to tail only), as one-way roads, in every tier. *)

val oneway : int -> Style.tags -> int
(** [oneway cls tags]: 1 when the way is one-way in its direction, -1 against
    it, 0 otherwise (or the class is not directed). [oneway=yes], [true], [1]:
    1; [-1], [reverse]: -1; [no], [false], [0], [reversible], [alternating]: 0;
    without the tag, implied by [junction=roundabout] or [circular] and by
    [highway=motorway] or [motorway_link] (1). *)

val bicycle_contraflow : int -> Style.tags -> bool
(** [bicycle_contraflow cls tags]: [true] when a directed road with arrows is
    one-way for motor vehicles but two-way for bicycles ([oneway:bicycle=no] or
    an opposite cycleway tag). *)

val level : int -> Style.tags -> int

val bucket : int -> Style.tags -> int
(** [bucket cls tags]: [level], plus {!oneway_bit} when {!oneway} is not 0, plus
    {!contraflow_bit} when {!bicycle_contraflow} also holds. *)

type compiled = {
  oneway_row : int -> int -> int;
  contraflow_row : int -> int -> bool;
  level_row : int -> int -> int;
  bucket_row : int -> int -> int;
  line_meta_row : directed:bool -> int -> int -> int;
      (** Single-pass packed [(state lsl 6) lor (bucket lsl 2) lor (ow + 1)]
          where [ow] is in [-1..1], [bucket] is in [0..15], and [state] encodes
          [(clamp(-100,100,layer) + 100) * 4 + 2 * bridge + tunnel]. *)
}

val compile :
  keys:Engine.Slice.String_list_codes.codes ->
  values:Engine.Slice.String_list_codes.codes ->
  compiled
(** Zero-allocation {!oneway}, {!level}, and {!bucket} over dictionary-coded tag
    slices. *)

val arrow_zoom : float
(** The least zoom of the arrows (16). *)

val casing_zoom : float
(** The least zoom of the casings of layered classes (12). *)

val stack_zoom : float
(** 14: below it, levels above 1 are drawn as 1. *)

val tier_bucket : max_zoom:float -> int -> int
(** The bucket a feature gets in a tier drawn below [max_zoom]:
    - without the one-way and contraflow bits when the tier draws no arrows
      ([max_zoom <= arrow_zoom]: its lines are joined without direction, except
      those of {!sided} classes);
    - at level 0 when it draws no casing ([max_zoom <= casing_zoom]): a bridge
      is then a line among others, drawn in the style's order, which changes
      only the order at a crossing, a pixel or two;
    - at level 1 at most when [max_zoom <= stack_zoom] (the underpass level at
      0): a bridge over a bridge (an interchange) is a few pixels there, and
      both are drawn above the ground. Each bucket costs a draw group, so a draw
      call, per chunk that has it: in M9's second round, Paris at zoom 12 (tier
      2, 1280 x 813) drew 3,701 calls against 2,795 in the first, mostly for the
      one-way buckets; levels above 1 were another 136 calls of a view there. *)

val layers : ?dashes:bool -> unit -> Map_format.Map_manifest.layer array
(** Every layer of the style, for every bucket its class can have (arrows for
    the one-way buckets only), sorted by the drawing order (stable: style order
    among equal [z]). With [~dashes:false] (format-2 maps), the layers of
    {!Style.undashed}. The bridge edge and deck synthesized under a path or a
    railway are solid, and only under its first inline (not its ornaments). *)
