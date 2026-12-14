(** Layering (M6b): bridges drawn over what they cross; and (M9) one-way roads
    apart.

    A line feature of a {e layered} class (roads, paths, railways) gets a
    {e level} from its [layer] and [bridge] tags: its [layer] value when it is
    an integer, else 1 for a bridge, else 0; clamped to [0 .. levels - 1]
    (tunnels and negative layers are 0: tunnels of vehicle roads and railways
    have their own classes, drawn under buildings). Every other feature is at
    level 0.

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

    A layer of the style at [z] is drawn, for a bucket of level [l], at
    [z + l * step]: every level-1 road (casings, then inlines) above every
    level-0 road, rail and path, and so on. Casings of levels above 0 (bridges)
    are darker. The draw calls grow only by the buckets actually present in a
    chunk. *)

val levels : int
(** 3. *)

val oneway_bit : int
(** 4. *)

val buckets : int
(** 8: levels [0 .. 2] and [4 .. 6] (3 and 7 unused). *)

val step : int
(** 50: above every z of the style (0 .. 95), so bridges are drawn over the
    boundaries and the coastline too. *)

val layered : int -> bool
(** The class is layered. *)

val directed : int -> bool
(** The class is a road whose one-way ways get the one-way bit. *)

val oneway : int -> Style.tags -> int
(** [oneway cls tags]: 1 when the way is one-way in its direction, -1 against
    it, 0 otherwise (or the class is not directed). [oneway=yes], [true], [1]:
    1; [-1], [reverse]: -1; [no], [false], [0], [reversible], [alternating]: 0;
    without the tag, implied by [junction=roundabout] or [circular] and by
    [highway=motorway] or [motorway_link] (1). *)

val level : int -> Style.tags -> int

val bucket : int -> Style.tags -> int
(** [bucket cls tags]: [level], plus {!oneway_bit} when {!oneway} is not 0. *)

type compiled = {
  oneway_row : int -> int -> int;
  level_row : int -> int -> int;
  bucket_row : int -> int -> int;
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
    - without the one-way bit when the tier draws no arrows
      ([max_zoom <= arrow_zoom]);
    - at level 0 when it draws no casing ([max_zoom <= casing_zoom]): a bridge
      is then a line among others, drawn in the style's order, which changes
      only the order at a crossing, a pixel or two;
    - at level 1 at most when [max_zoom <= stack_zoom]: a bridge over a bridge
      (an interchange) is a few pixels there, and both are drawn above the
      ground. Each bucket costs a draw group, so a draw call, per chunk that has
      it: in M9's second round, Paris at zoom 12 (tier 2, 1280 x 813) drew 3,701
      calls against 2,795 in the first, mostly for the one-way buckets; levels
      above 1 were another 136 calls of a view there. *)

val layers : unit -> Map_format.Map_manifest.layer array
(** Every layer of the style, for every bucket its class can have (arrows for
    the one-way buckets only), sorted by the drawing order (stable: style order
    among equal [z]). *)
