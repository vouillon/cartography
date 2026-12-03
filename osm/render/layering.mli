(** Layering (M6b): bridges drawn over what they cross.

    A line feature of a {e layered} class (roads, paths, railways) gets a bucket from its
    [layer] and [bridge] tags: its [layer] value when it is an integer, else 1 for a
    bridge, else 0; clamped to [0 .. buckets - 1] (tunnels and negative layers are 0:
    tunnels of vehicle roads and railways have their own class, drawn under buildings).
    Every other feature is in bucket 0.

    A layer of the style at [z] is drawn, for bucket [b] of a layered class, at
    [z + b * step]: every bucket-1 road (casings, then inlines) above every bucket-0
    road, rail and path, and so on. The draw calls grow only by the buckets actually
    present in a chunk. *)

val buckets : int
(** 3. *)

val step : int
(** 50: above every z of the style (0 .. 95), so bridges are drawn over the
    boundaries and the coastline too. *)

val layered : int -> bool
(** The class is layered. *)

val bucket : int -> Style.tags -> int
(** [bucket cls tags]. *)

val layers : unit -> Map_format.Map_manifest.layer array
(** Every layer of the style, for every bucket its class can have, sorted by the
    drawing order (stable: style order among equal [z]). *)
