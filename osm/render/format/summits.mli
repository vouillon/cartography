(** The high summits, whose names are placed among those of the places.

    The points of interest are placed after every other label, in the room left
    ({!Label_place.chain}, [under]). A summit then lost its name, or its icon
    too, to the name of the park or reserve around it, centred next to it and
    often called after it (Teide, 3,715 m, not named below zoom 16; December 28,
    2026). The named summits from {!high} up are placed with the other labels
    instead, after the towns, villages, suburbs and roads, before the parks,
    reserves, waters, landforms, hamlets and localities. *)

val step : float
(** Metres a unit of the elevation in the priority of a summit: the priorities
    of the named ones start at a multiple of 1,000 plus 500, to which is added 0
    (no elevation) or [1 + elevation / step] ([Poi_style.detail]). *)

val high : float
(** 980: the elevation, in metres, of a high summit (those that may show from
    zoom 10.5). *)

val is_high :
  Map_labels.style array -> cls:int -> priority:int -> text:string -> bool
(** A named peak or volcano at least {!high}. Never on a map whose priorities do
    not tell the elevation (before December 28, 2026). *)

val priority : int -> int
(** The priority of a high summit among the labels, from that of its label: the
    highest first. *)
