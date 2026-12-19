(** Runtime map themes: alternate colour palettes, stroke emphasis, and POI
    zoom thresholds applied client-side over a single shared {!Map_manifest.t}.
    Switching themes never alters chunk geometry, dashed-line masks, or
    offset-ring masks, so already-uploaded GPU chunks are reused as-is. *)

type t = General | Outdoor | Cycling

val all : t list
val of_string : string -> t option
val to_string : t -> string
val label : t -> string

val apply_layers :
  t ->
  string array ->
  Map_manifest.layer array ->
  Map_manifest.layer array
(** Transforms a layer array for [t]. Identity for {!General}. Preserves
    equality of consecutive merged layer paints and never adds or removes
    [dash] or [offset] fields. *)

val apply_manifest : t -> Map_manifest.t -> Map_manifest.t
(** Returns [m] with themed [background] and [layers]. Identity for {!General}.
*)

val label_zoom : t -> string -> float -> float
(** [label_zoom theme style_name min_zoom]: themed minimum zoom for a label or
    POI style class (e.g. ["poi_peak"], ["poi_bicycle_shop"]). Identity for
    {!General}. *)
