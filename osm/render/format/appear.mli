(** How the things on the map appear as one zooms in: over half a zoom level,
    instead of at once. The areas fade in. The strokes grow from nothing: a
    translucent stroke costs a pass of the whole screen per class of road. The
    edges of a road come out from under it. *)

type t
(** The zooms from which the classes of a map are there. *)

val span : float
(** 0.5 zoom level. *)

val create : Map_manifest.t -> Map_manifest.layer array -> t
(** Of the map as built (a class is only in the tiers that reach its least zoom
    there) and of the layers as styled. *)

val layers : t -> Map_manifest.layer array -> Map_manifest.layer array
(** The styled layers with the zoom each starts to appear at (its [min_zoom]):
    over {!span} around the zoom of the style, or from where its class is first
    in the map; and the fade of the areas. *)

val width_px : t -> Map_pack.frame -> Map_manifest.layer -> zoom:float -> float
(** {!Map_pack.width_px} of a stroke of {!layers} as it appears; 0 before. *)
