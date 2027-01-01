(** A quiet palette for the map, light and dark: the ground nearly white, light
    buildings, white roads; colour is for water, parks, the large roads and the
    points of interest, which have one colour for each family. *)

val background : dark:bool -> Map_pack.colour
(** Under the layers. *)

val paint : dark:bool -> string -> Map_manifest.layer -> Map_pack.paint
(** The paint of a layer, by the name of its class. *)

val low_zoom : dark:bool -> string -> (Map_pack.colour * float * float) option
(** The colour of a class where the roads have no edges, and the zooms between
    which it gives way to that of {!paint}. *)

val label_colours :
  dark:bool ->
  string ->
  colour:Map_pack.colour ->
  halo:Map_pack.colour ->
  Map_pack.colour * Map_pack.colour
(** As {!Map_theme.label_colours}. *)

val label_zoom : string -> float -> float
(** As {!Map_theme.label_zoom}. *)
