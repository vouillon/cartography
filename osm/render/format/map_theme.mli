(** Runtime map themes: alternate colour palettes, stroke emphasis, and POI zoom
    thresholds applied client-side over a single shared {!Map_manifest.t}.
    Switching themes never alters chunk geometry, dashed-line masks, or
    offset-ring masks, so already-uploaded GPU chunks are reused as-is. *)

type t =
  | General
  | Outdoor
  | Cycling
  | Dark
  | Calm
  | Calm_dark
      (** [Calm] and [Calm_dark] ({!Theme_calm}) are for applications, whose
          routes and markers stand out on them: the viewer does not offer them.
      *)

val all : t list

val is_dark : t -> bool
(** Its ground is dark, and what is written on it light. *)

val of_string : string -> t option
val to_string : t -> string
val label : t -> string

val apply_layers :
  t -> string array -> Map_manifest.layer array -> Map_manifest.layer array
(** Transforms a layer array for [t], including per-bucket building roof shading
    and warm road casings in {!General}. Preserves equality of consecutive
    merged layer paints and never adds or removes [dash] or [offset] fields. *)

val apply_manifest : t -> Map_manifest.t -> Map_manifest.t
(** Returns [m] with themed [background] (for non-{!General} themes) and
    {!apply_layers}-transformed [layers]. *)

type routes = { cycling : bool option; hiking : bool option }
(** Marked cycle and hiking routes: shown or hidden whatever the theme, or
    ([None]) as the theme has them. *)

val theme_routes : routes
(** As the theme has them: cycle routes in {!Cycling}, hiking routes in
    {!Outdoor}. *)

val shows_routes : t -> routes -> bool * bool
(** Whether cycle and hiking routes are shown. *)

val shows_label : bool * bool -> string -> bool
(** Whether the labels of a class (its name) are shown, given {!shows_routes}:
    the signs of the routes ({!Route_sign}) go with them. *)

val switch_routes : from:t -> t -> routes -> routes
(** The choice left when the theme is switched: entering or leaving {!Cycling}
    drops that of the cycle routes, {!Outdoor} that of the hiking routes, so
    that these themes always turn their routes on, and off again. *)

val apply_routes :
  t ->
  routes ->
  string array ->
  Map_manifest.layer array ->
  Map_manifest.layer array
(** Applies the choice to the layers of theme [t] ({!apply_layers}), adding and
    removing none. *)

val layer_colour :
  t -> string -> Map_manifest.layer -> zoom:float -> Map_pack.colour
(** [layer_colour theme cls layer ~zoom]: effective base colour for [layer] at
    [zoom], before zoom-fade opacity. Returns [layer.paint.colour] except for
    the rules that vary with zoom (darker roads and rivers, lighter railways and
    region borders at the zooms where the roads have no edges, but in {!Dark};
    darker cliffs from z=16 in {!Outdoor}, local routes as strong as the others
    by z=14). *)

val label_zoom : t -> string -> float -> float
(** [label_zoom theme style_name min_zoom]: themed minimum zoom for a label or
    POI style class (e.g. ["poi_peak"], ["poi_bicycle_shop"]). Identity for
    {!General}. *)

val shield_colours :
  t ->
  string ->
  text:Map_pack.colour ->
  fill:Map_pack.colour ->
  border:Map_pack.colour ->
  Map_pack.colour * Map_pack.colour * Map_pack.colour
(** The text, box and border of the sign of a road number or a junction, by the
    name of its label class. The light themes give the same colours. *)

val label_colours :
  t ->
  string ->
  colour:Map_pack.colour ->
  halo:Map_pack.colour ->
  Map_pack.colour * Map_pack.colour
(** [label_colours theme style_name ~colour ~halo]: themed text/icon fill and
    halo colours. Light themes tint white halos by label class and preserve ink
    and opacity. {!Dark} lifts dark inks and darkens halos. *)
