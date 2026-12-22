(** Where trees are drawn: those mapped one by one (the points of interest of
    class {!tree_class}, in the label chunks) and those along the lines of trees
    (class {!row_class} of the geometry). The viewer draws both alike, at their
    size on the ground ([web/tree_layer.mli]).

    Trees are arrays [x0; y0; c0; x1; y1; c1; ...]: positions in Mercator metres
    and what is known of the tree ({!code}). *)

val tree_class : string
(** ["poi_tree"]. *)

val row_class : string
(** ["tree_row"]. *)

val conifer_row_class : string
(** ["tree_row_conifer"]: the lines of conifers, apart. *)

(** {1 What is known of a tree} *)

type kind = Unknown | Broadleaved | Conifer

val conifer_genera : string list

val kind :
  leaf_type:string option ->
  genus:string option ->
  species:string option ->
  kind
(** From the tags of those names; the leaves first. *)

val crown :
  crown:string option ->
  circumference:string option ->
  trunk:string option ->
  height:string option ->
  conifer:bool ->
  float option
(** The diameter of the crown in metres: as measured ([diameter_crown]), else
    estimated from the trunk ([circumference] or [diameter]) and the [height],
    the mean of both if known; [None] without any that makes sense. *)

val code : kind -> float option -> int
(** A kind and a crown's diameter (to half a metre, from 1.5 to 20) in one
    number from 0 (nothing known) to 122. In a map file, it is added to the
    priority of the tree's label, whose others are multiples of 500: the format
    is the same, and an older viewer tries the larger trees first. *)

val decode : int -> kind * float option

(** {1 Positions} *)

val is_tree : Map_labels.style array -> Map_labels.label -> bool

val is_plain : Map_labels.style array -> Map_labels.label -> bool
(** A tree without a name: drawn as a tree only, not placed as a label. *)

val no_icon : float
(** The size of the icon of a tree with a name, for its placement: too small to
    be drawn ([icon < 1]), since its name is on its crown, but the points of
    interest without an icon are placed after the others. *)

val label_priority : Map_labels.style array -> Map_labels.label -> int
(** The priority of a label for its placement: a tree with a name is a
    remarkable one, before the other points of interest of the last group (the
    boards that tell about it), which its category is the last of; that of the
    file for any other label. *)

val of_labels : Map_labels.style array -> Map_labels.t -> float array
(** Every tree of a label chunk, named or not, in frame coordinates. *)

val along :
  Map_pack.float32s -> first:int -> count:int -> spacing:float -> float array
(** The positions [x0; y0; x1; y1; ...] of trees along the polylines (separated
    by breaks) of a group of points: one at each end and at equal distances, the
    nearest to [spacing], in between; the end of a closed line, which is its
    start, only once. *)

val merge :
  near:float -> trees:float array list -> rows:float array list -> float array
(** All the [trees], and those of [rows] farther than [near] from each of them:
    trees are often mapped both ways. *)
