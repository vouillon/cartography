(** Where trees are drawn: those mapped one by one (the points of interest of
    class {!tree_class}, in the label chunks) and those along the lines of trees
    (class {!row_class} of the geometry). The viewer draws both alike, at their
    size on the ground ([web/tree_layer.mli]).

    Positions are arrays [x0; y0; x1; y1; ...], Mercator metres. *)

val tree_class : string
(** ["poi_tree"]. *)

val row_class : string
(** ["tree_row"]. *)

val is_plain : Map_labels.style array -> Map_labels.label -> bool
(** A tree without a name: drawn as a tree only, not placed as a label. *)

val of_labels : Map_labels.style array -> Map_labels.t -> float array
(** Every tree of a label chunk, named or not, in frame coordinates. *)

val along :
  Map_pack.float32s -> first:int -> count:int -> spacing:float -> float array
(** Trees along the polylines (separated by breaks) of a group of points: one at
    each end and at equal distances, the nearest to [spacing], in between; the
    end of a closed line, which is its start, only once. *)

val merge :
  near:float -> trees:float array list -> rows:float array list -> float array
(** All the [trees], and those of [rows] farther than [near] from each of them:
    trees are often mapped both ways. *)
