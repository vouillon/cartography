(** The levels of tier 0 of an index ({!Rtree}) as engine queries: the builder
    written as a chain of group-aggregates. {!Rtree.build} does not use it (it
    streams the box columns once into arrays, see the measurements in the M5
    report); it is kept as an independent statement of what the levels are, to
    test the builder against.

    Each level is a query with the columns [node] (the box's position in its
    level, from 1) and [min_x], [min_y], [max_x], [max_y] (null for an empty
    box). *)

open Engine

val leaf_level :
  Table.t ->
  order:Exprs.t ->
  leaf_rows:int ->
  box:Rtree.box_columns ->
  threshold:int ->
  Q.t
(** Boxes of the leaf pages: [leaf_rows] consecutive rows in the order [order]
    (which must be the table's order, and total: the window numbering the rows
    requires it), leaving out rows with an invalid box or an extent above
    [threshold]. *)

val parent_level : fanout:int -> Q.t -> Q.t
(** The level above: one box per [fanout] consecutive boxes. *)
