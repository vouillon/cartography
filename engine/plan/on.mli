(** Join conditions: lists of [(left column, right column)] pairs of the same type,
    written as list literals, e.g. [~on:[ Way_nodes.node, Nodes.id ]]. See {!Exprs} for
    the list syntax. *)

type t = [] : t | ( :: ) : ('a Expr.t * 'a Expr.t) * t -> t
type pair = Pair : 'a Expr.t * 'a Expr.t -> pair

val to_list : t -> pair list
val of_list : pair list -> t
