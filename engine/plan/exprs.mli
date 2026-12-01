(** Lists of expressions of different types.

    The constructors are named [[]] and [(::)], so list literals work:
    [Q.select [ Way_tags.way; Way_tags.value |> as_ "category" ]] mixes an [int] and a
    [string] expression. The literal syntax needs the expected type to be known (it is,
    when the list is written as a function argument); a list built by program can use
    {!of_list}. *)

type t = [] : t | ( :: ) : 'a Expr.t * t -> t

val to_list : t -> Expr.any list
val of_list : Expr.any list -> t
