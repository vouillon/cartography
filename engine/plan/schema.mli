(** The columns flowing along one edge of a plan, and name resolution.

    Each column has a name, a type, an [id], and two labels used to resolve
    references:
    - its [origin], the table declaration it was read from, kept as long as the
      column passes through operators unchanged and unrenamed;
    - its [alias], set by [Q.alias].

    The [id] identifies the data: a column keeps its id through operators that
    pass it through (even renamed), and computed columns get a fresh one.
    Physical properties (sort order, uniqueness) are stated on ids.

    Resolution rules:
    - A descriptor [T.c] matches the columns named [c] whose origin is [T].
    - [col "c"] matches the columns named [c]; [col "a.c"] those named [c] whose
      alias is [a], or, without an alias, whose origin is table [a].
    - If several columns match, those without an alias are preferred. Any
      remaining ambiguity, or no match, is an error. So after
      [q |> Q.join ~on (q' |> Q.alias "r")], a reference to a column present on
      both sides means the left one, and [col "r.c"] the right one. *)

type entry = {
  id : int;
  name : string;
  ty : Type.any;
  origin : Expr.table_id option;
  alias : string option;
}

type t = entry array

val fresh_id : unit -> int
val of_table : Table.t -> t

val display : entry -> string
(** ["alias.name"], ["table.name"] or ["name"]. *)

val describe : t -> string
(** All columns with their types, for error messages. *)

val resolve : context:string -> t -> 'a Expr.t -> int
(** The position of the column an expression refers to. The expression must be a
    descriptor or a [col] reference, possibly under [as_].
    @raise Error.Error
      if it is not a reference, matches no column or matches several. The
      message names the column and lists the available ones. *)

val is_ref : 'a Expr.t -> bool
(** Whether {!resolve} accepts the expression. *)

val ids : t -> int list
val position_of_id : t -> int -> int
