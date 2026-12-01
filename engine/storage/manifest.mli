(** The manifest of a stored table: a small text file.

    {v
    osm-ng table 1
    rows 360123
    row_group_size 65536
    row_groups 6
    dictionary 81234
    column "id" int
    column "refs" int list
    sorted_by "id"
    unique "id"
    end
    v}
    [dictionary] is the number of database strings the table may refer to. Column [i] is
    stored in the file [<i>.col] of the table's directory. *)

type t = {
  rows : int;
  row_group_size : int;
  row_groups : int;
  dictionary : int;
  columns : (string * Type.any) list;
  sorted_by : int list;  (** Positions in [columns]. *)
  unique : int list list;
}

val version : int

val file_name : string
(** ["manifest"]. *)

val column_file : int -> string
(** ["<i>.col"]. *)

val to_string : t -> string

val of_string : string -> t
(** @raise Storage_error.Error if the text is not a valid manifest. *)

val read : string -> t
(** [read dir] reads [dir/manifest].
    @raise Storage_error.Error *)

val write : string -> t -> unit
(** [write dir m] writes [dir/manifest]. *)
