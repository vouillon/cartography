(** K-way merge of sorted sources with a loser tree. *)

type source

val source : (unit -> Column.any array option) -> source
(** A source reading chunks (all with the same columns) in order, until [None]. *)

val merge :
  batch_size:int -> keys:int list -> Type.any array -> source array -> (Batch.t -> unit) -> unit
(** [merge ~batch_size ~keys types sources emit]: the rows of every source, each sorted by
    the columns at [keys], in that order (nulls first). Between equal rows, those of a
    lower-numbered source come first: merging the runs of a stable sort in input order
    gives the order of the stable sort. Output batches have at most [batch_size] rows. *)

val compare_rows : int list -> Column.any array -> int -> Column.any array -> int -> int
