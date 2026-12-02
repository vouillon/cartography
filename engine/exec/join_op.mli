(** Joins. The left input streams (its sink is returned); the right input was collected
    beforehand. *)

(** {1 Merge join} *)

type right
(** The right input, sorted on its keys. *)

val right_of_columns : Column.any array -> right
(** In memory, one chunk. *)

val right_of_store : Store.t -> right
(** In a store that spilled: chunks read back in order as the merge advances. *)

val merge_join :
  batch_size:int ->
  Logical.join_kind ->
  int list ->
  int list ->
  Type.any array ->
  right ->
  Sink.t ->
  Sink.t
(** [merge_join ~batch_size kind left_keys right_keys right_types right sink]: both
    inputs sorted on the keys (pairwise). For each left row, in order, the matching right
    rows in their order. *)

(** {1 Lookup join} *)

val lookup_join : Logical.join_kind -> int -> int -> Column.any array -> Sink.t -> Sink.t
(** [lookup_join kind left_key right_key right sink]: one [int] key; the right rows,
    unique on it for inner and left joins, indexed by {!Key_index}. The output follows
    the left rows in their order (a left join over a batch without selection keeps the
    left columns as they are). *)

val lookup_join_partitioned :
  batch_size:int ->
  scratch:Scratch.t ->
  budget:int ->
  Logical.join_kind ->
  int ->
  int ->
  Type.any array ->
  Type.any array ->
  Store.t ->
  Sink.t ->
  Sink.t
(** The same, for a right input in a store that spilled (which it takes over and frees):
    the right input is sorted by key if needed and cut into key ranges of at most half
    the budget; the left rows, numbered, are spilled to the partition of their key; the
    partitions are joined (in parallel, on the domain pool) and their outputs merged on
    the row numbers, which restores the left order. *)
