(** Joins. The left input streams (its sink is returned); the right input was
    collected beforehand. *)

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
(** [merge_join ~batch_size kind left_keys right_keys right_types right sink]:
    both inputs sorted on the keys (pairwise). For each left row, in order, the
    matching right rows in their order. *)

(** {2 A right side shared by tasks} *)

type shared
(** A right store read by several tasks at once, each joining a piece of the
    left input that may start anywhere in the key order. *)

val share : scratch:Scratch.t -> Store.t -> int list -> shared
(** [share ~scratch store right_keys] closes the store and keeps the key of the
    first row of each of its chunks (decoding only the key columns, on the
    domain pool). The store stays owned by the caller, who frees it once every
    view is released. *)

val unshare : shared -> unit
(** Drops the chunks still decoded, once every view is released. *)

val shared_view : shared -> right * (unit -> unit)
(** A view for one task, and the function that releases the chunks it holds.
    Chunks decoded from disk or a table are shared by the views (decoded once
    while held, kept among the last few released, counted in the budget
    meanwhile). A merge join over it seeks its first left key: the output is the
    same as over {!right_of_store}. *)

(** {1 Lookup join} *)

type lookup
(** A built index of the right rows, with their gatherers: read only, shared by
    tasks. *)

val lookup_prepare :
  ?out_right:int array ->
  Logical.join_kind ->
  int ->
  Column.any array array ->
  lookup
(** [lookup_prepare ?out_right kind right_key chunks]. *)

val lookup_sink :
  ?out_left:int array ->
  lookup ->
  Logical.join_kind ->
  int ->
  Sink.t ->
  Sink.t
(** [lookup_sink ?out_left prepared kind left_key sink]: as {!lookup_join}. *)

val lookup_free : lookup -> unit
(** Frees the {!Key_index} backing [prepared]. Caller must ensure no probes are
    active. *)

val lookup_join :
  Logical.join_kind -> int -> int -> Column.any array array -> Sink.t -> Sink.t
(** [lookup_join kind left_key right_key chunks sink]: one [int] key; the right
    rows, in chunks (at least one, never concatenated), unique on it for inner
    and left joins, indexed by {!Key_index}. The output follows the left rows in
    their order (a left join over a batch without selection keeps the left
    columns as they are). *)

val lookup_join_partitioned :
  ?sorted:bool ->
  ?out_left:int array ->
  ?out_right:int array ->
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
(** The same, for a right input that does not fit in the budget with its index,
    in a store (which it takes over and frees): the right input is sorted by key
    if needed and cut into key ranges whose rows and index take at most
    [budget / (2 * domains)] (as many partitions are joined at once as there are
    domains); the left rows, numbered, are spilled to the partition of their
    key; the partitions are joined (in parallel, on the domain pool) and their
    outputs merged on the row numbers, which restores the left order. [~sorted]
    (default [false]): the right input is known to be sorted by its key (not
    checked). *)
