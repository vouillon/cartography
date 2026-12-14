(** Row functions: zero or more output rows per input row
    ({!Physical.Flat_map}).

    Streams: each input batch gives output batches of at most [batch_size] rows,
    in input order, the rows emitted from one input row being consecutive. Holds
    no batch between calls. *)

val flat_map :
  batch_size:int ->
  inputs:Rexpr.any array ->
  passthrough:int list ->
  outputs:(string * Type.any) array ->
  kept:int list ->
  ordinal:bool ->
  name:string ->
  origin:Expr.table_id ->
  Logical.row_fn ->
  Sink.t ->
  Sink.t
