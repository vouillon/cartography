(** Where an operator pushes its output batches; [finish] is called once, after the last
    batch. *)

type t = { push : Batch.t -> unit; finish : unit -> unit }
