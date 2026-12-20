(** Checking the [Sort.Type_then_ID] order: nodes, then ways, then relations,
    with strictly increasing ids within each type (signed comparison). The order
    is a writer's convention, announced in the header, not a guarantee of the
    format: it must be verified.

    Feed the blocks in file order; the first violation is kept. *)

type violation = {
  block : int;  (** Index of the block, 0-based, in delivery order. *)
  kind : Block.kind;
  id : int;
  previous_kind : Block.kind;
  previous_id : int;
}

type t
type block_check

val create : unit -> t

val check_block : Block.t -> block_check
(** Verifies intra-block order (safe to run concurrently on worker domains). *)

val add_checked : t -> block_check -> unit
(** Applies a pre-checked block in file order, verifying cross-block boundaries.
*)

val add : t -> Block.t -> unit

val violation : t -> violation option
(** The first violation seen so far, if any. *)

val to_string : violation -> string
(** E.g. ["block 3: way 12 after way 15"]. *)
