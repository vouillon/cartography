(** Reading a PBF file: blobs are read sequentially by the calling domain,
    inflated and decoded in parallel by worker domains, and delivered to the
    consumer in file order.

    {[
      Reader.with_file path (fun r ->
          if not (Header.sorted_type_then_id (Reader.header r)) then ...;
          Reader.iter ~domains:4 r (fun block -> ...))
    ]} *)

type t

val open_file : string -> t
(** Opens the file and reads its header.
    @raise Wire.Malformed if the first blob is not a valid [OSMHeader].
    @raise Wire.Unsupported
      if the header requires a feature not in {!Header.supported_features}. *)

val header : t -> Header.t
val close : t -> unit

val with_file : string -> (t -> 'a) -> 'a
(** [open_file], then the function, then [close] (also on exceptions). *)

val default_domains : unit -> int
(** [Domain.recommended_domain_count () - 1], at least 1. *)

val iter : ?domains:int -> ?window:int -> t -> (Block.t -> unit) -> unit
(** [iter r f] decodes every [OSMData] blob of the file and calls [f] on each
    block, in file order, in the calling domain. Blobs of unknown type are
    skipped. Can be called once per [t].

    [domains] (default {!default_domains}) is the number of domains that inflate
    and decode. With [~domains:1] no domain is spawned: blocks are decoded in
    the calling domain. With [n > 1], [n] worker domains are spawned and joined
    before [iter] returns.

    Memory is bounded: at most [window] blobs (default [2 * domains + 2]) are
    read but not yet delivered.

    Errors (in reading, inflating, decoding or in [f]) are raised in the calling
    domain, in file order: the first error in the file is the one raised,
    whatever [domains], and [Wire.Malformed] messages are prefixed with the
    blob's index and offset. Workers are stopped and joined before the exception
    is re-raised. A block may be kept by [f] after it returns. *)

val decode_blob : File.blob -> Block.t
(** Inflates and decodes one [OSMData] blob (what the workers run). *)

val map_with :
  window:int ->
  async:((unit -> ('a, exn * Printexc.raw_backtrace) result) -> 'p) ->
  await:('p -> ('a, exn * Printexc.raw_backtrace) result) ->
  t ->
  (Block.t -> 'a) ->
  ('a -> unit) ->
  unit
(** [map_with ~window ~async ~await r prepare consume] reads [OSMData] blobs in
    file order, runs [fun () -> prepare (decode_blob blob)] via [async] up to
    [window] blobs ahead, and passes each result to [consume] in strict file
    order. Can be called once per [t]. All started tasks are awaited before
    returning or re-raising. *)
