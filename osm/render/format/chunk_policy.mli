(** The decisions of the chunked map client that do not touch the browser: which
    tier to draw, which byte ranges to request, which chunks to evict. Pure
    code, shared with the native tests (the browser runs exactly this). *)

(** {1 Tiers} *)

val tier_for_zoom : Map_manifest.tier array -> zoom:float -> int
(** The tier whose zoom range holds [zoom] (the first below its range, the last
    above). *)

val choose_tier :
  Map_manifest.tier array ->
  current:int option ->
  hysteresis:float ->
  zoom:float ->
  int
(** With hysteresis: the current tier is kept while [zoom] is within its range
    widened by [hysteresis] below it; otherwise {!tier_for_zoom}. Not above:
    what the finer tier adds appears from its least zoom ({!Appear}). With
    [current = None] (the first view), {!tier_for_zoom}. *)

(** {1 Requests} *)

type 'a range = {
  first : float;
  last : float;  (** Inclusive, bytes. *)
  items : 'a list;
}

val coalesce :
  ?parts:float array ->
  ?max_length:int ->
  max_gap:int ->
  (float * int * 'a) list ->
  'a range list
(** [coalesce ?parts ~max_gap spans]: spans [(offset, length, item)] (any order)
    merged into ranges, in increasing order: two spans are in one range when
    they belong to the same part of [parts] (default [[||]], one part), the gap
    between them is at most [max_gap] bytes (adjacent spans have a gap of 0),
    and the merged range is at most [max_length] bytes long (a single longer
    span is a range of its own). Each range lists its items in offset order. *)

(** {1 Cache} *)

module Lru : sig
  type 'k t
  (** Entries with a size in bytes, ordered by last use. *)

  val create : unit -> 'k t

  val add : 'k t -> 'k -> bytes:int -> unit
  (** Adds (or replaces) an entry, as the most recently used. *)

  val touch : 'k t -> 'k -> unit
  (** Marks an entry used now (no effect if absent). *)

  val remove : 'k t -> 'k -> unit
  val mem : 'k t -> 'k -> bool
  val length : 'k t -> int
  val iter : ('k -> unit) -> 'k t -> unit

  val bytes : 'k t -> int
  (** Total size. *)

  val victims : 'k t -> limit:int -> keep:('k -> bool) -> 'k list
  (** The entries to evict, least recently used first, so that the total falls
      to at most [limit], skipping the entries [keep] protects (if those alone
      exceed [limit], all the others). Does not remove them. *)
end
