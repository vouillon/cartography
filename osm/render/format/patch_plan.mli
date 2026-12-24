(** Which patches a client fetches to go from the version it holds to the newest
    one, through the steps between the two ({!Patch_set}, {!Patch_chain}), and
    in what order. Pure code, shared with the native tests; the reads and the
    requests are the caller's ([web/patches.ml]).

    The versions are numbered from 0, held, to [n], the newest: step [s] goes
    from [s] to [s + 1]. For the items wanted of the newest one, {!next} asks
    for what the indexes say, step by step from the last one back; then
    {!finish} chooses, knowing which items of version 0 are held. A chunk of a
    version between is made from the same patches whichever chunks need it: they
    are fetched once. *)

(** {1 Which} *)

type t

val create : steps:int -> int list -> t
(** For these items of the newest version. *)

val next : t -> (int * int list) option
(** A step, and items of the version it makes: what its index says of them is
    needed. [None]: nothing more is. *)

val give : t -> int -> (int -> Patch_set.item option) -> unit
(** The answer to the last {!next}, of this step; [None]: nothing known. *)

val old_items : t -> int list
(** The items of version 0 that may be used, once {!next} asks for nothing. *)

type node = private {
  step : int;
  item : int;  (** In the version that this step makes. *)
  patch : Patch_set.patch;
  sources : source list;  (** The references of the patch. *)
  mutable id : int;  (** In the {!window}s: its number, from 0. *)
  mutable taken : bool;
  mutable mark : int;
  mutable last : int;
  mutable live : bool;
}
(** A patch to apply. (The last fields are for this module.) *)

and source = Held of int  (** Of version 0. *) | Made of node

val finish : t -> held:(int -> bool) -> whole:(int -> int) -> (int * node) list
(** The items wanted that are to be made, in order, each from its node. The
    others are to be fetched whole: they cannot be made, or the patches that
    they need and that no other item does are not smaller than [whole], the
    bytes of the item. *)

(** {1 In what order}

    The items are made one after the other. What a client keeps meanwhile is
    bounded: the patches are fetched by {e windows} of consecutive items, those
    of a window together, and what is needed again after its window is kept, up
    to a limit. *)

type file = { of_step : int; aside : bool; part : int }
(** A file of patches. *)

type window = {
  requests : (file * node Chunk_policy.range) list;
      (** In the order in which they are needed. None spans two files. *)
  nodes : node list;
      (** Those of the patches fetched, each after its sources. *)
  items : (int * node) list;  (** To be made now. *)
  forget : int list;  (** The nodes of no use after it. *)
}

val windows :
  ?window:int ->
  ?kept:int ->
  max_length:int ->
  max_gap:int ->
  (int * node) list ->
  window list
(** The items of {!finish}, in windows of at most [window] bytes of patches (2
    MB; more if one item needs more), at most [kept] bytes (4 MB) staying from
    one to the next: beyond, all are forgotten, and fetched again if they are
    needed. The requests: as {!Chunk_policy.coalesce}. *)

val bytes : window list -> float
(** Of all the requests. *)
