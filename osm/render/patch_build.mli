(** The files of patches from an older build to a new one
    ({!Map_format.Patch_set}), whatever they are of: the part common to
    {!Map_patch} and {!Route_patch}, which say what the items are and which old
    ones a new one resembles.

    An item that the old build does not have is given a patch from at most a few
    of its items; none if the patch is not a quarter smaller than the item, if
    nothing old resembles it, or if the client's code does not give its bytes
    back. One from a single old item is taken when it is at most 5% longer than
    the best from several. Else there is also a patch aside, on the same
    condition, from the one of them that gives the shortest, for the clients
    that lack the others. Every patch is applied, as the client does, before it
    is written.

    {b Cost.} The items are read as they are needed, some consecutive ones a
    task: memory is a few MB per domain, whatever the size of the builds, and
    some 30 bytes per item, index included. The files do not depend on the
    number of domains ([Engine_pool.Pool]). *)

module Unpack = Map_format.Chunk_unpack

(** {1 A build} *)

type reader
(** Reads of the data file, from one task. *)

type side = {
  file : string;  (** The manifest, as messages name it. *)
  identity : string;  (** 16 bytes. *)
  data : string;  (** The path of the data file (of its first part). *)
  parts : float array;  (** {!Map_format.Parts}. *)
  items : int;
  kind : int -> Unpack.kind;
  hash : int -> string;  (** SHA-256/128. *)
  length : int -> int;  (** The bytes that a client fetches. *)
  bytes : reader -> int -> string;  (** These bytes. *)
}

val with_reader : side -> (reader -> 'a) -> 'a

val read : reader -> offset:float -> length:int -> string
(** @raise Failure if the file is shorter. *)

val cached : int -> (int -> 'a) -> int -> 'a
(** [cached n f]: [f], its last [n] values kept, for one task. *)

(** {1 Patches} *)

type counts = {
  patches : int;
  whole_bytes : int;  (** What a client fetches of these chunks without. *)
  patch_bytes : int;
  aside : int;  (** The patches aside. *)
  aside_bytes : int;
  left : int;  (** The changed chunks without a patch. *)
  left_bytes : int;
}

type result = {
  patches_file : string;  (** The first part. *)
  parts : int;
  aside_file : string;  (** Of the patches aside: there if they have parts. *)
  aside_parts : int;
  index_file : string;
  index_bytes : int;
  chain_file : string;
  steps : int;  (** In this file. *)
  counts : (string * counts) list;  (** By class, as given. *)
  reasons : (string * int) list;  (** Why chunks have none, and how many. *)
}

val total : result -> counts

val default_max_bytes : int
(** 480 MB: below the largest file that is cached (web/deploy_map.py). *)

val write :
  ?max_bytes:int ->
  ?steps:Map_format.Patch_chain.step list ->
  old:side ->
  side ->
  name:string ->
  chain_name:string ->
  dir:string ->
  task_items:int ->
  classes:string list ->
  class_of:(int -> int) ->
  once:bool ->
  references:(old:reader -> reader -> int -> int list list) ->
  unit ->
  result
(** Writes in [dir] the patches, in as many parts as it takes for none to exceed
    [max_bytes] (an item whose patch alone does has none), then their index,
    named after [name] (a data file) as {!Map_format.Patch_set} says, then
    [chain_name], the {!Map_format.Patch_chain}: [steps], those to the old
    build, and this one.

    The patches of [task_items] items are a task: [references ~old r], called
    once for each, gives sets of old items to make a new one from; the set that
    gives the smallest patch is taken. [class_of]: the position in [classes] of
    the class where an item is counted. [once]: of the items with the same
    bytes, only the first is given a patch and counted, and the index names it
    for the others. The parts that a run before left beyond the last one are
    deleted.
    @raise Failure
      if the builds are the same, or if an item differs from its hash.
    @raise Invalid_argument as {!Map_format.Patch_set.writer} and [finish]. *)

module For_testing : sig
  val first_with : int -> (int -> string) -> string -> int option
  (** [first_with n hash]: finds the first of [n] items with a hash. *)
end
