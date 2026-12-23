(** The patches of an update of downloaded regions ({!Map_format.Patch_set}):
    the changed chunks and index pages of the new version of a map made from
    those of the version held, which the store keeps until the regions change
    version, instead of being fetched whole.

    Nothing here is needed for an update: whatever goes wrong (no patches on the
    server, an index or a patch that cannot be read, a reference that is not in
    the store, a worker that dies), the chunks concerned are only not made, and
    the caller fetches them whole. But the loss of the network is an error, as
    elsewhere: the update stops, to go on later, rather than fetch much more
    than was announced. The chunks made are proved by their hash, by the store's
    worker, as those fetched ({!Store}). *)

open Js_of_ocaml

type t
(** The patches from the version held of a map, or of its routing, to another
    one. *)

val find :
  Store.t ->
  map_url:string ->
  identity:string ->
  Map_format.Map_manifest.t ->
  t option Promise.t
(** Those to this manifest, whose identity is [identity], if the store holds
    another version of the map and the server has them: one request, for the
    start of their index ([None] when it answers 404). Rejected for lack of
    network. *)

val find_routing :
  Store.t ->
  map_url:string ->
  chunks_url:string ->
  identity:string ->
  Map_format.Route_pack.cells_manifest ->
  t option Promise.t
(** The same for the routing cell pack of the regions of the map: those to this
    manifest, whose chunks are at [chunks_url]. *)

type job
(** A chunk, or a page, to make. *)

val jobs : t -> chunks:int list -> pages:int list -> job list Promise.t
(** Those of these chunks and pages of the new manifest, not in the store, that
    have a patch whose references are all in the store. Fetches the parts of the
    index that it lacks (rejected for lack of network). *)

val key : job -> string

val bytes : job list -> float
(** What {!run} fetches for them. *)

type result = {
  received : float;  (** Bytes. *)
  made : string list;  (** The keys of the chunks made: in the store. *)
  lost : string option;  (** The network was lost: the error. *)
}

type running = {
  result : result Promise.t;  (** Never rejected. *)
  abort : unit -> unit;
}

val run : Store.t -> job list -> progress:(float -> unit) -> running
(** Makes them, in a worker of its own ([patch_worker.ml]), one after the other:
    [progress] is given the bytes of {!bytes} dealt with. *)

val make_pages : Store.t -> t option -> int list -> unit Promise.t
(** Makes those of these pages that can be, before they are loaded
    ({!Map_pages.load} fetches the others). *)

val max_range : int ref
(** The longest request ([rangemax], as for the chunks), a phone holding one at
    a time. *)
