(** The patches of an update of downloaded regions ({!Map_format.Patch_set}):
    the changed chunks and index pages of the new version of a map made from
    those of the version held, which the store keeps until the regions change
    version, instead of being fetched whole. When several versions were
    published since, those of each are applied in turn
    ({!Map_format.Patch_chain}, {!Map_format.Patch_plan}).

    Nothing here is needed for an update: whatever goes wrong (no patches on the
    server for one of the versions between, an index or a patch that cannot be
    read, a reference that is not in the store, a worker that dies), the chunks
    concerned are only not made, and the caller fetches them whole. But the loss
    of the network is an error, as elsewhere: the update stops, to go on later,
    rather than fetch much more than was announced. The chunks made are proved
    by their hash, by the store's worker, as those fetched ({!Store}). *)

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
    another version of the map and the server has them: one request for the
    chain ([None] when it answers 404, or does not lead from the version held),
    then one for the start of the index of each step. Rejected for lack of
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

type plan
(** Chunks and pages to make, and the requests for the patches of each step that
    it takes. *)

val nothing : plan

val plan : t -> chunks:int list -> pages:int list -> plan Promise.t
(** For those of these chunks and pages of the new manifest, not in the store,
    that can be made from what the store has by fetching less than their own
    bytes. Fetches the parts of the indexes that it lacks (rejected for lack of
    network). *)

val both : plan -> plan -> plan
(** The one, then the other: that of the map and that of the routing. *)

val is_empty : plan -> bool
val keys : plan -> string list

val references : plan -> string list
(** The keys of the chunks of the version held that {!run} reads from the store
    (to pin them against eviction until {!run} finishes). *)

val bytes : plan -> float
(** What {!run} fetches for it. *)

type result = {
  received : float;  (** Bytes. *)
  made : string list;  (** The keys of the chunks made: in the store. *)
  lost : string option;  (** The network was lost: the error. *)
}

type running = {
  result : result Promise.t;  (** Never rejected. *)
  abort : unit -> unit;
}

val run : Store.t -> plan -> progress:(float -> unit) -> running
(** Makes them, in a worker of its own ([patch_worker.ml]), one after the other:
    [progress] is given the bytes of {!bytes} dealt with. *)

val make_pages :
  Store.t ->
  ?map:t * int list ->
  ?routing:t * int list ->
  (unit -> 'a Promise.t) ->
  'a Promise.t
(** Makes those of these map and routing pages that can be, in one worker, pins
    them and their references while they are made and while [f] loads them
    ({!Map_pages.load}, {!Routing.fetch_pages}), and waits for the store mirror
    to reflect them before calling [f]. Rejected if the network is lost. *)

val max_range : int ref
(** The longest request ([rangemax], as for the chunks). *)
