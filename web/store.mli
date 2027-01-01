(** The offline store (M8), seen from the page: a dedicated worker
    ([web/store_worker.js], which documents the layout on disk and the crash
    safety) keeping map chunks, label chunks, routing chunks, terrain blobs and
    manifests in the origin private file system (OPFS), keyed by content hash.

    {b Keys.} A map or label chunk (or a page of a map's index file) is ["m"]
    followed by the BLAKE2b-128 of its bytes in hex (manifest versions 6 and 7),
    or ["s"] followed by their SHA-256/128 (version 8, December 11, 2026), as
    its manifest gives it ({!map_key}). Terrain blobs and routing cell-pack
    chunks and index pages (format 7) use ["s"] with the same SHA-256/128 scheme
    ({!routing_key}). The first letter names the hash function the worker checks
    the bytes with. A key names exactly one content: a cached chunk is valid for
    every manifest naming its key, and a regenerated map, whose manifest names
    other keys, can never be drawn with old chunks. A map rebuilt with the other
    hash names keys of the other letter: none of its old files is reused (they
    are evicted as usual).

    {b Verification.} Bytes are stored only after the worker checked their hash
    against their key ({!fetch}, {!put}). {!fetch} goes through the worker for
    that reason: the page receives only chunks whose bytes match the manifest it
    holds (the server may have regenerated the file since), each in its own
    buffer.

    {b Reads} ({!get}) check the length only by default (files are written
    whole, see the worker); [verify] in {!create} hashes them too.

    {b The page's mirror.} The set of keys present is known on the page ({!has},
    synchronous), from the worker's index at start and its later events (stored,
    removed); a key may still be gone by the time it is read (evicted meanwhile,
    or by another tab): {!get} then answers [None] and the caller fetches it.

    Everything here is asynchronous except {!has} and the counters; the main
    thread only posts messages and receives transferred buffers (0.03 to 0.13 ms
    of main thread per chunk read, against 0.18 to 0.26 ms reading OPFS from the
    main thread; measured: see web/README.md "Offline"). *)

open Js_of_ocaml

type t

val create :
  ?cap:float ->
  ?clear:bool ->
  ?verify:bool ->
  ?script:string ->
  unit ->
  t option Promise.t
(** Starts the worker ([script], default ["store_worker.js"]) and opens the
    store: [cap] bytes for the files no downloaded region holds (default: no
    cap; least recently used first beyond it), [clear] empties it first. Asks
    the browser to keep the origin's storage ([navigator.storage.persist()], see
    {!persisted}). [None] when the browser has no OPFS or workers, or no
    [crypto.subtle] in workers (both need a secure context: https or localhost),
    or the worker fails to start (the page then runs from the network only). *)

val map_key : Map_format.Map_manifest.content_hash -> string -> string
(** The key of a map or label chunk (or of an index page) from the map's hash
    function and its 16-byte hash (the manifest's). *)

val routing_key : string -> string
(** The key of a format-7 routing chunk or index page from its 16-byte
    SHA-256/128 digest (["s"] followed by 32 lowercase hex digits). *)

val has : t -> string -> bool

val forget : t -> string -> unit
(** Removes [key] from the page's mirror (when a direct worker-port read
    missed). *)

val verify : t -> bool
(** Whether reads verify content hashes ([?verify] in {!create}). *)

val get :
  t -> string -> length:int -> Typed_array.arrayBuffer Js.t option Promise.t
(** The bytes stored under a key (a buffer of their own), [None] if absent or of
    another length. *)

type fetched = {
  status : int;  (** HTTP status: 206, or 200 (the whole file). *)
  bytes : int;  (** Bytes received. *)
  chunks : (string * Typed_array.arrayBuffer Js.t option) list;
      (** Per item, in order: its bytes (a buffer of their own), or [None] when
          they do not hash to the key (the file changed on the server). *)
}

val fetch :
  t ->
  url:string ->
  first:float ->
  last:float ->
  ?store:bool ->
  (string * float * int) list ->
  fetched Promise.t * (unit -> unit)
(** [fetch t ~url ~first ~last items] fetches bytes [first..last] of [url] (an
    HTTP range request made by the worker), cuts out each item
    [(key, offset, length)] (offsets in the file), checks it against its key,
    stores it ([store], default [true]) and returns it. The second component
    aborts the request (the promise is then rejected). Rejected on a network
    error or an HTTP status other than 206 and 200. *)

val port : t -> Js.Unsafe.any option
(** A [MessagePort] to the store's worker, for another worker (the label worker,
    prototype): its [get], [fetch] and [abort] requests are answered on the port
    (ids from 1,000,000,000: the worker keys fetches by id); the events
    ([stored], [removed]) still come to the page, whose mirror stays right. *)

val put : t -> string -> Typed_array.arrayBuffer Js.t -> unit
(** Stores bytes under a key (checked by the worker first; refused if they do
    not hash to it). The buffer is transferred: it is unusable afterwards. *)

val remove : t -> string list -> unit

(** {1 Manifests} *)

type origin = Network | Stored

type manifest = {
  buf : Typed_array.arrayBuffer Js.t;
  origin : origin;
  identity : string;
      (** The hash of the manifest's bytes, hex ("": no store): SHA-256/128 for
          a map manifest of version 8, BLAKE2b-128 for the others (see the
          worker). *)
  previous : string option;  (** The identity stored before, if different. *)
}

val absolute : string -> string
(** A URL relative to the page, made absolute: the store's names. *)

val default_wait : float
val after : float -> unit Promise.t

val check_delay : float
(** When, after its start, a page that runs on a stored manifest asks for the
    network's, ms: once it has settled. *)

val stored :
  ?next:bool -> ?map:string -> t -> string -> manifest option Promise.t
(** The manifest stored for a URL: of the version whose files are in the store.
    [next]: the one kept aside ({!keep_aside}) takes its place first, if any, to
    be asked once the server is known to answer. [map]: only if it was stored
    with this identity of the map ({!replace}). *)

val replace :
  ?map:string ->
  t ->
  url:string ->
  Typed_array.arrayBuffer Js.t ->
  manifest Promise.t
(** The network's manifest, that the page runs on: replaces the stored copy,
    atomically, when its identity changed. [map]: of a routing manifest, the
    identity of the map it goes with. *)

val keep_aside :
  t -> url:string -> Typed_array.arrayBuffer Js.t -> string Promise.t
(** Keeps the network's manifest at a URL for later, if it is another than the
    stored one, which stays: nothing changes under the pages open. Its identity.
*)

val fetch_stable_manifest :
  load:(string -> Typed_array.arrayBuffer Js.t Promise.t) ->
  on_changed:(unit -> unit) ->
  t option ->
  string ->
  manifest Promise.t
(** For a file that changes very rarely (the directory of the relief): the
    stored copy at once if there is one, else the network's ([load], the only
    one without a store). The network is then asked in the background; when it
    has another version, it is kept aside, [on_changed] is called, and the next
    visit with a network starts on it. *)

val dataset : t -> url:string -> identity:string -> string list -> int Promise.t
(** Keys the manifest at [url] (of this identity) names. With the identity
    already recorded, they are added to its keys (a map manifest with pages
    names its chunks' keys as its pages load, M10). When the identity differs
    from the previous one, they replace them, and the previous version's keys
    that no other dataset nor region names are removed: the number removed.
    (Chunks of a changed map that are unchanged but on pages not loaded yet are
    then removed, and fetched again when needed.) *)

(** {1 Regions} *)

val pin : t -> tag:string -> string list -> unit Promise.t
(** Protects keys from eviction while a region downloads (under [tag]). *)

val unpin : t -> tag:string -> unit Promise.t

type region = {
  name : string;
  box : float array;
  bytes : float;
  keys : string list;
  update : bool;
      (** Of a region already there: not recorded if it was removed since. *)
}

type manifests = {
  map : string * Typed_array.arrayBuffer Js.t;
  routing : (string * Typed_array.arrayBuffer Js.t) option;
}
(** The manifests of a version of a map, with their URLs. *)

val commit_regions :
  t ->
  tag:string ->
  current:bool ->
  manifests ->
  region list ->
  (unit, string) result Promise.t
(** Records downloaded regions of a map (their keys must all be stored) and the
    version they are of: from then on, their keys are never evicted, and the
    manifests are kept with them ({!held}). All the regions of a map are of one
    version: refused if it changes and one of them is not given. One write of
    the index, atomic: a crash before it leaves the regions as they were, in the
    version they were of, and the downloaded files as ordinary cache entries.
    What only the version before needed is removed later, once no page may run
    on it; [current]: this page does not. *)

val delete_region : t -> running:bool -> string -> unit Promise.t
(** [running]: this page runs on the version of the regions, not on the newest
    ({!held}). *)

type held = {
  h_identity : string;
  h_buf : Typed_array.arrayBuffer Js.t;
  h_routing : (string * string * Typed_array.arrayBuffer Js.t) option;
      (** URL (absolute), identity, bytes. *)
}

val held : t -> string -> held option Promise.t
(** The version of the downloaded regions of the map at a URL: the only one
    known to be whole there without a network. *)

val add_held_keys : t -> url:string -> string list -> unit
(** Keys fetched for a version of the map that is not the newest one the store
    has seen: removed when the regions change version, unless they name them. *)

val set_on_network : t -> ([ `Lost of string | `Back ] -> unit) -> unit
(** [`Lost url]: a request of the worker for [url] failed for lack of an answer
    (not aborted, not an HTTP error), whoever made it (the page, the label or
    decode workers). [`Back]: the first answer after that. *)

(** {1 Control, statistics} *)

val sync : t -> unit Promise.t
(** Takes over the changes made to the downloaded regions by the other tabs
    since the store was opened: their files, and the version they are of. Also
    done before each write of the index. The files of the version before stay
    for this page. *)

val idle : t -> unit Promise.t
(** Resolved once every write is on disk and the index written. *)

val clear : t -> unit Promise.t

val clear_cache : t -> unit Promise.t
(** Removes all unpinned browsing-cache entries while keeping downloaded
    regions. *)

val set_cap : t -> float -> unit

val stats : ?keys:bool -> t -> Js.Unsafe.any Promise.t
(** The worker's counters and sizes (see the worker's [stats]), with the page's:
    [mirror] keys, [persisted]; with [keys], every key stored. *)

val persisted : t -> bool option
(** The answer of [navigator.storage.persist()], once known. *)

val key_count : t -> int
