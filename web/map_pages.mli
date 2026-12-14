(** The pages of a chunked map's index file (manifest format 5, M10; see
    {!Map_format.Map_manifest} "Pages"): fetched when a view or a region needs
    them, and read into the manifest ({!Map_format.Map_manifest.load_page}),
    which is shared (the loader and the offline store see the chunks a page
    names once it is loaded).

    {b Fetching.} Pages are fetched by HTTP range on the index file, consecutive
    ones coalesced (requests up to 1 MB). With the offline store, a page is a
    content unit like a chunk: its key is ["m"] and its BLAKE2b-128, or ["s"]
    and its SHA-256/128 (the manifest's, {!Store.map_key}), a stored page is
    read from the store, and the others are fetched through the store's worker,
    which checks them against their hash and keeps them (so that a reload
    offline finds them). Without the store, a page is not hashed (as chunks are
    not), only checked for consistency with the manifest by
    {!Map_format.Map_manifest.load_page}. A page whose fetch failed is not asked
    again for 1 s, then 2, 4... up to 30 s. *)

open Js_of_ocaml

type t

val create : ?store:Store.t -> Map_format.Map_manifest.t -> url:string -> t
(** [url]: the index file. *)

val manifest : t -> Map_format.Map_manifest.t

val on_load : t -> (int list -> unit) -> unit
(** Called with the pages just read into the manifest. *)

val key : Map_format.Map_manifest.t -> int -> string
(** The store key of a page. *)

val chunk_keys : Map_format.Map_manifest.t -> int -> string list
(** The store keys of a loaded page's chunks. *)

val request : t -> int list -> on_error:(string -> unit) -> unit
(** Starts loading those of the pages that are not loaded, not loading and not
    waiting after a failure. *)

val load : t -> int list -> unit Promise.t
(** Resolved once every page given is loaded (rejected if one fails). *)

val retry_delay : t -> float
(** Milliseconds until the next page waiting after a failure may be asked again
    ([infinity]: none waits). *)

val loaded_count : t -> int

val requests : t -> int
(** Requests made to the network (store reads not counted). *)

val bytes : t -> float
(** Bytes received from the network. *)
