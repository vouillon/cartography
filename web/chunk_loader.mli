(** Which chunks of a chunked map to fetch, keep and draw, for the current view.

    {b Selection.} The tier is chosen from the zoom with hysteresis
    ({!Map_format.Chunk_policy.choose_tier}); the chunks of that tier whose box
    meets the view (widened by a margin) are found by walking the manifest's
    tree ({!Map_format.Map_manifest.search}). The visible chunks of tier 0 (the
    coarsest, a few small chunks) are always wanted too: they are the fallback
    that keeps frames from going blank.

    {b Pages} (M10, manifest format 5): in a tier whose chunk records are in
    pages of the index file, the view's pages (of tier [k] and its labels, with
    the margin, and of tier 0) are asked for first ({!Map_pages}); the search
    finds the chunks of loaded pages only, so a tier counts as complete in a
    view only once its pages there are loaded (until then tier 0, whose few
    chunks are in the manifest, is drawn under it). Pages stay loaded (they are
    part of the manifest; {!reset} keeps them).

    {b Fetching.} Missing chunks are requested by HTTP range on the data file,
    adjacent ones coalesced into one request
    ({!Map_format.Chunk_policy.coalesce}, gaps up to [max_gap] bytes, requests
    up to 1 MB), at most [max_in_flight] at a time, in this order: tier 0, the
    geometry meeting the view (no margin), the label chunks meeting it, the
    geometry of the margin, its label chunks; nearest to the view centre first
    within each (a request takes the first place of its chunks; label chunks
    follow every geometry chunk in the data file, so a request hardly ever holds
    both). The map of the view is drawn before its labels are read: since points
    of interest and house numbers, a dense view has hundreds of label chunks
    (445 at zoom 14 over Paris), which took the first 550 ms of a reload while
    only tier 0 was drawn. No label chunk is requested before the pages of the
    view's geometry are loaded (else, on a fresh page, a label set whose chunks'
    records are in the manifest went first: 36 of the 86 label chunks of Paris
    at zoom 14 read before its geometry), nor before the view's geometry is
    loaded, or 500 ms after it stopped being (requested with it, the label
    chunks' answers could come first). A request none of whose chunks is still
    wanted is aborted ([AbortController]). An answer of 200 (a server ignoring
    ranges) is handled too (the chunks are then found at their offset in the
    whole file). A request that fails (offline, an HTTP error) leaves its chunks
    waiting 1 s, then 2, 4... up to 30 s before they are asked again.

    {b Offline store} (M8, with [?store]): a missing chunk whose key
    ({!Store.map_key} of its hash) is in the store is read from it (up to 16 at
    a time, not an HTTP request); the others are fetched by range as above, but
    through the store's worker ({!Store.fetch}), which checks each chunk against
    the manifest's hash before the page sees it or the disk keeps it. A chunk
    whose bytes do not match (the server rebuilt the map since the manifest was
    read) is never drawn nor asked for again ([stale] in {!stats}, an error
    reported). The GPU cache below is unchanged: the store is the level under
    it.

    {b Upload.} Each chunk of an answer is read in place
    ({!Map_format.Map_chunk.read} on a sub-source of the response's
    [ArrayBuffer], no copy) and uploaded ({!Chunk_renderer.upload}); the buffer
    is then dropped.

    {b Budget} ([?budget], ms): without one, every chunk of an answer is read
    and uploaded in the task that receives it. With one, the chunks received go
    to a queue (they stay loading), worked on while the chunks handled since the
    last {!update} (a frame) took less than the budget, at least one chunk per
    frame: in the task that receives an answer, then in a task of their own
    after each {!update} while the queue is not empty; in the order of the
    requests above (as received within each class), chunks no longer wanted
    first. A chunk no longer wanted when its turn comes is dropped (asked for
    again if wanted again). Queued chunks count as in flight; {!settled} waits
    for them.

    {b Cache.} Uploaded chunks are kept in an LRU bounded by [limit] bytes (GPU
    bytes, {!Chunk_renderer.bytes}); evicted chunks have their GPU resources
    freed. Wanted and drawn chunks are never evicted (so the cache can exceed
    its limit only when one view needs more).

    {b Loaders of one cache} ([create ~share]; the distant pictures of the
    tilted view): each chooses, asks for and draws the chunks of its own view,
    with its own requests, decode worker and queue; a chunk loaded by one is
    there for all, once on the GPU. The cache owns the chunks: it frees only
    those that no loader wants nor draws, the least recently drawn by any of
    them first. A chunk wanted by several is asked for by the first of them (in
    the order they were made) only, and a chunk that arrives is kept if any of
    them wants it. A loader whose view is no longer shown must {!rest}, else its
    last view stays wanted. While others than the first work, the cache may hold
    more than [limit]: what their views want and two thirds of [limit], up to
    7/4 of it.

    {b Drawing} ({!passes}): the chunks of the current tier when all its visible
    ones are loaded; otherwise first the tier nearest to it whose visible chunks
    are all loaded (tier 0 at worst, once loaded), then the loaded chunks of the
    current tier on top.

    {b Labels} (M9): the label chunks of the current tier meeting the view (with
    the margin) are wanted too, read and checked on arrival
    ({!Map_format.Map_labels.read}) and kept, decoded, in the same cache
    (counted at twice their size); {!labels} gives them only as a complete set,
    so that the placement does not depend on the order they arrive in. Until
    then a label chunk arriving changes nothing drawn and asks for no frame
    ([on_change]). *)

open Js_of_ocaml

type t

type timing = {
  chunk : int;
  length : int;  (** Bytes. *)
  triangles : int;
  read_ms : float;  (** {!Map_format.Map_chunk.read} (views, checks). *)
  decode_ms : float;  (** Coded triangles to indices (0 for other fills). *)
  upload_ms : float;  (** The rest: textures and buffers (and [check_ms]). *)
  check_ms : float;
      (** Of which the [getError] after the upload ([check]; else 0). *)
  at : float;  (** [performance.now ()] when its reading started. *)
  nth : int;  (** Its position in the task that handled it (0: the first). *)
}
(** The main-thread time of one chunk's arrival. *)

type source =
  | Network  (** An HTTP answer. *)
  | Store  (** A read from the offline store. *)
  | Queue
      (** No answer: a slice of the queue of chunks received (with a budget). *)

type delivery = {
  at : float;  (** [performance.now ()] when its handling started. *)
  chunks : int;
      (** Chunks read and uploaded in it (any received before, with a budget).
      *)
  bytes : int;  (** Bytes of the answer. *)
  source : source;
  receive_ms : float;
      (** Reading and uploading those chunks (the sum of their {!timing}s). *)
  evict_ms : float;
  refill_ms : float;  (** Asking for more. *)
  total_ms : float;
}
(** One task of the main thread that handled chunks: an answer (an HTTP range, a
    store read), or a slice of the queue. *)

type stats = {
  tier : int;
  visible : int;  (** Chunks of the tier in the view. *)
  loaded : int;
      (** Chunks on the GPU, in the cache (and [cached_bytes], [limit_bytes]: of
          all the loaders that share it). *)
  in_flight : int;
      (** Chunks being fetched, or received and queued (with a budget). *)
  cached_bytes : int;
  limit_bytes : int;
  fetched_bytes : float;
      (** Bytes received: from the network (gaps included) and the store. *)
  requests : int;  (** HTTP requests (store reads are not counted). *)
  aborted : int;  (** Requests cancelled. *)
  uploads : int;
  upload_ms : float;
      (** Main-thread time to read and upload the chunks, in all. *)
  upload_max_ms : float;
  decode_ms : float;  (** Of which decoding coded triangles, in all. *)
  decode_max_ms : float;
  complete : bool;
      (** All visible chunks of the tier are drawn (no fallback), its pages
          there loaded. *)
  fallback : int;  (** The tier drawn underneath, or -1. *)
  drawn_chunks : int;
  zero_copy : bool;
      (** The points of the last chunk read went to the GPU without a copy: a
          view of its response's buffer (format 2), of the wasm decoder's memory
          (format 3). *)
  label_chunks : int;
      (** Label chunks of the tier in the view (with the margin). *)
  labels_complete : bool;
  store_hits : int;  (** Chunks read from the offline store. *)
  store_bytes : float;  (** Their bytes (counted in [fetched_bytes] too). *)
  stale : int;
      (** Chunks refused: their bytes on the server differ from the manifest. *)
  pages : int;
      (** Pages of the index file (0: none, every chunk in the manifest). *)
  pages_loaded : int;
  page_requests : int;
      (** HTTP requests for pages (not counted in [requests]). *)
  page_bytes : float;
      (** Bytes they received (not counted in [fetched_bytes]). *)
  label_reads : int;  (** Label chunks read (their reading started). *)
  early_labels : int;
      (** Of which while the visible chunks of the tier were not all loaded (or
          its pages there): the map of the view comes first, so few. *)
}

val create :
  ?share:t ->
  ?limit:int ->
  ?max_in_flight:int ->
  ?max_gap:int ->
  ?max_length:int ->
  ?margin:float ->
  ?hysteresis:float ->
  ?budget:float ->
  ?check:bool ->
  ?store:Store.t ->
  ?decode_worker:Decode_worker.t ->
  pages:Map_pages.t ->
  Chunk_renderer.t ->
  Map_format.Map_manifest.t ->
  data_url:string ->
  on_change:(unit -> unit) ->
  t
(** [share]: another loader of the same map and renderer, whose cache it shares
    (see above; then [limit] is not used). [limit] in bytes (default 96 MB),
    [max_in_flight] 6, [max_gap] 32 kB, [max_length] (of a request) 1 MB,
    [margin] 0.1 (of the view's size, on each side), [hysteresis] 0.3 zoom
    levels. [on_change] is called when chunks arrive that change the drawing or
    the label set (to redraw). [budget] (ms, default none): see Budget above.
    [check] (default [false]): [getError] after each chunk uploaded, to tell
    which upload made a WebGL error. Off, errors are found by the renderer's
    periodic check and by {!Gl.errors}: [getError] is a round trip to the GPU
    process that waits for every command sent before it, 2 ms per chunk on a
    Pixel 8a, 8 to 9 ms right after a frame. *)

val update : ?keep_spent:bool -> t -> Camera.t -> unit
(** Selects, cancels, requests and evicts for the camera's view. When
    [keep_spent] is [true] (default [false]), preserves the current frame's
    spent upload time (for loaders sharing a budget via {!share_budget}). *)

val rest : t -> unit
(** Its view is no longer shown: it wants and draws nothing until the next
    {!update}, and its requests are cancelled. What it had loaded stays in the
    cache as long as there is room. *)

val passes : t -> Chunk_renderer.chunk list list
(** What to draw, for the view of the last {!update}. *)

val loaded_chunks : t -> Chunk_renderer.chunk list
(** All geometry chunks currently resident in the loader's LRU cache, those
    loaded by the others that share it too. *)

val sees : t -> Camera.t -> int list -> int list
(** The chunks, of these, that meet another view. *)

val drawn_in : t -> Camera.t -> int list
(** Those of {!passes} that do, but for what stands in for chunks not there yet.
*)

val touched : t -> int
(** Monotonic counter incremented whenever loaded geometry chunks change, by any
    of the loaders that share the cache. *)

val labels : t -> (int * Map_format.Map_labels.t) list option
(** The label chunks of the current tier meeting the view (with the margin),
    once they are all loaded, with their indices; until then the last such set,
    if of the same tier; [None] if there is none (or labels are off). *)

val set_labels : t -> bool -> unit
(** Whether to fetch label chunks (default [true]). *)

val set_remote_labels : t -> bool -> unit
(** [labelworker=1] (prototype): the label chunks of the view are still chosen
    ({!label_request}) and their index pages loaded, but not fetched: the label
    worker fetches them ({!Label_remote}). {!labels} then gives none, and
    {!settled} does not wait for them. *)

type label_request = {
  key : int list;
      (** The label chunks of the current tier meeting the view (with the
          margin), in the order {!labels} would give them. *)
  pages_ok : bool;
      (** Their pages are all loaded (else some may be missing). *)
  geometry_pages_ok : bool;
      (** The pages of the view's geometry are loaded (of its tier and of tier
          0, without the margin): its label chunks may be fetched. Until then
          the loader fetches none (the map of the view before its labels: a set
          whose records are in the manifest would otherwise be read before the
          geometry, whose records wait for their pages, on a fresh page). *)
  view_requested : bool;
      (** And the view's geometry is all requested (being read or loaded): the
          view's label chunks come next in the loader's order. *)
  map_ok : bool;  (** The view's geometry is loaded (its pages and chunks). *)
}

val label_request : t -> label_request
val stats : t -> stats
val set_hysteresis : t -> float -> unit
val set_budget : t -> float option -> unit

val share_budget : from:t -> t -> unit
(** Shares the per-frame upload-time accumulator from [from] into the second
    loader so multiple loaders stay within one combined frame budget. *)

val complete : t -> bool
(** What {!passes} draws has everything for the view, perhaps from the next
    tier: not only the main lines of the coarsest one. *)

val complete_in : t -> Camera.t -> bool
(** Same as {!complete}, restricted to chunks and index pages meeting the given
    sub-view (e.g. the near 3D picture inside a wider loader view). *)

val settled : t -> bool
(** Nothing in flight and the current tier complete, its label chunks included.
*)

val timings : t -> timing list
(** Every chunk received since the start or {!clear_timings}, in order. *)

val deliveries : t -> delivery list
(** Every answer handled since the start or {!clear_timings}, in order. *)

val clear_timings : t -> unit
(** Forgets the {!timings} and the {!deliveries}. *)

val forget_tier : t -> unit
(** The next {!update} chooses the tier from the zoom alone (no hysteresis). *)

val reset : t -> unit
(** Aborts every request and frees every chunk, those of the loaders that share
    its cache too: a cold cache (benchmarks). The offline store is left as it
    is. *)

val set_tier : t -> int option -> unit
(** Forces a tier ([None]: by zoom). *)

val set_limit : t -> int -> unit
(** Of its cache. *)

val manifest : t -> Map_format.Map_manifest.t

val log : t -> Js.Unsafe.any
(** HTTP requests made: [[first, last, chunks, status, started]] (status: 0 in
    flight, 1 done, 2 aborted, 3 failed; started: [performance.now ()] when
    made). *)
