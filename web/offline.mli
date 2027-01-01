(** The offline application (M8), the page's side beyond {!Store}: the URL
    parameters of the store, the manifests' registration, the service worker of
    the app shell, the region download and its panel, and the test hook.
    [main.ml] calls these at a few points.

    {b URL parameters.} [store=0]: no offline store (everything from the
    network, as before M8); [storecap=MB]: a cap on the store's bytes, beyond
    which the least recently used files are evicted (downloaded regions
    excepted; default: none); [storeclear=1]: empty the store at start;
    [storeverify=1]: hash every chunk read from the store too (by default its
    length is checked); [sw=0]: no service worker; [autoupdate=MB]: the size up
    to which an update of the downloaded regions is installed by itself (default
    50, and 10 over mobile data, or [MB,MB] for both; 0: never).

    {b Service worker} ([web/sw.js]): registered at start; once it is active,
    the page sends it the list of what it loaded (the page, its scripts and wasm
    modules, the routing and triangle decoders, the store worker), which it
    caches; from then on it answers those requests from the network when it can
    and from its cache otherwise (network first), so that a reload works with
    the server down. It never touches the data (manifests, chunks, packs: the
    store's) nor range requests.

    {b Region download}: a panel (bottom left) to keep the current view for
    offline use: every chunk of every tier of the map (geometry and labels)
    meeting the view, and, with a cell pack, in every profile group, the
    skeleton T, the cells meeting the view grown by a margin (500 m plus a
    quarter of its diagonal: what strict-mode routing fetches around two
    endpoints in it) with their geometry, and the hybrid defaults of every
    metric when the pack has them. The size to download is shown before (bytes
    not stored yet, and the region's total), the progress during; every chunk is
    checked against its hash by the store's worker; the region is recorded in
    one atomic write of the store's index once all are stored, and its files are
    then never evicted. *)

open Js_of_ocaml

val store : Store.t option ref
(** The page's store, once {!start} has opened it. *)

val start : (string -> string option) -> unit Promise.t
(** Opens the store as the URL parameters say ([param name] reads one) into
    {!store} (once: later calls give the same promise; [None] when [store=0] or
    it cannot open). *)

val fetch_manifest :
  ?patient:bool -> string -> Typed_array.arrayBuffer Js.t Promise.t
(** A manifest ([NAME.map], [NAME.rcells]); its identity and origin are kept for
    {!register_map} and the hook.

    The map's: the stored copy at once if there is one (that of the downloaded
    regions, {!Store.held}, if there are some), whose files are known to be
    there; the server is asked in the background, and a newer version is kept
    aside and told ({!set_on_later}). Without a stored copy, the network's. With
    [manifestwait=MS] or {!want_newest}, the network's if it answers in time.

    The routing's is always of the version of the map: the network's if the
    server's map is the one shown, else the one stored with it; rejected when
    there is none. [patient]: nothing waits for it, the network has 3 s.

    Other URLs (a monolithic [.routing] pack): the network only. *)

val want_newest : bool ref
(** Set before {!fetch_manifest}: the page was reloaded for a newer version, the
    network has 10 s to answer. *)

val just_kept : string option ref
(** Set before {!fetch_manifest}, with {!want_newest}: the page was reloaded by
    itself for this version of the map, which the server has just given and the
    store has kept aside: it is used without waiting for the network. *)

val set_on_later : (string option -> unit) -> unit
(** Called once if the server has another version of the map than this page's,
    with its identity; and, without one, when an update of the regions that the
    user asked for is there for the next page. *)

val newer_map : unit -> bool
(** Whether the server has another version. *)

val claim_switch : string -> bool
(** Whether the page may open itself again for a version of the map: true once
    for each, remembered over visits. *)

val register_map : url:string -> Map_pages.t -> unit
(** Tells the store which pages and chunks the map's manifest names (see
    {!Store.dataset}): its pages and the chunks it has at once, then the chunks
    of each page as it loads. *)

val register_routing : url:string -> Routing.t -> unit

val hud_line : Chunk_loader.stats -> string list
(** One line: the store's state and what the map read from it. *)

val install_hook : unit -> unit
(** [__map.store(keys)] (a promise of the store's statistics, with every key
    stored if [keys]; or null without a store), [storeIdle()], [storeClear()],
    [storeCap(mb)], [manifests] (per manifest URL: its identity and whether it
    came from the network or the store), [shellCached] (true while the service
    worker has every URL of the app shell sent to it: false again while
    {!add_shell_urls} are being cached), [storeReadBench(n)] (a promise of the
    read latency seen by the page over [n] stored files read one after the
    other: [{ reads, meanBytes, meanMs, p50, p90, max }]). *)

val check_update : unit -> unit
(** Has the service worker fetch the site's build if it is a newer one, for the
    next page opened. *)

val update_and_reload : unit -> unit
(** The page could not start: if the service worker gave it an older build than
    the site's, which may not know the format of the map, gets the newer one and
    reloads (once a session). *)

val register_shell :
  on_update:(unit -> unit) -> (string -> string option) -> unit
(** Registers the service worker ([sw=0]: none) and, once it is active, has it
    cache the resources this page loaded. Where the browser allows it, the
    worker also looks for a newer build once a day while the app is closed. *)

val add_shell_urls : Js.Unsafe.any -> unit
(** More URLs for the app shell (a JS array; the label worker's script and code,
    which the page's own list does not see: the worker loads them): cached with
    the page's, or at once if those already were. *)

type fallback = {
  needs : unit -> [ `Nothing | `View | `Route of (float * float) list ];
      (** What of the view, or of the route between these points, is missing. *)
  switch : unit -> unit;  (** Opens the page again, or offers to. *)
}
(** The page runs on the newest version of the map, the downloaded regions are
    of an older one, and the network is lost (a request failed, and another one
    after it): [switch] is called, once until the network is back, when a region
    covers what [needs] says. Without a network, the page opened again runs on
    the version of the regions ({!fetch_manifest}). *)

val install_regions :
  ?container:Js_of_ocaml.Dom.node Js_of_ocaml.Js.t ->
  ?on_focus:(float array -> unit) ->
  ?on_toast:(string -> unit) ->
  ?fallback:fallback ->
  ?idle:(unit -> bool) ->
  cam:Camera.t ->
  overlay:Region_overlay.t ->
  map_url:string ->
  data_url:string ->
  open_routing:
    (url:string -> Typed_array.arrayBuffer Js.t -> Routing.t Promise.t) ->
  Map_pages.t ->
  routing:(unit -> Routing.t option) ->
  dem:Dem_stack.t option Promise.t option ->
  unit ->
  (unit -> unit) * (unit -> unit) * (unit -> string)
(** Installs the offline regions system: loads [<stem>.regions.json] if present,
    installs the floating "Download <Region>" button (a few seconds a visit,
    until a region is downloaded or the button dismissed; then for the progress
    of downloads) and the dedicated Offline Maps & cache drawer, keeps the
    hidden [#offline] panel and test hooks ([__map.regionPlan()],
    [__map.downloadRegion(name)], [__map.regions()]). Returns
    [(update_cta, toggle_drawer, here)] where [update_cta ()] refreshes the
    floating region button for the current camera (the outlines of the
    downloaded regions are in [overlay]) and [toggle_drawer ()] opens or closes
    the Offline Maps drawer; [here ()] says what the region in view is and
    whether it is downloaded.

    The regions of a map are all of one version. When the server has another
    one, the drawer says so, with the bytes to fetch, and updates them on
    demand; a small update is installed without asking, silently, when the page
    is visible and [idle] (nothing loading, nothing moving), at most in one tab,
    not when the browser saves data. In both cases, what is missing is fetched,
    then all of them change version at once ({!Store.commit_regions}); what an
    interrupted update fetched is not fetched again. The map's chunks are made
    from patches when the server has some ({!Patches}). [open_routing] opens the
    routing of another version than the page's, to know its cells. Test hooks:
    [__map.regionUpdate()] (a promise of the bytes to fetch, null without an
    update), then [__map.updateRegions()] (of the bytes fetched, or an error).
*)
