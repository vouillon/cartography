(** The page's side of the label worker ([labelworker=1], December 16, 2026;
    [web/label_worker.ml] is the other side, and documents the protocol). The
    page sends the label chunks the loader chose for the view (their records,
    the first time) and the zoom; the worker fetches and places them and answers
    with the labels placed at a step, which {!Label_layer} shows as it shows its
    own placements. A worker that fails to start, throws, or stops answering is
    given up ({!failed}): the page then places the labels itself. *)

open Js_of_ocaml
open Map_format

type t

type entry
(** A candidate the worker sent, read (its text and path made) only when first
    asked for ({!read}): a result costs the page a few lookups per label, not
    the making of thousands of candidates it may never show. *)

val read : t -> entry -> Label_place.candidate
(** Read once, then kept; its measured width seeds the page's atlas then. *)

val reach : ?icon_only:bool -> entry -> float
(** As [Label_layer.reach] of its candidate, without reading it. *)

type result = {
  gen : int;  (** The worker's count of view messages when it sent it. *)
  key : int list;  (** The set of label chunks placed. *)
  base : float;  (** The base zoom of its chains. *)
  k : int;  (** The step. *)
  dpr : float;  (** The pixel ratio its texts were measured at. *)
  bearing : float;  (** The bearing they were placed for. *)
  own : entry array;  (** Of the first chain, one per label placed. *)
  own_placed : Label_place.placed array;
      (** [cand] indexes [own]; [boxes] empty. *)
  pois : entry array;
  poi_placed : Label_place.placed array;  (** Of the second chain. *)
  placed : int;  (** Labels placed (without an icon), both chains. *)
  pois_placed : int;  (** With an icon. *)
  candidates : int;  (** Eligible at the step, without an icon. *)
  poi_candidates : int;
}

val js_build : bool
(** This program is compiled to JavaScript, not to Wasm. *)

type pre
(** A worker started before the map is known (its runtime starting while the
    page fetches the manifest). *)

val prestart :
  ?dir:string -> js:bool -> fail:string option -> unit -> pre option
(** The script is in [dir] (default: that of the page). [label_worker.bc.js]
    with [js], else [label_worker.bc.wasm.js]; [None] if the page cannot start a
    worker. [fail]: [labelworkerfail=...] (tests: ["start"] starts a script that
    does not exist; the others go to the worker, see [label_worker.ml]). *)

val discard_pre : pre -> unit
(** Terminates a pre-started worker that will not be used. *)

val create :
  ?dir:string ->
  ?pre:pre ->
  ?hold:float ->
  ?font:Map_font.t ->
  ?icon_scale:float ->
  ?smooth_tier:int ->
  manifest:Typed_array.arrayBuffer Js.t ->
  Map_manifest.t ->
  data_url:string ->
  ?store:Store.t ->
  js:bool ->
  fail:string option ->
  on_change:(unit -> unit) ->
  on_width:(cls:int -> string -> float -> unit) ->
  on_urls:(Js.Unsafe.any -> unit) ->
  unit ->
  t
(** Takes [pre] (else starts a worker, as {!prestart}), then sends it a copy of
    the manifest's bytes and a port to the store's worker once it is ready.
    [font]: of the names, loaded by the worker too. [icon_scale]: when the page
    has changed the icons of the manifest ({!Map_manifest.scale_icons}).
    [on_change] is called when a result arrives, and when the worker fails;
    [on_width] with each text width (device pixels) the worker measured, when
    its candidate is first read (to seed the atlas); [on_urls] with the URLs of
    the scripts and code the worker loaded (for the service worker's shell
    list). *)

val view :
  t ->
  key:int list ->
  pages_ok:bool ->
  map_ok:bool ->
  zoom:float ->
  bearing:float ->
  dpr:float ->
  ah:int ->
  unit
(** The label chunks of the view (the loader's, with the margin), whether their
    pages are all loaded, whether the view's geometry is loaded (the worker
    counts the label chunks it reads before), the zoom, the bearing to place
    for, the pixel ratio and the atlas's height: sent when one of them changed.
*)

val take : t -> result option
(** The last result received, once. Results sent before the last change of ratio
    or atlas height (by their [gen]) are dropped. *)

val restart : t -> unit
(** The page forgot the labels shown: the worker sends them again, and results
    on their way are dropped, even if nothing differs at the next {!view}. *)

val check : t -> waiting:bool -> images:bool -> unit
(** Each frame ([waiting]: the page waits for labels, [images]: for images,
    which cause a frame every 500 ms): a worker not started 5 s after the page
    first asked, or not answering a ping (sent after 1 s of silence while
    waiting) within 2 s, is given up. *)

val failed : t -> string option
(** Why the worker was given up (it is terminated). *)

val draw :
  t -> Js_of_ocaml.Js.Unsafe.any -> Js_of_ocaml.Js.Unsafe.any array -> unit
(** Images for the page's atlas to draw ({!Text_atlas.set_drawer}). Before the
    worker is ready, queued by the browser as any message. *)

val set_on_drawn : t -> (Js_of_ocaml.Js.Unsafe.any -> unit) -> unit
(** The worker's answer ({!Text_atlas.receive}); a frame is asked after it. *)

val set_on_trees : t -> (int -> float array option -> unit) -> unit
(** The trees of a label chunk ({!Map_format.Trees.of_labels}), or [None] once
    it is no longer in view. *)

val set_on_offer : t -> (Js_of_ocaml.Js.Unsafe.any -> bool) -> unit
(** The images the worker announces with a result and draws right after it,
    those of its labels near the view not sent before ({!Text_atlas.offer}): the
    page draws them without asking (the round trip of {!draw} saved). *)

val set_images :
  t ->
  box:Camera.region ->
  inner:Camera.region ->
  ppu:float ->
  atlas_gen:int ->
  unit

val set_text_scale : t -> float -> unit
(** As {!Label_layer.set_text_scale}, from the next {!view} on. *)

val set_icon_paths : t -> string -> unit
(** The drawings of the icons ({!Label_layer.set_icon_paths}), for the worker,
    from the next {!view} on. *)

val set_routes : t -> bool * bool -> unit
(** Whether the signs of cycle and hiking routes ({!Map_format.Route_sign}) are
    shown: {!Map_format.Map_theme.shows_routes}. At first, neither. *)

val set_theme : t -> Map_theme.t -> unit
(** Sets the active runtime theme for label/POI zoom filtering in the worker.

    Each frame, before {!view}: the view's box grown as the page's labels are
    ([x0; y0; x1; y1], map units), the view's own, the pixels per unit, and
    {!Text_atlas.generation}. Sent with {!view}'s message, and when the view
    leaves the box last sent or the generation changes (the worker then sends
    every image again). *)

val mark : t -> string -> unit
(** The first time of a step of the start (the page's: [apply], [upload]), for
    {!stats}'s [timeline] (epoch ms; the worker's in [worker.timeline]). *)

val frame_read_ms : t -> float
(** This frame's {!read} time so far. *)

val end_frame : t -> unit
(** The candidates read in the frame counted (the largest such time: [readMaxMs]
    of {!stats}). *)

val stop : t -> unit
(** Terminates the worker, for good: nothing more is asked of it. *)

val kill : t -> unit
(** Terminates the worker without telling the page (a test of {!check}). *)

val clear_rows : t -> unit
(** Releases all cached candidate buffers held for the worker (called after
    fallback once a local placement replaces the worker's step). *)

val stats : t -> Js.Unsafe.any
(** For the [__map.labelWorker()] hook: start-up, messages, main-thread time
    receiving them and reading candidates, and the worker's own counters (its
    last result's). *)

val reset_max : t -> unit
(** Restarts the largest handling times of [stats] (a benchmark's run). *)
