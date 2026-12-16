(** The page's side of the label worker (prototype, [labelworker=1], December
    16, 2026; [web/label_worker.ml] is the other side, and documents the
    protocol). The page sends the label chunks the loader chose for the view
    (their records, the first time) and the zoom; the worker fetches and places
    them and answers with the labels placed at a step, which {!Label_layer}
    shows as it shows its own placements. *)

open Js_of_ocaml
open Map_format

type result = {
  key : int list;  (** The set of label chunks placed. *)
  base : float;  (** The base zoom of its chains. *)
  k : int;  (** The step. *)
  dpr : float;  (** The pixel ratio its texts were measured at. *)
  own_cands : Label_place.candidate array;
  own_placed : Label_place.placed array;
      (** Of the first chain; [cand] indexes [own_cands]; [boxes] empty. *)
  poi_cands : Label_place.candidate array;
  poi_placed : Label_place.placed array;  (** Of the second chain. *)
  placed : int;  (** Labels placed (without an icon), both chains. *)
  pois : int;  (** With an icon. *)
  candidates : int;  (** Eligible at the step, without an icon. *)
  poi_candidates : int;
}

type t

val create :
  manifest:Typed_array.arrayBuffer Js.t ->
  Map_manifest.t ->
  data_url:string ->
  ?store:Store.t ->
  js:bool ->
  on_change:(unit -> unit) ->
  on_width:(cls:int -> string -> float -> unit) ->
  unit ->
  t
(** Starts the worker ([label_worker.bc.js] with [js], else
    [label_worker.bc.wasm.js]), then sends it a copy of the manifest's bytes and
    a port to the store's worker. [on_change] is called when a result arrives;
    [on_width] with each text width (device pixels) the worker measured and sent
    (to seed the atlas). *)

val view :
  t ->
  key:int list ->
  pages_ok:bool ->
  zoom:float ->
  dpr:float ->
  ah:int ->
  unit
(** The label chunks of the view (the loader's, with the margin), whether their
    pages are all loaded, the zoom, the pixel ratio and the atlas's height: sent
    when one of them changed. *)

val take : t -> result option
(** The last result received, once. *)

val stats : t -> Js.Unsafe.any
(** For the [__map.labelWorker()] hook: start-up, messages, main-thread time
    handling them, and the worker's own counters (its last result's). *)

val reset_max : t -> unit
(** Restarts the largest handling time of [stats] (a benchmark's run). *)
