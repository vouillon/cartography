open Js_of_ocaml
open Map_format
module Lru = Chunk_policy.Lru
module Int_tbl = Hashtbl.Make (Int)

let now () = Js.to_float Performance.performance##now

(* What a loader does about a chunk it does not find in the cache ([Absent] too for one
   that is there).
   [Stale]: the bytes the server sent do not hash to the manifest's (the map was
   regenerated since the manifest was read): never drawn, not fetched again (until the
   page is reloaded with the new manifest). *)
type state = Absent | Loading | Stale

(* A chunk in the cache. *)
type held = Geometry of Chunk_renderer.chunk | Labels of Map_labels.t

type request = {
  range : int Chunk_policy.range;
  mutable abort : unit -> unit;
  stored : bool;
      (** A read from the offline store (one chunk), not an HTTP request. *)
  mutable status : int;  (** 0 in flight, 1 done, 2 aborted, 3 failed *)
  started : float;  (** [now ()] when made. *)
}

type timing = {
  chunk : int;
  length : int;
  triangles : int;
  read_ms : float;
  decode_ms : float;
  upload_ms : float;
  check_ms : float;
  at : float;
  nth : int;
}

type source = Network | Store | Queue

type delivery = {
  at : float;
  chunks : int;
  bytes : int;
  source : source;
  receive_ms : float;
  evict_ms : float;
  refill_ms : float;
  total_ms : float;
}

type stats = {
  tier : int;
  visible : int;
  loaded : int;
  in_flight : int;
  cached_bytes : int;
  limit_bytes : int;
  fetched_bytes : float;
  requests : int;
  aborted : int;
  uploads : int;
  upload_ms : float;
  upload_max_ms : float;
  decode_ms : float;
  decode_max_ms : float;
  complete : bool;
  fallback : int;
  drawn_chunks : int;
  zero_copy : bool;
  label_chunks : int;
  labels_complete : bool;
  store_hits : int;
  store_bytes : float;
  stale : int;
  pages : int;
  pages_loaded : int;
  page_requests : int;
  page_bytes : float;
  label_reads : int;
  early_labels : int;
}

type label_request = {
  key : int list;
  pages_ok : bool;
  geometry_pages_ok : bool;
  view_requested : bool;
  map_ok : bool;
}

(* A chunk received, waiting for its turn to be read and uploaded ([budget]). *)
type payload =
  | Raw of {
      p_buf : Typed_array.arrayBuffer Js.t;
      p_src : Container.source;
      p_pos : int;
    }
  | Decoded of {
      p_decoded : Tri_wasm.decoded;
      p_decode_ms : float;
      p_recycle : unit -> unit;
    }

type pending = { p_chunk : int; p_payload : payload }

(* The chunks loaded, shared by the loaders of a map ([create ~share]): it owns them, and
   alone frees them ({!evict}, {!reset}). *)
type cache = {
  held : held option array;
  lru : int Lru.t;
  mutable limit : int;
  mutable changes : int;  (** See {!touched}. *)
  mutable loaders : t list;  (** In the order they were made. *)
}

and t = {
  m : Map_manifest.t;
  renderer : Chunk_renderer.t;
  data_url : string;
  on_change : unit -> unit;
  cache : cache;
  order : int;  (** Among the loaders of the cache. *)
  mutable resting : bool;
      (** Wants nothing, until the next {!update} ({!rest}). *)
  states : state array;
  max_in_flight : int;
  max_gap : int;
  max_length : int;
  margin : float;
  mutable hysteresis : float;
  mutable forced : int option;
  mutable labels_on : bool;
  mutable tier : int option;
  mutable view : Map_chunk.box;
  wanted_gen : int array;
  mutable want_mark : int;
  mutable wanted_list : int list;
  dirty : bool ref;
  mutable last_cam : (float * float * float * float * float * float) option;
  mutable visible : int list;
      (** Of the current tier, in the view (no margin). *)
  mutable label_view : int list;
      (** Label chunks of the current tier, in the view (margin). *)
  mutable label_tiers_on : int list;
      (** The label tiers loaded: the current tier's own, and its label sets
          from their zoom. *)
  mutable label_set : (int * Map_labels.t) list option;
  mutable drawn : Chunk_renderer.chunk list list;
  mutable fallback : int;
  mutable live : request list;  (** In flight. *)
  mutable requests : int;
      (** Total HTTP requests started (store reads excluded). *)
  mutable log : request list;
  mutable log_len : int;
  mutable fetched : float;
  mutable aborted : int;
  mutable uploads : int;
  mutable upload_ms : float;
  mutable upload_max_ms : float;
  mutable decode_ms : float;
  mutable decode_max_ms : float;
  mutable timings : timing list;
  mutable timings_len : int;
  mutable deliveries : delivery list;
  mutable deliveries_len : int;
  mutable budget : float option;
      (** ms of chunk reading and uploading per frame ({!update}). *)
  queue : pending Queue.t array;
      (** Five priority buckets (rank 0..4), FIFO each. *)
  mutable queue_len : int;
  mutable spent : float ref;  (** Of the budget, since the last {!update}. *)
  mutable slice : bool;  (** A task to work on the queue is scheduled. *)
  mutable zero_copy : bool;
  store : Store.t option;
  decode_worker : Decode_worker.t option;
  mutable decoding : int;
      (** Geometry chunks currently decoding in [decode_worker]. *)
  keys : string option array;  (** Cached [Store.map_key] per chunk. *)
  pages : Map_pages.t;
  mutable pages_ok : bool;
      (** The pages of the current tier's view are loaded. *)
  mutable label_pages_ok : bool;
      (** And those of its label chunks (with the margin). *)
  mutable wide_pages_ok : bool;
      (** Every page the view wants (the margin, tier 0, labels) is loaded. *)
  mutable geometry_pages_ok : bool;
      (** The pages of the view's geometry (of its tier and tier 0, without the
          margin) are loaded: its geometry chunks are known, so its label chunks
          may be requested (they come after it). *)
  mutable view_requested : bool;
      (** The view's geometry (tier 0's and its tier's, without the margin) is
          all requested or loaded: label chunks of the view come next. *)
  mutable view_loaded : bool;
      (** The view's geometry was loaded at the last {!refill}. *)
  mutable unloaded_at : float;
      (** When it last stopped being (see {!refill}). *)
  retry_at : float array;
      (** A chunk whose fetch failed waits until then (ms, [now ()]). *)
  failures : int array;  (** Consecutive failed fetches of a chunk. *)
  mutable store_hits : int;
  mutable store_bytes : float;
  mutable stale : int;
  mutable generation : int;
      (** Incremented by {!reset}: a decode of before is dropped. *)
  mutable remote_labels : bool;
      (** [labelworker=1]: label chunks chosen, not fetched (a worker does). *)
  mutable label_reads : int;  (** Label chunks whose reading started. *)
  mutable early_labels : int;
      (** Of which while the view's geometry was not all loaded. *)
}

let create ?share ?(limit = 96 * 1024 * 1024) ?(max_in_flight = 6)
    ?(max_gap = 32 * 1024) ?(max_length = 1024 * 1024) ?(margin = 0.1)
    ?(hysteresis = 0.3) ?budget ?(check = false) ?store ?decode_worker ~pages
    renderer (m : Map_manifest.t) ~data_url ~on_change =
  let n = Array.length m.chunks in
  let dirty = ref true in
  let on_change () =
    dirty := true;
    on_change ()
  in
  Map_pages.on_load pages (fun _ -> on_change ());
  Chunk_renderer.set_check_uploads renderer check;
  let cache =
    match share with
    | Some l -> l.cache
    | None ->
        {
          held = Array.make n None;
          lru = Lru.create ();
          limit;
          changes = 0;
          loaders = [];
        }
  in
  let t =
    {
      m;
      renderer;
      data_url;
      on_change;
      cache;
      order = List.length cache.loaders;
      resting = false;
      states = Array.make n Absent;
      max_in_flight;
      max_gap;
      max_length;
      margin;
      hysteresis;
      forced = None;
      labels_on = true;
      tier = None;
      view = Map_chunk.empty_box;
      wanted_gen = Array.make n 0;
      want_mark = 0;
      wanted_list = [];
      dirty;
      last_cam = None;
      visible = [];
      label_view = [];
      label_tiers_on = [];
      label_set = None;
      drawn = [];
      fallback = -1;
      live = [];
      requests = 0;
      log = [];
      log_len = 0;
      fetched = 0.;
      aborted = 0;
      uploads = 0;
      upload_ms = 0.;
      upload_max_ms = 0.;
      decode_ms = 0.;
      decode_max_ms = 0.;
      timings = [];
      timings_len = 0;
      deliveries = [];
      deliveries_len = 0;
      budget;
      queue = Array.init 5 (fun _ -> Queue.create ());
      queue_len = 0;
      spent = ref 0.;
      slice = false;
      zero_copy = false;
      store;
      decode_worker;
      decoding = 0;
      keys = Array.make n None;
      pages;
      pages_ok = false;
      label_pages_ok = false;
      wide_pages_ok = false;
      geometry_pages_ok = false;
      view_requested = false;
      view_loaded = true;
      unloaded_at = 0.;
      retry_at = Array.make n 0.;
      failures = Array.make n 0;
      store_hits = 0;
      store_bytes = 0.;
      stale = 0;
      generation = 0;
      remote_labels = false;
      label_reads = 0;
      early_labels = 0;
    }
  in
  cache.loaders <- cache.loaders @ [ t ];
  t

let manifest t = t.m
let is_wanted t i = t.wanted_gen.(i) = t.want_mark
let wanted_by_any c i = List.exists (fun t -> is_wanted t i) c.loaders

(* A chunk several loaders want is asked for by the first of them only. *)
let left_to_another t i =
  List.exists (fun o -> o.order < t.order && is_wanted o i) t.cache.loaders

(* The next {!update} of each does its work, though the view is the same. *)
let all_dirty c = List.iter (fun t -> t.dirty := true) c.loaders

let set_tier t k =
  t.forced <- k;
  t.dirty := true

let set_labels t b =
  t.labels_on <- b;
  t.dirty := true

let set_limit t l =
  t.cache.limit <- l;
  t.dirty := true

let loaded t i = Option.is_some t.cache.held.(i)

let chunk t i =
  match t.cache.held.(i) with Some (Geometry c) -> Some c | _ -> None

(* Whether what this loader is loading is still of use, to it or to another (which left
   it to this one, or would ask for it again). *)
let of_use t i = (not t.resting) && wanted_by_any t.cache i && not (loaded t i)

(* Chunk [i], loaded by [t], for all the loaders. *)
let hold t i h ~bytes =
  let c = t.cache in
  t.failures.(i) <- 0;
  t.states.(i) <- Absent;
  c.held.(i) <- Some h;
  Lru.add c.lru i ~bytes;
  match h with Geometry _ -> all_dirty c | Labels _ -> ()

let note_change t = t.cache.changes <- t.cache.changes + 1

(* The label chunks of the view (with the margin) are all loaded, their pages too: the
   next {!update} takes them as the set to show. *)
let labels_ready t =
  (not t.remote_labels) && t.label_pages_ok
  && List.for_all (loaded t) t.label_view

let current_tier t = Option.value t.tier ~default:0

let key t i =
  match t.keys.(i) with
  | Some k -> k
  | None ->
      let k = Store.map_key t.m.content_hash t.m.chunks.(i).hash in
      t.keys.(i) <- Some k;
      k

(* Cap diagnostic histories so long interactive sessions do not leak memory
   while keeping full benchmark runs (typically tens to hundreds of entries). *)
let max_history = 4096

let take_prefix n xs =
  let rec go k acc = function
    | _ when k <= 0 -> List.rev acc
    | [] -> List.rev acc
    | x :: rest -> go (k - 1) (x :: acc) rest
  in
  go n [] xs

let push_log t r =
  t.log <- r :: t.log;
  t.log_len <- t.log_len + 1;
  if t.log_len > max_history + 1024 then begin
    t.log <- take_prefix max_history t.log;
    t.log_len <- max_history
  end

let push_timing t x =
  t.timings <- x :: t.timings;
  t.timings_len <- t.timings_len + 1;
  if t.timings_len > max_history + 1024 then begin
    t.timings <- take_prefix max_history t.timings;
    t.timings_len <- max_history
  end

let push_delivery t x =
  t.deliveries <- x :: t.deliveries;
  t.deliveries_len <- t.deliveries_len + 1;
  if t.deliveries_len > max_history + 1024 then begin
    t.deliveries <- take_prefix max_history t.deliveries;
    t.deliveries_len <- max_history
  end

let view_box (cam : Camera.t) ~margin =
  let min_x, min_y, max_x, max_y = Camera.view_box cam ~margin in
  { Map_chunk.min_x; min_y; max_x; max_y }

(* ---- Eviction ---- *)

(* What the loaders draw, or show the labels of. *)
let pinned_set c =
  let h = Int_tbl.create 64 in
  List.iter
    (fun t ->
      List.iter
        (List.iter (fun c -> Int_tbl.replace h (Chunk_renderer.index c) ()))
        t.drawn;
      Option.iter (List.iter (fun (j, _) -> Int_tbl.replace h j ())) t.label_set)
    c.loaders;
  h

let drop t i =
  let c = t.cache in
  (match c.held.(i) with
  | Some (Geometry g) -> Chunk_renderer.free t.renderer g
  | Some (Labels _) | None -> ());
  c.held.(i) <- None;
  Lru.remove c.lru i

(* The bytes the cache may hold: [limit] for one loader. With others at work (the tilted
   view), room for two thirds of [limit] besides what their views want, never less than
   [limit], nor more than 7/4 of it (96 and 168 MB). Tilted over Paris on a phone, a turn
   on the spot at zoom 16 wants 35 MB at a time, 86 in all: nothing is loaded twice. At
   zoom 14, where the views want 80 MB, 96 would leave so little room that a turn loads
   twice as many chunks as with 150. *)
let budget c =
  if not (List.exists (fun t -> t.order > 0 && not t.resting) c.loaders) then
    c.limit
  else
    let wanted = ref 0 in
    Lru.iter
      (fun i ->
        match c.held.(i) with
        | Some (Geometry g) when wanted_by_any c i ->
            wanted := !wanted + Chunk_renderer.bytes g
        | _ -> ())
      c.lru;
    min
      (c.limit + (c.limit / 4 * 3))
      (max c.limit (!wanted + (c.limit / 3 * 2)))

(* Never what a loader wants or draws, be it another one than [t]. *)
let evict t =
  let c = t.cache in
  if Lru.bytes c.lru > c.limit then begin
    let limit = budget c in
    if Lru.bytes c.lru > limit then begin
      let pinned = pinned_set c in
      List.iter (drop t)
        (Lru.victims c.lru ~limit ~keep:(fun i ->
             wanted_by_any c i || Int_tbl.mem pinned i))
    end
  end

(* ---- Fetching ---- *)

(* Reads from the store at a time: each costs the worker about half a millisecond. *)
let store_reads = 16

let error_text e : string =
  Js.to_string
    (Js.Unsafe.fun_call Js.Unsafe.global##._String [| Promise.error_to_any e |])

(* A JS Error: its message survives String () under wasm_of_ocaml (an OCaml
   exception shows as "[object WebAssembly.Exception]"). *)
let reject_msg msg =
  Promise.reject
    (Promise.error_of_any
       (Js.Unsafe.inject (new%js Js.error_constr (Js.string msg))))

let finish t r status =
  r.status <- status;
  r.abort <- ignore;
  t.live <- List.filter (fun x -> x != r) t.live

(* A failed fetch or malformed chunk: waits 1 s, then 2, 4... up to 30 s before
   it is asked again (offline or corrupt data would otherwise retry in a tight
   loop on every update/delivery). *)
let back_off t items =
  let delay = ref 30000. in
  List.iter
    (fun i ->
      if t.states.(i) == Loading then t.states.(i) <- Absent;
      let d = Float.min 30000. (1000. *. (2. ** float t.failures.(i))) in
      t.failures.(i) <- t.failures.(i) + 1;
      t.retry_at.(i) <- now () +. d;
      delay := Float.min !delay d)
    items;
  ignore
    (Dom_html.window##setTimeout
       (Js.wrap_callback (fun () ->
            if
              List.exists
                (fun i ->
                  wanted_by_any t.cache i
                  && t.states.(i) == Absent
                  && not (loaded t i))
                items
            then begin
              all_dirty t.cache;
              t.on_change ()
            end))
       (Js.float (!delay +. 10.)))

(* Reads and uploads chunk [i], at byte [pos] of [buf] (of its source [src]): its first
   [prefix] bytes, all of it but the tail of a chunk of format 3 (its metadata, never
   fetched for drawing). *)
let receive_chunk t i (buf : Typed_array.arrayBuffer Js.t) src ~pos ~nth =
  let e = t.m.chunks.(i) in
  let t0 = now () in
  let read_ms = ref 0.
  and decode_ms = ref 0.
  and check_ms = ref 0.
  and triangles = ref 0 in
  let len = e.prefix in
  let sub () = Container.sub_source src ~pos ~len in
  (* The geometry prefix as the manifest describes it: its length, points and features
     (bounds for the decoder's arenas, besides the prefix's own). *)
  let head src =
    let h = Map_chunk_v3.read_head src in
    let n = Map_chunk_v3.geometry_length src in
    if
      n <> len
      || Map_chunk_v3.points h <> e.points
      || Map_chunk_v3.features h <> e.features
    then
      raise
        (Container.Format_error
           (Printf.sprintf
              "geometry prefix of %d bytes, %d points and %d features; the \
               manifest says %d, %d and %d"
              n (Map_chunk_v3.points h) (Map_chunk_v3.features h) len e.points
              e.features));
    h
  in
  let label = Map_manifest.is_label_chunk t.m i in
  if label then begin
    t.label_reads <- t.label_reads + 1;
    if not (t.pages_ok && List.for_all (loaded t) t.visible) then
      t.early_labels <- t.early_labels + 1
  end
  else note_change t;
  (if label then
     match Map_labels.stored_version (sub ()) with
     | exception Container.Format_error msg ->
         back_off t [ i ];
         Gl.report (Printf.sprintf "label chunk %d: %s" i msg)
     | v when v = Map_labels.version_2 -> (
         (* Format 2 (maps of format 3): inflate synchronously in Wasm
            (Zlib_inflate.raw), then read. *)
         match
           let n, p = Map_labels.deflated_v2 (sub ()) in
           let t1 = now () in
           let z =
             Typed_array.String.of_uint8Array
               (new%js Typed_array.uint8Array_inBuffer buf (pos + p) (len - p))
           in
           let body = Zlib_inflate.raw ~length:n z in
           let t2 = now () in
           let l =
             Map_labels.read_body_v2
               ?icons:(Map_manifest.icons_of_classes t.m)
               body
           in
           Map_manifest.check_labels t.m i l;
           (l, n, t1, t2)
         with
         | l, n, t1, t2 ->
             decode_ms := t2 -. t1;
             read_ms := t1 -. t0 +. (now () -. t2);
             (* The decoded labels and their strings: about twice the body. *)
             hold t i (Labels l) ~bytes:(2 * n)
         | exception Container.Format_error msg ->
             back_off t [ i ];
             Gl.report (Printf.sprintf "label chunk %d: %s" i msg))
     | _ -> (
         match
           let l = Map_labels.read (sub ()) in
           Map_manifest.check_labels t.m i l;
           l
         with
         | l ->
             read_ms := now () -. t0;
             (* The decoded labels and their strings: about twice the chunk. *)
             hold t i (Labels l) ~bytes:(2 * len)
         | exception Container.Format_error msg ->
             back_off t [ i ];
             Gl.report (Printf.sprintf "label chunk %d: %s" i msg))
   else
     (* The chunk format is the manifest's: format 3 with the wasm decoder parses
        and decodes header, points, triangles, group bboxes, dash distances, and
        closed offset rings in one Rust/Wasm call (upload_v3); with the OCaml one
        (decoder=ocaml, the fallback and the oracle), converted to format 2. *)
     let wasm_v3 =
       if t.m.chunk_format = 3 then Chunk_renderer.wasm t.renderer else None
     in
     match wasm_v3 with
     | Some w -> (
         (* Points straight from the decoder's memory to the GPU. *)
         t.zero_copy <- true;
         match
           Chunk_renderer.upload_v3 t.renderer w ~index:i
             ~expected_points:e.points ~expected_features:e.features buf ~pos
             ~len
         with
         | g, nt ->
             triangles := nt;
             decode_ms := Chunk_renderer.last_decode_ms t.renderer;
             check_ms := Chunk_renderer.last_check_ms t.renderer;
             hold t i (Geometry g) ~bytes:(Chunk_renderer.bytes g)
         | exception Container.Format_error msg ->
             back_off t [ i ];
             Gl.report (Printf.sprintf "chunk %d: %s" i msg))
     | None -> (
         match
           if t.m.chunk_format = 3 then begin
             let s = sub () in
             ignore (head s);
             let v = Map_chunk_v3.read_geometry s in
             (Map_chunk_v3.to_chunk v, false, v.routes)
           end
           else (Map_chunk.read (sub ()), true, "")
         with
         | c, raw, routes -> (
             read_ms := now () -. t0;
             triangles := Map_chunk.triangle_count c;
             (* Format 2: the points section viewed in the fetched bytes. *)
             t.zero_copy <-
               Option.is_some (Pack_source.shares_buffer buf c.points);
             match
               Chunk_renderer.upload ~routes
                 ?raw:(if raw then Some (buf, pos, len) else None)
                 t.renderer ~index:i c
             with
             | g ->
                 decode_ms := Chunk_renderer.last_decode_ms t.renderer;
                 check_ms := Chunk_renderer.last_check_ms t.renderer;
                 hold t i (Geometry g) ~bytes:(Chunk_renderer.bytes g)
             | exception Container.Format_error msg ->
                 back_off t [ i ];
                 Gl.report (Printf.sprintf "chunk %d: %s" i msg))
         | exception Container.Format_error msg ->
             back_off t [ i ];
             Gl.report (Printf.sprintf "chunk %d: %s" i msg)));
  let dt = now () -. t0 in
  t.uploads <- t.uploads + 1;
  t.upload_ms <- t.upload_ms +. dt;
  t.upload_max_ms <- Float.max t.upload_max_ms dt;
  t.decode_ms <- t.decode_ms +. !decode_ms;
  t.decode_max_ms <- Float.max t.decode_max_ms !decode_ms;
  push_timing t
    {
      chunk = i;
      length = len;
      triangles = !triangles;
      read_ms = !read_ms;
      decode_ms = !decode_ms;
      upload_ms = dt -. !read_ms -. !decode_ms;
      check_ms = !check_ms;
      at = t0;
      nth;
    }

(* Uploads a format-3 geometry chunk already decoded by [decode_worker].
   Only the WebGL texture/buffer upload runs on the main thread; [decode_ms]
   is recorded from the worker without being subtracted from main-thread [dt]. *)
let receive_decoded t i decoded decode_ms ~recycle ~nth =
  let e = t.m.chunks.(i) in
  let len = e.prefix in
  let t0 = now () in
  note_change t;
  t.zero_copy <- true;
  let triangles = ref 0 and check_ms = ref 0. in
  (match
     Fun.protect ~finally:recycle (fun () ->
         Chunk_renderer.upload_v3_decoded t.renderer ~index:i decoded)
   with
  | g, nt ->
      triangles := nt;
      check_ms := Chunk_renderer.last_check_ms t.renderer;
      hold t i (Geometry g) ~bytes:(Chunk_renderer.bytes g)
  | exception Container.Format_error msg ->
      back_off t [ i ];
      Gl.report (Printf.sprintf "chunk %d: %s" i msg));
  let dt = now () -. t0 in
  t.uploads <- t.uploads + 1;
  t.upload_ms <- t.upload_ms +. dt;
  t.upload_max_ms <- Float.max t.upload_max_ms dt;
  t.decode_ms <- t.decode_ms +. decode_ms;
  t.decode_max_ms <- Float.max t.decode_max_ms decode_ms;
  push_timing t
    {
      chunk = i;
      length = len;
      triangles = !triangles;
      read_ms = 0.;
      decode_ms;
      upload_ms = dt;
      check_ms = !check_ms;
      at = t0;
      nth;
    }

let meets (a : Map_chunk.box) (b : Map_chunk.box) =
  a.min_x <=. b.max_x && b.min_x <=. a.max_x && a.min_y <=. b.max_y
  && b.min_y <=. a.max_y

(* The order of the chunks, for their requests and in the queue: 0 tier 0 (the
   fallback, a few small chunks), 1 the geometry meeting the view (no margin), 2 the
   label chunks meeting it, 3 the geometry of the margin, 4 the label chunks of the
   margin. The map of the view comes before its labels: since points of interest and
   house numbers, a dense view has hundreds of label chunks, which took the store's
   reads and the requests while only tier 0 was drawn. The labels, shown once the whole
   set of the view (margin included) is loaded, follow it; they are not starved while
   panning (the geometry that enters the view is a strip at its edge, and from the
   store or a request, labels take the slots it leaves; measured on fast pans at zoom
   14 over Paris), so no share is kept for them. *)
(* See {!refill}. *)
let label_hold_ms = 500.

let rank t i =
  let label = Map_manifest.is_label_chunk t.m i in
  if (not label) && Map_manifest.tier_of_chunk t.m i = 0 then 0
  else
    match (label, meets t.m.chunks.(i).box t.view) with
    | false, true -> 1
    | true, true -> 2
    | false, false -> 3
    | true, false -> 4

(* The next chunk of the queue: without a budget, bucket 0 (FIFO); with one, the first
   non-empty priority bucket 0..4 (FIFO). O(1) enqueue and dequeue. *)
let take t =
  if t.queue_len = 0 then None
  else
    let rec find r =
      if r >= 5 then None
      else if Queue.is_empty t.queue.(r) then find (r + 1)
      else begin
        t.queue_len <- t.queue_len - 1;
        Some (Queue.take t.queue.(r))
      end
    in
    find 0

(* Drops chunks no longer of use from the upload queue and re-buckets surviving
   wanted chunks using their current view rank so panning keeps queue order fresh
   and immediately releases unneeded buffers. *)
let drop_payload = function
  | Raw _ -> ()
  | Decoded { p_recycle; _ } -> p_recycle ()

let refresh_queue t =
  if t.queue_len > 0 then begin
    let kept = ref [] in
    for r = 0 to 4 do
      let q = t.queue.(r) in
      while not (Queue.is_empty q) do
        let p = Queue.take q in
        if t.states.(p.p_chunk) == Loading then
          if of_use t p.p_chunk then kept := p :: !kept
          else begin
            drop_payload p.p_payload;
            t.states.(p.p_chunk) <- Absent
          end
        else drop_payload p.p_payload
      done
    done;
    t.queue_len <- 0;
    List.iter
      (fun p ->
        let r = if Option.is_none t.budget then 0 else rank t p.p_chunk in
        Queue.add p t.queue.(r);
        t.queue_len <- t.queue_len + 1)
      (List.rev !kept)
  end

(* Without a budget, a chunk received is read and uploaded at once. With one, it is
   queued (still [Loading]) and the queue worked on while the chunks of this frame took
   less than the budget (at least one chunk per frame), in the order of {!take}; a chunk
   no longer wanted when its turn comes is dropped. Returns the chunks read. *)
let drain t =
  let n = ref 0 in
  let rec go () =
    match t.budget with
    | Some b when !(t.spent) >=. b -> ()
    | _ -> (
        match take t with
        | None -> ()
        | Some p ->
            if t.states.(p.p_chunk) == Loading then
              if of_use t p.p_chunk then begin
                let t0 = now () in
                (match p.p_payload with
                | Raw { p_buf; p_src; p_pos } ->
                    receive_chunk t p.p_chunk p_buf p_src ~pos:p_pos ~nth:!n
                | Decoded { p_decoded; p_decode_ms; p_recycle } ->
                    receive_decoded t p.p_chunk p_decoded p_decode_ms
                      ~recycle:p_recycle ~nth:!n);
                incr n;
                if Option.is_some t.budget then
                  t.spent := !(t.spent) +. (now () -. t0)
              end
              else begin
                drop_payload p.p_payload;
                t.states.(p.p_chunk) <- Absent
              end
            else drop_payload p.p_payload;
            go ())
  in
  go ();
  !n

let enqueue_raw t i buf src ~pos =
  let r = if Option.is_none t.budget then 0 else rank t i in
  Queue.add
    { p_chunk = i; p_payload = Raw { p_buf = buf; p_src = src; p_pos = pos } }
    t.queue.(r);
  t.queue_len <- t.queue_len + 1

let enqueue_decoded t i decoded decode_ms recycle =
  let r = if Option.is_none t.budget then 0 else rank t i in
  Queue.add
    {
      p_chunk = i;
      p_payload =
        Decoded
          { p_decoded = decoded; p_decode_ms = decode_ms; p_recycle = recycle };
    }
    t.queue.(r);
  t.queue_len <- t.queue_len + 1

let can_worker_decode t i =
  match t.decode_worker with
  | Some dw ->
      t.m.chunk_format = 3
      && (not (Map_manifest.is_label_chunk t.m i))
      && Decode_worker.alive dw
  | None -> false

let direct_store_worker t =
  match t.decode_worker with
  | Some dw when t.m.chunk_format = 3 && Decode_worker.has_store_port dw ->
      Some dw
  | _ -> None

let rec dispatch_decode t i buf ~pos ~transfer =
  match t.decode_worker with
  | None -> assert false
  | Some dw ->
      let e = t.m.chunks.(i) in
      let gen = t.generation in
      t.decoding <- t.decoding + 1;
      Decode_worker.decode dw ~generation:gen ~chunk:i ~buf ~pos ~len:e.prefix
        ~transfer ~points:e.points ~features:e.features
        ~on_result:(fun decoded decode_ms recycle ->
          if gen = t.generation then begin
            t.decoding <- t.decoding - 1;
            if t.states.(i) == Loading then
              if of_use t i then
                deliver t ~source:Queue ~bytes:0 (fun () ->
                    enqueue_decoded t i decoded decode_ms recycle)
              else begin
                recycle ();
                t.states.(i) <- Absent;
                refill t
              end
            else recycle ()
          end
          else recycle ())
        ~on_error:(fun msg ->
          if gen = t.generation then begin
            t.decoding <- t.decoding - 1;
            if t.states.(i) == Loading then begin
              back_off t [ i ];
              Gl.report (Printf.sprintf "chunk %d: %s" i msg);
              refill t
            end
          end)
        ~on_dead:(fun () ->
          if gen = t.generation then begin
            t.decoding <- t.decoding - 1;
            if t.states.(i) == Loading then begin
              t.states.(i) <- Absent;
              refill t;
              t.on_change ()
            end
          end)

(* A whole answer (no store): every chunk read in place from the response. *)
and receive t r (buf : Typed_array.arrayBuffer Js.t) ~whole ~part_base =
  let src = Pack_source.of_array_buffer buf in
  let base = if whole then part_base else r.range.first in
  List.iter
    (fun i ->
      let pos = int_of_float (t.m.chunks.(i).offset -. base) in
      if t.states.(i) == Loading then
        if can_worker_decode t i then
          if of_use t i then dispatch_decode t i buf ~pos ~transfer:false
          else t.states.(i) <- Absent
        else enqueue_raw t i buf src ~pos)
    r.range.items

(* One chunk in a buffer of its own (from the store, or cut out and checked by it). *)
and receive_own t i (buf : Typed_array.arrayBuffer Js.t) =
  if t.states.(i) == Loading then
    if can_worker_decode t i then
      if of_use t i then dispatch_decode t i buf ~pos:0 ~transfer:true
      else t.states.(i) <- Absent
    else enqueue_raw t i buf (Pack_source.of_array_buffer buf) ~pos:0

and start t (range : int Chunk_policy.range) =
  match t.store with
  | Some store -> start_checked t store range
  | None ->
      let part, part_base = Parts.of_offset t.m.data_parts range.first in
      let url = Parts.part_url t.data_url part in
      let local_first = range.first -. part_base
      and local_last = range.last -. part_base in
      let controller = new%js Abort.controller in
      let r =
        {
          range;
          abort = (fun () -> controller##abort);
          stored = false;
          status = 0;
          started = now ();
        }
      in
      List.iter (fun i -> t.states.(i) <- Loading) range.items;
      t.live <- r :: t.live;
      t.requests <- t.requests + 1;
      push_log t r;
      ignore
        (Range_request.fetch url ~first:local_first ~last:local_last
           ~signal:(Js.Unsafe.inject controller##.signal)
        |> Promise.then_ (fun (resp : Fetch.response Js.t) ->
            let status = resp##.status in
            if status <> 206 && status <> 200 then
              reject_msg (Printf.sprintf "%s: HTTP %d" url status)
            else Promise.map (fun b -> (b, status = 200)) resp##arrayBuffer)
        |> Promise.map (fun (buf, whole) ->
            if r.status = 0 then begin
              finish t r 1;
              t.fetched <- t.fetched +. float buf##.byteLength;
              deliver t ~source:Network ~bytes:buf##.byteLength (fun () ->
                  receive t r buf ~whole ~part_base)
            end)
        |> Promise.catch (fun e -> failed t r e))

(* With the store: the worker fetches the range, checks every chunk (its geometry
   prefix) against its hash in the manifest, stores it, and sends each one in a buffer
   of its own. For pure v3 geometry ranges when [decode_worker] holds a direct
   [MessagePort] to [store_worker], the buffers stream straight between the two
   workers without waking the main thread until decoded. *)
and start_checked t store (range : int Chunk_policy.range) =
  let part, part_base = Parts.of_offset t.m.data_parts range.first in
  let url = Parts.part_url t.data_url part in
  let local_first = range.first -. part_base
  and local_last = range.last -. part_base in
  match
    ( direct_store_worker t,
      List.for_all
        (fun i -> not (Map_manifest.is_label_chunk t.m i))
        range.items )
  with
  | Some dw, true ->
      let gen = t.generation in
      let r =
        { range; abort = ignore; stored = false; status = 0; started = now () }
      in
      List.iter (fun i -> t.states.(i) <- Loading) range.items;
      t.live <- r :: t.live;
      t.requests <- t.requests + 1;
      push_log t r;
      let items =
        List.map
          (fun i ->
            let e = t.m.chunks.(i) in
            (i, key t i, e.offset -. part_base, e.prefix, e.points, e.features))
          range.items
      in
      let abort =
        Decode_worker.fetch_decode dw ~generation:gen ~url ~first:local_first
          ~last:local_last ~items
          ~on_fetch_done:(fun ~bytes ~ok_chunks ~stale_chunks ->
            if gen = t.generation && r.status = 0 then begin
              finish t r 1;
              t.fetched <- t.fetched +. float bytes;
              t.decoding <- t.decoding + List.length ok_chunks;
              deliver t ~source:Network ~bytes (fun () ->
                  List.iter
                    (fun i ->
                      t.states.(i) <- Stale;
                      note_change t;
                      t.stale <- t.stale + 1;
                      Gl.report
                        (Printf.sprintf
                           "chunk %d: the bytes on the server differ from the \
                            manifest (the map was rebuilt: reload the page)"
                           i))
                    stale_chunks)
            end)
          ~on_chunk_result:(fun i decoded decode_ms recycle ->
            if gen = t.generation then begin
              t.decoding <- t.decoding - 1;
              if t.states.(i) == Loading then
                if of_use t i then
                  deliver t ~source:Queue ~bytes:0 (fun () ->
                      enqueue_decoded t i decoded decode_ms recycle)
                else begin
                  recycle ();
                  t.states.(i) <- Absent;
                  refill t
                end
              else recycle ()
            end
            else recycle ())
          ~on_chunk_error:(fun i msg ->
            if gen = t.generation then begin
              t.decoding <- t.decoding - 1;
              if t.states.(i) == Loading then begin
                back_off t [ i ];
                Gl.report (Printf.sprintf "chunk %d: %s" i msg);
                refill t
              end
            end)
          ~on_fetch_error:(fun msg ->
            if gen = t.generation && r.status = 0 then begin
              finish t r 3;
              back_off t r.range.items;
              Gl.report
                (Printf.sprintf "fetching chunks %.0f-%.0f: %s" r.range.first
                   r.range.last msg)
            end)
          ~on_dead:(fun ~fetched ~remaining_chunks ->
            if gen = t.generation then begin
              if not fetched then
                begin if r.status = 0 then begin
                  finish t r 3;
                  List.iter
                    (fun i ->
                      if t.states.(i) == Loading then t.states.(i) <- Absent)
                    range.items
                end
                end
              else begin
                t.decoding <- t.decoding - List.length remaining_chunks;
                List.iter
                  (fun i ->
                    if t.states.(i) == Loading then t.states.(i) <- Absent)
                  remaining_chunks
              end;
              refill t;
              t.on_change ()
            end)
      in
      if r.status = 0 then r.abort <- abort
  | _ ->
      let items =
        List.map
          (fun i ->
            (key t i, t.m.chunks.(i).offset -. part_base, t.m.chunks.(i).prefix))
          range.items
      in
      let p, abort =
        Store.fetch store ~url ~first:local_first ~last:local_last items
      in
      let r = { range; abort; stored = false; status = 0; started = now () } in
      List.iter (fun i -> t.states.(i) <- Loading) range.items;
      t.live <- r :: t.live;
      t.requests <- t.requests + 1;
      push_log t r;
      ignore
        (p
        |> Promise.map (fun (res : Store.fetched) ->
            if r.status = 0 then begin
              finish t r 1;
              t.fetched <- t.fetched +. float res.bytes;
              deliver t ~source:Network ~bytes:res.bytes (fun () ->
                  List.iter2
                    (fun i (_, b) ->
                      match b with
                      | Some buf ->
                          if t.states.(i) == Loading then receive_own t i buf
                      | None ->
                          t.states.(i) <- Stale;
                          note_change t;
                          t.stale <- t.stale + 1;
                          Gl.report
                            (Printf.sprintf
                               "chunk %d: the bytes on the server differ from \
                                the manifest (the map was rebuilt: reload the \
                                page)"
                               i))
                    range.items res.chunks)
            end)
        |> Promise.catch (fun e -> failed t r e))

and failed t r e =
  if r.status = 0 then begin
    finish t r 3;
    back_off t r.range.items;
    Gl.report
      (Printf.sprintf "fetching chunks %.0f-%.0f: %s" r.range.first r.range.last
         (error_text e))
  end;
  (* An aborted request: [update] already reset its chunks, which may be loading
     again by now. *)
  Promise.resolve ()

(* An answer handled (its chunks queued by [receive], the queue worked on), or a slice
   of the queue alone; then eviction, more requests and a redraw; timed as a whole
   ({!deliveries}). *)
and deliver t ~source ~bytes receive =
  t.dirty := true;
  let t0 = now () in
  let changes = t.cache.changes in
  receive ();
  let chunks = drain t in
  let t1 = now () in
  evict t;
  let t2 = now () in
  refill t;
  let t3 = now () in
  (* A frame when the drawing may change, or to go on with the queue (a frame renews
     the budget). Label chunks alone change nothing drawn until their set is complete:
     no frame for them (now that they come after the map, a frame of the whole map for
     each answer put the 445 label chunks of zoom 14 over Paris on screen 350 ms later,
     on a laptop). *)
  if t.cache.changes <> changes || t.queue_len > 0 || labels_ready t then
    t.on_change ();
  push_delivery t
    {
      at = t0;
      chunks;
      bytes;
      source;
      receive_ms = t1 -. t0;
      evict_ms = t2 -. t1;
      refill_ms = t3 -. t2;
      total_ms = now () -. t0;
    }

(* A chunk from the offline store; a miss (evicted meanwhile) goes back to the network.
   For v3 geometry chunks with a direct [store_worker <-> decode_worker] port, the OPFS
   read streams straight to [decode_worker] so the main thread wakes once with decoded
   buffers ready for WebGL upload. *)
and start_stored t store i =
  let e = t.m.chunks.(i) in
  let r =
    {
      range =
        {
          first = e.offset;
          last = e.offset +. float (e.prefix - 1);
          items = [ i ];
        };
      abort = ignore;
      stored = true;
      status = 0;
      started = now ();
    }
  in
  t.states.(i) <- Loading;
  t.live <- r :: t.live;
  match (direct_store_worker t, not (Map_manifest.is_label_chunk t.m i)) with
  | Some dw, true ->
      let gen = t.generation in
      let k = key t i in
      let abort =
        Decode_worker.decode_store dw ~generation:gen ~chunk:i ~key:k
          ~len:e.prefix ~points:e.points ~features:e.features
          ~verify:(Store.verify store)
          ~on_result:(fun decoded decode_ms recycle ->
            if gen = t.generation && r.status = 0 then begin
              finish t r 1;
              t.store_hits <- t.store_hits + 1;
              t.store_bytes <- t.store_bytes +. float e.prefix;
              t.fetched <- t.fetched +. float e.prefix;
              deliver t ~source:Store ~bytes:e.prefix (fun () ->
                  if t.states.(i) == Loading then
                    if of_use t i then
                      enqueue_decoded t i decoded decode_ms recycle
                    else begin
                      recycle ();
                      t.states.(i) <- Absent
                    end
                  else recycle ())
            end
            else recycle ())
          ~on_miss:(fun () ->
            if gen = t.generation && r.status = 0 then begin
              finish t r 1;
              Store.forget store k;
              deliver t ~source:Store ~bytes:e.prefix (fun () ->
                  if t.states.(i) == Loading then t.states.(i) <- Absent)
            end)
          ~on_error:(fun msg ->
            if gen = t.generation && r.status = 0 then begin
              finish t r 3;
              back_off t [ i ];
              Gl.report (Printf.sprintf "chunk %d: %s" i msg);
              refill t
            end)
          ~on_dead:(fun () ->
            if gen = t.generation && r.status = 0 then begin
              finish t r 3;
              if t.states.(i) == Loading then t.states.(i) <- Absent;
              refill t;
              t.on_change ()
            end)
      in
      if r.status = 0 then r.abort <- abort
  | _ ->
      ignore
        (Store.get store (key t i) ~length:e.prefix
        |> Promise.map (fun b ->
            if r.status = 0 then begin
              finish t r 1;
              deliver t ~source:Store ~bytes:e.prefix (fun () ->
                  match b with
                  | Some buf ->
                      t.store_hits <- t.store_hits + 1;
                      t.store_bytes <- t.store_bytes +. float e.prefix;
                      t.fetched <- t.fetched +. float e.prefix;
                      receive_own t i buf
                  | None -> t.states.(i) <- Absent)
            end)
        |> Promise.catch (fun e ->
            if r.status = 0 then begin
              finish t r 3;
              back_off t [ i ];
              Gl.report
                (Printf.sprintf "store: reading chunk %d: %s" i (error_text e))
            end;
            Promise.resolve ()))

(* Requests the wanted chunks not loaded nor loading, in priority order: those in the
   store from it (up to [store_reads] at a time), the others from the network. *)
and refill t =
  let net = List.length (List.filter (fun r -> not r.stored) t.live) in
  let stored = List.length t.live - net in
  let time = now () in
  let missing = ref [] in
  List.iter
    (fun i ->
      if
        t.states.(i) == Absent
        && (not (loaded t i))
        && (not (left_to_another t i))
        && t.retry_at.(i) <=. time
        && (t.geometry_pages_ok || not (Map_manifest.is_label_chunk t.m i))
      then missing := i :: !missing)
    t.wanted_list;
  t.view_requested <-
    t.geometry_pages_ok
    && not
         (List.exists
            (fun i ->
              (not (Map_manifest.is_label_chunk t.m i)) && rank t i <= 1)
            !missing);
  (* The view's label chunks once its geometry is loaded (as the label worker reads
     them: [map_ok]), or [label_hold_ms] after it stopped being (a chunk slow to come
     or failing, a long pan, do not keep the labels away; the first view starts the
     wait). Requested as soon as the geometry was requested, they were read before it:
     10 of 25 label chunks on a fresh page of Luxembourg at zoom 14 (web/test/chunks.sh,
     the machine loaded). *)
  let loaded_now = t.pages_ok && List.for_all (loaded t) t.visible in
  if t.view_loaded && not loaded_now then begin
    t.unloaded_at <- time;
    if t.labels_on && not t.remote_labels then begin
      let stamp = time in
      ignore
        (Dom_html.window##setTimeout
           (Js.wrap_callback (fun () ->
                if (not t.view_loaded) && t.unloaded_at =. stamp then
                  t.on_change ()))
           (Js.float (label_hold_ms +. 10.)))
    end
  end;
  t.view_loaded <- loaded_now;
  if
    not
      (t.view_requested
      && (loaded_now || time -. t.unloaded_at >=. label_hold_ms))
  then
    missing :=
      List.filter (fun i -> not (Map_manifest.is_label_chunk t.m i)) !missing;
  if not (List.is_empty !missing) then begin
    let cx = (t.view.min_x +. t.view.max_x) /. 2.
    and cy = (t.view.min_y +. t.view.max_y) /. 2. in
    let priority i =
      let b = t.m.chunks.(i).box in
      let d =
        Float.hypot
          (((b.min_x +. b.max_x) /. 2.) -. cx)
          (((b.min_y +. b.max_y) /. 2.) -. cy)
      in
      (* By {!rank}, then nearest first. *)
      (rank t i, d)
    in
    let compare_priority (a, ad) (b, bd) =
      let c = Int.compare a b in
      if c <> 0 then c else Float.compare ad bd
    in
    let from_store, from_net =
      match t.store with
      | Some s -> List.partition (fun i -> Store.has s (key t i)) !missing
      | None -> ([], !missing)
    in
    (match t.store with
    | Some s ->
        (* Backpressure against the decode worker and upload queue: keep at most
           [store_reads] chunks in flight + decoding + queued so OPFS does not
           flood RAM ahead of decoding or the per-frame upload budget during fast pans. *)
        let store_limit =
          if Option.is_some t.budget then
            max 0 (store_reads - t.queue_len - t.decoding)
          else max 0 (store_reads - t.decoding)
        in
        if stored < store_limit && not (List.is_empty from_store) then begin
          let n = ref stored in
          List.iter
            (fun (_, i) ->
              if !n < store_limit then begin
                incr n;
                start_stored t s i
              end)
            (List.sort
               (fun (p1, i1) (p2, i2) ->
                 let c = compare_priority p1 p2 in
                 if c <> 0 then c else Int.compare i1 i2)
               (List.map (fun i -> (priority i, i)) from_store))
        end
    | None -> ());
    if net < t.max_in_flight && not (List.is_empty from_net) then begin
      let ranges =
        Chunk_policy.coalesce ~parts:t.m.data_parts ~max_length:t.max_length
          ~max_gap:t.max_gap
          (List.map
             (fun i -> (t.m.chunks.(i).offset, t.m.chunks.(i).prefix, i))
             from_net)
        |> List.map (fun (r : int Chunk_policy.range) ->
            let min_priority p i =
              let q = priority i in
              if compare_priority p q <= 0 then p else q
            in
            (List.fold_left min_priority (max_int, infinity) r.items, r))
        |> List.sort (fun (a, _) (b, _) -> compare_priority a b)
      in
      let n = ref net in
      List.iter
        (fun (_, r) ->
          if !n < t.max_in_flight then begin
            incr n;
            start t r
          end)
        ranges
    end
  end

(* ---- Selection ---- *)

(* Of the chunks meeting the box around the view, those meeting the view: on a phone
   turned by 45 degrees the box is over twice as large. *)
let in_view t (cam : Camera.t) ~margin l =
  if cam.bearing =. 0. then l
  else
    List.filter
      (fun i ->
        let b : Map_chunk.box = t.m.chunks.(i).box in
        Camera.sees cam ~margin ~min_x:b.min_x ~min_y:b.min_y ~max_x:b.max_x
          ~max_y:b.max_y)
      l

let tier_chunks t cam k ~margin box =
  in_view t cam ~margin (Map_manifest.search t.m ~tier:k box)

(* The pages the view needs (M10): those of tier [k] (with the margin), of tier 0, and
   of the label chunks of tier [k]; asked for, and the view waits for them to look
   for its chunks there. *)
let request_pages t k ~view ~wide =
  let missing labels k box =
    Map_manifest.missing_pages t.m ~labels ~tier:k box
  in
  let geometry = missing false k wide
  and labels =
    if t.labels_on then
      List.concat_map (fun j -> missing true j wide) t.label_tiers_on
    else []
  in
  let tier0 = missing false 0 view in
  let all = geometry @ tier0 @ labels in
  t.wide_pages_ok <- List.is_empty all;
  Map_pages.request t.pages all ~on_error:(fun msg ->
      Gl.report msg;
      let d = Map_pages.retry_delay t.pages in
      if Float.is_finite d then
        ignore
          (Dom_html.window##setTimeout
             (Js.wrap_callback (fun () ->
                  if not t.wide_pages_ok then t.on_change ()))
             (Js.float (d +. 10.))));
  t.pages_ok <- List.is_empty geometry || List.is_empty (missing false k view);
  (* The view's own (not the margin's: offline, at the edge of a region downloaded, a
     page of the margin may never come). *)
  t.geometry_pages_ok <- t.pages_ok && List.is_empty tier0;
  t.label_pages_ok <- List.is_empty labels

(* The queue, after a frame: a task of its own (so that the frame is not delayed). *)
let schedule_slice t =
  if (not t.slice) && t.queue_len > 0 then begin
    t.slice <- true;
    ignore
      (Dom_html.window##setTimeout
         (Js.wrap_callback (fun () ->
              t.slice <- false;
              if t.queue_len > 0 then deliver t ~source:Queue ~bytes:0 ignore))
         (Js.float 0.))
  end

(* Cancels the requests of no more use. *)
let cancel_useless t =
  List.iter
    (fun r ->
      if not (List.exists (of_use t) r.range.items) then begin
        let abort = r.abort in
        finish t r 2;
        if not r.stored then t.aborted <- t.aborted + 1;
        List.iter
          (fun i -> if t.states.(i) == Loading then t.states.(i) <- Absent)
          r.range.items;
        abort ()
      end)
    t.live

(* The list of the chunks wanted: those that [t] no longer wants may have been left to it
   by the loaders after it. *)
let set_wanted t l =
  if not (List.equal Int.equal l t.wanted_list) then
    List.iter
      (fun o -> if o.order > t.order then o.dirty := true)
      t.cache.loaders;
  t.wanted_list <- l

let rest t =
  if not t.resting then begin
    t.resting <- true;
    t.dirty := true;
    t.want_mark <- t.want_mark + 1;
    set_wanted t [];
    t.visible <- [];
    t.label_view <- [];
    t.label_set <- None;
    t.drawn <- [];
    refresh_queue t;
    cancel_useless t;
    evict t
  end

let update ?(keep_spent = false) t (cam : Camera.t) =
  if not keep_spent then t.spent := 0.;
  let same_cam =
    match t.last_cam with
    | Some (cx, cy, zoom, w, h, bearing) ->
        cx =. cam.cx && cy =. cam.cy && zoom =. cam.zoom && w =. cam.width
        && h =. cam.height && bearing =. cam.bearing
    | None -> false
  in
  if same_cam && not !(t.dirty) then schedule_slice t
  else begin
    t.dirty := false;
    t.resting <- false;
    t.last_cam <-
      Some (cam.cx, cam.cy, cam.zoom, cam.width, cam.height, cam.bearing);
    let tiers = t.m.tiers in
    let k =
      match t.forced with
      | Some k -> k
      | None ->
          Chunk_policy.choose_tier tiers ~current:t.tier
            ~hysteresis:t.hysteresis ~zoom:cam.zoom
    in
    t.tier <- Some k;
    (* The label tiers of tier [k]: its own, and its label sets (points of interest) from
       their zoom, kept down to 0.3 below it (the hysteresis of the tiers). *)
    t.label_tiers_on <-
      List.filter
        (fun j ->
          let z = Map_manifest.label_tier_min_zoom t.m j in
          z <=. 0. || cam.zoom >=. z
          || (List.memq j t.label_tiers_on && cam.zoom >=. z -. t.hysteresis))
        (Map_manifest.label_tiers_of t.m ~tier:k);
    let view = view_box cam ~margin:0. in
    t.view <- view;
    let wide = view_box cam ~margin:t.margin in
    request_pages t k ~view ~wide;
    let g = t.want_mark + 1 in
    t.want_mark <- g;
    let wl = ref [] in
    let mark i =
      if t.wanted_gen.(i) <> g then begin
        t.wanted_gen.(i) <- g;
        wl := i :: !wl
      end
    in
    let wide_chunks = tier_chunks t cam k ~margin:t.margin wide in
    List.iter mark wide_chunks;
    let tier0_view = tier_chunks t cam 0 ~margin:0. view in
    List.iter mark tier0_view;
    let label_view =
      if t.labels_on then
        List.concat_map
          (fun j ->
            in_view t cam ~margin:t.margin
              (Map_manifest.search_labels t.m ~tier:j wide))
          t.label_tiers_on
      else []
    in
    if not t.remote_labels then List.iter mark label_view;
    set_wanted t !wl;
    let visible =
      if k = 0 then tier0_view
      else
        List.filter (fun i -> meets t.m.chunks.(i).box view) wide_chunks
        |> in_view t cam ~margin:0.
    in
    t.visible <- visible;
    t.label_view <- label_view;
    refresh_queue t;
    (* The labels: a complete set, else the last one (kept as long as its tier is). *)
    (if t.label_pages_ok && List.for_all (loaded t) label_view then
       t.label_set <-
         Some
           (List.filter_map
              (fun i ->
                match t.cache.held.(i) with
                | Some (Labels l) -> Some (i, l)
                | _ -> None)
              label_view)
     else
       match t.label_set with
       | Some ((i, _) :: _) when Map_manifest.tier_of_chunk t.m i <> k ->
           t.label_set <- None
       | _ -> ());
    cancel_useless t;
    (* What to draw. *)
    let loaded_of l = List.filter_map (chunk t) l in
    (* A tier is complete in the view when the pages there are loaded too (else the
       chunks found are only some of those there). *)
    let complete k' cs =
      (if k' = k then t.pages_ok
       else
         List.is_empty
           (Map_manifest.missing_pages t.m ~labels:false ~tier:k' view))
      && List.for_all (loaded t) cs
    in
    if complete k visible then begin
      t.drawn <- [ loaded_of visible ];
      t.fallback <- -1
    end
    else begin
      let others =
        List.init (Array.length tiers) Fun.id
        |> List.filter (fun j -> j <> k)
        |> List.sort (fun a b ->
            let c = compare (abs (a - k)) (abs (b - k)) in
            if c <> 0 then c else Bool.compare (a > k) (b > k))
      in
      let found =
        List.find_map
          (fun j ->
            let cs =
              if j = 0 then tier0_view else tier_chunks t cam j ~margin:0. view
            in
            if complete j cs then Some (j, cs) else None)
          others
      in
      match found with
      | Some (f, cs) ->
          t.fallback <- f;
          t.drawn <- [ loaded_of cs; loaded_of visible ]
      | None ->
          t.fallback <- -1;
          t.drawn <- [ loaded_of visible ]
    end;
    List.iter
      (List.iter (fun c -> Lru.touch t.cache.lru (Chunk_renderer.index c)))
      t.drawn;
    Option.iter (List.iter (fun (i, _) -> Lru.touch t.cache.lru i)) t.label_set;
    evict t;
    refill t;
    schedule_slice t
  end

let passes t = t.drawn

let loaded_chunks t =
  let acc = ref [] in
  Lru.iter
    (fun i -> Option.iter (fun c -> acc := c :: !acc) (chunk t i))
    t.cache.lru;
  !acc

let labels t = t.label_set

let sees t (cam : Camera.t) l =
  List.filter
    (fun i ->
      let b : Map_chunk.box = t.m.chunks.(i).box in
      Camera.meets cam ~margin:0. ~min_x:b.min_x ~min_y:b.min_y ~max_x:b.max_x
        ~max_y:b.max_y)
    l

let touched t = t.cache.changes

let drawn_in t cam =
  match List.rev t.drawn with
  | [] -> []
  | l :: rest -> (
      match sees t cam (List.map Chunk_renderer.index l) with
      | [] -> (
          match rest with
          | fb :: _ -> sees t cam (List.map Chunk_renderer.index fb)
          | [] -> [])
      | hits -> hits)

let in_flight t =
  List.fold_left
    (fun n r -> n + List.length r.range.items)
    (t.queue_len + t.decoding) t.live

let stats t =
  {
    tier = current_tier t;
    visible = List.length t.visible;
    loaded = Lru.length t.cache.lru;
    in_flight = in_flight t;
    cached_bytes = Lru.bytes t.cache.lru;
    limit_bytes = t.cache.limit;
    fetched_bytes = t.fetched;
    requests = t.requests;
    (* HTTP requests only: store reads are not logged *)
    aborted = t.aborted;
    uploads = t.uploads;
    upload_ms = t.upload_ms;
    upload_max_ms = t.upload_max_ms;
    decode_ms = t.decode_ms;
    decode_max_ms = t.decode_max_ms;
    complete = t.fallback < 0 && t.pages_ok && List.for_all (loaded t) t.visible;
    fallback = t.fallback;
    drawn_chunks = List.fold_left (fun n l -> n + List.length l) 0 t.drawn;
    zero_copy = t.zero_copy;
    label_chunks = List.length t.label_view;
    labels_complete =
      t.label_pages_ok
      && (t.remote_labels || List.for_all (loaded t) t.label_view);
    store_hits = t.store_hits;
    store_bytes = t.store_bytes;
    stale = t.stale;
    pages = Array.length t.m.paging.pages;
    pages_loaded = Map_pages.loaded_count t.pages;
    page_requests = Map_pages.requests t.pages;
    page_bytes = Map_pages.bytes t.pages;
    label_reads = t.label_reads;
    early_labels = t.early_labels;
  }

let set_hysteresis t h = t.hysteresis <- h
let set_budget t b = t.budget <- b
let share_budget ~from dst = dst.spent <- from.spent

let complete t =
  t.pages_ok
  && (List.for_all (loaded t) t.visible
     || t.fallback > 0
        && abs (t.fallback - Option.value ~default:0 t.tier) <= 1)

let complete_in t cam =
  let k = current_tier t in
  let min_x, min_y, max_x, max_y = Camera.view_box cam ~margin:0. in
  let box : Map_chunk.box = { min_x; min_y; max_x; max_y } in
  (t.pages_ok
  || List.is_empty (Map_manifest.missing_pages t.m ~labels:false ~tier:k box))
  && (List.for_all (loaded t) (sees t cam t.visible)
     || t.fallback > 0
        && abs (t.fallback - Option.value ~default:0 t.tier) <= 1)

let settled t =
  List.is_empty t.live && t.queue_len = 0 && t.decoding = 0 && t.wide_pages_ok
  && List.for_all (loaded t) t.visible
  && (t.remote_labels || List.for_all (loaded t) t.label_view)

let set_remote_labels t b =
  t.remote_labels <- b;
  t.dirty := true

let label_request t =
  {
    key = t.label_view;
    pages_ok = t.label_pages_ok;
    geometry_pages_ok = t.geometry_pages_ok;
    view_requested = t.view_requested;
    map_ok = t.pages_ok && List.for_all (loaded t) t.visible;
  }

let timings t = List.rev t.timings
let deliveries t = List.rev t.deliveries

let clear_timings t =
  t.timings <- [];
  t.timings_len <- 0;
  t.deliveries <- [];
  t.deliveries_len <- 0

let forget_tier t =
  t.tier <- None;
  t.dirty := true

let reset t =
  t.generation <- t.generation + 1;
  t.decoding <- 0;
  Option.iter
    (fun dw -> Decode_worker.cancel dw ~generation:t.generation)
    t.decode_worker;
  t.dirty := true;
  t.spent := 0.;
  t.view_loaded <- true;
  t.unloaded_at <- 0.;
  Array.fill t.retry_at 0 (Array.length t.retry_at) 0.;
  Array.fill t.failures 0 (Array.length t.failures) 0;
  Array.iter
    (fun q ->
      while not (Queue.is_empty q) do
        drop_payload (Queue.take q).p_payload
      done)
    t.queue;
  t.queue_len <- 0;
  List.iter
    (fun r ->
      let abort = r.abort in
      finish t r 2;
      abort ())
    t.live;
  Array.iteri (fun i s -> if s == Loading then t.states.(i) <- Absent) t.states;
  (* Of the other loaders too: they start from an empty cache at their next update. *)
  Array.iteri (fun i h -> if Option.is_some h then drop t i) t.cache.held;
  List.iter
    (fun o ->
      o.drawn <- [];
      o.label_set <- None)
    t.cache.loaders;
  all_dirty t.cache;
  note_change t;
  t.tier <- None

let log t =
  Js.Unsafe.inject
    (Js.array
       (Array.of_list
          (List.rev_map
             (fun r ->
               Js.array
                 [|
                   Js.number_of_float r.range.first;
                   Js.number_of_float r.range.last;
                   Js.number_of_float (float (List.length r.range.items));
                   Js.number_of_float (float r.status);
                   Js.number_of_float r.started;
                 |])
             t.log)))
