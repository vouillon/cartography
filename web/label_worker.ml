(* The label worker (prototype, page parameter labelworker=1, December 16, 2026). The
   page's loader still chooses the label chunks of the view (its tier, with hysteresis;
   the index pages); this worker fetches those chunks itself (HTTP ranges, or the
   offline store through a port of its own), decodes them, ranks their candidates and
   runs both placement chains as Label_layer does on the main thread (the same code,
   copied: decode, prepare, make_job, work), measuring texts with an OffscreenCanvas,
   and sends back the labels placed at the step asked for. The page keeps the text
   atlas, the items and the drawing. See web/README.md, "Label placement in a worker".

   Protocol (page -> worker): init {manifest, url, dpr, ah, port, fail,
   smoothTier, font, iconScale}; view {key?,
   recs?, keys?, stored?, pagesOk, mapOk, zoom, bearing, dpr, ah, theme, routes,
   textScale}; ping. Worker -> page: ready {urls}; inited; result {gen, key, base, k,
   bearing, placed, own, meta, texts, xy, dropped, counts, stats}; trees {chunk, xy} (null: no longer in view); pong; error {msg, fatal}. [fail] (labelworkerfail=..., a test of the
   page's fallback): "init" fails the init; once it has sent a result (labelworkerfail=
   MODE:N, N results), "crash" throws at the next view message with a new set of
   chunks (uncaught: an error event on the page), "silent" answers nothing more (but
   still draws the images the page asks for, those of the results it sent). *)
open Js_of_ocaml
open Map_format
module P = Label_place
module Int_tbl = Hashtbl.Make (Int)

module Pair_tbl = Hashtbl.Make (struct
  type t = int * string

  let equal (a, b) (c, d) = a = c && String.equal b d
  let hash (a, b) = a * 31 lxor String.hash b
end)

let now () = Js.to_float Performance.performance##now
let inj = Js.Unsafe.inject

(* The first time of each step of the start (epoch ms: comparable with the page's),
   for the [__map.labelWorker()] hook. *)
let timeline : (string * float) list ref = ref []

let mark name =
  if not (List.exists (fun (k, _) -> String.equal k name) !timeline) then
    timeline :=
      ( name,
        Js.float_of_number (Js.Unsafe.get Performance.performance "timeOrigin")
        +. now () )
      :: !timeline

let field (o : Js.Unsafe.any) name : Js.Unsafe.any =
  Js.Unsafe.get o (Js.string name)

let present (x : Js.Unsafe.any) = not (Js.Unsafe.equals x Js.null)
let to_float (o : Js.Unsafe.any) = Js.float_of_number (Js.Unsafe.coerce o)
let to_int o = int_of_float (to_float o)
let to_bool (o : Js.Unsafe.any) = Js.to_bool (Js.Unsafe.coerce o)
let to_string (o : Js.Unsafe.any) = Js.to_string (Js.Unsafe.coerce o)
let str s = inj (Js.string s)
let num f = inj (Js.number_of_float f)

let post ?(transfer = [||]) fields =
  ignore
    (Js.Unsafe.meth_call Js.Unsafe.global "postMessage"
       [| inj (Js.Unsafe.obj (Array.of_list fields)); inj (Js.array transfer) |]
      : Js.Unsafe.any)

let error_text e =
  try
    Js.to_string (Js.Unsafe.meth_call (Promise.error_to_any e) "toString" [||])
  with _ -> "error"

(* A JS Error: its message survives toString () under wasm_of_ocaml (an OCaml
   exception shows as "[object WebAssembly.Exception]"). *)
let reject_msg msg =
  Promise.reject
    (Promise.error_of_any
       (Js.Unsafe.inject (new%js Js.error_constr (Js.string msg))))

(* ---- Measuring (as Text_atlas: the same sizes) ---- *)

type measurer = {
  ctx : Js.Unsafe.any;
  mutable font : string;
  mutable tracking : float;
  widths : float Pair_tbl.t;  (** Text width, device pixels (capped). *)
  mutable widths_old : float Pair_tbl.t;
  font_cache : string array;
  mutable dpr : float;
  mutable ah : int;
      (** The page's atlas height (texts over a quarter never fit). *)
  mutable measured : int;
  mutable measure_ms : float;
}

let atlas_w = 2048
let widths_cap = 32768

let make_measurer nstyles =
  let canvas =
    Js.Unsafe.new_obj Js.Unsafe.global##._OffscreenCanvas [| inj 1; inj 1 |]
  in
  let ctx = Js.Unsafe.meth_call canvas "getContext" [| str "2d" |] in
  if not (present ctx) then failwith "OffscreenCanvas 2d context unavailable";
  {
    ctx;
    font = "";
    tracking = nan;
    widths = Pair_tbl.create 4096;
    widths_old = Pair_tbl.create 16;
    font_cache = Array.make nstyles "";
    dpr = 1.;
    ah = 1024;
    measured = 0;
    measure_ms = 0.;
  }

let font_cached ms (styles : Map_labels.style array) cls =
  let cached = ms.font_cache.(cls) in
  if not (String.equal cached "") then cached
  else begin
    let f = Map_font.css styles.(cls) ~dpr:ms.dpr in
    ms.font_cache.(cls) <- f;
    f
  end

let widths_find ms key =
  match Pair_tbl.find_opt ms.widths key with
  | Some _ as r -> r
  | None -> (
      match Pair_tbl.find_opt ms.widths_old key with
      | Some w as r ->
          Pair_tbl.replace ms.widths key w;
          r
      | None -> None)

let widths_put ms key w =
  if Pair_tbl.length ms.widths >= widths_cap then begin
    let prev = ms.widths_old in
    Pair_tbl.reset prev;
    let cur = Pair_tbl.create 4096 in
    Pair_tbl.iter (fun k v -> Pair_tbl.replace cur k v) ms.widths;
    ms.widths_old <- cur;
    Pair_tbl.reset ms.widths
  end;
  Pair_tbl.replace ms.widths key w

let rec text_width ms styles ~cls text =
  match widths_find ms (cls, text) with
  | Some w -> w
  | None when String.contains text '\n' ->
      let w = Text_atlas.widest (text_width ms styles ~cls) text in
      widths_put ms (cls, text) w;
      w
  | None ->
      let t0 = now () in
      let f = font_cached ms styles cls in
      if not (String.equal f ms.font) then begin
        Js.Unsafe.set ms.ctx (Js.string "font") (str f);
        ms.font <- f
      end;
      let s = styles.(cls) in
      let tr = s.tracking_px *. ms.dpr in
      if tr <>. ms.tracking then begin
        Js.Unsafe.set ms.ctx
          (Js.string "letterSpacing")
          (str (if tr >. 0. then Printf.sprintf "%.2fpx" tr else "0px"));
        ms.tracking <- tr
      end;
      let f = Text_atlas.measure_text ms.ctx in
      let w =
        if Text_atlas.is_signs s then
          Text_atlas.signs_width s ~dpr:ms.dpr f text
        else f text
      in
      widths_put ms (cls, text) w;
      ms.measured <- ms.measured + 1;
      ms.measure_ms <- ms.measure_ms +. (now () -. t0);
      w

(* As Text_atlas's: the image of a text, device pixels. *)
let pixel_size (styles : Map_labels.style array) dpr ~cls ~text text_w =
  Text_atlas.block_px styles.(cls) ~dpr ~lines:(P.line_count text) text_w

let measure ms styles _ (c : P.candidate) =
  if String.equal c.text "" then c
  else
    let w, h =
      pixel_size styles ms.dpr ~cls:c.cls ~text:c.text
        (text_width ms styles ~cls:c.cls c.text)
    in
    if w <= atlas_w && h <= ms.ah / 4 then
      { c with width = float w /. ms.dpr; height = float h /. ms.dpr }
    else c

let min_size ms (styles : Map_labels.style array) _ (c : P.candidate) =
  if String.equal c.text "" then (0., 0.)
  else
    let cls = c.cls and text = c.text in
    let tw =
      match widths_find ms (cls, text) with
      | Some tw -> tw
      | None -> Text_atlas.least_width styles.(cls) ~dpr:ms.dpr text
    in
    let w, h = pixel_size styles ms.dpr ~cls ~text tw in
    (float w /. ms.dpr, float h /. ms.dpr)

(* ---- The offline store, through a port to its worker ---- *)

type port = {
  p : Js.Unsafe.any;
  waiting : ((Js.Unsafe.any -> unit) * (string -> unit)) Int_tbl.t;
  mutable next : int;
}

let port_request ?(transfer = [||]) pt fields : Js.Unsafe.any Promise.t =
  let id = pt.next in
  pt.next <- (if id >= max_int - 1 then 1 else id + 1);
  let p, resolve, reject = Promise.with_resolvers () in
  let fail msg =
    reject
      (Promise.error_of_any
         (Js.Unsafe.inject (new%js Js.error_constr (Js.string msg))))
  in
  Int_tbl.replace pt.waiting id (resolve, fail);
  (try
     ignore
       (Js.Unsafe.meth_call pt.p "postMessage"
          [|
            inj (Js.Unsafe.obj (Array.of_list (("id", inj id) :: fields)));
            inj (Js.array transfer);
          |]
         : Js.Unsafe.any)
   with _ ->
     Int_tbl.remove pt.waiting id;
     fail "store port postMessage failed");
  p

let make_port p =
  let pt = { p; waiting = Int_tbl.create 16; next = 1 } in
  Js.Unsafe.set p (Js.string "onmessage")
    (Js.wrap_callback (fun (ev : Js.Unsafe.any) ->
         let d = field ev "data" in
         let id = to_int (field d "id") in
         match Int_tbl.find_opt pt.waiting id with
         | Some (k, _) ->
             Int_tbl.remove pt.waiting id;
             k d
         | None -> ()));
  Js.Unsafe.set p
    (Js.string "onmessageerror")
    (Js.wrap_callback (fun _ ->
         let pending =
           Int_tbl.fold (fun _ (_, f) acc -> f :: acc) pt.waiting []
         in
         Int_tbl.clear pt.waiting;
         List.iter (fun f -> f "store port message error") pending));
  pt

(* ---- State ---- *)

type record = {
  offset : float;
  length : int;
  key : string;
  mutable stored : bool;
}

type live = {
  items : int list;
  abort : unit -> unit;
  net : bool;
  mutable over : bool;
}

(* As Label_layer.chunk, with the rows whose candidate the page holds. *)
type chunk = {
  labels : Map_labels.t;
  ranked : P.ranked_chunk;
  chunk_zooms : (float * float) array;
  high : P.ranked_chunk;
      (** As in Label_layer; their rows come after those of [ranked]. *)
  high_zooms : (float * float) array;
  sent : bool array;
}

type pass = {
  ranking : P.ranking;
  zooms : (float * float) array;
  origin : (int * int) array;  (** Per candidate: its chunk and row. *)
}

type job = {
  key : int list;
  base_key : int list;
  own : pass;
  pois : pass;
  base : float;
  chain : P.chain;
  poi_chain : P.chain option;
  created : float;
  mutable work_ms : float;
}

type prep = {
  set_key : int list;
  own_chunks : (int * Map_labels.t) list;
  set_chunks : (int * Map_labels.t) list;
  high_chunks : (int * Map_labels.t) list;
  prep_base : float;
  kept : (pass * P.chain) option;
  mutable todo : (int * int * Map_labels.t) list;
  mutable own_work : P.ranking_work option;
  mutable poi_work : P.ranking_work option;
  taken : float;
  mutable prep_ms : float;
}

(* The page's atlas: its images drawn here (Text_atlas.set_drawer), on a canvas of
   their size, read and sent back (their buffers transferred). The icons are the
   manifest's (none before init). *)
let pen =
  lazy
    (let canvas =
       Js.Unsafe.new_obj
         Js.Unsafe.global##._OffscreenCanvas
         [| inj 256; inj 64 |]
     in
     let ctx =
       Js.Unsafe.meth_call canvas "getContext"
         [|
           str "2d";
           inj
             (Js.Unsafe.obj
                [|
                  ("alpha", inj Js._true); ("willReadFrequently", inj Js._true);
                |]);
         |]
     in
     if not (present ctx) then failwith "OffscreenCanvas 2d context unavailable";
     (canvas, ctx))

let batch_bytes = 1 lsl 20

type img_item = (int * string) * int * float * int * int

type st = {
  m : Map_manifest.t;
  smooth_tier : int;  (** As Label_layer's. *)
  styles : Map_labels.style array;  (** Scaled in place, from [base_styles]. *)
  base_styles : Map_labels.style array;
  mutable text_scale : float;
  pen_paths : Js.Unsafe.any option array;
  data_url : string;
  port : port option;
  verify : bool;
  ms : measurer;
  tick_post : unit -> unit;
  mutable retry_timer_at : float;
  records : record Int_tbl.t;
  labels : Map_labels.t Int_tbl.t;  (** Read, by chunk. *)
  stamps : int Int_tbl.t;
  mutable clock : int;
  mutable label_bytes : int;
  loading : unit Int_tbl.t;
  retry : (float * int) Int_tbl.t;
  mutable live : live list;
  chunks : chunk Int_tbl.t;  (** Ranked, by chunk. *)
  mutable dropped : int list;
  trees : unit Int_tbl.t;  (** The chunks whose trees the page has. *)
  mutable want : int list;
  mutable pages_ok : bool;
  mutable zoom : float;
  mutable bearing : float;  (** To place for. *)
  mutable theme : Map_theme.t;
  mutable routes : bool * bool;
      (** Whether the signs of cycle and hiking routes are shown. *)
  mutable job : job option;
  mutable prep : prep option;
  mutable last_own : P.ranking option;
  mutable last_pois : P.ranking option;
  mutable shown : (int list * int) option;
  mutable scheduled : bool;
  mutable gen : int;
  mutable map_ok : bool;
      (** The page has the geometry of the view (for [early]: the loader's
          order). *)
  (* Statistics. *)
  mutable busy_ms : float;
  mutable fetch_ms : float;
      (** Reading the chunks arriving (inflation apart). *)
  mutable requests : int;
  mutable store_reads : int;
  mutable fetched_bytes : float;
  mutable decoded : int;
  mutable candidates_ms : float;
  mutable order_ms : float;
  mutable chain_ms : float;
  mutable new_jobs : int;
  mutable new_job_ms : float;
  mutable results : int;
  mutable result_ms : float;
  mutable advance_ms : float;
  mutable stale : int;
  mutable reads : int;  (** Label chunks received. *)
  mutable early : int;
      (** Of which while the page did not have the view's geometry yet. *)
  mutable hold_until : float;
      (** While the page does not have the view's geometry, no read before
          ([hold_ms] after it lost it: a map that does not complete, e.g. a
          chunk that fails, or a long pan, does not keep the labels away). *)
  mutable hold_timer : bool;
  (* The images of a result's labels near the page's view, drawn after it is sent:
     the view's box (grown by a quarter, as the page's [raster_box]), the pixels per
     unit, the page's atlas generation; the keys sent since it last changed. *)
  shipped : unit Pair_tbl.t;
  mutable img_queue : img_item list list;
      (** Pre-draw batches queued for time-sliced drawing in {!tick}. *)
  mutable img_box : (float array * float array) option;
      (** Where images are drawn in advance, and the view, in it. *)
  mutable epoch : int;
  mutable ppu : float;
  mutable atlas_gen : int;
  mutable img_ms : float;
  mutable imgs : int;
}

let max_in_flight = 6
let store_reads = 16

(* Read label chunks beyond those of the sets in use: at most this many bytes (twice
   their stored size, as the page's loader counts them). *)
let label_cache_bytes = 32 * 1024 * 1024

(* ---- Reading the chunks ---- *)

let wanted_tbl st =
  let w = Int_tbl.create 512 in
  List.iter (fun i -> Int_tbl.replace w i ()) st.want;
  Option.iter
    (fun (j : job) -> List.iter (fun i -> Int_tbl.replace w i ()) j.key)
    st.job;
  Option.iter
    (fun p -> List.iter (fun i -> Int_tbl.replace w i ()) p.set_key)
    st.prep;
  w

let evict st =
  if st.label_bytes > label_cache_bytes then begin
    let keep = wanted_tbl st in
    let l =
      Int_tbl.fold
        (fun i _ acc ->
          if Int_tbl.mem keep i then acc
          else
            (Option.value ~default:0 (Int_tbl.find_opt st.stamps i), i) :: acc)
        st.labels []
    in
    let l = List.sort (fun (a, _) (b, _) -> Int.compare a b) l in
    List.iter
      (fun (_, i) ->
        if st.label_bytes > label_cache_bytes then begin
          Int_tbl.remove st.labels i;
          Int_tbl.remove st.stamps i;
          st.label_bytes <-
            st.label_bytes - (2 * (Int_tbl.find st.records i).length)
        end)
      l
  end

let rec schedule st =
  if not st.scheduled then begin
    st.scheduled <- true;
    (* A persistent MessageChannel (not setTimeout, clamped to 4 ms when nested):
       messages from the page queued meanwhile come first, with zero per-tick
       channel/closure allocation. *)
    st.tick_post ()
  end

(* Chunks that failed wait 1 s, then 2, 4... up to 30 s; one coalesced timer at
   the earliest retry wakes the worker to ask again. *)
and back_off_many st items =
  let t0 = now () in
  let delay = ref 30000. and any = ref false in
  List.iter
    (fun i ->
      any := true;
      let _, n = Option.value ~default:(0., 0) (Int_tbl.find_opt st.retry i) in
      let d = Float.min 30000. (1000. *. (2. ** float n)) in
      Int_tbl.replace st.retry i (t0 +. d, n + 1);
      delay := Float.min !delay d)
    items;
  if !any then begin
    let wake = t0 +. !delay +. 10. in
    if wake <. st.retry_timer_at then begin
      st.retry_timer_at <- wake;
      ignore
        (Js.Unsafe.meth_call Js.Unsafe.global "setTimeout"
           [|
             inj
               (Js.wrap_callback (fun () ->
                    if st.retry_timer_at <=. now () +. 5. then
                      st.retry_timer_at <- infinity;
                    schedule st));
             num (!delay +. 10.);
           |]
          : Js.Unsafe.any)
    end
  end

and back_off st i = back_off_many st [ i ]

(* Direct Container.source over a Uint8Array slice: avoids copying the entire
   compressed v2 chunk into an OCaml string just to inspect its 22-byte header. *)
and u8_source (u8 : Typed_array.uint8Array Js.t) : Container.source =
  let length = u8##.length in
  let base = Pack_source.of_array_buffer u8##.buffer
  and off = u8##.byteOffset in
  let check pos len size =
    if pos < 0 || len < 0 || pos > length || len > (length - pos) / size then
      raise
        (Container.Format_error
           (Printf.sprintf "label chunk: range %d+%d*%d out of %d bytes" pos len
              size length))
  in
  {
    length;
    sub_string =
      (fun ~pos ~len ->
        check pos len 1;
        Typed_array.String.of_uint8Array (u8##subarray pos (pos + len)));
    uint16s =
      (fun ~pos ~len ->
        check pos len 2;
        base.uint16s ~pos:(off + pos) ~len);
    int32s =
      (fun ~pos ~len ->
        check pos len 4;
        base.int32s ~pos:(off + pos) ~len);
    float32s =
      (fun ~pos ~len ->
        check pos len 4;
        base.float32s ~pos:(off + pos) ~len);
    float64s =
      (fun ~pos ~len ->
        check pos len 8;
        base.float64s ~pos:(off + pos) ~len);
  }

(* A chunk's bytes (its own buffer): read, checked, kept. *)
and receive st i (u8 : Typed_array.uint8Array Js.t) =
  let t0 = now () in
  let failed msg =
    Int_tbl.remove st.loading i;
    back_off st i;
    post
      [
        ("op", str "error");
        ("msg", str (Printf.sprintf "label chunk %d: %s" i msg));
      ]
  in
  let keep (l : Map_labels.t) =
    mark "read";
    st.reads <- st.reads + 1;
    if not st.map_ok then st.early <- st.early + 1;
    Int_tbl.remove st.loading i;
    Int_tbl.remove st.retry i;
    let fresh = not (Int_tbl.mem st.labels i) in
    Int_tbl.replace st.labels i l;
    st.clock <- st.clock + 1;
    Int_tbl.replace st.stamps i st.clock;
    if fresh then
      st.label_bytes <- st.label_bytes + (2 * (Int_tbl.find st.records i).length);
    evict st;
    schedule st
  in
  let src = u8_source u8 in
  (match Map_labels.stored_version src with
  | exception Container.Format_error msg -> failed msg
  | v when v = Map_labels.version_2 -> (
      match
        let n, p = Map_labels.deflated_v2 src in
        let z = Typed_array.String.of_uint8Array (u8##subarray p u8##.length) in
        let body = Zlib_inflate.raw ~length:n z in
        let l =
          Map_labels.read_body_v2
            ?icons:(Map_manifest.icons_of_classes st.m)
            body
        in
        Map_manifest.check_labels st.m i l;
        l
      with
      | l -> keep l
      | exception Container.Format_error msg -> failed msg
      | exception e -> failed (Printexc.to_string e))
  | _ -> (
      match
        let l = Map_labels.read src in
        Map_manifest.check_labels st.m i l;
        l
      with
      | l -> keep l
      | exception Container.Format_error msg -> failed msg
      | exception e -> failed (Printexc.to_string e)));
  st.fetch_ms <- st.fetch_ms +. (now () -. t0)

and finish_live st r =
  r.over <- true;
  st.live <- List.filter (fun x -> x != r) st.live

and fetch_net st (range : int Chunk_policy.range) =
  mark "fetch";
  st.requests <- st.requests + 1;
  let part, part_base = Parts.of_offset st.m.data_parts range.first in
  let url = Parts.part_url st.data_url part in
  let local_first = range.first -. part_base
  and local_last = range.last -. part_base in
  List.iter (fun i -> Int_tbl.replace st.loading i ()) range.items;
  let fail r msg =
    if not r.over then begin
      finish_live st r;
      List.iter (fun i -> Int_tbl.remove st.loading i) range.items;
      back_off_many st range.items;
      post [ ("op", str "error"); ("msg", str msg) ];
      schedule st
    end
  in
  match st.port with
  | Some pt ->
      let items =
        Js.array
          (Array.of_list
             (List.map
                (fun i ->
                  let r = Int_tbl.find st.records i in
                  inj
                    (Js.array
                       [|
                         str r.key;
                         num (r.offset -. part_base);
                         num (float r.length);
                       |]))
                range.items))
      in
      let id = pt.next in
      let p =
        port_request pt
          [
            ("op", str "fetch");
            ("url", str url);
            ("first", num local_first);
            ("last", num local_last);
            ("items", inj items);
            ("store", inj Js._true);
          ]
      in
      let r =
        {
          items = range.items;
          abort =
            (fun () ->
              ignore
                (Js.Unsafe.meth_call pt.p "postMessage"
                   [|
                     inj
                       (Js.Unsafe.obj
                          [|
                            ("op", str "abort");
                            ("fetch", inj id);
                            ("id", inj (-1));
                          |]);
                   |]
                  : Js.Unsafe.any));
          net = true;
          over = false;
        }
      in
      st.live <- r :: st.live;
      ignore
        (p
        |> Promise.map (fun d ->
            if not r.over then
              if present (field d "error") then
                fail r ("fetching label chunks: " ^ to_string (field d "error"))
              else begin
                let chunks : Js.Unsafe.any Js.js_array Js.t =
                  Js.Unsafe.coerce (field d "chunks")
                in
                if chunks##.length <> List.length range.items then
                  fail r
                    (Printf.sprintf
                       "fetching label chunks: got %d chunks, expected %d"
                       chunks##.length (List.length range.items))
                else begin
                  finish_live st r;
                  st.fetched_bytes <-
                    st.fetched_bytes +. to_float (field d "bytes");
                  let failed_items = ref [] in
                  List.iteri
                    (fun k i ->
                      try
                        let c : Js.Unsafe.any Js.js_array Js.t =
                          Js.Unsafe.coerce
                            (Js.Optdef.get (Js.array_get chunks k) (fun () ->
                                 failwith "missing chunk entry"))
                        in
                        let b =
                          Js.Optdef.get (Js.array_get c 1) (fun () ->
                              inj Js.null)
                        in
                        if present b then begin
                          (Int_tbl.find st.records i).stored <- true;
                          receive st i
                            (new%js Typed_array.uint8Array_fromBuffer
                               (Js.Unsafe.coerce b))
                        end
                        else begin
                          Int_tbl.remove st.loading i;
                          st.stale <- st.stale + 1;
                          (* Never asked again: the server's file is not the manifest's. *)
                          Int_tbl.replace st.retry i (infinity, 0);
                          post
                            [
                              ("op", str "error");
                              ( "msg",
                                str
                                  (Printf.sprintf
                                     "label chunk %d: the bytes on the server \
                                      differ from the manifest"
                                     i) );
                            ]
                        end
                      with _ ->
                        Int_tbl.remove st.loading i;
                        failed_items := i :: !failed_items)
                    range.items;
                  if not (List.is_empty !failed_items) then
                    back_off_many st !failed_items;
                  schedule st
                end
              end)
        |> Promise.catch (fun e ->
            if not r.over then fail r ("fetching label chunks: " ^ error_text e);
            Promise.resolve ()))
  | None ->
      let controller = new%js Abort.controller in
      let r =
        {
          items = range.items;
          abort = (fun () -> controller##abort);
          net = true;
          over = false;
        }
      in
      st.live <- r :: st.live;
      ignore
        (Range_request.fetch url ~first:local_first ~last:local_last
           ~signal:(Js.Unsafe.inject controller##.signal)
        |> Promise.then_ (fun (resp : Fetch.response Js.t) ->
            let status = resp##.status in
            if status <> 206 && status <> 200 then
              reject_msg (Printf.sprintf "%s: HTTP %d" url status)
            else Promise.map (fun b -> (b, status = 200)) resp##arrayBuffer)
        |> Promise.map (fun ((buf : Typed_array.arrayBuffer Js.t), whole) ->
            if not r.over then begin
              finish_live st r;
              (* Perform bounds checks in float so HTTP 200 files > 1 GiB cannot
                 overflow 31-bit OCaml int under wasm_of_ocaml. *)
              let blen_f = to_float (field (inj buf) "byteLength") in
              st.fetched_bytes <- st.fetched_bytes +. blen_f;
              let base = if whole then part_base else range.first in
              let bad = ref [] in
              List.iter
                (fun i ->
                  try
                    let rc = Int_tbl.find st.records i in
                    let pos_f = rc.offset -. base in
                    let len_f = float rc.length in
                    if
                      pos_f <. 0. || rc.length < 0
                      || pos_f +. len_f >. blen_f
                      || pos_f +. len_f >. float max_int
                    then begin
                      Int_tbl.remove st.loading i;
                      bad := i :: !bad
                    end
                    else
                      let pos = int_of_float pos_f in
                      (* Detach small chunks from a larger coalesced response so
                         v1 label chunks never pin up to 1 MiB in st.labels. *)
                      let u8 =
                        if len_f *. 2. <. blen_f then
                          new%js Typed_array.uint8Array_fromBuffer
                            (buf##slice pos (pos + rc.length))
                        else
                          new%js Typed_array.uint8Array_inBuffer
                            buf pos rc.length
                      in
                      receive st i u8
                  with _ ->
                    Int_tbl.remove st.loading i;
                    bad := i :: !bad)
                range.items;
              if not (List.is_empty !bad) then begin
                back_off_many st !bad;
                post
                  [
                    ("op", str "error");
                    ( "msg",
                      str
                        (Printf.sprintf
                           "%s: answer of %.0f bytes misses %d label chunk(s)"
                           st.data_url blen_f (List.length !bad)) );
                  ]
              end;
              schedule st
            end)
        |> Promise.catch (fun e ->
            if not r.over then fail r ("fetching label chunks: " ^ error_text e);
            Promise.resolve ()))

and read_stored st pt i =
  mark "fetch";
  let rc = Int_tbl.find st.records i in
  Int_tbl.replace st.loading i ();
  let r = { items = [ i ]; abort = ignore; net = false; over = false } in
  st.live <- r :: st.live;
  ignore
    (port_request pt
       [
         ("op", str "get");
         ("key", str rc.key);
         ("length", num (float rc.length));
         ("verify", inj (Js.bool st.verify));
       ]
    |> Promise.map (fun d ->
        if not r.over then begin
          finish_live st r;
          let b = field d "buf" in
          if present b then begin
            st.store_reads <- st.store_reads + 1;
            st.fetched_bytes <- st.fetched_bytes +. float rc.length;
            try
              receive st i
                (new%js Typed_array.uint8Array_fromBuffer (Js.Unsafe.coerce b))
            with _ ->
              Int_tbl.remove st.loading i;
              back_off st i
          end
          else begin
            (* Gone from the store: from the network. *)
            rc.stored <- false;
            Int_tbl.remove st.loading i
          end;
          schedule st
        end)
    |> Promise.catch (fun e ->
        if not r.over then begin
          finish_live st r;
          Int_tbl.remove st.loading i;
          back_off st i;
          post
            [
              ("op", str "error");
              ("msg", str ("store: reading label chunk: " ^ error_text e));
            ];
          schedule st
        end;
        Promise.resolve ()))

(* Requests the chunks wanted, neither read nor being read: from the store if there,
   else by range (coalesced as the page's loader does); nearest to nothing in
   particular: in the order of the set. *)
and refill st =
  let time = now () in
  if (not st.map_ok) && time <. st.hold_until then
    begin if not st.hold_timer then begin
      st.hold_timer <- true;
      ignore
        (Js.Unsafe.meth_call Js.Unsafe.global "setTimeout"
           [|
             inj
               (Js.wrap_callback (fun () ->
                    st.hold_timer <- false;
                    schedule st));
             num (st.hold_until -. time +. 5.);
           |]
          : Js.Unsafe.any)
    end
    end
  else
    let missing =
      List.filter
        (fun i ->
          (not (Int_tbl.mem st.labels i))
          && (not (Int_tbl.mem st.loading i))
          && Int_tbl.mem st.records i
          &&
          match Int_tbl.find_opt st.retry i with
          | Some (at, _) -> at <=. time
          | None -> true)
        st.want
    in
    if not (List.is_empty missing) then begin
      let from_store, from_net =
        match st.port with
        | Some _ ->
            List.partition (fun i -> (Int_tbl.find st.records i).stored) missing
        | None -> ([], missing)
      in
      (match st.port with
      | Some pt ->
          let n =
            ref (List.length (List.filter (fun r -> not r.net) st.live))
          in
          List.iter
            (fun i ->
              if !n < store_reads then begin
                incr n;
                read_stored st pt i
              end)
            from_store
      | None -> ());
      let net = ref (List.length (List.filter (fun r -> r.net) st.live)) in
      if !net < max_in_flight && not (List.is_empty from_net) then
        List.iter
          (fun r ->
            if !net < max_in_flight then begin
              incr net;
              fetch_net st r
            end)
          (Chunk_policy.coalesce ~parts:st.m.data_parts
             ~max_length:(1024 * 1024) ~max_gap:(32 * 1024)
             (List.map
                (fun i ->
                  let r = Int_tbl.find st.records i in
                  (r.offset, r.length, i))
                from_net))
    end

(* ---- Candidates and jobs (as Label_layer) ---- *)

and is_high st (l : Map_labels.label) =
  Summits.is_high st.styles ~cls:l.cls ~priority:l.priority ~text:l.text
  && Map_theme.shows_label st.routes st.styles.(l.cls).name

and decode st ~pass i (ch : Map_labels.t) =
  let m = st.m in
  let nstyles = Array.length st.styles in
  let count = ref 0 and n_high = ref 0 in
  Array.iter
    (fun (l : Map_labels.label) ->
      if
        l.cls >= 0 && l.cls < nstyles
        && Map_manifest.class_pass m l.cls = pass
        && Map_theme.shows_label st.routes st.styles.(l.cls).name
        && not (Trees.is_plain st.styles l)
      then begin
        incr count;
        if pass = 1 && is_high st l then incr n_high
      end)
    ch.labels;
  let n = !count in
  let n_low = n - !n_high in
  let dummy_cand =
    {
      P.priority = 0;
      osm_type = 0;
      id = 0.;
      piece = 0;
      cls = 0;
      text = "";
      line = false;
      width = 0.;
      height = 0.;
      padding = 0.;
      repeat = 0.;
      max_angle = 0.;
      offset = 0.;
      shield = false;
      icon = 0.;
      corners = [||];
      note = "";
      xs = [||];
      ys = [||];
    }
  in
  let cands = Array.make n dummy_cand and chunk_zooms = Array.make n (0., 0.) in
  (* The high summits after the others. *)
  let idx = ref 0 and high_idx = ref n_low in
  Array.iter
    (fun (l : Map_labels.label) ->
      if
        l.cls >= 0 && l.cls < nstyles
        && Map_manifest.class_pass m l.cls = pass
        && Map_theme.shows_label st.routes st.styles.(l.cls).name
        && not (Trees.is_plain st.styles l)
      then begin
        let s = st.styles.(l.cls) in
        let line = s.placement == Line && l.point_count >= 2 in
        let np = if line then l.point_count else 1 in
        let xs =
          Array.init np (fun k ->
              ch.origin_x +. ch.points.{2 * (l.point_first + k)})
        in
        let ys =
          Array.init np (fun k ->
              ch.origin_y +. ch.points.{(2 * (l.point_first + k)) + 1})
        in
        let xs, ys, corners =
          if line && ch.tier = st.smooth_tier then Line_smooth.path xs ys
          else (xs, ys, [||])
        in
        let icon =
          if Trees.is_tree st.styles l then Trees.no_icon
          else
            match Map_manifest.class_icon m l.cls with
            | -1 -> 0.
            | ic -> m.extras.icons.(ic).icon_px
        in
        let text, note =
          if Text_atlas.is_signs s then Route_sign.split l.text else (l.text, "")
        in
        let raw =
          if s.uppercase then Js.to_string (Js.string text)##toUpperCase
          else text
        in
        let high = pass = 1 && is_high st l in
        let next = if high then high_idx else idx in
        let q = !next in
        cands.(q) <-
          {
            P.priority =
              (if high then Summits.priority l.priority
               else Trees.label_priority st.styles l);
            osm_type = l.osm_type;
            id = l.id;
            piece = l.piece;
            cls = l.cls;
            text =
              P.label_text ~wrap_chars:s.wrap_chars ~icon ~cls_name:s.name raw;
            note;
            line;
            width = 0.;
            height = 0.;
            padding = s.padding_px;
            repeat = s.repeat_px;
            max_angle = s.max_angle;
            offset = s.offset_px;
            shield = Option.is_some s.shield;
            icon;
            corners;
            xs;
            ys;
          };
        let min_zoom = Map_theme.label_zoom st.theme s.name l.min_zoom in
        chunk_zooms.(q) <- (min_zoom, l.max_zoom);
        incr next
      end)
    ch.labels;
  let t0 = now () in
  let part first len =
    let cands = Array.sub cands first len in
    ( { P.chunk = i; cands; order = P.sorted cands },
      Array.sub chunk_zooms first len )
  in
  let ranked, chunk_zooms = part 0 n_low
  and high, high_zooms = part n_low (n - n_low) in
  let sort_ms = now () -. t0 in
  ( {
      labels = ch;
      ranked;
      chunk_zooms;
      high;
      high_zooms;
      sent = Array.make n false;
    },
    sort_ms )

and lookup st i (l : Map_labels.t) =
  match Int_tbl.find_opt st.chunks i with
  | Some c when c.labels == l -> Some c
  | _ -> None

(* The trees of a chunk, for the page to draw ([None]: no longer in view). *)
and send_trees i trees =
  match trees with
  | None -> post [ ("op", str "trees"); ("chunk", inj i); ("xy", inj Js.null) ]
  | Some a ->
      let xy = new%js Typed_array.float64Array (Array.length a) in
      Array.iteri (fun k v -> Typed_array.set xy k (Js.number_of_float v)) a;
      post
        ~transfer:[| inj xy##.buffer |]
        [ ("op", str "trees"); ("chunk", inj i); ("xy", inj xy) ]

and drop_chunks st keep =
  Int_tbl.filter_map_inplace
    (fun i () ->
      if Int_tbl.mem keep i then Some ()
      else begin
        send_trees i None;
        None
      end)
    st.trees;
  Int_tbl.filter_map_inplace
    (fun i c ->
      if Int_tbl.mem keep i then Some c
      else begin
        st.dropped <- i :: st.dropped;
        None
      end)
    st.chunks

and start_prep st key =
  mark "prep";
  let m = st.m in
  let s = List.map (fun i -> (i, Int_tbl.find st.labels i)) key in
  let base =
    match s with
    | (i, _) :: _ -> m.tiers.(Map_manifest.tier_of_chunk m i).min_zoom -. 0.5
    | [] -> 0.
  in
  let ntiers = Array.length m.tiers in
  let set_chunks, own_chunks =
    List.partition
      (fun (i, _) -> Map_manifest.label_tier_of_chunk m i >= ntiers)
      s
  in
  let high_chunks =
    List.filter
      (fun (i, (ch : Map_labels.t)) ->
        match lookup st i ch with
        | Some c -> Array.length c.high.cands > 0
        | None -> Array.exists (is_high st) ch.labels)
      set_chunks
  in
  let base_key = List.map fst own_chunks @ List.map fst high_chunks in
  let kept =
    match st.job with
    | Some j when List.equal Int.equal j.base_key base_key && j.base =. base ->
        Some (j.own, j.chain)
    | _ -> None
  in
  let wanted = Int_tbl.create 512 in
  List.iter (fun i -> Int_tbl.replace wanted i ()) key;
  Option.iter
    (fun (j : job) -> List.iter (fun i -> Int_tbl.replace wanted i ()) j.key)
    st.job;
  drop_chunks st wanted;
  let todo pass l = List.map (fun (i, ch) -> (pass, i, ch)) l in
  {
    set_key = key;
    own_chunks;
    set_chunks;
    high_chunks;
    prep_base = base;
    kept;
    todo =
      (if Option.is_some kept then [] else todo 0 own_chunks)
      @ todo 1 set_chunks;
    own_work = None;
    poi_work = None;
    taken = now ();
    prep_ms = 0.;
  }

and make_chain ?under ?one_band st ~base (pass : pass) =
  P.chain ?under ?one_band
    ~rotation:(Camera.rotation st.bearing)
    ~measure:(measure st.ms st.styles) ~min_size:(min_size st.ms st.styles)
    ~order:(P.ranking_order pass.ranking)
    ~base
    (P.ranking_cands pass.ranking)
    pass.zooms

and make_job st (p : prep) =
  let pass_of w chunks ~high =
    let ranking = P.ranked w in
    let found = List.map (fun (i, l) -> (i, Option.get (lookup st i l))) in
    let cs = found chunks and hs = found high in
    {
      ranking;
      zooms =
        Array.concat
          (List.map (fun (_, c) -> c.chunk_zooms) cs
          @ List.map (fun (_, c) -> c.high_zooms) hs);
      origin =
        Array.concat
          (List.map
             (fun (i, c) ->
               Array.init (Array.length c.ranked.cands) (fun r -> (i, r)))
             cs
          @ List.map
              (fun (i, c) ->
                let first = Array.length c.ranked.cands in
                Array.init (Array.length c.high.cands) (fun r -> (i, first + r)))
              hs);
    }
  in
  let base = p.prep_base in
  let own, chain =
    match p.kept with
    | Some k -> k
    | None ->
        let own =
          pass_of (Option.get p.own_work) p.own_chunks ~high:p.high_chunks
        in
        (own, make_chain ~one_band:true st ~base own)
  in
  let pois = pass_of (Option.get p.poi_work) p.set_chunks ~high:[] in
  let poi_chain =
    if Array.length pois.zooms = 0 then None
    else Some (make_chain ~under:chain st ~base pois)
  in
  st.last_own <- Some own.ranking;
  st.last_pois <- Some pois.ranking;
  let wanted = Int_tbl.create 512 in
  List.iter (fun i -> Int_tbl.replace wanted i ()) p.set_key;
  drop_chunks st wanted;
  {
    key = p.set_key;
    base_key = List.map fst p.own_chunks @ List.map fst p.high_chunks;
    own;
    pois;
    base;
    chain;
    poi_chain;
    created = p.taken;
    work_ms = 0.;
  }

and prepare st (p : prep) ~deadline =
  let t0 = now () in
  let units = ref 0 in
  let go () = !units = 0 || now () <. deadline in
  let rec decode_next () =
    match p.todo with
    | (pass, i, l) :: rest when go () ->
        p.todo <- rest;
        if Option.is_none (lookup st i l) then begin
          let td = now () in
          let c, sort_ms = decode st ~pass i l in
          (if pass = 1 && not (Int_tbl.mem st.trees i) then
             match Trees.of_labels st.styles l with
             | [||] -> ()
             | a ->
                 Int_tbl.replace st.trees i ();
                 send_trees i (Some a));
          Int_tbl.replace st.chunks i c;
          st.decoded <- st.decoded + 1;
          st.candidates_ms <- st.candidates_ms +. (now () -. td -. sort_ms);
          st.order_ms <- st.order_ms +. sort_ms;
          incr units
        end;
        decode_next ()
    | _ -> ()
  in
  decode_next ();
  if List.is_empty p.todo then begin
    let tr = now () in
    let ranked l =
      List.map (fun (i, ch) -> (Option.get (lookup st i ch)).ranked) l
    and high l =
      List.map (fun (i, ch) -> (Option.get (lookup st i ch)).high) l
    in
    if Option.is_none p.kept && Option.is_none p.own_work && go () then begin
      p.own_work <-
        Some
          (P.rank ?prev:st.last_own (ranked p.own_chunks @ high p.high_chunks));
      incr units
    end;
    if Option.is_none p.poi_work && go () then begin
      p.poi_work <- Some (P.rank ?prev:st.last_pois (ranked p.set_chunks));
      incr units
    end;
    let merge = function
      | Some w ->
          while (not (P.rank_done w)) && go () do
            ignore (P.rank_step w : bool);
            incr units
          done
      | None -> ()
    in
    merge p.own_work;
    merge p.poi_work;
    st.order_ms <- st.order_ms +. (now () -. tr)
  end;
  let finished = function Some w -> P.rank_done w | None -> false in
  let ready =
    List.is_empty p.todo
    && (Option.is_some p.kept || finished p.own_work)
    && finished p.poi_work
  in
  let job =
    if ready && go () then begin
      let tc = now () in
      let j = make_job st p in
      st.chain_ms <- st.chain_ms +. (now () -. tc);
      Some j
    end
    else None
  in
  p.prep_ms <- p.prep_ms +. (now () -. t0);
  job

(* ---- Results ---- *)

(* The labels of step [k]: per label placed, its chunk and row, x, y, s and reversed;
   the candidates the page does not hold yet (measured), their texts and paths. *)
(* Sized images of the labels placed near the page's view that were not sent yet:
   single pass over the outer box, partitioning on-screen labels first and checking
   [st.shipped] before computing dimensions so each image is sized once. *)
and images_of st (j : job) own_placed poi_placed : img_item list =
  match st.img_box with
  | None -> []
  | Some (box, view) ->
      if Pair_tbl.length st.shipped > 16384 then Pair_tbl.reset st.shipped;
      let dpr = st.ms.dpr and icons = st.m.extras.icons in
      let inner = ref [] and outer = ref [] in
      let emit ~in_view item =
        if in_view then inner := item :: !inner else outer := item :: !outer
      in
      let go cands (pl : P.placed array) =
        Array.iter
          (fun (p : P.placed) ->
            let c : P.candidate = cands.(p.cand) in
            let r =
              P.reach_placed ~icon_only:p.icon_only ~icon:c.icon ~width:c.width
                ~height:c.height
              /. st.ppu
            in
            if P.in_region box ~r p.x p.y then begin
              let in_view = P.in_region view ~r p.x p.y in
              (if (not p.icon_only) && not (String.equal c.text "") then
                 let key = (c.cls, c.text) in
                 if not (Pair_tbl.mem st.shipped key) then begin
                   let w, h =
                     pixel_size st.styles dpr ~cls:c.cls ~text:c.text
                       (text_width st.ms st.styles ~cls:c.cls c.text)
                   in
                   if w <= atlas_w && h <= st.ms.ah / 4 then begin
                     Pair_tbl.replace st.shipped key ();
                     emit ~in_view
                       (key, -1, st.styles.(c.cls).halo_px *. dpr, w, h)
                   end
                 end);
              if c.icon >=. 1. then
                match Map_manifest.class_icon st.m c.cls with
                | -1 -> ()
                (* Not drawn before their drawings came (on_icons). *)
                | ic when String.equal icons.(ic).path "" -> ()
                | ic ->
                    let key = (-1 - ic, "") in
                    if not (Pair_tbl.mem st.shipped key) then begin
                      Pair_tbl.replace st.shipped key ();
                      let w, h = Text_atlas.icon_size ~dpr icons.(ic) in
                      emit ~in_view (key, ic, 0., w, h)
                    end
            end)
          pl
      in
      go (P.candidates j.chain) own_placed;
      Option.iter (fun pc -> go (P.candidates pc) poi_placed) j.poi_chain;
      List.rev_append !inner (List.rev !outer)

and key_arrays keys =
  let cls = new%js Typed_array.int32Array (List.length keys) in
  List.iteri
    (fun q (c, _) -> Typed_array.set cls q (Js.number_of_float (float c)))
    keys;
  (cls, Js.array (Array.of_list (List.map (fun (_, x) -> Js.string x) keys)))

(* Queue pre-draw images in batches of about [batch_bytes] (the first a quarter of it)
   so {!tick} draws at most one batch per slice instead of blocking the worker event
   loop and starving pings, views, or urgent on-demand draws. *)
and queue_images st (sized : img_item list) =
  let rec batches acc cur bytes limit = function
    | [] -> List.rev (if List.is_empty cur then acc else List.rev cur :: acc)
    | ((_, _, _, w, h) as x) :: rest ->
        let b = bytes + (4 * (w + 1) * h) in
        if b >= limit then
          batches (List.rev (x :: cur) :: acc) [] 0 batch_bytes rest
        else batches acc (x :: cur) b limit rest
  in
  let bs = batches [] [] 0 (batch_bytes / 4) sized in
  if not (List.is_empty bs) then st.img_queue <- st.img_queue @ bs

and draw_batch st (batch : img_item list) =
  let n = List.length batch in
  if n > 0 then begin
    let t0 = now () in
    let dpr = st.ms.dpr and icons = st.m.extras.icons in
    let reqs = new%js Typed_array.float64Array (8 * n) in
    let texts = Array.make n (Js.string "")
    and fonts = Array.make n (Js.string "") in
    let set_r o v = Typed_array.set reqs o (Js.number_of_float v) in
    List.iteri
      (fun q ((cls, text), icon, halo, w, h) ->
        if cls >= 0 then begin
          texts.(q) <- Js.string text;
          fonts.(q) <- Js.string (font_cached st.ms st.styles cls)
        end;
        let o = 8 * q in
        set_r o (float q);
        set_r (o + 1) (float icon);
        set_r (o + 2) halo;
        set_r (o + 3) (float w);
        set_r (o + 4) (float h);
        set_r (o + 5) (float (w + 1));
        set_r (o + 6) (float h);
        set_r (o + 7) (float cls))
      batch;
    let d =
      Js.Unsafe.obj
        [|
          ("reqs", inj reqs);
          ("texts", inj (Js.array texts));
          ("fonts", inj (Js.array fonts));
          ("dpr", num dpr);
          ("theme", str (Map_theme.to_string st.theme));
        |]
    in
    let canvas, ctx = Lazy.force pen in
    let msg, transfer =
      Text_atlas.draw_batch ~canvas ~ctx ~paths:st.pen_paths ~icons
        ~styles:st.styles d
    in
    let cls, txt = key_arrays (List.map (fun (k, _, _, _, _) -> k) batch) in
    let set f v = Js.Unsafe.set msg (Js.string f) v in
    set "op" (str "images");
    set "icls" (inj cls);
    set "itexts" (inj txt);
    set "dpr" (num dpr);
    set "textScale" (num st.text_scale);
    set "theme" (str (Map_theme.to_string st.theme));
    set "n" (inj n);
    let dt = now () -. t0 in
    set "ms" (num dt);
    st.img_ms <- st.img_ms +. dt;
    st.imgs <- st.imgs + n;
    ignore
      (Js.Unsafe.meth_call Js.Unsafe.global "postMessage"
         [|
           msg; inj (Js.array (Array.append transfer [| inj cls##.buffer |]));
         |]
        : Js.Unsafe.any)
  end

and send st (j : job) k own_placed poi_placed =
  let t0 = now () in
  let images = images_of st j own_placed poi_placed in
  let ecls, etexts = key_arrays (List.map (fun (k, _, _, _, _) -> k) images) in
  let n0 = Array.length own_placed and n1 = Array.length poi_placed in
  let placed = new%js Typed_array.float64Array (6 * (n0 + n1)) in
  let new_cands = ref [] and n_new = ref 0 and n_xy = ref 0 in
  let put o v = Typed_array.set placed o (Js.number_of_float v) in
  let go off (pass : pass) cands (pl : P.placed array) =
    Array.iteri
      (fun q (p : P.placed) ->
        let ci, row = pass.origin.(p.cand) in
        let o = 6 * (off + q) in
        put o (float ci);
        put (o + 1) (float row);
        put (o + 2) p.x;
        put (o + 3) p.y;
        put (o + 4) p.s;
        let flags =
          (if p.reversed then 1 else 0) lor if p.icon_only then 2 else 0
        in
        put (o + 5) (float flags);
        let ch = Int_tbl.find st.chunks ci in
        if not ch.sent.(row) then begin
          ch.sent.(row) <- true;
          let c : P.candidate = cands.(p.cand) in
          incr n_new;
          new_cands := (ci, row, c) :: !new_cands;
          n_xy := !n_xy + (2 * Array.length c.xs)
        end)
      pl
  in
  go 0 j.own (P.candidates j.chain) own_placed;
  Option.iter (fun pc -> go n0 j.pois (P.candidates pc) poi_placed) j.poi_chain;
  let fields = 16 in
  let meta_a = new%js Typed_array.float64Array (fields * !n_new) in
  let xy_a = new%js Typed_array.float64Array !n_xy in
  let texts_arr = Array.make !n_new (Js.string "") in
  let put_m o v = Typed_array.set meta_a o (Js.number_of_float v) in
  let o_xy = ref !n_xy in
  List.iteri
    (fun q (ci, row, (c : P.candidate)) ->
      let idx = !n_new - 1 - q in
      let o = fields * idx in
      let np = Array.length c.xs in
      put_m o (float ci);
      put_m (o + 1) (float row);
      put_m (o + 2) (float c.priority);
      put_m (o + 3) (float c.osm_type);
      put_m (o + 4) c.id;
      put_m (o + 5) (float c.piece);
      put_m (o + 6) (float c.cls);
      put_m (o + 7) (if c.line then 1. else 0.);
      put_m (o + 8) c.width;
      put_m (o + 9) c.height;
      put_m (o + 10) c.padding;
      put_m (o + 11) c.repeat;
      put_m (o + 12) c.max_angle;
      put_m (o + 13) c.icon;
      put_m (o + 14)
        (match widths_find st.ms (c.cls, c.text) with
        | Some w -> w
        | None -> -1.);
      put_m (o + 15) (float np);
      (* The note starts with a tab, if any (Route_sign.split). *)
      texts_arr.(idx) <- Js.string (c.text ^ c.note);
      o_xy := !o_xy - (2 * np);
      for p = 0 to np - 1 do
        Typed_array.set xy_a (!o_xy + (2 * p)) (Js.number_of_float c.xs.(p));
        Typed_array.set xy_a (!o_xy + (2 * p) + 1) (Js.number_of_float c.ys.(p))
      done)
    !new_cands;
  let texts_a = Js.array texts_arr in
  let key_a = new%js Typed_array.int32Array (List.length j.key) in
  List.iteri
    (fun q i -> Typed_array.set key_a q (Js.number_of_float (float i)))
    j.key;
  let dropped = new%js Typed_array.int32Array (List.length st.dropped) in
  List.iteri
    (fun q i -> Typed_array.set dropped q (Js.number_of_float (float i)))
    st.dropped;
  st.dropped <- [];
  (* Eligible labels and points of interest (as Label_layer.apply counts them). *)
  let z = P.step_zoom ~base:j.base k in
  let eligible (pass : pass) =
    let cands = P.ranking_cands pass.ranking in
    let n = ref 0 and m = ref 0 in
    Array.iteri
      (fun i (lo, hi) ->
        if lo <. z +. P.step && hi >. z then
          if (cands.(i) : P.candidate).icon >. 0. then incr m else incr n)
      pass.zooms;
    (!n, !m)
  in
  let e0, f0 = eligible j.own and e1, f1 = eligible j.pois in
  let count (pl : P.placed array) cands =
    let n = ref 0 and m = ref 0 in
    Array.iter
      (fun (p : P.placed) ->
        if (cands.(p.cand) : P.candidate).icon >. 0. then incr m else incr n)
      pl;
    (!n, !m)
  in
  let a0, b0 = count own_placed (P.candidates j.chain) in
  let a1, b1 =
    match j.poi_chain with
    | Some pc -> count poi_placed (P.candidates pc)
    | None -> (0, 0)
  in
  st.results <- st.results + 1;
  st.result_ms <- st.result_ms +. (now () -. t0);
  let stats =
    Js.Unsafe.obj
      (Array.map
         (fun (k, v) -> (k, num v))
         [|
           ("busyMs", st.busy_ms);
           ("readMs", st.fetch_ms);
           ("requests", float st.requests);
           ("storeReads", float st.store_reads);
           ("fetchedBytes", st.fetched_bytes);
           ("decoded", float st.decoded);
           ("candidatesMs", st.candidates_ms);
           ("orderMs", st.order_ms);
           ("chainMs", st.chain_ms);
           ("newJobs", float st.new_jobs);
           ("newJobMs", st.new_job_ms);
           ("results", float st.results);
           ("resultMs", st.result_ms);
           ("advanceMs", st.advance_ms);
           ("measured", float st.ms.measured);
           ("measureMs", st.ms.measure_ms);
           ("labelChunks", float (Int_tbl.length st.labels));
           ("labelBytes", float st.label_bytes);
           ("rankedChunks", float (Int_tbl.length st.chunks));
           ( "jobCandidates",
             float (Array.length (P.ranking_cands j.own.ranking)) );
           ( "jobPoiCandidates",
             float (Array.length (P.ranking_cands j.pois.ranking)) );
           ("jobAgeMs", now () -. j.created);
           ("stale", float st.stale);
           ("reads", float st.reads);
           ("earlyReads", float st.early);
           ("imagesMs", st.img_ms);
           ("images", float st.imgs);
         |])
  in
  mark "sending";
  Js.Unsafe.set stats (Js.string "timeline")
    (Js.Unsafe.obj
       (Array.of_list (List.map (fun (k, v) -> (k, num v)) !timeline)));
  post
    ~transfer:
      [|
        inj placed##.buffer;
        inj meta_a##.buffer;
        inj xy_a##.buffer;
        inj key_a##.buffer;
        inj dropped##.buffer;
        inj ecls##.buffer;
      |]
    [
      ("op", str "result");
      ("gen", inj st.gen);
      ("key", inj key_a);
      ("base", num j.base);
      ("bearing", num st.bearing);
      ("dpr", num st.ms.dpr);
      ("textScale", num st.text_scale);
      ("theme", str (Map_theme.to_string st.theme));
      ("k", inj k);
      ("own", inj n0);
      ("placed", inj placed);
      ("meta", inj meta_a);
      ("texts", inj texts_a);
      ("xy", inj xy_a);
      ("dropped", inj dropped);
      ( "counts",
        inj
          (Js.array
             (Array.map
                (fun v -> num (float v))
                [| a0 + a1; b0 + b1; e0 + e1; f0 + f1 |])) );
      ("stats", inj stats);
      ("ecls", inj ecls);
      ("etexts", inj etexts);
    ];
  mark "result";
  queue_images st images

and work st (j : job) ~deadline =
  let t0 = now () in
  let continue () = now () <. deadline in
  let k = P.level ~base:j.base st.zoom in
  match st.shown with
  | Some (key, k') when List.equal Int.equal key j.key && k' = k -> ()
  | _ -> (
      let r =
        match j.poi_chain with
        | None ->
            Option.map (fun b -> (b, [||])) (P.advance j.chain k ~continue)
        | Some pc -> (
            match P.advance pc k ~continue with
            | None -> None
            | Some pp ->
                Option.map
                  (fun b -> (b, pp))
                  (P.advance j.chain k ~continue:(fun () -> true)))
      in
      let dt = now () -. t0 in
      j.work_ms <- j.work_ms +. dt;
      st.advance_ms <- st.advance_ms +. dt;
      match r with
      | Some (b, pp) ->
          st.shown <- Some (j.key, k);
          send st j k b pp
      | None -> ())

and pending st =
  Option.is_some st.prep
  || (not (List.is_empty st.img_queue))
  ||
  match st.job with
  | Some j -> (
      match st.shown with
      | Some (key, k) ->
          not
            (List.equal Int.equal key j.key && k = P.level ~base:j.base st.zoom)
      | None -> true)
  | None -> false

and tick st =
  st.scheduled <- false;
  let t0 = now () in
  let deadline = t0 +. 8. in
  refill st;
  (* A new set once all its chunks are read (until then the current job goes on). *)
  if st.pages_ok && List.for_all (fun i -> Int_tbl.mem st.labels i) st.want then begin
    if not (List.is_empty st.want) then mark "allRead";
    let same (k : int list) = List.equal Int.equal k st.want in
    if Option.fold ~none:false ~some:(fun (j : job) -> same j.key) st.job then
      st.prep <- None
    else if
      not (Option.fold ~none:false ~some:(fun p -> same p.set_key) st.prep)
    then st.prep <- Some (start_prep st st.want)
  end;
  (match st.prep with
  | Some p -> (
      match prepare st p ~deadline with
      | Some j ->
          mark "job";
          st.prep <- None;
          st.job <- Some j;
          st.new_jobs <- st.new_jobs + 1;
          st.new_job_ms <- st.new_job_ms +. p.prep_ms
      | None -> ())
  | None -> ());
  (match st.job with
  | Some j when Option.is_none st.prep -> work st j ~deadline
  | _ -> ());
  (* Draw at most one queued pre-draw batch per tick so pings, view updates, and
     urgent on-demand draw requests interleave cleanly. *)
  (match st.img_queue with
  | batch :: rest when now () <. deadline || Option.is_none st.prep ->
      st.img_queue <- rest;
      draw_batch st batch;
      mark "images"
  | _ -> ());
  st.busy_ms <- st.busy_ms +. (now () -. t0);
  if pending st then schedule st

(* ---- Messages ---- *)

(* The loader's order (chunk_loader.mli, "Fetching"): the view's geometry, then its
   labels. The page sends the view's label chunks once its geometry is requested; their
   reads wait until it is loaded too, at most [hold_ms] (labelworkerhold=MS). Measured
   on fresh pages (Paris z14, z17, z19, Luxembourg z17, network and store, 2 rounds):
   without the wait, up to 86 of 86 label chunks read before the view's geometry, the
   first labels no sooner; with 500 or 5000 ms, none. *)
let hold_ms = ref 500.

let on_view st (d : Js.Unsafe.any) =
  st.gen <- st.gen + 1;
  let dpr = to_float (field d "dpr") and ah = to_int (field d "ah") in
  let theme =
    let tf = field d "theme" in
    if present tf then
      Option.value
        (Map_theme.of_string (to_string tf))
        ~default:Map_theme.General
    else st.theme
  in
  let routes =
    let r = to_int (field d "routes") in
    (r land 1 <> 0, r land 2 <> 0)
  in
  let routes_changed =
    let c, h = routes and c', h' = st.routes in
    not (Bool.equal c c' && Bool.equal h h')
  in
  st.routes <- routes;
  let text_scale = to_float (field d "textScale") in
  if dpr <>. st.ms.dpr || ah <> st.ms.ah || text_scale <>. st.text_scale then begin
    (* Every width changes: everything placed is dropped. *)
    if text_scale <>. st.text_scale then begin
      st.text_scale <- text_scale;
      Array.iteri
        (fun i s -> st.styles.(i) <- Map_labels.scale_text text_scale s)
        st.base_styles
    end;
    st.ms.dpr <- dpr;
    st.ms.ah <- ah;
    st.theme <- theme;
    st.ms.font <- "";
    st.ms.tracking <- nan;
    Array.fill st.ms.font_cache 0 (Array.length st.ms.font_cache) "";
    Pair_tbl.reset st.ms.widths;
    Pair_tbl.reset st.ms.widths_old;
    st.img_queue <- [];
    st.job <- None;
    st.prep <- None;
    st.shown <- None;
    st.last_own <- None;
    st.last_pois <- None;
    drop_chunks st (Int_tbl.create 1)
  end
  else if theme != st.theme || routes_changed then begin
    (* Announced, not drawn: to announce again. *)
    List.iter
      (List.iter (fun (key, _, _, _, _) -> Pair_tbl.remove st.shipped key))
      st.img_queue;
    (* Theme or routes changed: keep decoded label chunks & measured widths, rebuild zooms/chains. *)
    st.theme <- theme;
    st.img_queue <- [];
    st.job <- None;
    st.prep <- None;
    st.shown <- None;
    st.last_own <- None;
    st.last_pois <- None;
    drop_chunks st (Int_tbl.create 1)
  end;
  if present (field d "recs") then begin
    let recs : Typed_array.float64Array Js.t =
      Js.Unsafe.coerce (field d "recs")
    in
    let keys : Js.js_string Js.t Js.js_array Js.t =
      Js.Unsafe.coerce (field d "keys")
    in
    let stored : Typed_array.uint8Array Js.t =
      Js.Unsafe.coerce (field d "stored")
    in
    for q = 0 to keys##.length - 1 do
      let g o =
        Js.float_of_number (Typed_array.unsafe_get recs ((3 * q) + o))
      in
      Int_tbl.replace st.records
        (int_of_float (g 0))
        {
          offset = g 1;
          length = int_of_float (g 2);
          key =
            Js.to_string
              (Js.Optdef.get (Js.array_get keys q) (fun () -> Js.string ""));
          stored = Typed_array.unsafe_get stored q <> 0;
        }
    done
  end;
  if present (field d "key") then begin
    mark "view";
    let key : Typed_array.int32Array Js.t = Js.Unsafe.coerce (field d "key") in
    let want =
      List.init key##.length (fun q ->
          int_of_float (Js.float_of_number (Typed_array.unsafe_get key q)))
    in
    st.want <- want;
    (* Refresh LRU stamps on cached chunks reused by the new view. *)
    List.iter
      (fun i ->
        if Int_tbl.mem st.labels i then begin
          st.clock <- st.clock + 1;
          Int_tbl.replace st.stamps i st.clock
        end)
      want;
    (* Cancel an obsolete prep so it does not keep decoding/merging for an old
       view and blocking [work] while the new chunks are fetching. *)
    (match st.prep with
    | Some p when not (List.equal Int.equal p.set_key want) -> st.prep <- None
    | _ -> ());

    (* Requests none of whose chunks is wanted any more are aborted. *)
    let w = wanted_tbl st in
    List.iter
      (fun r ->
        if not (List.exists (fun i -> Int_tbl.mem w i) r.items) then begin
          finish_live st r;
          List.iter (fun i -> Int_tbl.remove st.loading i) r.items;
          r.abort ()
        end)
      st.live
  end;
  (let b = field d "box" in
   if present b then begin
     let b : Typed_array.float64Array Js.t = Js.Unsafe.coerce b in
     let part o =
       Array.init
         (b##.length / 2)
         (fun i -> Js.float_of_number (Typed_array.unsafe_get b (o + i)))
     in
     st.img_box <- Some (part 0, part (b##.length / 2));
     st.ppu <- to_float (field d "ppu")
   end);
  (let g = field d "atlasGen" in
   if present g && to_int g <> st.atlas_gen then begin
     st.atlas_gen <- to_int g;
     Pair_tbl.reset st.shipped;
     st.img_queue <- []
   end);
  (let e = to_int (field d "epoch") in
   if e <> st.epoch then begin
     (* The page forgot what it showed. *)
     st.epoch <- e;
     st.shown <- None
   end);
  st.pages_ok <- to_bool (field d "pagesOk");
  let map_ok = to_bool (field d "mapOk") in
  if st.map_ok && not map_ok then st.hold_until <- now () +. !hold_ms;
  st.map_ok <- map_ok;
  st.zoom <- to_float (field d "zoom");
  (let bearing = to_float (field d "bearing") in
   if bearing <>. st.bearing then begin
     (* The same labels, in the same order, placed again on the map turned. *)
     st.bearing <- bearing;
     st.job <- None;
     st.prep <- None;
     st.shown <- None
   end);
  schedule st

let state = ref None

let on_icons st (d : Js.Unsafe.any) =
  Map_manifest.set_icon_paths st.m (to_string (field d "paths"));
  Array.fill st.pen_paths 0 (Array.length st.pen_paths) None

let on_draw st (d : Js.Unsafe.any) =
  let t0 = now () in
  let canvas, ctx = Lazy.force pen in
  let icons, paths, styles =
    match st with
    | Some st -> (st.m.extras.icons, st.pen_paths, st.styles)
    | None -> ([||], [||], [||])
  in
  let msg, transfer =
    Text_atlas.draw_batch ~canvas ~ctx ~paths ~icons ~styles d
  in
  let n =
    (Js.Unsafe.coerce (Js.Unsafe.get msg (Js.string "rects"))
      : Typed_array.float64Array Js.t)##.length
    / 5
  in
  Js.Unsafe.set msg (Js.string "op") (str "drawn");
  Js.Unsafe.set msg (Js.string "n") (inj n);
  Js.Unsafe.set msg (Js.string "ms") (num (now () -. t0));
  ignore
    (Js.Unsafe.meth_call Js.Unsafe.global "postMessage"
       [| msg; inj (Js.array transfer) |]
      : Js.Unsafe.any)

(* labelworkerfail (tests): the mode and the view message it starts at. *)
let fail_mode = ref None
let fail_at = ref 1

let on_init (d : Js.Unsafe.any) =
  let t0 = now () in
  (let h = field d "hold" in
   if present h then hold_ms := to_float h);
  let f = field d "fail" in
  if present f then begin
    (match String.split_on_char ':' (to_string f) with
    | [ m; n ] ->
        fail_mode := Some m;
        fail_at := Option.value ~default:1 (int_of_string_opt n)
    | m :: _ -> fail_mode := Some m
    | [] -> ());
    if Option.equal String.equal !fail_mode (Some "init") then
      failwith "labelworkerfail=init"
  end;
  let buf : Typed_array.arrayBuffer Js.t =
    Js.Unsafe.coerce (field d "manifest")
  in
  let m =
    Map_manifest.read (Pack_source.of_array_buffer buf)
    |> Map_manifest.scale_icons (to_float (field d "iconScale"))
  in
  let port_v = field d "port" in
  let verify =
    let v = field d "verify" in
    present v && to_bool v
  in
  let ms = make_measurer (Array.length m.label_classes) in
  ms.dpr <- to_float (field d "dpr");
  ms.ah <- to_int (field d "ah");
  let ch =
    Js.Unsafe.new_obj (Js.Unsafe.get Js.Unsafe.global "MessageChannel") [||]
  in
  let p1 = field ch "port1" and p2 = field ch "port2" in
  let tick_post () =
    ignore (Js.Unsafe.meth_call p2 "postMessage" [| inj 0 |] : Js.Unsafe.any)
  in
  let st =
    {
      m;
      smooth_tier = to_int (field d "smoothTier");
      styles = m.label_classes;
      base_styles = Array.copy m.label_classes;
      text_scale = 1.;
      pen_paths = Array.make (Array.length m.extras.icons) None;
      data_url = to_string (field d "url");
      port = (if present port_v then Some (make_port port_v) else None);
      verify;
      ms;
      tick_post;
      retry_timer_at = infinity;
      records = Int_tbl.create 4096;
      labels = Int_tbl.create 1024;
      stamps = Int_tbl.create 1024;
      clock = 0;
      label_bytes = 0;
      loading = Int_tbl.create 256;
      retry = Int_tbl.create 16;
      live = [];
      chunks = Int_tbl.create 1024;
      dropped = [];
      trees = Int_tbl.create 64;
      want = [];
      pages_ok = false;
      zoom = 0.;
      bearing = 0.;
      theme = Map_theme.General;
      routes = (false, false);
      job = None;
      prep = None;
      last_own = None;
      last_pois = None;
      shown = None;
      scheduled = false;
      gen = 0;
      map_ok = true (* until the first view: its wait starts then *);
      busy_ms = 0.;
      fetch_ms = 0.;
      requests = 0;
      store_reads = 0;
      fetched_bytes = 0.;
      decoded = 0;
      candidates_ms = 0.;
      order_ms = 0.;
      chain_ms = 0.;
      new_jobs = 0;
      new_job_ms = 0.;
      results = 0;
      result_ms = 0.;
      advance_ms = 0.;
      stale = 0;
      reads = 0;
      early = 0;
      hold_until = 0.;
      hold_timer = false;
      shipped = Pair_tbl.create 1024;
      img_queue = [];
      img_box = None;
      epoch = 0;
      ppu = 1.;
      atlas_gen = -1;
      img_ms = 0.;
      imgs = 0;
    }
  in
  Js.Unsafe.set p1 (Js.string "onmessage") (Js.wrap_callback (fun _ -> tick st));
  state := Some st;
  post [ ("op", str "inited"); ("ms", num (now () -. t0)) ]

(* The scripts and code this worker loaded (for the page's service worker: offline, a
   cold start needs them). *)
let urls () =
  Js.Unsafe.fun_call
    (Js.Unsafe.pure_js_expr
       {|(function () {
           var urls = [self.location.href];
           (self.performance.getEntriesByType ? self.performance.getEntriesByType('resource') : []).forEach(function (e) {
             var u = new URL(e.name);
             if (u.origin === self.location.origin && !/\.(map|mapidx|chunks)(\?|$)/.test(u.pathname) && !/\.wasm\.map$/.test(u.pathname)) urls.push(u.href);
           });
           return urls.filter(function (u, i) { return urls.indexOf(u) === i; });
         })|})
    [||]

(* Once the font is there, when there is one. *)
let init d =
  let fail message =
    post
      [
        ("op", str "error");
        ("msg", str ("init: " ^ message));
        ("fatal", inj Js._true);
      ]
  in
  let start () = try on_init d with e -> fail (Printexc.to_string e) in
  let font = field d "font" in
  if present font then
    Map_font.load (Map_font.of_message font)
    |> Promise.map start
    |> Promise.catch (fun e -> Promise.resolve (fail (error_text e)))
    |> ignore
  else start ()

let () =
  Js.Unsafe.set Js.Unsafe.global (Js.string "onmessage")
    (Js.wrap_callback (fun (ev : Js.Unsafe.any) ->
         let d = field ev "data" in
         let op = to_string (field d "op") in
         let failing =
           match !state with Some st -> st.results >= !fail_at | None -> false
         in
         match (op, !state, !fail_mode) with
         | op, _, Some "silent" when failing && not (String.equal op "draw") ->
             ()
         | "view", Some _, Some "crash" when failing && present (field d "key")
           ->
             (* Uncaught: an error event on the page. *)
             failwith "labelworkerfail=crash"
         | "init", _, _ -> init d
         | "view", Some st, _ -> on_view st d
         | "icons", Some st, _ -> on_icons st d
         | "draw", st, _ -> on_draw st d
         | "ping", _, _ -> post [ ("op", str "pong") ]
         | _ -> ()));
  post [ ("op", str "ready"); ("at", num (now ())); ("urls", urls ()) ]
