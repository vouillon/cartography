open Js_of_ocaml
open Map_format
module P = Label_place
module Int_tbl = Hashtbl.Make (Int)

(* The new candidates of one result, as received: read when first needed. *)
type raw = {
  meta : Typed_array.float64Array Js.t;  (** [fields] floats each. *)
  texts : Js.js_string Js.t Js.js_array Js.t;
  xy : Typed_array.float64Array Js.t;
}

type entry = {
  mutable raw : raw option;
  q : int;  (** Its index in [raw]. *)
  xy_at : int;  (** Its first coordinate in [raw.xy]. *)
  mutable cand : P.candidate option;  (** Once read. *)
}

type result = {
  gen : int;
  key : int list;
  base : float;
  k : int;
  dpr : float;
  bearing : float;
  own : entry array;
  own_placed : P.placed array;
  pois : entry array;
  poi_placed : P.placed array;
  placed : int;
  pois_placed : int;
  candidates : int;
  poi_candidates : int;
}

type state = Starting | Ready | Failed of string

type pre = {
  w : Js.Unsafe.any;
  started : float;
  mutable ready_at : float;  (** When its first message came (nan: not yet). *)
  mutable urls : Js.Unsafe.any;  (** The scripts and code it loaded. *)
  mutable early_error : string option;
}

type t = {
  worker : Js.Unsafe.any;
  pre : pre;
  m : Map_manifest.t;
  store : Store.t option;
  rows : entry Int_tbl.t Int_tbl.t;
      (** The candidates the worker sent, by chunk and row. *)
  recs_sent : bool array;
  on_change : unit -> unit;
  on_width : cls:int -> string -> float -> unit;
  mutable on_drawn : Js.Unsafe.any -> unit;
  mutable on_trees : int -> float array option -> unit;
      (** Images the worker drew for the page's atlas. *)
  mutable on_offer : Js.Unsafe.any -> bool;
      (** Images it announced with a result, and drew after it; returns [true]
          if any matched a waiting slot. *)
  mutable img_box : float array;  (** The view's, grown (empty: none yet). *)
  mutable img_inner : (float * float) array;  (** The corners of the view. *)
  mutable img_view : float array;
  mutable img_sent : float array;  (** The box last sent. *)
  mutable ppu : float;
  mutable atlas_gen : int;
  mutable atlas_gen_sent : int;
  mutable timeline : (string * float) list;
      (** The first time of each step (epoch ms), for {!stats}. *)
  mutable images_ms : float;  (** The worker's, as it reports. *)
  mutable images : int;
  mutable image_bytes : float;  (** Of the images the worker sent (RGBA). *)
  mutable draw_ms : float;  (** The worker's, as it reports. *)
  mutable drawn : int;
  mutable state : state;
  mutable key : int list option;  (** Sent. *)
  mutable zoom : float;
  mutable bearing : float;
  mutable dpr : float;
  mutable ah : int;
  mutable theme : Map_theme.t;
  mutable theme_sent : Map_theme.t;
  mutable routes : int;  (** Signs shown: 1, of cycle routes; 2, of hiking. *)
  mutable routes_sent : int;
  mutable text_scale : float;
  mutable icon_paths : string option;  (** To send to the worker. *)
  mutable text_scale_sent : float;
  mutable pages_ok : bool;
  mutable map_ok : bool;
  mutable want : (int list * bool * bool * float * float * float * int) option;
      (** Asked before the worker was ready. *)
  mutable first_want : float;  (** When the page first asked (nan: not yet). *)
  mutable gen : int;  (** View messages sent (the worker counts them too). *)
  mutable reset_gen : int;
      (** The view message that last changed the ratio or the atlas height:
          results of before are dropped. *)
  mutable epoch : int;  (** Of what the page shows: {!restart}. *)
  mutable epoch_sent : int;
  mutable result : (int * (unit -> result)) option;  (** With its [gen]. *)
  mutable superseded : int;
      (** Results replaced by a newer one before a frame took them. *)
  mutable worker_stats : Js.Unsafe.any;
  mutable last_heard : float;
  mutable ping_at : float;  (** A ping unanswered since (nan: none). *)
  mutable last_check : float;
  mutable watching : bool;
  mutable waiting : bool;
  mutable images_waited : bool;
  mutable watch_ms : float;
  mutable next_look_ms : float;  (** Of the timer last set. *)
  mutable ready_ms : float;  (** From [new Worker] to its first message. *)
  mutable init_ms : float;  (** The worker reading the manifest. *)
  mutable inited_at : float;
  mutable views : int;
  mutable results : int;
  mutable stale : int;  (** Results dropped (of an older ratio or atlas). *)
  mutable handle_ms : float;  (** Main thread, receiving the results. *)
  mutable handle_max_ms : float;
  mutable read_ms : float;  (** Main thread, reading candidates. *)
  mutable read_max_ms : float;  (** In one frame ({!end_frame}). *)
  mutable read_frame_ms : float;
  mutable new_cands : int;
  mutable read_cands : int;
  mutable result_bytes : float;
}

let fields = 16

(* The worker answers a ping within its slice of 8 ms; a page asking for labels that
   heard nothing for [ping_after_ms] pings it, and gives up after [dead_ms] without an
   answer. A worker that has not read the manifest [start_ms] after the page first
   asked for labels has failed to start. *)
let ping_after_ms = 1000.
let dead_ms = 2000.

(* Between two looks at a worker waited for, doubled each time. *)
let watch_first_ms = 500.
let watch_most_ms = 8000.
let start_ms = 5000.
let now () = Js.to_float Performance.performance##now
let inj = Js.Unsafe.inject
let str s = inj (Js.string s)
let num f = inj (Js.number_of_float f)

let field (o : Js.Unsafe.any) name : Js.Unsafe.any =
  Js.Unsafe.get o (Js.string name)

let to_float (o : Js.Unsafe.any) = Js.float_of_number (Js.Unsafe.coerce o)
let to_int o = int_of_float (to_float o)
let to_string (o : Js.Unsafe.any) = Js.to_string (Js.Unsafe.coerce o)

(* An error event's message, if it has one (a script that fails to load gives an event
   without: not a string, which [to_string] cannot take, under wasm a trap rather than
   an exception). *)
let message (ev : Js.Unsafe.any) =
  let m = field ev "message" in
  if String.equal (Js.to_string (Js.typeof m)) "string" then to_string m
  else "failed to start"

let f64 (a : Typed_array.float64Array Js.t) i =
  Js.float_of_number (Typed_array.unsafe_get a i)

(* ---- Candidates, read when first needed ---- *)

let read t e =
  match e.cand with
  | Some c -> c
  | None ->
      let t0 = now () in
      let r = Option.get e.raw in
      let g f = f64 r.meta ((fields * e.q) + f) in
      let np = int_of_float (g 15) in
      let text =
        Js.to_string
          (Js.Optdef.get (Js.array_get r.texts e.q) (fun () -> Js.string ""))
      in
      let xs = Array.init np (fun p -> f64 r.xy (e.xy_at + (2 * p)))
      and ys = Array.init np (fun p -> f64 r.xy (e.xy_at + (2 * p) + 1)) in
      let cls = int_of_float (g 6) in
      let style =
        if cls >= 0 && cls < Array.length t.m.label_classes then
          Some t.m.label_classes.(cls)
        else None
      in
      let text, note =
        match style with
        | Some s when Text_atlas.is_signs s -> Route_sign.split text
        | _ -> (text, "")
      in
      let c =
        {
          P.priority = int_of_float (g 2);
          osm_type = int_of_float (g 3);
          id = g 4;
          piece = int_of_float (g 5);
          cls;
          text;
          note;
          line = g 7 >. 0.;
          width = g 8;
          height = g 9;
          padding = g 10;
          repeat = g 11;
          max_angle = g 12;
          offset = (match style with Some s -> s.offset_px | None -> 0.);
          shield =
            (match style with
            | Some s -> Option.is_some s.shield
            | None -> false);
          icon = g 13;
          corners = [||];
          xs;
          ys;
        }
      in
      if g 14 >=. 0. then t.on_width ~cls text (g 14);
      e.cand <- Some c;
      (* Release the shared batch buffers once materialized so surviving chunks
         do not keep dropped sibling chunks' TypedArrays alive. *)
      e.raw <- None;
      t.read_cands <- t.read_cands + 1;
      let dt = now () -. t0 in
      t.read_ms <- t.read_ms +. dt;
      t.read_frame_ms <- t.read_frame_ms +. dt;
      c

(* As Label_layer.reach, without reading the candidate. *)
let reach ?(icon_only = false) e =
  match e.cand with
  | Some (c : P.candidate) ->
      P.reach_placed ~icon_only ~icon:c.icon ~width:c.width ~height:c.height
  | None ->
      let r = Option.get e.raw in
      let g f = f64 r.meta ((fields * e.q) + f) in
      P.reach_placed ~icon_only ~icon:(g 13) ~width:(g 8) ~height:(g 9)

let frame_read_ms t = t.read_frame_ms
let set_on_drawn t f = t.on_drawn <- f
let set_on_trees t f = t.on_trees <- f
let set_on_offer t f = t.on_offer <- f

let mark t name =
  if not (List.exists (fun (k, _) -> String.equal k name) t.timeline) then
    t.timeline <-
      ( name,
        Js.float_of_number (Js.Unsafe.get Performance.performance "timeOrigin")
        +. now () )
      :: t.timeline

let restart t = t.epoch <- t.epoch + 1

let set_images t ~(box : Camera.region) ~(inner : Camera.region) ~ppu ~atlas_gen
    =
  t.img_box <- box.planes;
  t.img_inner <- inner.corners;
  t.img_view <- inner.planes;
  t.ppu <- ppu;
  t.atlas_gen <- atlas_gen

let set_theme t theme = t.theme <- theme

let set_routes t (cycling, hiking) =
  t.routes <- ((if cycling then 1 else 0) lor if hiking then 2 else 0)

let set_text_scale t k = t.text_scale <- k
let set_icon_paths t text = t.icon_paths <- Some text

(* Images of texts of another size, or of signs of another theme, are not the page's. *)
let offer t d =
  to_float (field d "textScale") =. t.text_scale
  && String.equal (to_string (field d "theme")) (Map_theme.to_string t.theme)
  && t.on_offer d

(* The view left the box last sent, or the atlas was emptied: sent again. *)
let images_moved t =
  t.atlas_gen <> t.atlas_gen_sent
  || Array.length t.img_inner > 0
     && (Array.length t.img_sent = 0
        || Array.exists
             (fun (x, y) -> not (P.in_region t.img_sent ~r:0. x y))
             t.img_inner)

let end_frame t =
  t.read_max_ms <- Float.max t.read_max_ms t.read_frame_ms;
  t.read_frame_ms <- 0.

(* ---- Messages ---- *)

let post ?(transfer = [||]) t fields =
  match t.state with
  | Failed _ -> ()
  | _ ->
      ignore
        (Js.Unsafe.meth_call t.worker "postMessage"
           [|
             inj (Js.Unsafe.obj (Array.of_list fields)); inj (Js.array transfer);
           |]
          : Js.Unsafe.any)

(* Images to draw for the page's atlas ({!Text_atlas.send}). *)
let draw t (msg : Js.Unsafe.any) transfer =
  Js.Unsafe.set msg (Js.string "op") (str "draw");
  match t.state with
  | Failed _ -> ()
  | _ ->
      ignore
        (Js.Unsafe.meth_call t.worker "postMessage"
           [| msg; inj (Js.array transfer) |]
          : Js.Unsafe.any)

let give_up t msg =
  match t.state with
  | Failed _ -> ()
  | _ ->
      t.state <- Failed msg;
      (try
         ignore (Js.Unsafe.meth_call t.worker "terminate" [||] : Js.Unsafe.any)
       with _ -> ());
      Gl.report ("label worker: " ^ msg ^ "; labels placed on the page");
      t.on_change ()

let failed t = match t.state with Failed m -> Some m | _ -> None

let view t ~key ~pages_ok ~map_ok ~zoom ~bearing ~dpr ~ah =
  if Float.is_nan t.first_want then t.first_want <- now ();
  match t.state with
  | Failed _ -> ()
  | Starting -> t.want <- Some (key, pages_ok, map_ok, zoom, bearing, dpr, ah)
  | Ready ->
      Option.iter
        (fun text ->
          t.icon_paths <- None;
          post t [ ("op", str "icons"); ("paths", str text) ])
        t.icon_paths;
      let key_changed =
        match t.key with
        | Some k -> not (List.equal Int.equal k key)
        | None -> true
      in
      if
        key_changed || zoom <>. t.zoom || bearing <>. t.bearing
        || (not (Bool.equal pages_ok t.pages_ok))
        || (not (Bool.equal map_ok t.map_ok))
        || dpr <>. t.dpr || ah <> t.ah || t.theme != t.theme_sent
        || t.routes <> t.routes_sent
        || t.text_scale <>. t.text_scale_sent
        || t.epoch <> t.epoch_sent || images_moved t
      then begin
        let box =
          if Array.length t.img_box > 0 then begin
            let both = Array.append t.img_box t.img_view in
            let b = new%js Typed_array.float64Array (Array.length both) in
            Array.iteri
              (fun i v -> Typed_array.set b i (Js.number_of_float v))
              both;
            t.img_sent <- t.img_box;
            inj b
          end
          else inj Js.null
        in
        t.atlas_gen_sent <- t.atlas_gen;
        let fields =
          [
            ("op", str "view");
            ("box", box);
            ("ppu", num t.ppu);
            ("atlasGen", inj t.atlas_gen);
            ("pagesOk", inj (Js.bool pages_ok));
            ("mapOk", inj (Js.bool map_ok));
            ("zoom", num zoom);
            ("bearing", num bearing);
            ("dpr", num dpr);
            ("ah", inj ah);
            ("theme", str (Map_theme.to_string t.theme));
            ("routes", inj t.routes);
            ("epoch", inj t.epoch);
            ("textScale", num t.text_scale);
          ]
        in
        let fields, transfer =
          if not key_changed then (fields, [||])
          else begin
            mark t "view";
            let fresh = List.filter (fun i -> not t.recs_sent.(i)) key in
            let n = List.length fresh in
            let recs = new%js Typed_array.float64Array (3 * n)
            and stored = new%js Typed_array.uint8Array n in
            let keys =
              List.mapi
                (fun q i ->
                  t.recs_sent.(i) <- true;
                  let c = t.m.chunks.(i) in
                  let set o v =
                    Typed_array.set recs ((3 * q) + o) (Js.number_of_float v)
                  in
                  set 0 (float i);
                  set 1 c.offset;
                  set 2 (float c.length);
                  let k = Store.map_key t.m.content_hash c.hash in
                  Typed_array.set stored q
                    (match t.store with
                    | Some s when Store.has s k -> 1
                    | _ -> 0);
                  Js.string k)
                fresh
            in
            let key_a = new%js Typed_array.int32Array (List.length key) in
            List.iteri
              (fun q i ->
                Typed_array.set key_a q (Js.number_of_float (float i)))
              key;
            ( fields
              @ [
                  ("key", inj key_a);
                  ("recs", inj recs);
                  ("keys", inj (Js.array (Array.of_list keys)));
                  ("stored", inj stored);
                ],
              [| inj key_a##.buffer; inj recs##.buffer; inj stored##.buffer |]
            )
          end
        in
        if
          dpr <>. t.dpr || ah <> t.ah || t.theme != t.theme_sent
          || t.routes <> t.routes_sent
          || t.text_scale <>. t.text_scale_sent
          || t.epoch <> t.epoch_sent
        then t.reset_gen <- t.gen + 1;
        t.key <- Some key;
        t.zoom <- zoom;
        t.bearing <- bearing;
        t.pages_ok <- pages_ok;
        t.map_ok <- map_ok;
        t.dpr <- dpr;
        t.ah <- ah;
        t.theme_sent <- t.theme;
        t.routes_sent <- t.routes;
        t.epoch_sent <- t.epoch;
        t.text_scale_sent <- t.text_scale;
        t.views <- t.views + 1;
        t.gen <- t.gen + 1;
        post ~transfer t fields
      end

(* A result: the candidates it brings registered (not read: {!read}), the labels
   placed looked up. No text nor array made here: a few lookups per label. *)
let on_result t d =
  let t0 = now () in
  let dropped : Typed_array.int32Array Js.t =
    Js.Unsafe.coerce (field d "dropped")
  in
  for q = 0 to dropped##.length - 1 do
    Int_tbl.remove t.rows
      (int_of_float (Js.float_of_number (Typed_array.unsafe_get dropped q)))
  done;
  let raw =
    {
      meta = Js.Unsafe.coerce (field d "meta");
      texts = Js.Unsafe.coerce (field d "texts");
      xy = Js.Unsafe.coerce (field d "xy");
    }
  in
  let n_new = raw.meta##.length / fields in
  let o_xy = ref 0 in
  let tbl = ref None and tbl_ci = ref (-1) in
  for q = 0 to n_new - 1 do
    let ci = int_of_float (f64 raw.meta (fields * q))
    and row = int_of_float (f64 raw.meta ((fields * q) + 1)) in
    let np = int_of_float (f64 raw.meta ((fields * q) + 15)) in
    let e = { raw = Some raw; q; xy_at = !o_xy; cand = None } in
    o_xy := !o_xy + (2 * np);
    let tb =
      match !tbl with
      | Some tb when !tbl_ci = ci -> tb
      | _ ->
          let tb =
            match Int_tbl.find_opt t.rows ci with
            | Some tb -> tb
            | None ->
                let tb = Int_tbl.create 64 in
                Int_tbl.replace t.rows ci tb;
                tb
          in
          tbl := Some tb;
          tbl_ci := ci;
          tb
    in
    Int_tbl.replace tb row e
  done;
  let gen = to_int (field d "gen") in
  (* The result is made (its labels looked up) when taken: one that a newer one
     replaces before the next frame costs only its candidates' registration. *)
  let make_result () =
    let placed : Typed_array.float64Array Js.t =
      Js.Unsafe.coerce (field d "placed")
    in
    let n = placed##.length / 6 and n0 = to_int (field d "own") in
    let make first count =
      let entries =
        Array.init count (fun q ->
            let o = 6 * (first + q) in
            let ci = int_of_float (f64 placed o)
            and row = int_of_float (f64 placed (o + 1)) in
            Int_tbl.find (Int_tbl.find t.rows ci) row)
      in
      let pl =
        Array.init count (fun q ->
            let o = 6 * (first + q) in
            let flags = int_of_float (f64 placed (o + 5)) in
            {
              P.cand = q;
              x = f64 placed (o + 2);
              y = f64 placed (o + 3);
              s = f64 placed (o + 4);
              reversed = flags land 1 <> 0;
              icon_only = flags land 2 <> 0;
              boxes = [];
            })
      in
      (entries, pl)
    in
    let own, own_placed = make 0 n0 in
    let pois, poi_placed = make n0 (n - n0) in
    let key : Typed_array.int32Array Js.t = Js.Unsafe.coerce (field d "key") in
    let counts : Js.number_t Js.js_array Js.t =
      Js.Unsafe.coerce (field d "counts")
    in
    let count i =
      int_of_float
        (Js.float_of_number
           (Js.Optdef.get (Js.array_get counts i) (fun () ->
                Js.number_of_float 0.)))
    in
    {
      gen;
      key =
        List.init key##.length (fun q ->
            int_of_float (Js.float_of_number (Typed_array.unsafe_get key q)));
      base = to_float (field d "base");
      k = to_int (field d "k");
      dpr = to_float (field d "dpr");
      bearing = to_float (field d "bearing");
      own;
      own_placed;
      pois;
      poi_placed;
      placed = count 0;
      pois_placed = count 1;
      candidates = count 2;
      poi_candidates = count 3;
    }
  in
  (* Of before the last change of ratio or atlas height: its widths are not the
     page's (its candidates are registered all the same: the worker counts them as
     sent until it drops their chunks). *)
  if gen < t.reset_gen then t.stale <- t.stale + 1
  else begin
    if Option.is_some t.result then t.superseded <- t.superseded + 1;
    t.result <- Some (gen, make_result)
  end;
  let placed : Typed_array.float64Array Js.t =
    Js.Unsafe.coerce (field d "placed")
  in
  t.worker_stats <- field d "stats";
  mark t "result";
  ignore (offer t d : bool);
  t.results <- t.results + 1;
  t.new_cands <- t.new_cands + n_new;
  t.result_bytes <-
    t.result_bytes
    +. float (placed##.byteLength + raw.meta##.byteLength + raw.xy##.byteLength);
  let dt = now () -. t0 in
  t.handle_ms <- t.handle_ms +. dt;
  t.handle_max_ms <- Float.max t.handle_max_ms dt;
  t.on_change ()

(* ---- The worker ---- *)

let script ~js ~fail =
  match fail with
  | Some "start" -> "label_worker.missing.js"
  | _ -> if js then "label_worker.bc.js" else "label_worker.bc.wasm.js"

let discard_pre p =
  try ignore (Js.Unsafe.meth_call p.w "terminate" [||] : Js.Unsafe.any)
  with _ -> ()

let prestart ~js ~fail =
  let want = script ~js ~fail in
  let g = Js.Unsafe.global in
  let k = Js.string "__preLabel" in
  let pre = Js.Unsafe.get g k in
  let adopted =
    if Js.Unsafe.equals pre Js.null || Js.Unsafe.equals pre Js.undefined then
      None
    else begin
      Js.Unsafe.delete g k;
      let w = field pre "worker" in
      let s = to_string (field pre "script") in
      if not (String.equal s want) then begin
        (try ignore (Js.Unsafe.meth_call w "terminate" [||] : Js.Unsafe.any)
         with _ -> ());
        None
      end
      else
        let ready_v = field pre "readyAt" in
        let ready_at =
          if
            Js.Unsafe.equals ready_v Js.null
            || Js.Unsafe.equals ready_v Js.undefined
          then nan
          else Js.float_of_number (Js.Unsafe.coerce ready_v)
        in
        let err_v = field pre "error" in
        let early_error =
          if
            Js.Unsafe.equals err_v Js.null
            || Js.Unsafe.equals err_v Js.undefined
          then None
          else Some (to_string err_v)
        in
        let p =
          {
            w;
            started =
              Js.float_of_number (Js.Unsafe.coerce (field pre "started"));
            ready_at;
            urls = field pre "urls";
            early_error;
          }
        in
        if Float.is_nan p.ready_at && Option.is_none p.early_error then begin
          Js.Unsafe.set w (Js.string "onmessage")
            (Js.wrap_callback (fun (ev : Js.Unsafe.any) ->
                 let d = field ev "data" in
                 if String.equal (to_string (field d "op")) "ready" then begin
                   p.ready_at <- now ();
                   p.urls <- field d "urls"
                 end));
          Js.Unsafe.set w (Js.string "onerror")
            (Js.wrap_callback (fun (ev : Js.Unsafe.any) ->
                 p.early_error <- Some (message ev)))
        end;
        Some p
    end
  in
  match adopted with
  | Some _ as hit -> hit
  | None -> (
      match Js.Unsafe.new_obj g##._Worker [| str want |] with
      | exception _ -> None
      | w ->
          let p =
            {
              w;
              started = now ();
              ready_at = nan;
              urls = inj (Js.array [||]);
              early_error = None;
            }
          in
          (* Until {!create}: its first message (and an error) noted. *)
          Js.Unsafe.set w (Js.string "onmessage")
            (Js.wrap_callback (fun (ev : Js.Unsafe.any) ->
                 let d = field ev "data" in
                 if String.equal (to_string (field d "op")) "ready" then begin
                   p.ready_at <- now ();
                   p.urls <- field d "urls"
                 end));
          Js.Unsafe.set w (Js.string "onerror")
            (Js.wrap_callback (fun (ev : Js.Unsafe.any) ->
                 p.early_error <- Some (message ev)));
          Some p)

let create ?pre ?hold ?(smooth_tier = -1) ~manifest (m : Map_manifest.t)
    ~data_url ?store ~js ~fail ~on_change ~on_width ~on_urls () =
  let pre = match pre with Some p -> Some p | None -> prestart ~js ~fail in
  let t =
    {
      worker = (match pre with Some p -> p.w | None -> inj Js.null);
      pre =
        (match pre with
        | Some p -> p
        | None ->
            {
              w = inj Js.null;
              started = now ();
              ready_at = nan;
              urls = inj Js.null;
              early_error = None;
            });
      m;
      store;
      rows = Int_tbl.create 1024;
      recs_sent = Array.make (Array.length m.chunks) false;
      on_change;
      on_width;
      on_drawn = (fun _ -> ());
      on_trees = (fun _ _ -> ());
      on_offer = (fun _ -> false);
      img_box = [||];
      img_inner = [||];
      img_view = [||];
      img_sent = [||];
      ppu = 1.;
      atlas_gen = 0;
      atlas_gen_sent = -1;
      images_ms = 0.;
      images = 0;
      image_bytes = 0.;
      timeline = [];
      draw_ms = 0.;
      drawn = 0;
      state = Starting;
      key = None;
      zoom = nan;
      bearing = nan;
      dpr = nan;
      ah = 0;
      theme = Map_theme.General;
      theme_sent = Map_theme.General;
      routes = 0;
      routes_sent = 0;
      text_scale = 1.;
      icon_paths = None;
      text_scale_sent = 1.;
      pages_ok = false;
      map_ok = false;
      want = None;
      first_want = nan;
      gen = 0;
      reset_gen = 0;
      epoch = 0;
      epoch_sent = 0;
      result = None;
      superseded = 0;
      worker_stats = inj Js.null;
      last_heard = now ();
      ping_at = nan;
      last_check = nan;
      watching = false;
      waiting = false;
      images_waited = false;
      watch_ms = watch_first_ms;
      next_look_ms = watch_first_ms;
      ready_ms = nan;
      init_ms = nan;
      inited_at = nan;
      views = 0;
      results = 0;
      stale = 0;
      handle_ms = 0.;
      handle_max_ms = 0.;
      read_ms = 0.;
      read_max_ms = 0.;
      read_frame_ms = 0.;
      new_cands = 0;
      read_cands = 0;
      result_bytes = 0.;
    }
  in
  let absolute u =
    to_string
      (field
         (Js.Unsafe.new_obj Js.Unsafe.global##._URL
            [| str u; Js.Unsafe.get Dom_html.document "baseURI" |])
         "href")
  in
  let init () =
    t.ready_ms <- t.pre.ready_at -. t.pre.started;
    on_urls t.pre.urls;
    let copy : Typed_array.arrayBuffer Js.t =
      Js.Unsafe.meth_call manifest "slice" [| inj 0 |]
    in
    let port = Option.bind store Store.port in
    let verify = Option.fold ~none:false ~some:Store.verify store in
    post t
      ~transfer:
        (Array.append
           [| inj copy |]
           (match port with Some p -> [| p |] | None -> [||]))
      [
        ("op", str "init");
        ("manifest", inj copy);
        ("url", str (absolute data_url));
        ("dpr", num 1.);
        ("ah", inj 1024);
        ("smoothTier", inj smooth_tier);
        ("port", match port with Some p -> p | None -> inj Js.null);
        ("verify", inj (Js.bool verify));
        ("fail", match fail with Some f -> str f | None -> inj Js.null);
        ("hold", match hold with Some h -> num h | None -> inj Js.null);
      ]
  in
  (match pre with
  | None -> give_up t "no Worker"
  | Some p -> (
      match p.early_error with
      | Some msg -> give_up t msg
      | None ->
          Js.Unsafe.set t.worker (Js.string "onmessage")
            (Js.wrap_callback (fun (ev : Js.Unsafe.any) ->
                 t.last_heard <- now ();
                 let d = field ev "data" in
                 match (to_string (field d "op"), t.state) with
                 | _, Failed _ -> ()
                 | "ready", _ ->
                     mark t "ready";
                     p.ready_at <- now ();
                     p.urls <- field d "urls";
                     init ()
                 | "inited", _ ->
                     mark t "inited";
                     t.init_ms <- to_float (field d "ms");
                     t.inited_at <- now ();
                     t.state <- Ready;
                     Option.iter
                       (fun (key, pages_ok, map_ok, zoom, bearing, dpr, ah) ->
                         t.want <- None;
                         view t ~key ~pages_ok ~map_ok ~zoom ~bearing ~dpr ~ah)
                       t.want;
                     t.on_change ()
                 | "result", _ -> (
                     (* A result the page cannot read (a candidate it never got): the
                        worker given up rather than the page failing. *)
                     try on_result t d
                     with e -> give_up t ("result: " ^ Printexc.to_string e))
                 | "pong", _ -> t.ping_at <- nan
                 | "images", _ ->
                     mark t "images";
                     t.images_ms <- t.images_ms +. to_float (field d "ms");
                     t.images <- t.images + to_int (field d "n");
                     t.image_bytes <-
                       t.image_bytes
                       +. to_float
                            (Js.Unsafe.get (field d "strip")
                               (Js.string "byteLength"));
                     if offer t d then t.on_change ()
                 | "trees", _ ->
                     let xy = field d "xy" in
                     t.on_trees
                       (to_int (field d "chunk"))
                       (if Js.Unsafe.equals xy Js.null then None
                        else
                          let xy : Typed_array.float64Array Js.t =
                            Js.Unsafe.coerce xy
                          in
                          Some
                            (Array.init xy##.length (fun k ->
                                 Js.float_of_number
                                   (Typed_array.unsafe_get xy k))));
                     t.on_change ()
                 | "drawn", _ ->
                     mark t "drawn";
                     t.draw_ms <- t.draw_ms +. to_float (field d "ms");
                     t.drawn <- t.drawn + to_int (field d "n");
                     t.on_drawn d;
                     t.on_change ()
                 | "error", _ ->
                     let msg = to_string (field d "msg") in
                     if Js.Unsafe.equals (field d "fatal") (inj Js._true) then
                       give_up t msg
                     else Gl.report ("label worker: " ^ msg)
                 | _ -> ()));
          Js.Unsafe.set t.worker (Js.string "onerror")
            (Js.wrap_callback (fun (ev : Js.Unsafe.any) ->
                 give_up t (message ev)));
          Js.Unsafe.set t.worker
            (Js.string "onmessageerror")
            (Js.wrap_callback (fun _ -> give_up t "message error"));
          (* Ready before {!create}: started at once. *)
          if not (Float.is_nan p.ready_at) then init ()));
  t

(* While the page waits for labels: a worker silent too long is pinged, one that does
   not answer (or never started) given up. A gap between two checks (the page hidden, the
   machine asleep) starts the wait again. By a timer, without a frame, less and less often
   while the worker answers: the labels of a place not stored are waited for as long as
   there is no network. Only images waited for need a frame ({!Text_atlas.send} asks again
   for those that did not come). *)

let rec schedule_watch t =
  if not t.watching then begin
    t.watching <- true;
    t.next_look_ms <-
      (if
         t.images_waited
         || (not (Float.is_nan t.ping_at))
         || match t.state with Starting -> true | _ -> false
       then watch_first_ms
       else t.watch_ms);
    ignore
      (Dom_html.window##setTimeout
         (Js.wrap_callback (fun () ->
              t.watching <- false;
              match t.state with
              | Failed _ -> ()
              | Starting | Ready ->
                  t.watch_ms <- Float.min watch_most_ms (2. *. t.watch_ms);
                  look t;
                  if t.images_waited then t.on_change ()))
         (Js.float t.next_look_ms))
  end

and look t =
  let waiting = t.waiting || t.images_waited in
  let time = now () in
  let gap =
    Float.is_nan t.last_check
    || time -. t.last_check
       >. Float.max ping_after_ms (t.next_look_ms +. watch_first_ms)
  in
  t.last_check <- time;
  match t.state with
  | Failed _ -> ()
  | Starting ->
      if gap && not (Float.is_nan t.first_want) then t.first_want <- time;
      if
        (not (Float.is_nan t.first_want))
        && time -. Float.max t.first_want t.pre.started >. start_ms
      then
        give_up t
          (Printf.sprintf "not started after %.0f s" (start_ms /. 1000.))
      else if waiting then schedule_watch t
  | Ready ->
      if gap && not (Float.is_nan t.ping_at) then t.ping_at <- time;
      if not (Float.is_nan t.ping_at) then
        begin if time -. t.ping_at >. dead_ms then
          give_up t
            (Printf.sprintf "no answer for %.0f s"
               ((time -. t.last_heard) /. 1000.))
        else schedule_watch t
        end
      else if waiting then begin
        if time -. t.last_heard >. ping_after_ms then begin
          t.ping_at <- time;
          post t [ ("op", str "ping") ]
        end;
        schedule_watch t
      end

let check t ~waiting ~images =
  if not (t.waiting || t.images_waited) then t.watch_ms <- watch_first_ms;
  t.waiting <- waiting;
  t.images_waited <- images;
  look t

let take t =
  let r = t.result in
  t.result <- None;
  (* A label it names gone (its chunk dropped by a later result that was itself
     stale): no frame of it. *)
  try
    match r with
    (* Arrived before the change this frame's view message told of. *)
    | Some (gen, _) when gen < t.reset_gen ->
        t.stale <- t.stale + 1;
        None
    | Some (_, f) -> Some (f ())
    | None -> None
  with Not_found ->
    t.stale <- t.stale + 1;
    None

(* For a test: the worker stopped as if it had died (no error event). *)
let kill t =
  try ignore (Js.Unsafe.meth_call t.worker "terminate" [||] : Js.Unsafe.any)
  with _ -> ()

let clear_rows t = Int_tbl.reset t.rows

let reset_max t =
  t.handle_max_ms <- 0.;
  t.read_max_ms <- 0.

let stats t =
  Js.Unsafe.obj
    [|
      ("ageMs", num (now () -. t.pre.started));
      ("readyMs", num t.ready_ms);
      ("initMs", num t.init_ms);
      ("initedAt", num t.inited_at);
      ( "state",
        str
          (match t.state with
          | Starting -> "starting"
          | Ready -> "ready"
          | Failed _ -> "failed") );
      ("failure", match t.state with Failed m -> str m | _ -> inj Js.null);
      ("views", inj t.views);
      ("results", inj t.results);
      ("stale", inj t.stale);
      ("superseded", inj t.superseded);
      ("drawMs", num t.draw_ms);
      ("drawn", inj t.drawn);
      ("imagesMs", num t.images_ms);
      ( "timeline",
        inj
          (Js.Unsafe.obj
             (Array.of_list (List.map (fun (k, v) -> (k, num v)) t.timeline)))
      );
      ("images", inj t.images);
      ("imageBytes", num t.image_bytes);
      ("handleMs", num t.handle_ms);
      ("handleMaxMs", num t.handle_max_ms);
      ("readMs", num t.read_ms);
      ("readMaxMs", num t.read_max_ms);
      ("newCandidates", inj t.new_cands);
      ("readCandidates", inj t.read_cands);
      ("resultBytes", num t.result_bytes);
      ("heldChunks", inj (Int_tbl.length t.rows));
      ("worker", t.worker_stats);
    |]
