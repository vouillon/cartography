open Js_of_ocaml
open Map_format
module P = Label_place
module Int_tbl = Hashtbl.Make (Int)

type result = {
  key : int list;
  base : float;
  k : int;
  dpr : float;
  own_cands : P.candidate array;
  own_placed : P.placed array;
  poi_cands : P.candidate array;
  poi_placed : P.placed array;
  placed : int;
  pois : int;
  candidates : int;
  poi_candidates : int;
}

type t = {
  worker : Js.Unsafe.any;
  m : Map_manifest.t;
  store : Store.t option;
  rows : P.candidate Int_tbl.t Int_tbl.t;
      (** The candidates the worker sent, by chunk and row. *)
  recs_sent : bool array;
  on_change : unit -> unit;
  on_width : cls:int -> string -> float -> unit;
  mutable inited : bool;
  mutable key : int list option;  (** Sent. *)
  mutable zoom : float;
  mutable dpr : float;
  mutable ah : int;
  mutable pages_ok : bool;
  mutable want : (int list * bool * float * float * int) option;
      (** Asked before the worker was ready. *)
  mutable result : result option;
  mutable worker_stats : Js.Unsafe.any;
  created : float;
  mutable ready_ms : float;  (** From [new Worker] to its first message. *)
  mutable init_ms : float;  (** The worker reading the manifest. *)
  mutable views : int;
  mutable results : int;
  mutable handle_ms : float;  (** Main thread, handling the results. *)
  mutable handle_max_ms : float;
  mutable new_cands : int;
  mutable result_bytes : float;
}

let now () = Js.to_float Performance.performance##now
let inj = Js.Unsafe.inject
let str s = inj (Js.string s)
let num f = inj (Js.number_of_float f)

let field (o : Js.Unsafe.any) name : Js.Unsafe.any =
  Js.Unsafe.get o (Js.string name)

let to_float (o : Js.Unsafe.any) = Js.float_of_number (Js.Unsafe.coerce o)
let to_int o = int_of_float (to_float o)
let to_string (o : Js.Unsafe.any) = Js.to_string (Js.Unsafe.coerce o)

let post ?(transfer = [||]) t fields =
  ignore
    (Js.Unsafe.meth_call t.worker "postMessage"
       [| inj (Js.Unsafe.obj (Array.of_list fields)); inj (Js.array transfer) |]
      : Js.Unsafe.any)

let f64 (a : Typed_array.float64Array Js.t) i =
  Js.float_of_number (Typed_array.unsafe_get a i)

let view t ~key ~pages_ok ~zoom ~dpr ~ah =
  if not t.inited then t.want <- Some (key, pages_ok, zoom, dpr, ah)
  else begin
    let key_changed =
      match t.key with
      | Some k -> not (List.equal Int.equal k key)
      | None -> true
    in
    if
      key_changed || zoom <>. t.zoom
      || (not (Bool.equal pages_ok t.pages_ok))
      || dpr <>. t.dpr || ah <> t.ah
    then begin
      let fields =
        [
          ("op", str "view");
          ("pagesOk", inj (Js.bool pages_ok));
          ("zoom", num zoom);
          ("dpr", num dpr);
          ("ah", inj ah);
        ]
      in
      let fields, transfer =
        if not key_changed then (fields, [||])
        else begin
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
                  (match t.store with Some s when Store.has s k -> 1 | _ -> 0);
                Js.string k)
              fresh
          in
          let key_a = new%js Typed_array.int32Array (List.length key) in
          List.iteri
            (fun q i -> Typed_array.set key_a q (Js.number_of_float (float i)))
            key;
          ( fields
            @ [
                ("key", inj key_a);
                ("recs", inj recs);
                ("keys", inj (Js.array (Array.of_list keys)));
                ("stored", inj stored);
              ],
            [| inj key_a##.buffer; inj recs##.buffer; inj stored##.buffer |] )
        end
      in
      t.key <- Some key;
      t.zoom <- zoom;
      t.pages_ok <- pages_ok;
      t.dpr <- dpr;
      t.ah <- ah;
      t.views <- t.views + 1;
      post ~transfer t fields
    end
  end

let on_result t d =
  let t0 = now () in
  let dropped : Typed_array.int32Array Js.t =
    Js.Unsafe.coerce (field d "dropped")
  in
  for q = 0 to dropped##.length - 1 do
    Int_tbl.remove t.rows
      (int_of_float (Js.float_of_number (Typed_array.unsafe_get dropped q)))
  done;
  let meta : Typed_array.float64Array Js.t =
    Js.Unsafe.coerce (field d "meta")
  in
  let texts : Js.js_string Js.t Js.js_array Js.t =
    Js.Unsafe.coerce (field d "texts")
  in
  let xy : Typed_array.float64Array Js.t = Js.Unsafe.coerce (field d "xy") in
  let fields = 16 in
  let n_new = meta##.length / fields in
  let o_xy = ref 0 in
  for q = 0 to n_new - 1 do
    let g f = f64 meta ((fields * q) + f) in
    let ci = int_of_float (g 0) and row = int_of_float (g 1) in
    let np = int_of_float (g 15) in
    let text =
      Js.to_string
        (Js.Optdef.get (Js.array_get texts q) (fun () -> Js.string ""))
    in
    let xs = Array.init np (fun p -> f64 xy (!o_xy + (2 * p)))
    and ys = Array.init np (fun p -> f64 xy (!o_xy + (2 * p) + 1)) in
    o_xy := !o_xy + (2 * np);
    let cls = int_of_float (g 6) in
    let c =
      {
        P.priority = int_of_float (g 2);
        osm_type = int_of_float (g 3);
        id = g 4;
        piece = int_of_float (g 5);
        cls;
        text;
        line = g 7 >. 0.;
        width = g 8;
        height = g 9;
        padding = g 10;
        repeat = g 11;
        max_angle = g 12;
        icon = g 13;
        xs;
        ys;
      }
    in
    if g 14 >=. 0. then t.on_width ~cls text (g 14);
    let tbl =
      match Int_tbl.find_opt t.rows ci with
      | Some tbl -> tbl
      | None ->
          let tbl = Int_tbl.create 64 in
          Int_tbl.replace t.rows ci tbl;
          tbl
    in
    Int_tbl.replace tbl row c
  done;
  let placed : Typed_array.float64Array Js.t =
    Js.Unsafe.coerce (field d "placed")
  in
  let n = placed##.length / 6 and n0 = to_int (field d "own") in
  let make first count =
    let cands =
      Array.init count (fun q ->
          let o = 6 * (first + q) in
          let ci = int_of_float (f64 placed o)
          and row = int_of_float (f64 placed (o + 1)) in
          Int_tbl.find (Int_tbl.find t.rows ci) row)
    in
    let pl =
      Array.init count (fun q ->
          let o = 6 * (first + q) in
          {
            P.cand = q;
            x = f64 placed (o + 2);
            y = f64 placed (o + 3);
            s = f64 placed (o + 4);
            reversed = f64 placed (o + 5) >. 0.;
            boxes = [];
          })
    in
    (cands, pl)
  in
  let own_cands, own_placed = make 0 n0 in
  let poi_cands, poi_placed = make n0 (n - n0) in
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
  t.result <-
    Some
      {
        key =
          List.init key##.length (fun q ->
              int_of_float (Js.float_of_number (Typed_array.unsafe_get key q)));
        base = to_float (field d "base");
        k = to_int (field d "k");
        dpr = to_float (field d "dpr");
        own_cands;
        own_placed;
        poi_cands;
        poi_placed;
        placed = count 0;
        pois = count 1;
        candidates = count 2;
        poi_candidates = count 3;
      };
  t.worker_stats <- field d "stats";
  t.results <- t.results + 1;
  t.new_cands <- t.new_cands + n_new;
  t.result_bytes <-
    t.result_bytes
    +. float (placed##.byteLength + meta##.byteLength + xy##.byteLength);
  let dt = now () -. t0 in
  t.handle_ms <- t.handle_ms +. dt;
  t.handle_max_ms <- Float.max t.handle_max_ms dt;
  t.on_change ()

let create ~manifest (m : Map_manifest.t) ~data_url ?store ~js ~on_change
    ~on_width () =
  let created = now () in
  let worker =
    Js.Unsafe.new_obj Js.Unsafe.global##._Worker
      [| str (if js then "label_worker.bc.js" else "label_worker.bc.wasm.js") |]
  in
  let t =
    {
      worker;
      m;
      store;
      rows = Int_tbl.create 1024;
      recs_sent = Array.make (Array.length m.chunks) false;
      on_change;
      on_width;
      inited = false;
      key = None;
      zoom = nan;
      dpr = nan;
      ah = 0;
      pages_ok = false;
      want = None;
      result = None;
      worker_stats = inj Js.null;
      created;
      ready_ms = nan;
      init_ms = nan;
      views = 0;
      results = 0;
      handle_ms = 0.;
      handle_max_ms = 0.;
      new_cands = 0;
      result_bytes = 0.;
    }
  in
  let absolute u =
    to_string
      (field
         (Js.Unsafe.new_obj Js.Unsafe.global##._URL
            [| str u; inj Dom_html.window##.location##.href |])
         "href")
  in
  Js.Unsafe.set worker (Js.string "onmessage")
    (Js.wrap_callback (fun (ev : Js.Unsafe.any) ->
         let d = field ev "data" in
         match to_string (field d "op") with
         | "ready" ->
             t.ready_ms <- now () -. created;
             let copy : Typed_array.arrayBuffer Js.t =
               Js.Unsafe.meth_call manifest "slice" [| inj 0 |]
             in
             let port = Option.bind store Store.port in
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
                 ("port", match port with Some p -> p | None -> inj Js.null);
               ]
         | "inited" ->
             t.init_ms <- to_float (field d "ms");
             t.inited <- true;
             Option.iter
               (fun (key, pages_ok, zoom, dpr, ah) ->
                 t.want <- None;
                 view t ~key ~pages_ok ~zoom ~dpr ~ah)
               t.want
         | "result" -> on_result t d
         | "error" -> Gl.report ("label worker: " ^ to_string (field d "msg"))
         | _ -> ()));
  Js.Unsafe.set worker (Js.string "onerror")
    (Js.wrap_callback (fun (ev : Js.Unsafe.any) ->
         Gl.report
           ("label worker: "
           ^ try to_string (field ev "message") with _ -> "failed to start")));
  t

let take t =
  let r = t.result in
  t.result <- None;
  r

let reset_max t = t.handle_max_ms <- 0.

let stats t =
  Js.Unsafe.obj
    [|
      ("ageMs", num (now () -. t.created));
      ("readyMs", num t.ready_ms);
      ("initMs", num t.init_ms);
      ("views", inj t.views);
      ("results", inj t.results);
      ("handleMs", num t.handle_ms);
      ("handleMaxMs", num t.handle_max_ms);
      ("newCandidates", inj t.new_cands);
      ("resultBytes", num t.result_bytes);
      ("heldChunks", inj (Int_tbl.length t.rows));
      ("worker", t.worker_stats);
    |]
