open Js_of_ocaml
open Map_format
module Route_pack = Map_format.Route_pack

let inj = Js.Unsafe.inject
let num x = inj (Js.number_of_float x)
let now () = Js.to_float Performance.performance##now
let hook () = Js.Unsafe.get Js.Unsafe.global (Js.string "__map")
let set_hook name v = Js.Unsafe.set (hook ()) (Js.string name) v
let mb x = x /. 1048576.

let error_text e : string =
  Js.to_string
    (Js.Unsafe.fun_call Js.Unsafe.global##._String [| Promise.error_to_any e |])

let reject_msg msg =
  Promise.reject
    (Promise.error_of_any
       (Js.Unsafe.inject (new%js Js.error_constr (Js.string msg))))

let strip_query url =
  let stop =
    match (String.index_opt url '?', String.index_opt url '#') with
    | Some a, Some b -> min a b
    | Some a, None | None, Some a -> a
    | None, None -> String.length url
  in
  String.sub url 0 stop

(* ---- The store and the manifests ---- *)

let store : Store.t option ref = ref None
let started = ref None

let start param =
  match !started with
  | Some p -> p
  | None ->
      let p =
        match param "store" with
        | Some "0" -> Promise.resolve ()
        | _ ->
            let cap =
              Option.bind (param "storecap") float_of_string_opt
              |> Option.map (fun m -> m *. 1048576.)
            in
            Store.create ?cap
              ~clear:
                (match param "storeclear" with Some "1" -> true | _ -> false)
              ~verify:
                (match param "storeverify" with Some "1" -> true | _ -> false)
              ()
            |> Promise.map (fun s -> store := s)
            |> Promise.catch (fun _ -> Promise.resolve ())
      in
      started := Some p;
      p

module String_tbl = Hashtbl.Make (String)

(* Per manifest URL: its identity and where it came from. *)
let manifests : Store.manifest String_tbl.t = String_tbl.create 4
let routing_url = ref None

let fetch_network url =
  let init : Fetch.requestInit Js.t =
    Js.Unsafe.obj [| ("cache", inj (Js.string "no-store")) |]
  in
  Fetch.fetch_with_init (Js.string url) init
  |> Promise.then_ (fun (r : Fetch.response Js.t) ->
      if not (Js.to_bool r##.ok) then
        reject_msg (Printf.sprintf "%s: HTTP %d" url r##.status)
      else r##arrayBuffer)

let fetch_manifest url =
  let base = strip_query url in
  let is_manifest =
    Filename.check_suffix base ".map" || Filename.check_suffix base ".rcells"
  in
  (* Start the HTTP fetch immediately so it overlaps with Store.create.
     Wrap into a Result so an offline rejection never fires unhandledrejection
     before the store opens and falls back to OPFS. *)
  let net =
    fetch_network url
    |> Promise.then_
         ~on_error:(fun e -> Promise.resolve (Error e))
         (fun b -> Promise.resolve (Ok b))
  in
  let load _ =
    net
    |> Promise.then_ (function
      | Ok b -> Promise.resolve b
      | Error e -> Promise.reject e)
  in
  let ready = Option.value !started ~default:(Promise.resolve ()) in
  ready
  |> Promise.then_ (fun () ->
      Store.fetch_manifest ~load (if is_manifest then !store else None) url)
  |> Promise.map (fun (m : Store.manifest) ->
      String_tbl.replace manifests url m;
      if m.origin == Stored then
        Console.console##log
          (Js.string (Printf.sprintf "offline: %s from the store" url));
      m.buf)

let identity url =
  match String_tbl.find_opt manifests url with
  | Some m -> m.identity
  | None -> ""

let warn_dropped what n =
  if n > 0 then
    Console.console##log
      (Js.string
         (Printf.sprintf "store: %s changed, %d old files removed" what n))

(* The keys of a map: its pages and the chunks the manifest has (placeholders, of the
   pages not loaded, have no hash); the chunks of each page as it loads, added (M10). *)
let register_map ~url pages =
  let m = Map_pages.manifest pages in
  match !store with
  | Some s when not (String.equal (identity url) "") ->
      let id = identity url in
      let chunks =
        List.filter_map
          (fun (c : Map_manifest.chunk) ->
            if String.equal c.hash "" then None
            else Some (Store.map_key m.content_hash c.hash))
          (Array.to_list m.chunks)
      in
      let page_keys =
        List.init (Array.length m.paging.pages) (Map_pages.key m)
      in
      ignore
        (Store.dataset s ~url ~identity:id (page_keys @ chunks)
        |> Promise.map (warn_dropped url));
      Map_pages.on_load pages (fun ps ->
          ignore
            (Store.dataset s ~url ~identity:id
               (List.concat_map (Map_pages.chunk_keys m) ps)))
  | _ -> ()

let register_routing ~url r =
  match (!store, Routing.cells r) with
  | Some s, Some c ->
      routing_url := Some url;
      if not (String.equal (identity url) "") then
        ignore
          (Store.dataset s ~url ~identity:(identity url) (Array.to_list c.keys)
          |> Promise.map (warn_dropped url))
  | _ -> ()

let hud_line (s : Chunk_loader.stats) =
  match !store with
  | None -> []
  | Some st ->
      [
        Printf.sprintf
          "offline store: %d files · map: %d chunks (%.1f MB) read from it%s"
          (Store.key_count st) s.store_hits (mb s.store_bytes)
          (if s.stale > 0 then
             Printf.sprintf
               " · %d chunks refused (the map changed on the server: reload)"
               s.stale
           else "");
      ]

let shell_cached = ref false

let install_hook () =
  set_hook "shellCached" (inj (Js.bool !shell_cached));
  set_hook "manifests"
    (inj
       (Js.Unsafe.obj
          (Array.of_list
             (String_tbl.fold
                (fun url (m : Store.manifest) acc ->
                  ( url,
                    inj
                      (Js.Unsafe.obj
                         [|
                           ("identity", inj (Js.string m.identity));
                           ( "origin",
                             inj
                               (Js.string
                                  (match m.origin with
                                  | Network -> "network"
                                  | Stored -> "store")) );
                           ( "previous",
                             match m.previous with
                             | Some p -> inj (Js.string p)
                             | None -> inj Js.null );
                         |]) )
                  :: acc)
                manifests []))));
  match !store with
  | None -> set_hook "store" (inj (Js.wrap_callback (fun () -> inj Js.null)))
  | Some s ->
      set_hook "store"
        (inj
           (Js.wrap_callback (fun (keys : Js.Unsafe.any) ->
                Promise.to_any
                  (Store.stats ~keys:(Js.Unsafe.equals keys Js._true) s))));
      set_hook "storeIdle"
        (inj
           (Js.wrap_callback (fun () ->
                Promise.to_any (Store.idle s |> Promise.map (fun () -> true)))));
      set_hook "storeClear"
        (inj
           (Js.wrap_callback (fun () ->
                Promise.to_any (Store.clear s |> Promise.map (fun () -> true)))));
      set_hook "storeCap"
        (inj
           (Js.wrap_callback (fun m ->
                Store.set_cap s (Js.float_of_number m *. 1048576.))));
      (* Read latency as the page sees it: [n] reads one after the other (no overlap, so
         that each time is one round trip: message, file read, transfer back). *)
      set_hook "storeReadBench"
        (inj
           (Js.wrap_callback (fun n ->
                let n = int_of_float (Js.float_of_number n) in
                Promise.to_any
                  (Store.stats ~keys:true s
                  |> Promise.then_ (fun st ->
                      let keys : Js.js_string Js.t Js.js_array Js.t =
                        Js.Unsafe.get st "keys"
                      in
                      let sizes : Js.number Js.t Js.js_array Js.t =
                        Js.Unsafe.get st "sizes"
                      in
                      let k = keys##.length in
                      let times = ref [] and bytes = ref 0. in
                      let rec loop i =
                        if i >= n || k = 0 then Promise.resolve ()
                        else
                          let j = i * 7919 mod k in
                          let key = Js.to_string (Js.Unsafe.get keys j)
                          and len =
                            Js.float_of_number (Js.Unsafe.get sizes j)
                          in
                          let t0 = now () in
                          Store.get s key ~length:(int_of_float len)
                          |> Promise.then_ (fun _ ->
                              times := (now () -. t0) :: !times;
                              bytes := !bytes +. len;
                              loop (i + 1))
                      in
                      loop 0
                      |> Promise.map (fun () ->
                          let a = Array.of_list !times in
                          Array.sort Float.compare a;
                          let m = Array.length a in
                          let q f =
                            if m = 0 then 0.
                            else a.(min (m - 1) (int_of_float (f *. float m)))
                          in
                          inj
                            (Js.Unsafe.obj
                               [|
                                 ("reads", inj m);
                                 ( "meanBytes",
                                   num (if m = 0 then 0. else !bytes /. float m)
                                 );
                                 ( "meanMs",
                                   num
                                     (if m = 0 then 0.
                                      else
                                        Array.fold_left ( +. ) 0. a /. float m)
                                 );
                                 ("p50", num (q 0.5));
                                 ("p90", num (q 0.9));
                                 ("max", num (q 1.));
                               |])))))))

(* ---- The service worker ---- *)

(* What this page loaded from its own origin, but the data (the store's) and the range
   requests: the page, its loaders and wasm modules, the decoders, the store worker. *)
let shell_urls () =
  let f =
    Js.Unsafe.pure_js_expr
      {|(function () {
          var data = /\.(map|mapidx|chunks|rcells|rchunks|routing|pack|dempack)(\?|$)/;
          var urls = [location.href, new URL('index.html', location.href).href,
                      new URL('store_worker.js', location.href).href, new URL('store_hash.js', location.href).href,
                      new URL('decode_worker.js', location.href).href];
          if (new URL(location.href).searchParams.has('dem')) {
            urls.push(new URL('dem_worker.js', location.href).href, new URL('data/dem.wasm', location.href).href);
          }
          performance.getEntriesByType('resource').forEach(function (e) {
            var u = new URL(e.name);
            if (u.origin === location.origin && !data.test(u.pathname) && !/\.wasm\.map$/.test(u.pathname)) urls.push(u.href);
          });
          return urls.filter(function (u, i) { return urls.indexOf(u) === i; });
        })|}
  in
  Js.Unsafe.fun_call f [||]

(* The service worker once active, the cache messages it has not answered, and the
   URLs reported before it was (the label worker's scripts and code: loaded by the
   worker, so not in the page's list). *)
let shell_active = ref None
let shell_busy = ref 0
let shell_extra = ref []

let send_shell active (urls : Js.Unsafe.any) =
  incr shell_busy;
  shell_cached := false;
  set_hook "shellCached" (inj Js._false);
  (* It answers on a channel. *)
  Promise.make (fun ~resolve ~reject:_ ->
      let ch =
        Js.Unsafe.new_obj (Js.Unsafe.get Js.Unsafe.global "MessageChannel") [||]
      in
      Js.Unsafe.set (Js.Unsafe.get ch "port1") (Js.string "onmessage")
        (inj (Js.wrap_callback (fun ev -> resolve ev)));
      ignore
        (Js.Unsafe.meth_call active "postMessage"
           [|
             inj
               (Js.Unsafe.obj
                  [| ("op", inj (Js.string "cache")); ("urls", urls) |]);
             inj (Js.array [| Js.Unsafe.get ch "port2" |]);
           |]
          : Js.Unsafe.any))
  |> Promise.map (fun _ ->
      decr shell_busy;
      if !shell_busy = 0 then begin
        shell_cached := true;
        set_hook "shellCached" (inj Js._true)
      end)

let add_shell_urls (urls : Js.Unsafe.any) =
  match !shell_active with
  | Some a -> ignore (send_shell a urls : unit Promise.t)
  | None -> shell_extra := urls :: !shell_extra

let register_shell param =
  match param "sw" with
  | Some "0" -> ()
  | _ ->
      let nav = Js.Unsafe.get Js.Unsafe.global "navigator" in
      let sw : Js.Unsafe.any = Js.Unsafe.get nav "serviceWorker" in
      if not (Js.Unsafe.equals sw Js.null) then
        ignore
          (Promise.of_any
             (Js.Unsafe.meth_call sw "register" [| inj (Js.string "sw.js") |])
          |> Promise.then_ (fun _ -> Promise.of_any (Js.Unsafe.get sw "ready"))
          |> Promise.then_ (fun (reg : Js.Unsafe.any) ->
              (* The page's resources (and those reported meanwhile), cached by the
                 worker. *)
              let active = Js.Unsafe.get reg "active" in
              if Js.Unsafe.equals active Js.null then Promise.resolve ()
              else begin
                shell_active := Some active;
                let urls =
                  List.fold_left
                    (fun acc u -> Js.Unsafe.meth_call acc "concat" [| u |])
                    (shell_urls ()) (List.rev !shell_extra)
                in
                shell_extra := [];
                send_shell active urls
              end)
          |> Promise.catch (fun e ->
              Console.console##warn
                (Js.string ("service worker: " ^ error_text e));
              Promise.resolve ()))

(* ---- Regions ---- *)

type item = { key : string; offset : float; length : int }

type plan = {
  page_items : item list;  (** Pages of the index file (M10). *)
  map_items : item list;
  routing_items : item list;
  dem_sources : (string * item list) list;
  dem_items : item list;
  dem_pages : item list;
  box : float array;  (** lon0, lat0, lon1, lat1 *)
  bytes : float;  (** The region's chunks, in all. *)
  missing : float;  (** Of which not stored yet. *)
}

let view_box (cam : Camera.t) =
  let s = Camera.pixels_per_unit cam in
  let hw = cam.width /. 2. /. s and hh = cam.height /. 2. /. s in
  (cam.cx -. hw, cam.cy -. hh, cam.cx +. hw, cam.cy +. hh)

(* The pages of the box, of every tier (geometry) and label tier (the tiers' own and the
   label sets', points of interest included). *)
let pages_of (m : Map_manifest.t) box =
  List.concat
    (List.init (Array.length m.tiers) (fun k ->
         Map_manifest.pages_in m ~labels:false ~tier:k box)
    @ List.init (Array.length m.label_tiers) (fun j ->
        Map_manifest.pages_in m ~labels:true ~tier:j box))
  |> List.sort_uniq compare

(* The pages of the view first (they name its chunks), then the plan. *)
let rec plan store (cam : Camera.t) pages (routing : Routing.t option) dem =
  let x0, y0, x1, y1 = view_box cam in
  let box = { Map_chunk.min_x = x0; min_y = y0; max_x = x1; max_y = y1 } in
  let m = Map_pages.manifest pages in
  let ps = pages_of m box in
  Map_pages.load pages ps
  |> Promise.then_ (fun () ->
      match dem with None -> Promise.resolve None | Some p -> p)
  |> Promise.then_ (function
    | None -> Promise.resolve []
    | Some d -> Dem_stack.region d m.frame box)
  |> Promise.map (fun terrain ->
      plan_loaded store m ps (x0, y0, x1, y1) box routing terrain)

and plan_loaded store (m : Map_manifest.t) ps (x0, y0, x1, y1) box routing
    terrain =
  let page_items =
    List.map
      (fun p ->
        let pg = m.paging.pages.(p) in
        { key = Map_pages.key m p; offset = pg.offset; length = pg.length })
      ps
  in
  let map_chunks =
    List.concat
      (List.init (Array.length m.tiers) (fun k ->
           Map_manifest.search m ~tier:k box)
      @ List.init (Array.length m.label_tiers) (fun j ->
          Map_manifest.search_labels m ~tier:j box))
    |> List.sort_uniq compare
  in
  let map_items =
    (* The chunks' geometry prefixes (their hash; the metadata of format 3 is left out). *)
    List.map
      (fun i ->
        let c = m.chunks.(i) in
        {
          key = Store.map_key m.content_hash c.hash;
          offset = c.offset;
          length = c.prefix;
        })
      map_chunks
  in
  let routing_items =
    match routing with
    | Some r -> (
        match Routing.cells r with
        | None -> []
        | Some c ->
            let cm = c.manifest in
            let margin = 500. +. (0.25 *. Float.hypot (x1 -. x0) (y1 -. y0)) in
            let parts =
              List.concat
                (List.init cm.c_groups (fun g ->
                     Route_pack.t_part cm g
                     :: List.map (Route_pack.cell_part cm)
                          (Route_pack.cells_in_box cm g (x0 -. margin)
                             (y0 -. margin) (x1 +. margin) (y1 +. margin))))
            in
            let defaults =
              List.filter_map
                (Route_pack.defaults_chunk cm)
                (List.init (Array.length cm.c_metric_group) Fun.id)
            in
            List.concat_map (Route_pack.part_chunks cm) parts @ defaults
            |> List.sort_uniq compare
            |> List.map (fun ch ->
                let off, len = Route_pack.chunk_range cm ch in
                { key = c.keys.(ch); offset = off; length = len }))
    | None -> []
  in
  (* Content keys are shared across packs, offsets belong to one URL.
     Pin each key once and fetch it from the first archive that has it. *)
  let seen = String_tbl.create 32 in
  let items =
    List.filter_map (fun (key, offset, length) ->
        if String_tbl.mem seen key then None
        else (
          String_tbl.add seen key ();
          Some { key; offset; length }))
  in
  let parts =
    List.map
      (fun (url, blobs, leaves) ->
        let payloads = items blobs in
        (url, payloads, items leaves))
      terrain
  in
  let dem_sources =
    List.map (fun (url, payloads, pages) -> (url, pages @ payloads)) parts
  in
  let dem_items = List.concat_map (fun (_, b, _) -> b) parts in
  let dem_pages = List.concat_map (fun (_, _, p) -> p) parts in
  let dedup l =
    let seen = String_tbl.create 64 in
    List.filter
      (fun (it : item) ->
        if String_tbl.mem seen it.key then false
        else (
          String_tbl.add seen it.key ();
          true))
      l
  in
  let all =
    dedup (page_items @ map_items @ routing_items @ dem_items @ dem_pages)
  in
  let sum l = List.fold_left (fun a it -> a +. float it.length) 0. l in
  let f = m.frame in
  let lon x = Mercator.lon_of_x (x +. f.origin_x)
  and lat y = Mercator.lat_of_y (y +. f.origin_y) in
  {
    page_items;
    map_items;
    routing_items;
    dem_sources;
    dem_items;
    dem_pages;
    box =
      [|
        lon x0; Float.min (lat y0) (lat y1); lon x1; Float.max (lat y0) (lat y1);
      |];
    bytes = sum all;
    missing = sum (List.filter (fun it -> not (Store.has store it.key)) all);
  }

(* Runs the thunks, [n] at a time; stops dequeuing and rejects at the first failure. *)
let pool ~aborted n (jobs : (unit -> unit Promise.t) list) =
  let queue = ref jobs in
  let rec lane () =
    if !aborted then Promise.resolve ()
    else
      match !queue with
      | [] -> Promise.resolve ()
      | j :: rest ->
          queue := rest;
          j () |> Promise.then_ lane
  in
  Promise.all (List.init n (fun _ -> lane ())) |> Promise.map ignore

(* Requests for the items not stored: spans at most [gap] bytes apart, up to 4 MB. *)
let requests store ~seen ~url ~gap items =
  Chunk_policy.coalesce
    ~max_length:(4 * 1024 * 1024)
    ~max_gap:gap
    (List.filter_map
       (fun it ->
         if Store.has store it.key || String_tbl.mem seen it.key then None
         else (
           String_tbl.add seen it.key ();
           Some (it.offset, it.length, it)))
       items)
  |> List.map (fun (r : item Chunk_policy.range) -> (url, r))

let download store p ~name ~map_url ~data_url ~index_url ~routing ~progress =
  let t0 = now () in
  let tag = Printf.sprintf "download-%s-%.0f" name t0 in
  let keys =
    let seen = String_tbl.create 64 in
    List.filter_map
      (fun (it : item) ->
        if String_tbl.mem seen it.key then None
        else (
          String_tbl.add seen it.key ();
          Some it.key))
      (p.page_items @ p.map_items @ p.routing_items @ p.dem_items @ p.dem_pages)
  in
  let done_bytes = ref 0. and fetched = ref 0. in
  let aborted = ref false and next_job = ref 0 in
  let active : (int * (unit -> unit)) list ref = ref [] in
  let abort_all () =
    aborted := true;
    let live = !active in
    active := [];
    List.iter (fun (_, f) -> f ()) live
  in
  let make_jobs () =
    let seen = String_tbl.create 64 in
    (* Built after Store.pin so every prior eviction event is reflected in Store.has
       and pinned entries cannot be evicted before commit. *)
    (requests store ~seen ~url:index_url ~gap:4096 p.page_items
    @ requests store ~seen ~url:data_url ~gap:(32 * 1024) p.map_items
    @ List.concat_map
        (fun (url, items) -> requests store ~seen ~url ~gap:0 items)
        p.dem_sources
    @
    match Option.bind routing Routing.cells with
    | Some c -> requests store ~seen ~url:c.chunks_url ~gap:16384 p.routing_items
    | None -> [])
    |> List.map (fun (url, (r : item Chunk_policy.range)) () ->
        if !aborted then Promise.resolve ()
        else
          let items =
            List.map (fun it -> (it.key, it.offset, it.length)) r.items
          in
          let jid = !next_job in
          incr next_job;
          let req, abort =
            Store.fetch store ~url ~first:r.first ~last:r.last items
          in
          active := (jid, abort) :: !active;
          let drop () = active := List.filter (fun (id, _) -> id <> jid) !active in
          req
          |> Promise.then_
               ~on_error:(fun e ->
                 drop ();
                 abort_all ();
                 Promise.reject e)
               (fun (res : Store.fetched) ->
                 drop ();
                 if !aborted then Promise.resolve ()
                 else begin
                   fetched := !fetched +. float res.bytes;
                   match List.find_opt (fun (_, b) -> Option.is_none b) res.chunks with
                   | Some (k, _) ->
                       abort_all ();
                       reject_msg
                         (Printf.sprintf
                            "%s: chunk %s differs from its manifest (rebuilt on \
                             the server: reload)"
                            url k)
                   | None ->
                       done_bytes :=
                         !done_bytes
                         +. List.fold_left
                              (fun a it -> a +. float it.length)
                              0. r.items;
                       progress !done_bytes;
                       Promise.resolve ()
                 end))
  in
  Store.pin store ~tag keys
  |> Promise.then_ (fun () -> pool ~aborted 4 (make_jobs ()))
  |> Promise.then_ (fun () -> Store.idle store)
  |> Promise.then_ (fun () ->
      Store.commit_region store ~tag ~name ~box:p.box ~map:map_url
        ~routing:(Option.value !routing_url ~default:"")
        ~bytes:p.bytes keys)
  |> Promise.then_ (function
    | Ok () -> Promise.resolve (Ok (!fetched, now () -. t0))
    | Error e -> Store.unpin store ~tag |> Promise.map (fun () -> Error e))
  |> Promise.catch (fun e ->
      abort_all ();
      Store.unpin store ~tag
      |> Promise.catch (fun _ -> Promise.resolve ())
      |> Promise.map (fun () -> Error (error_text e)))

let install_regions ~cam ~map_url ~data_url pages ~routing ~dem =
  match !store with
  | None -> ()
  | Some store ->
      let m = Map_pages.manifest pages in
      let index_url =
        Filename.concat (Filename.dirname map_url) m.paging.index
      in
      let document = Dom_html.document in
      let panel = Dom_html.createDiv document in
      panel##.id := Js.string "offline";
      panel##setAttribute (Js.string "style")
        (Js.string
           "position:fixed;left:8px;bottom:8px;z-index:1;padding:4px \
            6px;display:flex;gap:6px;align-items:center;font:13px \
            ui-sans-serif,sans-serif;background:rgba(255,255,255,0.85)");
      let text = Dom_html.createSpan document in
      let button label =
        let b = Dom_html.createButton document in
        b##.textContent := Js.some (Js.string label);
        b
      in
      let size = button "offline: this view…"
      and go = button "download"
      and cancel = button "cancel" in
      let show (e : #Dom_html.element Js.t) on =
        e##.style##.display := Js.string (if on then "" else "none")
      in
      let set_text s = text##.textContent := Js.some (Js.string s) in
      let current = ref None in
      let reset () =
        current := None;
        show size true;
        show go false;
        show cancel false
      in
      let on (b : Dom_html.buttonElement Js.t) f =
        ignore
          (Dom_html.addEventListener b Dom_html.Event.click
             (Dom_html.handler (fun _ ->
                  f ();
                  Js._true))
             Js._false)
      in
      on size (fun () ->
          show size false;
          set_text "looking up the view's chunks…";
          ignore
            (plan store cam pages (routing ()) dem
            |> Promise.map (fun p ->
                current := Some p;
                set_text
                  (Printf.sprintf
                     "%d map + %d routing%s chunks · %.1f MB to download (%.1f \
                      MB in all)"
                     (List.length p.map_items)
                     (List.length p.routing_items)
                     (if Option.is_some dem then
                        Printf.sprintf " + %d terrain" (List.length p.dem_items)
                      else "")
                     (mb p.missing) (mb p.bytes));
                show go true;
                show cancel true)
            |> Promise.catch (fun e ->
                set_text ("cannot look up the view's chunks: " ^ error_text e);
                reset ();
                Promise.resolve ())));
      on cancel (fun () ->
          set_text "";
          reset ());
      on go (fun () ->
          match !current with
          | None -> ()
          | Some p ->
              show go false;
              show cancel false;
              let name =
                Printf.sprintf "%.4f,%.4f,%.4f,%.4f" p.box.(0) p.box.(1)
                  p.box.(2) p.box.(3)
              in
              ignore
                (download store p ~name ~map_url ~data_url ~index_url
                   ~routing:(routing ()) ~progress:(fun d ->
                     set_text
                       (Printf.sprintf "downloading: %.1f / %.1f MB" (mb d)
                          (mb p.missing)))
                |> Promise.map (fun r ->
                    (match r with
                    | Ok (_, ms) ->
                        set_text
                          (Printf.sprintf
                             "kept for offline use: %.1f MB (%.1f s)"
                             (mb p.bytes) (ms /. 1000.))
                    | Error e -> set_text ("download failed: " ^ e));
                    reset ())));
      Dom.appendChild panel size;
      Dom.appendChild panel text;
      Dom.appendChild panel go;
      Dom.appendChild panel cancel;
      reset ();
      Dom.appendChild document##.body panel;
      set_hook "regionPlan"
        (inj
           (Js.wrap_callback (fun () ->
                Promise.to_any
                  (plan store cam pages (routing ()) dem
                  |> Promise.map (fun p ->
                      inj
                        (Js.Unsafe.obj
                           [|
                             ( "keys",
                               inj
                                 (List.length p.page_items
                                + List.length p.map_items
                                 + List.length p.routing_items
                                 + List.length p.dem_items
                                 + List.length p.dem_pages) );
                             ("pages", inj (List.length p.page_items));
                             ("mapChunks", inj (List.length p.map_items));
                             ("routingChunks", inj (List.length p.routing_items));
                             ("demChunks", inj (List.length p.dem_items));
                             ("demPages", inj (List.length p.dem_pages));
                             ("bytes", num p.bytes);
                             ("missingBytes", num p.missing);
                             ( "box",
                               inj
                                 (Js.array (Array.map Js.number_of_float p.box))
                             );
                           |]))))));
      set_hook "downloadRegion"
        (inj
           (Js.wrap_callback (fun name ->
                Promise.to_any
                  (plan store cam pages (routing ()) dem
                  |> Promise.then_ (fun p ->
                      download store p ~name:(Js.to_string name) ~map_url
                        ~data_url ~index_url ~routing:(routing ())
                        ~progress:ignore
                      |> Promise.map (fun r -> (p, r)))
                  |> Promise.map (fun (p, r) ->
                      inj
                        (Js.Unsafe.obj
                           (match r with
                           | Ok (fetched, ms) ->
                               [|
                                 ("ok", inj Js._true);
                                 ("bytes", num p.bytes);
                                 ("missing", num p.missing);
                                 ("fetched", num fetched);
                                 ("ms", num ms);
                               |]
                           | Error e ->
                               [|
                                 ("ok", inj Js._false);
                                 ("error", inj (Js.string e));
                               |])))))));
      set_hook "regions"
        (inj
           (Js.wrap_callback (fun () ->
                Promise.to_any
                  (Store.stats store
                  |> Promise.map (fun d -> Js.Unsafe.get d "regions")))))
