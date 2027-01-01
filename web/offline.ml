open Js_of_ocaml
open Map_format
module Route_pack = Map_format.Route_pack

let inj = Js.Unsafe.inject
let num x = inj (Js.number_of_float x)
let now () = Js.to_float Performance.performance##now
let hook () = Js.Unsafe.get Js.Unsafe.global (Js.string "__map")
let set_hook name v = Js.Unsafe.set (hook ()) (Js.string name) v
let mb x = x /. 1048576.
let mb_text x = Tr.num (Printf.sprintf "%.1f" x)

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

(* manifestwait=MS: the network is asked for the manifests first, and may take that long
   before the stored ones are used ({!fetch_map}). *)
let manifest_wait : float option ref = ref None
let started = ref None

(* The longest request of a download (rangemax=BYTES, as for the map's chunks). *)
let range_max = ref (4 * 1024 * 1024)

(* An update of the downloaded regions of at most that many bytes is installed by itself;
   over mobile data, of at most the second (autoupdate=MB or MB,MB; 0: only on demand). *)
let auto_limit = ref (50. *. 1048576.)
let auto_limit_mobile = ref (10. *. 1048576.)

(* When it is looked for again, in a page left open. *)
let auto_period = 3_600_000.

(* Before another try: after a failure (doubled each time), or when another tab is busy. *)
let auto_retry = 10_000.
let auto_busy = 60_000.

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
            Option.iter
              (fun n ->
                range_max := max 1 n;
                Patches.max_range := min !Patches.max_range !range_max)
              (Option.bind (param "rangemax") int_of_string_opt);
            manifest_wait :=
              Option.bind (param "manifestwait") float_of_string_opt;
            (match
               List.filter_map float_of_string_opt
                 (String.split_on_char ','
                    (Option.value ~default:"" (param "autoupdate")))
             with
            | [] -> ()
            | m :: rest -> (
                auto_limit := m *. 1048576.;
                auto_limit_mobile :=
                  match rest with [] -> !auto_limit | n :: _ -> n *. 1048576.));
            if Option.is_some (param "bench") then auto_limit := 0.;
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
let map_url = ref ""

let take_prefetch key : Fetch.response Js.t Promise.t option =
  let pf = Js.Unsafe.get Js.Unsafe.global (Js.string "__prefetch") in
  if Js.Unsafe.equals pf Js.null || Js.Unsafe.equals pf Js.undefined then None
  else
    let k = Js.string key in
    let v = Js.Unsafe.get pf k in
    if Js.Unsafe.equals v Js.null || Js.Unsafe.equals v Js.undefined then None
    else begin
      Js.Unsafe.delete pf k;
      Some (Promise.of_any v)
    end

let fetch_network url =
  let resp =
    match take_prefetch url with
    | Some p -> p
    | None ->
        let init : Fetch.requestInit Js.t =
          (* Checked with the server, which answers in a few bytes when it is the same. *)
          Js.Unsafe.obj [| ("cache", inj (Js.string "no-cache")) |]
        in
        Fetch.fetch_with_init (Js.string url) init
  in
  resp
  |> Promise.then_ (fun (r : Fetch.response Js.t) ->
      if not (Js.to_bool r##.ok) then
        reject_msg (Printf.sprintf "%s: HTTP %d" url r##.status)
      else r##arrayBuffer)

(* The newest version of the map, once the server has given another than this page's. *)
let later = ref None
let on_later : (string option -> unit) ref = ref ignore

let set_on_later f =
  on_later := f;
  if Option.is_some !later then f !later

let newer_map () = Option.is_some !later

let tell_later identity =
  if Option.is_none !later then begin
    later := Some identity;
    !on_later !later
  end

(* Whether the page may be opened again by itself for a version of the map: once for each,
   in any tab, or a page that stays on the version of its regions would be at every visit,
   and one that fails to change version for ever. The last ones are kept. *)
let claim_switch identity =
  try
    Js.Optdef.case
      Dom_html.window##.localStorage
      (fun () -> false)
      (fun ls ->
        let k = Js.string "osm-ng:switched" in
        let done_ =
          Js.Opt.case
            (ls##getItem k)
            (fun () -> [])
            (fun v -> String.split_on_char ' ' (Js.to_string v))
        in
        (not (List.exists (String.equal identity) done_))
        && begin
          ls##setItem k
            (Js.string
               (String.concat " "
                  (identity :: List.filteri (fun i _ -> i < 7) done_)));
          true
        end)
  with _ -> false

(* The version of the map this page runs on, once its manifest is chosen: the newest it
   knows to be usable, or that of the downloaded regions ({!Store.held}), the only one
   known to be whole without a network. The routing is of the same version: they may have
   different frames. *)
type running = Newest of Store.held option | Held of Store.held

let running : running Promise.t option ref = ref None
let runs_on_held = ref false

(* The page was reloaded for a newer version: more time for the network's manifest. *)
let want_newest = ref false

(* It was reloaded by itself for this one, just received and kept aside. *)
let just_kept : string option ref = ref None

let wait_ms () =
  let w = Option.value !manifest_wait ~default:Store.default_wait in
  if !want_newest then Float.max w 10_000. else w

(* The network's answer ([net], a result) if it comes in time. *)
let in_time ?(least = 0.) net =
  Promise.race
    [
      Promise.map (fun r -> `Net r) net;
      Promise.map (fun () -> `Late) (Store.after (Float.max least (wait_ms ())));
    ]

let stored ~identity buf : Store.manifest =
  { buf; origin = Stored; identity; previous = None }

let quietly (p : unit Promise.t) =
  ignore (Promise.catch (fun _ -> Promise.resolve ()) p)

(* The identity of the map that the server has, as it answered to this page. *)
let server_map : (unit -> string option Promise.t) ref =
  ref (fun () -> Promise.resolve None)

let ask_server_map s url =
  fetch_network url
  |> Promise.then_ (Store.keep_aside s ~url)
  |> Promise.map Option.some
  |> Promise.catch (fun _ -> Promise.resolve None)

(* The manifest of the map, and the version chosen. The stored one first, that of the
   downloaded regions if there are some: its files are known to be there. The page only
   goes to a newer one after the server has answered: then the newest is kept aside, and
   {!tell_later} has the page opened again on it, or offered to. The network is asked first
   with manifestwait, or when the user asked for the newest. *)
let fetch_map s ~url net =
  let check ~after (m : Store.manifest) =
    let answer =
      lazy
        (Promise.then_
           (function
             | Ok buf -> Promise.map Option.some (Store.keep_aside s ~url buf)
             | Error _ -> Promise.resolve None)
           net
        |> Promise.catch (fun _ -> Promise.resolve None))
    in
    (server_map := fun () -> Lazy.force answer);
    quietly
      (after
      |> Promise.then_ (fun () -> Lazy.force answer)
      |> Promise.map (function
        | Some id when not (String.equal id m.identity) -> tell_later id
        | _ -> ()))
  in
  let on_network held buf =
    Store.replace s ~url buf
    |> Promise.map (fun (m : Store.manifest) ->
        (if not (String.equal m.identity "") then
           server_map := fun () -> Promise.resolve (Some m.identity));
        (Newest held, m))
  in
  let on_stored held =
    match held with
    | Some (h : Store.held) ->
        Promise.resolve (Some (Held h, stored ~identity:h.h_identity h.h_buf))
    | None ->
        Store.stored s url
        |> Promise.map (Option.map (fun m -> (Newest None, m)))
  in
  let wait_network held =
    Promise.then_
      (function Ok buf -> on_network held buf | Error e -> Promise.reject e)
      net
  in
  let stored_first ~after held =
    on_stored held
    |> Promise.then_ (function
      | Some ((_, m) as r) ->
          check ~after m;
          Promise.resolve r
      | None -> wait_network held)
  in
  let network_first held =
    in_time net
    |> Promise.then_ (function
      | `Net (Ok buf) -> on_network held buf
      | `Net (Error _) | `Late -> stored_first ~after:(Promise.resolve ()) held)
  in
  Store.held s url
  |> Promise.then_ (fun held ->
      match !just_kept with
      | Some id ->
          Store.stored ~next:true s url
          |> Promise.then_ (function
            | Some (m : Store.manifest) when String.equal m.identity id ->
                check ~after:(Store.after Store.check_delay) m;
                Promise.resolve (Newest held, m)
            | _ -> network_first held)
      | None ->
          if Option.is_none !manifest_wait && not !want_newest then
            stored_first ~after:(Store.after Store.check_delay) held
          else network_first held)

(* Routing manifests: the network's while the map shown is the server's, recorded as going
   with it; else the one stored with this version of the map, or none: never that of
   another version. [patient]: nothing waits for it. *)
let fetch_routing s ~url ~patient net version =
  let map =
    match String_tbl.find_opt manifests !map_url with
    | Some m -> m.identity
    | None -> ""
  in
  let of_regions (h : Store.held) =
    match h.h_routing with
    | Some (u, identity, buf)
      when String.equal h.h_identity map && String.equal u (Store.absolute url)
      ->
        Some (stored ~identity buf)
    | _ -> None
  in
  let kept =
    match version with
    | Held h | Newest (Some h) -> of_regions h
    | Newest None -> None
  in
  (* With whether it goes with the map shown. *)
  let answer =
    net
    |> Promise.then_ (function
      | Error e -> Promise.resolve (Error e)
      | Ok buf ->
          !server_map ()
          |> Promise.then_ (function
            | Some _ as id -> Promise.resolve id
            | None -> ask_server_map s !map_url)
          |> Promise.map (fun id ->
              Ok (buf, Option.equal String.equal id (Some map))))
  in
  let use = function
    | Ok (buf, true) -> Store.replace s ~map ~url buf
    | Ok (_, false) ->
        reject_msg (url ^ ": not available for the version of the map shown")
    | Error e -> Promise.reject e
  in
  let or_stored k =
    (match kept with
      | Some _ -> Promise.resolve kept
      | None -> Store.stored ~map s url)
    |> Promise.then_ (function Some m -> Promise.resolve m | None -> k ())
  in
  match (version, kept) with
  | Held _, Some m -> Promise.resolve m
  | _ when String.equal map "" ->
      Promise.then_
        (function
          | Ok buf -> Store.replace s ~url buf | Error e -> Promise.reject e)
        net
  | _ ->
      in_time ~least:(if patient then 3000. else 0.) answer
      |> Promise.then_ (function
        | `Net (Ok (_, true) as r) -> use r
        | `Net r -> or_stored (fun () -> use r)
        | `Late -> or_stored (fun () -> Promise.then_ use answer))

let fetch_manifest ?(patient = false) url =
  let base = strip_query url in
  let is_map = Filename.check_suffix base ".map" in
  let is_manifest = is_map || Filename.check_suffix base ".rcells" in
  (* Start the HTTP fetch immediately so it overlaps with Store.create.
     Wrap into a Result so an offline rejection never fires unhandledrejection
     before the store opens and falls back to OPFS. *)
  let net =
    fetch_network url
    |> Promise.then_
         ~on_error:(fun e -> Promise.resolve (Error e))
         (fun b -> Promise.resolve (Ok b))
  in
  let network () : Store.manifest Promise.t =
    Promise.then_
      (function
        | Ok buf ->
            Promise.resolve
              { Store.buf; origin = Network; identity = ""; previous = None }
        | Error e -> Promise.reject e)
      net
  in
  let ready = Option.value !started ~default:(Promise.resolve ()) in
  let keep (m : Store.manifest) =
    String_tbl.replace manifests url m;
    if m.origin == Stored then
      Console.console##log
        (Js.string (Printf.sprintf "offline: %s from the store" url));
    m.buf
  in
  if is_map then begin
    let chosen =
      ready
      |> Promise.then_ (fun () ->
          match !store with
          | None -> Promise.map (fun m -> (Newest None, m)) (network ())
          | Some s -> fetch_map s ~url net)
      |> Promise.map (fun (v, m) ->
          map_url := url;
          (runs_on_held := match v with Held _ -> true | Newest _ -> false);
          (v, keep m))
    in
    running :=
      Some
        (Promise.map fst chosen
        |> Promise.catch (fun _ -> Promise.resolve (Newest None)));
    Promise.map snd chosen
  end
  else
    ready
    |> Promise.then_ (fun () ->
        match (!store, !running) with
        | Some s, Some v when is_manifest ->
            Promise.then_ (fetch_routing s ~url ~patient net) v
        | _ -> network ())
    |> Promise.map keep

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
      let id = identity url in
      if not (String.equal id "") then begin
        let root_keys =
          Array.to_list c.page_keys
          @ List.filter_map Fun.id (Array.to_list c.keys)
        in
        ignore
          (Store.dataset s ~url ~identity:id root_keys
          |> Promise.map (warn_dropped url));
        Routing.on_page_load r (fun ids ->
            let ks = List.filter_map (fun ch -> c.keys.(ch)) ids in
            if not (List.is_empty ks) then
              ignore (Store.dataset s ~url ~identity:id ks))
      end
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
          var data = /\.(map|mapidx|chunks|rcells|rcellsidx|rchunks|routing|pack|dempack)(\?|$)/;
          var urls = [location.href, new URL('index.html', location.href).href,
                      new URL('icon.svg', location.href).href, new URL('manifest.webmanifest', location.href).href,
                      new URL('store_worker.js', location.href).href, new URL('store_hash.js', location.href).href,
                      new URL('decode_worker.js', location.href).href];
          if (new URL(location.href).searchParams.has('dem')) {
            urls.push(new URL('dem_worker.js', location.href).href, new URL((globalThis.osmNgFiles || {})['data/dem.wasm'] || 'data/dem.wasm', location.href).href);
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

(* Has a file cached, for a page that this one is not: at most 10 s of waiting. *)
let cache_shell_url file =
  match !shell_active with
  | None -> Promise.resolve ()
  | Some a ->
      Promise.race
        [
          send_shell a (inj (Js.array [| Js.string (Store.absolute file) |]));
          Store.after 10_000.;
        ]

let check_update () =
  Option.iter
    (fun a ->
      ignore
        (Js.Unsafe.meth_call a "postMessage"
           [| inj (Js.Unsafe.obj [| ("op", inj (Js.string "update")) |]) |]
          : Js.Unsafe.any))
    !shell_active

(* Once a session: a page that fails with the newest build too must not reload for ever. *)
let update_and_reload () =
  ignore
    (Js.Unsafe.js_expr
       {|(function () {
           try {
             var sw = navigator.serviceWorker, key = 'osm-ng-reloaded';
             if (!sw || !sw.controller || sessionStorage.getItem(key)) return;
             sw.onmessage = function (ev) {
               if (!ev.data || ev.data.op !== 'updated') return;
               sessionStorage.setItem(key, '1');
               location.reload();
             };
             sw.controller.postMessage({ op: 'update' });
           } catch (e) {}
         })()|}
      : Js.Unsafe.any)

(* Has the browser wake the service worker about once a day, the app closed, to look for a
   newer build: Chromium only, which allows it to installed apps, when it sees fit. *)
let check_daily (reg : Js.Unsafe.any) =
  ignore
    (Js.Unsafe.fun_call
       (Js.Unsafe.js_expr
          {|(async function (reg) {
              try {
                if (!reg.periodicSync) return;
                var p = await navigator.permissions.query({ name: 'periodic-background-sync' });
                if (p.state !== 'granted') return;
                if ((await reg.periodicSync.getTags()).includes('app-update')) return;
                await reg.periodicSync.register('app-update', { minInterval: 86400000 });
              } catch (e) {}
            })|})
       [| reg |]
      : Js.Unsafe.any)

let register_shell ~on_update param =
  match param "sw" with
  | Some "0" -> ()
  | _ ->
      let nav = Js.Unsafe.get Js.Unsafe.global "navigator" in
      let sw : Js.Unsafe.any = Js.Unsafe.get nav "serviceWorker" in
      if not (Js.Unsafe.equals sw Js.null) then begin
        Js.Unsafe.set sw (Js.string "onmessage")
          (Js.wrap_callback (fun (ev : Js.Unsafe.any) ->
               let op : Js.js_string Js.t Js.optdef =
                 Js.Unsafe.get (Js.Unsafe.get ev "data") "op"
               in
               Js.Optdef.iter op (fun op ->
                   if String.equal (Js.to_string op) "updated" then on_update ())));
        ignore
          (Promise.of_any
             (Js.Unsafe.meth_call sw "register" [| inj (Js.string "sw.js") |])
          |> Promise.then_ (fun _ -> Promise.of_any (Js.Unsafe.get sw "ready"))
          |> Promise.then_ (fun (reg : Js.Unsafe.any) ->
              check_daily reg;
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
      end

(* ---- Regions ---- *)

type item = { key : string; offset : float; length : int }

type plan = {
  pages : int list;  (** Of the map: their numbers in the manifest. *)
  chunks : int list;
  page_items : item list;  (** Pages of the map index file (M10). *)
  map_items : item list;
  map_parts : float array;  (** Cut points of the map data file (version 15). *)
  routing_page_items : item list;
      (** Pages of the routing index file (format 7). *)
  routing_items : item list;
  routing_pages : int list;  (** Their numbers. *)
  routing_chunks : int list;
  dem_sources : (string * item list) list;
  dem_items : item list;
  dem_pages : item list;
  box : float array;  (** lon0, lat0, lon1, lat1 *)
  bytes : float;  (** The region's chunks, in all. *)
  missing : float;  (** Of which not stored yet. *)
}

let view_box cam = Camera.view_box cam ~margin:0.

(* ---- Polygon containment & intersection (frame coordinates) ---- *)

let point_in_ring x y (ring : (float * float) array) =
  let n = Array.length ring in
  if n < 3 then false
  else
    let inside = ref false in
    let j = ref (n - 1) in
    for i = 0 to n - 1 do
      let xi, yi = ring.(i) and xj, yj = ring.(!j) in
      if
        (not (Bool.equal (yi >. y) (yj >. y)))
        && x <. ((xj -. xi) *. (y -. yi) /. (yj -. yi)) +. xi
      then inside := not !inside;
      j := i
    done;
    !inside

let point_in_rings x y rings = List.exists (point_in_ring x y) rings

let seg_intersects_box x0 y0 x1 y1 ax ay bx by =
  (* Liang-Barsky segment-box intersection. *)
  let dx = bx -. ax and dy = by -. ay in
  let t0 = ref 0. and t1 = ref 1. in
  let clip p q =
    if p =. 0. then q >=. 0.
    else
      let r = q /. p in
      if p <. 0. then
        if r >. !t1 then false
        else (
          if r >. !t0 then t0 := r;
          true)
      else if r <. !t0 then false
      else (
        if r <. !t1 then t1 := r;
        true)
  in
  clip (-.dx) (ax -. x0)
  && clip dx (x1 -. ax)
  && clip (-.dy) (ay -. y0)
  && clip dy (y1 -. ay)

let box_intersects_ring (b : Map_chunk.box) (ring : (float * float) array) =
  let x0 = b.min_x and y0 = b.min_y and x1 = b.max_x and y1 = b.max_y in
  if
    point_in_ring x0 y0 ring || point_in_ring x1 y0 ring
    || point_in_ring x0 y1 ring || point_in_ring x1 y1 ring
  then true
  else
    let n = Array.length ring in
    let hit = ref false in
    let i = ref 0 in
    while !i < n && not !hit do
      let ax, ay = ring.(!i) in
      if ax >=. x0 && ax <=. x1 && ay >=. y0 && ay <=. y1 then hit := true
      else
        let bx, by = ring.((!i + 1) mod n) in
        if seg_intersects_box x0 y0 x1 y1 ax ay bx by then hit := true;
        incr i
    done;
    !hit

let box_intersects_rings box rings = List.exists (box_intersects_ring box) rings

let boxes_intersect_rings ~dx ~dy ~margin boxes fallback rings =
  let arr = if Array.length boxes >= 4 then boxes else fallback in
  let n = Array.length arr / 4 in
  let rec loop k =
    if k >= n then false
    else
      let b : Map_chunk.box =
        {
          min_x = arr.(4 * k) +. dx -. margin;
          min_y = arr.((4 * k) + 1) +. dy -. margin;
          max_x = arr.((4 * k) + 2) +. dx +. margin;
          max_y = arr.((4 * k) + 3) +. dy +. margin;
        }
      in
      if box_intersects_rings b rings then true else loop (k + 1)
  in
  loop 0

let routing_margin ~has_rings x0 y0 x1 y1 =
  let diag = Float.hypot (x1 -. x0) (y1 -. y0) in
  if has_rings then Float.min 7_500. (500. +. (0.10 *. diag))
  else Float.min 15_000. (500. +. (0.25 *. diag))

(* The pages of the box, of every tier (geometry) and label tier (the tiers' own and the
   label sets', points of interest included). *)
let pages_of (m : Map_manifest.t) box =
  List.concat
    (List.init (Array.length m.tiers) (fun k ->
         Map_manifest.pages_in m ~labels:false ~tier:k box)
    @ List.init (Array.length m.label_tiers) (fun j ->
        Map_manifest.pages_in m ~labels:true ~tier:j box))
  |> List.sort_uniq compare

let routing_pages_of (m : Map_manifest.t) ?rings (x0, y0, x1, y1) routing =
  let margin = routing_margin ~has_rings:(Option.is_some rings) x0 y0 x1 y1 in
  match Option.bind routing Routing.cells with
  | None -> []
  | Some c -> (
      let cm = c.manifest in
      let dx = cm.c_frame.origin_x -. m.frame.origin_x
      and dy = cm.c_frame.origin_y -. m.frame.origin_y in
      List.concat
        (List.init cm.c_groups (fun g ->
             Route_pack.pages_in_box cm g
               (x0 -. dx -. margin)
               (y0 -. dy -. margin)
               (x1 -. dx +. margin)
               (y1 -. dy +. margin)))
      |> List.sort_uniq compare
      |> fun pgs ->
      match rings with
      | None -> pgs
      | Some rs ->
          List.filter
            (fun pg ->
              let pd = cm.c_pages.(pg) in
              boxes_intersect_rings ~dx ~dy ~margin pd.pg_boxes pd.pg_bbox rs)
            pgs)

(* The pages of a box first (they name its chunks), then the plan. When [rings]
   is given, map/label chunks and routing pages/cells whose boxes (grown by the
   routing margin for routing) do not intersect the region's polygon are omitted
   so curved regions don't pull neighbouring areas. *)
let rec plan_box store ?rings ?patches ?routing_patches (x0, y0, x1, y1) pages
    (routing : Routing.t option) dem =
  let box = { Map_chunk.min_x = x0; min_y = y0; max_x = x1; max_y = y1 } in
  let m = Map_pages.manifest pages in
  let ps = pages_of m box in
  let r_pages = routing_pages_of m ?rings (x0, y0, x1, y1) routing in
  let missing_ps = List.filter (fun p -> not m.paging.loaded.(p)) ps in
  let missing_r =
    match Option.bind routing Routing.cells with
    | None -> []
    | Some c -> List.filter (fun pg -> not c.page_loaded.(pg)) r_pages
  in
  let load_r_pages () =
    match (routing, r_pages) with
    | Some r, _ :: _ -> Routing.fetch_pages r r_pages
    | _ -> Promise.resolve ()
  in
  Patches.make_pages store
    ?map:(Option.map (fun t -> (t, missing_ps)) patches)
    ?routing:(Option.map (fun t -> (t, missing_r)) routing_patches)
    (fun () -> Promise.all [ Map_pages.load pages ps; load_r_pages () ])
  |> Promise.then_ (fun _ ->
      match dem with None -> Promise.resolve None | Some p -> p)
  |> Promise.then_ (function
    | None -> Promise.resolve []
    | Some d -> Dem_stack.region d m.frame box)
  |> Promise.map (fun terrain ->
      plan_loaded store ?rings m ps r_pages (x0, y0, x1, y1) box routing terrain)

and plan store (cam : Camera.t) pages routing dem =
  plan_box store (view_box cam) pages routing dem

and plan_loaded store ?rings (m : Map_manifest.t) ps r_pages (x0, y0, x1, y1)
    box routing terrain =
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
    |> fun ids ->
    match rings with
    | None -> ids
    | Some rs ->
        List.filter (fun i -> box_intersects_rings m.chunks.(i).box rs) ids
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
  let routing_page_items, routing_chunks, routing_items =
    match routing with
    | Some r -> (
        match Routing.cells r with
        | None -> ([], [], [])
        | Some c ->
            let cm = c.manifest in
            let dx = cm.c_frame.origin_x -. m.frame.origin_x
            and dy = cm.c_frame.origin_y -. m.frame.origin_y in
            let margin =
              routing_margin ~has_rings:(Option.is_some rings) x0 y0 x1 y1
            in
            let r_pg_items =
              List.map
                (fun pg ->
                  let pd = cm.c_pages.(pg) in
                  {
                    key = c.page_keys.(pg);
                    offset = pd.pg_offset;
                    length = pd.pg_length;
                  })
                r_pages
            in
            let ch_ids =
              List.concat
                (List.init cm.c_groups (fun g ->
                     let cs =
                       Route_pack.cells_in_box cm g
                         (x0 -. dx -. margin)
                         (y0 -. dy -. margin)
                         (x1 -. dx +. margin)
                         (y1 -. dy +. margin)
                       |> fun cells ->
                       match rings with
                       | None -> cells
                       | Some rs ->
                           List.filter
                             (fun cell ->
                               match cm.c_cells_arr.(cell) with
                               | Some ci ->
                                   boxes_intersect_rings ~dx ~dy ~margin
                                     ci.cl_boxes ci.cl_bbox rs
                               | None -> false)
                             cells
                     in
                     let ancs =
                       List.concat_map
                         (fun cell ->
                           match cm.c_cells_arr.(cell) with
                           | Some ci when ci.cl_parent_piece >= 0 ->
                               Route_pack.piece_ancestors cm ci.cl_parent_piece
                           | _ -> [])
                         cs
                       |> List.sort_uniq compare
                     in
                     List.concat_map (Route_pack.piece_chunks cm) ancs
                     @ List.concat_map (Route_pack.cell_chunks cm) cs))
              |> List.sort_uniq compare
            in
            let r_ch_items =
              List.filter_map
                (fun ch ->
                  match (cm.c_chunks.(ch), c.keys.(ch)) with
                  | Some ck, Some key ->
                      Some { key; offset = ck.ck_offset; length = ck.ck_length }
                  | _ -> None)
                ch_ids
            in
            (r_pg_items, ch_ids, r_ch_items))
    | None -> ([], [], [])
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
    dedup
      (page_items @ map_items @ routing_page_items @ routing_items @ dem_items
     @ dem_pages)
  in
  let sum l = List.fold_left (fun a it -> a +. float it.length) 0. l in
  let f = m.frame in
  let lon x = Mercator.lon_of_x (x +. f.origin_x)
  and lat y = Mercator.lat_of_y (y +. f.origin_y) in
  {
    pages = ps;
    chunks = map_chunks;
    page_items;
    map_items;
    map_parts = m.data_parts;
    routing_page_items;
    routing_items;
    routing_pages = r_pages;
    routing_chunks;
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
let requests store ?(parts = [||]) ~seen ~url ~gap items =
  Chunk_policy.coalesce ~parts ~max_length:!range_max
    ~max_gap:(min gap (!range_max / 4))
    (List.filter_map
       (fun it ->
         if Store.has store it.key || String_tbl.mem seen it.key then None
         else (
           String_tbl.add seen it.key ();
           Some (it.offset, it.length, it)))
       items)
  |> List.map (fun (r : item Chunk_policy.range) ->
      let part, part_base = Parts.of_offset parts r.first in
      let url = Parts.part_url url part in
      let r =
        if part = 0 then r
        else
          {
            first = r.first -. part_base;
            last = r.last -. part_base;
            items =
              List.map
                (fun it -> { it with offset = it.offset -. part_base })
                r.items;
          }
      in
      (url, r))

let plan_keys p =
  let seen = String_tbl.create 64 in
  List.filter_map
    (fun (it : item) ->
      if String_tbl.mem seen it.key then None
      else (
        String_tbl.add seen it.key ();
        Some it.key))
    (p.page_items @ p.map_items @ p.routing_page_items @ p.routing_items
   @ p.dem_items @ p.dem_pages)

(* Where the files of a version of the map are fetched. *)
type sources = {
  data_url : string;
  index_url : string;
  routing : Routing.t option;
}

(* The requests for what is not stored, but the keys of [made]. *)
let whole_requests store p src ~made =
  let seen = String_tbl.create 64 in
  List.iter (fun k -> String_tbl.replace seen k ()) made;
  requests store ~seen ~url:src.index_url ~gap:4096 p.page_items
  @ requests store ~parts:p.map_parts ~seen ~url:src.data_url ~gap:(32 * 1024)
      p.map_items
  @ List.concat_map
      (fun (url, items) -> requests store ~seen ~url ~gap:0 items)
      p.dem_sources
  @
  match Option.bind src.routing Routing.cells with
  | Some c ->
      requests store ~seen ~url:c.index_url ~gap:4096 p.routing_page_items
      @ requests store ~parts:c.manifest.c_chunk_parts ~seen ~url:c.chunks_url
          ~gap:16384 p.routing_items
  | None -> []

let range_bytes (r : item Chunk_policy.range) = r.last -. r.first +. 1.
let requests_bytes l = List.fold_left (fun n (_, r) -> n +. range_bytes r) 0. l

(* What {!download} fetches: the patches, the chunks without, and what lies between
   those fetched together. *)
let fetch_bytes store p src ~jobs =
  Patches.bytes jobs
  +. requests_bytes (whole_requests store p src ~made:(Patches.keys jobs))

(* The chunks of [jobs] are made from their patches first, then what is missing is
   fetched whole. [progress] is given the bytes fetched and to fetch in all: more than
   announced only if patches fail; it stops there if this total is not [allowed].
   [commit ~tag] records what was downloaded, once all of it is stored. *)
let download ?(allowed = fun _ -> true) store p src ~name ~jobs ~commit
    ~progress =
  let t0 = now () in
  let tag = Printf.sprintf "download-%s-%.0f" name t0 in
  let keys = plan_keys p in
  let done_bytes = ref 0. and fetched = ref 0. in
  (* [aborted]: by a failure too. *)
  let aborted = ref false and cancelled = ref false and next_job = ref 0 in
  let active : (int * (unit -> unit)) list ref = ref [] in
  let start abort =
    let jid = !next_job in
    incr next_job;
    active := (jid, abort) :: !active;
    fun () -> active := List.filter (fun (id, _) -> id <> jid) !active
  in
  let abort_all () =
    aborted := true;
    let live = !active in
    active := [];
    List.iter (fun (_, f) -> f ()) live
  in
  let make_chunks () =
    if Patches.is_empty jobs || !aborted then Promise.resolve []
    else
      let total = fetch_bytes store p src ~jobs in
      let r =
        Patches.run store jobs ~progress:(fun d ->
            if not !aborted then progress d total)
      in
      let drop = start r.abort in
      r.result
      |> Promise.then_ (fun (r : Patches.result) ->
          drop ();
          fetched := r.received;
          done_bytes := Patches.bytes jobs;
          match r.lost with
          | Some e -> reject_msg e
          | None -> Promise.resolve r.made)
  in
  (* Built after Store.pin so every prior eviction event is reflected in Store.has
     and pinned entries cannot be evicted before commit. *)
  let fetch_whole made =
    let requests = whole_requests store p src ~made in
    let total = !done_bytes +. requests_bytes requests in
    (if allowed total then pool ~aborted 4
     else fun _ -> reject_msg "more to fetch than announced")
      (List.map
         (fun (url, (r : item Chunk_policy.range)) () ->
           if !aborted then Promise.resolve ()
           else
             let items =
               List.map (fun it -> (it.key, it.offset, it.length)) r.items
             in
             let req, abort =
               Store.fetch store ~url ~first:r.first ~last:r.last items
             in
             let drop = start abort in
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
                      match
                        List.find_opt
                          (fun (_, b) -> Option.is_none b)
                          res.chunks
                      with
                      | Some (k, _) ->
                          abort_all ();
                          reject_msg
                            (Printf.sprintf
                               "%s: chunk %s differs from its manifest \
                                (rebuilt on the server: reload)"
                               url k)
                      | None ->
                          done_bytes := !done_bytes +. range_bytes r;
                          progress !done_bytes total;
                          Promise.resolve ()
                    end))
         requests)
  in
  let p_done =
    Store.pin store ~tag (keys @ Patches.references jobs)
    |> Promise.then_ make_chunks |> Promise.then_ fetch_whole
    |> Promise.then_ (fun () ->
        if !aborted then reject_msg "cancelled" else Store.idle store)
    |> Promise.then_ (fun () ->
        if !aborted then reject_msg "cancelled" else commit ~tag)
    |> Promise.then_ (function
      | Ok () -> Promise.resolve (Ok (!fetched, now () -. t0))
      | Error e -> Store.unpin store ~tag |> Promise.map (fun () -> Error e))
    |> Promise.catch (fun e ->
        abort_all ();
        Store.unpin store ~tag
        |> Promise.catch (fun _ -> Promise.resolve ())
        |> Promise.map (fun () ->
            if !cancelled then Error "cancelled" else Error (error_text e)))
  in
  let cancel () =
    cancelled := true;
    abort_all ()
  in
  (p_done, cancel)

(* What several regions need, each thing once ({!download} sees to it). *)
let merge store plans =
  let all f = List.concat_map f plans in
  let seen = String_tbl.create 256 and missing = ref 0. in
  List.iter
    (fun (it : item) ->
      if not (String_tbl.mem seen it.key) then begin
        String_tbl.add seen it.key ();
        if not (Store.has store it.key) then
          missing := !missing +. float it.length
      end)
    (all (fun p ->
         p.page_items @ p.map_items @ p.routing_page_items @ p.routing_items
         @ p.dem_items @ p.dem_pages));
  match plans with
  | [] -> invalid_arg "Offline.merge"
  | first :: _ ->
      {
        first with
        pages = all (fun p -> p.pages);
        chunks = all (fun p -> p.chunks);
        page_items = all (fun p -> p.page_items);
        map_items = all (fun p -> p.map_items);
        routing_page_items = all (fun p -> p.routing_page_items);
        routing_items = all (fun p -> p.routing_items);
        routing_pages = all (fun p -> p.routing_pages);
        routing_chunks = all (fun p -> p.routing_chunks);
        dem_sources = all (fun p -> p.dem_sources);
        dem_items = all (fun p -> p.dem_items);
        dem_pages = all (fun p -> p.dem_pages);
        missing = !missing;
      }

(* A version of the map and its routing (URL, manifest, identity), to plan with: the
   page's, or another one opened aside. *)
type version = {
  v_buf : Typed_array.arrayBuffer Js.t;
  v_id : string;
  v_pages : Map_pages.t;
  v_routing :
    (string * Typed_array.arrayBuffer Js.t * string * Routing.t) option;
  v_page : bool;  (** The page's. *)
  v_patches : Patches.t option;
      (** To it from the version of the regions, if the server has them. *)
  v_routing_patches : Patches.t option;  (** The same for the routing. *)
}

(* ---- Updates without the user ---- *)

(* The tab updating by itself holds [auto_lock]; a page downloading on demand holds
   [download_lock], shared, then takes the other one over. Whichever comes first, either
   the first sees the second lock, or it loses its own. *)
let auto_lock = "osm-ng-auto-update"
let download_lock = "osm-ng-download"

(* Runs [f] if no other tab is updating or downloading; [None] otherwise. [stolen]: a tab
   now downloads on demand. *)
let alone_updating ~stolen (f : unit -> 'a Promise.t) : 'a option Promise.t =
  let result = ref None in
  let run () =
    f () |> Promise.map (fun x -> result := Some x) |> Promise.to_any
  in
  let p : Js.Unsafe.any Promise.t =
    Promise.of_any
      (Js.Unsafe.fun_call
         (Js.Unsafe.js_expr
            {|(function (mine, other, run, stolen) {
                var running = null;
                return navigator.locks.request(mine, { ifAvailable: true }, function (lock) {
                  return lock && navigator.locks.query().then(function (q) {
                    if (!q.held.some(function (l) { return l.name === other; })) return (running = run());
                  });
                }).catch(function (e) {
                  if (!running) return null;
                  stolen();
                  return running;
                }); })|})
         [|
           inj (Js.string auto_lock);
           inj (Js.string download_lock);
           inj (Js.wrap_callback run);
           inj (Js.wrap_callback stolen);
         |])
  in
  Promise.map (fun _ -> !result) p

(* A download on demand: the automatic update of any tab stops. The JavaScript function to
   call at its end (an OCaml one does not go through a promise). *)
let hold_download () : Js.Unsafe.any Promise.t =
  Promise.of_any
    (Js.Unsafe.fun_call
       (Js.Unsafe.js_expr
          {|(function (mine, other) {
              if (!navigator.locks) return Promise.resolve(function () {});
              return new Promise(function (resolve) {
                navigator.locks.request(mine, { mode: 'shared' }, function () {
                  return new Promise(function (release) {
                    function go() { resolve(release); }
                    navigator.locks.request(other, { steal: true }, function () {}).then(go, go);
                  });
                }).catch(function () { resolve(function () {}); });
              }); })|})
       [| inj (Js.string download_lock); inj (Js.string auto_lock) |])

(* Without locks, two tabs could fetch the same, and the store does not know when to remove
   the version before. *)
let auto_possible () =
  Js.to_bool
    (Js.Unsafe.js_expr "Boolean(navigator.locks && navigator.onLine !== false)")

(* The connection, as far as the browser tells: not in Safari nor Firefox, and no type on
   a computer. *)
let connection () : Js.Unsafe.any option =
  let c =
    Js.Unsafe.get (Js.Unsafe.get Js.Unsafe.global "navigator") "connection"
  in
  if Js.Unsafe.equals c Js.null then None else Some c

let connection_type () =
  Option.bind (connection ()) (fun c ->
      let t : Js.js_string Js.t Js.optdef = Js.Unsafe.get c "type" in
      Option.map Js.to_string (Js.Optdef.to_option t))

let saves_data () =
  Js.to_bool
    (Js.Unsafe.js_expr
       "Boolean(navigator.connection && navigator.connection.saveData)")

(* The settings of the updates, of the drawer: kept for this page when the browser stores
   nothing. *)
let auto_key = "osm-ng:auto-update"
let auto_mobile_key = "osm-ng:auto-update-mobile"

let stored_setting key ~default =
  let v : Js.js_string Js.t Js.opt =
    Js.Unsafe.fun_call
      (Js.Unsafe.js_expr
         "(function (k) { try { return localStorage.getItem(k); } catch (e) { \
          return null; } })")
      [| inj (Js.string key) |]
  in
  Js.Opt.case v (fun () -> default) (fun v -> String.equal (Js.to_string v) "1")

let store_setting key on =
  ignore
    (Js.Unsafe.fun_call
       (Js.Unsafe.js_expr
          "(function (k, v) { try { localStorage.setItem(k, v); } catch (e) {} \
           })")
       [| inj (Js.string key); inj (Js.string (if on then "1" else "0")) |]
      : Js.Unsafe.any)

let auto_wanted = ref (stored_setting auto_key ~default:true)
let auto_mobile = ref (stored_setting auto_mobile_key ~default:false)

(* The limit now: the connection and the settings may change at any time. *)
let auto_limit_now () =
  if (not !auto_wanted) || saves_data () then 0.
  else if
    Option.equal String.equal (connection_type ()) (Some "cellular")
    && not !auto_mobile
  then Float.min !auto_limit !auto_limit_mobile
  else !auto_limit

let page_hidden () =
  Js.to_bool (Js.Unsafe.get Dom_html.document (Js.string "hidden"))

type fallback = {
  needs : unit -> [ `Nothing | `View | `Route of (float * float) list ];
  switch : unit -> unit;
}

(* ---- Named administrative regions (regions.json) ---- *)

type named_region = {
  id : int;
  name : string;
  level : int;
  frame_box : float * float * float * float;
  rings : (float * float) array list;  (** In frame coordinates. *)
}

type saved_region = {
  s_name : string;
  s_bytes : float;
  s_box : float array;
  s_map : string;  (** URLs, absolute; [""]: no routing. *)
  s_routing : string;
  s_version : string;  (** Identities of their manifests. *)
  s_routing_version : string;
  s_complete : bool;
      (** Known to be whole in this version (older stores do not say). *)
}

let clamp_lat lat = Float.min 85.05112878 (Float.max (-85.05112878) lat)

let is_array (v : Js.Unsafe.any) =
  Js.to_bool (Js.Unsafe.fun_call (Js.Unsafe.js_expr "Array.isArray") [| v |])

let parse_regions ~(frame : Map_pack.frame) (raw : Js.Unsafe.any) :
    named_region list =
  let arr_any : Js.Unsafe.any = Js.Unsafe.get raw (Js.string "regions") in
  if not (is_array arr_any) then []
  else
    let arr : Js.Unsafe.any Js.js_array Js.t = Js.Unsafe.coerce arr_any in
    let n = arr##.length in
    let out = ref [] in
    for i = 0 to n - 1 do
      Js.Optdef.iter (Js.array_get arr i) (fun obj ->
          let id =
            int_of_float
              (Js.float_of_number
                 (Js.Unsafe.coerce (Js.Unsafe.get obj (Js.string "id"))))
          and name =
            Js.to_string
              (Js.Unsafe.coerce (Js.Unsafe.get obj (Js.string "name")))
          and level =
            int_of_float
              (Js.float_of_number
                 (Js.Unsafe.coerce (Js.Unsafe.get obj (Js.string "level"))))
          and box_js : Js.number Js.t Js.js_array Js.t =
            Js.Unsafe.get obj (Js.string "box")
          and rings_js :
              Js.number Js.t Js.js_array Js.t Js.js_array Js.t Js.js_array Js.t
              =
            Js.Unsafe.get obj (Js.string "rings")
          in
          let fget a k =
            Js.float_of_number
              (Js.Optdef.get (Js.array_get a k) (fun () ->
                   Js.number_of_float 0.))
          in
          let min_lon = fget box_js 0
          and min_lat = fget box_js 1
          and max_lon = fget box_js 2
          and max_lat = fget box_js 3 in
          let fx0 = Mercator.x_of_lon min_lon -. frame.origin_x
          and fy0 = Mercator.y_of_lat (clamp_lat min_lat) -. frame.origin_y
          and fx1 = Mercator.x_of_lon max_lon -. frame.origin_x
          and fy1 = Mercator.y_of_lat (clamp_lat max_lat) -. frame.origin_y in
          let rings = ref [] in
          for r = 0 to rings_js##.length - 1 do
            Js.Optdef.iter (Js.array_get rings_js r) (fun ring_js ->
                let len = ring_js##.length in
                if len >= 3 then
                  let pts =
                    Array.init len (fun k ->
                        let pt =
                          Js.Optdef.get (Js.array_get ring_js k) (fun () ->
                              Js.array [||])
                        in
                        let lon = fget pt 0 and lat = fget pt 1 in
                        ( Mercator.x_of_lon lon -. frame.origin_x,
                          Mercator.y_of_lat (clamp_lat lat) -. frame.origin_y ))
                  in
                  rings := pts :: !rings)
          done;
          if not (List.is_empty !rings) then
            out :=
              {
                id;
                name;
                level;
                frame_box = (fx0, fy0, fx1, fy1);
                rings = List.rev !rings;
              }
              :: !out)
    done;
    List.rev !out

let fetch_regions ~(frame : Map_pack.frame) ~map_url =
  let url = Filename.remove_extension map_url ^ ".regions.json" in
  Fetch.fetch (Js.string url)
  |> Promise.then_ (fun (r : Fetch.response Js.t) ->
      if Js.to_bool r##.ok then begin
        (* The outlines of the regions kept are needed offline too. *)
        add_shell_urls
          (inj
             (Js.array
                [| (Js.Unsafe.get r (Js.string "url") : Js.js_string Js.t) |]));
        (Js.Unsafe.meth_call r "json" [||] : Js.Unsafe.any Promise.t)
        |> Promise.map (fun raw -> try parse_regions ~frame raw with _ -> [])
      end
      else Promise.resolve [])
  |> Promise.catch (fun _ -> Promise.resolve [])

let parse_saved_regions (d : Js.Unsafe.any) : saved_region list =
  let arr_any : Js.Unsafe.any = Js.Unsafe.get d (Js.string "regions") in
  let out = ref [] in
  if is_array arr_any then begin
    let arr : Js.Unsafe.any Js.js_array Js.t = Js.Unsafe.coerce arr_any in
    for i = 0 to arr##.length - 1 do
      Js.Optdef.iter (Js.array_get arr i) (fun o ->
          let s_name =
            Js.to_string (Js.Unsafe.coerce (Js.Unsafe.get o (Js.string "name")))
          and s_bytes =
            Js.float_of_number
              (Js.Unsafe.coerce (Js.Unsafe.get o (Js.string "bytes")))
          and box_any : Js.Unsafe.any = Js.Unsafe.get o (Js.string "box") in
          let s_box =
            if is_array box_any then
              let box_js : Js.number Js.t Js.js_array Js.t =
                Js.Unsafe.coerce box_any
              in
              if box_js##.length = 4 then
                Array.init 4 (fun k ->
                    Js.float_of_number
                      (Js.Optdef.get (Js.array_get box_js k) (fun () ->
                           Js.number_of_float 0.)))
              else [||]
            else [||]
          in
          let text name =
            Js.to_string (Js.Unsafe.coerce (Js.Unsafe.get o (Js.string name)))
          in
          out :=
            {
              s_name;
              s_bytes;
              s_box;
              s_map = text "map";
              s_routing = text "routing";
              s_version = text "version";
              s_routing_version = text "routingVersion";
              s_complete = Js.to_bool (Js.Unsafe.get o (Js.string "complete"));
            }
            :: !out)
    done
  end;
  List.rev !out

(* Without accents, case or punctuation, a space before each word. *)
let fold s =
  Js.to_string
    (Js.Unsafe.fun_call
       (Js.Unsafe.js_expr
          {|(function (s) {
              s = s.normalize('NFD').replace(/\p{M}/gu, '').toLowerCase()
                .replace(/[^\p{L}\p{N}]+/gu, ' ').trim();
              return s && ' ' + s; })|})
       [| inj (Js.string s) |])

(* Whether a word of [name] starts with [text]. *)
let has_word name text =
  let n = String.length name and k = String.length text in
  let rec at i =
    i + k <= n && (String.equal (String.sub name i k) text || at (i + 1))
  in
  at 0

let intro_key = "osm-ng:offline-intro"

let intro_dismissed () =
  Js.to_bool
    (Js.Unsafe.fun_call
       (Js.Unsafe.js_expr
          "(function (k) { try { return localStorage.getItem(k) === '0'; } \
           catch (e) { return false; } })")
       [| inj (Js.string intro_key) |])

let dismiss_intro () =
  ignore
    (Js.Unsafe.fun_call
       (Js.Unsafe.js_expr
          "(function (k) { try { localStorage.setItem(k, '0'); } catch (e) {} \
           })")
       [| inj (Js.string intro_key) |]
      : Js.Unsafe.any)

let svg_download =
  {|<svg viewBox="0 0 24 24" fill="none" stroke="currentColor" stroke-width="2" stroke-linecap="round" stroke-linejoin="round"><path d="M21 15v4a2 2 0 0 1-2 2H5a2 2 0 0 1-2-2v-4"/><polyline points="7 10 12 15 17 10"/><line x1="12" y1="15" x2="12" y2="3"/></svg>|}

let install_regions ?container ?(on_focus = ignore) ?(on_toast = ignore)
    ?fallback ?(idle = fun () -> true) ~cam ~overlay ~map_url ~data_url
    ~open_routing pages ~routing ~dem () =
  match !store with
  | None -> (ignore, ignore, fun () -> "")
  | Some store -> (
      let m = Map_pages.manifest pages in
      let index_url =
        Filename.concat (Filename.dirname map_url) m.paging.index
      in
      let page_version () =
        let v_routing =
          match (routing (), !routing_url) with
          | Some r, Some u ->
              Option.map
                (fun (m : Store.manifest) -> (u, m.buf, m.identity, r))
                (String_tbl.find_opt manifests u)
          | _ -> None
        in
        {
          v_buf = (String_tbl.find manifests map_url).buf;
          v_id = identity map_url;
          v_pages = pages;
          v_routing;
          v_page = true;
          v_patches = None;
          v_routing_patches = None;
        }
      in
      (* The regions downloaded are recorded with the version they are of, those [known]
         before only if they were not removed meanwhile. *)
      let commit ?(known = []) v regions ~tag =
        Store.commit_regions store ~tag ~current:v.v_page
          {
            map = (map_url, v.v_buf);
            routing = Option.map (fun (u, b, _, _) -> (u, b)) v.v_routing;
          }
          (List.map
             (fun (name, (p : plan)) ->
               {
                 Store.name;
                 box = p.box;
                 bytes = p.bytes;
                 keys = plan_keys p;
                 update = List.exists (String.equal name) known;
               })
             regions)
      in
      let sources_here () = { data_url; index_url; routing = routing () } in
      (* Of the page's version. *)
      let download_here p ~name ~progress =
        let v = page_version () in
        download store p (sources_here ()) ~name ~jobs:Patches.nothing
          ~commit:(commit v [ (name, p) ])
          ~progress
      in
      let document = Dom_html.document in
      (* Hidden compatibility panel for web/test/offline.mjs. *)
      let panel = Dom_html.createDiv document in
      panel##.id := Js.string "offline";
      panel##.style##.display := Js.string "none";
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
            |> Promise.then_ (fun p ->
                (* The pages just loaded may still be on their way to the store. *)
                Store.idle store |> Promise.map (fun () -> p))
            |> Promise.map (fun p ->
                current := Some p;
                (* As the progress counts them. *)
                let total =
                  fetch_bytes store p (sources_here ()) ~jobs:Patches.nothing
                in
                set_text
                  (Printf.sprintf
                     "%d map + %d routing%s chunks · %.1f MB to download (%.1f \
                      MB in all)"
                     (List.length p.map_items)
                     (List.length p.routing_items)
                     (if Option.is_some dem then
                        Printf.sprintf " + %d terrain" (List.length p.dem_items)
                      else "")
                     (mb total) (mb p.bytes));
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
              let dl, _abort =
                download_here p ~name ~progress:(fun d total ->
                    set_text
                      (Printf.sprintf "downloading: %.1f / %.1f MB" (mb d)
                         (mb total)))
              in
              ignore
                (dl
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
      let host =
        match container with
        | Some el -> el
        | None -> (document##.body :> Dom.node Js.t)
      in
      Dom.appendChild host panel;

      (* ---- Named regions state, floating Download CTA, and Offline Maps drawer ---- *)
      let catalog : named_region list ref = ref [] in
      let saved : saved_region list ref = ref [] in
      let saved_names : unit String_tbl.t = String_tbl.create 16 in
      (* The outline of a named region; the box downloaded for any other. *)
      let show_saved () =
        Region_overlay.set_regions overlay
          (List.filter_map
             (fun sr ->
               match
                 List.find_opt
                   (fun (r : named_region) -> String.equal r.name sr.s_name)
                   !catalog
               with
               | Some r -> Some r.rings
               | None when Array.length sr.s_box = 4 ->
                   let x k = Mercator.x_of_lon sr.s_box.(k) -. m.frame.origin_x
                   and y k =
                     Mercator.y_of_lat (clamp_lat sr.s_box.(k))
                     -. m.frame.origin_y
                   in
                   Some [ [| (x 0, y 1); (x 2, y 1); (x 2, y 3); (x 0, y 3) |] ]
               | None -> None)
             !saved)
      in
      let total_bytes = ref 0. and pinned_bytes = ref 0. in
      let stats_known = ref false in
      (* The files of a version before are kept, for an open page. *)
      let kept = ref false in
      let active_dl : (string * string * (unit -> unit)) option ref =
        ref None
      in
      let drawer_open = ref false in
      (* [quiet]: the transfer in progress is an automatic update that the user has not
         asked for since. *)
      let quiet = ref false in
      let automatic : (float * float, string) result Promise.t option ref =
        ref None
      in
      let stop_automatic = ref ignore in
      (* Cancelled by the user: not again in this page. *)
      let auto_off = ref false in
      (* What the transfer in progress has still to fetch. *)
      let left_to_fetch = ref 0. in
      (* ---- The newest version for the regions ---- *)
      let here = Store.absolute map_url in
      let mine () = List.filter (fun sr -> String.equal sr.s_map here) !saved in
      let routing_id v =
        match v.v_routing with Some (_, _, id, _) -> id | None -> ""
      in
      let of_version v sr =
        String.equal sr.s_version v.v_id
        &&
        let id = routing_id v in
        String.equal id "" || String.equal id sr.s_routing_version
      in
      let named name =
        List.find_opt
          (fun (r : named_region) -> String.equal r.name name)
          !catalog
      in
      (* A saved region in frame [f]: its outline when it is known, its box. *)
      let area (f : Map_pack.frame) sr =
        match named sr.s_name with
        | Some r ->
            let dx = m.frame.origin_x -. f.origin_x
            and dy = m.frame.origin_y -. f.origin_y in
            let x0, y0, x1, y1 = r.frame_box in
            ( Some
                (List.map
                   (Array.map (fun (x, y) -> (x +. dx, y +. dy)))
                   r.rings),
              (x0 +. dx, y0 +. dy, x1 +. dx, y1 +. dy) )
        | None ->
            let x k = Mercator.x_of_lon sr.s_box.(k) -. f.origin_x
            and y k =
              Mercator.y_of_lat (clamp_lat sr.s_box.(k)) -. f.origin_y
            in
            (None, (x 0, Float.min (y 1) (y 3), x 2, Float.max (y 1) (y 3)))
      in
      let plan_region v sr =
        let rings, box = area (Map_pages.manifest v.v_pages).frame sr in
        plan_box store ?rings ?patches:v.v_patches
          ?routing_patches:v.v_routing_patches box v.v_pages
          (Option.map (fun (_, _, _, r) -> r) v.v_routing)
          dem
        |> Promise.map (fun p -> (sr.s_name, p))
      in
      let plan_regions v srs =
        let preload () =
          if Option.is_none v.v_patches && Option.is_none v.v_routing_patches
          then Promise.resolve ()
          else
            let m = Map_pages.manifest v.v_pages in
            let rt = Option.map (fun (_, _, _, r) -> r) v.v_routing in
            let areas = List.map (area m.frame) srs in
            let ps =
              List.concat_map
                (fun (_, (x0, y0, x1, y1)) ->
                  pages_of m
                    { Map_chunk.min_x = x0; min_y = y0; max_x = x1; max_y = y1 })
                areas
              |> List.sort_uniq compare
            in
            let r_pages =
              List.concat_map
                (fun (rings, box) -> routing_pages_of m ?rings box rt)
                areas
              |> List.sort_uniq compare
            in
            let missing_ps =
              List.filter (fun p -> not m.paging.loaded.(p)) ps
            in
            let missing_r =
              match Option.bind rt Routing.cells with
              | None -> []
              | Some c -> List.filter (fun pg -> not c.page_loaded.(pg)) r_pages
            in
            Patches.make_pages store
              ?map:(Option.map (fun t -> (t, missing_ps)) v.v_patches)
              ?routing:
                (Option.map (fun t -> (t, missing_r)) v.v_routing_patches)
              (fun () ->
                Promise.all
                  [
                    Map_pages.load v.v_pages ps;
                    (match (rt, r_pages) with
                    | Some r, _ :: _ -> Routing.fetch_pages r r_pages
                    | _ -> Promise.resolve ());
                  ]
                |> Promise.map ignore)
        in
        let rec go = function
          | [] -> Promise.resolve []
          | sr :: rest ->
              plan_region v sr
              |> Promise.then_ (fun p ->
                  go rest |> Promise.map (fun l -> p :: l))
        in
        preload () |> Promise.then_ (fun () -> go srs)
      in
      let open_version (buf, id) rt =
        let page = page_version () in
        let same_map = String.equal id page.v_id in
        match
          if same_map then pages
          else
            let m = Map_manifest.read (Pack_source.of_array_buffer buf) in
            Map_pages.create ~store m
              ~url:(Filename.concat (Filename.dirname map_url) m.paging.index)
        with
        | exception Container.Format_error e -> reject_msg (map_url ^ ": " ^ e)
        | v_pages ->
            (match (rt, page.v_routing) with
              | None, _ -> Promise.resolve (None, true)
              | Some (_, _, id), Some (_, _, id', _) when String.equal id id' ->
                  Promise.resolve (page.v_routing, true)
              | Some (u, b, id), _ ->
                  open_routing ~url:u b
                  |> Promise.map (fun r -> (Some (u, b, id, r), false)))
            |> Promise.map (fun (v_routing, same) ->
                {
                  v_buf = buf;
                  v_id = id;
                  v_pages;
                  v_routing;
                  v_page = same_map && same;
                  v_patches = None;
                  v_routing_patches = None;
                })
      in
      (* The server's version now. *)
      let newest_version () =
        let get url =
          fetch_network url
          |> Promise.then_ (fun buf ->
              Store.keep_aside store ~url buf
              |> Promise.map (fun id -> (buf, id)))
        in
        let rurl =
          match
            List.find_opt
              (fun sr -> not (String.equal sr.s_routing ""))
              (mine ())
          with
          | Some sr -> Some sr.s_routing
          | None ->
              Option.map (fun (u, _, _, _) -> u) (page_version ()).v_routing
        in
        get map_url
        |> Promise.then_ (fun map ->
            match rurl with
            | None -> open_version map None
            | Some u ->
                get u
                |> Promise.then_ (fun (b, id) ->
                    open_version map (Some (u, b, id))))
        |> Promise.then_ (fun v ->
            let find_routing =
              match v.v_routing with
              | None -> Promise.resolve None
              | Some (_, _, identity, r) -> (
                  match Routing.cells r with
                  | None -> Promise.resolve None
                  | Some c ->
                      Patches.find_routing store ~map_url
                        ~chunks_url:c.chunks_url ~identity c.manifest)
            in
            Patches.find store ~map_url ~identity:v.v_id
              (Map_pages.manifest v.v_pages)
            |> Promise.then_ (fun v_patches ->
                find_routing
                |> Promise.map (fun v_routing_patches ->
                    { v with v_patches; v_routing_patches }))
            |> Promise.catch (fun e ->
                (match v.v_routing with
                | Some (_, _, _, r)
                  when not
                         (Option.fold ~none:false
                            ~some:(fun own -> own == r)
                            (routing ())) ->
                    Routing.close r
                | _ -> ());
                Promise.reject e))
      in
      let close_version v =
        match v.v_routing with
        | Some (_, _, _, r)
          when not
                 (Option.fold ~none:false
                    ~some:(fun own -> own == r)
                    (routing ())) ->
            Routing.close r
        | _ -> ()
      in
      let sources v =
        let vm = Map_pages.manifest v.v_pages in
        let dir = Filename.dirname map_url in
        {
          data_url = Filename.concat dir vm.data;
          index_url = Filename.concat dir vm.paging.index;
          routing = Option.map (fun (_, _, _, r) -> r) v.v_routing;
        }
      in
      (* What the regions planned in a version need, the patches to use for it, and the
         bytes to fetch. *)
      let to_fetch v plans =
        let p = merge store (List.map snd plans) in
        (* The pages just loaded may still be on their way to the store. *)
        Store.idle store
        |> Promise.then_ (fun () ->
            let jobs patches ~chunks ~pages =
              match patches with
              | None -> Promise.resolve Patches.nothing
              | Some t -> Patches.plan t ~chunks ~pages
            in
            let map_p = jobs v.v_patches ~chunks:p.chunks ~pages:p.pages
            and route_p =
              jobs v.v_routing_patches ~chunks:p.routing_chunks
                ~pages:p.routing_pages
            in
            map_p
            |> Promise.then_ (fun l -> route_p |> Promise.map (Patches.both l)))
        |> Promise.map (fun jobs ->
            (p, jobs, fetch_bytes store p (sources v) ~jobs))
      in
      (* Fetches it, then has the regions all change to this version at once. *)
      let download_all ~allowed v plans (p, jobs, _) ~name ~progress =
        if not v.v_page then
          Store.add_held_keys store ~url:map_url (plan_keys p);
        let known = List.map (fun sr -> sr.s_name) (mine ()) in
        let vm = Map_pages.manifest v.v_pages in
        let dir = Filename.dirname map_url in
        let icons =
          if v.v_page || not (Map_manifest.has_icons_file vm) then
            Promise.resolve ()
          else cache_shell_url (Filename.concat dir vm.extras.icons_file)
        in
        download ~allowed store p (sources v) ~name ~jobs
          ~commit:(fun ~tag ->
            Promise.then_ (fun () -> commit ~known v plans ~tag) icons)
          ~progress
      in
      (* The regions to change to the server's version, and the bytes to fetch. *)
      let update : (version * (string * plan) list * float) option ref =
        ref None
      in
      let set_update u =
        Option.iter (fun (v, _, _) -> close_version v) !update;
        update := u
      in
      let finding : bool Promise.t option ref = ref None in
      (* The version whose update was above the limit, and its bytes: the limit may be
         another one later. *)
      let refused = ref ("", 0.) in
      let version_id v = v.v_id ^ routing_id v in
      let is_refused v =
        let id, bytes = !refused in
        String.equal id (version_id v) && bytes >. auto_limit_now ()
      in
      let last_cta_key = ref "" in

      (* Floating Download <Region> pill at top-center *)
      let cta = Dom_html.createDiv document in
      cta##.id := Js.string "region-cta";
      let cta_btn = Dom_html.createButton document in
      cta_btn##.id := Js.string "region-cta-btn";
      let cta_cancel = Dom_html.createButton document in
      cta_cancel##.id := Js.string "region-cta-cancel";
      cta_cancel##.textContent := Js.some (Js.string "×");
      cta_cancel##.title := Js.string (Tr.s "Cancel download");
      cta_cancel##setAttribute (Js.string "aria-label")
        (Js.string (Tr.s "Close"));
      Dom.appendChild cta cta_btn;
      Dom.appendChild cta cta_cancel;
      Dom.appendChild document##.body cta;

      (* Dedicated Offline Maps & cache drawer *)
      let backdrop = Dom_html.createDiv document in
      backdrop##.id := Js.string "offline-backdrop";
      let drawer = Dom_html.createDiv document in
      drawer##.id := Js.string "offline-drawer";
      let head = Dom_html.createDiv document in
      head##.className := Js.string "drawer-head";
      let htitle = Dom_html.createDiv document in
      htitle##.className := Js.string "drawer-title";
      htitle##.textContent := Js.some (Js.string (Tr.s "Offline maps"));
      let hclose = Dom_html.createButton document in
      hclose##.className := Js.string "drawer-close";
      hclose##.textContent := Js.some (Js.string "×");
      hclose##setAttribute (Js.string "aria-label") (Js.string (Tr.s "Close"));
      Dom.appendChild head htitle;
      Dom.appendChild head hclose;
      let storage_bar = Dom_html.createDiv document in
      storage_bar##.className := Js.string "drawer-storage";
      let storage_text = Dom_html.createSpan document in
      let clear_btn = Dom_html.createButton document in
      clear_btn##.id := Js.string "btn-clear-cache";
      clear_btn##.textContent := Js.some (Js.string (Tr.s "Clear cache"));
      Dom.appendChild storage_bar storage_text;
      Dom.appendChild storage_bar clear_btn;
      let body = Dom_html.createDiv document in
      body##.className := Js.string "drawer-body";
      Dom.appendChild drawer head;
      Dom.appendChild drawer storage_bar;
      Dom.appendChild drawer body;
      (* What is in view, what is downloaded, and a search for the rest: there may be
         thousands of regions. The field stays as the rest is redrawn. *)
      let part () =
        let d = Dom_html.createDiv document in
        Dom.appendChild body d;
        d
      in
      let here_box = part () in
      let saved_box = part () in
      (* The settings of the updates: not drawn again, for the focus. *)
      let settings_box = part () in
      let setting ~id ~label =
        let btn = Dom_html.createButton document in
        btn##.id := Js.string id;
        let text = Dom_html.createSpan document in
        let name = Dom_html.createDiv document
        and detail = Dom_html.createDiv document in
        name##.textContent := Js.some (Js.string label);
        detail##.className := Js.string "region-sub";
        Dom.appendChild text name;
        Dom.appendChild text detail;
        let pill = Dom_html.createSpan document in
        pill##.className := Js.string "toggle-pill";
        Dom.appendChild btn text;
        Dom.appendChild btn pill;
        Dom.appendChild settings_box btn;
        let set ~on ~detail:d =
          btn##.className :=
            Js.string (if on then "toggle-btn active" else "toggle-btn");
          btn##setAttribute (Js.string "aria-pressed")
            (Js.string (string_of_bool on));
          detail##.textContent := Js.some (Js.string d)
        in
        (btn, set)
      in
      let auto_btn, set_auto_btn =
        setting ~id:"auto-update" ~label:(Tr.s "Update automatically")
      in
      let mobile_btn, set_mobile_btn =
        setting ~id:"auto-update-mobile"
          ~label:(Tr.s "Large updates over mobile data")
      in
      let show_settings () =
        let size x = Tr.num (Printf.sprintf "%g" (mb x)) in
        show settings_box (not (List.is_empty (mine ())));
        set_auto_btn ~on:!auto_wanted
          ~detail:(Tr.f "Up to %s MB" [ size !auto_limit ]);
        show mobile_btn (!auto_wanted && Option.is_some (connection_type ()));
        set_mobile_btn ~on:!auto_mobile
          ~detail:
            (Tr.f "Up to %s MB instead of %s"
               [ size !auto_limit; size !auto_limit_mobile ])
      in
      let filter_title = part () in
      filter_title##.className := Js.string "drawer-section";
      filter_title##.textContent := Js.some (Js.string (Tr.s "Elsewhere"));
      let filter = Dom_html.createInput ~_type:(Js.string "search") document in
      filter##.id := Js.string "region-filter";
      filter##setAttribute (Js.string "placeholder")
        (Js.string (Tr.s "Search a region…"));
      filter##setAttribute (Js.string "aria-label")
        (Js.string (Tr.s "Search a region"));
      filter##setAttribute (Js.string "autocomplete") (Js.string "off");
      Dom.appendChild body filter;
      let found_box = part () in
      Dom.appendChild document##.body backdrop;
      Dom.appendChild document##.body drawer;

      (* The regions at the middle of the view. *)
      let covering () =
        let cx = cam.cx and cy = cam.cy in
        List.filter
          (fun r ->
            let x0, y0, x1, y1 = r.frame_box in
            cx >=. x0 && cx <=. x1 && cy >=. y0 && cy <=. y1
            && point_in_rings cx cy r.rings)
          !catalog
      in
      let is_saved r = String_tbl.mem saved_names r.name in
      (* The size that suits the zoom first. *)
      let by_zoom l =
        let want_fine = cam.zoom >=. 10.5 in
        List.sort
          (fun a b ->
            if want_fine then Int.compare b.level a.level
            else Int.compare a.level b.level)
          l
      in
      (* The suggestion at the top of the map only introduces the feature: a few seconds
         a visit, until something is downloaded or it is dismissed. The menu has it
         always. *)
      let intro = ref (if intro_dismissed () then `Over else `Waiting) in
      let suggested_region () =
        if (not !stats_known) || !intro == `Over || not (List.is_empty !saved)
        then None
        else
          match covering () with
          | [] -> None
          | covering ->
              (* If any covering region (either this department or its enclosing
               parent region, e.g. Île-de-France) is already saved, hide CTA. *)
              if
                List.exists
                  (fun r -> String_tbl.mem saved_names r.name)
                  covering
              then None
              else List.nth_opt (by_zoom covering) 0
      in

      let current_target : named_region option ref = ref None in

      (* A row of the drawer, and where its buttons go. *)
      let new_row name detail =
        let div cls =
          let d = Dom_html.createDiv document in
          d##.className := Js.string cls;
          d
        in
        let row = div "region-row" and info = div "region-info" in
        let nm = div "region-name" and sub = div "region-sub" in
        let acts = div "region-actions" in
        nm##.textContent := Js.some (Js.string name);
        sub##.textContent := Js.some (Js.string detail);
        Dom.appendChild info nm;
        Dom.appendChild info sub;
        Dom.appendChild row info;
        Dom.appendChild row acts;
        (row, acts)
      in
      let add_progress acts status abort =
        let prog = Dom_html.createSpan document in
        prog##.className := Js.string "region-progress";
        (* The figures alone: the name is beside. *)
        let figures =
          match String.rindex_opt status '\xb7' with
          | Some i ->
              String.trim
                (String.sub status (i + 1) (String.length status - i - 1))
          | None -> "…"
        in
        prog##.textContent := Js.some (Js.string figures);
        let cb = button (Tr.s "Cancel") in
        on cb abort;
        Dom.appendChild acts prog;
        Dom.appendChild acts cb
      in

      let rec refresh_cta () =
        match !active_dl with
        | Some (name, status, _) when not !quiet ->
            let key = "dl:" ^ name ^ ":" ^ status in
            if not (String.equal key !last_cta_key) then begin
              last_cta_key := key;
              cta##.className := Js.string "visible downloading";
              cta_btn##.innerHTML := Js.string "";
              let sp = Dom_html.createSpan document in
              sp##.textContent := Js.some (Js.string status);
              Dom.appendChild cta_btn sp;
              cta_cancel##.title := Js.string (Tr.s "Cancel download")
            end
        | _ -> (
            match suggested_region () with
            | None ->
                current_target := None;
                if not (String.equal "" !last_cta_key) then begin
                  last_cta_key := "";
                  cta##.className := Js.string ""
                end
            | Some r ->
                current_target := Some r;
                if !intro == `Waiting then begin
                  intro := `Shown;
                  ignore
                    (Dom_html.window##setTimeout
                       (Js.wrap_callback (fun () ->
                            intro := `Over;
                            refresh_cta ()))
                       (Js.float 12_000.))
                end;
                let key = "sug:" ^ r.name in
                if not (String.equal key !last_cta_key) then begin
                  last_cta_key := key;
                  cta##.className := Js.string "visible";
                  cta_btn##.innerHTML := Js.string svg_download;
                  let sp = Dom_html.createSpan document in
                  sp##.textContent :=
                    Js.some (Js.string (Tr.f "Download %s" [ r.name ]));
                  Dom.appendChild cta_btn sp;
                  cta_cancel##.title := Js.string (Tr.s "Do not suggest again")
                end)
      and refresh_drawer () =
        if !drawer_open then begin
          let cache_b = Float.max 0. (!total_bytes -. !pinned_bytes) in
          storage_text##.textContent :=
            Js.some
              (Js.string
                 (Tr.f "Saved: %s MB · Cache: %s MB"
                    [ mb_text (mb !pinned_bytes); mb_text (mb cache_b) ]));
          clear_btn##.disabled := Js.bool (cache_b <. 1024.);
          here_box##.innerHTML := Js.string "";
          saved_box##.innerHTML := Js.string "";
          show_settings ();
          found_box##.innerHTML := Js.string "";
          if not (List.is_empty !saved) then begin
            let st = Dom_html.createDiv document in
            st##.className := Js.string "drawer-section";
            st##.textContent := Js.some (Js.string (Tr.s "Downloaded"));
            Dom.appendChild saved_box st;
            let updating =
              match !active_dl with
              | Some ("", status, abort) -> Some (status, abort)
              | _ -> None
            in
            (match (updating, !update) with
            | None, None -> ()
            | _, u ->
                let row, acts =
                  new_row (Tr.s "Update available")
                    (match u with
                    | Some (_, _, missing) ->
                        Tr.f "%s MB to download" [ mb_text (mb missing) ]
                    | None -> "")
                in
                (match updating with
                | Some (status, abort) -> add_progress acts status abort
                | None ->
                    let b = button (Tr.s "Update") in
                    b##.className := Js.string "primary";
                    b##.id := Js.string "btn-update-regions";
                    b##.disabled := Js.bool (Option.is_some !active_dl);
                    on b (fun () ->
                        ignore (start_update () : _ result Promise.t));
                    Dom.appendChild acts b);
                Dom.appendChild saved_box row);
            List.iter
              (fun (sr : saved_region) ->
                let row, acts =
                  new_row sr.s_name (Tr.f "%s MB" [ mb_text (mb sr.s_bytes) ])
                in
                if Array.length sr.s_box = 4 then begin
                  let show_b = button (Tr.s "Show") in
                  on show_b (fun () ->
                      on_focus sr.s_box;
                      set_drawer false);
                  Dom.appendChild acts show_b
                end;
                let del_b = button (Tr.s "Delete") in
                del_b##.className := Js.string "danger";
                on del_b (fun () ->
                    ignore
                      (Store.delete_region store ~running:!runs_on_held
                         sr.s_name
                      |> Promise.then_ (fun () -> sync_stats ())
                      |> Promise.map (fun () ->
                          if List.is_empty (mine ()) then !stop_automatic ();
                          on_toast (Tr.f "%s removed" [ sr.s_name ]))));
                Dom.appendChild acts del_b;
                Dom.appendChild saved_box row)
              !saved
          end;
          let has_catalog = not (List.is_empty !catalog) in
          show filter_title has_catalog;
          show filter has_catalog;
          let note box text =
            let e = Dom_html.createDiv document in
            e##.className := Js.string "drawer-empty";
            e##.textContent := Js.some (Js.string text);
            Dom.appendChild box e
          in
          if has_catalog then begin
            let st = Dom_html.createDiv document in
            st##.className := Js.string "drawer-section";
            st##.textContent := Js.some (Js.string (Tr.s "In view"));
            Dom.appendChild here_box st;
            (match by_zoom (covering ()) with
            | [] ->
                note here_box
                  (Tr.s
                     "Nothing to download here. Move the map to the area you \
                      want, or search for it below.")
            | l ->
                List.iter
                  (fun r ->
                    (* A region comes with those inside it. *)
                    let saved =
                      List.exists (fun o -> o.level <= r.level && is_saved o) l
                    in
                    region_row here_box ~saved r)
                  l);
            let text = fold (Js.to_string filter##.value) in
            if not (String.equal text "") then
              match
                List.filter (fun r -> has_word (fold r.name) text) !catalog
              with
              | [] -> note found_box (Tr.s "No region of this name.")
              | l ->
                  List.iteri
                    (fun i r ->
                      if i < 8 then region_row found_box ~saved:(is_saved r) r)
                    l
          end
          else if List.is_empty !saved then
            note here_box (Tr.s "No named regions available for this map.")
        end
      and region_row box ~saved (r : named_region) =
        let kind =
          match r.level with
          | 2 -> Tr.s "Country"
          | 4 -> Tr.s "Region"
          | 6 -> Tr.s "Department"
          | l -> Tr.f "Level %s" [ string_of_int l ]
        in
        let row, acts = new_row r.name kind in
        (match !active_dl with
        | Some (aname, astatus, abort) when String.equal aname r.name ->
            add_progress acts astatus abort
        | _ when saved ->
            let badge = Dom_html.createSpan document in
            badge##.className := Js.string "region-saved";
            badge##.textContent := Js.some (Js.string (Tr.s "Saved ✓"));
            Dom.appendChild acts badge
        | _ ->
            let db = button (Tr.s "Download") in
            db##.className := Js.string "primary";
            db##.disabled := Js.bool (Option.is_some !active_dl && not !quiet);
            on db (fun () -> start_region_download r);
            Dom.appendChild acts db);
        Dom.appendChild box row
      and sync_stats () =
        Store.sync store
        |> Promise.then_ (fun () -> Store.stats store)
        |> Promise.map (fun d ->
            total_bytes :=
              Js.float_of_number
                (Js.Unsafe.coerce (Js.Unsafe.get d (Js.string "bytes")));
            pinned_bytes :=
              Js.float_of_number
                (Js.Unsafe.coerce (Js.Unsafe.get d (Js.string "pinnedBytes")));
            stats_known := true;
            kept := Js.to_bool (Js.Unsafe.get d (Js.string "kept"));
            let rs = parse_saved_regions d in
            saved := rs;
            String_tbl.reset saved_names;
            List.iter
              (fun (sr : saved_region) ->
                String_tbl.replace saved_names sr.s_name ())
              rs;
            show_saved ();
            refresh_cta ();
            refresh_drawer ())
      (* [prepare] gives a version and the regions planned in it. [auto]: an update that
         nobody asked for, of at most [auto_limit_now]: silent, and it leaves the place to the
         downloads on demand. *)
      and transfer ?(auto = false) ~name ~preparing ~status ~finished prepare =
        if Option.is_some !active_dl then Promise.resolve (Error "busy")
        else begin
          let cancelled = ref false in
          let abort_fn = ref (fun () -> cancelled := true) in
          let cancel () =
            if auto then auto_off := true;
            quiet := false;
            !abort_fn ()
          in
          quiet := auto;
          (if auto then stop_automatic := fun () -> !abort_fn ());
          let set_status s =
            active_dl := Some (name, s, cancel);
            refresh_cta ();
            refresh_drawer ()
          in
          let release : Js.Unsafe.any option ref = ref None in
          let allowed version total =
            (* No limit once the user has asked for it. *)
            let ok = (not !quiet) || total <=. auto_limit_now () in
            if not ok then refused := (version_id version, total);
            ok
          in
          let over () =
            active_dl := None;
            left_to_fetch := 0.;
            stop_automatic := ignore;
            Option.iter
              (fun f -> ignore (Js.Unsafe.fun_call f [||] : Js.Unsafe.any))
              !release;
            release := None
          in
          let failed e =
            if !quiet then
              Console.console##warn
                (Js.string ("offline: update of the regions: " ^ e))
            else on_toast (Tr.f "Download failed: %s" [ e ])
          in
          set_status preparing;
          (if auto then Promise.resolve ()
           else hold_download () |> Promise.map (fun f -> release := Some f))
          |> Promise.then_ prepare
          |> Promise.then_ (fun (v, plans) ->
              to_fetch v plans |> Promise.map (fun need -> (v, plans, need)))
          |> Promise.then_ (fun (v, plans, ((_, _, total) as need)) ->
              if !cancelled then Promise.resolve (Error "cancelled")
              else if not (allowed v total) then
                Promise.resolve (Error "larger than announced")
              else begin
                let progress d total =
                  left_to_fetch := total -. d;
                  set_status (status (mb_text (mb d)) (mb_text (mb total)))
                in
                let dl, abort =
                  download_all ~allowed:(allowed v) v plans need ~name ~progress
                in
                (abort_fn :=
                   fun () ->
                     cancelled := true;
                     abort ());
                progress 0. total;
                Promise.map
                  (fun res ->
                    (* The page stays on its version: the next one has the new one. *)
                    if Result.is_ok res && (not v.v_page) && not !quiet then
                      !on_later None;
                    res)
                  dl
              end)
          |> Promise.catch (fun e -> Promise.resolve (Error (error_text e)))
          |> Promise.then_ (fun res ->
              over ();
              if Result.is_ok res then set_update None;
              sync_stats ()
              |> Promise.map (fun () ->
                  (match res with
                  | Ok _ ->
                      if (not !quiet) || !drawer_open then on_toast finished
                  | Error "cancelled" ->
                      if not !quiet then on_toast (Tr.s "Download cancelled")
                  | Error e -> failed e);
                  res))
          |> Promise.catch (fun e ->
              over ();
              refresh_cta ();
              refresh_drawer ();
              failed (error_text e);
              Promise.resolve (Error (error_text e)))
        end
      and start_region_download (r : named_region) =
        let opened : version option ref = ref None in
        let prepare () =
          (* Another tab may have updated the regions. *)
          sync_stats ()
          |> Promise.then_ @@ fun () ->
             let v = page_version () in
             let others =
               List.filter
                 (fun sr -> not (String.equal sr.s_name r.name))
                 (mine ())
             in
             let one v =
               let f = (Map_pages.manifest v.v_pages).frame in
               let dx = m.frame.origin_x -. f.origin_x
               and dy = m.frame.origin_y -. f.origin_y in
               let x0, y0, x1, y1 = r.frame_box in
               plan_box store ?patches:v.v_patches
                 ?routing_patches:v.v_routing_patches
                 ~rings:
                   (List.map
                      (Array.map (fun (x, y) -> (x +. dx, y +. dy)))
                      r.rings)
                 (x0 +. dx, y0 +. dy, x1 +. dx, y1 +. dy)
                 v.v_pages
                 (Option.map (fun (_, _, _, r) -> r) v.v_routing)
                 dem
               |> Promise.map (fun p -> (r.name, p))
             in
             if List.for_all (of_version v) others then
               one v |> Promise.map (fun p -> (v, [ p ]))
             else
               (* The regions are all of one version: the others are updated with it. *)
               newest_version ()
               |> Promise.then_ (fun v ->
                   opened := Some v;
                   one v
                   |> Promise.then_ (fun p ->
                       plan_regions v others
                       |> Promise.map (fun l -> (v, p :: l))))
        in
        let go () =
          transfer ~name:r.name
            ~preparing:(Tr.f "Preparing %s…" [ r.name ])
            ~status:(fun d total ->
              Tr.f "Downloading %s · %s / %s MB" [ r.name; d; total ])
            ~finished:(Tr.f "%s saved for offline use" [ r.name ])
            prepare
          |> Promise.map (fun res ->
              Option.iter close_version !opened;
              opened := None;
              res)
        in
        ignore
          (match !automatic with
           | None -> go ()
           | Some p ->
               !stop_automatic ();
               Promise.then_ (fun _ -> go ()) p
            : _ result Promise.t)
      (* Whether the server has a newer version than the regions', and what it takes to
         have them in it (their index pages are fetched for that). *)
      and find_update ?(auto = false) () =
        match !finding with
        | Some p -> p
        | None ->
            let p =
              look_for_update ~auto
              |> Promise.map (fun () -> true)
              |> Promise.catch (fun _ -> Promise.resolve false)
              |> Promise.map (fun ok ->
                  finding := None;
                  ok)
            in
            finding := Some p;
            p
      and look_for_update ~auto =
        (* A transfer started meanwhile goes on with the version it has. *)
        let found v u =
          if Option.is_some !active_dl then close_version v
          else begin
            if Option.is_none u then close_version v;
            set_update u;
            refresh_drawer ()
          end
        in
        match mine () with
        | [] ->
            if Option.is_none !active_dl then set_update None;
            refresh_drawer ();
            Promise.resolve ()
        | regions ->
            newest_version ()
            |> Promise.then_ (fun v ->
                if
                  List.for_all
                    (fun sr -> sr.s_complete && of_version v sr)
                    regions
                then Promise.resolve (found v None)
                else if auto && is_refused v && Option.is_some !update then
                  Promise.resolve (close_version v)
                else
                  plan_regions v regions
                  |> Promise.then_ (fun plans ->
                      to_fetch v plans
                      |> Promise.map (fun (_, _, bytes) ->
                          found v (Some (v, plans, bytes))))
                  |> Promise.catch (fun e ->
                      close_version v;
                      Promise.reject e))
      and update_regions ~auto =
        transfer ~auto ~name:""
          ~preparing:(Tr.s "Preparing the update…")
          ~status:(fun d total -> Tr.f "Updating · %s / %s MB" [ d; total ])
          ~finished:(Tr.s "Downloaded maps updated")
          (fun () ->
            (* Another tab may have fetched some of it. *)
            Store.sync store
            |> Promise.then_ (fun () ->
                match !update with
                | Some (v, plans, _) -> Promise.resolve (v, plans)
                | None -> reject_msg "no update"))
      and start_update () =
        match !automatic with
        | Some p ->
            (* The one in progress, now as if asked for. *)
            quiet := false;
            refresh_cta ();
            refresh_drawer ();
            p
        | None -> update_regions ~auto:false
      and set_drawer v =
        if v then filter##.value := Js.string "";
        drawer_open := v;
        Back.set "offline" v (fun () -> set_drawer false);
        backdrop##.className := Js.string (if v then "open" else "");
        drawer##.className := Js.string (if v then "open" else "");
        if v then
          ignore
            (sync_stats ()
             |> Promise.then_ (fun () ->
                 if Option.is_none !active_dl then
                   Promise.map ignore (find_update ())
                 else Promise.resolve ())
              : unit Promise.t)
      in
      (* Regions of older stores, whose version is not known: whether the manifests
         stored, taken to be theirs, name nothing that is missing. *)
      let verify () =
        match List.filter (fun sr -> not sr.s_complete) (mine ()) with
        | [] -> Promise.resolve ()
        | regions ->
            Store.held store map_url
            |> Promise.then_ (function
              | None -> Promise.resolve ()
              | Some (h : Store.held) ->
                  open_version (h.h_buf, h.h_identity)
                    (Option.map (fun (u, id, b) -> (u, b, id)) h.h_routing)
                  |> Promise.then_ (fun v ->
                      let rec go = function
                        | [] -> Promise.resolve ()
                        | sr :: rest ->
                            plan_region v sr
                            |> Promise.then_ (fun (name, p) ->
                                if p.missing >. 0. then Promise.resolve ()
                                else
                                  commit ~known:[ name ] v
                                    [ (name, p) ]
                                    ~tag:"verify"
                                  |> Promise.map ignore)
                            |> Promise.catch (fun _ -> Promise.resolve ())
                            |> Promise.then_ (fun () -> go rest)
                      in
                      go regions |> Promise.map (fun () -> close_version v))
                  |> Promise.then_ sync_stats)
      in
      (* ---- Updates without the user ---- *)
      let next = ref 0. and not_before = ref 0. in
      let failures = ref 0 and checking = ref false and loaded = ref false in
      let timer = ref None in
      let auto_on () = !auto_wanted && !auto_limit >. 0. && not !auto_off in
      (* Once the page is visible and idle, and the view still, for three seconds; [false]
         if it is hidden first, or after [timeout]. *)
      let when_quiet ~timeout =
        let t0 = now () in
        let view = ref (0., 0., 0., 0.) and still = ref 0 in
        Promise.make (fun ~resolve ~reject:_ ->
            let rec poll () =
              let v = (cam.cx, cam.cy, cam.zoom, cam.bearing) in
              if Poly.(v = !view) && Option.is_none !active_dl && idle () then
                incr still
              else still := 0;
              view := v;
              if page_hidden () || (not (auto_on ())) || now () -. t0 >. timeout
              then resolve false
              else if !still >= 3 then resolve true
              else
                ignore
                  (Dom_html.window##setTimeout
                     (Js.wrap_callback poll) (Js.float 1000.))
            in
            poll ())
      in
      let auto_check () =
        let stolen = ref false in
        alone_updating
          ~stolen:(fun () ->
            stolen := true;
            !stop_automatic ())
          (fun () ->
            (* Another tab may have done it. *)
            sync_stats ()
            |> Promise.then_ (fun () ->
                if !kept then Promise.resolve true
                else find_update ~auto:true ())
            |> Promise.then_ (fun ok ->
                match !update with
                | _ when !kept ->
                    (* The files of the version before are kept for a page still open:
                       those of one version at most, however long it stays so. *)
                    Promise.resolve `Done
                | _ when not ok -> Promise.resolve `Failed
                | None -> Promise.resolve `Done
                | Some (v, _, _) when is_refused v -> Promise.resolve `Done
                | Some (v, _, bytes) when bytes >. auto_limit_now () ->
                    refused := (version_id v, bytes);
                    Promise.resolve `Done
                | Some (_, _, bytes) ->
                    when_quiet ~timeout:20_000.
                    |> Promise.then_ (fun quiet_now ->
                        if
                          (not quiet_now) || !stolen
                          || Option.is_some !active_dl || Option.is_none !update
                          || bytes >. auto_limit_now ()
                          || not (auto_possible ())
                        then Promise.resolve `Busy
                        else begin
                          let p =
                            update_regions ~auto:true
                            |> Promise.map (fun res ->
                                automatic := None;
                                res)
                          in
                          automatic := Some p;
                          Promise.map
                            (function
                              | Ok _ -> `Done
                              | Error "cancelled" -> `Busy
                              | Error _ -> `Failed)
                            p
                        end)))
        |> Promise.map (Option.value ~default:`Busy)
        |> Promise.catch (fun _ -> Promise.resolve `Failed)
      in
      let rec auto_tick () =
        Option.iter (fun id -> Dom_html.window##clearTimeout id) !timer;
        timer := None;
        let wait = !next -. now () in
        if (not !loaded) || !checking || (not (auto_on ())) || page_hidden ()
        then ()
        else if wait >. 0. then
          timer :=
            Some
              (Dom_html.window##setTimeout
                 (Js.wrap_callback auto_tick)
                 (Js.float wait))
        else begin
          let later = now () +. auto_period in
          next := later;
          if
            List.is_empty (mine ())
            || auto_limit_now () <=. 0.
            || not (auto_possible ())
          then auto_tick ()
          else begin
            checking := true;
            ignore
              (when_quiet ~timeout:Float.infinity
               |> Promise.then_ (fun ok ->
                   if ok then auto_check () else Promise.resolve `Hidden)
               |> Promise.map (fun outcome ->
                   (match outcome with
                   | `Done -> failures := 0
                   | `Hidden -> next := now ()
                   | `Busy -> next := Float.min !next (now () +. auto_busy)
                   | `Failed ->
                       (* At the next check, or sooner if the network came back. *)
                       not_before :=
                         now ()
                         +. Float.min auto_period
                              (auto_retry *. Float.pow 2. (float !failures));
                       incr failures;
                       next := Float.max !next !not_before);
                   checking := false;
                   auto_tick ())
                : unit Promise.t)
          end
        end
      in
      let auto_soon () =
        next := Float.min !next (Float.max (now ()) !not_before);
        auto_tick ()
      in
      (* The connection or a setting changed: an automatic update in progress stops if it is
         no longer wanted, or if what is left is above the limit; what was not is looked
         at again if the limit rose. *)
      let last_limit = ref (auto_limit_now ()) in
      let reconsider () =
        let limit = auto_limit_now () in
        if !quiet && (limit <=. 0. || !left_to_fetch >. limit) then
          !stop_automatic ();
        if limit >. !last_limit then auto_soon ();
        last_limit := limit
      in
      let set_settings ~wanted ~mobile =
        if wanted && not !auto_wanted then begin
          auto_off := false;
          not_before := 0.;
          failures := 0
        end;
        auto_wanted := wanted;
        auto_mobile := mobile;
        show_settings ();
        reconsider ()
      in
      on auto_btn (fun () ->
          store_setting auto_key (not !auto_wanted);
          set_settings ~wanted:(not !auto_wanted) ~mobile:!auto_mobile);
      on mobile_btn (fun () ->
          store_setting auto_mobile_key (not !auto_mobile);
          set_settings ~wanted:!auto_wanted ~mobile:(not !auto_mobile));
      let listen target name f =
        ignore
          (Js.Unsafe.meth_call target "addEventListener"
             [| inj (Js.string name); inj (Js.wrap_callback f) |]
            : Js.Unsafe.any)
      in
      (* Changed in another tab. *)
      listen Js.Unsafe.global "storage" (fun (_ : Js.Unsafe.any) ->
          set_settings
            ~wanted:(stored_setting auto_key ~default:true)
            ~mobile:(stored_setting auto_mobile_key ~default:false));
      Option.iter
        (fun c ->
          if not (Js.Unsafe.equals (Js.Unsafe.get c "addEventListener") Js.null)
          then
            listen c "change" (fun (_ : Js.Unsafe.any) ->
                show_settings ();
                reconsider ()))
        (connection ());
      ignore
        (Dom_html.addEventListener document
           (Dom_html.Event.make "visibilitychange")
           (Dom_html.handler (fun _ ->
                auto_tick ();
                Js._true))
           Js._false);
      (* ---- Without a network ---- *)
      (* The page runs on the newest version and its requests fail: a view (or a route)
         which needs some of them, within a region downloaded in another version, is only
         whole in that one. The page is opened again on it, never drawn from both. *)
      let elsewhere () =
        if !runs_on_held then []
        else
          let v = page_version () in
          List.filter
            (fun sr -> sr.s_complete && not (of_version v sr))
            (mine ())
      in
      let covers points sr =
        let rings, (x0, y0, x1, y1) = area m.frame sr in
        List.for_all
          (fun (x, y) ->
            x >=. x0 && x <=. x1 && y >=. y0 && y <=. y1
            && Option.fold ~none:true ~some:(point_in_rings x y) rings)
          points
      in
      let answers () =
        let init =
          Js.Unsafe.js_expr
            "(function () { return { method: 'HEAD', cache: 'no-store', \
             signal: AbortSignal.timeout ? AbortSignal.timeout(5000) : \
             undefined }; })()"
        in
        Fetch.fetch_with_init (Js.string map_url) init
        |> Promise.map (fun _ -> true)
        |> Promise.catch (fun _ -> Promise.resolve false)
      in
      let lost = ref false and watching = ref false in
      let last = ref (0., 0., 0.) in
      let rec watch (f : fallback) =
        ignore
          (Dom_html.window##setTimeout
             (Js.wrap_callback (fun () ->
                  let still =
                    let x, y, z = !last in
                    x =. cam.cx && y =. cam.cy && z =. cam.zoom
                  in
                  last := (cam.cx, cam.cy, cam.zoom);
                  let covered points =
                    List.exists (covers points) (elsewhere ())
                  in
                  if not !lost then watching := false
                  else if
                    still && Option.is_none !active_dl
                    &&
                    match f.needs () with
                    | `Nothing -> false
                    | `View -> covered [ (cam.cx, cam.cy) ]
                    | `Route points -> covered points
                  then
                    ignore
                      (answers ()
                      |> Promise.map (fun ok ->
                          watching := false;
                          if ok then lost := false else f.switch ()))
                  else watch f))
             (Js.float 1000.))
      in
      let look_for_newer () =
        if !runs_on_held && not (newer_map ()) then
          quietly
            (ask_server_map store map_url
            |> Promise.map (function
              | Some id when not (String.equal id (identity map_url)) ->
                  tell_later id
              | _ -> ()))
      in
      Store.set_on_network store (function
        | `Back ->
            lost := false;
            look_for_newer ();
            auto_soon ()
        | `Lost _ ->
            (* Once until the network is back, whatever the user answers. *)
            if (not !lost) && not (List.is_empty (elsewhere ())) then begin
              lost := true;
              Option.iter
                (fun f ->
                  if not !watching then begin
                    watching := true;
                    watch f
                  end)
                fallback
            end);
      ignore
        (Dom_html.addEventListener Dom_html.window
           (Dom_html.Event.make "online")
           (Dom_html.handler (fun _ ->
                look_for_newer ();
                auto_soon ();
                Js._true))
           Js._false);

      ignore
        (Dom_html.addEventListener filter Dom_html.Event.input
           (Dom_html.handler (fun _ ->
                refresh_drawer ();
                Js._true))
           Js._false);
      on cta_btn (fun () ->
          match (!active_dl, !current_target) with
          | None, Some r -> start_region_download r
          | Some _, _ -> set_drawer true
          | None, None -> ());
      on cta_cancel (fun () ->
          match !active_dl with
          | Some (_, _, abort) -> abort ()
          | None ->
              intro := `Over;
              dismiss_intro ();
              refresh_cta ();
              on_toast (Tr.s "Offline maps are in the menu"));
      on hclose (fun () -> set_drawer false);
      ignore
        (Dom_html.addEventListener backdrop Dom_html.Event.click
           (Dom_html.handler (fun _ ->
                set_drawer false;
                Js._false))
           Js._false);
      ignore
        (Dom_html.addEventListener document Dom_html.Event.keydown
           (Dom_html.handler (fun e ->
                if !drawer_open && e##.keyCode = 27 then set_drawer false;
                Js._true))
           Js._false);
      on clear_btn (fun () ->
          ignore
            (Store.clear_cache store
            |> Promise.then_ (fun () -> sync_stats ())
            |> Promise.map (fun () -> on_toast (Tr.s "Browsing cache cleared"))
            ));

      (* Defer regions.json fetch and initial Store stats sync past the first
         paint frames so they don't compete with map bootstrap; run immediately
         if the user opens the offline drawer before the timer fires. *)
      let regions_started = ref false in
      let start_regions () =
        if not !regions_started then begin
          regions_started := true;
          ignore
            (Promise.all
               [
                 fetch_regions ~frame:m.frame ~map_url
                 |> Promise.map (fun rs ->
                     catalog := rs;
                     show_saved ());
                 sync_stats ();
               ]
            |> Promise.then_ (fun _ ->
                refresh_cta ();
                refresh_drawer ();
                verify ())
            |> Promise.catch (fun _ -> Promise.resolve ())
            |> Promise.map (fun () ->
                loaded := true;
                auto_tick ()))
        end
      in
      ignore
        (Dom_html.window##setTimeout
           (Js.wrap_callback start_regions)
           (Js.float 150.));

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
                      let dl, _ =
                        download_here p ~name:(Js.to_string name)
                          ~progress:(fun _ _ -> ())
                      in
                      dl |> Promise.map (fun r -> (p, r)))
                  |> Promise.map (fun (p, r) ->
                      ignore (sync_stats () : unit Promise.t);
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
                  |> Promise.map (fun d -> Js.Unsafe.get d "regions")))));
      set_hook "regionUpdate"
        (inj
           (Js.wrap_callback (fun () ->
                Promise.to_any
                  (sync_stats ()
                  |> Promise.then_ (fun () -> find_update ())
                  |> Promise.map (fun (_ : bool) ->
                      match !update with
                      | None -> inj Js.null
                      | Some (_, _, missing) -> num missing)))));
      (* What the automatic update is at: tests. *)
      set_hook "autoUpdate"
        (inj
           (Js.wrap_callback (fun () ->
                Js.Unsafe.obj
                  [|
                    ("checking", inj (Js.bool !checking));
                    ("updating", inj (Js.bool (Option.is_some !automatic)));
                    ("off", inj (Js.bool (not (auto_on ()))));
                    ("failures", inj !failures);
                    ("next", num (!next -. now ()));
                  |])));
      set_hook "updateRegions"
        (inj
           (Js.wrap_callback (fun () ->
                Promise.to_any
                  (start_update ()
                  |> Promise.map (function
                    | Ok (fetched, _) -> num fetched
                    | Error e -> inj (Js.string e))))));
      set_hook "availableRegions"
        (inj
           (Js.wrap_callback (fun () ->
                Js.array
                  (Array.of_list
                     (List.map
                        (fun (r : named_region) ->
                          Js.Unsafe.obj
                            [|
                              ("id", inj r.id);
                              ("name", inj (Js.string r.name));
                              ("level", inj r.level);
                            |])
                        !catalog)))));
      ( (fun () -> refresh_cta ()),
        (fun () ->
          start_regions ();
          set_drawer (not !drawer_open)),
        fun () ->
          match !active_dl with
          | Some (_, status, _) -> status
          | None -> (
              let l = covering () in
              match (List.find_opt is_saved l, by_zoom l) with
              | Some r, _
                when List.exists
                       (fun sr -> String.equal sr.s_name r.name)
                       (elsewhere ()) ->
                  Tr.f "%s: update available" [ r.name ]
              | Some r, _ -> Tr.f "%s: downloaded" [ r.name ]
              | None, r :: _ -> Tr.f "%s: not downloaded" [ r.name ]
              | None, [] -> "") ))
