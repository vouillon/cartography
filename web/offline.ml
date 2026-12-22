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

(* manifestwait=MS: how long the network may answer before the stored manifests are
   used ({!Store.fetch_manifest}). *)
let manifest_wait : float option ref = ref None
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
            manifest_wait :=
              Option.bind (param "manifestwait") float_of_string_opt;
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
    (* Checked with the server, which answers in a few bytes when it is the same. *)
    Js.Unsafe.obj [| ("cache", inj (Js.string "no-cache")) |]
  in
  Fetch.fetch_with_init (Js.string url) init
  |> Promise.then_ (fun (r : Fetch.response Js.t) ->
      if not (Js.to_bool r##.ok) then
        reject_msg (Printf.sprintf "%s: HTTP %d" url r##.status)
      else r##arrayBuffer)

let later = ref false
let on_later = ref ignore

let set_on_later f =
  on_later := f;
  if !later then f ()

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
      Store.fetch_manifest ~load ?wait:!manifest_wait
        ~on_later:(fun () ->
          if Filename.check_suffix base ".map" && not !later then begin
            later := true;
            !on_later ()
          end)
        (if is_manifest then !store else None)
        url)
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
          var data = /\.(map|mapidx|chunks|rcells|rchunks|routing|pack|dempack)(\?|$)/;
          var urls = [location.href, new URL('index.html', location.href).href,
                      new URL('icon.svg', location.href).href, new URL('manifest.webmanifest', location.href).href,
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
  page_items : item list;  (** Pages of the map index file (M10). *)
  map_items : item list;
  map_parts : float array;  (** Cut points of the map data file (version 15). *)
  routing_page_items : item list;
      (** Pages of the routing index file (format 7). *)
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

(* The pages of a box first (they name its chunks), then the plan. When [rings]
   is given, map/label chunks and routing pages/cells whose boxes (grown by the
   routing margin for routing) do not intersect the region's polygon are omitted
   so curved regions don't pull neighbouring areas. *)
let rec plan_box store ?rings (x0, y0, x1, y1) pages
    (routing : Routing.t option) dem =
  let box = { Map_chunk.min_x = x0; min_y = y0; max_x = x1; max_y = y1 } in
  let m = Map_pages.manifest pages in
  let ps = pages_of m box in
  let margin = routing_margin ~has_rings:(Option.is_some rings) x0 y0 x1 y1 in
  let r_pages =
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
  in
  let load_r_pages =
    match (routing, r_pages) with
    | Some r, _ :: _ -> Routing.fetch_pages r r_pages
    | _ -> Promise.resolve ()
  in
  Promise.all [ Map_pages.load pages ps; load_r_pages ]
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
  let routing_page_items, routing_items =
    match routing with
    | Some r -> (
        match Routing.cells r with
        | None -> ([], [])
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
            (r_pg_items, r_ch_items))
    | None -> ([], [])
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
    page_items;
    map_items;
    map_parts = m.data_parts;
    routing_page_items;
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
let requests store ?(parts = [||]) ~seen ~url ~gap items =
  Chunk_policy.coalesce ~parts
    ~max_length:(4 * 1024 * 1024)
    ~max_gap:gap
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
      (p.page_items @ p.map_items @ p.routing_page_items @ p.routing_items
     @ p.dem_items @ p.dem_pages)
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
    @ requests store ~parts:p.map_parts ~seen ~url:data_url ~gap:(32 * 1024)
        p.map_items
    @ List.concat_map
        (fun (url, items) -> requests store ~seen ~url ~gap:0 items)
        p.dem_sources
    @
    match Option.bind routing Routing.cells with
    | Some c ->
        requests store ~seen ~url:c.index_url ~gap:4096 p.routing_page_items
        @ requests store ~parts:c.manifest.c_chunk_parts ~seen ~url:c.chunks_url
            ~gap:16384 p.routing_items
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
          let drop () =
            active := List.filter (fun (id, _) -> id <> jid) !active
          in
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
                     List.find_opt (fun (_, b) -> Option.is_none b) res.chunks
                   with
                   | Some (k, _) ->
                       abort_all ();
                       reject_msg
                         (Printf.sprintf
                            "%s: chunk %s differs from its manifest (rebuilt \
                             on the server: reload)"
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
  let p_done =
    Store.pin store ~tag keys
    |> Promise.then_ (fun () -> pool ~aborted 4 (make_jobs ()))
    |> Promise.then_ (fun () ->
        if !aborted then reject_msg "cancelled" else Store.idle store)
    |> Promise.then_ (fun () ->
        if !aborted then reject_msg "cancelled"
        else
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
        |> Promise.map (fun () ->
            if !aborted then Error "cancelled" else Error (error_text e)))
  in
  (p_done, abort_all)

(* ---- Named administrative regions (regions.json) ---- *)

type named_region = {
  id : int;
  name : string;
  level : int;
  frame_box : float * float * float * float;
  rings : (float * float) array list;  (** In frame coordinates. *)
}

type saved_region = { s_name : string; s_bytes : float; s_box : float array }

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
          out := { s_name; s_bytes; s_box } :: !out)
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

let install_regions ?container ?(on_focus = ignore) ?(on_toast = ignore) ~cam
    ~map_url ~data_url pages ~routing ~dem () =
  match !store with
  | None -> (ignore, ignore, fun () -> "")
  | Some store -> (
      let m = Map_pages.manifest pages in
      let index_url =
        Filename.concat (Filename.dirname map_url) m.paging.index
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
              let dl, _abort =
                download store p ~name ~map_url ~data_url ~index_url
                  ~routing:(routing ()) ~progress:(fun d ->
                    set_text
                      (Printf.sprintf "downloading: %.1f / %.1f MB" (mb d)
                         (mb p.missing)))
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
      let overlay = Region_overlay.create () in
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
             !saved);
        Region_overlay.update overlay cam
      in
      let total_bytes = ref 0. and pinned_bytes = ref 0. in
      let stats_known = ref false in
      let active_dl : (string * string * (unit -> unit)) option ref =
        ref None
      in
      let drawer_open = ref false in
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

      let rec refresh_cta () =
        match !active_dl with
        | Some (name, status, _) ->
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
        | None -> (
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
          found_box##.innerHTML := Js.string "";
          if not (List.is_empty !saved) then begin
            let st = Dom_html.createDiv document in
            st##.className := Js.string "drawer-section";
            st##.textContent := Js.some (Js.string (Tr.s "Downloaded"));
            Dom.appendChild saved_box st;
            List.iter
              (fun (sr : saved_region) ->
                let row = Dom_html.createDiv document in
                row##.className := Js.string "region-row";
                let info = Dom_html.createDiv document in
                info##.className := Js.string "region-info";
                let nm = Dom_html.createDiv document in
                nm##.className := Js.string "region-name";
                nm##.textContent := Js.some (Js.string sr.s_name);
                let sub = Dom_html.createDiv document in
                sub##.className := Js.string "region-sub";
                sub##.textContent :=
                  Js.some (Js.string (Tr.f "%s MB" [ mb_text (mb sr.s_bytes) ]));
                Dom.appendChild info nm;
                Dom.appendChild info sub;
                let acts = Dom_html.createDiv document in
                acts##.className := Js.string "region-actions";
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
                      (Store.delete_region store sr.s_name
                      |> Promise.then_ (fun () -> sync_stats ())
                      |> Promise.map (fun () ->
                          on_toast (Tr.f "%s removed" [ sr.s_name ]))));
                Dom.appendChild acts del_b;
                Dom.appendChild row info;
                Dom.appendChild row acts;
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
        let row = Dom_html.createDiv document in
        row##.className := Js.string "region-row";
        let info = Dom_html.createDiv document in
        info##.className := Js.string "region-info";
        let nm = Dom_html.createDiv document in
        nm##.className := Js.string "region-name";
        nm##.textContent := Js.some (Js.string r.name);
        let sub = Dom_html.createDiv document in
        sub##.className := Js.string "region-sub";
        let kind =
          match r.level with
          | 2 -> Tr.s "Country"
          | 4 -> Tr.s "Region"
          | 6 -> Tr.s "Department"
          | l -> Tr.f "Level %s" [ string_of_int l ]
        in
        sub##.textContent := Js.some (Js.string kind);
        Dom.appendChild info nm;
        Dom.appendChild info sub;
        let acts = Dom_html.createDiv document in
        acts##.className := Js.string "region-actions";
        (match !active_dl with
        | Some (aname, astatus, abort) when String.equal aname r.name ->
            let prog = Dom_html.createSpan document in
            prog##.className := Js.string "region-progress";
            (* The figures alone: the name is beside. *)
            let figures =
              match String.rindex_opt astatus '\xb7' with
              | Some i ->
                  String.trim
                    (String.sub astatus (i + 1) (String.length astatus - i - 1))
              | None -> "…"
            in
            prog##.textContent := Js.some (Js.string figures);
            let cb = button (Tr.s "Cancel") in
            on cb abort;
            Dom.appendChild acts prog;
            Dom.appendChild acts cb
        | _ when saved ->
            let badge = Dom_html.createSpan document in
            badge##.className := Js.string "region-saved";
            badge##.textContent := Js.some (Js.string (Tr.s "Saved ✓"));
            Dom.appendChild acts badge
        | _ ->
            let db = button (Tr.s "Download") in
            db##.className := Js.string "primary";
            db##.disabled := Js.bool (Option.is_some !active_dl);
            on db (fun () -> start_region_download r);
            Dom.appendChild acts db);
        Dom.appendChild row info;
        Dom.appendChild row acts;
        Dom.appendChild box row
      and sync_stats () =
        Store.stats store
        |> Promise.map (fun d ->
            total_bytes :=
              Js.float_of_number
                (Js.Unsafe.coerce (Js.Unsafe.get d (Js.string "bytes")));
            pinned_bytes :=
              Js.float_of_number
                (Js.Unsafe.coerce (Js.Unsafe.get d (Js.string "pinnedBytes")));
            stats_known := true;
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
      and start_region_download (r : named_region) =
        if Option.is_none !active_dl then begin
          let cancelled = ref false in
          let abort_fn = ref (fun () -> cancelled := true) in
          let set_status s =
            active_dl := Some (r.name, s, fun () -> !abort_fn ());
            refresh_cta ();
            refresh_drawer ()
          in
          set_status (Tr.f "Preparing %s…" [ r.name ]);
          ignore
            (plan_box store ~rings:r.rings r.frame_box pages (routing ()) dem
            |> Promise.then_ (fun p ->
                if !cancelled then Promise.resolve (Error "cancelled")
                else begin
                  let total_mb = mb p.missing in
                  let dl, abort =
                    download store p ~name:r.name ~map_url ~data_url ~index_url
                      ~routing:(routing ()) ~progress:(fun d ->
                        set_status
                          (Tr.f "Downloading %s · %s / %s MB"
                             [ r.name; mb_text (mb d); mb_text total_mb ]))
                  in
                  (abort_fn :=
                     fun () ->
                       cancelled := true;
                       abort ());
                  set_status
                    (Tr.f "Downloading %s · %s / %s MB"
                       [ r.name; mb_text 0.; mb_text total_mb ]);
                  dl
                end)
            |> Promise.then_ (fun res ->
                active_dl := None;
                sync_stats ()
                |> Promise.map (fun () ->
                    match res with
                    | Ok _ ->
                        on_toast (Tr.f "%s saved for offline use" [ r.name ])
                    | Error "cancelled" -> on_toast (Tr.s "Download cancelled")
                    | Error e -> on_toast (Tr.f "Download failed: %s" [ e ])))
            |> Promise.catch (fun e ->
                active_dl := None;
                refresh_cta ();
                refresh_drawer ();
                on_toast (Tr.f "Download failed: %s" [ error_text e ]);
                Promise.resolve ()))
        end
      and set_drawer v =
        if v then filter##.value := Js.string "";
        drawer_open := v;
        Back.set "offline" v (fun () -> set_drawer false);
        backdrop##.className := Js.string (if v then "open" else "");
        drawer##.className := Js.string (if v then "open" else "");
        if v then ignore (sync_stats () : unit Promise.t)
      in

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

      (* Initial async load of regions.json and existing Store regions. *)
      ignore
        (Promise.all
           [
             fetch_regions ~frame:m.frame ~map_url
             |> Promise.map (fun rs ->
                 catalog := rs;
                 show_saved ());
             sync_stats ();
           ]
        |> Promise.map (fun _ ->
            refresh_cta ();
            refresh_drawer ())
        |> Promise.catch (fun _ -> Promise.resolve ()));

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
                        download store p ~name:(Js.to_string name) ~map_url
                          ~data_url ~index_url ~routing:(routing ())
                          ~progress:ignore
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
      ( (fun () ->
          refresh_cta ();
          Region_overlay.update overlay cam),
        (fun () -> set_drawer (not !drawer_open)),
        fun () ->
          match !active_dl with
          | Some (_, status, _) -> status
          | None -> (
              let l = covering () in
              match (List.find_opt is_saved l, by_zoom l) with
              | Some r, _ -> Tr.f "%s: downloaded" [ r.name ]
              | None, r :: _ -> Tr.f "%s: not downloaded" [ r.name ]
              | None, [] -> "") ))
