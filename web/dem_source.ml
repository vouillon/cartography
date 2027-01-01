open Js_of_ocaml
open Map_format

type tile = { z : int; x : int; y : int; index : int }

type decoded = {
  index : int;
  base : float;
  step : float;
  samples : Typed_array.uint16Array Js.t;
  labels : Typed_array.float32Array Js.t;
  payload : Typed_array.arrayBuffer Js.t option;
}

type blob = { offset : float; len : int; key : string }

module Int_tbl = Hashtbl.Make (Int)
module String_tbl = Hashtbl.Make (String)

type view = {
  bounds : int * int * int * int;
  hits : tile list;
  payloads : blob Int_tbl.t;
}

type failure = {
  f_bounds : int * int * int * int;
  until : float;
  attempts : int;
}

type shared = {
  s_identity : string;
  s_paged : bool;
  s_unique : int;
  s_waiting : ((Js.Unsafe.any -> unit) * (Promise.error -> unit)) Int_tbl.t;
  s_decodes : (decoded -> unit) Int_tbl.t;
  s_decode_fail : (unit -> unit) Int_tbl.t;
  s_on_fatal : (string -> unit) list ref;
  s_dead : bool ref;
  s_registered : unit String_tbl.t;
  mutable s_next : int;
  s_worker : Js.Unsafe.any;
  s_url : string;
  s_parts : float array;
  s_store : Store.t option;
  s_whole : bool;
  s_tiles : tile array;
  s_levels : int * int;
  s_footprint : (int * int * int * int) option;
  s_blobs : blob array;
}

type t = {
  shared : shared;
  labels : bool;
  inflight : unit Int_tbl.t;
  mutable cached : int;
  mutable requests : int;
  mutable loading : bool;
  failures : failure option array;  (** As [views]. *)
  mutable retry_at : float;  (** When a frame is asked for (infinity: no). *)
  views : view option array;
  mutable descriptors : blob Int_tbl.t;
  on_tile : decoded -> unit;
  on_failure : int -> unit;
}

let tiles t = t.shared.s_tiles
let levels t = t.shared.s_levels

let inside_footprint t z x y =
  match t.shared.s_footprint with
  | None -> false
  | Some (left, top, right, bottom) ->
      let n = 1 lsl (snd t.shared.s_levels - z) in
      x * n >= left
      && y * n >= top
      && (x + 1) * n <= right
      && (y + 1) * n <= bottom

let count t = t.shared.s_unique
let paged t = t.shared.s_paged
let stats t = (t.cached, t.requests)
let field o name = Js.Unsafe.get o (Js.string name)
let number o name = Js.float_of_number (field o name)
let int o name = int_of_float (number o name)
let inj = Js.Unsafe.inject
let now () = Js.to_float Performance.performance##now

let js_error msg =
  Promise.error_of_any
    (Js.Unsafe.inject (new%js Js.error_constr (Js.string msg)))

let reject_msg msg = Promise.reject (js_error msg)

let slice_checked (buf : Typed_array.arrayBuffer Js.t) ~offset ~len =
  let total = float buf##.byteLength in
  let stop = offset +. float len in
  if offset <. 0. || len < 0 || stop >. total then None
  else
    Some
      (Js.Unsafe.meth_call buf "slice"
         [| inj (Js.number_of_float offset); inj (Js.number_of_float stop) |]
        : Typed_array.arrayBuffer Js.t)

let post worker fields buffers =
  ignore
    (Js.Unsafe.meth_call worker "postMessage"
       [| inj (Js.Unsafe.obj fields); inj (Js.array buffers) |])

(* Speculatively read up to 256 KiB on open so packs with up to ~8,190 pages
   (8.38M runs at PAGE=1024, covering a latitude-capped planet) open in 1 RTT.
   Only larger roots issue a second range fetch for bytes 0..root-1. *)
let initial_probe = 262144.

(* A request that stalls (a phone losing its network) is given up, after what it takes on
   a very slow one: else its tiles, or the whole directory, are waited for without end. *)
let limited ?(abort = ignore) ~bytes p =
  let late, _, reject = Promise.with_resolvers () in
  let timer =
    Dom_html.window##setTimeout
      (Js.wrap_callback (fun () ->
           abort ();
           reject (js_error "DEM request timed out")))
      (Js.float (20_000. +. (Float.max 0. bytes /. 10.)))
  in
  let settled () = Dom_html.window##clearTimeout timer in
  Promise.race [ p; late ]
  |> Promise.then_
       ~on_error:(fun e ->
         settled ();
         Promise.reject e)
       (fun v ->
         settled ();
         Promise.resolve v)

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

let range ?browser_cache url first last =
  let controller = Js.Unsafe.new_obj Js.Unsafe.global##._AbortController [||] in
  let resp =
    if first =. 0. && last =. initial_probe -. 1. then
      match take_prefetch (url ^ "#0-262143") with
      | Some p -> p
      | None ->
          Range_request.fetch ?browser_cache url ~first ~last
            ~signal:(field controller "signal")
    else
      Range_request.fetch ?browser_cache url ~first ~last
        ~signal:(field controller "signal")
  in
  resp
  |> Promise.then_ (fun (r : Fetch.response Js.t) ->
      if r##.status <> 200 && r##.status <> 206 then
        reject_msg "DEM range request failed"
      else Promise.map (fun b -> (b, r##.status = 200)) r##arrayBuffer)
  |> fun p ->
  (* A server without ranges sends the whole file: no limit then. *)
  if last -. first >=. initial_probe -. 1. && first =. 0. then p
  else
    limited p ~bytes:(last -. first) ~abort:(fun () ->
        ignore (Js.Unsafe.meth_call controller "abort" [||] : Js.Unsafe.any))

let u32_le s i =
  Int64.to_float
    (Int64.logand (Int64.of_int32 (String.get_int32_le s i)) 0xffffffffL)

(* Asked for at every visit, before anything else: the browser may keep it. *)
let load url =
  range ~browser_cache:true url 0. (initial_probe -. 1.)
  |> Promise.then_ (fun ((buf : Typed_array.arrayBuffer Js.t), whole) ->
      let got = float buf##.byteLength in
      if got <. 64. then reject_msg "invalid DEM header"
      else
        let h = (Pack_source.of_array_buffer buf).sub_string ~pos:0 ~len:64 in
        let min_z = Char.code h.[8] and max_z = Char.code h.[9] in
        let pitch = String.get_uint16_le h 10 in
        let gutter = Char.code h.[12] and flags = Char.code h.[13] in
        let page_size = String.get_uint16_le h 14 in
        let pages = u32_le h 16 and runs = u32_le h 20 in
        let root = Int64.to_float (String.get_int64_le h 24) in
        let data = Int64.to_float (String.get_int64_le h 32) in
        let length = Int64.to_float (String.get_int64_le h 40) in
        let size = data +. length in
        let count = u32_le h 48 and unique = u32_le h 52 in
        let root_end = 64. +. (32. *. pages) in
        let root_ok =
          (flags = 0 && root =. root_end)
          || flags = 1
             && root >=. root_end +. 16.
             && Float.rem (root -. root_end) 8. =. 0.
        in
        let valid =
          String.starts_with ~prefix:"DEMPACK2" h
          && min_z <= max_z && max_z <= 15 && pitch = 256 && gutter = 2
          && (flags = 0 || flags = 1)
          && page_size > 0 && pages >=. 1. && runs >=. pages && count >=. runs
          && runs >. (pages -. 1.) *. float page_size
          && runs <=. pages *. float page_size
          && unique <=. runs && root_ok
          && data =. root +. (36. *. runs)
          && length >=. 20. *. unique
          && length <=. 524287. *. unique
        in
        if not valid then reject_msg "invalid DEM header"
        else if flags = 0 && (whole || got =. size) then Promise.resolve buf
        else if got >=. root then
          match slice_checked buf ~offset:0. ~len:(int_of_float root) with
          | Some prefix -> Promise.resolve prefix
          | None -> reject_msg "invalid DEM header"
        else range ~browser_cache:true url 0. (root -. 1.) |> Promise.map fst)

let blob v =
  {
    offset = number v "offset";
    len = int v "len";
    key = Js.to_string (field v "key");
  }

let tile v =
  { z = int v "z"; x = int v "x"; y = int v "y"; index = int v "index" }

let page_request worker dead store url parts msg =
  let b = blob msg in
  let part, part_base = Parts.of_offset parts b.offset in
  let part_url = Parts.part_url url part in
  let local_off = b.offset -. part_base in
  let local_last = local_off +. float b.len -. 1. in
  let page = ("page", field msg "page") in
  let missing () = if not !dead then post worker [| page |] [||] in
  let read =
    match store with
    | None ->
        range part_url local_off local_last
        |> Promise.map (fun ((buf : Typed_array.arrayBuffer Js.t), whole) ->
            if whole then slice_checked buf ~offset:local_off ~len:b.len
            else if buf##.byteLength = b.len then Some buf
            else None)
    | Some s ->
        let fetch () =
          let p, abort =
            Store.fetch s ~url:part_url ~first:local_off ~last:local_last
              [ (b.key, local_off, b.len) ]
          in
          limited p ~abort ~bytes:(float b.len)
          |> Promise.map (fun (r : Store.fetched) -> snd (List.hd r.chunks))
        in
        if not (Store.has s b.key) then fetch ()
        else
          Store.get s b.key ~length:b.len
          |> Promise.then_ (function
            | None -> fetch ()
            | hit -> Promise.resolve hit)
  in
  ignore
    (read
    |> Promise.map (function
      | None -> missing ()
      | Some buf ->
          if not !dead then
            post worker [| page; ("buffer", inj buf) |] [| buf |])
    |> Promise.catch (fun _ ->
        missing ();
        Promise.resolve ()))

let box z left top right bottom =
  let n i = inj (Js.number_of_float (float i)) in
  Js.Unsafe.obj
    [|
      ("z", n z);
      ("left", n left);
      ("top", n top);
      ("right", n right);
      ("bottom", n bottom);
    |]

let ask t fields =
  let sh = t.shared in
  if !(sh.s_dead) then reject_msg "DEM worker unavailable"
  else
    let id = sh.s_next in
    sh.s_next <- id + 1;
    let p, resolve, reject = Promise.with_resolvers () in
    Int_tbl.add sh.s_waiting id (resolve, reject);
    post sh.s_worker
      (Array.append [| ("query", inj (Js.number_of_float (float id))) |] fields)
      [||];
    p
    |> Promise.then_ (fun msg ->
        if not (Js.Unsafe.equals (field msg "error") Js.null) then
          reject_msg (Js.to_string (field msg "error"))
        else Promise.resolve msg)

let blended_labels t ~detail ~parent ~x ~y ~scale ~mask ~width =
  let n f = inj (Js.number_of_float f) in
  ask t
    [|
      ("detail", inj detail);
      ("parent", inj parent);
      ("x", n x);
      ("y", n y);
      ("scale", n scale);
      ("mask", n (float mask));
      ("width", n width);
    |]
  |> Promise.map (fun msg -> field msg "labels")

let query t ~region ?(halo = false) boxes =
  let sh = t.shared in
  ask t
    [|
      ("region", inj (Js.bool region));
      ("halo", inj (Js.bool halo));
      ("boxes", inj (Js.array boxes));
    |]
  |> Promise.map (fun msg ->
      t.cached <- int msg "cached";
      t.requests <- int msg "requests";
      let blobs =
        Array.map
          (fun v -> (int v "index", blob v))
          (Js.to_array (field msg "blobs"))
      in
      let pages = Array.map blob (Js.to_array (field msg "pages")) in
      if not sh.s_whole then
        Option.iter
          (fun s ->
            let add l k =
              if String_tbl.mem sh.s_registered k then l
              else (
                String_tbl.add sh.s_registered k ();
                k :: l)
            in
            let keys = Array.fold_left (fun l (_, b) -> add l b.key) [] blobs in
            let keys = Array.fold_left (fun l b -> add l b.key) keys pages in
            if not (List.is_empty keys) then
              ignore
                (Store.dataset s ~url:sh.s_url ~identity:sh.s_identity keys))
          sh.s_store;
      ( List.map tile (Js.to_array (field msg "tiles") |> Array.to_list),
        blobs,
        pages ))

(* One timer for the earliest retry: a later one asks again, at the frame it causes. *)
let schedule_retry t ~on_change delay =
  let delay = Float.max 10. delay in
  let at = now () +. delay in
  if at <. t.retry_at -. 5. then begin
    t.retry_at <- at;
    ignore
      (Dom_html.window##setTimeout
         (Js.wrap_callback (fun () ->
              if t.retry_at =. at then begin
                t.retry_at <- Float.infinity;
                if not !(t.shared.s_dead) then on_change ()
              end))
         (Js.float delay))
  end

(* Only one viewport query at a time. If the camera moved while waiting,
   the next frame asks for the latest rectangle. Region downloads use a
   separate query and never replace the visible blob descriptors.
   Each level fails and is tried again on its own: with a single delay for all,
   those of a view failing in turn asked again at every frame, without a network. *)
let window ?(aside = 0) t z left top right bottom ~on_change =
  let bounds = (left, top, right, bottom) in
  let place = z + (16 * aside) in
  (* Meanwhile, what the last rectangle had. *)
  let last () =
    match t.views.(place) with
    | Some v -> Some (v.hits, Int_tbl.length v.payloads)
    | None -> Some ([], 0)
  in
  match (t.views.(place), t.failures.(place)) with
  | Some v, _ when Poly.(v.bounds = bounds) ->
      t.descriptors <- v.payloads;
      t.failures.(place) <- None;
      Some (v.hits, Int_tbl.length v.payloads)
  | _, Some f when Poly.(f.f_bounds = bounds) && now () <. f.until ->
      schedule_retry t ~on_change (f.until -. now () +. 5.);
      last ()
  | _ when t.loading -> None
  | _ when !(t.shared.s_dead) -> Some ([], 0)
  | _, failure ->
      t.loading <- true;
      ignore
        (query t ~region:false [| box z left top right bottom |]
        |> Promise.map (fun (tiles, blobs, _) ->
            t.loading <- false;
            t.failures.(place) <- None;
            let payloads = Int_tbl.of_seq (Array.to_seq blobs) in
            t.views.(place) <- Some { bounds; hits = tiles; payloads };
            on_change ())
        |> Promise.catch (fun _ ->
            Gl.report "DEM directory page unavailable";
            t.loading <- false;
            let attempts =
              match failure with Some f -> min 5 (f.attempts + 1) | None -> 1
            in
            let delay =
              Float.min 30000. (1000. *. Float.ldexp 1. (attempts - 1))
            in
            t.failures.(place) <-
              Some { f_bounds = bounds; until = now () +. delay; attempts };
            schedule_retry t ~on_change (delay +. 5.);
            on_change ();
            Promise.resolve ()));
      None

(* Share one opened DEM pack and dem_worker.js across Relief instances (e.g.
   near, middle, and distant 3D views) that open the same URL. *)
let shared_packs : (shared, string) result Promise.t String_tbl.t =
  String_tbl.create 4

let open_shared ~include_flat ~store ~url =
  let key =
    Printf.sprintf "%b:%b:%s" include_flat (Option.is_some store)
      (Store.absolute url)
  in
  match String_tbl.find_opt shared_packs key with
  | Some p -> p
  | None ->
      let ready, resolve_ready, _ = Promise.with_resolvers () in
      let resolved = ref false in
      let finish r =
        if not !resolved then begin
          resolved := true;
          (match r with
          | Error _ -> String_tbl.remove shared_packs key
          | _ -> ());
          resolve_ready r
        end
      in
      (* Spawn dem_worker.js immediately so dem.wasm compiles while the DEM
         manifest is read from OPFS or fetched over the network. *)
      let worker =
        Js.Unsafe.new_obj
          (field Js.Unsafe.global "Worker")
          [| inj (Js.string "dem_worker.js") |]
      in
      let waiting = Int_tbl.create 4 in
      let decodes = Int_tbl.create 16 in
      let decode_fail = Int_tbl.create 16 in
      let on_fatal = ref [] in
      let dead = ref false in
      let parts_ref = ref [||] in
      let identity_ref = ref "" in
      let fail reason =
        if not !dead then (
          dead := true;
          String_tbl.remove shared_packs key;
          ignore (Js.Unsafe.meth_call worker "terminate" [||]);
          let err = js_error reason in
          let rpcs =
            Int_tbl.fold (fun _ (_, reject) acc -> reject :: acc) waiting []
          in
          Int_tbl.clear waiting;
          List.iter (fun reject -> reject err) rpcs;
          let fails = Int_tbl.fold (fun _ f acc -> f :: acc) decode_fail [] in
          Int_tbl.clear decodes;
          Int_tbl.clear decode_fail;
          List.iter (fun f -> f ()) fails;
          finish (Error reason);
          let cbs = !on_fatal in
          on_fatal := [];
          List.iter (fun f -> f reason) cbs)
      in
      let message ev =
        if !dead then ()
        else
          let msg = field ev "data" in
          let error = field msg "error" in
          if not (Js.Unsafe.equals (field msg "page") Js.null) then
            page_request worker dead store url !parts_ref msg
          else if not (Js.Unsafe.equals (field msg "query") Js.null) then
            let id = int msg "query" in
            match Int_tbl.find_opt waiting id with
            | Some (resolve, _) ->
                Int_tbl.remove waiting id;
                resolve msg
            | None -> ()
          else if not (Js.Unsafe.equals error Js.null) then (
            if Js.Unsafe.equals (field msg "reqId") Js.null then
              fail (Js.to_string error)
            else
              let rid = int msg "reqId" in
              Gl.report (Js.to_string error);
              Int_tbl.remove decodes rid;
              match Int_tbl.find_opt decode_fail rid with
              | Some f ->
                  Int_tbl.remove decode_fail rid;
                  f ()
              | None -> ())
          else if not (Js.Unsafe.equals (field msg "samples") Js.null) then (
            let rid = int msg "reqId" in
            Int_tbl.remove decode_fail rid;
            match Int_tbl.find_opt decodes rid with
            | Some on_tile ->
                Int_tbl.remove decodes rid;
                on_tile
                  {
                    index = int msg "index";
                    base = number msg "base";
                    step = number msg "step";
                    samples = field msg "samples";
                    labels = field msg "labels";
                    payload = Js.Opt.to_option (field msg "payload");
                  }
            | None -> ())
          else begin
            let tiles = Array.map tile (Js.to_array (field msg "tiles")) in
            let blobs = Array.map blob (Js.to_array (field msg "blobs")) in
            let parts =
              let raw = field msg "parts" in
              if
                Js.Unsafe.equals raw Js.null
                || Js.Unsafe.equals raw Js.undefined
              then [||]
              else Array.map Js.float_of_number (Js.to_array raw)
            in
            parts_ref := parts;
            let paged = Js.strict_equals (field msg "paged") Js._true in
            let whole = Js.to_bool (field msg "whole") in
            let registered = String_tbl.create 64 in
            Option.iter
              (fun s ->
                let keys =
                  if whole then []
                  else Array.to_list (Array.map (fun b -> b.key) blobs)
                in
                List.iter (fun k -> String_tbl.replace registered k ()) keys;
                ignore (Store.dataset s ~url ~identity:!identity_ref keys))
              store;
            finish
              (Ok
                 {
                   s_identity = !identity_ref;
                   s_paged = paged;
                   s_unique =
                     (if paged then int msg "unique" else Array.length blobs);
                   s_waiting = waiting;
                   s_decodes = decodes;
                   s_decode_fail = decode_fail;
                   s_on_fatal = on_fatal;
                   s_dead = dead;
                   s_registered = registered;
                   s_next = 1;
                   s_worker = worker;
                   s_url = url;
                   s_parts = parts;
                   s_store = store;
                   s_whole = whole;
                   s_tiles = tiles;
                   s_levels = (int msg "min", int msg "max");
                   s_footprint =
                     Option.map
                       (fun v ->
                         ( int v "left",
                           int v "top",
                           int v "right",
                           int v "bottom" ))
                       (Js.Opt.to_option (field msg "footprint"));
                   s_blobs = blobs;
                 })
          end
      in
      Js.Unsafe.set worker (Js.string "onmessage") (Js.wrap_callback message);
      Js.Unsafe.set worker (Js.string "onerror")
        (Js.wrap_callback (fun _ -> fail "worker failed"));
      Js.Unsafe.set worker
        (Js.string "onmessageerror")
        (Js.wrap_callback (fun _ -> fail "worker message error"));
      String_tbl.replace shared_packs key ready;
      ignore
        (Store.fetch_stable_manifest ~load
           ~on_changed:(fun () ->
             (* The tiles still to fetch are checked against the directory that this
                page has: one that changed is refused, not drawn. *)
             Console.console##warn
               (Js.string
                  (Printf.sprintf
                     "%s was replaced: its new relief is for the next visit" url)))
           store url
        |> Promise.map (fun (m : Store.manifest) ->
            if not !dead then begin
              identity_ref := m.identity;
              post worker
                [|
                  ("open", inj m.buf);
                  ("labels", inj Js._false);
                  ("includeFlat", inj (Js.bool include_flat));
                |]
                [| m.buf |]
            end)
        |> Promise.catch (fun _ ->
            fail ("could not load " ^ url);
            Promise.resolve ()));
      ready

let open_pack ~labels ~include_flat ~store ~url ~on_ready ~on_tile ~on_failure
    ~on_error =
  ignore
    (open_shared ~include_flat ~store ~url
    |> Promise.map (function
      | Error reason -> on_error reason
      | Ok sh ->
          if !(sh.s_dead) then on_error ("could not load " ^ url)
          else begin
            sh.s_on_fatal := on_error :: !(sh.s_on_fatal);
            on_ready
              {
                shared = sh;
                labels;
                inflight = Int_tbl.create 16;
                cached = 0;
                requests = 0;
                loading = false;
                failures = Array.make 48 None;
                retry_at = Float.infinity;
                views = Array.make 48 None;
                descriptors = Int_tbl.create 8;
                on_tile;
                on_failure;
              }
          end))

let request t ~retain ~wanted indices =
  let sh = t.shared in
  if !(sh.s_dead) then List.iter t.on_failure indices
  else begin
    let descriptors = t.descriptors in
    let lookup_opt i =
      if not sh.s_paged then
        if i >= 0 && i < Array.length sh.s_blobs then Some sh.s_blobs.(i)
        else None
      else
        match Int_tbl.find_opt descriptors i with
        | Some _ as hit -> hit
        | None ->
            let rec scan z =
              if z < 0 then None
              else
                match t.views.(z) with
                | Some v -> (
                    match Int_tbl.find_opt v.payloads i with
                    | Some _ as hit -> hit
                    | None -> scan (z - 1))
                | None -> scan (z - 1)
            in
            scan (Array.length t.views - 1)
    in
    List.iter (fun i -> Int_tbl.replace t.inflight i ()) indices;
    let fail_tile i =
      if Int_tbl.mem t.inflight i then (
        Int_tbl.remove t.inflight i;
        t.on_failure i)
    in
    let valid =
      List.filter_map
        (fun i ->
          match lookup_opt i with
          | Some b -> Some (i, b)
          | None ->
              fail_tile i;
              None)
        indices
    in
    let deliver i b buf =
      if !(sh.s_dead) || not (Int_tbl.mem t.inflight i) then ()
      else if wanted i then begin
        let rid = sh.s_next in
        sh.s_next <- rid + 1;
        Int_tbl.replace sh.s_decodes rid (fun d ->
            if Int_tbl.mem t.inflight i then (
              Int_tbl.remove t.inflight i;
              t.on_tile d));
        Int_tbl.replace sh.s_decode_fail rid (fun () -> fail_tile i);
        let index = ("index", inj (Js.number_of_float (float i))) in
        let info =
          [|
            index;
            ("reqId", inj (Js.number_of_float (float rid)));
            ("labels", inj (Js.bool t.labels));
            ("retain", inj (Js.bool retain));
            ("offset", inj (Js.number_of_float b.offset));
            ("len", inj (Js.number_of_float (float b.len)));
          |]
        in
        match buf with
        | None -> post sh.s_worker info [||]
        | Some buf ->
            post sh.s_worker
              (Array.append info [| ("buffer", inj buf) |])
              [| buf |]
      end
      else fail_tile i
    in
    let fetch (r : (int * blob) Chunk_policy.range) =
      let part, part_base = Parts.of_offset sh.s_parts r.first in
      let part_url = Parts.part_url sh.s_url part in
      let local_first = r.first -. part_base
      and local_last = r.last -. part_base in
      let result =
        match sh.s_store with
        | Some s ->
            let items =
              List.map
                (fun (_, b) -> (b.key, b.offset -. part_base, b.len))
                r.items
            in
            let p, abort =
              Store.fetch s ~url:part_url ~first:local_first ~last:local_last
                items
            in
            limited p ~abort ~bytes:(local_last -. local_first)
            |> Promise.map (fun (res : Store.fetched) ->
                List.map snd res.chunks)
        | None ->
            range part_url local_first local_last
            |> Promise.map (fun ((buf : Typed_array.arrayBuffer Js.t), whole) ->
                List.map
                  (fun (_, b) ->
                    let offset =
                      b.offset -. if whole then part_base else r.first
                    in
                    slice_checked buf ~offset ~len:b.len)
                  r.items)
      in
      ignore
        (result
        |> Promise.then_
             ~on_error:(fun _ ->
               List.iter (fun (i, _) -> fail_tile i) r.items;
               Promise.resolve ())
             (fun chunks ->
               List.iter2
                 (fun (i, b) -> function
                   | None ->
                       Gl.report "DEM blob differs from directory";
                       fail_tile i
                   | Some _ as buf -> deliver i b buf)
                 r.items chunks;
               Promise.resolve ()))
    in
    let network items =
      List.map (fun ((_, b) as item) -> (b.offset, b.len, item)) items
      |> Chunk_policy.coalesce ~parts:sh.s_parts ~max_length:1048576 ~max_gap:0
      |> List.iter fetch
    in
    if sh.s_whole then List.iter (fun (i, b) -> deliver i b None) valid
    else
      match sh.s_store with
      | None -> network valid
      | Some s ->
          let local, remote =
            List.partition (fun (_, b) -> Store.has s b.key) valid
          in
          network remote;
          List.iter
            (fun (i, b) ->
              ignore
                (Store.get s b.key ~length:b.len
                |> Promise.map (function
                  | None when wanted i && not !(sh.s_dead) -> network [ (i, b) ]
                  | None -> fail_tile i
                  | Some _ as buf -> deliver i b buf)
                |> Promise.catch (fun _ ->
                    fail_tile i;
                    Promise.resolve ())))
            local
  end

let region t ~halo (frame : Map_pack.frame) (bounds : Map_chunk.box) =
  let sh = t.shared in
  let group_by_part blobs pages =
    if Array.length sh.s_parts = 0 then [ (sh.s_url, blobs, pages) ]
    else
      let tbl = Int_tbl.create 8 in
      let add is_page (key, offset, len) =
        let p, base = Parts.of_offset sh.s_parts offset in
        let it = (key, offset -. base, len) in
        let bs, ps =
          match Int_tbl.find_opt tbl p with Some x -> x | None -> ([], [])
        in
        Int_tbl.replace tbl p
          (if is_page then (bs, it :: ps) else (it :: bs, ps))
      in
      List.iter (add false) blobs;
      List.iter (add true) pages;
      Int_tbl.fold
        (fun p (bs, ps) acc ->
          (p, (Parts.part_url sh.s_url p, List.rev bs, List.rev ps)) :: acc)
        tbl []
      |> List.sort (fun (a, _) (b, _) -> Int.compare a b)
      |> List.map snd
  in
  if sh.s_whole then Promise.resolve [ (sh.s_url, [], []) ]
  else
    let world = 2. *. Float.pi *. Mercator.radius in
    let left = 0.5 +. ((frame.origin_x +. bounds.min_x) /. world)
    and right = 0.5 +. ((frame.origin_x +. bounds.max_x) /. world)
    and top = 0.5 -. ((frame.origin_y +. bounds.max_y) /. world)
    and bottom = 0.5 -. ((frame.origin_y +. bounds.min_y) /. world) in
    if sh.s_paged then
      let lo, hi = sh.s_levels in
      let boxes =
        Array.init
          (hi - lo + 1)
          (fun i ->
            let z = lo + i in
            let n = 1 lsl z in
            let at f v = max 0 (min n (int_of_float (f (v *. float n)))) in
            box z (at floor left) (at floor top) (at ceil right)
              (at ceil bottom))
      in
      let item b = (b.key, b.offset, b.len) in
      query t ~region:true ~halo boxes
      |> Promise.map (fun (_, blobs, pages) ->
          group_by_part
            (Array.to_list (Array.map (fun (_, b) -> item b) blobs))
            (Array.to_list (Array.map item pages)))
    else
      let hits = Array.make (count t) false in
      Array.iter
        (fun (v : tile) ->
          let n = float (1 lsl v.z) in
          if
            v.index >= 0
            && float v.x <. right *. n
            && float (v.x + 1) >. left *. n
            && float v.y <. bottom *. n
            && float (v.y + 1) >. top *. n
          then hits.(v.index) <- true)
        sh.s_tiles;
      let items =
        List.filter_map
          (fun i ->
            if hits.(i) then
              let b = sh.s_blobs.(i) in
              Some (b.key, b.offset, b.len)
            else None)
          (List.init (count t) Fun.id)
      in
      Promise.resolve (group_by_part items [])
