open Js_of_ocaml
module Int_tbl = Hashtbl.Make (Int)
module String_tbl = Hashtbl.Make (String)

type t = {
  worker : Js.Unsafe.any;
  waiting : ((Js.Unsafe.any -> unit) * (Promise.error -> unit)) Int_tbl.t;
  dead : bool ref;
  mutable next : int;
  keys : unit String_tbl.t;  (** The keys present, as the worker last said. *)
  pre_manifests : Js.Unsafe.any String_tbl.t;
  mutable pre_held : (string * Js.Unsafe.any) option;
  mutable persisted : bool option;
  verify : bool;  (** Hash what is read, too. *)
  mutable on_network : [ `Lost of string | `Back ] -> unit;
}

let get_field (o : Js.Unsafe.any) name : Js.Unsafe.any =
  Js.Unsafe.get o (Js.string name)

(* Neither undefined nor null (loose equality). *)
let present (x : Js.Unsafe.any) = not (Js.Unsafe.equals x Js.null)
let defined (o : Js.Unsafe.any) name = present (get_field o name)

let to_string (o : Js.Unsafe.any) =
  Js.to_string (Js.Unsafe.coerce o : Js.js_string Js.t)

let to_float (o : Js.Unsafe.any) = Js.float_of_number (Js.Unsafe.coerce o)
let inj = Js.Unsafe.inject
let str s = inj (Js.string s)
let num x = inj (Js.number_of_float x)

let strings (a : Js.Unsafe.any) =
  let a : Js.js_string Js.t Js.js_array Js.t = Js.Unsafe.coerce a in
  List.init a##.length (fun i ->
      Js.to_string (Js.Optdef.get (Js.array_get a i) (fun () -> Js.string "")))

let js_strings l = inj (Js.array (Array.of_list (List.map Js.string l)))

(* A JS Error: its message survives String () under wasm_of_ocaml (an OCaml
   exception shows as "[object WebAssembly.Exception]"). *)
let js_error msg =
  Promise.error_of_any
    (Js.Unsafe.inject (new%js Js.error_constr (Js.string msg)))

let reject_msg msg = Promise.reject (js_error msg)

(* Posts a message with an id; the promise of the worker's answer. *)
let request ?(transfer = [||]) t (fields : (string * Js.Unsafe.any) list) :
    Js.Unsafe.any Promise.t =
  if !(t.dead) then reject_msg "store worker unavailable"
  else
    let id = t.next in
    t.next <- id + 1;
    let p, resolve, reject = Promise.with_resolvers () in
    Int_tbl.replace t.waiting id (resolve, reject);
    let msg = Js.Unsafe.obj (Array.of_list (("id", inj id) :: fields)) in
    ignore
      (Js.Unsafe.meth_call t.worker "postMessage"
         [| inj msg; inj (Js.array transfer) |]);
    p

let on_message t (ev : Js.Unsafe.any) =
  if !(t.dead) then ()
  else
    let d = get_field ev "data" in
    if defined d "ev" then
      match to_string (get_field d "ev") with
      | "stored" -> String_tbl.replace t.keys (to_string (get_field d "key")) ()
      | "added" ->
          List.iter
            (fun k -> String_tbl.replace t.keys k ())
            (strings (get_field d "keys"))
      | "removed" ->
          List.iter (String_tbl.remove t.keys) (strings (get_field d "keys"))
      | "unreachable" -> t.on_network (`Lost (to_string (get_field d "url")))
      | "reachable" -> t.on_network `Back
      | _ -> ()
    else
      let id = int_of_float (to_float (get_field d "id")) in
      match Int_tbl.find_opt t.waiting id with
      | Some (k, _) ->
          Int_tbl.remove t.waiting id;
          k d
      | None -> ()

let hex_digits = "0123456789abcdef"

(* "m": BLAKE2b-128 (manifest versions 6 and 7), "s": SHA-256/128 (version 8); the
   worker hashes a key's bytes with the function its first letter names. *)
let map_key (kind : Map_format.Map_manifest.content_hash) hash =
  let n = String.length hash in
  let b = Bytes.create (1 + (2 * n)) in
  Bytes.unsafe_set b 0
    (match kind with Blake2b_128 -> 'm' | Sha256_128 -> 's');
  for i = 0 to n - 1 do
    let c = Char.code (String.unsafe_get hash i) in
    Bytes.unsafe_set b (1 + (2 * i)) (String.unsafe_get hex_digits (c lsr 4));
    Bytes.unsafe_set b (2 + (2 * i)) (String.unsafe_get hex_digits (c land 0xf))
  done;
  Bytes.unsafe_to_string b

let routing_key hash = map_key Map_format.Map_manifest.Sha256_128 hash

let ask_persist t =
  (* Window only (not in workers): asks the browser not to evict the origin's storage
     under pressure. Headless Chrome answers without a prompt. *)
  let storage =
    Js.Unsafe.get (Js.Unsafe.get Js.Unsafe.global "navigator") "storage"
  in
  if present (Js.Unsafe.get storage "persist") then
    ignore
      (Promise.of_any (Js.Unsafe.meth_call storage "persist" [||])
      |> Promise.map (fun (b : Js.Unsafe.any) ->
          t.persisted <- Some (Js.to_bool (Js.Unsafe.coerce b)))
      |> Promise.catch (fun _ -> Promise.resolve ()))

let mark_warm warm =
  try
    Js.Optdef.iter Dom_html.window##.localStorage (fun ls ->
        let k = Js.string "osm-ng:store-warm" in
        if warm then ls##setItem k (Js.string "1") else ls##removeItem k)
  with _ -> ()

let create ?(cap = -1.) ?(clear = false) ?(verify = false)
    ?(script = "store_worker.js") () =
  let g = Js.Unsafe.global in
  let pre_key = Js.string "__preStore" in
  let pre = Js.Unsafe.get g pre_key in
  let has_pre = present pre in
  if has_pre then Js.Unsafe.delete g pre_key;
  if clear then mark_warm false;
  let use_pre =
    has_pre && cap =. -1. && (not clear)
    && String.equal script "store_worker.js"
  in
  if has_pre && not use_pre then
    ignore
      (Js.Unsafe.meth_call (get_field pre "worker") "terminate" [||]
        : Js.Unsafe.any);
  (* FileSystemSyncAccessHandle is exposed in workers only: the worker tests it at init. *)
  let has_opfs =
    present (Js.Unsafe.get g "Worker")
    &&
    let storage = Js.Unsafe.get (Js.Unsafe.get g "navigator") "storage" in
    present storage && present (Js.Unsafe.get storage "getDirectory")
  in
  if not has_opfs then Promise.resolve None
  else
    let worker_opt =
      if use_pre then Some (get_field pre "worker")
      else
        match Js.Unsafe.new_obj (Js.Unsafe.get g "Worker") [| str script |] with
        | exception _ -> None
        | w -> Some w
    in
    match worker_opt with
    | None -> Promise.resolve None
    | Some worker ->
        let dead = ref false in
        let t =
          {
            worker;
            waiting = Int_tbl.create 64;
            dead;
            next = (if use_pre then 2 else 1);
            keys = String_tbl.create 4096;
            pre_manifests = String_tbl.create 4;
            pre_held = None;
            persisted = None;
            verify;
            on_network = ignore;
          }
        in
        let failed, fail_init, _ = Promise.with_resolvers () in
        let fail_worker msg =
          if not !dead then begin
            dead := true;
            ignore (Js.Unsafe.meth_call worker "terminate" [||]);
            String_tbl.reset t.keys;
            let err = js_error msg in
            let pending =
              Int_tbl.fold (fun _ (_, reject) acc -> reject :: acc) t.waiting []
            in
            Int_tbl.clear t.waiting;
            List.iter (fun reject -> reject err) pending;
            fail_init None
          end
        in
        let attach_handlers () =
          Js.Unsafe.set worker (Js.string "onmessage")
            (inj (Js.wrap_callback (fun ev -> on_message t ev)));
          Js.Unsafe.set worker (Js.string "onerror")
            (inj
               (Js.wrap_callback (fun ev ->
                    let msg =
                      if defined ev "message" then
                        to_string (get_field ev "message")
                      else "worker failed to load"
                    in
                    Console.console##warn (Js.string ("store: " ^ msg));
                    fail_worker msg)));
          Js.Unsafe.set worker
            (Js.string "onmessageerror")
            (inj
               (Js.wrap_callback (fun _ ->
                    Console.console##warn
                      (Js.string "store: worker message error");
                    fail_worker "worker message error")))
        in
        let init_raw =
          if use_pre then Promise.of_any (get_field pre "init")
          else begin
            attach_handlers ();
            request t
              [
                ("op", str "init");
                ("cap", num cap);
                ("clear", inj (Js.bool clear));
              ]
          end
        in
        let init =
          init_raw
          |> Promise.map (fun d ->
              if defined d "error" then begin
                Console.console##warn
                  (Js.string ("store: " ^ to_string (get_field d "error")));
                None
              end
              else begin
                List.iter
                  (fun k -> String_tbl.replace t.keys k ())
                  (strings (get_field d "keys"));
                if defined d "preHeld" then begin
                  let h = get_field d "preHeld" in
                  if defined h "url" then
                    t.pre_held <- Some (to_string (get_field h "url"), h)
                end;
                if defined d "preManifests" then begin
                  let arr : Js.Unsafe.any Js.js_array Js.t =
                    Js.Unsafe.coerce (get_field d "preManifests")
                  in
                  for i = 0 to arr##.length - 1 do
                    Js.Optdef.iter (Js.array_get arr i) (fun m ->
                        if defined m "url" then
                          String_tbl.replace t.pre_manifests
                            (to_string (get_field m "url"))
                            m)
                  done
                end;
                if use_pre then begin
                  attach_handlers ();
                  let evs : Js.Unsafe.any Js.js_array Js.t =
                    Js.Unsafe.coerce (Js.Unsafe.meth_call pre "takeEvents" [||])
                  in
                  for i = 0 to evs##.length - 1 do
                    Js.Optdef.iter (Js.array_get evs i) (on_message t)
                  done
                end;
                ask_persist t;
                Some t
              end)
          |> Promise.catch (fun _ -> Promise.resolve None)
        in
        (* A worker that never answers (it failed to load): run without it. *)
        let timer = ref None in
        let timeout =
          Promise.make (fun ~resolve ~reject:_ ->
              timer :=
                Some
                  (Dom_html.window##setTimeout
                     (Js.wrap_callback (fun () -> resolve None))
                     (Js.float 15000.)))
        in
        Promise.race [ init; failed; timeout ]
        |> Promise.map (fun r ->
            Option.iter (fun id -> Dom_html.window##clearTimeout id) !timer;
            if Option.is_none r then fail_worker "store init failed";
            r)

let has t k = String_tbl.mem t.keys k
let forget t k = String_tbl.remove t.keys k
let verify t = t.verify
let set_on_network t f = t.on_network <- f
let key_count t = String_tbl.length t.keys

let get t key ~length =
  request t
    [
      ("op", str "get");
      ("key", str key);
      ("length", inj length);
      ("verify", inj (Js.bool t.verify));
    ]
  |> Promise.map (fun d ->
      if defined d "miss" || defined d "error" then begin
        String_tbl.remove t.keys key;
        None
      end
      else
        Some
          (Js.Unsafe.coerce (get_field d "buf") : Typed_array.arrayBuffer Js.t))

type fetched = {
  status : int;
  bytes : int;
  chunks : (string * Typed_array.arrayBuffer Js.t option) list;
}

let absolute url : string =
  Js.to_string
    (Js.Unsafe.get
       (Js.Unsafe.new_obj
          (Js.Unsafe.get Js.Unsafe.global "URL")
          [| str url; Js.Unsafe.get Dom_html.document "baseURI" |])
       "href")

let fetch t ~url ~first ~last ?(store = true) items =
  let id = t.next in
  let items =
    inj
      (Js.array
         (Array.of_list
            (List.map
               (fun (k, off, len) ->
                 Js.array [| str k; num off; num (float len) |])
               items)))
  in
  let p =
    request t
      [
        ("op", str "fetch");
        ("url", str (absolute url));
        ("first", num first);
        ("last", num last);
        ("items", items);
        ("store", inj (Js.bool store));
      ]
    |> Promise.then_ (fun d ->
        if defined d "error" then reject_msg (to_string (get_field d "error"))
        else
          let chunks_raw = get_field d "chunks" in
          if not (present chunks_raw) then
            reject_msg "malformed store fetch response"
          else
            let chunks : Js.Unsafe.any Js.js_array Js.t =
              Js.Unsafe.coerce chunks_raw
            in
            let rec parse i acc =
              if i < 0 then Promise.resolve acc
              else
                match Js.Optdef.to_option (Js.array_get chunks i) with
                | None -> reject_msg "malformed store fetch response"
                | Some entry -> (
                    let c : Js.Unsafe.any Js.js_array Js.t =
                      Js.Unsafe.coerce entry
                    in
                    match
                      ( Js.Optdef.to_option (Js.array_get c 0),
                        Js.Optdef.to_option (Js.array_get c 1) )
                    with
                    | Some k, Some b ->
                        let buf =
                          if present b then Some (Js.Unsafe.coerce b) else None
                        in
                        parse (i - 1) ((to_string k, buf) :: acc)
                    | _ -> reject_msg "malformed store fetch response")
            in
            parse (chunks##.length - 1) []
            |> Promise.map (fun chunks ->
                {
                  status = int_of_float (to_float (get_field d "status"));
                  bytes = int_of_float (to_float (get_field d "bytes"));
                  chunks;
                }))
  in
  let abort () =
    if not !(t.dead) then
      ignore
        (Js.Unsafe.meth_call t.worker "postMessage"
           [|
             inj
               (Js.Unsafe.obj
                  [| ("op", str "abort"); ("fetch", inj id); ("id", inj (-1)) |]);
           |])
  in
  (p, abort)

let port t =
  if !(t.dead) then None
  else
    let ch = Js.Unsafe.new_obj Js.Unsafe.global##._MessageChannel [||] in
    let p1 = get_field ch "port1" and p2 = get_field ch "port2" in
    ignore
      (Js.Unsafe.meth_call t.worker "postMessage"
         [|
           inj
             (Js.Unsafe.obj
                [| ("op", str "port"); ("id", inj (-1)); ("port", p1) |]);
           inj (Js.array [| p1 |]);
         |]
        : Js.Unsafe.any);
    Some p2

let put t key (buf : Typed_array.arrayBuffer Js.t) =
  ignore
    (request t
       ~transfer:[| inj buf |]
       [ ("op", str "put"); ("key", str key); ("buf", inj buf) ]
    |> Promise.catch (fun _ -> Promise.resolve (inj Js.null)))

let remove t keys =
  List.iter (String_tbl.remove t.keys) keys;
  ignore
    (request t [ ("op", str "remove"); ("keys", js_strings keys) ]
    |> Promise.catch (fun _ -> Promise.resolve (inj Js.null)))

(* ---- Manifests ---- *)

type origin = Network | Stored

type manifest = {
  buf : Typed_array.arrayBuffer Js.t;
  origin : origin;
  identity : string;
  previous : string option;
}

let opt_string d name =
  if defined d name then Some (to_string (get_field d name)) else None

let fetch_network url =
  let init : Fetch.requestInit Js.t =
    Js.Unsafe.obj [| ("cache", str "no-cache") |]
  in
  Fetch.fetch_with_init (Js.string url) init
  |> Promise.then_ (fun (r : Fetch.response Js.t) ->
      if not (Js.to_bool r##.ok) then
        reject_msg (Printf.sprintf "%s: HTTP %d" url r##.status)
      else r##arrayBuffer)

let after ms =
  Promise.make (fun ~resolve ~reject:_ ->
      ignore
        (Dom_html.window##setTimeout (Js.wrap_callback resolve) (Js.float ms)))

let default_wait = 250.

let fetch_manifest ?(load = fetch_network) ?(wait = default_wait)
    ?(prefer_stored = false) ?(on_later = ignore) store url =
  match store with
  | None ->
      load url
      |> Promise.map (fun buf ->
          { buf; origin = Network; identity = ""; previous = None })
  | Some t ->
      let key = absolute url in
      let start_net () =
        load url
        |> Promise.then_
             ~on_error:(fun e -> Promise.resolve (Error e))
             (fun b -> Promise.resolve (Ok b))
      in
      let parse_stored d =
        if defined d "miss" || defined d "error" then None
        else
          Some
            {
              buf = Js.Unsafe.coerce (get_field d "buf");
              origin = Stored;
              identity = to_string (get_field d "identity");
              previous = opt_string d "previous";
            }
      in
      (* [offline]: not the version kept for this visit, whose files could not be
         fetched. *)
      let stored ~offline =
        match String_tbl.find_opt t.pre_manifests key with
        | Some d ->
            String_tbl.remove t.pre_manifests key;
            Promise.resolve (parse_stored d)
        | None ->
            request t
              [
                ("op", str "manifest");
                ("url", str key);
                ("offline", inj (Js.bool offline));
              ]
            |> Promise.map parse_stored
            |> Promise.catch (fun _ -> Promise.resolve None)
      in
      (* The worker gets a copy: the page keeps reading this buffer in place. *)
      let send ?(more = []) (buf : Typed_array.arrayBuffer Js.t) =
        let copy = buf##slice 0 buf##.byteLength in
        request t
          ~transfer:[| inj copy |]
          ([ ("op", str "manifest"); ("url", str key); ("bytes", inj copy) ]
          @ more)
      in
      let from_network (buf : Typed_array.arrayBuffer Js.t) =
        let fallback =
          { buf; origin = Network; identity = ""; previous = None }
        in
        send buf
        |> Promise.map (fun d ->
            if defined d "error" then fallback
            else begin
              mark_warm true;
              let identity = to_string (get_field d "identity") in
              let previous =
                match opt_string d "previous" with
                | Some p when not (String.equal p identity) -> Some p
                | _ -> None
              in
              { buf; origin = Network; identity; previous }
            end)
        |> Promise.catch (fun _ -> Promise.resolve fallback)
      in
      let revalidate_with net m =
        ignore
          (Promise.then_
             (function
               | Error _ -> Promise.resolve ()
               | Ok buf ->
                   send ~more:[ ("later", inj Js._true) ] buf
                   |> Promise.map (fun d ->
                       if
                         (not (defined d "error"))
                         && Js.to_bool
                              (Js.Unsafe.coerce (get_field d "changed"))
                       then on_later ()))
             net
           |> Promise.catch (fun _ -> Promise.resolve ())
            : unit Promise.t);
        Promise.resolve m
      in
      if prefer_stored then
        stored ~offline:(not (Js.to_bool Dom_html.window##.navigator##.onLine))
        |> Promise.then_ (function
          | Some m ->
              mark_warm true;
              (* Defer background revalidation until after startup settles so
                 repeat visits don't contend on HTTP/OPFS before first draw. *)
              ignore
                (after 1500.
                 |> Promise.then_ (fun () ->
                     revalidate_with (start_net ()) m |> Promise.map ignore)
                 |> Promise.catch (fun _ -> Promise.resolve ())
                  : unit Promise.t);
              Promise.resolve m
          | None ->
              Promise.then_
                (function
                  | Ok buf -> from_network buf | Error e -> Promise.reject e)
                (start_net ()))
      else
        let net = start_net () in
        (* The network's answer when it comes in time; else the stored copy, without
           waiting for a slow network: its answer is then for the next visit. *)
        Promise.race
          [
            Promise.map (fun r -> `Net r) net;
            Promise.map (fun () -> `Late) (after wait);
          ]
        |> Promise.then_ (function
          | `Net (Ok buf) ->
              String_tbl.remove t.pre_manifests key;
              from_network buf
          | `Net (Error e) ->
              stored ~offline:true
              |> Promise.then_ (function
                | Some m -> Promise.resolve m
                | None -> Promise.reject e)
          | `Late ->
              stored
                ~offline:(not (Js.to_bool Dom_html.window##.navigator##.onLine))
              |> Promise.then_ (function
                | None ->
                    Promise.then_
                      (function
                        | Ok buf -> from_network buf
                        | Error e -> Promise.reject e)
                      net
                | Some m -> revalidate_with net m))

let keep_aside t ~url (buf : Typed_array.arrayBuffer Js.t) =
  let copy = buf##slice 0 buf##.byteLength in
  request t
    ~transfer:[| inj copy |]
    [
      ("op", str "manifest");
      ("url", str (absolute url));
      ("bytes", inj copy);
      ("later", inj Js._true);
    ]
  |> Promise.then_ (fun d ->
      if defined d "error" then reject_msg (to_string (get_field d "error"))
      else Promise.resolve (to_string (get_field d "identity")))

let dataset t ~url ~identity keys =
  request t
    [
      ("op", str "dataset");
      ("url", str (absolute url));
      ("identity", str identity);
      ("keys", js_strings keys);
    ]
  |> Promise.map (fun d ->
      if defined d "error" then 0
      else int_of_float (to_float (get_field d "dropped")))

(* ---- Regions ---- *)

let pin t ~tag keys =
  request t [ ("op", str "pin"); ("tag", str tag); ("keys", js_strings keys) ]
  |> Promise.map ignore

let unpin t ~tag =
  request t [ ("op", str "unpin"); ("tag", str tag) ] |> Promise.map ignore

type region = {
  name : string;
  box : float array;
  bytes : float;
  keys : string list;
  update : bool;
}

type manifests = {
  map : string * Typed_array.arrayBuffer Js.t;
  routing : (string * Typed_array.arrayBuffer Js.t) option;
}

let commit_regions t ~tag ~current v regions =
  let transfer = ref [] in
  let manifest (url, (buf : Typed_array.arrayBuffer Js.t)) =
    let copy = buf##slice 0 buf##.byteLength in
    transfer := inj copy :: !transfer;
    inj (Js.Unsafe.obj [| ("url", str (absolute url)); ("bytes", inj copy) |])
  in
  let map = manifest v.map in
  let routing =
    match v.routing with None -> inj Js.null | Some r -> manifest r
  in
  let region r =
    Js.Unsafe.obj
      [|
        ("name", str r.name);
        ("box", inj (Js.array (Array.map Js.number_of_float r.box)));
        ("bytes", num r.bytes);
        ("keys", js_strings r.keys);
        ("update", inj (Js.bool r.update));
      |]
  in
  request t ~transfer:(Array.of_list !transfer)
    [
      ("op", str "region");
      ("tag", str tag);
      ("map", map);
      ("routing", routing);
      ("current", inj (Js.bool current));
      ("regions", inj (Js.array (Array.of_list (List.map region regions))));
    ]
  |> Promise.map (fun d ->
      if defined d "error" then Error (to_string (get_field d "error"))
      else Ok ())

let delete_region t ~running name =
  request t
    [
      ("op", str "regionDelete");
      ("name", str name);
      ("running", inj (Js.bool running));
    ]
  |> Promise.map ignore

type held = {
  h_identity : string;
  h_buf : Typed_array.arrayBuffer Js.t;
  h_routing : (string * string * Typed_array.arrayBuffer Js.t) option;
  h_same : bool;
}

let parse_held d =
  if defined d "miss" || defined d "error" then None
  else
    let buf o : Typed_array.arrayBuffer Js.t =
      Js.Unsafe.coerce (get_field o "buf")
    in
    Some
      {
        h_identity = to_string (get_field d "identity");
        h_buf = buf d;
        h_routing =
          (if defined d "routing" then
             let r = get_field d "routing" in
             Some
               ( to_string (get_field r "url"),
                 to_string (get_field r "identity"),
                 buf r )
           else None);
        h_same = Js.to_bool (Js.Unsafe.coerce (get_field d "same"));
      }

let held t url =
  let key = absolute url in
  match t.pre_held with
  | Some (u, d) when String.equal u key ->
      t.pre_held <- None;
      Promise.resolve (parse_held d)
  | _ ->
      request t [ ("op", str "held"); ("url", str key) ]
      |> Promise.map parse_held
      |> Promise.catch (fun _ -> Promise.resolve None)

let add_held_keys t ~url keys =
  ignore
    (request t
       [
         ("op", str "heldKeys");
         ("url", str (absolute url));
         ("keys", js_strings keys);
       ]
    |> Promise.catch (fun _ -> Promise.resolve (inj Js.null)))

(* ---- Control ---- *)

let sync t =
  request t [ ("op", str "sync") ]
  |> Promise.map ignore
  |> Promise.catch (fun _ -> Promise.resolve ())

let idle t = request t [ ("op", str "idle") ] |> Promise.map ignore

let clear t =
  mark_warm false;
  request t [ ("op", str "clear") ]
  |> Promise.map (fun _ -> String_tbl.reset (t : t).keys)

let clear_cache t = request t [ ("op", str "clearCache") ] |> Promise.map ignore

let set_cap t cap =
  ignore
    (request t [ ("op", str "cap"); ("cap", num cap) ]
    |> Promise.catch (fun _ -> Promise.resolve (inj Js.null)))

let stats ?(keys = false) t =
  request t [ ("op", str "stats"); ("keys", inj (Js.bool keys)) ]
  |> Promise.map (fun d ->
      Js.Unsafe.set d (Js.string "mirror") (inj (key_count t));
      Js.Unsafe.set d (Js.string "persisted")
        (match t.persisted with
        | Some b -> inj (Js.bool b)
        | None -> inj Js.null);
      d)

let persisted t = t.persisted
