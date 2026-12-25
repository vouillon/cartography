(* The worker that applies the patches of the chunks of a map and of its routing
   (Map_format.Patch_set) when downloaded regions are updated. The page (patches.ml) starts
   it for an update and chooses the patches (Map_format.Patch_plan); the worker fetches them
   by range, reads their references from the offline store and puts the chunks it makes
   there, through a port of its own. The store checks each against its hash, as any chunk:
   what this worker does is not trusted. The chunks of the versions between, which are made
   on the way, have no known hash: if one is wrong, so are those made from it.

   Pipelined execution: synchronous RFC 1951 raw inflate in Wasm (no DecompressionStream),
   parallel reference reads from the store, up to [max_put_batches] concurrent batched
   store puts ([putMany]) so CPU repacking overlaps with store SHA-256 hashing and OPFS
   writes, next-window range prefetching, batched item notifications, and worker reuse
   via [reset].

   Page -> worker:
     init {port}
     reset {}
     gone {url}
     prefetch {fetch: [{url, first, last}]}
     window {fetch: [{url, first, last, patches: [[id, offset, length]]}],
             nodes: [{id, refs}], items: [{key, kind, node}], forget: [id]}
   Worker -> page:
     ready
     received {url, bytes}
     failed {url, error, network}
     working
     items {items: [[index, error]]}  (error null: stored; "": not fetched; else message)
     done *)
open Js_of_ocaml
open Map_format

let inj = Js.Unsafe.inject
let str s = inj (Js.string s)

let field (o : Js.Unsafe.any) name : Js.Unsafe.any =
  Js.Unsafe.get o (Js.string name)

let present (x : Js.Unsafe.any) = not (Js.Unsafe.equals x Js.null)
let to_float (o : Js.Unsafe.any) = Js.float_of_number (Js.Unsafe.coerce o)
let to_int o = int_of_float (to_float o)
let to_string (o : Js.Unsafe.any) = Js.to_string (Js.Unsafe.coerce o)

let elements (o : Js.Unsafe.any) =
  Array.to_list
    (Js.to_array (Js.Unsafe.coerce o : Js.Unsafe.any Js.js_array Js.t))

let now () : float =
  Js.float_of_number
    (Js.Unsafe.meth_call Js.Unsafe.global##.performance "now" [||])

let post fields =
  ignore
    (Js.Unsafe.meth_call Js.Unsafe.global "postMessage"
       [| inj (Js.Unsafe.obj (Array.of_list fields)) |]
      : Js.Unsafe.any)

exception Failed of string

let fail fmt = Printf.ksprintf (fun s -> raise (Failed s)) fmt

(* A patch that could not be fetched, which the page knows. *)
exception Not_fetched

let error_text = function
  | Not_fetched -> "not fetched"
  | Failed s | Container.Format_error s -> s
  | e -> Printexc.to_string e

(* An OCaml exception as a JS Error, whose message survives a promise. *)
let reject e =
  Promise.reject
    (Promise.error_of_any
       (inj (new%js Js.error_constr (Js.string (error_text e)))))

let ( let* ) p f =
  Promise.then_ (fun x -> match f x with q -> q | exception e -> reject e) p

(* ---- The store ---- *)

module Int_tbl = Hashtbl.Make (Int)
module String_tbl = Hashtbl.Make (String)

let port : Js.Unsafe.any option ref = ref None
let waiting : (Js.Unsafe.any -> unit) Int_tbl.t = Int_tbl.create 16
let next = ref 0

let ask ?(transfer = [||]) fields =
  match !port with
  | None -> fail "no store"
  | Some p ->
      incr next;
      let id = !next in
      Promise.make (fun ~resolve ~reject:_ ->
          Int_tbl.replace waiting id resolve;
          ignore
            (Js.Unsafe.meth_call p "postMessage"
               [|
                 inj (Js.Unsafe.obj (Array.of_list (("id", inj id) :: fields)));
                 inj (Js.array transfer);
               |]
              : Js.Unsafe.any))

let open_port p =
  Js.Unsafe.set p (Js.string "onmessage")
    (Js.wrap_callback (fun (ev : Js.Unsafe.any) ->
         let d = field ev "data" in
         let id = to_int (field d "id") in
         match Int_tbl.find_opt waiting id with
         | Some k ->
             Int_tbl.remove waiting id;
             k d
         | None -> ()));
  port := Some p

(* ---- References ---- *)

let kind_of code =
  match Chunk_unpack.of_code code with
  | Some k -> k
  | None -> fail "unknown kind %d" code

(* The last chunks unpacked, by key in the store or by node: neighbours share them. In two
   halves: once the young ones take [half] bytes they become the old ones, and the old ones
   go, but those used since. *)
let half = 3 * 1024 * 1024
let young : string String_tbl.t ref = ref (String_tbl.create 64)
let old : string String_tbl.t ref = ref (String_tbl.create 64)
let young_bytes = ref 0

let keep key s =
  if !young_bytes > half then begin
    old := !young;
    young := String_tbl.create 64;
    young_bytes := 0
  end;
  if not (String_tbl.mem !young key) then begin
    String_tbl.replace !young key s;
    young_bytes := !young_bytes + String.length s
  end

let kept key =
  match String_tbl.find_opt !young key with
  | Some s -> Some s
  | None ->
      let s = String_tbl.find_opt !old key in
      Option.iter (keep key) s;
      s

(* Deduplicate concurrent store reads for the same reference key. *)
let inflight_stored : string Promise.t String_tbl.t = String_tbl.create 16

let stored ~key ~kind ~length =
  match kept key with
  | Some s -> Promise.resolve s
  | None -> (
      match String_tbl.find_opt inflight_stored key with
      | Some p -> p
      | None ->
          let p =
            let* d =
              ask
                [
                  ("op", str "get");
                  ("key", str key);
                  ("length", length);
                  ("verify", inj Js._false);
                ]
            in
            let buf = field d "buf" in
            if not (present buf) then fail "reference %s not in the store" key;
            let s = Typed_array.String.of_arrayBuffer (Js.Unsafe.coerce buf) in
            let s =
              match Chunk_unpack.deflated kind s with
              | None -> s
              | Some (length, pos) -> Zlib_inflate.raw ~pos ~length s
            in
            let s = Chunk_unpack.unpack kind s in
            keep key s;
            Promise.resolve s
          in
          String_tbl.replace inflight_stored key p;
          let drop _ =
            (match String_tbl.find_opt inflight_stored key with
            | Some p' when p' == p -> String_tbl.remove inflight_stored key
            | _ -> ());
            ()
          in
          p
          |> Promise.then_
               ~on_error:(fun e ->
                 drop ();
                 Promise.reject e)
               (fun s ->
                 drop ();
                 Promise.resolve s))

(* ---- Patches ---- *)

type source =
  | Node of string
  | Stored of { key : string; kind : Chunk_unpack.kind; length : Js.Unsafe.any }

type node = {
  refs : source list;
  mutable patch : string option;  (** [None]: not come, or it could not. *)
  mutable coming : unit Promise.t;
}

let nodes : node String_tbl.t = String_tbl.create 256

let find id =
  match String_tbl.find_opt nodes id with
  | Some n -> n
  | None -> fail "no node %s" id

let come_ready id =
  let seen = String_tbl.create 8 in
  let rec go id =
    if String_tbl.mem seen id then true
    else begin
      String_tbl.replace seen id ();
      let n = find id in
      Option.is_some n.patch
      && List.for_all (function Node id -> go id | Stored _ -> true) n.refs
    end
  in
  try go id with Failed _ -> false

(* Once all the patches that a node needs have come, or failed to. *)
let come id =
  let seen = String_tbl.create 16 and coming = ref [] in
  let rec go id =
    if not (String_tbl.mem seen id) then begin
      String_tbl.replace seen id ();
      let n = find id in
      coming := n.coming :: !coming;
      List.iter (function Node id -> go id | Stored _ -> ()) n.refs
    end
  in
  go id;
  let missing () =
    String_tbl.fold
      (fun id () m -> m || Option.is_none (find id).patch)
      seen false
  in
  let* _ = Promise.all !coming in
  if missing () then raise Not_fetched;
  Promise.resolve ()

let rec make id =
  match kept id with
  | Some s -> Promise.resolve s
  | None ->
      let n = find id in
      let patch =
        match n.patch with Some p -> p | None -> raise Not_fetched
      in
      let h = Chunk_patch.header patch in
      let* references =
        match n.refs with
        | [] -> Promise.resolve []
        | [ Node id ] -> Promise.map (fun s -> [ s ]) (make id)
        | [ Stored { key; kind; length } ] ->
            Promise.map (fun s -> [ s ]) (stored ~key ~kind ~length)
        | refs ->
            Promise.all
              (List.map
                 (function
                   | Node id -> make id
                   | Stored { key; kind; length } -> stored ~key ~kind ~length)
                 refs)
      in
      let payload = Zlib_inflate.raw ~pos:h.pos ~length:h.payload patch in
      let s = Chunk_patch.apply h ~references ~payload in
      keep id s;
      Promise.resolve s

let repack_buf ~kind s =
  let chunk = Chunk_unpack.repack kind s in
  let u8 = Typed_array.Bytes.to_uint8Array (Bytes.unsafe_of_string chunk) in
  let buf = u8##.buffer in
  if buf##.byteLength = String.length chunk then buf
  else buf##slice u8##.byteOffset (u8##.byteOffset + String.length chunk)

let put_many items =
  let arr =
    Array.of_list items
    |> Array.map (fun (_, key, buf) -> inj (Js.array [| str key; inj buf |]))
    |> Js.array
  in
  let transfer =
    Array.of_list items |> Array.map (fun (_, _, buf) -> inj buf)
  in
  let* d = ask ~transfer [ ("op", str "putMany"); ("items", inj arr) ] in
  let ok = field d "ok" in
  if not (present ok) then fail "store putMany failed";
  let flags = elements ok in
  if List.length flags <> List.length items then fail "store putMany mismatch";
  Promise.resolve
    (List.map2
       (fun (index, key, _) f ->
         if present f && Js.to_bool (Js.Unsafe.coerce f) then (index, Ok ())
         else (index, Error (Printf.sprintf "%s: wrong hash, or not stored" key)))
       items flags)

let error_string e =
  try
    Js.to_string (Js.Unsafe.meth_call (Promise.error_to_any e) "toString" [||])
  with _ -> "error"

let attempt f =
  (let* () = Promise.resolve () in
   let* x = f () in
   Promise.resolve (Ok x))
  |> Promise.catch (fun e -> Promise.resolve (Error (error_string e)))

type fetch_result =
  ( Typed_array.arrayBuffer Js.t * int,
    [ `Http of string | `Network of string ] )
  result

let fetch url ~first ~last : fetch_result Promise.t =
  let init : Fetch.requestInit Js.t = Js.Unsafe.obj [||] in
  init##.headers :=
    Fetch.headers_of_list [ ("Range", Printf.sprintf "bytes=%d-%d" first last) ];
  Fetch.fetch_with_init (Js.string url) init
  |> Promise.then_ (fun (r : Fetch.response Js.t) ->
      let status = r##.status in
      if status <> 206 && status <> 200 then
        Promise.resolve
          (Error (`Http (Printf.sprintf "%s: HTTP %d" url status)))
      else
        Promise.map
          (fun buf -> Ok (buf, if status = 200 then 0 else first))
          r##arrayBuffer)
  |> Promise.catch (fun e ->
      Promise.resolve (Error (`Network (error_string e))))

(* As [attempt] gives it. *)
let not_fetched = "Error: not fetched"

type request = {
  url : string;
  first : int;
  last : int;
  on_done : (Typed_array.arrayBuffer Js.t * int) option -> unit;
}

(* What is known of a file: until its first answer, no other request. *)
type file = Asked | There | Gone

let files : file String_tbl.t = String_tbl.create 8
let waiting_requests : request list ref = ref []
let under_way = ref 0
let max_requests = 3

(* Prefetched ranges for the next window, keyed by "url\000first\000last". *)
let range_key url first last = Printf.sprintf "%s\000%d\000%d" url first last

let prefetched :
    (Typed_array.arrayBuffer Js.t * int) option Promise.t String_tbl.t =
  String_tbl.create 8

let rec pump () =
  if !under_way < max_requests then (
    let known r = String_tbl.find_opt files r.url in
    let gone, others =
      List.partition
        (fun r -> match known r with Some Gone -> true | _ -> false)
        !waiting_requests
    in
    List.iter (fun r -> r.on_done None) gone;
    waiting_requests := others;
    match
      List.find_opt
        (fun r -> match known r with Some Asked -> false | _ -> true)
        others
    with
    | None -> ()
    | Some r ->
        waiting_requests := List.filter (fun r' -> r' != r) others;
        if Option.is_none (known r) then String_tbl.replace files r.url Asked;
        incr under_way;
        ignore (answer r : unit Promise.t);
        pump ())

and answer r =
  let* a = fetch r.url ~first:r.first ~last:r.last in
  let got =
    match a with
    | Error (`Http e) ->
        (* Nor would its other ranges be there; the other files may be. *)
        String_tbl.replace files r.url Gone;
        post
          [
            ("op", str "failed");
            ("url", str r.url);
            ("error", str e);
            ("network", inj Js._false);
          ];
        None
    | Error (`Network e) ->
        String_tbl.replace files r.url Gone;
        post
          [
            ("op", str "failed");
            ("url", str r.url);
            ("error", str e);
            ("network", inj Js._true);
          ];
        None
    | Ok ((buf : Typed_array.arrayBuffer Js.t), base) ->
        String_tbl.replace files r.url There;
        post
          [
            ("op", str "received");
            ("url", str r.url);
            ("bytes", inj buf##.byteLength);
          ];
        Some (buf, base)
  in
  r.on_done got;
  decr under_way;
  pump ();
  Promise.resolve ()

let enqueue_fetch url ~first ~last =
  let p, resolve, _ = Promise.with_resolvers () in
  waiting_requests :=
    !waiting_requests @ [ { url; first; last; on_done = resolve } ];
  pump ();
  p

let extract_patches url patches = function
  | None -> ()
  | Some ((buf : Typed_array.arrayBuffer Js.t), base) ->
      let cut = ref false in
      List.iter
        (fun (n, offset, length) ->
          let pos = offset - base in
          if pos < 0 || length < 0 || length > buf##.byteLength - pos then
            cut := true
          else
            n.patch <-
              Some
                (Typed_array.String.of_uint8Array
                   (new%js Typed_array.uint8Array_inBuffer buf pos length)))
        patches;
      if !cut then
        post
          [
            ("op", str "failed");
            ("url", str url);
            ("error", str (url ^ ": a truncated answer"));
            ("network", inj Js._false);
          ]

let source o =
  if Js.Unsafe.equals (Js.typeof o) (Js.string "string") then Node (to_string o)
  else
    match elements o with
    | [ key; kind; length ] ->
        Stored { key = to_string key; kind = kind_of (to_int kind); length }
    | _ -> fail "bad reference"

let on_prefetch d =
  List.iter
    (fun r ->
      let url = to_string (field r "url")
      and first = to_int (field r "first")
      and last = to_int (field r "last") in
      let k = range_key url first last in
      if not (String_tbl.mem prefetched k) then
        String_tbl.replace prefetched k (enqueue_fetch url ~first ~last))
    (elements (field d "fetch"))

let on_reset () =
  String_tbl.clear nodes;
  String_tbl.clear files;
  String_tbl.clear prefetched;
  String_tbl.clear inflight_stored;
  waiting_requests := [];
  young := String_tbl.create 64;
  old := String_tbl.create 64;
  young_bytes := 0

let max_put_batches = 2
let put_batch_items = 16
let put_batch_bytes = 512 * 1024

let on_window d =
  List.iter
    (fun n ->
      String_tbl.replace nodes
        (to_string (field n "id"))
        {
          refs = List.map source (elements (field n "refs"));
          patch = None;
          coming = Promise.resolve ();
        })
    (elements (field d "nodes"));
  List.iter
    (fun r ->
      let url = to_string (field r "url")
      and first = to_int (field r "first")
      and last = to_int (field r "last") in
      let k = range_key url first last in
      let fetched =
        match String_tbl.find_opt prefetched k with
        | Some p ->
            String_tbl.remove prefetched k;
            p
        | None -> enqueue_fetch url ~first ~last
      in
      let patches =
        List.map
          (fun p ->
            match elements p with
            | [ id; offset; length ] ->
                (find (to_string id), to_int offset, to_int length)
            | _ -> fail "bad patch")
          (elements (field r "patches"))
      in
      let coming = Promise.map (extract_patches url patches) fetched in
      List.iter (fun (n, _, _) -> n.coming <- coming) patches)
    (elements (field d "fetch"));
  let batch = ref []
  and flush_timer = ref None
  and last_flush = ref (now ())
  and last_work = ref 0. in
  let clear_flush_timer () =
    Option.iter
      (fun id ->
        ignore
          (Js.Unsafe.fun_call Js.Unsafe.global##.clearTimeout [| id |]
            : Js.Unsafe.any))
      !flush_timer;
    flush_timer := None
  in
  let flush_items () =
    clear_flush_timer ();
    if not (List.is_empty !batch) then begin
      let items =
        List.rev !batch
        |> List.map (fun (index, err) -> inj (Js.array [| inj index; err |]))
        |> Array.of_list |> Js.array
      in
      batch := [];
      last_flush := now ();
      post [ ("op", str "items"); ("items", inj items) ]
    end
  in
  let record index r =
    let err =
      match r with
      | Ok () -> inj Js.null
      | Error e when String.equal e not_fetched -> str ""
      | Error e -> str e
    in
    batch := (index, err) :: !batch;
    if List.length !batch >= 16 || now () -. !last_flush >=. 50. then
      flush_items ()
    else if Option.is_none !flush_timer then
      flush_timer :=
        Some
          (Js.Unsafe.fun_call
             Js.Unsafe.global##.setTimeout
             [| inj (Js.wrap_callback flush_items); inj (Js.float 50.) |])
  in
  let ping_working () =
    let t = now () in
    if t -. !last_work >=. 1000. then begin
      last_work := t;
      post [ ("op", str "working") ]
    end
  in
  let in_flight : unit Promise.t Queue.t = Queue.create () in
  let put_buf = ref [] and put_count = ref 0 and put_bytes = ref 0 in
  let rec drain_to limit =
    if Queue.length in_flight <= limit then Promise.resolve ()
    else
      let p = Queue.pop in_flight in
      let* () = p in
      drain_to limit
  in
  let flush_puts () =
    if !put_count = 0 then Promise.resolve ()
    else begin
      let items = List.rev !put_buf in
      put_buf := [];
      put_count := 0;
      put_bytes := 0;
      let p =
        attempt (fun () -> put_many items)
        |> Promise.map (function
          | Ok results -> List.iter (fun (index, r) -> record index r) results
          | Error e ->
              List.iter (fun (index, _, _) -> record index (Error e)) items)
      in
      Queue.push p in_flight;
      drain_to (max_put_batches - 1)
    end
  in
  let rec go index = function
    | [] ->
        let* () = flush_puts () in
        let* () = drain_to 0 in
        flush_items ();
        List.iter
          (fun id ->
            let id = to_string id in
            String_tbl.remove nodes id;
            String_tbl.remove !young id;
            String_tbl.remove !old id)
          (elements (field d "forget"));
        post [ ("op", str "done") ];
        Promise.resolve ()
    | item :: rest -> (
        let id = to_string (field item "node")
        and key = to_string (field item "key")
        and kind_code = to_int (field item "kind") in
        let* () =
          if !put_count > 0 && not (come_ready id) then flush_puts ()
          else Promise.resolve ()
        in
        let* built =
          attempt (fun () ->
              let* () = come id in
              ping_working ();
              let* s = make id in
              let kind = kind_of kind_code in
              Promise.resolve (repack_buf ~kind s))
        in
        match built with
        | Error e ->
            record index (Error e);
            go (index + 1) rest
        | Ok buf ->
            put_buf := (index, key, buf) :: !put_buf;
            incr put_count;
            put_bytes := !put_bytes + buf##.byteLength;
            let* () =
              if !put_count >= put_batch_items || !put_bytes >= put_batch_bytes
              then flush_puts ()
              else Promise.resolve ()
            in
            go (index + 1) rest)
  in
  go 0 (elements (field d "items"))

let () =
  Js.Unsafe.set Js.Unsafe.global (Js.string "onmessage")
    (Js.wrap_callback (fun (ev : Js.Unsafe.any) ->
         let d = field ev "data" in
         match to_string (field d "op") with
         | "init" -> open_port (field d "port")
         | "reset" -> on_reset ()
         | "gone" ->
             String_tbl.replace files (to_string (field d "url")) Gone;
             pump ()
         | "prefetch" -> on_prefetch d
         | "window" -> ignore (on_window d : unit Promise.t)
         | _ -> ()));
  post [ ("op", str "ready") ]
