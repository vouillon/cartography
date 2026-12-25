(* The worker that applies the patches of the chunks of a map and of its routing
   (Map_format.Patch_set) when downloaded regions are updated. The page (patches.ml) starts
   it for an update and chooses the patches (Map_format.Patch_plan); the worker fetches them
   by range, reads their references from the offline store and puts the chunks it makes
   there, through a port of its own. The store checks each against its hash, as any chunk:
   what this worker does is not trusted. The chunks of the versions between, which are made
   on the way, have no known hash: if one is wrong, so are those made from it.

   One chunk after the other, while the patches of the next ones come. Memory is bounded:
   the patches of a window (2 MB) and those kept from the windows before (4 MB), the
   requests under way (3 of 512 kB, or a larger patch), the last chunks unpacked (6 MB) and
   those that the chunk being made needs. A chunk between which is no longer there is made
   again from its patches.

   Page -> worker: init {port}; window {fetch: [{url, first, last, patches: [[id, offset,
   length]]}], nodes: [{id, refs}], items: [{key, kind, node}], forget: [id]}: a node is a
   patch to apply, its references being those of other nodes, by id, or chunks of the store,
   [key, kind, length] (offsets in the file, kinds as Chunk_unpack.code); forget: what is of
   no use after this window. Worker -> page: ready; then for a window: received {bytes} for
   each answer; failed {error, network} for each that is not one (network: for lack of one);
   per item, in order, working (its patches are there), then item {index, error} (error
   null: the chunk is in the store; empty: a patch could not be fetched, which failed has
   said); done. *)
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
let waiting : (Js.Unsafe.any -> unit) Int_tbl.t = Int_tbl.create 4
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

let inflate s ~pos ~length =
  Inflate.raw ~length
    (Typed_array.Bytes.to_uint8Array
       (Bytes.unsafe_of_string (String.sub s pos (String.length s - pos))))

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

let stored ~key ~kind ~length =
  match kept key with
  | Some s -> Promise.resolve s
  | None ->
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
      let* s =
        match Chunk_unpack.deflated kind s with
        | None -> Promise.resolve s
        | Some (length, pos) -> inflate s ~pos ~length
      in
      let s = Chunk_unpack.unpack kind s in
      keep key s;
      Promise.resolve s

let rec map_in_order f = function
  | [] -> Promise.resolve []
  | x :: rest ->
      let* y = f x in
      let* l = map_in_order f rest in
      Promise.resolve (y :: l)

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
        map_in_order
          (function
            | Node id -> make id
            | Stored { key; kind; length } -> stored ~key ~kind ~length)
          n.refs
      in
      let* payload = inflate patch ~pos:h.pos ~length:h.payload in
      let s = Chunk_patch.apply h ~references ~payload in
      keep id s;
      Promise.resolve s

let make_item ~key ~kind id =
  let* s = make id in
  let chunk = Chunk_unpack.repack kind s in
  let u8 = Typed_array.Bytes.to_uint8Array (Bytes.unsafe_of_string chunk) in
  let buf = u8##.buffer in
  let buf =
    if buf##.byteLength = String.length chunk then buf
    else buf##slice u8##.byteOffset (u8##.byteOffset + String.length chunk)
  in
  let* d =
    ask
      ~transfer:[| inj buf |]
      [ ("op", str "put"); ("key", str key); ("buf", inj buf) ]
  in
  let ok = field d "ok" in
  if not (present ok && Js.to_bool (Js.Unsafe.coerce ok)) then
    fail "%s: wrong hash, or not stored" key;
  Promise.resolve ()

let error_string e =
  try
    Js.to_string (Js.Unsafe.meth_call (Promise.error_to_any e) "toString" [||])
  with _ -> "error"

let attempt f =
  (let* () = Promise.resolve () in
   let* x = f () in
   Promise.resolve (Ok x))
  |> Promise.catch (fun e -> Promise.resolve (Error (error_string e)))

let fetch url ~first ~last =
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
  patches : (node * int * int) list;  (** Offset in the file, length. *)
  over : unit -> unit;
}

(* What is known of a file: until its first answer, no other request. *)
type file = Asked | There | Gone

let files : file String_tbl.t = String_tbl.create 8
let waiting_requests : request list ref = ref []
let under_way = ref 0
let max_requests = 3

let rec pump () =
  if !under_way < max_requests then (
    let known r = String_tbl.find_opt files r.url in
    let gone, others =
      List.partition
        (fun r -> match known r with Some Gone -> true | _ -> false)
        !waiting_requests
    in
    List.iter (fun r -> r.over ()) gone;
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
  (match a with
  | Error (`Http e) ->
      (* Nor would its other ranges be there; the other files may be. *)
      String_tbl.replace files r.url Gone;
      post
        [ ("op", str "failed"); ("error", str e); ("network", inj Js._false) ]
  | Error (`Network e) ->
      String_tbl.replace files r.url Gone;
      post [ ("op", str "failed"); ("error", str e); ("network", inj Js._true) ]
  | Ok ((buf : Typed_array.arrayBuffer Js.t), base) ->
      String_tbl.replace files r.url There;
      post [ ("op", str "received"); ("bytes", inj buf##.byteLength) ];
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
        r.patches;
      if !cut then
        post
          [
            ("op", str "failed");
            ("error", str (r.url ^ ": a truncated answer"));
            ("network", inj Js._false);
          ]);
  r.over ();
  decr under_way;
  pump ();
  Promise.resolve ()

let source o =
  if Js.Unsafe.equals (Js.typeof o) (Js.string "string") then Node (to_string o)
  else
    match elements o with
    | [ key; kind; length ] ->
        Stored { key = to_string key; kind = kind_of (to_int kind); length }
    | _ -> fail "bad reference"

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
  waiting_requests :=
    List.map
      (fun r ->
        let coming, over, _ = Promise.with_resolvers () in
        {
          url = to_string (field r "url");
          first = to_int (field r "first");
          last = to_int (field r "last");
          patches =
            List.map
              (fun p ->
                match elements p with
                | [ id; offset; length ] ->
                    let n = find (to_string id) in
                    n.coming <- coming;
                    (n, to_int offset, to_int length)
                | _ -> fail "bad patch")
              (elements (field r "patches"));
          over;
        })
      (elements (field d "fetch"));
  pump ();
  let rec go index = function
    | [] ->
        List.iter
          (fun id ->
            let id = to_string id in
            String_tbl.remove nodes id;
            String_tbl.remove !young id;
            String_tbl.remove !old id)
          (elements (field d "forget"));
        post [ ("op", str "done") ];
        Promise.resolve ()
    | item :: rest ->
        let* r =
          attempt (fun () ->
              let id = to_string (field item "node") in
              let* () = come id in
              post [ ("op", str "working") ];
              make_item
                ~key:(to_string (field item "key"))
                ~kind:(kind_of (to_int (field item "kind")))
                id)
        in
        post
          [
            ("op", str "item");
            ("index", inj index);
            ( "error",
              match r with
              | Ok () -> inj Js.null
              | Error e when String.equal e not_fetched -> str ""
              | Error e -> str e );
          ];
        go (index + 1) rest
  in
  go 0 (elements (field d "items"))

let () =
  Js.Unsafe.set Js.Unsafe.global (Js.string "onmessage")
    (Js.wrap_callback (fun (ev : Js.Unsafe.any) ->
         let d = field ev "data" in
         match to_string (field d "op") with
         | "init" -> open_port (field d "port")
         | "window" -> ignore (on_window d : unit Promise.t)
         | _ -> ()));
  post [ ("op", str "ready") ]
