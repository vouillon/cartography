(* The worker that applies the patches of the chunks of a map and of its routing
   (Map_format.Patch_set) when downloaded regions are updated. The page (patches.ml) starts it for an update and
   chooses the patches; the worker fetches them by range, reads their references from the
   offline store and puts the chunks it makes there, through a port of its own. The store
   checks each against its hash, as any chunk: what this worker does is not trusted.

   One chunk after the other, so memory is bounded: the bytes of a request (512 kB, or a
   larger patch), the references of a chunk and the last ones unpacked.

   Page -> worker: init {port}; apply {url, first, last, items: [{key, kind, offset,
   length, refs: [[key, kind, length]]}]} (offsets in the file, kinds as
   Chunk_unpack.code). Worker -> page: ready; then for an apply: received {bytes}; item
   {index, error} (error null: the chunk is in the store) for each, in order; done; or
   failed {error, network} (nothing of the range could be fetched; network: for lack of
   one). *)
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

let error_text = function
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

(* Neighbouring chunks share their references: the last ones, unpacked. *)
let last : (string * string) list ref = ref []
let keep = 6

let reference r =
  match elements r with
  | [ key; kind; length ] -> (
      let key = to_string key and kind = kind_of (to_int kind) in
      match List.find_opt (fun (k, _) -> String.equal k key) !last with
      | Some (_, s) -> Promise.resolve s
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
          last := (key, s) :: List.filteri (fun i _ -> i < keep - 1) !last;
          Promise.resolve s)
  | _ -> fail "bad reference"

let rec map_in_order f = function
  | [] -> Promise.resolve []
  | x :: rest ->
      let* y = f x in
      let* l = map_in_order f rest in
      Promise.resolve (y :: l)

(* ---- Patches ---- *)

let apply item patch =
  let key = to_string (field item "key") in
  let kind = kind_of (to_int (field item "kind")) in
  let h = Chunk_patch.header patch in
  let* references = map_in_order reference (elements (field item "refs")) in
  let* payload = inflate patch ~pos:h.pos ~length:h.payload in
  let chunk =
    Chunk_unpack.repack kind (Chunk_patch.apply h ~references ~payload)
  in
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

let attempt f =
  (let* () = Promise.resolve () in
   let* x = f () in
   Promise.resolve (Ok x))
  |> Promise.catch (fun e ->
      Promise.resolve
        (Error
           (try
              Js.to_string
                (Js.Unsafe.meth_call (Promise.error_to_any e) "toString" [||])
            with _ -> "error")))

let fetch url ~first ~last =
  let init : Fetch.requestInit Js.t = Js.Unsafe.obj [||] in
  init##.headers :=
    Fetch.headers_of_list [ ("Range", Printf.sprintf "bytes=%d-%d" first last) ];
  let* (r : Fetch.response Js.t) = Fetch.fetch_with_init (Js.string url) init in
  let status = r##.status in
  if status <> 206 && status <> 200 then fail "%s: HTTP %d" url status;
  let* buf = r##arrayBuffer in
  Promise.resolve (buf, if status = 200 then 0 else first)

let on_apply d =
  let url = to_string (field d "url") in
  let first = to_int (field d "first") and last = to_int (field d "last") in
  let* r = attempt (fun () -> fetch url ~first ~last) in
  match r with
  | Error e ->
      (* A TypeError, from fetch and the reading of the body, for that reason only. *)
      post
        [
          ("op", str "failed");
          ("error", str e);
          ("network", inj (Js.bool (String.starts_with ~prefix:"TypeError" e)));
        ];
      Promise.resolve ()
  | Ok ((buf : Typed_array.arrayBuffer Js.t), base) ->
      post [ ("op", str "received"); ("bytes", inj buf##.byteLength) ];
      let rec go index = function
        | [] ->
            post [ ("op", str "done") ];
            Promise.resolve ()
        | item :: rest ->
            let* r =
              attempt (fun () ->
                  let pos = to_int (field item "offset") - base
                  and length = to_int (field item "length") in
                  if pos < 0 || length < 0 || length > buf##.byteLength - pos
                  then fail "%s: a truncated answer" url;
                  apply item
                    (Typed_array.String.of_uint8Array
                       (new%js Typed_array.uint8Array_inBuffer buf pos length)))
            in
            post
              [
                ("op", str "item");
                ("index", inj index);
                ("error", match r with Ok () -> inj Js.null | Error e -> str e);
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
         | "apply" -> ignore (on_apply d : unit Promise.t)
         | _ -> ()));
  post [ ("op", str "ready") ]
