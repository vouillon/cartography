open Js_of_ocaml
open Map_format
module Set = Patch_set
module Int_tbl = Hashtbl.Make (Int)
module String_tbl = Hashtbl.Make (String)

type t = {
  store : Store.t;
  index_url : string;
  patches_url : string;
  start : string;  (** The first bytes of the index. *)
  set : Set.t;
  m : Map_manifest.t;
  old : Map_manifest.t;
  blocks : (int * Set.patch) list Int_tbl.t;
}

type job = {
  key : string;
  kind : Chunk_unpack.kind;
  url : string;
  offset : int;
  length : int;
  references : (string * Chunk_unpack.kind * int) list;
}

let inj = Js.Unsafe.inject
let str s = inj (Js.string s)
let key j = j.key

let warn fmt =
  Printf.ksprintf
    (fun s -> Console.console##warn (Js.string ("patches: " ^ s)))
    fmt

(* The index is read in one request when it is small (Luxembourg: 5 kB), else its head,
   then the blocks needed. *)
let first_bytes = 32768

(* Patches are fetched together over as many bytes that are not needed, and up to a
   length that a phone holds easily. *)
let max_gap = 4096
let max_range = ref (512 * 1024)

(* [None]: an HTTP error; a promise rejected for lack of network. *)
let fetch_range ?(fresh = false) url ~first ~length =
  let init : Fetch.requestInit Js.t =
    Js.Unsafe.obj (if fresh then [| ("cache", str "no-cache") |] else [||])
  in
  init##.headers :=
    Fetch.headers_of_list
      [ ("Range", Printf.sprintf "bytes=%d-%d" first (first + length - 1)) ];
  Fetch.fetch_with_init (Js.string url) init
  |> Promise.then_ (fun (r : Fetch.response Js.t) ->
      match r##.status with
      | (200 | 206) as status ->
          Promise.map
            (fun buf ->
              let s = Typed_array.String.of_arrayBuffer buf in
              if status = 206 then Some s
              else if String.length s <= first then Some ""
              else
                Some (String.sub s first (min length (String.length s - first))))
            r##arrayBuffer
      | _ -> Promise.resolve None)

(* The 16 bytes written in hexadecimal; [""] if they are not. *)
let of_hex s =
  if String.length s <> 32 then ""
  else
    try
      String.init 16 (fun i ->
          Char.chr (int_of_string ("0x" ^ String.sub s (2 * i) 2)))
    with Failure _ | Invalid_argument _ -> ""

let find store ~map_url ~identity (m : Map_manifest.t) =
  Store.held store map_url
  |> Promise.then_ (function
    | None -> Promise.resolve None
    | Some (h : Store.held) when String.equal h.h_identity identity ->
        Promise.resolve None
    | Some h ->
        let old_identity = of_hex h.h_identity in
        let dir = Filename.dirname map_url in
        let url name = Store.absolute (Filename.concat dir name) in
        let index_url = url (Set.index_name ~data:m.data ~old_identity) in
        fetch_range ~fresh:true index_url ~first:0 ~length:first_bytes
        |> Promise.then_ (function
          | None -> Promise.resolve None
          | Some start -> (
              match Set.fixed + Set.head_length start with
              | exception Container.Format_error e ->
                  warn "%s" e;
                  Promise.resolve None
              | n when n <= String.length start || n > 1 lsl 20 ->
                  Promise.resolve (Some start)
              | n -> fetch_range index_url ~first:0 ~length:n))
        |> Promise.map (function
          | None -> None
          | Some start -> (
              match
                let set = Set.read start in
                if
                  not
                    (String.equal (Set.old_identity set) old_identity
                    && String.equal (Set.new_identity set) (of_hex identity))
                then
                  raise
                    (Container.Format_error
                       "patch index: of another version of the map");
                (set, Map_manifest.read (Pack_source.of_array_buffer h.h_buf))
              with
              | exception Container.Format_error e ->
                  warn "%s" e;
                  None
              | set, old ->
                  Some
                    {
                      store;
                      index_url;
                      patches_url =
                        url (Set.patches_name ~data:m.data ~old_identity);
                      start;
                      set;
                      m;
                      old;
                      blocks = Int_tbl.create 16;
                    })))

(* ---- What can be made ---- *)

let read_block t k s =
  Int_tbl.replace t.blocks k
    (match Set.read_block t.set k s with
    | l -> l
    | exception Container.Format_error e ->
        warn "%s" e;
        [])

let load_blocks t blocks =
  let absent =
    List.filter_map
      (fun k ->
        if Int_tbl.mem t.blocks k then None
        else
          match Set.block t.set k with
          | None ->
              Int_tbl.replace t.blocks k [];
              None
          | Some (offset, length) ->
              if offset + length <= String.length t.start then begin
                read_block t k (String.sub t.start offset length);
                None
              end
              else Some (float offset, length, k))
      blocks
  in
  Promise.all
    (List.map
       (fun (r : int Chunk_policy.range) ->
         let first = int_of_float r.first in
         let length = int_of_float r.last - first + 1 in
         fetch_range t.index_url ~first ~length
         |> Promise.map (fun s ->
             let s = Option.value ~default:"" s in
             List.iter
               (fun k ->
                 match Set.block t.set k with
                 | Some (offset, length)
                   when offset - first + length <= String.length s ->
                     read_block t k (String.sub s (offset - first) length)
                 | _ ->
                     (* Not there: nor would it be later. *)
                     Int_tbl.replace t.blocks k [])
               r.items))
       (Chunk_policy.coalesce ~max_length:!max_range ~max_gap:1024 absent))
  |> Promise.map ignore

(* The pages of the manifest held that name chunks: from the store only. *)
let load_old_pages t pages =
  Promise.all
    (List.map
       (fun p ->
         let key = Map_pages.key t.old p in
         if t.old.paging.loaded.(p) || not (Store.has t.store key) then
           Promise.resolve ()
         else
           Store.get t.store key ~length:t.old.paging.pages.(p).length
           |> Promise.map (function
             | None -> ()
             | Some buf -> (
                 try
                   Map_manifest.load_page t.old p
                     (Pack_source.of_array_buffer buf)
                 with Container.Format_error e -> warn "%s" e)))
       pages)
  |> Promise.map ignore

let old_page t item =
  if item < Array.length t.old.chunks then
    match Map_manifest.page_of_chunk t.old item with
    | Some p when not t.old.paging.loaded.(p) -> Some p
    | _ -> None
  else None

(* The key and the length of an item; [None]: not there, or its page is not loaded. *)
let item_of (m : Map_manifest.t) item =
  let chunks = Array.length m.chunks in
  if item < 0 then None
  else if item < chunks then
    let c = m.chunks.(item) in
    if c.prefix = 0 then None
    else Some (Store.map_key m.content_hash c.hash, c.prefix)
  else if item - chunks < Array.length m.paging.pages then
    Some (Map_pages.key m (item - chunks), m.paging.pages.(item - chunks).length)
  else None

let all_some l =
  if List.for_all Option.is_some l then Some (List.filter_map Fun.id l)
  else None

let jobs t ~chunks ~pages =
  let first_page = Array.length t.m.chunks in
  let wanted = Int_tbl.create 256 in
  List.iter
    (fun item ->
      match item_of t.m item with
      | Some (key, _) when not (Store.has t.store key) ->
          Int_tbl.replace wanted item key
      | _ -> ())
    (chunks @ List.map (fun p -> first_page + p) pages);
  let distinct l = List.sort_uniq Int.compare l in
  let blocks =
    distinct (Int_tbl.fold (fun item _ l -> Set.block_of item :: l) wanted [])
  in
  load_blocks t blocks
  |> Promise.then_ (fun () ->
      let patches =
        List.concat_map
          (fun k ->
            List.filter_map
              (fun (item, p) ->
                Option.map
                  (fun key -> (item, key, p))
                  (Int_tbl.find_opt wanted item))
              (Option.value ~default:[] (Int_tbl.find_opt t.blocks k)))
          blocks
      in
      load_old_pages t
        (distinct
           (List.concat_map
              (fun (_, _, (p : Set.patch)) ->
                List.filter_map
                  (fun r -> if r < 0 then None else old_page t r)
                  p.references)
              patches))
      |> Promise.map (fun () ->
          let taken = String_tbl.create 16 in
          List.filter_map
            (fun (item, key, (p : Set.patch)) ->
              let reference r =
                match (item_of t.old r, Set.old_kind t.set r) with
                | Some (key, length), Some kind when Store.has t.store key ->
                    Some (key, kind, length)
                | _ -> None
              in
              match
                (Set.kind t.set item, all_some (List.map reference p.references))
              with
              | Some kind, Some references when not (String_tbl.mem taken key)
                ->
                  String_tbl.replace taken key ();
                  Some
                    {
                      key;
                      kind;
                      url = t.patches_url;
                      offset = p.offset;
                      length = p.length;
                      references;
                    }
              | _ -> None)
            patches))

let ranges jobs =
  Chunk_policy.coalesce ~max_length:!max_range ~max_gap
    (List.map (fun j -> (float j.offset, j.length, j)) jobs)

let length (r : job Chunk_policy.range) = r.last -. r.first +. 1.
let bytes jobs = List.fold_left (fun n r -> n +. length r) 0. (ranges jobs)

(* ---- The worker ---- *)

let script () =
  match Sys.backend_type with
  | Other "js_of_ocaml" -> "patch_worker.bc.js"
  | _ -> "patch_worker.bc.wasm.js"

type result = { received : float; made : string list; lost : string option }
type running = { result : result Promise.t; abort : unit -> unit }

(* A worker silent as long while it has work (not while it waits for the network) is
   taken for dead. *)
let patience = 60_000.

let field (o : Js.Unsafe.any) name : Js.Unsafe.any =
  Js.Unsafe.get o (Js.string name)

let present (x : Js.Unsafe.any) = not (Js.Unsafe.equals x Js.null)

let to_int (o : Js.Unsafe.any) =
  int_of_float (Js.float_of_number (Js.Unsafe.coerce o))

let run store jobs ~progress =
  let result, resolve, _ = Promise.with_resolvers () in
  let received = ref 0. and made = ref [] and over = ref false in
  let worker = ref None and timer = ref None in
  let calm () =
    Option.iter (fun id -> Dom_html.window##clearTimeout id) !timer;
    timer := None
  in
  let finish ?lost () =
    if not !over then begin
      over := true;
      calm ();
      Option.iter
        (fun w ->
          ignore (Js.Unsafe.meth_call w "terminate" [||] : Js.Unsafe.any))
        !worker;
      resolve { received = !received; made = !made; lost }
    end
  in
  let give_up msg =
    if not !over then begin
      warn "%s" msg;
      finish ()
    end
  in
  let watch () =
    calm ();
    timer :=
      Some
        (Dom_html.window##setTimeout
           (Js.wrap_callback (fun () -> give_up "no answer from the worker"))
           (Js.float patience))
  in
  let send w ?(transfer = [||]) fields =
    ignore
      (Js.Unsafe.meth_call w "postMessage"
         [|
           inj (Js.Unsafe.obj (Array.of_list fields)); inj (Js.array transfer);
         |]
        : Js.Unsafe.any)
  in
  (* The bytes of the ranges dealt with, and the ranges left. *)
  let before = ref 0. and left = ref (ranges jobs) in
  let next w =
    calm ();
    match !left with
    | [] -> finish ()
    | r :: _ ->
        let item j =
          let reference (key, kind, length) =
            inj
              (Js.array [| str key; inj (Chunk_unpack.code kind); inj length |])
          in
          inj
            (Js.Unsafe.obj
               [|
                 ("key", str j.key);
                 ("kind", inj (Chunk_unpack.code j.kind));
                 ("offset", inj j.offset);
                 ("length", inj j.length);
                 ( "refs",
                   inj
                     (Js.array
                        (Array.of_list (List.map reference j.references))) );
               |])
        in
        send w
          [
            ("op", str "apply");
            ("url", str (List.hd r.items).url);
            ("first", inj (int_of_float r.first));
            ("last", inj (int_of_float r.last));
            ("items", inj (Js.array (Array.of_list (List.map item r.items))));
          ]
  in
  let on_message w port (d : Js.Unsafe.any) =
    match (Js.to_string (Js.Unsafe.coerce (field d "op")), !left) with
    | "ready", _ ->
        send w ~transfer:[| port |] [ ("op", str "init"); ("port", port) ];
        next w
    | "received", _ ->
        received := !received +. float (to_int (field d "bytes"));
        watch ()
    | "item", r :: _ ->
        watch ();
        let j = List.nth r.items (to_int (field d "index")) in
        let error = field d "error" in
        if present error then
          warn "%s: %s" j.key (Js.to_string (Js.Unsafe.coerce error))
        else made := j.key :: !made;
        progress (!before +. float (j.offset + j.length) -. r.first)
    | "done", r :: rest ->
        before := !before +. length r;
        left := rest;
        next w
    | "failed", _ ->
        (* Nor would the other ranges be there. *)
        let error = Js.to_string (Js.Unsafe.coerce (field d "error")) in
        if Js.to_bool (Js.Unsafe.coerce (field d "network")) then
          finish ~lost:error ()
        else give_up error
    | _ -> ()
  in
  (if List.is_empty jobs then finish ()
   else
     match
       ( Store.port store,
         Js.Unsafe.new_obj Js.Unsafe.global##._Worker [| str (script ()) |] )
     with
     | exception _ -> give_up "no worker"
     | None, _ -> give_up "no store"
     | Some port, w ->
         worker := Some w;
         Js.Unsafe.set w (Js.string "onmessage")
           (Js.wrap_callback (fun (ev : Js.Unsafe.any) ->
                if not !over then on_message w port (field ev "data")));
         Js.Unsafe.set w (Js.string "onerror")
           (Js.wrap_callback (fun (_ : Js.Unsafe.any) ->
                give_up "the worker failed"));
         watch ());
  { result; abort = (fun () -> finish ()) }

let make_pages store t ps =
  match t with
  | None -> Promise.resolve ()
  | Some t ->
      jobs t ~chunks:[] ~pages:ps
      |> Promise.then_ (fun jobs ->
          (run store jobs ~progress:ignore).result |> Promise.map ignore)
