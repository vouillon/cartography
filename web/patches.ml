open Js_of_ocaml
open Map_format
module Set = Patch_set
module Int_tbl = Hashtbl.Make (Int)
module String_tbl = Hashtbl.Make (String)

(* The items of a manifest, as Patch_set numbers them: the key and the length of each;
   [None]: no such item, or its page is not loaded. *)
type items = int -> (string * int) option

type t = {
  store : Store.t;
  index_url : string;
  patches_url : string;  (** Of the first part. *)
  start : string;  (** The first bytes of the index. *)
  set : Set.t;
  blocks : (int * Set.item) list Int_tbl.t;
  first_page : int;  (** The item of the first page of the new manifest. *)
  items : items;
  old_items : items;
  load_old : int list -> unit Promise.t;
      (** Loads the pages of the old manifest that name these items, from the
          store only. *)
}

type job = {
  key : string;
  kind : Chunk_unpack.kind;
  url : string;  (** Of the part where the patch is. *)
  offset : int;  (** In this part. *)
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

(* Those of the data file named [data] in [dir], from a version to another. *)
let find_set store ~dir ~data ~old_identity ~identity ~first_page ~items ~old =
  let url name = Store.absolute (Filename.concat dir name) in
  let index_url = url (Set.index_name ~data ~old_identity) in
  fetch_range ~fresh:true index_url ~first:0 ~length:first_bytes
  |> Promise.then_ (function
    | None -> Promise.resolve None
    | Some start -> (
        match Set.fixed + Set.head_length start with
        | exception Container.Format_error e ->
            warn "%s" e;
            Promise.resolve None
        | n when n <= String.length start -> Promise.resolve (Some start)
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
          then raise (Container.Format_error "patch index: of another version");
          let old_items, load_old = old () in
          {
            store;
            index_url;
            patches_url = url (Set.patches_name ~data ~old_identity);
            start;
            set;
            blocks = Int_tbl.create 16;
            first_page;
            items;
            old_items;
            load_old;
          }
        with
        | exception Container.Format_error e ->
            warn "%s" e;
            None
        | t -> Some t))

(* A page of a manifest held, from the store only. *)
let load_page store ~key ~length load =
  if not (Store.has store key) then Promise.resolve ()
  else
    Store.get store key ~length
    |> Promise.map (function
      | None -> ()
      | Some buf -> (
          try load (Pack_source.of_array_buffer buf)
          with Container.Format_error e -> warn "%s" e))

let distinct l = List.sort_uniq Int.compare l

(* ---- The map ---- *)

let map_items (m : Map_manifest.t) item =
  let chunks = Array.length m.chunks in
  if item < 0 then None
  else if item < chunks then
    let c = m.chunks.(item) in
    if c.prefix = 0 then None
    else Some (Store.map_key m.content_hash c.hash, c.prefix)
  else if item - chunks < Array.length m.paging.pages then
    Some (Map_pages.key m (item - chunks), m.paging.pages.(item - chunks).length)
  else None

let load_map_pages store (m : Map_manifest.t) items =
  let page item =
    if item < 0 || item >= Array.length m.chunks then None
    else
      match Map_manifest.page_of_chunk m item with
      | Some p when not m.paging.loaded.(p) -> Some p
      | _ -> None
  in
  Promise.all
    (List.map
       (fun p ->
         load_page store ~key:(Map_pages.key m p)
           ~length:m.paging.pages.(p).length
           (Map_manifest.load_page m p))
       (distinct (List.filter_map page items)))
  |> Promise.map ignore

let find store ~map_url ~identity (m : Map_manifest.t) =
  Store.held store map_url
  |> Promise.then_ (function
    | Some (h : Store.held) when not (String.equal h.h_identity identity) ->
        find_set store ~dir:(Filename.dirname map_url) ~data:m.data
          ~old_identity:(of_hex h.h_identity) ~identity
          ~first_page:(Array.length m.chunks) ~items:(map_items m)
          ~old:(fun () ->
            let old = Map_manifest.read (Pack_source.of_array_buffer h.h_buf) in
            (map_items old, load_map_pages store old))
    | _ -> Promise.resolve None)

(* ---- The routing ---- *)

let routing_items (m : Route_pack.cells_manifest) item =
  let chunks = Route_pack.chunk_count m in
  if item < 0 then None
  else if item < chunks then
    Option.map
      (fun (c : Route_pack.chunk_meta) ->
        (Store.routing_key c.ck_hash, c.ck_length))
      (Route_pack.chunk_meta m item)
  else if item - chunks < Array.length m.c_pages then
    let p = m.c_pages.(item - chunks) in
    Some (Store.routing_key p.pg_hash, p.pg_length)
  else None

(* Nothing says in which page a chunk is: when one is not known, all those of the regions
   held, the only ones in the store. An update of these regions needs nearly all of them
   anyway. *)
let load_routing_pages store (m : Route_pack.cells_manifest) items =
  let unknown i =
    i >= 0
    && i < Route_pack.chunk_count m
    && Option.is_none (Route_pack.chunk_meta m i)
  in
  if not (List.exists unknown items) then Promise.resolve ()
  else
    Promise.all
      (List.init (Array.length m.c_pages) (fun p ->
           if m.c_page_loaded.(p) then Promise.resolve ()
           else
             let pd = m.c_pages.(p) in
             load_page store ~key:(Store.routing_key pd.pg_hash)
               ~length:pd.pg_length (fun src ->
                 ignore (Route_pack.load_cells_page m p src : int list))))
    |> Promise.map ignore

let find_routing store ~map_url ~chunks_url ~identity
    (m : Route_pack.cells_manifest) =
  Store.held store map_url
  |> Promise.then_ (function
    | Some { Store.h_routing = Some (_, old, buf); _ }
      when not (String.equal old identity) ->
        find_set store
          ~dir:(Filename.dirname chunks_url)
          ~data:
            (Set.undated
               ~data:(Filename.basename chunks_url)
               ~identity:(of_hex identity))
          ~old_identity:(of_hex old) ~identity
          ~first_page:(Route_pack.chunk_count m) ~items:(routing_items m)
          ~old:(fun () ->
            let old =
              Route_pack.read_cells_manifest (Pack_source.of_array_buffer buf)
            in
            (routing_items old, load_routing_pages store old))
    | _ -> Promise.resolve None)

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

let all_some l =
  if List.for_all Option.is_some l then Some (List.filter_map Fun.id l)
  else None

(* What the index says of the items of [wanted], a table from them to the keys to make. *)
let find_wanted t wanted =
  let blocks =
    distinct (Int_tbl.fold (fun item _ l -> Set.block_of item :: l) wanted [])
  in
  load_blocks t blocks
  |> Promise.map (fun () ->
      List.concat_map
        (fun k ->
          List.filter_map
            (fun (item, p) ->
              Option.map
                (fun key -> (item, key, p))
                (Int_tbl.find_opt wanted item))
            (Option.value ~default:[] (Int_tbl.find_opt t.blocks k)))
        blocks)

(* Those with a patch of their own, by item, and those that have the patch of another,
   by that one. *)
let split found =
  let same = Int_tbl.create 16 in
  let own =
    List.filter_map
      (fun (item, key, p) ->
        match p with
        | Set.Patch p -> Some (item, key, p)
        | Same_as first ->
            Int_tbl.replace same first key;
            None)
      found
  in
  (own, same)

let jobs t ~chunks ~pages =
  let wanted = Int_tbl.create 256 in
  List.iter
    (fun item ->
      match t.items item with
      | Some (key, _) when not (Store.has t.store key) ->
          Int_tbl.replace wanted item key
      | _ -> ())
    (chunks @ List.map (fun p -> t.first_page + p) pages);
  find_wanted t wanted
  |> Promise.then_ (fun found ->
      let own, same = split found in
      find_wanted t same
      |> Promise.map (fun found ->
          List.sort
            (fun (i, _, _) (j, _, _) -> Int.compare i j)
            (own @ fst (split found))))
  |> Promise.then_ (fun patches ->
      t.load_old
        (List.concat_map (fun (_, _, (p : Set.patch)) -> p.references) patches)
      |> Promise.map (fun () ->
          let taken = String_tbl.create 16 in
          List.filter_map
            (fun (item, key, (p : Set.patch)) ->
              let reference r =
                match (t.old_items r, Set.old_kind t.set r) with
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
                      url = Parts.part_url t.patches_url p.part;
                      offset = p.offset;
                      length = p.length;
                      references;
                    }
              | _ -> None)
            patches))

(* Those of a file, or of a part, then those of the next: no request crosses a part. *)
let rec ranges = function
  | [] -> []
  | first :: _ as jobs ->
      let these, others =
        List.partition (fun j -> String.equal j.url first.url) jobs
      in
      Chunk_policy.coalesce ~max_length:!max_range ~max_gap
        (List.map (fun j -> (float j.offset, j.length, j)) these)
      @ ranges others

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
  let current = ref [||] in
  let next w =
    calm ();
    match !left with
    | [] -> finish ()
    | r :: _ ->
        current := Array.of_list r.items;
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
            ("items", inj (Js.array (Array.map item !current)));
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
        let j = !current.(to_int (field d "index")) in
        let error = field d "error" in
        if present error then
          warn "%s: %s" j.key (Js.to_string (Js.Unsafe.coerce error))
        else made := j.key :: !made;
        progress (!before +. float (j.offset + j.length) -. r.first)
    | "done", r :: rest ->
        before := !before +. length r;
        left := rest;
        next w
    | "failed", r :: _ ->
        let error = Js.to_string (Js.Unsafe.coerce (field d "error")) in
        if Js.to_bool (Js.Unsafe.coerce (field d "network")) then
          finish ~lost:error ()
        else begin
          warn "%s" error;
          (* Nor would the other ranges of this file be there; the other parts may be. *)
          let url (r : job Chunk_policy.range) = (List.hd r.items).url in
          let gone, rest =
            List.partition (fun r' -> String.equal (url r') (url r)) !left
          in
          before := List.fold_left (fun n r -> n +. length r) !before gone;
          left := rest;
          next w
        end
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
