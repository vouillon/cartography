open Js_of_ocaml
open Map_format
module Set = Patch_set
module Int_tbl = Hashtbl.Make (Int)
module String_tbl = Hashtbl.Make (String)

(* The items of a manifest, as Patch_set numbers them: the key and the length of each;
   [None]: no such item, or its page is not loaded. *)
type items = int -> (string * int) option

(* The patches of a step. *)
type step = {
  index_url : string;
  patches_url : string;  (** Of the first part. *)
  start : string;  (** The first bytes of the index. *)
  set : Set.t;
  (* What was read of the rest of the index; [None]: it could not be. *)
  pages : Set.page option Int_tbl.t;
  blocks : string option Int_tbl.t;
}

type t = {
  store : Store.t;
  steps : step array;  (** From the version held. *)
  first_page : int;  (** The item of the first page of the new manifest. *)
  items : items;
  old_items : items;
  load_old : int list -> unit Promise.t;
      (** Loads the pages of the old manifest that name these items, from the
          store only. *)
}

let inj = Js.Unsafe.inject
let str s = inj (Js.string s)

let warn fmt =
  Printf.ksprintf
    (fun s -> Console.console##warn (Js.string ("patches: " ^ s)))
    fmt

(* An index is read in one request when it is small (Luxembourg: 5 kB), else its head, then
   the pages of its directory and the blocks needed. *)
let small_index = 32768

(* Steps followed at most. Each adds a request or two after those of the step after it, and
   the time to apply its patches: beyond, the whole chunks come sooner. *)
let max_steps = 100

(* Patches are fetched together over as many bytes that are not needed, and up to a
   length that a phone holds easily. *)
let max_gap = 4096
let max_range = ref (512 * 1024)

(* [None]: an HTTP error; a promise rejected for lack of network. *)
let fetch_range url ~first ~length =
  let init : Fetch.requestInit Js.t = Js.Unsafe.obj [||] in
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

(* A small file that may have changed. *)
let fetch_fresh url =
  let init : Fetch.requestInit Js.t =
    Js.Unsafe.obj [| ("cache", str "no-cache") |]
  in
  Fetch.fetch_with_init (Js.string url) init
  |> Promise.then_ (fun (r : Fetch.response Js.t) ->
      if r##.status = 200 then
        Promise.map
          (fun buf -> Some (Typed_array.String.of_arrayBuffer buf))
          r##arrayBuffer
      else Promise.resolve None)

(* The 16 bytes written in hexadecimal; [""] if they are not. *)
let of_hex s =
  if String.length s <> 32 then ""
  else
    try
      String.init 16 (fun i ->
          Char.chr (int_of_string ("0x" ^ String.sub s (2 * i) 2)))
    with Failure _ | Invalid_argument _ -> ""

let all_some l =
  if List.for_all Option.is_some l then Some (List.filter_map Fun.id l)
  else None

(* The start of the index of a step; [None] if it cannot be read. *)
let open_step ~dir (s : Patch_chain.step) =
  let url name = Store.absolute (Filename.concat dir name) in
  let named f = url (f ~data:s.data ~old_identity:s.old_identity) in
  let index_url = named Set.index_name in
  let length =
    if s.index_length <= small_index then s.index_length else s.start_length
  in
  fetch_range index_url ~first:0 ~length
  |> Promise.map (function
    | None -> None
    | Some start -> (
        match
          let set = Set.read start in
          if
            not
              (String.equal (Set.old_identity set) s.old_identity
              && String.equal (Set.new_identity set) s.new_identity)
          then raise (Container.Format_error "patch index: of another version");
          {
            index_url;
            patches_url = named Set.patches_name;
            start;
            set;
            pages = Int_tbl.create 4;
            blocks = Int_tbl.create 16;
          }
        with
        | exception Container.Format_error e ->
            warn "%s" e;
            None
        | step -> Some step))

(* Those from a version to another, the data file of which is named [data], in [dir]. *)
let find_steps store ~dir ~data ~old_identity ~identity ~first_page ~items ~old
    =
  let newest = of_hex identity in
  if String.length old_identity <> 16 || String.length newest <> 16 then
    Promise.resolve None
  else
    fetch_fresh
      (Store.absolute
         (Filename.concat dir (Patch_chain.name ~data ~identity:newest)))
    |> Promise.then_ (fun file ->
        let path =
          match file with
          | None -> None
          | Some s -> (
              match
                Patch_chain.path (Patch_chain.read s) ~held:old_identity ~newest
              with
              | path -> path
              | exception Container.Format_error e ->
                  warn "%s" e;
                  None)
        in
        match path with
        | None | Some [] -> Promise.resolve None
        | Some path when List.compare_length_with path max_steps > 0 ->
            Promise.resolve None
        | Some path ->
            (* All of them are needed, whatever the chunks. *)
            Promise.all (List.map (open_step ~dir) path)
            |> Promise.map (fun steps ->
                match (all_some steps, old ()) with
                | None, _ -> None
                | Some steps, (old_items, load_old) ->
                    Some
                      {
                        store;
                        steps = Array.of_list steps;
                        first_page;
                        items;
                        old_items;
                        load_old;
                      }
                | exception Container.Format_error e ->
                    warn "%s" e;
                    None))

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
        find_steps store ~dir:(Filename.dirname map_url) ~data:m.data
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
        find_steps store ~dir:(Filename.dirname chunks_url)
          ~data:(Filename.basename chunks_url)
          ~old_identity:(of_hex old) ~identity
          ~first_page:(Route_pack.chunk_count m) ~items:(routing_items m)
          ~old:(fun () ->
            let old =
              Route_pack.read_cells_manifest (Pack_source.of_array_buffer buf)
            in
            (routing_items old, load_routing_pages store old))
    | _ -> Promise.resolve None)

(* ---- What can be made ---- *)

(* The ranges of the index of a step given with a number, each to [k] with its number, or
   [None] when it cannot be had. *)
let read_ranges step ranges k =
  let here, absent =
    List.partition
      (fun (offset, length, _) -> offset + length <= String.length step.start)
      ranges
  in
  List.iter
    (fun (offset, length, i) ->
      k i (Some (String.sub step.start offset length)))
    here;
  Promise.all
    (List.map
       (fun (r : _ Chunk_policy.range) ->
         let first = int_of_float r.first in
         let length = int_of_float r.last - first + 1 in
         fetch_range step.index_url ~first ~length
         |> Promise.map (fun s ->
             let s = Option.value ~default:"" s in
             List.iter
               (fun (offset, length, i) ->
                 k i
                   (if offset - first + length <= String.length s then
                      Some (String.sub s (offset - first) length)
                    else None))
               r.items))
       (Chunk_policy.coalesce ~max_length:!max_range ~max_gap:1024
          (List.map
             (fun ((offset, length, _) as r) -> (float offset, length, r))
             absent)))
  |> Promise.map ignore

let checked f =
  match f () with
  | x -> Some x
  | exception Container.Format_error e ->
      warn "%s" e;
      None

(* What the index of a step says of these items. (The table, not a function to search it:
   in wasm, a promise does not give an OCaml function back.) *)
let read_items step items =
  let blocks = distinct (List.map Set.block_of items) in
  let absent tbl range l =
    List.filter_map
      (fun k ->
        if Int_tbl.mem tbl k then None
        else
          match range k with
          | Some (offset, length) -> Some (offset, length, k)
          | None ->
              Int_tbl.replace tbl k None;
              None)
      l
  in
  let page k = Option.join (Int_tbl.find_opt step.pages (Set.page_of k)) in
  read_ranges step
    (absent step.pages (Set.page step.set)
       (distinct (List.map Set.page_of blocks)))
    (fun k s ->
      Int_tbl.replace step.pages k
        (Option.bind s (fun s -> checked (fun () -> Set.read_page step.set k s))))
  |> Promise.then_ (fun () ->
      read_ranges step
        (absent step.blocks
           (fun k -> Option.bind (page k) (fun p -> Set.block p k))
           blocks)
        (Int_tbl.replace step.blocks))
  |> Promise.map (fun () ->
      let said = Int_tbl.create 256 in
      List.iter
        (fun k ->
          match (page k, Option.join (Int_tbl.find_opt step.blocks k)) with
          | Some page, Some s ->
              Option.iter
                (List.iter (fun (item, x) -> Int_tbl.replace said item x))
                (checked (fun () -> Set.read_block step.set page k s))
          | _ -> ())
        blocks;
      said)

type job = { key : string; kind : Chunk_unpack.kind; node : Patch_plan.node }

(* A window of Patch_plan, with what the worker is told. *)
type window = {
  w : Patch_plan.window;
  jobs : job array;
  of_plan : int;  (** The nodes are numbered within a plan. *)
  url : Patch_plan.file -> string;
  old : int -> (string * Chunk_unpack.kind * int) option;
}

type plan = { windows : window list; plans : int }

let nothing = { windows = []; plans = 0 }

let both a b =
  {
    windows =
      a.windows
      @ List.map (fun w -> { w with of_plan = w.of_plan + a.plans }) b.windows;
    plans = a.plans + b.plans;
  }

let is_empty p = List.is_empty p.windows
let jobs p = List.concat_map (fun w -> Array.to_list w.jobs) p.windows
let keys p = List.map (fun j -> j.key) (jobs p)

let references p =
  let seen = String_tbl.create 64 in
  List.iter
    (fun w ->
      List.iter
        (fun (n : Patch_plan.node) ->
          List.iter
            (function
              | Patch_plan.Made _ -> ()
              | Held r -> (
                  match w.old r with
                  | Some (key, _, _) -> String_tbl.replace seen key ()
                  | None -> ()))
            n.sources)
        w.w.nodes)
    p.windows;
  String_tbl.fold (fun k () l -> k :: l) seen []

let bytes p = Patch_plan.bytes (List.map (fun w -> w.w) p.windows)

let plan t ~chunks ~pages =
  let last = Array.length t.steps - 1 in
  let wanted = Int_tbl.create 256 and taken = String_tbl.create 256 in
  List.iter
    (fun item ->
      match (t.items item, Set.kind t.steps.(last).set item) with
      | Some (key, length), Some kind
        when not (Store.has t.store key || String_tbl.mem taken key) ->
          String_tbl.replace taken key ();
          Int_tbl.replace wanted item (key, kind, length)
      | _ -> ())
    (chunks @ List.map (fun p -> t.first_page + p) pages);
  if Int_tbl.length wanted = 0 then Promise.resolve nothing
  else
    let p =
      Patch_plan.create ~steps:(last + 1)
        (Int_tbl.fold (fun item _ l -> item :: l) wanted [])
    in
    let rec read () =
      match Patch_plan.next p with
      | None -> Promise.resolve ()
      | Some (step, items) ->
          read_items t.steps.(step) items
          |> Promise.then_ (fun said ->
              Patch_plan.give p step (Int_tbl.find_opt said);
              read ())
    in
    read ()
    |> Promise.then_ (fun () -> t.load_old (Patch_plan.old_items p))
    |> Promise.map (fun () ->
        let old r =
          match (t.old_items r, Set.old_kind t.steps.(0).set r) with
          | Some (key, length), Some kind when Store.has t.store key ->
              Some (key, kind, length)
          | _ -> None
        in
        let url (f : Patch_plan.file) =
          Parts.part_url t.steps.(f.of_step).patches_url f.part
        in
        let windows =
          Patch_plan.finish p
            ~held:(fun r -> Option.is_some (old r))
            ~whole:(fun item ->
              let _, _, length = Int_tbl.find wanted item in
              length)
          |> Patch_plan.windows ~max_length:!max_range ~max_gap
          |> List.map (fun (w : Patch_plan.window) ->
              let jobs =
                List.map
                  (fun (item, node) ->
                    let key, kind, _ = Int_tbl.find wanted item in
                    { key; kind; node })
                  w.items
              in
              { w; jobs = Array.of_list jobs; of_plan = 0; url; old })
        in
        { windows; plans = 1 })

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

let array f l = inj (Js.array (Array.of_list (List.map f l)))
let obj l = inj (Js.Unsafe.obj (Array.of_list l))

(* What the worker is told of a window. *)
let message w =
  let number i = str (Printf.sprintf "%d %d" w.of_plan i) in
  let id (n : Patch_plan.node) = number n.id in
  let source = function
    | Patch_plan.Made n -> id n
    | Held r -> (
        match w.old r with
        | Some (key, kind, length) ->
            inj
              (Js.array [| str key; inj (Chunk_unpack.code kind); inj length |])
        | None -> inj Js.null)
  in
  [
    ("op", str "window");
    ( "fetch",
      array
        (fun ((file, r) : _ * Patch_plan.node Chunk_policy.range) ->
          obj
            [
              ("url", str (w.url file));
              ("first", inj (int_of_float r.first));
              ("last", inj (int_of_float r.last));
              ( "patches",
                array
                  (fun (n : Patch_plan.node) ->
                    inj
                      (Js.array
                         [| id n; inj n.patch.offset; inj n.patch.length |]))
                  r.items );
            ])
        w.w.requests );
    ( "nodes",
      array
        (fun (n : Patch_plan.node) ->
          obj [ ("id", id n); ("refs", array source n.sources) ])
        w.w.nodes );
    ( "items",
      array
        (fun j ->
          obj
            [
              ("key", str j.key);
              ("kind", inj (Chunk_unpack.code j.kind));
              ("node", id j.node);
            ])
        (Array.to_list w.jobs) );
    ("forget", array number w.w.forget);
  ]

let run store plan ~progress =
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
         [| obj fields; inj (Js.array transfer) |]
        : Js.Unsafe.any)
  in
  (* The bytes of the windows dealt with, and the windows left. *)
  let before = ref 0. and left = ref plan.windows in
  let window_bytes w = Patch_plan.bytes [ w.w ] in
  let next w =
    calm ();
    match !left with [] -> finish () | window :: _ -> send w (message window)
  in
  let on_message w port (d : Js.Unsafe.any) =
    match (Js.to_string (Js.Unsafe.coerce (field d "op")), !left) with
    | "ready", _ ->
        send w ~transfer:[| port |] [ ("op", str "init"); ("port", port) ];
        next w
    | "received", _ -> received := !received +. float (to_int (field d "bytes"))
    | "working", _ -> watch ()
    | "item", window :: _ ->
        calm ();
        let i = to_int (field d "index") in
        let j = window.jobs.(i) in
        let error = field d "error" in
        (if not (present error) then made := j.key :: !made
         else
           match Js.to_string (Js.Unsafe.coerce error) with
           | "" -> ()
           | e -> warn "%s: %s" j.key e);
        progress
          (!before
          +. window_bytes window
             *. float (i + 1)
             /. float (Array.length window.jobs))
    | "done", window :: rest ->
        before := !before +. window_bytes window;
        left := rest;
        next w
    | "failed", _ ->
        let error = Js.to_string (Js.Unsafe.coerce (field d "error")) in
        if Js.to_bool (Js.Unsafe.coerce (field d "network")) then
          finish ~lost:error ()
        else warn "%s" error
    | _ -> ()
  in
  (if is_empty plan then finish ()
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

let next_pin = ref 0

let reject_msg s =
  Promise.reject
    (Promise.error_of_any (inj (new%js Js.error_constr (Js.string s))))

let make_pages store ?map ?routing f =
  let plan_of = function
    | None | Some (_, []) -> Promise.resolve nothing
    | Some (t, ps) -> plan t ~chunks:[] ~pages:ps
  in
  plan_of map
  |> Promise.then_ (fun a -> plan_of routing |> Promise.map (both a))
  |> Promise.then_ (fun p ->
      if is_empty p then f ()
      else begin
        incr next_pin;
        let tag = Printf.sprintf "patch-pages-%d" !next_pin in
        let pin_keys = keys p @ references p in
        let cleanup () =
          Store.unpin store ~tag |> Promise.catch (fun _ -> Promise.resolve ())
        in
        Store.pin store ~tag pin_keys
        |> Promise.then_ (fun () -> (run store p ~progress:ignore).result)
        |> Promise.then_ (fun (r : result) ->
            match r.lost with
            | Some e -> reject_msg e
            | None ->
                if List.is_empty r.made then Promise.resolve ()
                else Store.idle store)
        |> Promise.then_ f
        |> Promise.then_
             ~on_error:(fun e ->
               cleanup () |> Promise.then_ (fun () -> Promise.reject e))
             (fun v -> cleanup () |> Promise.map (fun () -> v))
      end)
