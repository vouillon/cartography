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

let now () : float =
  Js.float_of_number
    (Js.Unsafe.meth_call Js.Unsafe.global##.performance "now" [||])

let warn fmt =
  Printf.ksprintf
    (fun s -> Console.console##warn (Js.string ("patches: " ^ s)))
    fmt

(* An index is read in one request when it is small, else its head plus up to 64 kB
   (covering the directory for country-scale maps in the same RTT), then any missing
   pages of its directory and the blocks needed. *)
let small_index = 131072
let head_prefetch = 65536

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
    if s.index_length <= small_index then s.index_length
    else min s.index_length (max s.start_length (min head_prefetch !max_range))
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
  of_plan : int;  (** The nodes are numbered within a lane. *)
  url : Patch_plan.file -> string;
  old : int -> (string * Chunk_unpack.kind * int) option;
}

(* Independent lanes of windows: each lane can run on its own worker in parallel. *)
type plan = { lanes : window list list; plans : int }

let nothing = { lanes = []; plans = 0 }

let both a b =
  {
    lanes =
      a.lanes
      @ List.map
          (List.map (fun w -> { w with of_plan = w.of_plan + a.plans }))
          b.lanes;
    plans = a.plans + b.plans;
  }

let all_windows p = List.concat p.lanes
let is_empty p = List.for_all List.is_empty p.lanes
let jobs p = List.concat_map (fun w -> Array.to_list w.jobs) (all_windows p)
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
    (all_windows p);
  String_tbl.fold (fun k () l -> k :: l) seen []

let bytes p = Patch_plan.bytes (List.map (fun w -> w.w) (all_windows p))

let max_workers () =
  let cores =
    match
      Js.Optdef.to_option
        (Js.Unsafe.get
           Js.Unsafe.global##.navigator
           (Js.string "hardwareConcurrency"))
    with
    | Some n -> int_of_float (Js.float_of_number n)
    | None -> 2
  in
  max 1 (min 3 (cores / 2))

(* Splits [l] into [k] contiguous non-empty slices. *)
let split_into k l =
  let a = Array.of_list l in
  let n = Array.length a in
  let k = min k n in
  if k <= 1 then if n = 0 then [] else [ l ]
  else
    List.init k (fun i ->
        let first = i * n / k and stop = (i + 1) * n / k in
        List.init (stop - first) (fun j -> a.(first + j)))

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
        let chosen =
          Patch_plan.finish p
            ~held:(fun r -> Option.is_some (old r))
            ~whole:(fun item ->
              let _, _, length = Int_tbl.find wanted item in
              length)
        in
        let slices =
          let w = max_workers () in
          if List.compare_length_with chosen 96 >= 0 && w > 1 then
            split_into w chosen
          else if List.is_empty chosen then []
          else [ chosen ]
        in
        let lanes =
          List.mapi
            (fun lane_id slice ->
              Patch_plan.windows ~max_length:!max_range ~max_gap slice
              |> List.map (fun (w : Patch_plan.window) ->
                  let jobs =
                    List.map
                      (fun (item, node) ->
                        let key, kind, _ = Int_tbl.find wanted item in
                        { key; kind; node })
                      w.items
                  in
                  { w; jobs = Array.of_list jobs; of_plan = lane_id; url; old }))
            slices
        in
        { lanes; plans = List.length lanes })

(* ---- The workers ---- *)

let script () =
  match Sys.backend_type with
  | Other "js_of_ocaml" -> "patch_worker.bc.js"
  | _ -> "patch_worker.bc.wasm.js"

type result = { received : float; made : string list; lost : string option }
type running = { result : result Promise.t; abort : unit -> unit }

(* A worker silent as long while it has work (not while it waits for the network) is
   taken for dead. *)
let patience = 60_000.

(* Warm workers kept alive briefly across make_pages -> download so Wasm is not
   recompiled twice per update. *)
let idle_ms = 30_000.
let max_pool = 3

let field (o : Js.Unsafe.any) name : Js.Unsafe.any =
  Js.Unsafe.get o (Js.string name)

let present (x : Js.Unsafe.any) = not (Js.Unsafe.equals x Js.null)

let to_int (o : Js.Unsafe.any) =
  int_of_float (Js.float_of_number (Js.Unsafe.coerce o))

let to_string (o : Js.Unsafe.any) = Js.to_string (Js.Unsafe.coerce o)

let elements (o : Js.Unsafe.any) =
  Array.to_list
    (Js.to_array (Js.Unsafe.coerce o : Js.Unsafe.any Js.js_array Js.t))

let array f l = inj (Js.array (Array.of_list (List.map f l)))
let obj l = inj (Js.Unsafe.obj (Array.of_list l))

let send w ?(transfer = [||]) fields =
  ignore
    (Js.Unsafe.meth_call w "postMessage"
       [| obj fields; inj (Js.array transfer) |]
      : Js.Unsafe.any)

let destroy_worker w =
  Js.Unsafe.set w (Js.string "onmessage") Js.null;
  Js.Unsafe.set w (Js.string "onerror") Js.null;
  ignore (Js.Unsafe.meth_call w "terminate" [||] : Js.Unsafe.any)

type pooled = {
  pw : Js.Unsafe.any;
  p_store : Store.t;
  mutable idle_timer : Dom_html.timeout_id option;
}

let worker_pool : pooled list ref = ref []

let cancel_idle p =
  Option.iter (fun id -> Dom_html.window##clearTimeout id) p.idle_timer;
  p.idle_timer <- None

(* Clean split: returns (worker, init_port_opt); None when reused warm. *)
let acquire store =
  let rec take acc = function
    | [] -> None
    | p :: rest when p.p_store == store ->
        worker_pool := List.rev_append acc rest;
        cancel_idle p;
        send p.pw [ ("op", str "reset") ];
        Some p.pw
    | p :: rest -> take (p :: acc) rest
  in
  match take [] !worker_pool with
  | Some w -> Ok (w, None)
  | None -> (
      match Store.port store with
      | None -> Error "no store"
      | Some port -> (
          match
            Js.Unsafe.new_obj Js.Unsafe.global##._Worker [| str (script ()) |]
          with
          | exception _ -> Error "no worker"
          | w -> Ok (w, Some port)))

let release store w =
  Js.Unsafe.set w (Js.string "onmessage") Js.null;
  Js.Unsafe.set w (Js.string "onerror") Js.null;
  if List.length !worker_pool >= max_pool then destroy_worker w
  else begin
    let entry = { pw = w; p_store = store; idle_timer = None } in
    entry.idle_timer <-
      Some
        (Dom_html.window##setTimeout
           (Js.wrap_callback (fun () ->
                worker_pool := List.filter (fun p -> p != entry) !worker_pool;
                destroy_worker w))
           (Js.float idle_ms));
    worker_pool := entry :: !worker_pool
  end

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

let prefetch_message w =
  [
    ("op", str "prefetch");
    ( "fetch",
      array
        (fun ((file, r) : _ * Patch_plan.node Chunk_policy.range) ->
          obj
            [
              ("url", str (w.url file));
              ("first", inj (int_of_float r.first));
              ("last", inj (int_of_float r.last));
            ])
        w.w.requests );
  ]

let window_urls w =
  let seen = String_tbl.create 4 in
  List.iter
    (fun (file, _) -> String_tbl.replace seen (w.url file) ())
    w.w.requests;
  String_tbl.fold (fun u () l -> u :: l) seen []

type url_status = Asked of int | There | Gone

type slot = {
  sid : int;
  worker : Js.Unsafe.any;
  init_port : Js.Unsafe.any option;
  mutable ready : bool;
  mutable timer : Dom_html.timeout_id option;
  mutable lane : window list;
  mutable active : window option;
  mutable active_done : int;
  mutable prefetched_next : bool;
  mutable dead : bool;
}

let run store plan ~progress =
  let result, resolve, _ = Promise.with_resolvers () in
  let received = ref 0. and made = ref [] and over = ref false in
  let done_bytes = ref 0. and last_progress = ref 0. in
  let url_state : url_status String_tbl.t = String_tbl.create 8 in
  let queue : window list list ref =
    ref (List.filter (fun l -> not (List.is_empty l)) plan.lanes)
  in
  let slots : slot list ref = ref [] in
  let window_bytes w = Patch_plan.bytes [ w.w ] in
  let calm s =
    Option.iter (fun id -> Dom_html.window##clearTimeout id) s.timer;
    s.timer <- None
  in
  let report_progress ~force =
    let t = now () in
    if force || t -. !last_progress >=. 50. then begin
      last_progress := t;
      let partial =
        List.fold_left
          (fun acc s ->
            match s.active with
            | Some w when Array.length w.jobs > 0 ->
                acc
                +. window_bytes w *. float s.active_done
                   /. float (Array.length w.jobs)
            | _ -> acc)
          !done_bytes !slots
      in
      progress partial
    end
  in
  let finish ?lost ~reuse () =
    if not !over then begin
      over := true;
      List.iter
        (fun s ->
          calm s;
          if reuse && (not s.dead) && s.ready then release store s.worker
          else destroy_worker s.worker)
        !slots;
      slots := [];
      resolve { received = !received; made = !made; lost }
    end
  in
  let all_done () =
    List.is_empty !queue
    && List.for_all
         (fun s -> s.dead || (Option.is_none s.active && List.is_empty s.lane))
         !slots
  in
  let try_prefetch s =
    if (not s.prefetched_next) && Option.is_some s.active then
      match s.lane with
      | next_w :: _ ->
          let urls = window_urls next_w in
          if
            List.for_all
              (fun u ->
                match String_tbl.find_opt url_state u with
                | Some There -> true
                | _ -> false)
              urls
          then begin
            s.prefetched_next <- true;
            send s.worker (prefetch_message next_w)
          end
      | [] -> ()
  in
  let dispatch s =
    if (not !over) && (not s.dead) && s.ready && Option.is_none s.active then (
      (if List.is_empty s.lane then
         match !queue with
         | next_lane :: rest ->
             queue := rest;
             s.lane <- next_lane
         | [] -> ());
      match s.lane with
      | [] ->
          if all_done () then begin
            report_progress ~force:true;
            finish ~reuse:true ()
          end
      | w :: rest ->
          let urls = window_urls w in
          let blocked =
            List.exists
              (fun u ->
                match String_tbl.find_opt url_state u with
                | Some (Asked other) -> other <> s.sid
                | _ -> false)
              urls
          in
          if not blocked then begin
            List.iter
              (fun u ->
                match String_tbl.find_opt url_state u with
                | Some Gone ->
                    send s.worker [ ("op", str "gone"); ("url", str u) ]
                | None -> String_tbl.replace url_state u (Asked s.sid)
                | Some (Asked _ | There) -> ())
              urls;
            s.active <- Some w;
            s.active_done <- 0;
            s.prefetched_next <- false;
            s.lane <- rest;
            calm s;
            send s.worker (message w);
            try_prefetch s
          end)
  in
  let wake_all () =
    List.iter
      (fun s ->
        dispatch s;
        try_prefetch s)
      !slots
  in
  let fail_slot s msg =
    if (not !over) && not s.dead then begin
      warn "%s" msg;
      calm s;
      s.dead <- true;
      destroy_worker s.worker;
      (* Release any URLs this worker was probing so other lanes do not stall. *)
      let release_urls =
        String_tbl.fold
          (fun u st acc ->
            match st with Asked sid when sid = s.sid -> u :: acc | _ -> acc)
          url_state []
      in
      List.iter (String_tbl.remove url_state) release_urls;
      if all_done () then finish ~reuse:true () else wake_all ()
    end
  in
  let watch s =
    calm s;
    s.timer <-
      Some
        (Dom_html.window##setTimeout
           (Js.wrap_callback (fun () -> fail_slot s "no answer from the worker"))
           (Js.float patience))
  in
  let on_message s (d : Js.Unsafe.any) =
    match to_string (field d "op") with
    | "ready" ->
        Option.iter
          (fun port ->
            send s.worker ~transfer:[| port |]
              [ ("op", str "init"); ("port", port) ])
          s.init_port;
        s.ready <- true;
        calm s;
        dispatch s
    | "received" ->
        let url = to_string (field d "url") in
        received := !received +. float (to_int (field d "bytes"));
        let was_asked =
          match String_tbl.find_opt url_state url with
          | Some (Asked _) -> true
          | _ -> false
        in
        String_tbl.replace url_state url There;
        if was_asked then wake_all () else try_prefetch s
    | "working" -> watch s
    | "items" -> (
        calm s;
        match s.active with
        | Some w ->
            List.iter
              (fun pair ->
                match elements pair with
                | [ idx; error ] ->
                    let i = to_int idx in
                    let j = w.jobs.(i) in
                    (if not (present error) then made := j.key :: !made
                     else
                       match to_string error with
                       | "" -> ()
                       | e -> warn "%s: %s" j.key e);
                    s.active_done <- s.active_done + 1
                | _ -> ())
              (elements (field d "items"));
            report_progress ~force:false
        | None -> ())
    | "done" -> (
        calm s;
        match s.active with
        | Some w ->
            done_bytes := !done_bytes +. window_bytes w;
            s.active <- None;
            s.active_done <- 0;
            report_progress ~force:true;
            dispatch s
        | None -> ())
    | "failed" ->
        let error = to_string (field d "error") in
        if Js.to_bool (Js.Unsafe.coerce (field d "network")) then
          finish ~lost:error ~reuse:false ()
        else begin
          warn "%s" error;
          let url = to_string (field d "url") in
          if not (String.equal url "") then begin
            String_tbl.replace url_state url Gone;
            List.iter
              (fun other ->
                if other != s && (not other.dead) && other.ready then
                  send other.worker [ ("op", str "gone"); ("url", str url) ])
              !slots;
            wake_all ()
          end
        end
    | _ -> ()
  in
  (if List.is_empty !queue then finish ~reuse:true ()
   else
     let n_lanes = List.length !queue in
     let n_workers = min n_lanes (max 2 (max_workers ())) in
     let started = ref 0 in
     for sid = 0 to n_workers - 1 do
       match acquire store with
       | Error msg -> if !started = 0 then warn "%s" msg
       | Ok (w, init_port) ->
           incr started;
           let s =
             {
               sid;
               worker = w;
               init_port;
               ready = Option.is_none init_port;
               timer = None;
               lane = [];
               active = None;
               active_done = 0;
               prefetched_next = false;
               dead = false;
             }
           in
           Js.Unsafe.set w (Js.string "onmessage")
             (Js.wrap_callback (fun (ev : Js.Unsafe.any) ->
                  if (not !over) && not s.dead then
                    on_message s (field ev "data")));
           Js.Unsafe.set w (Js.string "onerror")
             (Js.wrap_callback (fun (_ : Js.Unsafe.any) ->
                  fail_slot s "the worker failed"));
           slots := s :: !slots
     done;
     slots := List.rev !slots;
     if List.is_empty !slots then finish ~reuse:false ()
     else List.iter (fun s -> if s.ready then dispatch s else watch s) !slots);
  { result; abort = (fun () -> finish ~reuse:false ()) }

let next_pin = ref 0

let reject_msg s =
  Promise.reject
    (Promise.error_of_any (inj (new%js Js.error_constr (Js.string s))))

let make_pages store ?map ?routing f =
  let plan_of = function
    | None | Some (_, []) -> Promise.resolve nothing
    | Some (t, ps) -> plan t ~chunks:[] ~pages:ps
  in
  let pa = plan_of map and pb = plan_of routing in
  pa
  |> Promise.then_ (fun a -> pb |> Promise.map (both a))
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
