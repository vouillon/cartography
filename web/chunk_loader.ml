open Js_of_ocaml
open Map_format
module Lru = Chunk_policy.Lru

let now () = Js.to_float (Performance.performance##now)

type state = Absent | Loading | Loaded of Chunk_renderer.chunk | Labels of Map_labels.t

type request = {
  range : int Chunk_policy.range;
  controller : Abort.controller Js.t;
  mutable status : int;  (** 0 in flight, 1 done, 2 aborted, 3 failed *)
}

type timing = { chunk : int; length : int; triangles : int; read_ms : float; decode_ms : float; upload_ms : float }

type stats = {
  tier : int;
  visible : int;
  loaded : int;
  in_flight : int;
  cached_bytes : int;
  limit_bytes : int;
  fetched_bytes : float;
  requests : int;
  aborted : int;
  uploads : int;
  upload_ms : float;
  upload_max_ms : float;
  decode_ms : float;
  decode_max_ms : float;
  complete : bool;
  fallback : int;
  drawn_chunks : int;
  zero_copy : bool;
  label_chunks : int;
  labels_complete : bool;
}

type t = {
  m : Map_manifest.t;
  renderer : Chunk_renderer.t;
  data_url : string;
  on_change : unit -> unit;
  states : state array;
  lru : int Lru.t;
  mutable limit : int;
  max_in_flight : int;
  max_gap : int;
  margin : float;
  hysteresis : float;
  mutable forced : int option;
  mutable labels_on : bool;
  mutable tier : int option;
  mutable view : Map_chunk.box;
  mutable wanted : bool array;
  mutable visible : int list;  (** Of the current tier, in the view (no margin). *)
  mutable label_view : int list;  (** Label chunks of the current tier, in the view (margin). *)
  mutable label_set : (int * Map_labels.t) list option;
  mutable drawn : Chunk_renderer.chunk list list;
  mutable fallback : int;
  mutable live : request list;  (** In flight. *)
  mutable log : request list;
  mutable fetched : float;
  mutable aborted : int;
  mutable uploads : int;
  mutable upload_ms : float;
  mutable upload_max_ms : float;
  mutable decode_ms : float;
  mutable decode_max_ms : float;
  mutable timings : timing list;
  mutable zero_copy : bool;
}

let create ?(limit = 96 * 1024 * 1024) ?(max_in_flight = 6) ?(max_gap = 32 * 1024) ?(margin = 0.1) ?(hysteresis = 0.3)
    renderer (m : Map_manifest.t) ~data_url ~on_change =
  let n = Array.length m.chunks in
  {
    m;
    renderer;
    data_url;
    on_change;
    states = Array.make n Absent;
    lru = Lru.create ();
    limit;
    max_in_flight;
    max_gap;
    margin;
    hysteresis;
    forced = None;
    labels_on = true;
    tier = None;
    view = Map_chunk.empty_box;
    wanted = Array.make n false;
    visible = [];
    label_view = [];
    label_set = None;
    drawn = [];
    fallback = -1;
    live = [];
    log = [];
    fetched = 0.;
    aborted = 0;
    uploads = 0;
    upload_ms = 0.;
    upload_max_ms = 0.;
    decode_ms = 0.;
    decode_max_ms = 0.;
    timings = [];
    zero_copy = false;
  }

let manifest t = t.m
let set_tier t k = t.forced <- k
let set_labels t b = t.labels_on <- b
let set_limit t l = t.limit <- l
let loaded t i = match t.states.(i) with Loaded _ | Labels _ -> true | _ -> false
let chunk t i = match t.states.(i) with Loaded c -> Some c | _ -> None
let current_tier t = Option.value t.tier ~default:0

let view_box (cam : Camera.t) ~margin =
  let s = Camera.pixels_per_unit cam in
  let hw = cam.width /. 2. /. s *. (1. +. (2. *. margin)) and hh = cam.height /. 2. /. s *. (1. +. (2. *. margin)) in
  { Map_chunk.min_x = cam.cx -. hw; min_y = cam.cy -. hh; max_x = cam.cx +. hw; max_y = cam.cy +. hh }

(* ---- Eviction ---- *)

let drawn_set t =
  let h = Hashtbl.create 64 in
  List.iter (List.iter (fun c -> Hashtbl.replace h (Chunk_renderer.index c) ())) t.drawn;
  h

let evict t =
  let drawn = drawn_set t in
  List.iter
    (fun i ->
      match t.states.(i) with
      | Loaded c ->
          Chunk_renderer.free t.renderer c;
          t.states.(i) <- Absent;
          Lru.remove t.lru i
      | Labels _ ->
          t.states.(i) <- Absent;
          Lru.remove t.lru i
      | _ -> Lru.remove t.lru i)
    (Lru.victims t.lru ~limit:t.limit ~keep:(fun i ->
         t.wanted.(i) || Hashtbl.mem drawn i
         || match t.label_set with Some l -> List.mem_assoc i l | None -> false))

(* ---- Fetching ---- *)

let finish t r status =
  r.status <- status;
  t.live <- List.filter (fun x -> x != r) t.live

let receive t r (buf : Typed_array.arrayBuffer Js.t) ~whole =
  let src = Pack_source.of_array_buffer buf in
  let base = if whole then 0. else r.range.first in
  List.iter
    (fun i ->
      let e = t.m.chunks.(i) in
      let t0 = now () in
      let read_ms = ref 0. and decode_ms = ref 0. and triangles = ref 0 in
      let sub () = Container.sub_source src ~pos:(int_of_float (e.offset -. base)) ~len:e.length in
      (if Map_manifest.is_label_chunk t.m i then
         match
           let l = Map_labels.read (sub ()) in
           Map_labels.check ~classes:(Array.length t.m.label_classes) l;
           l
         with
         | l ->
             read_ms := now () -. t0;
             t.states.(i) <- Labels l;
             (* The decoded labels and their strings: about twice the chunk. *)
             Lru.add t.lru i ~bytes:(2 * e.length)
         | exception Container.Format_error msg ->
             t.states.(i) <- Absent;
             Gl.report (Printf.sprintf "label chunk %d: %s" i msg)
       else
      match
         Map_chunk.read (sub ())
       with
      | c -> (
          read_ms := now () -. t0;
          triangles := Map_chunk.triangle_count c;
          t.zero_copy <- Pack_source.shares_buffer buf c.points <> None;
          match Chunk_renderer.upload ~raw:(buf, int_of_float (e.offset -. base), e.length) t.renderer ~index:i c with
          | g ->
              decode_ms := Chunk_renderer.last_decode_ms t.renderer;
              t.states.(i) <- Loaded g;
              Lru.add t.lru i ~bytes:(Chunk_renderer.bytes g)
          | exception Container.Format_error msg ->
              t.states.(i) <- Absent;
              Gl.report (Printf.sprintf "chunk %d: %s" i msg))
      | exception Container.Format_error msg ->
          t.states.(i) <- Absent;
          Gl.report (Printf.sprintf "chunk %d: %s" i msg));
      let dt = now () -. t0 in
      t.uploads <- t.uploads + 1;
      t.upload_ms <- t.upload_ms +. dt;
      t.upload_max_ms <- Float.max t.upload_max_ms dt;
      t.decode_ms <- t.decode_ms +. !decode_ms;
      t.decode_max_ms <- Float.max t.decode_max_ms !decode_ms;
      t.timings <-
        { chunk = i; length = e.length; triangles = !triangles; read_ms = !read_ms; decode_ms = !decode_ms; upload_ms = dt -. !read_ms -. !decode_ms }
        :: t.timings)
    r.range.items

let rec start t (range : int Chunk_policy.range) =
  let controller = new%js Abort.controller in
  let r = { range; controller; status = 0 } in
  List.iter (fun i -> t.states.(i) <- Loading) range.items;
  t.live <- r :: t.live;
  t.log <- r :: t.log;
  let init : Fetch.requestInit Js.t = Js.Unsafe.obj [||] in
  init##.headers := Fetch.headers_of_list [ ("Range", Printf.sprintf "bytes=%.0f-%.0f" range.first range.last) ];
  init##.signal := controller##.signal;
  let reset () = List.iter (fun i -> if t.states.(i) = Loading then t.states.(i) <- Absent) range.items in
  ignore
    (Fetch.fetch_with_init (Js.string t.data_url) init
    |> Promise.then_ (fun (resp : Fetch.response Js.t) ->
        let status = resp##.status in
        if status <> 206 && status <> 200 then
          Promise.reject (Promise.error_of_exn (Failure (Printf.sprintf "%s: HTTP %d" t.data_url status)))
        else Promise.map (fun b -> (b, status = 200)) resp##arrayBuffer)
    |> Promise.map (fun (buf, whole) ->
        if r.status = 0 then begin
          finish t r 1;
          t.fetched <- t.fetched +. float buf##.byteLength;
          receive t r buf ~whole;
          evict t;
          refill t;
          t.on_change ()
        end)
    |> Promise.catch (fun e ->
        if r.status = 0 then begin
          finish t r 3;
          reset ();
          let text : Js.js_string Js.t =
            Js.Unsafe.fun_call (Js.Unsafe.pure_js_expr "String") [| Promise.error_to_any e |]
          in
          Gl.report (Printf.sprintf "fetching chunks %.0f-%.0f: %s" range.first range.last (Js.to_string text))
        end;
        (* An aborted request: [update] already reset its chunks, which may be loading
           again by now. *)
        Promise.resolve ()))

(* Requests the wanted chunks not loaded nor loading, in priority order. *)
and refill t =
  if List.length t.live < t.max_in_flight then begin
    let cx = (t.view.min_x +. t.view.max_x) /. 2. and cy = (t.view.min_y +. t.view.max_y) /. 2. in
    let missing = ref [] in
    Array.iteri (fun i w -> if w && t.states.(i) = Absent then missing := i :: !missing) t.wanted;
    let priority i =
      let b = t.m.chunks.(i).box in
      let d = Float.hypot (((b.min_x +. b.max_x) /. 2.) -. cx) (((b.min_y +. b.max_y) /. 2.) -. cy) in
      (* Tier 0 (the fallback), then label chunks (small; labels wait for all of the
         view's), then the rest; nearest first. *)
      ((if Map_manifest.is_label_chunk t.m i then 1 else if Map_manifest.tier_of_chunk t.m i = 0 then 0 else 2), d)
    in
    let ranges =
      Chunk_policy.coalesce ~max_length:(1024 * 1024) ~max_gap:t.max_gap
        (List.map (fun i -> (t.m.chunks.(i).offset, t.m.chunks.(i).length, i)) !missing)
      |> List.map (fun (r : int Chunk_policy.range) -> (List.fold_left (fun p i -> min p (priority i)) (3, infinity) r.items, r))
      |> List.sort (fun (a, _) (b, _) -> compare a b)
    in
    List.iter (fun (_, r) -> if List.length t.live < t.max_in_flight then start t r) ranges
  end

(* ---- Selection ---- *)

let tier_chunks t k box = Map_manifest.search t.m ~tier:k box

let update t (cam : Camera.t) =
  let tiers = t.m.tiers in
  let k =
    match t.forced with
    | Some k -> k
    | None -> Chunk_policy.choose_tier tiers ~current:t.tier ~hysteresis:t.hysteresis ~zoom:cam.zoom
  in
  t.tier <- Some k;
  let view = view_box cam ~margin:0. in
  t.view <- view;
  let wide = view_box cam ~margin:t.margin in
  let wanted = Array.make (Array.length t.m.chunks) false in
  List.iter (fun i -> wanted.(i) <- true) (tier_chunks t k wide);
  List.iter (fun i -> wanted.(i) <- true) (tier_chunks t 0 view);
  let label_view = if t.labels_on then Map_manifest.search_labels t.m ~tier:k wide else [] in
  List.iter (fun i -> wanted.(i) <- true) label_view;
  t.wanted <- wanted;
  t.visible <- tier_chunks t k view;
  t.label_view <- label_view;
  (* The labels: a complete set, else the last one (kept as long as its tier is). *)
  (if List.for_all (loaded t) label_view then
     t.label_set <- Some (List.filter_map (fun i -> match t.states.(i) with Labels l -> Some (i, l) | _ -> None) label_view)
   else
     match t.label_set with
     | Some ((i, _) :: _) when Map_manifest.tier_of_chunk t.m i <> k -> t.label_set <- None
     | _ -> ());
  (* Cancel what is no longer wanted. *)
  List.iter
    (fun r ->
      if not (List.exists (fun i -> wanted.(i)) r.range.items) then begin
        finish t r 2;
        t.aborted <- t.aborted + 1;
        List.iter (fun i -> if t.states.(i) = Loading then t.states.(i) <- Absent) r.range.items;
        r.controller##abort
      end)
    t.live;
  (* What to draw. *)
  let loaded_of l = List.filter_map (chunk t) l in
  let complete k' = List.for_all (loaded t) (tier_chunks t k' view) in
  (if complete k then begin
     t.drawn <- [ loaded_of t.visible ];
     t.fallback <- -1
   end
   else begin
     let others =
       List.init (Array.length tiers) Fun.id
       |> List.filter (fun j -> j <> k)
       |> List.sort (fun a b -> compare (abs (a - k), a > k) (abs (b - k), b > k))
     in
     match List.find_opt complete others with
     | Some f ->
         t.fallback <- f;
         t.drawn <- [ loaded_of (tier_chunks t f view); loaded_of t.visible ]
     | None ->
         t.fallback <- -1;
         t.drawn <- [ loaded_of t.visible ]
   end);
  List.iter (List.iter (fun c -> Lru.touch t.lru (Chunk_renderer.index c))) t.drawn;
  Option.iter (List.iter (fun (i, _) -> Lru.touch t.lru i)) t.label_set;
  evict t;
  refill t

let passes t = t.drawn
let labels t = t.label_set

let in_flight t = List.fold_left (fun n r -> n + List.length r.range.items) 0 t.live

let stats t =
  {
    tier = current_tier t;
    visible = List.length t.visible;
    loaded = Lru.length t.lru;
    in_flight = in_flight t;
    cached_bytes = Lru.bytes t.lru;
    limit_bytes = t.limit;
    fetched_bytes = t.fetched;
    requests = List.length t.log;
    aborted = t.aborted;
    uploads = t.uploads;
    upload_ms = t.upload_ms;
    upload_max_ms = t.upload_max_ms;
    decode_ms = t.decode_ms;
    decode_max_ms = t.decode_max_ms;
    complete = t.fallback < 0 && List.for_all (loaded t) t.visible;
    fallback = t.fallback;
    drawn_chunks = List.fold_left (fun n l -> n + List.length l) 0 t.drawn;
    zero_copy = t.zero_copy;
    label_chunks = List.length t.label_view;
    labels_complete = List.for_all (loaded t) t.label_view;
  }

let settled t = t.live = [] && List.for_all (loaded t) t.visible && List.for_all (loaded t) t.label_view
let timings t = List.rev t.timings
let clear_timings t = t.timings <- []
let forget_tier t = t.tier <- None

let reset t =
  List.iter
    (fun r ->
      finish t r 2;
      r.controller##abort)
    t.live;
  Array.iteri
    (fun i s ->
      match s with
      | Loaded c ->
          Chunk_renderer.free t.renderer c;
          t.states.(i) <- Absent;
          Lru.remove t.lru i
      | Labels _ ->
          t.states.(i) <- Absent;
          Lru.remove t.lru i
      | Loading -> t.states.(i) <- Absent
      | Absent -> ())
    t.states;
  t.drawn <- [];
  t.label_set <- None;
  t.tier <- None

let log t =
  Js.Unsafe.inject
    (Js.array
       (Array.of_list
          (List.rev_map
             (fun r ->
               Js.array
                 [|
                   Js.number_of_float r.range.first; Js.number_of_float r.range.last;
                   Js.number_of_float (float (List.length r.range.items)); Js.number_of_float (float r.status);
                 |])
             t.log)))
