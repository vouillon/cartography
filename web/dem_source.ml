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

type view = {
  bounds : int * int * int * int;
  hits : tile list;
  payloads : blob Int_tbl.t;
}

type t = {
  identity : string;
  paged : bool;
  unique : int;
  waiting : (Js.Unsafe.any -> unit) Int_tbl.t;
  mutable next : int;
  mutable cached : int;
  mutable requests : int;
  mutable loading : bool;
  views : view option array;
  mutable descriptors : blob Int_tbl.t;
  worker : Js.Unsafe.any;
  url : string;
  store : Store.t option;
  whole : bool;
  tiles : tile array;
  levels : int * int;
  footprint : (int * int * int * int) option;
  blobs : blob array;
  on_failure : int -> unit;
}

let tiles t = t.tiles
let levels t = t.levels

let inside_footprint t z x y =
  match t.footprint with
  | None -> false
  | Some (left, top, right, bottom) ->
      let n = 1 lsl (snd t.levels - z) in
      x * n >= left
      && y * n >= top
      && (x + 1) * n <= right
      && (y + 1) * n <= bottom

let count t = t.unique
let paged t = t.paged
let stats t = (t.cached, t.requests)
let field o name = Js.Unsafe.get o (Js.string name)
let number o name = Js.float_of_number (field o name)
let int o name = int_of_float (number o name)
let inj = Js.Unsafe.inject

let post worker fields buffers =
  ignore
    (Js.Unsafe.meth_call worker "postMessage"
       [| inj (Js.Unsafe.obj fields); inj (Js.array buffers) |])

let range url first last =
  let init : Fetch.requestInit Js.t =
    Js.Unsafe.obj [| ("cache", inj (Js.string "no-store")) |]
  in
  init##.headers :=
    Fetch.headers_of_list
      [ ("Range", Printf.sprintf "bytes=%.0f-%.0f" first last) ];
  Fetch.fetch_with_init (Js.string url) init
  |> Promise.then_ (fun (r : Fetch.response Js.t) ->
      if r##.status <> 200 && r##.status <> 206 then
        Promise.reject
          (Promise.error_of_exn (Failure "DEM range request failed"))
      else Promise.map (fun b -> (b, r##.status = 200)) r##arrayBuffer)

(* A range server supplies the header, then the resident directory
   (only the root for paged packs). Re-read the 64 bytes with the directory so a rebuild cannot
   splice two different headers. Cache the resulting prefix as one manifest.
   Without content keys, keep the original whole-file offline behaviour. *)
let load url =
  (* Small packs have a 64-byte header + up to 64 roots, then at most 16384 pairs of 16-byte
     entries and hashes. Each data length occupies 19 bits. *)
  let max_prefix = 64. +. (64. *. 16.) +. (16384. *. 32.) in
  let max_size = max_prefix +. (16384. *. 524287.) in
  range url 0. 63.
  |> Promise.then_ (fun ((buf : Typed_array.arrayBuffer Js.t), whole) ->
      if whole then Promise.resolve buf
      else
        let h = (Pack_source.of_array_buffer buf).sub_string ~pos:0 ~len:64 in
        let data = Int64.to_float (String.get_int64_le h 32) in
        let size = data +. Int64.to_float (String.get_int64_le h 40) in
        let flags = Char.code h.[13] in
        let root = Int64.to_float (String.get_int64_le h 24) in
        let valid =
          if flags = 6 then
            root =. 64. +. (32. *. float (String.get_uint16_le h 14))
            && root >=. 96. && data >=. root
            && data <=. root +. (65535. *. 256. *. 36.)
          else
            (flags = 0 || flags = 2) && data <=. max_prefix && size <=. max_size
        in
        if
          not
            (String.starts_with ~prefix:"DEMPACK1" h
            && valid && data >=. 96. && size >=. data)
        then
          Promise.reject (Promise.error_of_exn (Failure "invalid DEM header"))
        else
          let length =
            if flags = 0 then size else if flags = 6 then root else data
          in
          range url 0. (length -. 1.) |> Promise.map fst)

let blob v =
  {
    offset = number v "offset";
    len = int v "len";
    key = Js.to_string (field v "key");
  }

let tile v =
  { z = int v "z"; x = int v "x"; y = int v "y"; index = int v "index" }

let page_request worker store url msg =
  let b = blob msg in
  let last = b.offset +. float b.len -. 1. in
  let page = ("page", field msg "page") in
  let missing () = post worker [| page |] [||] in
  let read =
    match store with
    | None ->
        range url b.offset last
        |> Promise.map (fun ((buf : Typed_array.arrayBuffer Js.t), whole) ->
            let pos = int_of_float b.offset in
            Some (if whole then buf##slice pos (pos + b.len) else buf))
    | Some s ->
        let fetch () =
          fst
            (Store.fetch s ~url ~first:b.offset ~last
               [ (b.key, b.offset, b.len) ])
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
      | Some buf -> post worker [| page; ("buffer", inj buf) |] [| buf |])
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
  let id = t.next in
  t.next <- id + 1;
  let p, resolve, _ = Promise.with_resolvers () in
  Int_tbl.add t.waiting id resolve;
  post t.worker
    (Array.append [| ("query", inj (Js.number_of_float (float id))) |] fields)
    [||];
  p
  |> Promise.then_ (fun msg ->
      if not (Js.Unsafe.equals (field msg "error") Js.null) then
        Promise.reject
          (Promise.error_of_exn (Failure (Js.to_string (field msg "error"))))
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
      if not t.whole then
        Option.iter
          (fun s ->
            let keys = Array.fold_left (fun l (_, b) -> b.key :: l) [] blobs in
            let keys = Array.fold_left (fun l b -> b.key :: l) keys pages in
            ignore (Store.dataset s ~url:t.url ~identity:t.identity keys))
          t.store;
      ( List.map tile (Js.to_array (field msg "tiles") |> Array.to_list),
        blobs,
        pages ))

(* Only one viewport query at a time. If the camera moved while waiting,
   the next frame asks for the latest rectangle. Region downloads use a
   separate query and never replace the visible blob descriptors. *)
let window t z left top right bottom ~on_change =
  let bounds = (left, top, right, bottom) in
  match t.views.(z) with
  | Some v when Poly.(v.bounds = bounds) ->
      t.descriptors <- v.payloads;
      Some (v.hits, Int_tbl.length v.payloads)
  | _ when t.loading -> None
  | _ ->
      t.loading <- true;
      let done_ tiles blobs =
        t.loading <- false;
        let payloads = Int_tbl.of_seq (Array.to_seq blobs) in
        t.views.(z) <- Some { bounds; hits = tiles; payloads };
        on_change ()
      in
      ignore
        (query t ~region:false [| box z left top right bottom |]
        |> Promise.map (fun (tiles, blobs, _) -> done_ tiles blobs)
        |> Promise.catch (fun _ ->
            Gl.report "DEM directory page unavailable";
            done_ [] [||];
            Promise.resolve ()));
      None

let open_pack ~labels ~include_flat ~store ~url ~on_ready ~on_tile ~on_failure
    ~on_error =
  ignore
    (Store.fetch_manifest ~load store url
    |> Promise.map (fun (m : Store.manifest) ->
        let worker =
          Js.Unsafe.new_obj
            (field Js.Unsafe.global "Worker")
            [| inj (Js.string "dem_worker.js") |]
        in
        let fail reason =
          ignore (Js.Unsafe.meth_call worker "terminate" [||]);
          on_error reason
        in
        let waiting = Int_tbl.create 4 in
        let message ev =
          let msg = field ev "data" in
          let error = field msg "error" in
          if not (Js.Unsafe.equals (field msg "page") Js.null) then
            page_request worker store url msg
          else if not (Js.Unsafe.equals (field msg "query") Js.null) then (
            let id = int msg "query" in
            let resolve = Int_tbl.find waiting id in
            Int_tbl.remove waiting id;
            resolve msg)
          else if not (Js.Unsafe.equals error Js.null) then
            if Js.Unsafe.equals (field msg "index") Js.null then
              fail (Js.to_string error)
            else (
              Gl.report (Js.to_string error);
              on_failure (int msg "index"))
          else if not (Js.Unsafe.equals (field msg "samples") Js.null) then
            on_tile
              {
                index = int msg "index";
                base = number msg "base";
                step = number msg "step";
                samples = field msg "samples";
                labels = field msg "labels";
                payload = Js.Opt.to_option (field msg "payload");
              }
          else begin
            let tiles = Array.map tile (Js.to_array (field msg "tiles")) in
            let blobs = Array.map blob (Js.to_array (field msg "blobs")) in
            let paged = Js.strict_equals (field msg "paged") Js._true in
            let whole = Js.to_bool (field msg "whole") in
            Option.iter
              (fun s ->
                let keys =
                  if whole then []
                  else Array.to_list (Array.map (fun b -> b.key) blobs)
                in
                ignore (Store.dataset s ~url ~identity:m.identity keys))
              store;
            on_ready
              {
                identity = m.identity;
                paged;
                waiting;
                next = 1;
                cached = 0;
                requests = 0;
                loading = false;
                views = Array.make 16 None;
                descriptors = Int_tbl.create 8;
                unique =
                  (if paged then int msg "unique" else Array.length blobs);
                worker;
                store;
                url;
                whole;
                tiles;
                levels = (int msg "min", int msg "max");
                footprint =
                  Option.map
                    (fun v ->
                      (int v "left", int v "top", int v "right", int v "bottom"))
                    (Js.Opt.to_option (field msg "footprint"));
                blobs;
                on_failure;
              }
          end
        in
        Js.Unsafe.set worker "onmessage" (Js.wrap_callback message);
        Js.Unsafe.set worker "onerror"
          (Js.wrap_callback (fun _ -> fail "worker failed"));
        post worker
          [|
            ("open", inj m.buf);
            ("labels", inj (Js.bool labels));
            ("includeFlat", inj (Js.bool include_flat));
          |]
          [| m.buf |])
    |> Promise.catch (fun _ ->
        on_error ("could not load " ^ url);
        Promise.resolve ()))

let request t ~retain ~wanted indices =
  let descriptors = t.descriptors in
  let lookup i = if t.paged then Int_tbl.find descriptors i else t.blobs.(i) in
  let deliver i buf =
    if wanted i then
      let index = ("index", inj (Js.number_of_float (float i))) in
      let b = lookup i in
      let info =
        [|
          index;
          ("retain", inj (Js.bool retain));
          ("offset", inj (Js.number_of_float b.offset));
          ("len", inj (Js.number_of_float (float b.len)));
        |]
      in
      match buf with
      | None -> post t.worker info [||]
      | Some b ->
          post t.worker (Array.append info [| ("buffer", inj b) |]) [| b |]
    else t.on_failure i
  in
  let fetch (r : int Chunk_policy.range) =
    let result =
      match t.store with
      | Some s ->
          let items =
            List.map
              (fun i ->
                let b = lookup i in
                (b.key, b.offset, b.len))
              r.items
          in
          fst (Store.fetch s ~url:t.url ~first:r.first ~last:r.last items)
          |> Promise.map (fun (res : Store.fetched) -> List.map snd res.chunks)
      | None ->
          range t.url r.first r.last
          |> Promise.map (fun ((buf : Typed_array.arrayBuffer Js.t), whole) ->
              List.map
                (fun i ->
                  let b = lookup i in
                  let pos =
                    int_of_float (b.offset -. if whole then 0. else r.first)
                  in
                  Some (buf##slice pos (pos + b.len)))
                r.items)
    in
    ignore
      (result
      |> Promise.then_
           ~on_error:(fun _ ->
             List.iter t.on_failure r.items;
             Promise.resolve ())
           (fun chunks ->
             List.iter2
               (fun i -> function
                 | None ->
                     Gl.report "DEM blob differs from directory";
                     t.on_failure i
                 | Some _ as buf -> deliver i buf)
               r.items chunks;
             Promise.resolve ()))
  in
  let network ids =
    List.map
      (fun i ->
        let b = lookup i in
        (b.offset, b.len, i))
      ids
    |> Chunk_policy.coalesce ~max_length:1048576 ~max_gap:0
    |> List.iter fetch
  in
  if t.whole then List.iter (fun i -> deliver i None) indices
  else
    match t.store with
    | None -> network indices
    | Some s ->
        let local, remote =
          List.partition (fun i -> Store.has s (lookup i).key) indices
        in
        network remote;
        List.iter
          (fun i ->
            let b = lookup i in
            ignore
              (Store.get s b.key ~length:b.len
              |> Promise.map (function
                | None when wanted i -> network [ i ]
                | buf -> deliver i buf)))
          local

let region t ~halo (frame : Map_pack.frame) (bounds : Map_chunk.box) =
  if t.whole then Promise.resolve (t.url, [], [])
  else
    let world = 2. *. Float.pi *. Mercator.radius in
    let left = 0.5 +. ((frame.origin_x +. bounds.min_x) /. world)
    and right = 0.5 +. ((frame.origin_x +. bounds.max_x) /. world)
    and top = 0.5 -. ((frame.origin_y +. bounds.max_y) /. world)
    and bottom = 0.5 -. ((frame.origin_y +. bounds.min_y) /. world) in
    if t.paged then
      let lo, hi = t.levels in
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
          ( t.url,
            Array.to_list (Array.map (fun (_, b) -> item b) blobs),
            Array.to_list (Array.map item pages) ))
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
        t.tiles;
      let items =
        List.filter_map
          (fun i ->
            if hits.(i) then
              let b = t.blobs.(i) in
              Some (b.key, b.offset, b.len)
            else None)
          (List.init (count t) Fun.id)
      in
      Promise.resolve (t.url, items, [])
