open Js_of_ocaml
open Map_format

type tile = { z : int; x : int; y : int; index : int }

type decoded = {
  index : int;
  base : float;
  step : float;
  samples : Typed_array.uint16Array Js.t;
  labels : Typed_array.float32Array Js.t;
}

type blob = { offset : float; len : int; key : string }

type t = {
  worker : Js.Unsafe.any;
  url : string;
  store : Store.t option;
  whole : bool;
  tiles : tile array;
  levels : int * int;
  blobs : blob array;
  on_failure : int -> unit;
}

let tiles t = t.tiles
let levels t = t.levels
let count t = Array.length t.blobs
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

(* A range server supplies the header, then the directory including its
   content keys. Re-read the 64 bytes with the directory so a rebuild cannot
   splice two different headers. Cache the resulting prefix as one manifest.
   Without content keys, keep the original whole-file offline behaviour. *)
let load url =
  (* 64-byte header + up to 64 roots, then at most 16384 pairs of 16-byte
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
        if
          (not (String.starts_with ~prefix:"DEMPACK1" h))
          || data <. 96. || data >. max_prefix || size <. data
          || size >. max_size
          || (flags <> 0 && flags <> 2)
        then
          Promise.reject (Promise.error_of_exn (Failure "invalid DEM header"))
        else
          let length = if flags = 0 then size else data in
          range url 0. (length -. 1.) |> Promise.map fst)

let open_pack ~labels ~store ~url ~on_ready ~on_tile ~on_failure ~on_error =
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
        let message ev =
          let msg = field ev "data" in
          let error = field msg "error" in
          if not (Js.Unsafe.equals error Js.null) then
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
              }
          else begin
            let tiles =
              Array.map
                (fun v ->
                  {
                    z = int v "z";
                    x = int v "x";
                    y = int v "y";
                    index = int v "index";
                  })
                (Js.to_array (field msg "tiles"))
            in
            let blobs =
              Array.map
                (fun v ->
                  {
                    offset = number v "offset";
                    len = int v "len";
                    key = Js.to_string (field v "key");
                  })
                (Js.to_array (field msg "blobs"))
            in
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
                worker;
                store;
                url;
                whole;
                tiles;
                levels = (int msg "min", int msg "max");
                blobs;
                on_failure;
              }
          end
        in
        Js.Unsafe.set worker "onmessage" (Js.wrap_callback message);
        Js.Unsafe.set worker "onerror"
          (Js.wrap_callback (fun _ -> fail "worker failed"));
        post worker
          [| ("open", inj m.buf); ("labels", inj (Js.bool labels)) |]
          [| m.buf |])
    |> Promise.catch (fun _ ->
        on_error ("could not load " ^ url);
        Promise.resolve ()))

let request t ~wanted indices =
  let deliver i buf =
    if wanted i then
      let index = ("index", inj (Js.number_of_float (float i))) in
      match buf with
      | None -> post t.worker [| index |] [||]
      | Some b -> post t.worker [| index; ("buffer", inj b) |] [| b |]
    else t.on_failure i
  in
  let fetch (r : int Chunk_policy.range) =
    let result =
      match t.store with
      | Some s ->
          let items =
            List.map
              (fun i ->
                let b = t.blobs.(i) in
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
                  let b = t.blobs.(i) in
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
        let b = t.blobs.(i) in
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
          List.partition (fun i -> Store.has s t.blobs.(i).key) indices
        in
        network remote;
        List.iter
          (fun i ->
            let b = t.blobs.(i) in
            ignore
              (Store.get s b.key ~length:b.len
              |> Promise.map (function
                | None when wanted i -> network [ i ]
                | buf -> deliver i buf)))
          local

let region t (frame : Map_pack.frame) (box : Map_chunk.box) =
  if t.whole then (t.url, [])
  else
    let world = 2. *. Float.pi *. Mercator.radius in
    let left = 0.5 +. ((frame.origin_x +. box.min_x) /. world)
    and right = 0.5 +. ((frame.origin_x +. box.max_x) /. world)
    and top = 0.5 -. ((frame.origin_y +. box.max_y) /. world)
    and bottom = 0.5 -. ((frame.origin_y +. box.min_y) /. world) in
    let hits = Array.make (count t) false in
    Array.iter
      (fun (v : tile) ->
        let n = float (1 lsl v.z) in
        if
          float v.x <. right *. n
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
    (t.url, items)
