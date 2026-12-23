module R = Map_format.Route_pack
module C = Map_format.Container
module Bp32 = Map_format.Bp32
module Unpack = Map_format.Chunk_unpack
module Build = Patch_build
module String_set = Set.Make (String)

let fail fmt = Printf.ksprintf failwith fmt
let digest = Map_digest.digest Map_format.Map_manifest.Sha256_128
let read_file f = In_channel.with_open_bin f In_channel.input_all

(* ---- A pack ---- *)

(* On the grid of the geometry, tenths of a unit of the frame. *)
type box = { x0 : int; y0 : int; x1 : int; y1 : int }

let nothing = { x0 = max_int; y0 = max_int; x1 = min_int; y1 = min_int }

let union a b =
  {
    x0 = min a.x0 b.x0;
    y0 = min a.y0 b.y0;
    x1 = max a.x1 b.x1;
    y1 = max a.y1 b.y1;
  }

type pack = {
  file : string;
  m : R.cells_manifest;
  identity : string;
  index : string;  (** The index file. *)
  data : string;
  chunks : int;
  geometry : box array;  (** Per chunk; [nothing] if not of geometry. *)
  cells : box array;  (** Of their geometry. *)
  pieces : box array;  (** Of their geometry and of all below. *)
}

let kind_geometry = 0
let kind_piece = 1
let kind_metric = 2

let meta m i =
  match R.chunk_meta m i with
  | Some c -> c
  | None -> fail "routing pack: chunk %d is in no page" i

(* The head of a geometry chunk (cells.rs), found through the first bytes. *)
let geometry_head s =
  let c =
    C.read ~magic:"OSMRGEOM" ~version:R.cells_version (C.source_of_string s)
  in
  (c, C.u32s c "head")

let box_of_head (h : C.int32s) =
  let v i = Int32.to_int h.{i} in
  { x0 = v 4; y0 = v 5; x1 = v 6; y1 = v 7 }

let read_chunk m r i =
  let c = meta m i in
  Build.read r ~offset:c.ck_offset ~length:c.ck_length

let side pack =
  let page i = pack.m.c_pages.(i - pack.chunks) in
  let of_item chunk of_page i =
    if i < pack.chunks then chunk (meta pack.m i) else of_page (page i)
  in
  {
    Build.file = pack.file;
    identity = pack.identity;
    data = pack.data;
    parts = pack.m.c_chunk_parts;
    items = pack.chunks + Array.length pack.m.c_pages;
    kind = (fun i -> if i < pack.chunks then Unpack.Routing else Raw);
    hash =
      of_item
        (fun (c : R.chunk_meta) -> c.ck_hash)
        (fun (p : R.page_dir) -> p.pg_hash);
    length =
      of_item
        (fun (c : R.chunk_meta) -> c.ck_length)
        (fun (p : R.page_dir) -> p.pg_length);
    bytes =
      (fun r i ->
        if i < pack.chunks then read_chunk pack.m r i
        else
          let p = page i in
          String.sub pack.index (Float.to_int p.pg_offset) p.pg_length);
  }

let read_pack file =
  let s = read_file file in
  let m = R.read_cells_manifest (C.source_of_string s) in
  let base = Filename.remove_extension file in
  let index =
    if Array.length m.c_pages = 0 then "" else read_file (base ^ ".rcellsidx")
  in
  Array.iteri
    (fun i (p : R.page_dir) ->
      let s =
        match String.sub index (Float.to_int p.pg_offset) p.pg_length with
        | s when String.equal (digest s) p.pg_hash -> s
        | _ | (exception Invalid_argument _) ->
            fail "%s: page %d of its index differs from its hash" file i
      in
      ignore (R.load_cells_page m i (C.source_of_string s) : int list))
    m.c_pages;
  let chunks = R.chunk_count m in
  let pack =
    {
      file;
      m;
      identity = digest s;
      index;
      data = base ^ ".rchunks";
      chunks;
      geometry = [||];
      cells = [||];
      pieces = [||];
    }
  in
  let geometry =
    Build.with_reader (side pack) (fun r ->
        Array.init chunks (fun i ->
            if (meta m i).ck_kind = kind_geometry then
              box_of_head (snd (geometry_head (read_chunk m r i)))
            else nothing))
  in
  let all ids = Array.fold_left (fun b i -> union b geometry.(i)) nothing ids in
  let cell c =
    match m.c_cells_arr.(c) with
    | Some c -> c
    | None -> fail "%s: cell %d is in no page" file c
  in
  let cells = Array.init m.c_cells (fun c -> all (cell c).cl_geom_chunks) in
  let pieces =
    Array.map (fun (p : R.piece_info) -> all p.p_geom_chunks) m.c_pieces_arr
  in
  let below p box = if p >= 0 then pieces.(p) <- union pieces.(p) box in
  Array.iteri (fun c box -> below (cell c).cl_parent_piece box) cells;
  (* A piece comes after its parent. *)
  for p = m.c_pieces - 1 downto 0 do
    below m.c_pieces_arr.(p).p_parent pieces.(p)
  done;
  { pack with geometry; cells; pieces }

(* ---- The references of an item ---- *)

let max_references = 3

let shift dx dy b =
  if b.x0 > b.x1 then b
  else { x0 = b.x0 + dx; y0 = b.y0 + dy; x1 = b.x1 + dx; y1 = b.y1 + dy }

let distance a b =
  let empty b = b.x0 > b.x1 in
  if empty a || empty b then if empty a && empty b then 0 else max_int
  else
    abs (a.x0 - b.x0) + abs (a.y0 - b.y0) + abs (a.x1 - b.x1) + abs (a.y1 - b.y1)

(* The [n] items with the least [cost], those of a same cost in the order of [items].
   Of a large pack, all the chunks are looked at for each: nothing is allocated. *)
let least n cost items =
  let best = Array.make n (-1) and costs = Array.make n max_int in
  let count = ref 0 in
  Array.iter
    (fun i ->
      let c = cost i in
      if !count < n || c < costs.(n - 1) then begin
        let k = ref (min !count (n - 1)) in
        while !k > 0 && c < costs.(!k - 1) do
          costs.(!k) <- costs.(!k - 1);
          best.(!k) <- best.(!k - 1);
          decr k
        done;
        costs.(!k) <- c;
        best.(!k) <- i;
        if !count < n then incr count
      end)
    items;
  Array.to_list (Array.sub best 0 !count)

(* Those of [items] whose boxes are the nearest. *)
let nearest n boxes box items = least n (fun i -> distance boxes.(i) box) items
let interval first count = Array.init count (fun i -> first + i)

(* The first points of the edges of a geometry chunk, each once, increasing. *)
let points pack r i =
  let c, h = geometry_head (read_chunk pack.m r i) in
  let box = box_of_head h in
  let d =
    Bp32.decode_zigzag (C.bytes c "pt_anchors") ~count:(2 * Int32.to_int h.{1})
  in
  let x = ref box.x0 and y = ref box.y0 in
  Array.init
    (Array.length d / 2)
    (fun i ->
      x := !x + d.(2 * i);
      y := !y + d.((2 * i) + 1);
      (!x, !y))

let shifted dx dy = Array.map (fun (x, y) -> (x + dx, y + dy))

let ordered points =
  Array.of_list
    (List.sort_uniq Int.compare
       (Array.to_list (Array.map (fun (x, y) -> (x lsl 31) + y) points)))

let common a b =
  let rec go i j n =
    if i = Array.length a || j = Array.length b then n
    else
      let c = Int.compare a.(i) b.(j) in
      if c = 0 then go (i + 1) (j + 1) (n + 1)
      else if c < 0 then go (i + 1) j n
      else go i (j + 1) n
  in
  go 0 0 0

(* Those of [candidates] with the most points of [mine]. *)
let most_common ~points mine candidates =
  let shared =
    Array.of_list
      (List.filter_map
         (fun i ->
           let n = common mine (points i) in
           if n = 0 then None else Some (i, n))
         candidates)
  in
  interval 0 (Array.length shared)
  |> least max_references (fun k -> -snd shared.(k))
  |> List.map (fun k -> fst shared.(k))

let profile pack k =
  if k < Array.length pack.m.c_profiles then pack.m.c_profiles.(k) else ""

(* The group of [old] of the first metric of group [g] that it has. *)
let same_group old pack g =
  let groups = pack.m.c_metric_group in
  let rec go k =
    if k = Array.length groups then None
    else if groups.(k) <> g then go (k + 1)
    else
      match
        Array.find_index
          (String.equal (profile pack k))
          (Array.mapi (fun k _ -> profile old k) old.m.c_metric_group)
      with
      | Some k -> Some old.m.c_metric_group.(k)
      | None -> go (k + 1)
  in
  go 0

let group_of first counts i =
  let rec go g = if i < first.(g) + counts.(g) then g else go (g + 1) in
  go 0

let references ~old pack ~old_reader ~reader =
  let m = pack.m and om = old.m in
  let tenths a b = Float.to_int (Float.round ((a -. b) *. 10.)) in
  let dx = tenths m.c_frame.origin_x om.c_frame.origin_x
  and dy = tenths m.c_frame.origin_y om.c_frame.origin_y in
  let groups = Array.init m.c_groups (same_group old pack) in
  let old_points =
    Build.cached 256 (fun i -> ordered (points old old_reader i))
  in
  let points i = shifted dx dy (points pack reader i) in
  let geometries =
    interval 0 old.chunks |> Array.to_list
    |> List.filter (fun i -> (meta om i).ck_kind = kind_geometry)
    |> Array.of_list
  in
  (* A chunk that two groups have a copy of counts once. *)
  let distinct l =
    List.fold_left
      (fun (seen, l) i ->
        let h = (meta om i).ck_hash in
        if String_set.mem h seen then (seen, l)
        else (String_set.add h seen, i :: l))
      (String_set.empty, []) l
    |> snd |> List.rev
  in
  let piece p =
    let info = m.c_pieces_arr.(p) in
    match groups.(info.p_group) with
    | None -> None
    | Some g ->
        List.nth_opt
          (nearest 1 old.pieces
             (shift dx dy pack.pieces.(p))
             (interval om.c_group_first_piece.(g) om.c_group_pieces.(g)))
          0
  in
  fun item ->
    if item >= pack.chunks then
      let p = item - pack.chunks in
      let g = m.c_pages.(p).pg_group in
      match groups.(g) with
      | Some og when p - m.c_group_first_page.(g) < om.c_group_pages.(og) ->
          [
            old.chunks + om.c_group_first_page.(og) + p
            - m.c_group_first_page.(g);
          ]
      | _ -> []
    else
      let c = meta m item in
      let l =
        if c.ck_kind = kind_geometry then
          let box = shift dx dy pack.geometry.(item) in
          nearest 32 old.geometry box geometries
          |> distinct
          |> most_common ~points:old_points (ordered (points item))
        else if c.ck_kind = kind_piece then
          Option.to_list (piece c.ck_arg0)
          |> List.map (fun p -> om.c_pieces_arr.(p).p_chunk)
        else if c.ck_kind = kind_metric then
          match piece c.ck_arg0 with
          | None -> []
          | Some p ->
              Array.to_list om.c_pieces_arr.(p).p_metric_chunks
              |> List.filter (fun i ->
                  String.equal
                    (profile old (meta om i).ck_arg1)
                    (profile pack c.ck_arg1))
        else
          let cell = c.ck_arg0 in
          let g = group_of m.c_group_first_cell m.c_group_cells cell in
          match (groups.(g), m.c_cells_arr.(cell)) with
          | Some g, Some info ->
              let all points ids =
                ordered (Array.concat (List.map points (Array.to_list ids)))
              in
              let box = shift dx dy pack.cells.(cell) in
              let cells i =
                match om.c_cells_arr.(i) with
                | Some c -> c
                | None -> assert false
              in
              nearest 8 old.cells box
                (interval om.c_group_first_cell.(g) om.c_group_cells.(g))
              |> most_common
                   ~points:(fun i ->
                     Array.concat
                       (List.map old_points
                          (Array.to_list (cells i).cl_geom_chunks))
                     |> Array.to_list |> List.sort_uniq Int.compare
                     |> Array.of_list)
                   (all points info.cl_geom_chunks)
              |> List.map (fun i -> (cells i).cl_chunk)
          | _ -> []
      in
      List.sort Int.compare l

(* ---- *)

let write ~old pack ~dir =
  let class_of item =
    if item >= pack.chunks then 4 else min 3 (max 0 (meta pack.m item).ck_kind)
  in
  Build.write ~old:(side old) (side pack)
    ~name:
      (Map_format.Patch_set.undated
         ~data:(Filename.basename pack.data)
         ~identity:pack.identity)
    ~dir ~task_items:32
    ~classes:[ "geometry"; "pieces"; "metrics"; "cells"; "index pages" ]
    ~class_of ~once:true
    ~references:(fun ~old:old_reader reader ->
      references ~old pack ~old_reader ~reader)
