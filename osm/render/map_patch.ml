module M = Map_format.Map_manifest
module V3 = Map_format.Map_chunk_v3
module Labels = Map_format.Map_labels
module C = Map_format.Container
module Unpack = Map_format.Chunk_unpack
module Build = Patch_build
module Kind_tbl = Hashtbl.Make (Int)

let fail fmt = Printf.ksprintf failwith fmt

(* ---- A map ---- *)

type map = {
  file : string;
  m : M.t;
  identity : string;
  index : string;  (** The index file. *)
  chunks : int;
}

let read_map file =
  let s = In_channel.with_open_bin file In_channel.input_all in
  let m = M.read (C.source_of_string s) in
  if m.chunk_format <> V3.format || m.content_hash != M.Sha256_128 then
    fail "%s: not a map of format 3 with SHA-256/128 hashes" file;
  let index =
    if String.equal m.paging.index "" then ""
    else
      In_channel.with_open_bin
        (Filename.concat (Filename.dirname file) m.paging.index)
        In_channel.input_all
  in
  if not (String.equal index "") then
    M.load_index ~digest:Map_digest.digest m (C.source_of_string index);
  {
    file;
    m;
    identity = Map_digest.digest M.Sha256_128 s;
    index;
    chunks = Array.length m.chunks;
  }

let kind_of map item =
  if item >= map.chunks then Unpack.Raw
  else if M.is_label_chunk map.m item then Unpack.Labels
  else Unpack.Geometry

let hash map item =
  if item >= map.chunks then map.m.paging.pages.(item - map.chunks).hash
  else map.m.chunks.(item).hash

(* What a client fetches of an item. *)
let length map item =
  if item >= map.chunks then map.m.paging.pages.(item - map.chunks).length
  else map.m.chunks.(item).prefix

let bytes map r item =
  if item >= map.chunks then
    let p = map.m.paging.pages.(item - map.chunks) in
    String.sub map.index (Float.to_int p.offset) p.length
  else
    let c = map.m.chunks.(item) in
    Build.read r ~offset:c.offset ~length:c.prefix

(* The features of a chunk, each once, increasing: OSM type and id. *)
let features map r item =
  let c = map.m.chunks.(item) in
  let ids =
    match kind_of map item with
    | Labels ->
        let l =
          Labels.read_any ?icons:(M.icons_of_classes map.m)
            ~inflate:Deflate.inflate_raw
            (C.source_of_string (bytes map r item))
        in
        Array.map
          (fun (l : Labels.label) -> (Float.to_int l.id * 4) + l.osm_type)
          l.labels
    | _ ->
        let info, ids =
          V3.read_tail
            (Build.read r
               ~offset:(c.offset +. float c.prefix)
               ~length:(c.length - c.prefix))
        in
        let ids =
          Map_format.Bp32.decode_deltas64 ids ~count:(Array.length info)
        in
        Array.mapi (fun i id -> (Int64.to_int id * 4) + (info.(i) land 3)) ids
  in
  Array.of_list (List.sort_uniq Int.compare (Array.to_list ids))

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

(* ---- The references of a chunk ---- *)

let max_references = 2

(* The old chunks looked into for the features of a new one: those of the same tier whose
   box meets its box, the nearest boxes first beyond so many. *)
let max_candidates = 32

let candidates old m item =
  let c = m.M.chunks.(item) in
  let dx = m.frame.origin_x -. old.m.frame.origin_x
  and dy = m.frame.origin_y -. old.m.frame.origin_y in
  let box =
    {
      Map_format.Map_chunk.min_x = c.box.min_x +. dx;
      min_y = c.box.min_y +. dy;
      max_x = c.box.max_x +. dx;
      max_y = c.box.max_y +. dy;
    }
  in
  let found =
    if M.is_label_chunk m item then
      let tier = M.label_tier_of_chunk m item in
      if tier < Array.length old.m.label_tiers then
        M.search_labels old.m ~tier box
      else []
    else
      let tier = M.tier_of_chunk m item in
      if tier < Array.length old.m.tiers then M.search old.m ~tier box else []
  in
  if List.compare_length_with found max_candidates <= 0 then found
  else
    let distance i =
      let b = old.m.chunks.(i).box in
      Float.abs (b.min_x -. box.min_x)
      +. Float.abs (b.min_y -. box.min_y)
      +. Float.abs (b.max_x -. box.max_x)
      +. Float.abs (b.max_y -. box.max_y)
    in
    List.map (fun i -> (distance i, i)) found
    |> List.sort (fun (a, i) (b, j) ->
        match Float.compare a b with 0 -> Int.compare i j | c -> c)
    |> List.filteri (fun k _ -> k < max_candidates)
    |> List.map snd

(* The old chunks with the most features of a new one. *)
let references ~old_features ~features old m item =
  let mine = features item in
  List.filter_map
    (fun i ->
      let n = common mine (old_features i) in
      if n = 0 then None else Some (n, i))
    (candidates old m item)
  |> List.sort (fun (a, i) (b, j) ->
      match Int.compare b a with 0 -> Int.compare i j | c -> c)
  |> List.filteri (fun k _ -> k < max_references)
  |> List.map snd |> List.sort Int.compare

(* The old pages that hold the chunks at the same places: of the same tier and kind, the
   spatially nearest overlapping page (or proportional rank if none overlaps), with the
   one before or the one after. *)
let page_box (m : M.t) (p : M.page) =
  let min_x = ref infinity
  and min_y = ref infinity
  and max_x = ref neg_infinity
  and max_y = ref neg_infinity in
  for j = p.first to p.first + p.count - 1 do
    let b = m.chunks.(j).box in
    if b.min_x <=. b.max_x then begin
      if b.min_x <. !min_x then min_x := b.min_x;
      if b.min_y <. !min_y then min_y := b.min_y;
      if b.max_x >. !max_x then max_x := b.max_x;
      if b.max_y >. !max_y then max_y := b.max_y
    end
  done;
  {
    Map_format.Map_chunk.min_x = !min_x;
    min_y = !min_y;
    max_x = !max_x;
    max_y = !max_y;
  }

let box_distance (a : Map_format.Map_chunk.box) (b : Map_format.Map_chunk.box) =
  Float.abs (a.min_x -. b.min_x)
  +. Float.abs (a.min_y -. b.min_y)
  +. Float.abs (a.max_x -. b.max_x)
  +. Float.abs (a.max_y -. b.max_y)

let page_references old map =
  let key (p : M.page) = (2 * p.tier) + if p.labels then 1 else 0 in
  (* The pages of each kind, by number. *)
  let kinds (m : M.t) =
    let t = Kind_tbl.create 16 in
    Array.iteri
      (fun i p ->
        Kind_tbl.replace t (key p)
          (i :: Option.value ~default:[] (Kind_tbl.find_opt t (key p))))
      m.paging.pages;
    fun k ->
      Array.of_list
        (List.rev (Option.value ~default:[] (Kind_tbl.find_opt t k)))
  in
  let pages = map.m.paging.pages in
  let old_pages = old.m.paging.pages in
  let ranks = Array.make (Array.length pages) 0 in
  let counts = Array.make (Array.length pages) 0 in
  let old_ranks = Array.make (Array.length old_pages) 0 in
  let of_old = kinds old.m and of_new = kinds map.m in
  let olds =
    Array.init
      (2 * (1 + Array.fold_left (fun n (p : M.page) -> max n p.tier) 0 pages))
      (fun k ->
        (* In the order of their chunks, as Map_manifest checks. *)
        let nw = of_new k in
        let n = Array.length nw in
        Array.iteri
          (fun rank i ->
            ranks.(i) <- rank;
            counts.(i) <- n)
          nw;
        let ol = of_old k in
        Array.iteri (fun rank i -> old_ranks.(i) <- rank) ol;
        ol)
  in
  let old_boxes = Array.map (page_box old.m) old_pages in
  let dx = map.m.frame.origin_x -. old.m.frame.origin_x
  and dy = map.m.frame.origin_y -. old.m.frame.origin_y in
  fun item ->
    let i = item - map.chunks in
    let p = pages.(i) in
    let same = olds.(key p) in
    let old_n = Array.length same in
    if old_n = 0 then []
    else
      let page k =
        if k >= 0 && k < old_n then Some (old.chunks + same.(k)) else None
      in
      let k = ranks.(i) and new_n = counts.(i) in
      let center =
        let b = page_box map.m p in
        let tier_ok =
          if p.labels then p.tier < Array.length old.m.label_tiers
          else p.tier < Array.length old.m.tiers
        in
        if tier_ok && b.min_x <=. b.max_x then
          let shifted =
            {
              Map_format.Map_chunk.min_x = b.min_x +. dx;
              min_y = b.min_y +. dy;
              max_x = b.max_x +. dx;
              max_y = b.max_y +. dy;
            }
          in
          match M.pages_in old.m ~labels:p.labels ~tier:p.tier shifted with
          | [] ->
              if new_n <= 1 then min k (old_n - 1)
              else ((k * (old_n - 1)) + ((new_n - 1) / 2)) / (new_n - 1)
          | first :: rest ->
              let best =
                List.fold_left
                  (fun (bd, bp) j ->
                    let d = box_distance old_boxes.(j) shifted in
                    if d <. bd || (d =. bd && j < bp) then (d, j) else (bd, bp))
                  (box_distance old_boxes.(first) shifted, first)
                  rest
              in
              old_ranks.(snd best)
        else if new_n <= 1 then min k (old_n - 1)
        else ((k * (old_n - 1)) + ((new_n - 1) / 2)) / (new_n - 1)
      in
      List.map (List.filter_map page)
        [ [ center - 1; center ]; [ center; center + 1 ] ]

(* ---- *)

let side map =
  {
    Build.file = map.file;
    identity = map.identity;
    data = Filename.concat (Filename.dirname map.file) map.m.data;
    parts = map.m.data_parts;
    items = map.chunks + Array.length map.m.paging.pages;
    kind = kind_of map;
    hash = hash map;
    length = length map;
    bytes = bytes map;
  }

let chain_file map ~dir =
  Filename.concat dir
    (Map_format.Patch_chain.name ~data:map.m.data ~identity:map.identity)

let identity map = map.identity

let write ?max_bytes ?steps ~old map ~dir =
  let page_references = page_references old map in
  Build.write ?max_bytes ?steps ~old:(side old) (side map) ~name:map.m.data
    ~chain_name:(Filename.basename (chain_file map ~dir))
    ~dir ~task_items:Map_format.Patch_set.block_items
    ~classes:[ "geometry"; "labels"; "index pages" ]
    ~class_of:(fun item ->
      match kind_of map item with Labels -> 1 | Raw -> 2 | _ -> 0)
    ~once:false
    ~references:(fun ~old:o r ->
      let old_features = Build.cached 128 (features old o) in
      fun item ->
        if item >= map.chunks then page_references item
        else
          [ references ~old_features ~features:(features map r) old map.m item ])
    ()
