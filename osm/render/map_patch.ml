module M = Map_format.Map_manifest
module V3 = Map_format.Map_chunk_v3
module Labels = Map_format.Map_labels
module C = Map_format.Container
module Unpack = Map_format.Chunk_unpack
module Build = Patch_build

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

let max_references = 3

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
   one at the same rank and its neighbours. *)
let page_references old map item =
  let p = map.m.paging.pages.(item - map.chunks) in
  let same (q : M.page) = Bool.equal q.labels p.labels && q.tier = p.tier in
  let rank pages =
    let n = ref 0 in
    Array.iter
      (fun (q : M.page) -> if same q && q.first < p.first then incr n)
      pages;
    !n
  in
  let rank = rank map.m.paging.pages in
  let all = ref [] in
  Array.iteri
    (fun i (q : M.page) -> if same q then all := (old.chunks + i) :: !all)
    old.m.paging.pages;
  List.rev !all |> List.filteri (fun k _ -> abs (k - rank) <= 1)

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

let write ~old map ~dir =
  Build.write ~old:(side old) (side map) ~name:map.m.data ~dir
    ~task_items:Map_format.Patch_set.block_items
    ~classes:[ "geometry"; "labels"; "index pages" ]
    ~class_of:(fun item ->
      match kind_of map item with Labels -> 1 | Raw -> 2 | _ -> 0)
    ~once:false
    ~references:(fun ~old:o r ->
      let old_features = Build.cached 128 (features old o) in
      fun item ->
        if item >= map.chunks then page_references old map item
        else references ~old_features ~features:(features map r) old map.m item)
