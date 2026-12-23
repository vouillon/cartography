module M = Map_format.Map_manifest
module V3 = Map_format.Map_chunk_v3
module Labels = Map_format.Map_labels
module C = Map_format.Container
module Parts = Map_format.Parts
module Unpack = Map_format.Chunk_unpack
module Patch = Map_format.Chunk_patch
module Set = Map_format.Patch_set
module Pool = Engine_pool.Pool

(* Hash tables of items and hashes. *)
module Item_tbl = Hashtbl.Make (Int)
module String_tbl = Hashtbl.Make (String)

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

(* Reads of the data file, from one task: the part last read is kept open. *)
type reader = {
  map : map;
  mutable part : int;
  mutable ic : In_channel.t option;
}

let reader map = { map; part = 0; ic = None }
let close r = Option.iter In_channel.close r.ic

let read r ~offset ~length =
  let m = r.map.m in
  let part, base = Parts.of_offset m.data_parts offset in
  let ic =
    match r.ic with
    | Some ic when r.part = part -> ic
    | _ ->
        close r;
        let ic =
          In_channel.open_bin
            (Parts.part_url
               (Filename.concat (Filename.dirname r.map.file) m.data)
               part)
        in
        r.part <- part;
        r.ic <- Some ic;
        ic
  in
  In_channel.seek ic (Int64.of_float (offset -. base));
  match In_channel.really_input_string ic length with
  | Some s -> s
  | None -> fail "%s: truncated data" r.map.file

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

let bytes r item =
  let map = r.map in
  if item >= map.chunks then
    let p = map.m.paging.pages.(item - map.chunks) in
    String.sub map.index (Float.to_int p.offset) p.length
  else
    let c = map.m.chunks.(item) in
    read r ~offset:c.offset ~length:c.prefix

let unpack kind s =
  Unpack.unpack kind
    (match Unpack.deflated kind s with
    | None -> s
    | Some (length, pos) ->
        Deflate.inflate_raw ~length (String.sub s pos (String.length s - pos)))

(* The features of a chunk, each once, increasing: OSM type and id. *)
let features r item =
  let map = r.map in
  let c = map.m.chunks.(item) in
  let ids =
    match kind_of map item with
    | Labels ->
        let l =
          Labels.read_any ?icons:(M.icons_of_classes map.m)
            ~inflate:Deflate.inflate_raw
            (C.source_of_string (bytes r item))
        in
        Array.map
          (fun (l : Labels.label) -> (Float.to_int l.id * 4) + l.osm_type)
          l.labels
    | _ ->
        let info, ids =
          V3.read_tail
            (read r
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

(* The last values of a function of an item, one task's. *)
let cached capacity f =
  let values = Item_tbl.create 64 and order = Queue.create () in
  fun item ->
    match Item_tbl.find_opt values item with
    | Some v -> v
    | None ->
        let v = f item in
        if Queue.length order >= capacity then
          Item_tbl.remove values (Queue.pop order);
        Queue.push item order;
        Item_tbl.replace values item v;
        v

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

(* ---- Patches ---- *)

type made =
  | Held  (** Unchanged. *)
  | Whole of string  (** No patch: why. *)
  | Patch of { patch : string; references : int list }

(* Not worth a patch above this share of the whole chunk. *)
let worth patch whole = 4 * patch <= 3 * whole

let make ~old_unpacked ~references r item =
  let kind = kind_of r.map item in
  let whole = bytes r item in
  if not (String.equal (Map_digest.digest M.Sha256_128 whole) (hash r.map item))
  then fail "%s: item %d differs from its hash" r.map.file item;
  let unpacked = unpack kind whole in
  if not (String.equal (Unpack.repack kind unpacked) whole) then
    Whole "not rebuilt alike"
  else
    match references item with
    | [] -> Whole "nothing in common"
    | references ->
        let old = List.map old_unpacked references in
        if
          String.length unpacked > Patch.max_size
          || List.exists (fun s -> String.length s > Patch.max_size) old
        then Whole "too large"
        else
          let patch, used = Chunk_diff.patch ~references:old unpacked in
          let pick l = List.map (List.nth l) used in
          if
            List.is_empty used
            || not (worth (String.length patch) (String.length whole))
          then Whole "patch not smaller"
          else begin
            (* As the client will. *)
            let h = Patch.header patch in
            let payload =
              Deflate.inflate_raw ~length:h.payload
                (String.sub patch h.pos (String.length patch - h.pos))
            in
            let made = Patch.apply h ~references:(pick old) ~payload in
            if not (String.equal (Unpack.repack kind made) whole) then
              fail "the patch of item %d does not give it back" item;
            Patch { patch; references = pick references }
          end

(* Runs of items of a kind, as Patch_set. *)
let runs map =
  let labels = ref 0 in
  for i = 0 to map.chunks - 1 do
    if M.is_label_chunk map.m i then incr labels
  done;
  [
    (Unpack.Geometry, map.chunks - !labels);
    (Unpack.Labels, !labels);
    (Unpack.Raw, Array.length map.m.paging.pages);
  ]

type counts = {
  patches : int;
  whole_bytes : int;
  patch_bytes : int;
  left : int;
  left_bytes : int;
}

type result = {
  patches_file : string;
  index_file : string;
  index_bytes : int;
  geometry : counts;
  labels : counts;
  pages : counts;
  reasons : (string * int) list;
}

let none =
  { patches = 0; whole_bytes = 0; patch_bytes = 0; left = 0; left_bytes = 0 }

let add a b =
  {
    patches = a.patches + b.patches;
    whole_bytes = a.whole_bytes + b.whole_bytes;
    patch_bytes = a.patch_bytes + b.patch_bytes;
    left = a.left + b.left;
    left_bytes = a.left_bytes + b.left_bytes;
  }

let total r = add r.geometry (add r.labels r.pages)

(* Larger than the largest file that is cached (web/deploy_map.py). *)
let max_patches = 480 * 1024 * 1024

let write ~old map ~dir =
  if String.equal old.identity map.identity then
    fail "%s and %s are the same map" old.file map.file;
  let held = String_tbl.create 65536 in
  for i = 0 to old.chunks + Array.length old.m.paging.pages - 1 do
    String_tbl.replace held (hash old i) ()
  done;
  let items = map.chunks + Array.length map.m.paging.pages in
  let entries = Array.make items None in
  let path name =
    Filename.concat dir (name ~data:map.m.data ~old_identity:old.identity)
  in
  let patches_file = path Set.patches_name
  and index_file = path Set.index_name in
  (* A task: the items of a block, close to one another, so that they share their
     references. *)
  let task k =
    let r = reader map and o = reader old in
    Fun.protect
      ~finally:(fun () ->
        close r;
        close o)
      (fun () ->
        let old_unpacked =
          cached 16 (fun i -> unpack (kind_of old i) (bytes o i))
        in
        let old_features = cached 128 (features o) in
        let references item =
          if item >= map.chunks then page_references old map item
          else references ~old_features ~features:(features r) old map.m item
        in
        let first = k * Set.block_items in
        Array.init
          (min Set.block_items (items - first))
          (fun j ->
            let item = first + j in
            if String_tbl.mem held (hash map item) then Held
            else make ~old_unpacked ~references r item))
  in
  let counts = Array.make 3 none and why = String_tbl.create 8 in
  let slot item =
    match kind_of map item with Geometry | Tail -> 0 | Labels -> 1 | Raw -> 2
  in
  let count item c = counts.(slot item) <- add counts.(slot item) c in
  let tmp = patches_file ^ ".tmp" and offset = ref 0 in
  Fun.protect
    ~finally:(fun () -> if Sys.file_exists tmp then Sys.remove tmp)
    (fun () ->
      Out_channel.with_open_bin tmp (fun oc ->
          Pool.map_ordered
            ~n:((items + Set.block_items - 1) / Set.block_items)
            task
            (fun k made ->
              Array.iteri
                (fun j m ->
                  let item = (k * Set.block_items) + j in
                  match m with
                  | Held -> ()
                  | Whole reason ->
                      count item
                        { none with left = 1; left_bytes = length map item };
                      String_tbl.replace why reason
                        (1
                        + Option.value ~default:0
                            (String_tbl.find_opt why reason))
                  | Patch { patch; references } ->
                      let n = String.length patch in
                      count item
                        {
                          none with
                          patches = 1;
                          whole_bytes = length map item;
                          patch_bytes = n;
                        };
                      offset := !offset + n;
                      if !offset > max_patches then
                        fail "more than %d MB of patches: too large a file"
                          (max_patches / 1048576);
                      Out_channel.output_string oc patch;
                      entries.(item) <- Some (n, references))
                made));
      let index =
        Set.to_string ~old_identity:old.identity ~new_identity:map.identity
          ~old_runs:(runs old) ~new_runs:(runs map) entries
      in
      (* The patches first: a client finds them by the index. *)
      Sys.rename tmp patches_file;
      Out_channel.with_open_bin index_file (fun oc ->
          Out_channel.output_string oc index);
      {
        patches_file;
        index_file;
        index_bytes = String.length index;
        geometry = counts.(0);
        labels = counts.(1);
        pages = counts.(2);
        reasons =
          String_tbl.fold (fun reason n l -> (reason, n) :: l) why []
          |> List.sort (fun (a, _) (b, _) -> String.compare a b);
      })
