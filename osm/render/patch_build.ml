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

(* ---- A build ---- *)

(* The part last read is kept open. *)
type reader = {
  path : string;
  cuts : float array;
  mutable part : int;
  mutable ic : In_channel.t option;
}

type side = {
  file : string;
  identity : string;
  data : string;
  parts : float array;
  items : int;
  kind : int -> Unpack.kind;
  hash : int -> string;
  length : int -> int;
  bytes : reader -> int -> string;
}

let close r = Option.iter In_channel.close r.ic

let with_reader side f =
  let r = { path = side.data; cuts = side.parts; part = 0; ic = None } in
  Fun.protect ~finally:(fun () -> close r) (fun () -> f r)

let read r ~offset ~length =
  let part, base = Parts.of_offset r.cuts offset in
  let ic =
    match r.ic with
    | Some ic when r.part = part -> ic
    | _ ->
        close r;
        r.ic <- None;
        let ic = In_channel.open_bin (Parts.part_url r.path part) in
        r.part <- part;
        r.ic <- Some ic;
        ic
  in
  In_channel.seek ic (Int64.of_float (offset -. base));
  match In_channel.really_input_string ic length with
  | Some s -> s
  | None -> fail "%s: truncated data" r.path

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

(* ---- Patches ---- *)

let unpack kind s =
  Unpack.unpack kind
    (match Unpack.deflated kind s with
    | None -> s
    | Some (length, pos) ->
        Deflate.inflate_raw ~length (String.sub s pos (String.length s - pos)))

type made =
  | Held  (** Unchanged, or as another item. *)
  | Whole of string  (** No patch: why. *)
  | Patch of { patch : string; references : int list }

(* Not worth a patch above this share of the whole chunk. *)
let worth patch whole = 4 * patch <= 3 * whole

let make ~old_unpacked ~references side r item =
  let kind = side.kind item in
  let whole = side.bytes r item in
  if
    not
      (String.equal
         (Map_digest.digest Map_format.Map_manifest.Sha256_128 whole)
         (side.hash item))
  then fail "%s: item %d differs from its hash" side.file item;
  match
    let unpacked = unpack kind whole in
    (unpacked, String.equal (Unpack.repack kind unpacked) whole)
  with
  | exception C.Format_error _ -> Whole "not unpacked"
  | _, false -> Whole "not rebuilt alike"
  | unpacked, true -> (
      let old =
        List.filter_map
          (fun i -> Option.map (fun s -> (i, s)) (old_unpacked i))
          (references item)
      in
      match List.split old with
      | [], _ -> Whole "nothing in common"
      | references, old ->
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
            end)

(* Runs of items of a kind, as Patch_set. *)
let runs side =
  let rec go item l =
    if item = side.items then List.rev l
    else
      let kind = side.kind item in
      go (item + 1)
        (match l with
        | (k, n) :: rest when Unpack.code k = Unpack.code kind ->
            (k, n + 1) :: rest
        | l -> (kind, 1) :: l)
  in
  go 0 []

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
  counts : (string * counts) list;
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

let total r = List.fold_left (fun a (_, c) -> add a c) none r.counts

(* Larger than the largest file that is cached (web/deploy_map.py). *)
let max_patches = 480 * 1024 * 1024

let write ~old side ~name ~dir ~task_items ~classes ~class_of ~once ~references
    =
  if String.equal old.identity side.identity then
    fail "%s and %s are the same" old.file side.file;
  let held = String_tbl.create 65536 in
  for i = 0 to old.items - 1 do
    String_tbl.replace held (old.hash i) ()
  done;
  let items = side.items in
  let first_of = String_tbl.create 1024 in
  if once then
    for i = items - 1 downto 0 do
      String_tbl.replace first_of (side.hash i) i
    done;
  let repeated i =
    match String_tbl.find_opt first_of (side.hash i) with
    | Some first -> first <> i
    | None -> false
  in
  let entries = Array.make items None in
  let path f = Filename.concat dir (f ~data:name ~old_identity:old.identity) in
  let patches_file = path Set.patches_name
  and index_file = path Set.index_name in
  (* A task: items close to one another, so that they share their references. *)
  let task k =
    with_reader side (fun r ->
        with_reader old (fun o ->
            let old_unpacked =
              cached 16 (fun i ->
                  match unpack (old.kind i) (old.bytes o i) with
                  | s -> Some s
                  | exception C.Format_error _ -> None)
            in
            let references = references ~old:o r in
            let first = k * task_items in
            Array.init
              (min task_items (items - first))
              (fun j ->
                let item = first + j in
                if String_tbl.mem held (side.hash item) || repeated item then
                  Held
                else make ~old_unpacked ~references side r item)))
  in
  let counts = Array.make (List.length classes) none in
  let why = String_tbl.create 8 in
  let count item c =
    let k = class_of item in
    counts.(k) <- add counts.(k) c
  in
  let tmp = patches_file ^ ".tmp" and offset = ref 0 in
  Fun.protect
    ~finally:(fun () -> if Sys.file_exists tmp then Sys.remove tmp)
    (fun () ->
      Out_channel.with_open_bin tmp (fun oc ->
          Pool.map_ordered
            ~n:((items + task_items - 1) / task_items)
            task
            (fun k made ->
              Array.iteri
                (fun j m ->
                  let item = (k * task_items) + j in
                  match m with
                  | Held -> ()
                  | Whole reason ->
                      count item
                        { none with left = 1; left_bytes = side.length item };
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
                          whole_bytes = side.length item;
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
        Set.to_string ~old_identity:old.identity ~new_identity:side.identity
          ~old_runs:(runs old) ~new_runs:(runs side) entries
      in
      (* The patches first: a client finds them by the index. *)
      Sys.rename tmp patches_file;
      Out_channel.with_open_bin index_file (fun oc ->
          Out_channel.output_string oc index);
      {
        patches_file;
        index_file;
        index_bytes = String.length index;
        counts = List.mapi (fun k name -> (name, counts.(k))) classes;
        reasons =
          String_tbl.fold (fun reason n l -> (reason, n) :: l) why []
          |> List.sort (fun (a, _) (b, _) -> String.compare a b);
      })
