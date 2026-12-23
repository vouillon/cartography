module C = Map_format.Container
module Parts = Map_format.Parts
module Unpack = Map_format.Chunk_unpack
module Patch = Map_format.Chunk_patch
module Set = Map_format.Patch_set
module Pool = Engine_pool.Pool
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

(* The first item with each hash: open addressing on 32-bit numbers, 8 to 16 bytes per item,
   as a build of the planet has millions. *)
module By_hash = struct
  open Bigarray

  type t = {
    slots : (int32, int32_elt, c_layout) Array1.t;  (** -1: free. *)
    hash : int -> string;
  }

  (* The slot of [h], or the free one where it would be. *)
  let slot t h =
    let mask = Array1.dim t.slots - 1 in
    let rec go k =
      let i = Int32.to_int t.slots.{k} in
      if i < 0 || String.equal (t.hash i) h then k else go ((k + 1) land mask)
    in
    go (Int64.to_int (String.get_int64_le h 0) land mask)

  let create items hash =
    let rec size n = if n >= 2 * items then n else size (2 * n) in
    let slots = Array1.create int32 c_layout (size 16) in
    Array1.fill slots (-1l);
    let t = { slots; hash } in
    for i = 0 to items - 1 do
      let k = slot t (hash i) in
      if Int32.compare slots.{k} 0l < 0 then slots.{k} <- Int32.of_int i
    done;
    t

  (* -1: none. *)
  let find t h = Int32.to_int t.slots.{slot t h}
end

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
  parts : int;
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
let default_max_bytes = 480 * 1024 * 1024

let write ?(max_bytes = default_max_bytes) ~old side ~name ~dir ~task_items
    ~classes ~class_of ~once ~references () =
  if String.equal old.identity side.identity then
    fail "%s and %s are the same" old.file side.file;
  let index = Set.writer ~max_bytes () in
  let held = By_hash.create old.items old.hash in
  let items = side.items in
  let firsts = if once then Some (By_hash.create items side.hash) else None in
  (* The first item with the same bytes, if another. *)
  let same item =
    match firsts with
    | None -> None
    | Some t ->
        let first = By_hash.find t (side.hash item) in
        if first = item then None else Some first
  in
  (* The items that have a patch. *)
  let patched = Bytes.make items '\000' in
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
                if
                  By_hash.find held (side.hash item) >= 0
                  || Option.is_some (same item)
                then Held
                else make ~old_unpacked ~references side r item)))
  in
  let counts = Array.make (List.length classes) none in
  let why = String_tbl.create 8 in
  let count item c =
    let k = class_of item in
    counts.(k) <- add counts.(k) c
  in
  let left item reason =
    count item { none with left = 1; left_bytes = side.length item };
    String_tbl.replace why reason
      (1 + Option.value ~default:0 (String_tbl.find_opt why reason))
  in
  let part = Parts.part_url patches_file in
  let tmp p = part p ^ ".tmp" in
  (* The part being written. *)
  let last = ref 0 and oc = ref (Out_channel.open_bin (tmp 0)) in
  let entry item = function
    | Held -> (
        match same item with
        | Some first when Bytes.get_uint8 patched first = 1 ->
            ignore (Set.add index (Same first) : int)
        | _ -> ignore (Set.add index Nothing : int))
    | Whole reason ->
        left item reason;
        ignore (Set.add index Nothing : int)
    | Patch { patch; _ } when String.length patch > max_bytes ->
        left item "larger than a file of patches";
        ignore (Set.add index Nothing : int)
    | Patch { patch; references } ->
        let n = String.length patch in
        count item
          {
            none with
            patches = 1;
            whole_bytes = side.length item;
            patch_bytes = n;
          };
        let p = Set.add index (Patched { length = n; references }) in
        if p <> !last then begin
          Out_channel.close !oc;
          oc := Out_channel.open_bin (tmp p);
          last := p
        end;
        Out_channel.output_string !oc patch;
        Bytes.set_uint8 patched item 1
  in
  Fun.protect
    ~finally:(fun () ->
      Out_channel.close_noerr !oc;
      for p = 0 to !last do
        if Sys.file_exists (tmp p) then Sys.remove (tmp p)
      done)
    (fun () ->
      Pool.map_ordered
        ~n:((items + task_items - 1) / task_items)
        task
        (fun k made ->
          Array.iteri (fun j m -> entry ((k * task_items) + j) m) made);
      Out_channel.close !oc;
      let index =
        Set.finish index ~old_identity:old.identity ~new_identity:side.identity
          ~old_runs:(runs old) ~new_runs:(runs side)
      in
      (* The patches first: a client finds them by the index. *)
      for p = 0 to !last do
        Sys.rename (tmp p) (part p)
      done;
      Out_channel.with_open_bin index_file (fun oc ->
          Out_channel.output_string oc index);
      (* Those of a run before that made more parts: they would be published. *)
      let rec clean p =
        if Sys.file_exists (part p) then begin
          Sys.remove (part p);
          clean (p + 1)
        end
      in
      clean (!last + 1);
      {
        patches_file;
        parts = !last + 1;
        index_file;
        index_bytes = String.length index;
        counts = List.mapi (fun k name -> (name, counts.(k))) classes;
        reasons =
          String_tbl.fold (fun reason n l -> (reason, n) :: l) why []
          |> List.sort (fun (a, _) (b, _) -> String.compare a b);
      })

module For_testing = struct
  let first_with items hash =
    let t = By_hash.create items hash in
    fun h ->
      let i = By_hash.find t h in
      if i < 0 then None else Some i
end
