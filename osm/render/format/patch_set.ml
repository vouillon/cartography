let magic = "OSMPATCH"
let version = 1
let fixed = 64
let block_items = 256
let max_references = 8

(* More than any map needs (France: 5 kB). *)
let max_head = 1 lsl 24
let fail fmt = Printf.ksprintf (fun s -> raise (Container.Format_error s)) fmt

type block = {
  offset : int;
  length : int;
  first_patch : int;
  bytes : int;
  sum : string;
}

type patch = { offset : int; length : int; references : int list }

type t = {
  old_identity : string;
  new_identity : string;
  patches_length : int;
  old_runs : (int * int) list;  (** Kind, count. *)
  new_runs : (int * int) list;
  blocks : block array;
}

let hex identity =
  let b = Buffer.create 32 in
  String.iter (fun c -> Printf.bprintf b "%02x" (Char.code c)) identity;
  Buffer.contents b

let name ~data ~old_identity ext =
  Printf.sprintf "%s.%s.%s"
    (Filename.remove_extension data)
    (hex old_identity) ext

let undated ~data ~identity =
  Printf.sprintf "%s.%s%s"
    (Filename.remove_extension data)
    (hex identity) (Filename.extension data)

let index_name ~data ~old_identity = name ~data ~old_identity "patchidx"
let patches_name ~data ~old_identity = name ~data ~old_identity "patches"
let old_identity t = t.old_identity
let new_identity t = t.new_identity
let patches_length t = t.patches_length

let get s ~pos =
  try Bp32.get_uleb_int s ~pos
  with Bp32.Format_error e -> fail "patch index: %s" e

let head_length s =
  if String.length s < fixed then fail "patch index: %d bytes" (String.length s);
  if not (String.equal (String.sub s 0 8) magic) then
    fail "patch index: bad magic";
  let v = String.get_int32_le s 8 and h = String.get_int32_le s 12 in
  if not (Int32.equal v (Int32.of_int version)) then
    fail "patch index: version %lu, not %d" v version;
  if Int32.compare h 1l < 0 || Int32.compare h (Int32.of_int max_head) > 0 then
    fail "patch index: a head of %lu bytes" h;
  Int32.to_int h

let sum a b =
  if b > max_int - a then fail "patch index: lengths too large" else a + b

let read s =
  let length = head_length s in
  if String.length s - fixed < length then
    fail "patch index: %d bytes, a head of %d" (String.length s) length;
  let head = String.sub s fixed length in
  if
    not
      (String.equal (String.sub s 48 16)
         (Digest.string (String.sub s 16 32 ^ head)))
  then fail "patch index: wrong checksum";
  let pos = ref 0 in
  let get () = get head ~pos in
  let patches_length = get () in
  let runs () =
    let n = get () in
    (* Two bytes each. *)
    if n > (length - !pos) / 2 then fail "patch index: %d runs" n;
    List.init n (fun _ ->
        let kind = get () in
        (kind, get ()))
  in
  let new_runs = runs () in
  let old_runs = runs () in
  let items = List.fold_left (fun n (_, c) -> sum n c) 0 new_runs in
  ignore (List.fold_left (fun n (_, c) -> sum n c) 0 old_runs : int);
  let count = (items / block_items) + min 1 (items mod block_items) in
  if count > (length - !pos) / 2 then fail "patch index: %d items" items;
  let offset = ref (fixed + length) and first_patch = ref 0 in
  let blocks =
    Array.init count (fun _ ->
        let length = get () in
        let bytes = get () in
        let checksum =
          if length = 0 then ""
          else if String.length head - !pos < 4 then
            fail "patch index: truncated head"
          else begin
            pos := !pos + 4;
            String.sub head (!pos - 4) 4
          end
        in
        let b =
          {
            offset = !offset;
            length;
            first_patch = !first_patch;
            bytes;
            sum = checksum;
          }
        in
        offset := sum !offset length;
        first_patch := sum !first_patch bytes;
        b)
  in
  if !pos <> length then fail "patch index: %d bytes too many" (length - !pos);
  if !first_patch <> patches_length then
    fail "patch index: %d bytes of patches, not %d" !first_patch patches_length;
  {
    old_identity = String.sub s 16 16;
    new_identity = String.sub s 32 16;
    patches_length;
    old_runs;
    new_runs;
    blocks;
  }

let rec kind_of runs item =
  match runs with
  | [] -> None
  | (kind, count) :: rest ->
      if item < count then Chunk_unpack.of_code kind
      else kind_of rest (item - count)

let kind t item = if item < 0 then None else kind_of t.new_runs item
let old_kind t item = if item < 0 then None else kind_of t.old_runs item
let block_of item = item / block_items

let block t k =
  if k < 0 || k >= Array.length t.blocks then None
  else
    let b = t.blocks.(k) in
    if b.length = 0 then None else Some (b.offset, b.length)

let read_block t k s =
  if k < 0 || k >= Array.length t.blocks then fail "patch index: block %d" k;
  let b = t.blocks.(k) in
  if
    String.length s <> b.length
    || not (String.equal (String.sub (Digest.string s) 0 4) b.sum)
  then fail "patch index: block %d: wrong checksum" k;
  let items = List.fold_left (fun n (_, c) -> n + c) 0 t.new_runs in
  let first = k * block_items in
  let pos = ref 0 and at = ref b.first_patch and before = ref 0 in
  let found = ref [] in
  for item = first to min items (first + block_items) - 1 do
    let length = get s ~pos in
    if length > 0 then begin
      let n = get s ~pos in
      if n < 1 || n > max_references then fail "patch index: %d references" n;
      let references =
        List.init n (fun _ ->
            before := !before + Bp32.unzigzag32 (get s ~pos);
            !before)
      in
      if length > b.first_patch + b.bytes - !at then
        fail "patch index: block %d: patches too long" k;
      found := (item, { offset = !at; length; references }) :: !found;
      at := !at + length
    end
  done;
  if !pos <> String.length s || !at <> b.first_patch + b.bytes then
    fail "patch index: block %d: wrong lengths" k;
  List.rev !found

let to_string ~old_identity ~new_identity ~old_runs ~new_runs patches =
  let count runs = List.fold_left (fun n (_, c) -> n + c) 0 runs in
  if
    String.length old_identity <> 16
    || String.length new_identity <> 16
    || count new_runs <> Array.length patches
  then invalid_arg "Patch_set.to_string";
  let uleb = Bp32.put_uleb_int in
  let head = Buffer.create 4096 and blocks = Buffer.create 65536 in
  uleb head
    (Array.fold_left
       (fun n p -> match p with None -> n | Some (length, _) -> n + length)
       0 patches);
  List.iter
    (fun runs ->
      uleb head (List.length runs);
      List.iter
        (fun (kind, count) ->
          uleb head (Chunk_unpack.code kind);
          uleb head count)
        runs)
    [ new_runs; old_runs ];
  let items = Array.length patches in
  for k = 0 to ((items + block_items - 1) / block_items) - 1 do
    let first = k * block_items in
    let these = Array.sub patches first (min block_items (items - first)) in
    if Array.for_all Option.is_none these then begin
      uleb head 0;
      uleb head 0
    end
    else begin
      let b = Buffer.create 2048 and before = ref 0 and bytes = ref 0 in
      Array.iter
        (function
          | None -> uleb b 0
          | Some (length, references) ->
              let n = List.length references in
              if length < 1 || n < 1 || n > max_references then
                invalid_arg "Patch_set.to_string: patch";
              bytes := !bytes + length;
              uleb b length;
              uleb b n;
              List.iter
                (fun r ->
                  uleb b (Bp32.zigzag32 (r - !before));
                  before := r)
                references)
        these;
      let s = Buffer.contents b in
      uleb head (String.length s);
      uleb head !bytes;
      Buffer.add_string head (String.sub (Digest.string s) 0 4);
      Buffer.add_string blocks s
    end
  done;
  let head = Buffer.contents head in
  let b = Buffer.create (fixed + String.length head + Buffer.length blocks) in
  Buffer.add_string b magic;
  Buffer.add_int32_le b (Int32.of_int version);
  Buffer.add_int32_le b (Int32.of_int (String.length head));
  Buffer.add_string b old_identity;
  Buffer.add_string b new_identity;
  Buffer.add_string b (Digest.string (old_identity ^ new_identity ^ head));
  Buffer.add_string b head;
  Buffer.add_buffer b blocks;
  Buffer.contents b
