let magic = "OSMPATCH"
let version = 2
let fixed = 64
let block_items = 256
let max_references = 8

(* More than any map needs (the planet: some 300 kB): a client fetches it whole. *)
let max_head = 1 lsl 22

(* Below 2^30: a position in a part is an [int] of the browser's too (31 bits), which one
   in the patches as a whole is not. *)
let max_part = (1 lsl 30) - 1
let fail fmt = Printf.ksprintf (fun s -> raise (Container.Format_error s)) fmt

type block = {
  offset : int;
  length : int;
  first_patch : float;
  bytes : int;
  sum : string;
}

type patch = { part : int; offset : int; length : int; references : int list }
type item = Patch of patch | Same_as of int

type t = {
  old_identity : string;
  new_identity : string;
  patches_length : float;
  parts : float array;  (** {!Parts}. *)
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
let parts t = t.parts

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
  let patches_length, parts =
    let n = get () in
    (* A byte each at least. *)
    if n < 1 || n > length - !pos then fail "patch index: %d parts" n;
    let stop = ref 0. in
    let ends =
      Array.init n (fun _ ->
          let bytes = get () in
          if bytes > max_part then fail "patch index: a part of %d bytes" bytes;
          stop := !stop +. float bytes;
          !stop)
    in
    let parts = Array.sub ends 0 (n - 1) in
    match Parts.check ~total:!stop parts with
    | Ok () -> (!stop, parts)
    | Error e -> fail "patch index: %s" e
  in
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
  let offset = ref (fixed + length) and first_patch = ref 0. in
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
        first_patch := !first_patch +. float bytes;
        b)
  in
  if !pos <> length then fail "patch index: %d bytes too many" (length - !pos);
  if !first_patch <>. patches_length then
    fail "patch index: %.0f bytes of patches, not %.0f" !first_patch
      patches_length;
  {
    old_identity = String.sub s 16 16;
    new_identity = String.sub s 32 16;
    patches_length;
    parts;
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
  let pos = ref 0 and at = ref 0 and before = ref 0 and same = ref 0 in
  let found = ref [] in
  for item = first to min items (first + block_items) - 1 do
    match get s ~pos with
    | 0 -> ()
    | 1 ->
        let i = !same + Bp32.unzigzag32 (get s ~pos) in
        if i < 0 || i >= item then
          fail "patch index: item %d the same as %d" item i;
        same := i + 1;
        found := (item, Same_as i) :: !found
    | code ->
        let length = code - 1 in
        let n = get s ~pos in
        if n < 1 || n > max_references then fail "patch index: %d references" n;
        let references =
          List.init n (fun _ ->
              before := !before + Bp32.unzigzag32 (get s ~pos);
              !before)
        in
        if length > b.bytes - !at then
          fail "patch index: block %d: patches too long" k;
        let start = b.first_patch +. float !at in
        if
          not
            (Parts.check_span ~total:t.patches_length t.parts ~offset:start
               ~length)
        then fail "patch index: the patch of item %d in two parts" item;
        let part, base = Parts.of_offset t.parts start in
        let offset = Float.to_int (start -. base) in
        found := (item, Patch { part; offset; length; references }) :: !found;
        at := !at + length
  done;
  if !pos <> String.length s || !at <> b.bytes then
    fail "patch index: block %d: wrong lengths" k;
  List.rev !found

(* ---- Writing ---- *)

type entry =
  | Nothing
  | Patched of { length : int; references : int list }
  | Same of int

type writer = {
  max_bytes : int;
  mutable items : int;
  mutable ends : int list;  (** The lengths of the parts before the last. *)
  mutable part : int;
  mutable last : int;  (** The length of the last part. *)
  heads : Buffer.t;  (** Of the blocks, in the head. *)
  written : Buffer.t;  (** The blocks. *)
  (* The block being written. *)
  block : Buffer.t;
  mutable some : bool;
  mutable bytes : int;
  mutable before : int;
  mutable same : int;
}

let writer ?(max_bytes = max_part) () =
  if max_bytes < 1 || max_bytes > max_part then
    invalid_arg "Patch_set.writer: max_bytes";
  {
    max_bytes;
    items = 0;
    ends = [];
    part = 0;
    last = 0;
    heads = Buffer.create 4096;
    written = Buffer.create 65536;
    block = Buffer.create 2048;
    some = false;
    bytes = 0;
    before = 0;
    same = 0;
  }

let uleb = Bp32.put_uleb_int

let end_block w =
  if w.some then begin
    let s = Buffer.contents w.block in
    uleb w.heads (String.length s);
    uleb w.heads w.bytes;
    Buffer.add_string w.heads (String.sub (Digest.string s) 0 4);
    Buffer.add_string w.written s
  end
  else begin
    uleb w.heads 0;
    uleb w.heads 0
  end;
  Buffer.clear w.block;
  w.some <- false;
  w.bytes <- 0;
  w.before <- 0;
  w.same <- 0

let add w entry =
  let b = w.block in
  (match entry with
  | Nothing -> uleb b 0
  | Same i ->
      if i < 0 || i >= w.items then invalid_arg "Patch_set.add: same";
      w.some <- true;
      uleb b 1;
      uleb b (Bp32.zigzag32 (i - w.same));
      w.same <- i + 1
  | Patched { length; references } ->
      let n = List.length references in
      if length < 1 || length > w.max_bytes || n < 1 || n > max_references then
        invalid_arg "Patch_set.add: patch";
      (* As Parts.plan_cuts. *)
      if length > w.max_bytes - w.last then begin
        w.ends <- w.last :: w.ends;
        w.part <- w.part + 1;
        w.last <- 0
      end;
      w.last <- w.last + length;
      w.some <- true;
      w.bytes <- w.bytes + length;
      uleb b (length + 1);
      uleb b n;
      List.iter
        (fun r ->
          uleb b (Bp32.zigzag32 (r - w.before));
          w.before <- r)
        references);
  w.items <- w.items + 1;
  if w.items mod block_items = 0 then end_block w;
  w.part

let finish w ~old_identity ~new_identity ~old_runs ~new_runs =
  if
    String.length old_identity <> 16
    || String.length new_identity <> 16
    || List.fold_left (fun n (_, c) -> n + c) 0 new_runs <> w.items
  then invalid_arg "Patch_set.finish";
  if w.items mod block_items <> 0 then end_block w;
  let head = Buffer.create (4096 + Buffer.length w.heads) in
  uleb head (w.part + 1);
  List.iter (uleb head) (List.rev (w.last :: w.ends));
  List.iter
    (fun runs ->
      uleb head (List.length runs);
      List.iter
        (fun (kind, count) ->
          uleb head (Chunk_unpack.code kind);
          uleb head count)
        runs)
    [ new_runs; old_runs ];
  Buffer.add_buffer head w.heads;
  let head = Buffer.contents head in
  if String.length head > max_head then
    invalid_arg "Patch_set.finish: a head too long";
  let b =
    Buffer.create (fixed + String.length head + Buffer.length w.written)
  in
  Buffer.add_string b magic;
  Buffer.add_int32_le b (Int32.of_int version);
  Buffer.add_int32_le b (Int32.of_int (String.length head));
  Buffer.add_string b old_identity;
  Buffer.add_string b new_identity;
  Buffer.add_string b (Digest.string (old_identity ^ new_identity ^ head));
  Buffer.add_string b head;
  Buffer.add_buffer b w.written;
  Buffer.contents b
