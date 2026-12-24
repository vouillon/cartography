let magic = "OSMPATCH"
let version = 3
let fixed = 64
let block_items = 256
let page_blocks = 256
let max_references = 8
let max_aside = 3

(* More than any map needs (the planet: a few kB): a client fetches it whole. *)
let max_head = 1 lsl 20

(* Below 2^30: a position in a part is an [int] of the browser's too (31 bits), which one
   in the patches as a whole is not. *)
let max_part = (1 lsl 30) - 1
let fail fmt = Printf.ksprintf (fun s -> raise (Container.Format_error s)) fmt

(* The patches, or those aside. *)
type files = { total : float; cuts : float array  (** {!Parts}. *) }

(* A block, or a page of the directory: its range in the index, and where its patches are,
   and those aside. *)
type span = {
  offset : int;
  length : int;
  main : float;
  main_bytes : float;
  beside : float;
  beside_bytes : float;
  sum : string;
}

type page = { number : int; spans : span array }

type patch = {
  aside : bool;
  part : int;
  offset : int;
  length : int;
  references : int list;
}

type item = Unchanged of int | Same_as of int | Patch of patch * patch list

type t = {
  old_identity : string;
  new_identity : string;
  length : int;
  main : files;
  beside : files;
  old_runs : (int * int) list;  (** Kind, count. *)
  new_runs : (int * int) list;
  items : int;
  directory : span array;
  blocks : int array;  (** Where those of each page begin. *)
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
let aside_name ~data ~old_identity = name ~data ~old_identity "aside.patches"
let old_identity t = t.old_identity
let new_identity t = t.new_identity
let length t = t.length
let files t ~aside = if aside then t.beside else t.main
let patches_length t ~aside = (files t ~aside).total
let parts t ~aside = (files t ~aside).cuts

let get s ~pos =
  try Bp32.get_uleb_int s ~pos
  with Bp32.Format_error e -> fail "patch index: %s" e

(* The patches of a block or of a page may take more than an [int] of the browser's. *)
let get_bytes s ~pos =
  match Bp32.get_uleb128 s ~pos with
  | n when Int64.compare n 0L >= 0 && Int64.compare n 0x20000000000000L < 0 ->
      Int64.to_float n
  | n -> fail "patch index: %Lu bytes of patches" n
  | exception Bp32.Format_error e -> fail "patch index: %s" e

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

let check_sum what sum s =
  if not (String.equal (String.sub (Digest.string s) 0 4) sum) then
    fail "patch index: %s: wrong checksum" what

(* The number of groups of [n] that [count] things make. *)
let groups n count = (count / n) + min 1 (count mod n)

(* [count] spans, whose numbers are at [pos] in [s]: one after the other from [offset], their
   patches from [main] and [beside]. [inside] reads what a page says more. *)
let read_spans s ~pos ~count ~offset ~main ~beside ~inside =
  let offset = ref offset and main = ref main and beside = ref beside in
  let spans =
    Array.init count (fun _ ->
        let length = get s ~pos in
        inside ();
        let main_bytes = get_bytes s ~pos in
        let beside_bytes = get_bytes s ~pos in
        let checksum =
          if length = 0 then ""
          else if String.length s - !pos < 4 then fail "patch index: truncated"
          else begin
            pos := !pos + 4;
            String.sub s (!pos - 4) 4
          end
        in
        let span =
          {
            offset = !offset;
            length;
            main = !main;
            main_bytes;
            beside = !beside;
            beside_bytes;
            sum = checksum;
          }
        in
        offset := sum !offset length;
        main := !main +. main_bytes;
        beside := !beside +. beside_bytes;
        span)
  in
  if !pos <> String.length s then
    fail "patch index: %d bytes too many" (String.length s - !pos);
  (spans, !offset, !main, !beside)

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
  let files ~least =
    let n = get () in
    (* A byte each at least. *)
    if n < least || n > length - !pos then fail "patch index: %d parts" n;
    let stop = ref 0. in
    let ends =
      Array.init n (fun _ ->
          let bytes = get () in
          if bytes > max_part then fail "patch index: a part of %d bytes" bytes;
          stop := !stop +. float bytes;
          !stop)
    in
    let cuts = Array.sub ends 0 (max 0 (n - 1)) in
    match Parts.check ~total:!stop cuts with
    | Ok () -> { total = !stop; cuts }
    | Error e -> fail "patch index: %s" e
  in
  let main = files ~least:1 in
  let beside = files ~least:0 in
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
  let count = groups page_blocks (groups block_items items) in
  if count > (length - !pos) / 4 then fail "patch index: %d items" items;
  let inside = ref [] in
  let directory, stop, total, total_beside =
    read_spans head ~pos ~count ~offset:(fixed + length) ~main:0. ~beside:0.
      ~inside:(fun () -> inside := get () :: !inside)
  in
  if total <>. main.total || total_beside <>. beside.total then
    fail "patch index: %.0f and %.0f bytes of patches, not %.0f and %.0f" total
      total_beside main.total beside.total;
  let stop = ref stop in
  let blocks =
    Array.map
      (fun bytes ->
        let start = !stop in
        stop := sum start bytes;
        start)
      (Array.of_list (List.rev !inside))
  in
  {
    old_identity = String.sub s 16 16;
    new_identity = String.sub s 32 16;
    length = !stop;
    main;
    beside;
    old_runs;
    new_runs;
    items;
    directory;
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
let page_of block = block / page_blocks

let page t k =
  if k < 0 || k >= Array.length t.directory then None
  else
    let p = t.directory.(k) in
    Some (p.offset, p.length)

let read_page t k s =
  if k < 0 || k >= Array.length t.directory then fail "patch index: page %d" k;
  let p = t.directory.(k) in
  if String.length s <> p.length then fail "patch index: page %d: truncated" k;
  check_sum "page" p.sum s;
  let count =
    min page_blocks (groups block_items t.items - (k * page_blocks))
  in
  let spans, stop, main, beside =
    read_spans s ~pos:(ref 0) ~count ~offset:t.blocks.(k) ~main:p.main
      ~beside:p.beside ~inside:ignore
  in
  if
    (stop
    <> if k + 1 < Array.length t.blocks then t.blocks.(k + 1) else t.length)
    || main <>. p.main +. p.main_bytes
    || beside <>. p.beside +. p.beside_bytes
  then fail "patch index: page %d: wrong lengths" k;
  { number = k; spans }

let span page k =
  let i = k - (page.number * page_blocks) in
  if i < 0 || i >= Array.length page.spans then None
  else
    let b = page.spans.(i) in
    if b.length = 0 then None else Some b

let block page k =
  Option.map (fun (b : span) -> (b.offset, b.length)) (span page k)

let read_block t page k s =
  match span page k with
  | None -> fail "patch index: block %d" k
  | Some b ->
      if String.length s <> b.length then
        fail "patch index: block %d: truncated" k;
      check_sum "block" b.sum s;
      let first = k * block_items in
      let stop = min t.items (first + block_items) in
      let pos = ref 0 in
      let get () = get s ~pos in
      (* The next item expected of the old version, and among the copies. *)
      let old = ref first and same = ref first in
      let number expected =
        let i = !expected + Bp32.unzigzag32 (get ()) in
        if i < 0 then fail "patch index: item %d" i;
        i
      in
      let main_at = ref 0. and beside_at = ref 0. in
      let patch ~aside ~length references =
        let files = files t ~aside in
        let at, start, bytes =
          if aside then (beside_at, b.beside, b.beside_bytes)
          else (main_at, b.main, b.main_bytes)
        in
        if float length >. bytes -. !at then
          fail "patch index: block %d: patches too long" k;
        let start = start +. !at in
        if
          not
            (Parts.check_span ~total:files.total files.cuts ~offset:start
               ~length)
        then fail "patch index: block %d: a patch in two parts" k;
        at := !at +. float length;
        let part, base = Parts.of_offset files.cuts start in
        let offset = Float.to_int (start -. base) in
        { aside; part; offset; length; references }
      in
      let rec go item found =
        if item = stop then List.rev found
        else
          let t = get () in
          let n = t / 4 in
          if t land 3 = 3 then begin
            let count = (n land 7) + 1 and others = n / 8 in
            if others > max_aside then fail "patch index: %d patches" others;
            let length = get () in
            let references =
              List.init count (fun _ ->
                  let r = number old in
                  old := r + 1;
                  r)
            in
            let main = patch ~aside:false ~length references in
            let beside =
              List.init others (fun _ ->
                  let length = get () in
                  match List.nth_opt references (get ()) with
                  | Some r -> patch ~aside:true ~length [ r ]
                  | None -> fail "patch index: item %d: no such reference" item)
            in
            go (item + 1) ((item, Patch (main, beside)) :: found)
          end
          else begin
            if n >= stop - item then fail "patch index: block %d: too long" k;
            let next = item + n + 1 in
            match t land 3 with
            | 0 -> go next found
            | 1 ->
                let i = number old in
                old := i + n + 1;
                go next
                  (List.rev_append
                     (run item n (fun j -> Unchanged (i + j)))
                     found)
            | _ ->
                let i = number same in
                if i >= item then
                  fail "patch index: item %d the same as %d" item i;
                same := i + n + 1;
                go next
                  (List.rev_append
                     (run item n (fun j -> Same_as (i + j)))
                     found)
          end
      and run item n f = List.init (n + 1) (fun j -> (item + j, f j)) in
      let found = go first [] in
      if
        !pos <> String.length s
        || !main_at <>. b.main_bytes
        || !beside_at <>. b.beside_bytes
      then fail "patch index: block %d: wrong lengths" k;
      found

(* ---- Writing ---- *)

type entry =
  | Nothing
  | Old of int
  | Patched of { length : int; references : int list; aside : (int * int) list }
  | Same of int

(* Files being written. *)
type sink = {
  mutable ends : int list;  (** The lengths of the parts before the last. *)
  mutable part : int;  (** -1: none yet. *)
  mutable last : int;  (** The length of the last part. *)
  mutable in_block : float;
  mutable in_page : float;
}

(* Items one after the other that are written as one: what the first is, their number. *)
type run =
  | No_run
  | Unknown of int
  | From_old of int * int
  | As_before of int * int

type writer = {
  max_bytes : int;
  mutable items : int;
  mains : sink;
  asides : sink;
  heads : Buffer.t;  (** Of the pages of the directory, in the head. *)
  directory : Buffer.t;
  written : Buffer.t;  (** The blocks. *)
  (* The page being written. *)
  page : Buffer.t;
  mutable page_start : int;  (** In [written]. *)
  (* The block being written. *)
  block : Buffer.t;
  mutable run : run;
  mutable some : bool;
  mutable old : int;
  mutable same : int;
}

let sink ~part = { ends = []; part; last = 0; in_block = 0.; in_page = 0. }

let writer ?(max_bytes = max_part) () =
  if max_bytes < 1 || max_bytes > max_part then
    invalid_arg "Patch_set.writer: max_bytes";
  {
    max_bytes;
    items = 0;
    mains = sink ~part:0;
    asides = sink ~part:(-1);
    heads = Buffer.create 4096;
    directory = Buffer.create 4096;
    written = Buffer.create 65536;
    page = Buffer.create 4096;
    page_start = 0;
    block = Buffer.create 2048;
    run = No_run;
    some = false;
    old = 0;
    same = 0;
  }

let uleb = Bp32.put_uleb_int
let uleb_bytes b n = Bp32.put_uleb128 b (Int64.of_float n)

let add_sum b s =
  if not (String.equal s "") then
    Buffer.add_string b (String.sub (Digest.string s) 0 4)

let end_run w =
  let b = w.block in
  let put code count = uleb b ((4 * (count - 1)) + code) in
  (match w.run with
  | No_run -> ()
  | Unknown count -> put 0 count
  | From_old (first, count) ->
      put 1 count;
      uleb b (Bp32.zigzag32 (first - w.old));
      w.old <- first + count
  | As_before (first, count) ->
      put 2 count;
      uleb b (Bp32.zigzag32 (first - w.same));
      w.same <- first + count);
  w.run <- No_run

let end_block w =
  end_run w;
  let s = if w.some then Buffer.contents w.block else "" in
  uleb w.page (String.length s);
  List.iter
    (fun f ->
      uleb_bytes w.page f.in_block;
      f.in_page <- f.in_page +. f.in_block;
      f.in_block <- 0.)
    [ w.mains; w.asides ];
  add_sum w.page s;
  Buffer.add_string w.written s;
  Buffer.clear w.block;
  w.some <- false;
  w.old <- w.items;
  w.same <- w.items

let end_page w =
  let s = Buffer.contents w.page in
  uleb w.heads (String.length s);
  uleb w.heads (Buffer.length w.written - w.page_start);
  List.iter
    (fun f ->
      uleb_bytes w.heads f.in_page;
      f.in_page <- 0.)
    [ w.mains; w.asides ];
  add_sum w.heads s;
  Buffer.add_string w.directory s;
  Buffer.clear w.page;
  w.page_start <- Buffer.length w.written

(* A patch more. As Parts.plan_cuts. *)
let place w f length =
  if f.part < 0 then f.part <- 0;
  if length > w.max_bytes - f.last then begin
    f.ends <- f.last :: f.ends;
    f.part <- f.part + 1;
    f.last <- 0
  end;
  f.last <- f.last + length;
  f.in_block <- f.in_block +. float length;
  f.part

let add w entry =
  let b = w.block in
  let run next =
    end_run w;
    w.run <- next
  in
  let placed =
    match entry with
    | Nothing ->
        (match w.run with
        | Unknown count -> w.run <- Unknown (count + 1)
        | _ -> run (Unknown 1));
        (w.mains.part, [])
    | Old i ->
        if i < 0 then invalid_arg "Patch_set.add: old";
        w.some <- true;
        (match w.run with
        | From_old (first, count) when first + count = i ->
            w.run <- From_old (first, count + 1)
        | _ -> run (From_old (i, 1)));
        (w.mains.part, [])
    | Same i ->
        if i < 0 || i >= w.items then invalid_arg "Patch_set.add: same";
        w.some <- true;
        (match w.run with
        | As_before (first, count) when first + count = i ->
            w.run <- As_before (first, count + 1)
        | _ -> run (As_before (i, 1)));
        (w.mains.part, [])
    | Patched { length; references; aside } ->
        let n = List.length references in
        let wrong length = length < 1 || length > w.max_bytes in
        if
          wrong length || n < 1 || n > max_references
          || List.exists (fun r -> r < 0) references
          || List.compare_length_with aside max_aside > 0
          || List.exists (fun (l, k) -> wrong l || k < 0 || k >= n) aside
        then invalid_arg "Patch_set.add: patch";
        end_run w;
        w.some <- true;
        uleb b ((4 * ((8 * List.length aside) + n - 1)) + 3);
        uleb b length;
        List.iter
          (fun r ->
            uleb b (Bp32.zigzag32 (r - w.old));
            w.old <- r + 1)
          references;
        List.iter
          (fun (length, k) ->
            uleb b length;
            uleb b k)
          aside;
        let part = place w w.mains length in
        (part, List.map (fun (length, _) -> place w w.asides length) aside)
  in
  w.items <- w.items + 1;
  if w.items mod block_items = 0 then begin
    end_block w;
    if w.items mod (block_items * page_blocks) = 0 then end_page w
  end;
  placed

let finish w ~old_identity ~new_identity ~old_runs ~new_runs =
  if
    String.length old_identity <> 16
    || String.length new_identity <> 16
    || List.fold_left (fun n (_, c) -> n + c) 0 new_runs <> w.items
  then invalid_arg "Patch_set.finish";
  if w.items mod block_items <> 0 then end_block w;
  if Buffer.length w.page > 0 then end_page w;
  let head = Buffer.create (4096 + Buffer.length w.heads) in
  List.iter
    (fun f ->
      uleb head (f.part + 1);
      if f.part >= 0 then List.iter (uleb head) (List.rev (f.last :: f.ends)))
    [ w.mains; w.asides ];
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
  let length =
    fixed + String.length head + Buffer.length w.directory
    + Buffer.length w.written
  in
  if String.length head > max_head || length > max_part then
    invalid_arg "Patch_set.finish: an index too long";
  let b = Buffer.create length in
  Buffer.add_string b magic;
  Buffer.add_int32_le b (Int32.of_int version);
  Buffer.add_int32_le b (Int32.of_int (String.length head));
  Buffer.add_string b old_identity;
  Buffer.add_string b new_identity;
  Buffer.add_string b (Digest.string (old_identity ^ new_identity ^ head));
  Buffer.add_string b head;
  Buffer.add_buffer b w.directory;
  Buffer.add_buffer b w.written;
  Buffer.contents b
