(* The patches between two builds of a map (Chunk_unpack, Chunk_patch, Patch_set,
   Map_patch, Route_patch), and zlib's compressor in OCaml (Zlib_deflate): the compressor
   against the library's on synthetic strings; patches of synthetic strings; synthetic
   routing chunks of the four kinds; then, on maps built from
   the data files (missing ones print SKIP), every chunk unpacked and packed again to its
   very bytes (prefixes, tails, labels), and an update between two builds made with other
   options, item by item as the client does it. Corrupt patches, unpacked chunks and
   indexes: Format_error only, or bytes that the hash refuses.

     test_chunk_patch.exe [FILE.osm.pbf ...]
     test_chunk_patch.exe maps OLD.map NEW.map   (the same checks on these maps)
     test_chunk_patch.exe packs OLD.rcells NEW.rcells   (and on routing cell packs,
       which only cch makes: not run by dune)
     test_chunk_patch.exe releases V0 V1 ...   (updates to the last of several
       versions, .map or .rcells, through the patches from each to the next)
     test_chunk_patch.exe measure V0 V1 ...   (what they fetch, for regions of
       Luxembourg) *)

open Engine
open Map_format
open Osm_render
module M = Map_manifest
module U = Chunk_unpack
module P = Chunk_patch
module Set = Patch_set
module Chain = Patch_chain
module Plan = Patch_plan

let failures = ref 0

let check name ok detail =
  if ok then Printf.printf "ok   %s\n%!" name
  else begin
    incr failures;
    Printf.printf "FAIL %s: %s\n%!" name detail
  end

let read_file f = In_channel.with_open_bin f In_channel.input_all
let digest = Map_digest.digest M.Sha256_128
let rnd = Random.State.make [| 20261223 |]
let int n = Random.State.int rnd n

(* ---- zlib ---- *)

let bytes_of n f = String.init n (fun i -> Char.chr (f i land 255))

(* Text of a few words, runs, noise, what it held before: matches of every length and
   distance, blocks of the three kinds. *)
let sample n =
  let b = Buffer.create n in
  let words =
    Array.init 200 (fun _ -> bytes_of (1 + int 12) (fun _ -> 97 + int 26))
  in
  while Buffer.length b < n do
    match int 8 with
    | 0 -> Buffer.add_string b (String.make (1 + int 600) (Char.chr (int 256)))
    | 1 -> Buffer.add_string b (bytes_of (int 3000) (fun _ -> int 256))
    | 2 -> Buffer.add_string b (bytes_of (int 3000) (fun _ -> int 4))
    | 3 when Buffer.length b > 0 ->
        let at = int (Buffer.length b) in
        Buffer.add_string b
          (Buffer.sub b at (min (int 2000) (Buffer.length b - at)))
    | _ ->
        for _ = 0 to int 100 do
          Buffer.add_string b words.(int 200)
        done
  done;
  Buffer.sub b 0 n

let test_zlib () =
  let differ = ref 0
  and rust_differ = ref 0
  and inflate_err = ref 0
  and total = ref 0
  and size = ref 0 in
  let one s =
    incr total;
    size := !size + String.length s;
    let z = Zlib_deflate.raw s in
    let z_rust =
      Engine_kernels.Active.zlib_deflate_raw ~fallback:Zlib_deflate.raw s
    in
    if z_rust <> z then begin
      if !rust_differ = 0 then
        Printf.printf "     first rust difference: %d bytes\n" (String.length s);
      incr rust_differ
    end;
    let z6 = Deflate.deflate_raw ~level:6 s in
    if z <> z6 then begin
      if !differ = 0 then
        Printf.printf "     first difference: %d bytes\n" (String.length s);
      incr differ
    end;
    let check_inf raw =
      match Zlib_inflate.raw ~length:(String.length s) raw with
      | got when String.equal got s -> ()
      | _ | (exception Container.Format_error _) -> incr inflate_err
    in
    check_inf z;
    if String.length s <= 50_000 then check_inf (Deflate.deflate_raw ~level:9 s)
  in
  for n = 0 to 300 do
    one (sample n);
    one (bytes_of n (fun _ -> int 256));
    one (String.make n 'a')
  done;
  for _ = 1 to 300 do
    one (sample (int 60_000))
  done;
  (* Around the slides of zlib's window, and far beyond. *)
  List.iter
    (fun n ->
      for d = -4 to 4 do
        one (sample (n + d))
      done)
    [ 32506; 32768; 65274; 65536; 98042 ];
  for _ = 1 to 20 do
    one (sample (100_000 + int 500_000));
    one (bytes_of (int 200_000) (fun _ -> int 256));
    one (bytes_of (int 300_000) (fun _ -> int 2))
  done;
  (* Frequencies growing as Fibonacci's: codes longer than 15 bits, shortened. *)
  let a = ref 1 and b = ref 1 and s = Buffer.create 100_000 in
  for c = 0 to 21 do
    for _ = 1 to !a do
      Buffer.add_char s (Char.chr (3 * c))
    done;
    let c = !a + !b in
    a := !b;
    b := c
  done;
  let s = Buffer.to_bytes s in
  for i = Bytes.length s - 1 downto 1 do
    let j = int (i + 1) in
    let c = Bytes.get s i in
    Bytes.set s i (Bytes.get s j);
    Bytes.set s j c
  done;
  one (Bytes.to_string s);
  one (Bytes.sub_string s 0 16_000);
  check
    (Printf.sprintf "zlib level 6: the same bytes on %d strings (%d MB)" !total
       (!size / 1_000_000))
    (!differ = 0)
    (Printf.sprintf "%d differ" !differ);
  check
    (Printf.sprintf "zlib level 6 (Rust kernel): exact parity on %d strings"
       !total)
    (!rust_differ = 0)
    (Printf.sprintf "%d differ" !rust_differ);
  check
    (Printf.sprintf "Zlib_inflate: round-trip on %d strings (levels 6 & 9)"
       !total)
    (!inflate_err = 0)
    (Printf.sprintf "%d failed" !inflate_err);
  let base = sample 10_000 in
  let z = Zlib_deflate.raw base in
  let padded = "prefix" ^ z ^ "suffix" in
  check "Zlib_inflate: slice (?pos, ?len) and exact-length checks"
    (Zlib_inflate.raw ~pos:6 ~len:(String.length z) ~length:(String.length base)
       padded
     = base
    &&
    match Zlib_inflate.raw ~length:(String.length base - 1) z with
    | _ -> false
    | exception Container.Format_error _ -> true)
    "";
  let bad_ok = ref true in
  for _ = 1 to 10_000 do
    let m =
      let b = Bytes.of_string z in
      let n = Bytes.length b in
      for _ = 1 to 1 + int 3 do
        if n > 0 then
          let i = int n in
          Bytes.set b i
            (Char.chr (Char.code (Bytes.get b i) lxor (1 + int 255)))
      done;
      let s = Bytes.to_string b in
      if int 3 = 0 && n > 0 then String.sub s 0 (int n) else s
    in
    match Zlib_inflate.raw ~length:(String.length base) m with
    | _ -> ()
    | exception Container.Format_error _ -> ()
    | exception _ -> bad_ok := false
  done;
  check "Zlib_inflate: 10,000 corrupt streams raise Format_error only" !bad_ok
    ""

(* ---- Patches of strings ---- *)

let apply ~references patch =
  let h = P.header patch in
  let payload =
    Deflate.inflate_raw ~length:h.payload
      (String.sub patch h.pos (String.length patch - h.pos))
  in
  P.apply h ~references ~payload

let edit s =
  let b = Buffer.create (String.length s) and at = ref 0 in
  while !at < String.length s do
    let n = min (1 + int 400) (String.length s - !at) in
    Buffer.add_substring b s !at n;
    at := !at + n;
    match int 3 with
    | 0 -> at := min (String.length s) (!at + int 30)
    | 1 -> Buffer.add_string b (bytes_of (int 30) (fun _ -> int 256))
    | _ -> ()
  done;
  Buffer.contents b

(* Bytes changed, cut off, added, repeated. *)
let mutate s =
  let n = String.length s in
  match int 5 with
  | 0 when n > 0 -> String.sub s 0 (int n)
  | 1 -> s ^ bytes_of (1 + int 8) (fun _ -> int 256)
  | 2 when n > 8 ->
      let at = int (n - 4) in
      String.sub s 0 at ^ String.sub s (at + 1 + int 3) (n - at - 4)
  | _ when n > 0 ->
      let b = Bytes.of_string s in
      for _ = 0 to int 3 do
        (* The start is where the counts are. *)
        let at = if int 2 = 0 then int (min n 100) else int n in
        Bytes.set b at
          (Char.chr
             (match int 3 with
             | 0 -> 255
             | 1 -> Char.code (Bytes.get b at) lxor (1 lsl int 8)
             | _ -> int 256))
      done;
      Bytes.to_string b
  | _ -> s

(* The words allocated by a refusal or a success must stay in proportion. *)
let survives ~what ~limit f =
  let before = Gc.allocated_bytes () in
  let r =
    match f () with
    | r -> Some r
    | exception Container.Format_error _ -> None
    | exception e ->
        check what false (Printexc.to_string e);
        None
  in
  let used = Gc.allocated_bytes () -. before in
  if used > limit then
    check what false (Printf.sprintf "%.0f MB allocated" (used /. 1e6));
  r

let test_patches () =
  let ok = ref true and size = ref 0 and whole = ref 0 in
  for _ = 1 to 300 do
    let references = List.init (1 + int 3) (fun _ -> sample (int 20_000)) in
    let s = edit (String.concat "" references) in
    let patch, used = Chunk_diff.patch ~references s in
    size := !size + String.length patch;
    whole := !whole + String.length s;
    if apply ~references:(List.map (List.nth references) used) patch <> s then
      ok := false
  done;
  check
    (Printf.sprintf "patches of 300 strings (%d kB for %d)" (!size / 1000)
       (!whole / 1000))
    !ok "";
  let same (references, s) =
    let patch, used = Chunk_diff.patch ~references s in
    apply ~references:(List.map (List.nth references) used) patch = s
  in
  check "patches of short and empty strings"
    (List.for_all same
       [
         ([], "");
         ([], "abc");
         ([ "" ], "abcdefghijkl");
         ([ "abc" ], "abc");
         ([ "abcdefgh"; ""; "ijklmnop" ], "ijklmnopabcdefgh");
         ([ "abcdefgh" ], "");
       ])
    "";
  check "Chunk_diff.patch_opt skips unmatched and matches patch"
    (Option.is_none (Chunk_diff.patch_opt ~references:[] "abcdefghijkl")
    && Option.is_none
         (Chunk_diff.patch_opt ~references:[ "0123456789" ] "abcdefghijkl")
    &&
    let refs = [ "abcdefghijkl"; "mnopqrstuvwx" ] in
    let target = "mnopqrstuvwxZZabcdefghijkl" in
    Chunk_diff.patch_opt ~references:refs target
    = Some (Chunk_diff.patch ~references:refs target))
    "";
  let references = [ sample 5000; sample 5000 ] in
  let s = edit (String.concat "" references) in
  let patch, used = Chunk_diff.patch ~references s in
  let references = List.map (List.nth references) used in
  let same = ref 0 in
  for _ = 1 to 20_000 do
    match
      survives ~what:"corrupt patches: Format_error, little memory" ~limit:3e8
        (fun () -> apply ~references (mutate patch))
    with
    | Some r when r = s -> incr same
    | _ -> ()
  done;
  check
    (Printf.sprintf "20,000 corrupt patches (%d gave the same bytes)" !same)
    true "";
  (* The operations themselves, which the checksum of nothing covers. *)
  let h = P.header patch in
  let payload =
    Deflate.inflate_raw ~length:h.payload
      (String.sub patch h.pos (String.length patch - h.pos))
  in
  for _ = 1 to 20_000 do
    let payload = mutate payload in
    ignore
      (survives ~what:"corrupt operations: Format_error, little memory"
         ~limit:3e8 (fun () ->
           P.apply
             { h with payload = String.length payload }
             ~references ~payload)
        : string option)
  done;
  let huge =
    let b = Buffer.create 16 in
    Bp32.put_uleb_int b (1 lsl 40);
    Bp32.put_uleb_int b 10;
    Bp32.put_uleb_int b 10;
    Buffer.add_string b "abcdefghij";
    Buffer.contents b
  in
  check "a patch of 2^40 bytes refused"
    (match P.header huge with
    | _ -> false
    | exception Container.Format_error _ -> true)
    ""

(* ---- The index ---- *)

let index ?max_bytes ~old_identity ~new_identity ~old_runs ~new_runs entries =
  let w = Set.writer ?max_bytes () in
  let parts = Array.map (Set.add w) entries in
  (parts, Set.finish w ~old_identity ~new_identity ~old_runs ~new_runs)

(* [length] bytes of the index at [offset], as a client gets them. *)
let cut s (offset, length) =
  if offset + length > String.length s then
    raise (Container.Format_error "cut short");
  String.sub s offset length

(* All that an index says. *)
let read_all s =
  let t = Set.read s in
  let rec go page k l =
    match page with
    | Some (n, p) when Set.page_of k = n -> (
        match Set.block p k with
        | Some range -> go page (k + 1) (Set.read_block t p k (cut s range) :: l)
        | None -> go page (k + 1) l)
    | _ -> (
        let n = Set.page_of k in
        match Set.page t n with
        | None -> List.concat (List.rev l)
        | Some range -> go (Some (n, Set.read_page t n (cut s range))) k l)
  in
  go None 0 []

(* What [entries] should read as: by Parts.plan_cuts, which cuts the maps. *)
let expected_items ~max_bytes entries =
  let total, cuts =
    let at = ref 0. and spans = ref [] in
    Array.iter
      (function
        | Set.Patched { length; _ } ->
            spans := (!at, length) :: !spans;
            at := !at +. float length
        | _ -> ())
      entries;
    (!at, Parts.plan_cuts ~max_bytes:(float max_bytes) ~total:!at !spans)
  in
  let next = ref 0. in
  let l = ref [] in
  Array.iteri
    (fun i -> function
      | Set.Nothing -> ()
      | Old j -> l := (i, Set.Unchanged j) :: !l
      | Same j -> l := (i, Set.Same_as j) :: !l
      | Patched { length; references } ->
          let part, base = Parts.of_offset cuts !next in
          let offset = Float.to_int (!next -. base) in
          next := !next +. float length;
          l := (i, Set.Patch { part; offset; length; references }) :: !l)
    entries;
  ((total, cuts), List.rev !l)

(* (Empty arrays of floats are not all equal.) *)
let same_files t (total, cuts) =
  Set.patches_length t = total
  && Array.to_list (Set.parts t) = Array.to_list cuts

(* Runs of items unchanged, copied or unknown, among items with a patch. *)
let random_entries ~items ~longest =
  let patched = ref [||] and run = ref (0, fun _ -> Set.Nothing) in
  let length () = int (if int 20 = 0 then 400 else 8) in
  Array.init items (fun i ->
      let left, f = !run in
      if i >= 256 && i < 512 then Set.Nothing
      else if left > 0 then begin
        run := (left - 1, f);
        f i
      end
      else
        match int 8 with
        | 0 ->
            (run := (length (), fun _ -> Set.Nothing));
            Nothing
        | 1 | 2 ->
            let first = max 0 (i - 50 + (int 100_000 / (1 + int 2000))) in
            (run := (length (), fun j -> Set.Old (first + j - i)));
            Old first
        | 3 when !patched <> [||] ->
            let first = !patched.(int (Array.length !patched)) in
            (run := (int (min 30 (i - first)), fun j -> Set.Same (first + j - i)));
            Same first
        | _ ->
            if Array.length !patched < 500 then
              patched := Array.append !patched [| i |];
            let count = 1 + int 8 in
            Patched
              {
                length = 1 + int longest;
                references = List.init count (fun _ -> int 100_000);
              })

let test_index () =
  let id c = String.make 16 c in
  let items = 1300 in
  let entries = random_entries ~items ~longest:5000 in
  let make ?max_bytes entries =
    index ?max_bytes ~old_identity:(id 'a') ~new_identity:(id 'b')
      ~old_runs:[ (U.Geometry, 90_000); (Labels, 10_000) ]
      ~new_runs:
        [
          (U.Geometry, 1000); (Labels, 290); (Raw, Array.length entries - 1290);
        ]
      entries
  in
  let max_bytes = 100_000 in
  let _, s = make ~max_bytes entries in
  let files, expected = expected_items ~max_bytes entries in
  let t = Set.read s in
  let page = Set.read_page t 0 (cut s (Option.get (Set.page t 0))) in
  check
    (Printf.sprintf "index: round trip, %d parts"
       (1 + Array.length (snd files)))
    (read_all s = expected
    && same_files t files
    && Array.length (snd files) > 0
    && Set.old_identity t = id 'a'
    && Set.new_identity t = id 'b'
    && Set.length t = String.length s
    && Set.block page 1 = None
    && Set.block page 6 = None
    && Set.page t 1 = None
    && List.map (Set.kind t) [ -1; 0; 999; 1000; 1289; 1290; 1299; 1300 ]
       = [
           None;
           Some U.Geometry;
           Some Geometry;
           Some Labels;
           Some Labels;
           Some Raw;
           Some Raw;
           None;
         ]
    && Set.old_kind t 95_000 = Some Labels)
    "";
  (* One part, no patch at all, patches as long as a part, more than 2^30 bytes. *)
  let same ?(max_bytes = Set.max_part) entries =
    let parts, s = make ~max_bytes entries in
    let files, expected = expected_items ~max_bytes entries in
    let t = Set.read s in
    let within (p : Set.patch) = p.offset + p.length <= max_bytes in
    read_all s = expected
    && same_files t files
    && Set.length t = String.length s
    && List.for_all
         (function
           | i, Set.Patch p -> parts.(i) = p.part && within p | _ -> true)
         expected
  in
  let ok =
    ref
      (same entries
      && same (Array.make items Set.Nothing)
      && same (Array.init items (fun i -> Set.Old i))
      (* Several pages of the directory, one empty. *)
      && same
           (Array.append
              (random_entries ~items:(256 * 256) ~longest:300)
              (Array.append
                 (Array.make (256 * 256) Set.Nothing)
                 (random_entries ~items:5000 ~longest:300))))
  in
  for _ = 1 to 200 do
    let longest = 1 + int 5000 in
    let entries = random_entries ~items ~longest in
    ok :=
      !ok
      && same ~max_bytes:(longest + int 100_000) entries
      && same ~max_bytes:longest entries
  done;
  check "index: 400 others, cut as Parts.plan_cuts does" !ok "";
  check "index: 200 GB of patches, in parts"
    (same (random_entries ~items ~longest:(480 * 1024 * 1024)))
    "";
  (let _, s = make (Array.init 1_000_000 (fun i -> Set.Old (i + 7))) in
   check
     (Printf.sprintf "index: a million items unchanged, %d bytes"
        (String.length s))
     (String.length s < 60_000)
     "");
  let refused f =
    match f () with _ -> false | exception Invalid_argument _ -> true
  in
  let one ?(references = [ 0 ]) length =
    [| Set.Patched { length; references } |]
  in
  let make ~max_bytes entries =
    index ~max_bytes ~old_identity:(id 'a') ~new_identity:(id 'b') ~old_runs:[]
      ~new_runs:[ (U.Raw, 1) ]
      entries
  in
  check "index: a patch longer than a part, bad references refused"
    ((not (refused (fun () -> make ~max_bytes:10 (one 10))))
    && List.for_all
         (fun (max_bytes, entries) ->
           refused (fun () -> make ~max_bytes entries))
         [
           (10, one 11);
           (10, one 0);
           (0, one 1);
           (1 lsl 30, one 1);
           (10, [| Same 0 |]);
           (10, [| Old (-1) |]);
           (10, one 1 ~references:[]);
           (10, one 1 ~references:(List.init 9 Fun.id));
         ])
    "";
  (* The head alone, as the first request may give. *)
  let head = Set.fixed + Set.head_length s in
  check "index: its head alone is read"
    (Set.length (Set.read (String.sub s 0 head)) = String.length s)
    "";
  let wrong = ref 0 in
  for _ = 1 to 20_000 do
    let m = mutate s in
    match
      survives ~what:"corrupt indexes: Format_error, little memory" ~limit:1e8
        (fun () -> read_all m)
    with
    | Some l when l <> expected -> incr wrong
    | _ -> ()
  done;
  check "20,000 corrupt indexes: refused, or read as they were" (!wrong = 0)
    (Printf.sprintf "%d read otherwise" !wrong);
  (* Heads, pages and blocks with the right checksums but wrong contents: whatever they say,
     no patch across two parts. *)
  let int32 n =
    let b = Bytes.create 4 in
    Bytes.set_int32_le b 0 (Int32.of_int n);
    Bytes.to_string b
  in
  let put_head s head =
    String.sub s 0 12
    ^ int32 (String.length head)
    ^ String.sub s 16 32
    ^ Digest.string (String.sub s 16 32 ^ head)
    ^ head
  in
  let the_head = String.sub s Set.fixed (head - Set.fixed) in
  let blocks = String.sub s head (String.length s - head) in
  let crossing = ref 0 and read = ref 0 in
  let sound t l =
    incr read;
    List.iter
      (function
        | _, Set.Patch p ->
            let cuts = Set.parts t and total = Set.patches_length t in
            let base = if p.part = 0 then 0. else cuts.(p.part - 1) in
            if
              p.offset < 0
              || base +. float (p.offset + p.length)
                 > Parts.part_end cuts ~total p.part
            then incr crossing
        | i, Same_as j -> if j < 0 || j >= i then incr crossing
        | _, Unchanged j -> if j < 0 then incr crossing)
      l
  in
  for _ = 1 to 20_000 do
    let head =
      if int 2 = 0 then mutate the_head
      else
        (* The parts, at its start: their number, and three or four bytes each. *)
        let b = Bytes.of_string the_head in
        let at = int 12 in
        Bytes.set_uint8 b at (Bytes.get_uint8 b at lxor (1 lsl int 7));
        Bytes.to_string b
    in
    match
      survives ~what:"wrong heads: Format_error, little memory" ~limit:1e8
        (fun () ->
          let s = put_head s head ^ blocks in
          (Set.read s, read_all s))
    with
    | None -> ()
    | Some (t, l) -> sound t l
  done;
  (* Parts of as many bytes in all, cut elsewhere: at the end of a patch, or refused. *)
  let total, cuts = files in
  let rest =
    let pos = ref 0 in
    for _ = 0 to Array.length cuts + 1 do
      ignore (Bp32.get_uleb_int the_head ~pos : int)
    done;
    String.sub the_head !pos (String.length the_head - !pos)
  in
  let ends =
    let at = ref 0. in
    Array.to_list entries
    |> List.filter_map (function
      | Set.Patched { length; _ } ->
          at := !at +. float length;
          Some !at
      | _ -> None)
    |> Array.of_list
  in
  let wrong = ref 0 and whole = ref 0 in
  for _ = 1 to 5_000 do
    let cuts =
      List.init
        (1 + int 5)
        (fun _ ->
          if int 4 > 0 then ends.(int (Array.length ends - 1))
          else float (1 + int (Float.to_int total - 1)))
      |> List.sort_uniq compare
    in
    let b = Buffer.create 100 in
    Bp32.put_uleb_int b (1 + List.length cuts);
    ignore
      (List.fold_left
         (fun before cut ->
           Bp32.put_uleb_int b (Float.to_int (cut -. before));
           cut)
         0. (cuts @ [ total ])
        : float);
    let s = put_head s (Buffer.contents b ^ rest) ^ blocks in
    let fair = List.for_all (fun c -> Array.mem c ends) cuts in
    if fair then incr whole;
    match read_all s with
    | l ->
        let places l =
          List.filter_map
            (function
              | _, (Set.Same_as _ | Unchanged _) -> None
              | _, Patch p ->
                  let base =
                    if p.part = 0 then 0. else List.nth cuts (p.part - 1)
                  in
                  Some (base +. float (p.offset + p.length)))
            l
        in
        if (not fair) || places l <> Array.to_list ends then incr wrong
    | exception Container.Format_error _ -> if fair then incr wrong
  done;
  check
    (Printf.sprintf
       "index: 5000 other cuts, the %d within a patch refused, the others read"
       (5000 - !whole))
    (!wrong = 0 && !whole > 1000 && !whole < 4500)
    (Printf.sprintf "%d wrong" !wrong);
  let raw_head l =
    let b = Buffer.create 100 in
    List.iter (Bp32.put_uleb_int b) l;
    put_head s (Buffer.contents b)
  in
  let reads l =
    match Set.read (raw_head l) with
    | _ -> true
    | exception Container.Format_error _ -> false
  in
  check "index: wrong parts refused"
    (reads [ 1; 0; 0; 0 ]
    && not
         (List.exists reads
            [
              [ 0; 0; 0 ];
              [ 2; 0; 0; 0; 0 ];
              [ 1; 1; 0; 0 ];
              [ 1; 0; 0; 0; 0 ];
              [ 1 lsl 40; 0; 0; 0 ];
              [ 1; 1 lsl 30; 0; 0 ];
              [ 1; max_int; 0; 0 ];
            ]))
    "";
  let refused s =
    match read_all s with
    | _ -> false
    | exception Container.Format_error _ -> true
  in
  check "index: version 3 refused"
    (refused
       (String.sub s 0 8 ^ int32 3 ^ String.sub s 12 (String.length s - 12)))
    "";
  (* An index of one block, so made again around another block or page. *)
  let entries = Array.sub entries 0 200 in
  let _, s =
    index ~max_bytes ~old_identity:(id 'a') ~new_identity:(id 'b') ~old_runs:[]
      ~new_runs:[ (U.Raw, 200) ]
      entries
  in
  let t = Set.read s in
  let ((page_at, page_length) as page) = Option.get (Set.page t 0) in
  let the_block =
    cut s (Option.get (Set.block (Set.read_page t 0 (cut s page)) 0))
  in
  let the_page = cut s page in
  let sum s = String.sub (Digest.string s) 0 4 in
  let ulebs l =
    let b = Buffer.create 16 in
    List.iter (Bp32.put_uleb_int b) l;
    Buffer.contents b
  in
  let numbers s n =
    let pos = ref 0 in
    let l = List.init n (fun _ -> Bp32.get_uleb_int s ~pos) in
    (l, !pos)
  in
  (* An item with a patch of 5 bytes, whose entry says this. *)
  let one_item entry =
    let block = ulebs entry in
    let page = ulebs [ String.length block; 5 ] ^ sum block in
    let head =
      ulebs [ 1; 5; 1; U.code Raw; 1; 0 ]
      ^ ulebs [ String.length page; String.length block; 5 ]
      ^ sum page
    in
    put_head s head ^ page ^ block
  in
  let entry n references =
    ((4 * n) + 3) :: 5 :: List.init references (fun _ -> 0)
  in
  check "index: an item with more than 8 references refused"
    (read_all (one_item (entry 7 8))
     = [
         ( 0,
           Set.Patch
             {
               part = 0;
               offset = 0;
               length = 5;
               references = List.init 8 Fun.id;
             } );
       ]
    && List.for_all
         (fun (n, references) -> refused (one_item (entry n references)))
         [ (8, 9); (8, 1); (8, 3); (9, 10); (100, 101) ])
    "";
  let page_numbers, _ = numbers the_page 2 in
  let before_pages =
    (* All of the head but the three numbers of the page and its checksum. *)
    let tail =
      ulebs (page_length :: String.length the_block :: List.tl page_numbers)
    in
    String.sub s Set.fixed (page_at - Set.fixed - 4 - String.length tail)
  in
  let around ~page ~block =
    let head =
      before_pages
      ^ ulebs (String.length page :: String.length block :: List.tl page_numbers)
      ^ sum page
    in
    put_head s head ^ page ^ block
  in
  let page_of block =
    ulebs (String.length block :: List.tl page_numbers) ^ sum block
  in
  check "index: made again as it was"
    (around ~page:(page_of the_block) ~block:the_block = s)
    "";
  let before = !read in
  for i = 1 to 40_000 do
    let page, block =
      if i mod 4 = 0 then (mutate the_page, the_block)
      else
        let block = mutate the_block in
        (page_of block, block)
    in
    match
      survives ~what:"wrong blocks: Format_error, little memory" ~limit:1e8
        (fun () ->
          let s = around ~page ~block in
          (Set.read s, read_all s))
    with
    | None -> ()
    | Some (t, l) -> sound t l
  done;
  check
    (Printf.sprintf "20,000 wrong heads, %d read, 40,000 wrong blocks, %d read"
       before (!read - before))
    (!crossing = 0)
    (Printf.sprintf "%d patches across parts" !crossing)

(* ---- The search of references ---- *)

(* The comparison with every box, as the tool first had it: the [n] items with the least
   [cost], those of a same cost in the order of [items]. *)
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

let brute_force boxes items n (box : Box_index.box) =
  let empty (b : Box_index.box) = b.x0 > b.x1 in
  let distance (a : Box_index.box) (b : Box_index.box) =
    if empty a || empty b then if empty a && empty b then 0 else max_int
    else
      abs (a.x0 - b.x0)
      + abs (a.y0 - b.y0)
      + abs (a.x1 - b.x1)
      + abs (a.y1 - b.y1)
  in
  least n (fun i -> distance boxes.(i) box) items

let test_box_index () =
  let wrong = ref 0 and total = ref 0 and ties = ref 0 in
  for round = 1 to 600 do
    let count =
      match round mod 6 with 0 -> int 4 | 1 -> 14 + int 6 | _ -> int 1500
    in
    (* Few places: many ties, and boxes that are the same. *)
    let range = [| 1; 3; 30; 3000; 1_000_000; 0x1fff_ffff |].(int 6) in
    let size = [| 1; 5; 1 + (range / 50); range |].(int 4) in
    let empties = [| 0; 0; 50; 2; 1 |].(int 5) in
    let clusters =
      Array.init (1 + int 10) (fun _ -> (int range - (range / 2), int range))
    in
    let box () : Box_index.box =
      if empties > 0 && int empties = 0 then
        if int 2 = 0 then Box_index.nothing
        else { x0 = 5; y0 = 0; x1 = 4; y1 = 9 }
      else
        let x, y = clusters.(int (Array.length clusters)) in
        let x0 = x + int (1 + (range / (1 + int 20)))
        and y0 = y - int (1 + (range / (1 + int 20))) in
        { x0; y0; x1 = x0 + int size; y1 = y0 + int size }
    in
    let boxes = Array.init count (fun _ -> box ()) in
    let items =
      List.init count Fun.id
      |> List.filter (fun _ -> round mod 3 > 0 || int 3 > 0)
      |> Array.of_list
    in
    let t = Box_index.create boxes items in
    for _ = 1 to 60 do
      let q = if count > 0 && int 2 = 0 then boxes.(int count) else box () in
      let n = [| 1; 8; 32; 1 + int 50 |].(int 4) in
      let expected = brute_force boxes items n q in
      incr total;
      if Box_index.nearest t n q <> expected then incr wrong;
      let d = List.map (fun i -> Box_index.distance boxes.(i) q) expected in
      if List.length (List.sort_uniq compare d) < List.length d then incr ties
    done
  done;
  check
    (Printf.sprintf
       "%d searches of the nearest boxes, %d with ties, as by comparing all"
       !total !ties)
    (!wrong = 0 && !ties > 10_000)
    (Printf.sprintf "%d differ" !wrong);
  let ok = ref true in
  for _ = 1 to 300 do
    let n = int 400 in
    let hashes = Array.init n (fun _ -> digest (string_of_int (int 300))) in
    let find = Patch_build.For_testing.first_with n (Array.get hashes) in
    for k = 0 to 320 do
      let h = digest (string_of_int k) in
      if find h <> Array.find_index (String.equal h) hashes then ok := false
    done
  done;
  check "the first item with a hash" !ok ""

(* ---- Maps ---- *)

type map = { m : M.t; data : string; index : string; identity : string }

let read_map file =
  let s = read_file file in
  let m = M.read (Container.source_of_string s) in
  let beside f = read_file (Filename.concat (Filename.dirname file) f) in
  let index = if m.paging.index = "" then "" else beside m.paging.index in
  if index <> "" then
    M.load_index ~digest:Map_digest.digest m (Container.source_of_string index);
  { m; data = beside m.data; index; identity = digest s }

let prefix map i =
  let c = map.m.chunks.(i) in
  String.sub map.data (Float.to_int c.offset) c.prefix

let kind map i = if M.is_label_chunk map.m i then U.Labels else U.Geometry

let unpack kind s =
  U.unpack kind
    (match U.deflated kind s with
    | None -> s
    | Some (length, pos) ->
        Deflate.inflate_raw ~length (String.sub s pos (String.length s - pos)))

let check_chunks name map =
  let bad = ref 0 and tails = ref 0 and chunks = Array.length map.m.chunks in
  let bytes = ref 0 and unpacked = ref 0 in
  Array.iteri
    (fun i (c : M.chunk) ->
      let one kind s hash =
        let u = unpack kind s in
        bytes := !bytes + String.length s;
        unpacked := !unpacked + String.length u;
        let back = U.repack kind u in
        if back <> s || digest back <> hash then incr bad
      in
      one (kind map i) (prefix map i) c.hash;
      if c.length > c.prefix then begin
        incr tails;
        one U.Tail
          (String.sub map.data
             (Float.to_int c.offset + c.prefix)
             (c.length - c.prefix))
          c.tail_hash
      end)
    map.m.chunks;
  check
    (Printf.sprintf
       "%s: %d chunks and %d tails packed again to their bytes (%d kB, \
        unpacked %d kB)"
       name chunks !tails (!bytes / 1000) (!unpacked / 1000))
    (!bad = 0 && chunks > 0 && !tails > 0)
    (Printf.sprintf "%d differ" !bad);
  (* Corrupt unpacked chunks. *)
  let gave = ref 0 and n = 3000 in
  for k = 1 to n do
    let i = int chunks in
    let c = map.m.chunks.(i) in
    let kind, s =
      if k mod 4 = 0 && c.length > c.prefix then
        ( U.Tail,
          String.sub map.data
            (Float.to_int c.offset + c.prefix)
            (c.length - c.prefix) )
      else (kind map i, prefix map i)
    in
    let u = mutate (unpack kind s) in
    match
      survives ~what:(name ^ ": corrupt unpacked chunks: Format_error")
        ~limit:3e8 (fun () -> U.repack kind u)
    with
    | Some _ -> incr gave
    | None -> ()
  done;
  check
    (Printf.sprintf "%s: %d corrupt unpacked chunks (%d packed to other bytes)"
       name n !gave)
    true "";
  (* Corrupt stored chunks, which are the references. *)
  for _ = 1 to n do
    let i = int chunks in
    let s = mutate (prefix map i) in
    ignore
      (survives ~what:(name ^ ": corrupt references: Format_error") ~limit:3e8
         (fun () -> unpack (kind map i) s)
        : string option)
  done;
  check (Printf.sprintf "%s: %d corrupt references" name n) true ""

(* ---- Routing chunks ---- *)

(* The four kinds, and those with arcs moved by turn restrictions, as
   routing-rs/cch/src/cells.rs writes them: of [n] vertices, the first
   ones below the others, arcs to 0-3 vertices drawn at random and those that the
   hierarchy implies. *)
let synthetic_chunks n =
  let packed name a = (name, Container.Bytes (Bp32.encode a)) in
  let head l =
    ( "head",
      Container.U32
        (Bigarray.Array1.of_array Bigarray.int32 Bigarray.c_layout
           (Array.of_list (List.map Int32.of_int l))) )
  in
  let write ?(version = Route_pack.plain_version) magic sections =
    Bytes.to_string (Container.to_bytes ~magic ~version sections)
  in
  let ints k f = Array.init k (fun _ -> f ()) in
  let some () = if int 4 = 0 then int 300_000 else int 200 in
  let geometry =
    let counts = ints n (fun () -> 1 + int 5) in
    let ids = Buffer.create n and id = ref 0 in
    for _ = 1 to n do
      let next = if int 5 = 0 then int 1_000_000 else !id + 1 in
      Bp32.put_uleb_int ids (Bp32.zigzag32 (next - !id));
      id := next
    done;
    let points = Array.fold_left ( + ) 0 counts in
    write "OSMRGEOM"
      [
        head [ 3; n; points; 7; -50_000; 20; 1_000_000; 2_000_000 ];
        ("e_mask", Bytes (bytes_of ((n + 7) / 8) (fun _ -> int 256)));
        packed "e_len" (ints n some);
        ("e_id", Bytes (Buffer.contents ids));
        packed "shape_counts" counts;
        packed "pt_anchors" (ints (2 * n) some);
        packed "pt_deltas" (ints (2 * (points - n)) (fun () -> int 300));
      ]
  in
  let part ?(moved = false) ~drop ~cell () =
    let moved = moved && n > 0 in
    let up = Array.make n [] in
    for x = 0 to n - 1 do
      let own =
        List.init (int 4) (fun _ -> x + 1 + int (min 40 (n + 20 - x)))
      in
      up.(x) <- List.sort_uniq compare (own @ up.(x));
      match up.(x) with
      | first :: rest when first < n -> up.(first) <- rest @ up.(first)
      | _ -> ()
    done;
    (* An arc that the hierarchy implies left out. *)
    (if drop then
       match
         List.find_opt
           (fun x ->
             match up.(x) with
             | f :: _ :: _ -> f < n - 1 && List.length up.(f) > 1
             | _ -> false)
           (List.init n Fun.id)
       with
       | Some x ->
           let f = List.hd up.(x) and lost = List.nth up.(x) 1 in
           up.(f) <- List.filter (( <> ) lost) up.(f)
       | None -> ());
    let degree = Array.map List.length up in
    let gaps =
      List.concat
        (List.mapi
           (fun x heads ->
             List.rev
               (snd
                  (List.fold_left
                     (fun (before, l) v -> (v, (v - before - 1) :: l))
                     (x, []) heads)))
           (Array.to_list up))
    in
    let arcs = List.length gaps in
    (* 0-1-2-4 StreamVByte of values below 256. *)
    let svb =
      let control = Bytes.make ((arcs + 3) / 4) '\000'
      and b = Buffer.create arcs in
      List.iteri
        (fun i v ->
          if v > 0 then begin
            Bytes.set_uint8 control (i / 4)
              (Bytes.get_uint8 control (i / 4) lor (1 lsl (2 * (i land 3))));
            Buffer.add_uint8 b v
          end)
        gaps;
      Bytes.to_string control ^ Buffer.contents b
    in
    let ne = 2 * n in
    let e_arc =
      ints ne (fun () -> if int 9 = 0 || arcs = 0 then 0 else 1 + int arcs)
    in
    let loops =
      Array.fold_left (fun k a -> if a = 0 then k + 1 else k) 0 e_arc
    in
    let listed = if cell then 12 else n in
    let h = if cell then [ 1; 2; 3; n; listed; ne ] else [ 1; 2; n; ne ] in
    let counted name per a =
      let n = Bytes.create 4 in
      Bytes.set_int32_le n 0 (Int32.of_int (Array.length a / per));
      (name, Container.Bytes (Bytes.to_string n ^ Bp32.encode a))
    in
    let moved_arcs =
      if not moved then []
      else
        let dirs = 1 + int (2 * n) in
        let count = ints dirs (fun () -> int 3) in
        let ends = Array.fold_left (fun k c -> k + c + 1) 0 count in
        [
          counted "m_dir" 1 (ints dirs (fun () -> int 9));
          packed "m_count" count;
          counted "m_ends" 2 (ints (2 * ends) (fun () -> int 12));
        ]
    in
    write
      ~version:Route_pack.(if moved then v9_version else plain_version)
      (if cell then "OSMRCELL" else "OSMRSEPP")
      (head h
       :: packed (if cell then "boundary" else "rank") (ints listed some)
       :: packed "up_degree" degree :: ("up_head", Bytes svb)
       :: packed "e_arc" e_arc
       :: packed "e_loop" (ints loops (fun () -> int n))
       :: packed "e_flags" (ints ne (fun () -> int 4))
       :: List.map
            (fun name -> packed ("e_w:" ^ name) (ints (2 * ne) some))
            [ "car"; "foot" ]
      @ moved_arcs)
  in
  let metric =
    let up = ints n some in
    let how () = if int 5 = 0 then 0 else some () in
    let how_up = ints n how in
    write "OSMRSEPM"
      [
        head [ 1; 0; n ];
        packed "w_up" up;
        packed "w_down"
          (Array.map (fun w -> if int 9 = 0 then some () else w) up);
        packed "how_up" how_up;
        packed "how_down"
          (Array.map (fun v -> if int 3 = 0 then how () else v) how_up);
      ]
  in
  let metric_v10 =
    let up = ints n some in
    let how () = if int 5 = 0 then 0 else some () in
    let how_up = ints n how in
    let len_up = ints n some in
    let time_up = ints n some in
    let sparse_down a =
      let arcs = ref [] and vals = ref [] in
      Array.iteri
        (fun i v ->
          if int 5 = 0 then begin
            arcs := i :: !arcs;
            vals := (v + 1 + int 50) :: !vals
          end)
        a;
      let arcs = Array.of_list (List.rev !arcs) in
      let vals = Array.of_list (List.rev !vals) in
      let gaps =
        Array.mapi (fun i x -> if i = 0 then x else x - arcs.(i - 1) - 1) arcs
      in
      let ab = Bp32.encode gaps and vb = Bp32.encode vals in
      let hdr = Bytes.create 8 in
      Bytes.set_int32_le hdr 0 (Int32.of_int (Array.length arcs));
      Bytes.set_int32_le hdr 4 (Int32.of_int (String.length ab));
      Bytes.to_string hdr ^ ab ^ vb
    in
    let n_sets = min 12 (max 0 (n / 3)) in
    let need_set = ints n (fun () -> if n_sets = 0 then 0 else int (n_sets + 1)) in
    let need_deg = ints n_sets (fun () -> 1 + int 4) in
    let n_need = Array.fold_left ( + ) 0 need_deg in
    let need_items = ints n_need (fun () -> int 100) in
    let n_tref = min n (1 + int (max 1 (n / 3))) in
    let tref_arc = ints n_tref (fun () -> int 3) in
    let tref_cell = ints n_tref (fun () -> int 50) in
    let tref_root = ints n_tref (fun () -> int 500) in
    let u32_arr name l =
      ( name,
        Container.U32
          (Bigarray.Array1.of_array Bigarray.int32 Bigarray.c_layout
             (Array.of_list (List.map Int32.of_int l))) )
    in
    let ext =
      [
        packed "len_up" len_up;
        ("len_down", Container.Bytes (sparse_down len_up));
        packed "time_up" time_up;
        ("time_down", Container.Bytes (sparse_down time_up));
      ]
      @
      if n_sets > 0 || n_tref > 0 then
        [ u32_arr "ext_head" [ n_sets; n_need; n_tref ] ]
        @ (if n_sets > 0 then
             [
               packed "need_set" need_set;
               packed "need_deg" need_deg;
               packed "need_items" need_items;
             ]
           else [])
        @
        if n_tref > 0 then
          [
            packed "tref_arc" tref_arc;
            packed "tref_cell" tref_cell;
            packed "tref_root" tref_root;
          ]
        else []
      else []
    in
    write ~version:Route_pack.cells_version "OSMRSEPM"
      ([
         head [ 1; 0; n ];
         packed "w_up" up;
         packed "w_down"
           (Array.map (fun w -> if int 9 = 0 then some () else w) up);
         packed "how_up" how_up;
         packed "how_down"
           (Array.map (fun v -> if int 3 = 0 then how () else v) how_up);
       ]
      @ ext)
  in
  let transit ~with_time =
    let nl = n and nn = max 0 (n / 2) in
    write ~version:Route_pack.cells_version "OSMRTRAN"
      ([
         head [ 4; (if with_time then 1 else 0); nl; nn ];
         packed "leaf_edge" (ints nl (fun () -> int 1000));
         packed "leaf_w" (ints nl some);
         packed "leaf_head" (ints nl (fun () -> int 4000));
         packed "node_left" (ints nn (fun () -> int (max 1 (nl + nn))));
         packed "node_right" (ints nn (fun () -> int (max 1 (nl + nn))));
       ]
      @ if with_time then [ packed "leaf_time" (ints nl some) ] else [])
  in
  ( [
      geometry;
      part ~drop:false ~cell:false ();
      metric;
      metric_v10;
      transit ~with_time:false;
      transit ~with_time:true;
      part ~drop:false ~cell:true ();
      part ~moved:true ~drop:false ~cell:false ();
      part ~moved:true ~drop:false ~cell:true ();
    ],
    part ~drop:true ~cell:true () )

let corrupt_routing name chunks =
  let n = Array.length chunks and gave = ref 0 in
  for _ = 1 to 6000 do
    let s = chunks.(int n) in
    (match
       survives ~what:(name ^ ": corrupt unpacked chunks: Format_error")
         ~limit:5e8 (fun () ->
           U.repack U.Routing (mutate (U.unpack U.Routing s)))
     with
    | Some _ -> incr gave
    | None -> ());
    ignore
      (survives ~what:(name ^ ": corrupt references: Format_error") ~limit:5e8
         (fun () -> U.unpack U.Routing (mutate s))
        : string option)
  done;
  check
    (Printf.sprintf
       "%s: 6000 corrupt unpacked chunks (%d packed to other bytes), 6000 \
        corrupt references"
       name !gave)
    true ""

let test_routing () =
  let bad = ref 0 and refused = ref 0 and total = ref 0 in
  let sizes = List.init 60 Fun.id @ [ 500; 1500; 3000 ] in
  let all =
    List.concat_map
      (fun n ->
        let chunks, broken = synthetic_chunks n in
        List.iter
          (fun s ->
            incr total;
            match U.repack U.Routing (U.unpack U.Routing s) with
            | back -> if back <> s then incr bad
            | exception Container.Format_error e ->
                if !bad = 0 then Printf.printf "     %s\n" e;
                incr bad)
          chunks;
        (match U.unpack U.Routing broken with
        | _ -> ()
        | exception Container.Format_error _ -> incr refused);
        chunks)
      sizes
  in
  check
    (Printf.sprintf "%d synthetic routing chunks packed again to their bytes"
       !total)
    (!bad = 0)
    (Printf.sprintf "%d differ" !bad);
  check
    (Printf.sprintf "%d chunks without an arc of the hierarchy refused" !refused)
    (!refused > 40) "";
  corrupt_routing "synthetic routing" (Array.of_list all)

(* ---- Updates ---- *)

(* A build, read from its files by other means than the tool's. *)
type build = {
  id : string;
  named : string;  (** The data file, as Patch_set names the patches. *)
  chain : string;  (** The name of its Patch_chain. *)
  items : int;
  item : int -> U.kind * string;
  hash_of : int -> string;
}

let build_of_map map =
  let chunks = Array.length map.m.chunks and pages = map.m.paging.pages in
  {
    id = map.identity;
    named = map.m.data;
    chain = Chain.name ~data:map.m.data ~identity:map.identity;
    items = chunks + Array.length pages;
    item =
      (fun i ->
        if i < chunks then (kind map i, prefix map i)
        else
          let p = pages.(i - chunks) in
          (U.Raw, String.sub map.index (Float.to_int p.offset) p.length));
    hash_of =
      (fun i ->
        if i < chunks then map.m.chunks.(i).hash else pages.(i - chunks).hash);
  }

let build_of_pack file =
  let s = read_file file in
  let m = Route_pack.read_cells_manifest (Container.source_of_string s) in
  let index_file, data_file = Route_pack.cells_files m ~manifest:file in
  let index = if Array.length m.c_pages = 0 then "" else read_file index_file in
  let page p =
    let p = m.c_pages.(p) in
    String.sub index (Float.to_int p.pg_offset) p.pg_length
  in
  Array.iteri
    (fun p _ ->
      ignore
        (Route_pack.load_cells_page m p (Container.source_of_string (page p))
          : int list))
    m.c_pages;
  (* The parts one after the other, as the offsets count. *)
  let data =
    String.concat ""
      (List.init
         (1 + Array.length m.c_chunk_parts)
         (fun k -> read_file (Parts.part_url data_file k)))
  in
  let chunks = Route_pack.chunk_count m in
  let meta i = Option.get (Route_pack.chunk_meta m i) in
  {
    id = digest s;
    named = Set.undated ~data:(Filename.basename data_file) ~identity:(digest s);
    chain = Chain.name ~data:(Filename.basename data_file) ~identity:(digest s);
    items = chunks + Array.length m.c_pages;
    item =
      (fun i ->
        if i < chunks then
          let c = meta i in
          (U.Routing, String.sub data (Float.to_int c.ck_offset) c.ck_length)
        else (U.Raw, page (i - chunks)));
    hash_of =
      (fun i ->
        if i < chunks then (meta i).ck_hash else m.c_pages.(i - chunks).pg_hash);
  }

(* What a client that holds all of [old] makes, from the index and the parts it can fetch:
   the patches used, and the items made with the right bytes. *)
let client ~old ~map index part =
  let t = Set.read index in
  let patches = ref [] and made = Hashtbl.create 1000 in
  let apply_to i (p : Set.patch) =
    let kind = Option.get (Set.kind t i) in
    let references =
      List.map
        (fun j ->
          let k, s = old.item j in
          if Set.old_kind t j <> Some k then failwith "a reference's kind";
          unpack k s)
        p.references
    in
    match part p.part with
    | Some s when p.offset + p.length <= String.length s -> (
        let patch = String.sub s p.offset p.length in
        patches := (i, kind, references, patch, p) :: !patches;
        match U.repack kind (apply ~references patch) with
        | s when digest s = map.hash_of i -> Hashtbl.replace made i ()
        | _ | (exception Container.Format_error _) -> ())
    | _ -> ()
  in
  let said = read_all index in
  List.iter
    (function
      | i, Set.Patch p -> apply_to i p
      | i, Unchanged j ->
          if old.hash_of j <> map.hash_of i then failwith "not unchanged"
      | _ -> ())
    said;
  List.iter
    (function
      | i, Set.Same_as j
        when Hashtbl.mem made j && map.hash_of i = map.hash_of j ->
          Hashtbl.replace made i ()
      | _ -> ())
    said;
  (List.rev !patches, made, said)

(* The items to make: the changed ones. *)
let expected_made said =
  List.length
    (List.filter (function _, Set.Unchanged _ -> false | _ -> true) said)

(* The files of patches. *)
let parts_of (r : Patch_build.result) =
  Array.init r.parts (fun p -> read_file (Parts.part_url r.patches_file p))

let no_more_parts (r : Patch_build.result) =
  not (Sys.file_exists (Parts.part_url r.patches_file r.parts))

(* The same patches in parts: the files, then a part lost, cut short or damaged. *)
let check_parts name ~old ~map ~write ~patches ~used ~made =
  let total = String.length patches in
  let run max_bytes =
    let r : Patch_build.result = write (Some max_bytes) in
    Config.set_domains 4;
    let before = (read_file r.index_file, parts_of r) in
    let r4 : Patch_build.result = write (Some max_bytes) in
    Config.set_domains 1;
    let index = read_file r.index_file and parts = parts_of r in
    check
      (Printf.sprintf "%s: %d parts of at most %d bytes" name r.parts max_bytes)
      (r4 = r
      && before = (index, parts)
      && Array.for_all (fun s -> String.length s <= max_bytes) parts
      && no_more_parts r)
      "";
    (r, index, parts)
  in
  let lengths_of l =
    List.map (fun (_, _, _, patch, _) -> String.length patch) l
  in
  let longest = List.fold_left max 0 (lengths_of used) in
  let r, index, parts = run (max longest (total / 4)) in
  let _, all, said = client ~old ~map index (fun p -> Some parts.(p)) in
  check
    (name ^ ": the patches of the parts are those of one file")
    (r.parts > 1
    && String.concat "" (Array.to_list parts) = patches
    && Hashtbl.length all = Hashtbl.length made
    && Hashtbl.fold (fun i () ok -> ok && Hashtbl.mem made i) all true)
    (Printf.sprintf "%d made, not %d" (Hashtbl.length all) (Hashtbl.length made));
  (* The part of the patch of each item. *)
  let part_of = Hashtbl.create 1000 in
  List.iter
    (function i, Set.Patch p -> Hashtbl.replace part_of i p.part | _ -> ())
    said;
  List.iter
    (function
      | i, Set.Same_as j -> Hashtbl.replace part_of i (Hashtbl.find part_of j)
      | _ -> ())
    said;
  let lost = 1 in
  let half s = String.sub s 0 (String.length s / 2) in
  let flipped s =
    String.mapi
      (fun i c -> if i mod 50 = 7 then Char.chr (Char.code c lxor 0x55) else c)
      s
  in
  List.iter
    (fun (what, bad, some) ->
      let _, got, _ =
        client ~old ~map index (fun p ->
            if p = lost then bad parts.(p) else Some parts.(p))
      in
      let others = ref true and of_lost = ref 0 and kept = ref 0 in
      Hashtbl.iter
        (fun i p ->
          let ok = Hashtbl.mem got i in
          if p <> lost then others := !others && ok
          else begin
            incr of_lost;
            if ok then incr kept
          end)
        part_of;
      check
        (Printf.sprintf "%s: a part %s: %d of its %d items made, all the others"
           name what !kept !of_lost)
        (!others && !of_lost > 0 && !kept < !of_lost && (some || !kept = 0))
        "")
    [
      ("missing", (fun _ -> None), false);
      ("cut short", (fun s -> Some (half s)), true);
      ("damaged", (fun s -> Some (flipped s)), true);
    ];
  (* A patch longer than a part: its item has none. *)
  let lengths = lengths_of used in
  let r, index, parts = run (longest - 1) in
  let _, got, said = client ~old ~map index (fun p -> Some parts.(p)) in
  let left = List.length (List.filter (( = ) longest) lengths) in
  check
    (Printf.sprintf "%s: %d patches longer than a part left out" name left)
    (List.assoc_opt "larger than a file of patches" r.reasons = Some left
    && (Patch_build.total r).patches = List.length lengths - left
    && Hashtbl.length got = expected_made said)
    "";
  (* One file again: the other parts are gone. *)
  let r : Patch_build.result = write None in
  check
    (name ^ ": the parts of the run before deleted")
    (r.parts = 1 && no_more_parts r && read_file r.patches_file = patches)
    ""

(* The update of a client that holds all of [old], from the files alone. *)
let check_update ?(once = false) name ~old ~map ~write =
  let r : Patch_build.result = write None in
  let index = read_file r.index_file and patches = read_file r.patches_file in
  let parts = parts_of r in
  Config.set_domains 4;
  let r4 = write None in
  Config.set_domains 1;
  check
    (name ^ ": the same files with 4 domains")
    (r4 = r && r.parts = 1
    && read_file r.index_file = index
    && parts_of r = parts)
    "";
  check
    (name ^ ": the names of the files")
    (Filename.basename r.index_file
     = Set.index_name ~data:map.named ~old_identity:old.id
    && Filename.basename r.patches_file
       = Set.patches_name ~data:map.named ~old_identity:old.id
    && Filename.basename r.chain_file = map.chain
    && Chain.read (read_file r.chain_file)
       = [
           {
             old_identity = old.id;
             new_identity = map.id;
             data = map.named;
             index_length = String.length index;
             start_length = Set.fixed + Set.head_length index;
           };
         ])
    "";
  let t = Set.read index in
  check
    (name ^ ": the identities of the index")
    (Set.old_identity t = old.id && Set.new_identity t = map.id)
    "";
  let hash = map.hash_of and items = map.items in
  let held = Hashtbl.create 1000 in
  for i = 0 to old.items - 1 do
    Hashtbl.replace held (old.hash_of i) ()
  done;
  let used, all_made, said = client ~old ~map index (fun p -> Some parts.(p)) in
  let made = List.length used and unchanged = ref 0 in
  let bad = expected_made said - Hashtbl.length all_made in
  let kept =
    List.filter (function _, Set.Unchanged _ -> true | _ -> false) said
  in
  let refused = ref 0 and same = ref 0 in
  List.iter
    (fun (i, kind, references, patch, _) ->
      if Hashtbl.mem held (hash i) then incr unchanged;
      for _ = 1 to 3 do
        match
          survives ~what:(name ^ ": corrupt patches: Format_error") ~limit:5e8
            (fun () -> U.repack kind (apply ~references (mutate patch)))
        with
        | None -> incr refused
        | Some s -> if digest s = hash i then incr same else incr refused
      done)
    used;
  (* The copies: named by the index if the first has a patch, and no other. *)
  let firsts = Hashtbl.create 1000 and copies = ref 0 and wrong = ref 0 in
  let entries = Hashtbl.of_seq (List.to_seq said) in
  for i = 0 to items - 1 do
    match Hashtbl.find_opt firsts (hash i) with
    | None -> Hashtbl.replace firsts (hash i) i
    | Some first when once ->
        let expected =
          match Hashtbl.find_opt entries first with
          | Some (Set.Patch _) ->
              incr copies;
              Some (Set.Same_as first)
          | Some (Unchanged _) as same -> same
          | _ -> None
        in
        if Hashtbl.find_opt entries i <> expected then incr wrong
    | Some _ -> (
        match Hashtbl.find_opt entries i with
        | Some (Set.Same_as _) -> incr wrong
        | _ -> ())
  done;
  check
    (Printf.sprintf "%s: %d copies of an item, which has the patch" name !copies)
    (!wrong = 0)
    (Printf.sprintf "%d wrong" !wrong);
  let changed = ref 0 and seen = Hashtbl.create 1000 in
  let unchanged_items = ref 0 in
  for i = 0 to items - 1 do
    if Hashtbl.mem held (hash i) then incr unchanged_items;
    if not (Hashtbl.mem held (hash i) || (once && Hashtbl.mem seen (hash i)))
    then incr changed;
    Hashtbl.replace seen (hash i) ()
  done;
  let all = Patch_build.total r in
  check
    (Printf.sprintf
       "%s: %d patches of %d changed items give their bytes: %d kB for %d, %d \
        items left (%d kB)"
       name made !changed (all.patch_bytes / 1000) (all.whole_bytes / 1000)
       all.left (all.left_bytes / 1000))
    (bad = 0 && !unchanged = 0 && made = all.patches && made > 0
    && List.length kept = !unchanged_items
    && made + all.left = !changed
    && all.patch_bytes = String.length patches)
    (Printf.sprintf "%d bad, %d of unchanged items" bad !unchanged);
  check
    (Printf.sprintf "%s: %d corrupt patches refused, %d harmless" name !refused
       !same)
    true "";
  check_parts name ~old ~map ~write ~patches ~used ~made:all_made

(* ---- Several steps ---- *)

type update = {
  made : (int, unit) Hashtbl.t;  (** With the right bytes. *)
  chosen : int list;  (** To be made. *)
  announced : float;  (** The bytes of the requests for patches. *)
  requests : int;
  index_bytes : int;  (** The chain and what is read of the indexes. *)
  steps : int;
  applied : int;  (** Patches. *)
  peak : int;  (** The bytes of patches kept at a time. *)
  windows : int;
}

(* As the browser does (web/patches.ml, web/patch_worker.ml): a client that has the items
   [held] of [old] makes those of [wanted] that it can, from the files that [serve] gives.
   [None]: no chain. *)
let follow ?window ?kept ?(max_length = 512 * 1024) ~serve ~old ~held ~map
    wanted =
  let index_bytes = ref 0 in
  let get s range =
    index_bytes := !index_bytes + snd range;
    cut s range
  in
  let path =
    Option.bind (serve map.chain) (fun s ->
        index_bytes := String.length s;
        Chain.path (Chain.read s) ~held:old.id ~newest:map.id)
  in
  let steps =
    Option.map
      (List.map (fun (s : Chain.step) ->
           let named f = f ~data:s.data ~old_identity:s.old_identity in
           let index = Option.get (serve (named Set.index_name)) in
           if String.length index <> s.index_length then failwith "index length";
           let whole = s.index_length <= 32768 in
           let start = if whole then s.index_length else s.start_length in
           let set = Set.read (get index (0, start)) in
           (named, index, whole, set)))
      path
  in
  match Option.map Array.of_list steps with
  | None | Some [||] -> None
  | Some steps ->
      let n = Array.length steps in
      let plan = Plan.create ~steps:n wanted in
      let rec ask () =
        match Plan.next plan with
        | None -> ()
        | Some (k, items) ->
            let _, index, whole, set = steps.(k) in
            let get = if whole then cut index else get index in
            let said = Hashtbl.create 100 in
            let distinct f l = List.sort_uniq compare (List.map f l) in
            let blocks = distinct Set.block_of items in
            List.iter
              (fun p ->
                match Set.page set p with
                | None -> ()
                | Some range ->
                    let page = Set.read_page set p (get range) in
                    List.iter
                      (fun b ->
                        match Set.block page b with
                        | None -> ()
                        | Some range ->
                            List.iter
                              (fun (i, x) -> Hashtbl.replace said i x)
                              (Set.read_block set page b (get range)))
                      blocks)
              (distinct Set.page_of blocks);
            Plan.give plan k (Hashtbl.find_opt said);
            ask ()
      in
      ask ();
      let whole i = String.length (snd (map.item i)) in
      let chosen = Plan.finish plan ~held ~whole in
      let windows =
        Plan.windows ?window ?kept ~max_length ~max_gap:4096 chosen
      in
      let made = Hashtbl.create 1000 in
      let nodes = Hashtbl.create 1000 and results = Hashtbl.create 1000 in
      let applied = ref 0 and peak = ref 0 and requests = ref 0 in
      let rec make id =
        match Hashtbl.find_opt results id with
        | Some s -> s
        | None ->
            let (node : Plan.node), patch = Hashtbl.find nodes id in
            let patch =
              match patch with
              | Some p -> p
              | None -> raise (Container.Format_error "not fetched")
            in
            let references =
              List.map
                (function
                  | Plan.Held i ->
                      if not (held i) then failwith "a reference not held";
                      let kind, s = old.item i in
                      unpack kind s
                  | Made n -> make n.id)
                node.sources
            in
            incr applied;
            let s = apply ~references patch in
            Hashtbl.replace results id s;
            s
      in
      List.iter
        (fun (w : Plan.window) ->
          List.iter
            (fun (n : Plan.node) -> Hashtbl.replace nodes n.id (n, None))
            w.nodes;
          List.iter
            (fun ((f : Plan.file), (r : Plan.node Chunk_policy.range)) ->
              incr requests;
              let named, _, _, _ = steps.(f.of_step) in
              Option.iter
                (fun s ->
                  List.iter
                    (fun (n : Plan.node) ->
                      let p = n.patch in
                      if
                        n.step <> f.of_step || p.part <> f.part
                        || float p.offset < r.first
                        || float (p.offset + p.length - 1) > r.last
                      then failwith "a patch out of its request";
                      match cut s (p.offset, p.length) with
                      | s -> Hashtbl.replace nodes n.id (n, Some s)
                      | exception Container.Format_error _ -> ())
                    r.items)
                (serve (Parts.part_url (named Set.patches_name) f.part)))
            w.requests;
          peak :=
            max !peak
              (Hashtbl.fold
                 (fun _ ((n : Plan.node), _) t -> t + n.patch.length)
                 nodes 0);
          List.iter
            (fun (i, (n : Plan.node)) ->
              match U.repack (fst (map.item i)) (make n.id) with
              | s when digest s = map.hash_of i -> Hashtbl.replace made i ()
              | _ | (exception Container.Format_error _) -> ())
            w.items;
          List.iter
            (fun id ->
              Hashtbl.remove nodes id;
              Hashtbl.remove results id)
            w.forget)
        windows;
      if Hashtbl.length nodes > 0 then failwith "nodes never forgotten";
      Some
        {
          made;
          chosen = List.map fst chosen;
          announced = Plan.bytes windows;
          requests = !requests;
          index_bytes = !index_bytes;
          steps = n;
          applied = !applied;
          peak = !peak;
          windows = List.length windows;
        }

(* The least bytes of patches with which each item can be made, those needed twice counted
   twice, by another way than Patch_plan: from all that the indexes say. [usable]: of a file
   of patches. *)
let costs ~serve ~old ~held ~map ~usable =
  let path =
    Option.get
      (Chain.path
         (Chain.read (Option.get (serve map.chain)))
         ~held:old.id ~newest:map.id)
  in
  List.fold_left
    (fun cost (s : Chain.step) ->
      let named f = f ~data:s.data ~old_identity:s.old_identity in
      let said = Hashtbl.create 1000 in
      List.iter
        (fun (i, x) -> Hashtbl.replace said i x)
        (read_all (Option.get (serve (named Set.index_name))));
      let rec now i =
        match Hashtbl.find_opt said i with
        | None -> infinity
        | Some (Set.Unchanged j) -> cost j
        | Some (Same_as j) -> now j
        | Some (Patch p) ->
            if usable (named Set.patches_name) then
              List.fold_left
                (fun c r -> c +. cost r)
                (float p.length) p.references
            else infinity
      in
      let memo = Hashtbl.create 1000 in
      fun i ->
        match Hashtbl.find_opt memo i with
        | Some c -> c
        | None ->
            let c = now i in
            Hashtbl.replace memo i c;
            c)
    (fun i -> if held i then 0. else infinity)
    path

(* A version made up: its items, of no particular kind. *)
let made_up items =
  let all = String.concat "," (List.map digest (Array.to_list items)) in
  let id = digest all in
  let data = "made.up.rchunks" in
  {
    id;
    named = Set.undated ~data ~identity:id;
    chain = Chain.name ~data ~identity:id;
    items = Array.length items;
    item = (fun i -> (U.Raw, items.(i)));
    hash_of = (fun i -> digest items.(i));
  }

let side_of b =
  {
    Patch_build.file = b.named;
    identity = b.id;
    data = "";
    parts = [||];
    items = b.items;
    kind = (fun i -> fst (b.item i));
    hash = b.hash_of;
    length = (fun i -> String.length (snd (b.item i)));
    bytes = (fun _ i -> snd (b.item i));
  }

(* A release: the patches from [old], after the steps of its own chain. *)
let release ?max_bytes ~dir ~old map =
  let before = Filename.concat dir old.chain in
  let steps =
    if Sys.file_exists before then Chain.read (read_file before) else []
  in
  Patch_build.write ?max_bytes ~steps ~old:(side_of old) (side_of map)
    ~name:map.named ~chain_name:map.chain ~dir ~task_items:50 ~classes:[ "all" ]
    ~class_of:(fun _ -> 0)
    ~once:true
    ~references:(fun ~old:_ _ i ->
      (* Of the items at about the same place. *)
      let near l = List.filter (fun j -> j >= 0 && j < old.items) l in
      let j = i * old.items / map.items in
      [ near [ j - 1; j ]; near [ j; j + 1 ]; near [ j - 2; j + 2 ] ])
    ()

(* The next version: most items unchanged, some edited, gone, new, cut, joined, copied. *)
let evolve items =
  let l = Array.to_list items in
  let rec go = function
    | [] -> []
    | a :: rest -> (
        match (int 30, rest) with
        | (0 | 1 | 2 | 3 | 4 | 5 | 6 | 7), _ -> edit a :: go rest
        | 8, _ -> go rest
        | 9, _ -> a :: sample (100 + int 1500) :: go rest
        | 10, b :: rest when String.length a < 3000 -> (a ^ b) :: go rest
        | 11, _ when String.length a > 200 ->
            let n = String.length a / 2 in
            String.sub a 0 n :: String.sub a n (String.length a - n) :: go rest
        | 12, _ -> a :: items.(int (Array.length items)) :: go rest
        | _ -> a :: go rest)
  in
  Array.of_list (go l)

let with_temp_dir f =
  let dir = Filename.temp_dir "osm-ng-patch-test-" "" in
  Fun.protect
    ~finally:(fun () ->
      ignore (Sys.command (Printf.sprintf "rm -rf %s" (Filename.quote dir))))
    (fun () -> f dir)

let served dir name =
  let file = Filename.concat dir name in
  if Sys.file_exists file then Some (read_file file) else None

(* What a client that downloaded the items [held] of [old] has, by content, and those of
   [items] of [map] that it lacks. *)
let region ~old ~held ~map items =
  let hashes = Hashtbl.create 1000 in
  for i = 0 to old.items - 1 do
    if held i then Hashtbl.replace hashes (old.hash_of i) ()
  done;
  ( (fun i -> Hashtbl.mem hashes (old.hash_of i)),
    List.filter (fun i -> not (Hashtbl.mem hashes (map.hash_of i))) items )

(* An update from [old] to [map]: what is made has the right bytes, and is all that can be
   for less than the items themselves. *)
let check_follow name ?(bad = fun _ -> false) ~serve ~old ~held ~map () =
  let held, wanted = region ~old ~held ~map (List.init map.items Fun.id) in
  let u = Option.get (follow ~serve ~old ~held ~map wanted) in
  let cost = costs ~serve ~old ~held ~map ~usable:(fun _ -> true) in
  let good = costs ~serve ~old ~held ~map ~usable:(fun f -> not (bad f)) in
  let problems = ref [] in
  let wrong what = problems := what :: !problems in
  let chosen = Hashtbl.create 1000 in
  List.iter (fun i -> Hashtbl.replace chosen i ()) u.chosen;
  let unreachable = ref 0 and dear = ref 0 and failed = ref 0 in
  List.iter
    (fun i ->
      let whole = float (String.length (snd (map.item i))) in
      let c = cost i in
      if Hashtbl.mem chosen i then begin
        if c = infinity then wrong "made from nothing";
        if not (Hashtbl.mem u.made i) then begin
          incr failed;
          if good i = c && c < infinity && not (bad "") then
            wrong "not made, though its patches are there"
        end
      end
      else if c = infinity then incr unreachable
      else if c < whole then wrong "cheaper from patches, but not made"
      else incr dear)
    wanted;
  check name (!problems = [])
    (String.concat ", " (List.sort_uniq compare !problems));
  (u, List.length wanted, !unreachable, !dear, !failed)

let test_chains () =
  let totals = Hashtbl.create 10 in
  let ok = ref 0 in
  for round = 1 to 24 do
    with_temp_dir @@ fun dir ->
    let steps = 1 + (round mod 5) in
    let start = Array.init (300 + int 500) (fun _ -> sample (100 + int 1500)) in
    let versions = Array.make (steps + 1) (made_up start) in
    let now = ref start in
    for v = 1 to steps do
      now := evolve !now;
      versions.(v) <- made_up !now;
      ignore
        (release ~dir ~old:versions.(v - 1) versions.(v) : Patch_build.result)
    done;
    let serve = served dir in
    let map = versions.(steps) in
    (* From each version; all of it held, or a part. *)
    for from = 0 to steps - 1 do
      let old = versions.(from) in
      List.iter
        (fun (what, held) ->
          let u, wanted, unreachable, dear, failed =
            check_follow
              (Printf.sprintf "chain %d: from %d of %d, %s" round from steps
                 what)
              ~serve ~old ~held ~map ()
          in
          if u.steps <> steps - from || failed > 0 then
            check "chain: all is made" false
              (Printf.sprintf "%d steps, %d failed" u.steps failed);
          let a, b, c, d =
            Option.value ~default:(0, 0, 0, 0) (Hashtbl.find_opt totals what)
          in
          Hashtbl.replace totals what
            (a + wanted, b + Hashtbl.length u.made, c + unreachable, d + dear);
          incr ok;
          (* Whatever the windows, the same items; the patches kept are bounded. *)
          let held, wanted =
            region ~old ~held ~map (List.init map.items Fun.id)
          in
          let small =
            Option.get
              (follow ~window:5000 ~kept:3000 ~max_length:2000 ~serve ~old ~held
                 ~map wanted)
          and none =
            Option.get (follow ~window:1 ~kept:0 ~serve ~old ~held ~map wanted)
          in
          let longest = 20_000 in
          if
            small.chosen <> u.chosen || none.chosen <> u.chosen
            || Hashtbl.length small.made <> Hashtbl.length u.made
            || Hashtbl.length none.made <> Hashtbl.length u.made
            || small.peak > 8000 + longest
            || (u.windows <> 1 && u.chosen <> [])
            || none.windows <> List.length u.chosen
          then
            check "chain: small windows" false
              (Printf.sprintf "%d, %d and %d made, %d bytes kept"
                 (Hashtbl.length u.made)
                 (Hashtbl.length small.made)
                 (Hashtbl.length none.made) small.peak))
        [
          ("all", fun _ -> true);
          ( "a region",
            fun i -> i > old.items / 4 && i < old.items / 2 && i mod 40 > 0 );
          ("none", fun _ -> false);
        ]
    done;
    (* A file of patches missing or damaged, of any step. *)
    if steps > 1 then begin
      let old = versions.(0) in
      let path =
        Option.get
          (Chain.path
             (Chain.read (Option.get (serve map.chain)))
             ~held:old.id ~newest:map.id)
      in
      List.iter
        (fun (s : Chain.step) ->
          let named f = f ~data:s.data ~old_identity:s.old_identity in
          let lost = named Set.patches_name in
          let _, wanted, _, _, failed =
            check_follow
              (Printf.sprintf "chain %d: a file of patches missing" round)
              ~bad:(String.equal lost)
              ~serve:(fun f -> if f = lost then None else serve f)
              ~old
              ~held:(fun _ -> true)
              ~map ()
          in
          let _, _, _, _, damaged =
            check_follow
              (Printf.sprintf "chain %d: a file of patches damaged" round)
              ~bad:(String.equal lost)
              ~serve:(fun f ->
                if f = lost then
                  Option.map
                    (String.mapi (fun i c ->
                         if i mod 100 = 50 then Char.chr (Char.code c lxor 0x55)
                         else c))
                    (serve f)
                else serve f)
              ~old
              ~held:(fun _ -> true)
              ~map ()
          in
          if not (0 < damaged && damaged <= failed && failed < wanted) then
            check "chain: a bad file" false
              (Printf.sprintf "%d then %d of %d not made" failed damaged wanted))
        path
    end
  done;
  Hashtbl.iter
    (fun what (wanted, made, unreachable, dear) ->
      check
        (Printf.sprintf
           "chains of 1 to 5 steps, %s held: of %d items, %d made, %d cannot \
            be, %d dearer"
           what wanted made unreachable dear)
        (made > 0 = (what <> "none"))
        "")
    totals;
  check (Printf.sprintf "%d updates through chains" !ok) (!ok > 200) ""

let test_chain_files () =
  let id c = String.make 16 c in
  let step ?(data = "a-b.chunks") a b =
    {
      Chain.old_identity = id a;
      new_identity = id b;
      data;
      index_length = 500;
      start_length = 80;
    }
  in
  let path steps a b =
    Option.map
      (List.map (fun (s : Chain.step) ->
           (s.old_identity.[0], s.new_identity.[0])))
      (Chain.path steps ~held:(id a) ~newest:(id b))
  in
  let steps =
    List.fold_left Chain.add []
      [ step 'a' 'b'; step 'b' 'c'; step 'c' 'b'; step 'b' 'd' ]
  in
  check "chain: the path, versions published again"
    (path steps 'a' 'd' = Some [ ('a', 'b'); ('b', 'd') ]
    && path steps 'c' 'd' = Some [ ('c', 'b'); ('b', 'd') ]
    && path steps 'a' 'a' = Some []
    && path steps 'd' 'a' = None
    && path steps 'x' 'd' = None
    && path [] 'a' 'b' = None
    && Chain.add steps (step 'c' 'b')
       = [ step 'a' 'b'; step 'b' 'c'; step 'b' 'd'; step 'c' 'b' ])
    "";
  let s = Chain.to_string steps in
  let many =
    List.init 1500 (fun i ->
        {
          (step 'a' 'b') with
          old_identity = digest (string_of_int i);
          new_identity = digest (string_of_int (i + 1));
        })
  in
  let kept = List.fold_left Chain.add [] many in
  check "chain: round trip, the first steps left out beyond 1000"
    (Chain.read s = steps
    && Chain.read (Chain.to_string []) = []
    && List.length kept = Chain.max_steps
    && Chain.read (Chain.to_string kept) = kept
    && List.length
         (Option.get
            (Chain.path kept ~held:(digest "500") ~newest:(digest "1500")))
       = 1000)
    "";
  let refused steps =
    match Chain.to_string steps with
    | _ -> false
    | exception Invalid_argument _ -> true
  in
  check "chain: names that leave the directory, bad lengths refused"
    (refused many
    && List.for_all
         (fun data -> refused [ step ~data 'a' 'b' ])
         [
           ""; "../a.chunks"; "a/b"; "a\\b"; "a?b"; "a#b"; "a%2fb"; "a b"; "x:y";
         ]
    && refused [ { (step 'a' 'b') with start_length = 501 } ]
    && refused [ { (step 'a' 'b') with old_identity = "a" } ])
    "";
  let wrong = ref 0 and read = ref 0 in
  let body = String.sub s 32 (String.length s - 32) in
  for _ = 1 to 20_000 do
    (match
       survives ~what:"corrupt chains: Format_error, little memory" ~limit:1e7
         (fun () -> Chain.read (mutate s))
     with
    | Some l when l <> steps -> incr wrong
    | _ -> ());
    let body = mutate body in
    let b = Buffer.create 100 in
    Buffer.add_string b (String.sub s 0 12);
    Buffer.add_int32_le b (Int32.of_int (String.length body));
    Buffer.add_string b (Digest.string body);
    Buffer.add_string b body;
    match
      survives ~what:"wrong chains: Format_error, little memory" ~limit:1e7
        (fun () -> Chain.read (Buffer.contents b))
    with
    | Some l ->
        incr read;
        ignore (path l 'a' 'd' : _ option)
    | None -> ()
  done;
  check
    (Printf.sprintf "20,000 corrupt chains, 20,000 wrong ones, %d read" !read)
    (!wrong = 0) "";
  (* The planner believes whatever the indexes say. *)
  let made = ref 0 in
  for _ = 1 to 3000 do
    let steps = 1 + int 5 in
    let range = 1 + int 200 in
    let plan =
      Plan.create ~steps (List.init (1 + int 100) (fun _ -> int range))
    in
    let patch () =
      {
        Set.part = int 3;
        offset = int 100_000;
        length = 1 + int 1000;
        references = List.init (1 + int 3) (fun _ -> int range);
      }
    in
    let rec go () =
      match Plan.next plan with
      | None -> ()
      | Some (k, _) ->
          Plan.give plan k (fun i ->
              match int 8 with
              | 0 -> None
              | 1 | 2 -> Some (Set.Unchanged (int range))
              | 3 when i > 0 -> Some (Same_as (int i))
              | _ -> Some (Patch (patch ())));
          go ()
    in
    go ();
    let old = Plan.old_items plan in
    if List.exists (fun i -> i < 0 || i >= range) old then
      check "planner: old items" false "";
    let chosen =
      Plan.finish plan ~held:(fun _ -> int 4 > 0) ~whole:(fun _ -> 1 + int 5000)
    in
    made := !made + List.length chosen;
    let windows =
      Plan.windows
        ~window:(1 + int 20_000)
        ~kept:(int 20_000)
        ~max_length:(1 + int 5000)
        ~max_gap:100 chosen
    in
    if List.concat_map (fun (w : Plan.window) -> w.items) windows <> chosen then
      check "planner: the items of the windows" false ""
  done;
  check
    (Printf.sprintf "3000 plans of whatever indexes, %d items" !made)
    true ""

(* The same version again, then another one, and back: the routing's files keep names made
   of identities, the chain of the version is written again. *)
let test_republished () =
  with_temp_dir @@ fun dir ->
  let a = Array.init 400 (fun _ -> sample (100 + int 1500)) in
  let b = evolve a in
  let v1 = made_up a and v2 = made_up b and v4 = made_up (evolve a) in
  let release old map = ignore (release ~dir ~old map : Patch_build.result) in
  release v1 v2;
  release v2 v1;
  release v1 v4;
  let follow old =
    follow ~serve:(served dir) ~old
      ~held:(fun _ -> true)
      ~map:v4
      (List.init v4.items Fun.id)
  in
  let steps old = Option.map (fun u -> u.steps) (follow old) in
  check "chain: v1, v2, v1 again, v4: one step from v1, two from v2"
    (steps v1 = Some 1
    && steps v2 = Some 2
    && List.length (Chain.read (read_file (Filename.concat dir v4.chain))) = 3)
    ""

(* The edge of a region: an item with one of its two references missing is fetched whole,
   the others are made from patches. An item that does nearly as well with one has one. *)
let test_missing_reference () =
  with_temp_dir @@ fun dir ->
  let noise n = bytes_of n (fun _ -> int 256) in
  let a = Array.init 6 (fun _ -> noise 3000) in
  let b = Array.copy a in
  b.(0) <- a.(0) ^ a.(1);
  b.(1) <- noise 2000 ^ a.(1) ^ String.sub a.(2) 0 40;
  b.(2) <- a.(2) ^ "x";
  let old = made_up a and map = made_up b in
  let r = release ~dir ~old map in
  let references =
    List.filter_map
      (function
        | _, Set.Patch p -> Some (List.sort compare p.references) | _ -> None)
      (read_all (read_file r.index_file))
  in
  check "two references, unless one alone does nearly as well"
    (references = [ [ 0; 1 ]; [ 1 ]; [ 2 ] ])
    "";
  let update held =
    let u =
      Option.get (follow ~serve:(served dir) ~old ~held ~map [ 0; 1; 2 ])
    in
    (u.chosen, List.filter (Hashtbl.mem u.made) [ 0; 1; 2 ])
  in
  check "one of two references missing: the item whole, the others patched"
    (update (fun _ -> true) = ([ 0; 1; 2 ], [ 0; 1; 2 ])
    && update (fun i -> i <> 0) = ([ 1; 2 ], [ 1; 2 ]))
    ""

let refuses_itself name write =
  check
    (name ^ ": no patches from a build to itself")
    (match write None with
    | (_ : Patch_build.result) -> false
    | exception Failure _ -> true)
    ""

let check_map_update name ~old_file ~new_file ~dir =
  let write old_file max_bytes =
    Map_patch.write ?max_bytes
      ~old:(Map_patch.read_map old_file)
      (Map_patch.read_map new_file)
      ~dir
  in
  check_update name
    ~old:(build_of_map (read_map old_file))
    ~map:(build_of_map (read_map new_file))
    ~write:(write old_file);
  refuses_itself name (write new_file)

let check_packs ~old_file ~new_file ~dir =
  let one name file =
    let b = build_of_pack file in
    let bad = ref 0 and bytes = ref 0 and unpacked = ref 0 in
    let chunks =
      List.init b.items (fun i ->
          match b.item i with
          | U.Routing, s ->
              let u = U.unpack U.Routing s in
              bytes := !bytes + String.length s;
              unpacked := !unpacked + String.length u;
              let back = U.repack U.Routing u in
              if back <> s || digest back <> b.hash_of i then incr bad;
              Some s
          | _ -> None)
      |> List.filter_map Fun.id
    in
    check
      (Printf.sprintf
         "%s: %d chunks packed again to their bytes (%d kB, unpacked %d kB)"
         name (List.length chunks) (!bytes / 1000) (!unpacked / 1000))
      (!bad = 0 && chunks <> [])
      (Printf.sprintf "%d differ" !bad);
    corrupt_routing name (Array.of_list chunks);
    b
  in
  let old = one "old pack" old_file and map = one "new pack" new_file in
  let write a b max_bytes =
    Route_patch.write ?max_bytes ~old:(Route_patch.read_pack a)
      (Route_patch.read_pack b) ~dir
  in
  check_update ~once:true "old to new" ~old ~map
    ~write:(write old_file new_file);
  check_update ~once:true "new to old" ~old:map ~map:old
    ~write:(write new_file old_file);
  refuses_itself "new pack" (write new_file new_file)

(* A few versions of a map or of a pack, the oldest first: their releases, in [dir]; the
   update from each to the last, all of it held. *)
let write_release ~dir old_file new_file =
  if Filename.check_suffix new_file ".rcells" then
    let old = Route_patch.read_pack old_file in
    let before = Route_patch.chain_file old ~dir in
    let steps =
      if Sys.file_exists before then Chain.read (read_file before) else []
    in
    Route_patch.write ~steps ~old (Route_patch.read_pack new_file) ~dir
  else
    let old = Map_patch.read_map old_file in
    let before = Map_patch.chain_file old ~dir in
    let steps =
      if Sys.file_exists before then Chain.read (read_file before) else []
    in
    Map_patch.write ~steps ~old (Map_patch.read_map new_file) ~dir

let build_of file =
  if Filename.check_suffix file ".rcells" then build_of_pack file
  else build_of_map (read_map file)

let check_releases name ~dir files =
  let rec go = function
    | a :: (b :: _ as rest) ->
        ignore (write_release ~dir a b : Patch_build.result);
        go rest
    | [ last ] -> build_of last
    | [] -> assert false
  in
  let map = go files in
  List.iteri
    (fun k file ->
      if k < List.length files - 1 then begin
        let old = build_of file in
        let u, wanted, _, dear, failed =
          check_follow
            (Printf.sprintf "%s: the update from version %d" name k)
            ~serve:(served dir) ~old
            ~held:(fun _ -> true)
            ~map ()
        in
        check
          (Printf.sprintf
             "%s: %d steps: %d of %d items made, %d dearer, %.0f kB, %d windows"
             name u.steps (Hashtbl.length u.made) wanted dear
             (u.announced /. 1e3) u.windows)
          (failed = 0 && u.steps = List.length files - 1 - k)
          (Printf.sprintf "%d failed" failed)
      end)
    files

(* The items of regions, as the page plans them (web/offline.ml: plan_loaded). *)
let regions =
  [
    ("country", None);
    ("canton", Some (5.95, 49.55, 6.25, 49.75));
    ("city", Some (6.0957, 49.5943, 6.1643, 49.6277));
    ("village", Some (5.99, 49.93, 6.05, 49.97));
  ]

let items_of file box =
  let sorted l = List.sort_uniq compare l in
  let corners (origin_x, origin_y) (a, b, c, d) =
    let x v = Mercator.x_of_lon v -. origin_x
    and y v = Mercator.y_of_lat v -. origin_y in
    (x a, y b, x c, y d)
  in
  if Filename.check_suffix file ".rcells" then begin
    let m =
      Route_pack.read_cells_manifest
        (Container.source_of_string (read_file file))
    in
    let index = read_file (fst (Route_pack.cells_files m ~manifest:file)) in
    Array.iteri
      (fun i (p : Route_pack.page_dir) ->
        ignore
          (Route_pack.load_cells_page m i
             (Container.source_of_string
                (String.sub index (Float.to_int p.pg_offset) p.pg_length))
            : int list))
      m.c_pages;
    let x0, y0, x1, y1 = corners (m.c_frame.origin_x, m.c_frame.origin_y) box in
    let g =
      Float.min 15000. (500. +. (0.25 *. Float.hypot (x1 -. x0) (y1 -. y0)))
    in
    let x0 = x0 -. g and y0 = y0 -. g and x1 = x1 +. g and y1 = y1 +. g in
    let chunks = Route_pack.chunk_count m in
    sorted
      (List.concat
         (List.init m.c_groups (fun group ->
              let cells = Route_pack.cells_in_box m group x0 y0 x1 y1 in
              let above =
                sorted
                  (List.concat_map
                     (fun c ->
                       match m.c_cells_arr.(c) with
                       | Some c when c.cl_parent_piece >= 0 ->
                           Route_pack.piece_ancestors m c.cl_parent_piece
                       | _ -> [])
                     cells)
              in
              List.concat_map (Route_pack.piece_chunks m) above
              @ List.concat_map (Route_pack.cell_chunks m) cells
              @ List.map (( + ) chunks)
                  (Route_pack.pages_in_box m group x0 y0 x1 y1))))
  end
  else
    let m = (read_map file).m in
    let min_x, min_y, max_x, max_y =
      corners (m.frame.origin_x, m.frame.origin_y) box
    in
    let box = { Map_chunk.min_x; min_y; max_x; max_y } in
    let chunks = Array.length m.chunks in
    let tiers a search = List.concat (List.init (Array.length a) search) in
    sorted
      (tiers m.tiers (fun tier -> M.search m ~tier box)
      @ tiers m.label_tiers (fun tier -> M.search_labels m ~tier box)
      @ List.map (( + ) chunks)
          (tiers m.tiers (fun tier -> M.pages_in m ~labels:false ~tier box)
          @ tiers m.label_tiers (fun tier ->
              M.pages_in m ~labels:true ~tier box)))

(* What regions fetch to go from the first version to the last one: through the releases,
   from patches made straight from the one to the other, whole. *)
let measure files =
  with_temp_dir @@ fun steps_dir ->
  with_temp_dir @@ fun direct_dir ->
  let first = List.hd files and last = List.nth files (List.length files - 1) in
  let sizes = ref [] in
  let rec go = function
    | a :: (b :: _ as rest) ->
        let r = write_release ~dir:steps_dir a b in
        let t = Patch_build.total r in
        sizes := (t.patch_bytes, r.index_bytes) :: !sizes;
        go rest
    | _ -> ()
  in
  go files;
  let r = write_release ~dir:direct_dir first last in
  let t = Patch_build.total r in
  let sum f = List.fold_left (fun n x -> n + f x) 0 !sizes in
  Printf.printf
    "%s to %s, %d steps\n\
    \  published: chain %d, indexes %d; direct %d, index %d (%d patches, %d \
     without)\n"
    first last
    (List.length files - 1)
    (sum fst) (sum snd) t.patch_bytes r.index_bytes t.patches t.left;
  let old = build_of first and map = build_of last in
  List.iter
    (fun (name, box) ->
      let items file (b : build) =
        match box with
        | None -> List.init b.items Fun.id
        | Some box -> items_of file box
      in
      let mine = Hashtbl.create 1000 in
      List.iter (fun i -> Hashtbl.replace mine i ()) (items first old);
      let held, wanted =
        region ~old ~held:(Hashtbl.mem mine) ~map (items last map)
      in
      let wanted =
        (* A copy is fetched once. *)
        let seen = Hashtbl.create 1000 in
        List.filter
          (fun i ->
            let h = map.hash_of i in
            (not (Hashtbl.mem seen h))
            && begin
              Hashtbl.replace seen h ();
              true
            end)
          wanted
      in
      let bytes l =
        List.fold_left (fun n i -> n + String.length (snd (map.item i))) 0 l
      in
      let one dir =
        let serve = served dir in
        let t = Unix.gettimeofday () in
        let u = Option.get (follow ~serve ~old ~held ~map wanted) in
        let t = Unix.gettimeofday () -. t in
        if List.exists (fun i -> not (Hashtbl.mem u.made i)) u.chosen then
          check (name ^ ": all made") false "";
        let left = List.filter (fun i -> not (Hashtbl.mem u.made i)) wanted in
        let patches = Float.to_int u.announced in
        ( patches + bytes left,
          Printf.sprintf
            "%5d (%4d patches in %d requests, %d applied, %d whole %d kB, \
             index %d kB, %.2f s)"
            ((patches + bytes left) / 1000)
            (patches / 1000) u.requests u.applied (List.length left)
            (bytes left / 1000)
            (u.index_bytes / 1000) t )
      in
      let chain, c = one steps_dir in
      let direct, d = one direct_dir in
      let whole = bytes wanted in
      Printf.printf
        "  %-8s kB: whole %5d (%d) | direct %s | chain %s | x%.2f, %.1f%% of \
         whole\n\
         %!"
        name (whole / 1000) (List.length wanted) d c
        (float chain /. float (max 1 direct))
        (100. *. float chain /. float (max 1 whole)))
    regions

let test_extract pbf =
  let name = List.hd (String.split_on_char '-' (Filename.basename pbf)) in
  let work = Filename.temp_dir "osm-ng-patch-test-" "" in
  Fun.protect ~finally:(fun () ->
      ignore (Sys.command (Printf.sprintf "rm -rf %s" (Filename.quote work))))
  @@ fun () ->
  Printf.printf "\n=== %s\n%!" name;
  let db = Db.create (Filename.concat work "db") in
  ignore (Osm_base.load db pbf : Osm_base.stats);
  ignore
    (Osm_geometry.Assemble.(run (in_db db) (base_of_db db))
      : Osm_geometry.Assemble.result);
  let build version options =
    let dir = Filename.concat work version in
    Sys.mkdir dir 0o755;
    let manifest = Filename.concat dir (version ^ ".map") in
    ignore
      (Chunk_build.build
         ~options:{ options with format_v3 = true; pois = true }
         (Db.create (Filename.concat work (version ^ ".db")))
         (Build.tables_of_db db) ~manifest
         ~data:(Filename.concat dir (version ^ ".chunks"))
        : _ * _);
    (* Pages, as a large map has. *)
    let map = read_map manifest in
    let m, index =
      M.paginate ~page_chunks:16 ~digest:Map_digest.digest map.m
        ~index:(version ^ ".mapidx")
    in
    let write ext s =
      Out_channel.with_open_bin
        (Filename.concat dir (version ^ ext))
        (fun oc -> Out_channel.output_string oc s)
    in
    write ".mapidx" index;
    write ".map" (Bytes.to_string (M.to_bytes m));
    manifest
  in
  let d = Chunk_build.default_options in
  let old_file = build "old" { d with target_bytes = 32768 } in
  (* Other chunks of the same features; then almost the same chunks. *)
  let other =
    build "other"
      {
        d with
        target_bytes = 20000;
        label_bytes = 20000;
        poi_label_bytes = 6000;
      }
  in
  check_chunks (name ^ ", 32 kB") (read_map old_file);
  check_chunks (name ^ ", 20 kB") (read_map other);
  let m = (read_map old_file).m in
  let pages = m.paging.pages in
  check
    (name ^ ": the page of each chunk")
    (Array.length pages > 0
    && List.for_all
         (fun i ->
           M.page_of_chunk m i
           = Array.find_index
               (fun (p : M.page) -> i >= p.first && i < p.first + p.count)
               pages)
         (List.init (Array.length m.chunks + 2) (fun i -> i - 1)))
    "";
  check_map_update (name ^ ", 32 to 20 kB") ~old_file ~new_file:other ~dir:work;
  check_map_update (name ^ ", 20 to 32 kB") ~old_file:other ~new_file:old_file
    ~dir:work;
  let third = build "third" { d with target_bytes = 21000 } in
  let dir = Filename.concat work "releases" in
  Sys.mkdir dir 0o755;
  check_releases name ~dir [ old_file; other; third ]

let test_regressions () =
  (* Patch_build.make: oversized candidate sets, zero-reference candidates, and
     chunks right at Chunk_patch.max_size where ops + literals > max_size. *)
  with_temp_dir (fun dir ->
      let base = sample 4096 in
      let huge_ref = String.make (P.max_size + 1) 'z' in
      let unrelated = bytes_of 128 (fun i -> ((i * 131) + 17) land 255) in
      let sentinel = String.make 8 '\255' in
      let far_match = String.make 1_000_000 '\254' ^ sentinel in
      let old_items = [| base; huge_ref; unrelated; far_match |] in
      let edited_a = edit base in
      let edited_b = edit base in
      let max_chunk = String.init P.max_size (fun i -> Char.chr (i mod 251)) in
      let max_chunk_matched =
        String.init (P.max_size - 8) (fun i -> Char.chr (i mod 251)) ^ sentinel
      in
      let new_items = [| edited_a; edited_b; max_chunk; max_chunk_matched |] in
      let make_side name id items =
        let data = Filename.concat dir name in
        Out_channel.with_open_bin data (fun _ -> ());
        {
          Patch_build.file = data;
          identity = id;
          data;
          parts = [||];
          items = Array.length items;
          kind = (fun _ -> U.Raw);
          hash = (fun i -> digest items.(i));
          length = (fun i -> String.length items.(i));
          bytes = (fun _ i -> items.(i));
        }
      in
      let old_side = make_side "old.chunks" (String.make 16 '1') old_items in
      let new_side = make_side "new.chunks" (String.make 16 '2') new_items in
      let res =
        Patch_build.write ~old:old_side new_side ~name:"new.chunks"
          ~chain_name:"new.chain" ~dir ~task_items:8 ~classes:[ "raw" ]
          ~class_of:(fun _ -> 0)
          ~once:false
          ~references:(fun ~old:_ _ -> function
            | 0 -> [ [ 0 ]; [ 1 ] ]
            | 1 -> [ [ 0 ]; [ 2 ] ]
            | 2 -> [ [ 2 ] ]
            | _ -> [ [ 3 ] ])
          ()
      in
      let tot = Patch_build.total res in
      check "Patch_build: oversized/empty candidate sets and max_size payload"
        (tot.patches = 2 && tot.left = 2
        && List.assoc_opt "nothing in common" res.reasons = Some 1
        && List.assoc_opt "too large" res.reasons = Some 1)
        (Printf.sprintf "patches=%d left=%d reasons=%s" tot.patches tot.left
           (String.concat ","
              (List.map (fun (k, v) -> Printf.sprintf "%s:%d" k v) res.reasons))));
  (* Patch_set.read: reject empty (length = 0) directory pages. *)
  let empty_dir_index =
    let head = Buffer.create 32 in
    Bp32.put_uleb_int head 1;
    Bp32.put_uleb_int head 0;
    Bp32.put_uleb_int head 1;
    Bp32.put_uleb_int head (U.code U.Raw);
    Bp32.put_uleb_int head 1;
    Bp32.put_uleb_int head 1;
    Bp32.put_uleb_int head (U.code U.Raw);
    Bp32.put_uleb_int head 1;
    (* Directory page 0: length 0, blocks bytes 0, patches bytes 0. *)
    Bp32.put_uleb_int head 0;
    Bp32.put_uleb_int head 0;
    Bp32.put_uleb_int head 0;
    let head = Buffer.contents head in
    let old_id = String.make 16 'a' and new_id = String.make 16 'b' in
    let b = Buffer.create (Set.fixed + String.length head) in
    Buffer.add_string b "OSMPATCH";
    Buffer.add_int32_le b 4l;
    Buffer.add_int32_le b (Int32.of_int (String.length head));
    Buffer.add_string b old_id;
    Buffer.add_string b new_id;
    Buffer.add_string b (Digest.string (old_id ^ new_id ^ head));
    Buffer.add_string b head;
    Buffer.contents b
  in
  check "Patch_set.read: rejects empty directory page"
    (match Set.read empty_dir_index with
    | _ -> false
    | exception Container.Format_error _ -> true)
    "";
  (* Route_unpack.repack: reject 31-bit-wraparound edge deltas and metric values. *)
  let bad_geom =
    let b = Buffer.create 64 in
    Buffer.add_uint8 b 0;
    List.iter (Bp32.put_uleb_int b) [ 0; 2; 2; 0 ];
    List.iter (fun v -> Bp32.put_uleb_int b (Bp32.zigzag32 v)) [ 0; 0; 0; 0 ];
    Bp32.put_uleb_int b 0;
    (* sorted edge deltas: 100 then (1 lsl 30) - 1 (wraps negative on 31-bit). *)
    Bp32.put_uleb_int b 100;
    Bp32.put_uleb_int b ((1 lsl 30) - 1);
    Buffer.contents b
  in
  let bad_metric =
    let b = Buffer.create 64 in
    Buffer.add_uint8 b 2;
    List.iter (Bp32.put_uleb_int b) [ 0; 0; 1; 0; 0; 1; 1 lsl 29 ];
    Buffer.contents b
  in
  let refused f s =
    match f s with _ -> false | exception Container.Format_error _ -> true
  in
  check "Route_unpack.repack: rejects 31-bit overflow edge/metric values"
    (refused (U.repack U.Routing) bad_geom
    && refused (U.repack U.Routing) bad_metric)
    "";
  (* Planet-scale u32 values (> 2^29 and > 2^30) round-trip bit-identically through
     Route_unpack.unpack and Route_unpack.repack, while out-of-u32 values are refused. *)
  let u32_arr a =
    Bigarray.Array1.of_array Bigarray.int32 Bigarray.c_layout
      (Array.map Int32.of_int a)
  in
  let planet_geom =
    let ids =
      Bp32.encode_deltas64
        [| 600_000_000L; 1_200_000_000L; 600_000_001L; 2_100_000_000L |]
    in
    Bytes.unsafe_to_string
      (Container.to_bytes ~magic:"OSMRGEOM" ~version:Route_pack.plain_version
         [
           ("head", Container.U32 (u32_arr [| 0; 4; 8; 100; -50; -60; 50; 60 |]));
           ("e_mask", Container.Bytes "\x03\x03\x03\x03");
           ("e_len", Container.Bytes (Bp32.encode [| 10; 20; 30; 40 |]));
           ("e_id", Container.Bytes ids);
           ("shape_counts", Container.Bytes (Bp32.encode [| 2; 2; 2; 2 |]));
           ( "pt_anchors",
             Container.Bytes (Bp32.encode [| 0; 0; 1; 1; 2; 2; 3; 3 |]) );
           ( "pt_deltas",
             Container.Bytes (Bp32.encode [| 1; 1; 2; 2; 3; 3; 4; 4 |]) );
         ])
  in
  let planet_metric =
    let w_up = [| 0L; 100L; 0xFFFF_FFFEL; 0xFFFF_FFFFL |]
    and w_down = [| 0xFFFF_FFFFL; 250L; 0L; 0x8000_0000L |]
    and how_up = [| 0L; 1_200_000_001L; 1_200_000_002L; 3_000_000_002L |]
    and how_down = [| 0L; 1_200_000_001L; 2_400_000_002L; 3_000_000_002L |] in
    Bytes.unsafe_to_string
      (Container.to_bytes ~magic:"OSMRSEPM" ~version:Route_pack.plain_version
         [
           ("head", Container.U32 (u32_arr [| 0; 0; 4 |]));
           ("w_up", Container.Bytes (Bp32.encode_u32 w_up));
           ("w_down", Container.Bytes (Bp32.encode_u32 w_down));
           ("how_up", Container.Bytes (Bp32.encode_u32 how_up));
           ("how_down", Container.Bytes (Bp32.encode_u32 how_down));
         ])
  in
  let planet_piece =
    Bytes.unsafe_to_string
      (Container.to_bytes ~magic:"OSMRSEPP" ~version:Route_pack.plain_version
         [
           ("head", Container.U32 (u32_arr [| 0; 0; 2; 1 |]));
           ( "rank",
             Container.Bytes
               (Bp32.encode_u32 [| 600_000_000L; 1_500_000_000L |]) );
           ("up_degree", Container.Bytes (Bp32.encode [| 1; 0 |]));
           ("up_head", Container.Bytes "\x00");
           ("e_arc", Container.Bytes (Bp32.encode [| 1 |]));
           ("e_loop", Container.Bytes (Bp32.encode [||]));
           ("e_flags", Container.Bytes (Bp32.encode [| 0 |]));
           ( "e_w:car",
             Container.Bytes (Bp32.encode_u32 [| 0xFFFF_FFFEL; 0xFFFF_FFFFL |])
           );
         ])
  in
  let roundtrip s =
    String.equal (U.repack U.Routing (U.unpack U.Routing s)) s
  in
  check "Route_unpack: Planet-scale >2^29 geometry/metric/piece round-trip"
    (roundtrip planet_geom && roundtrip planet_metric && roundtrip planet_piece)
    "";
  let bad_u32_geom =
    let b = Buffer.create 64 in
    Buffer.add_uint8 b 0;
    List.iter (Bp32.put_uleb_int b) [ 0; 1; 2; 0 ];
    List.iter (fun v -> Bp32.put_uleb_int b (Bp32.zigzag32 v)) [ 0; 0; 0; 0 ];
    Bp32.put_uleb_int b 0;
    Bp32.put_uleb128 b 0x1_0000_0000L;
    Buffer.contents b
  in
  let bad_u32_metric =
    let b = Buffer.create 64 in
    Buffer.add_uint8 b 2;
    List.iter (Bp32.put_uleb_int b) [ 0; 0; 1; 0; 0; 1 ];
    Bp32.put_uleb128 b 0x8000_0000L;
    Bp32.put_uleb_int b 0;
    Buffer.contents b
  in
  check "Route_unpack.repack: rejects >u32 edge id and >=2^31 how values"
    (refused (U.repack U.Routing) bad_u32_geom
    && refused (U.repack U.Routing) bad_u32_metric)
    "";
  (* Patch_plan.windows: float accumulation avoids 31-bit int overflow. *)
  let big_plan = Plan.create ~steps:1 [ 0; 1 ] in
  (match Plan.next big_plan with
  | Some (0, _) ->
      Plan.give big_plan 0 (fun i ->
          Some
            (Set.Patch
               { part = i; offset = 0; length = 1 lsl 29; references = [ i ] }))
  | _ -> assert false);
  let chosen =
    Plan.finish big_plan ~held:(fun _ -> true) ~whole:(fun _ -> (1 lsl 29) + 1)
  in
  let ws =
    Plan.windows ~window:(1 lsl 21) ~kept:(1 lsl 22) ~max_length:(1 lsl 29)
      ~max_gap:4096 chosen
  in
  check "Patch_plan.windows: large patch lengths do not overflow"
    (List.length chosen = 2 && List.length ws = 2)
    ""

let () =
  (match Array.to_list Sys.argv with
  | [ _; "maps"; old_file; new_file ] ->
      let dir = Filename.temp_dir "osm-ng-patch-test-" "" in
      Fun.protect ~finally:(fun () ->
          ignore (Sys.command (Printf.sprintf "rm -rf %s" (Filename.quote dir))))
      @@ fun () ->
      check_chunks old_file (read_map old_file);
      check_chunks new_file (read_map new_file);
      check_map_update "update" ~old_file ~new_file ~dir
  | [ _; "packs"; old_file; new_file ] ->
      let dir = Filename.temp_dir "osm-ng-patch-test-" "" in
      Fun.protect ~finally:(fun () ->
          ignore (Sys.command (Printf.sprintf "rm -rf %s" (Filename.quote dir))))
      @@ fun () -> check_packs ~old_file ~new_file ~dir
  | _ :: "releases" :: (_ :: _ :: _ as files) ->
      with_temp_dir (fun dir -> check_releases "releases" ~dir files)
  | _ :: "measure" :: (_ :: _ :: _ as files) -> measure files
  | _ :: files ->
      test_zlib ();
      test_patches ();
      test_index ();
      test_chain_files ();
      test_chains ();
      test_republished ();
      test_missing_reference ();
      test_box_index ();
      test_routing ();
      test_regressions ();
      List.iter
        (fun f ->
          if Sys.file_exists f then test_extract f
          else Printf.printf "SKIP %s: missing\n" f)
        files
  | [] -> ());
  if !failures > 0 then begin
    Printf.printf "%d failures\n" !failures;
    exit 1
  end
