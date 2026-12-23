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
       which only cch makes: not run by dune) *)

open Engine
open Map_format
open Osm_render
module M = Map_manifest
module U = Chunk_unpack
module P = Chunk_patch
module Set = Patch_set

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
  let differ = ref 0 and total = ref 0 and size = ref 0 in
  let one s =
    incr total;
    size := !size + String.length s;
    if Zlib_deflate.raw s <> Deflate.deflate_raw ~level:6 s then begin
      if !differ = 0 then
        Printf.printf "     first difference: %d bytes\n" (String.length s);
      incr differ
    end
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
    (Printf.sprintf "%d differ" !differ)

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

let test_index () =
  let id c = String.make 16 c in
  let items = 1300 in
  let patches =
    Array.init items (fun i ->
        if (i >= 256 && i < 512) || int 3 = 0 then None
        else Some (1 + int 5000, List.init (1 + int 8) (fun _ -> int 100_000)))
  in
  let s =
    Set.to_string ~old_identity:(id 'a') ~new_identity:(id 'b')
      ~old_runs:[ (U.Geometry, 90_000); (Labels, 10_000) ]
      ~new_runs:[ (U.Geometry, 1000); (Labels, 290); (Raw, 10) ]
      patches
  in
  let all s =
    let t = Set.read s in
    List.concat
      (List.init 6 (fun k ->
           match Set.block t k with
           | None -> []
           | Some (offset, length) ->
               if offset + length > String.length s then
                 raise (Container.Format_error "block");
               Set.read_block t k (String.sub s offset length)))
  in
  let expected =
    let at = ref 0 and l = ref [] in
    Array.iteri
      (fun i -> function
        | None -> ()
        | Some (length, references) ->
            l := (i, { Set.offset = !at; length; references }) :: !l;
            at := !at + length)
      patches;
    List.rev !l
  in
  let t = Set.read s in
  check "index: round trip"
    (all s = expected
    && Set.old_identity t = id 'a'
    && Set.new_identity t = id 'b'
    && Set.block t 1 = None
    && Set.block t 6 = None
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
  (* The head alone, as the first request may give. *)
  let head = Set.fixed + Set.head_length s in
  check "index: its head alone is read"
    (Set.patches_length (Set.read (String.sub s 0 head))
    = List.fold_left (fun n (_, (p : Set.patch)) -> n + p.length) 0 expected)
    "";
  let wrong = ref 0 in
  for _ = 1 to 20_000 do
    let m = mutate s in
    match
      survives ~what:"corrupt indexes: Format_error, little memory" ~limit:1e8
        (fun () -> all m)
    with
    | Some l when l <> expected -> incr wrong
    | _ -> ()
  done;
  check "20,000 corrupt indexes: refused, or read as they were" (!wrong = 0)
    (Printf.sprintf "%d read otherwise" !wrong);
  (* Heads with the right checksum but wrong contents. *)
  let put_head s head =
    String.sub s 0 12
    ^ (let b = Bytes.create 4 in
       Bytes.set_int32_le b 0 (Int32.of_int (String.length head));
       Bytes.to_string b)
    ^ String.sub s 16 32
    ^ Digest.string (String.sub s 16 32 ^ head)
    ^ head
  in
  let the_head = String.sub s Set.fixed (head - Set.fixed) in
  for _ = 1 to 20_000 do
    ignore
      (survives ~what:"wrong heads: Format_error, little memory" ~limit:1e8
         (fun () ->
           let t = Set.read (put_head s (mutate the_head)) in
           List.init 8 (Set.block t))
        : _ option)
  done;
  check "20,000 wrong heads" true ""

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

(* The four kinds, as routing-rs/cch/src/cells.rs writes them: of [n] vertices, the first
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
  let write magic sections =
    Bytes.to_string
      (Container.to_bytes ~magic ~version:Route_pack.cells_version sections)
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
  let part ~drop ~cell =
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
    write
      (if cell then "OSMRCELL" else "OSMRSEPP")
      (head h
      :: packed (if cell then "boundary" else "rank") (ints listed some)
      :: packed "up_degree" degree :: ("up_head", Bytes svb)
      :: packed "e_arc" e_arc
      :: packed "e_loop" (ints loops (fun () -> int n))
      :: packed "e_flags" (ints ne (fun () -> int 4))
      :: List.map
           (fun name -> packed ("e_w:" ^ name) (ints (2 * ne) some))
           [ "car"; "foot" ])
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
  ( [
      geometry; part ~drop:false ~cell:false; metric; part ~drop:false ~cell:true;
    ],
    part ~drop:true ~cell:true )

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
  items : int;
  item : int -> U.kind * string;
  hash_of : int -> string;
}

let build_of_map map =
  let chunks = Array.length map.m.chunks and pages = map.m.paging.pages in
  {
    id = map.identity;
    named = map.m.data;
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
  let base = Filename.remove_extension file in
  let index =
    if Array.length m.c_pages = 0 then "" else read_file (base ^ ".rcellsidx")
  in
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
         (fun k -> read_file (Parts.part_url (base ^ ".rchunks") k)))
  in
  let chunks = Route_pack.chunk_count m in
  let meta i = Option.get (Route_pack.chunk_meta m i) in
  {
    id = digest s;
    named =
      Set.undated
        ~data:(Filename.basename base ^ ".rchunks")
        ~identity:(digest s);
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

(* The update of a client that holds all of [old], from the files alone. *)
let check_update ?(once = false) name ~old ~map ~write =
  let r : Patch_build.result = write () in
  let index = read_file r.index_file and patches = read_file r.patches_file in
  Config.set_domains 4;
  let r4 = write () in
  Config.set_domains 1;
  check
    (name ^ ": the same files with 4 domains")
    (r4 = r
    && read_file r.index_file = index
    && read_file r.patches_file = patches)
    "";
  check
    (name ^ ": the names of the files")
    (Filename.basename r.index_file
     = Set.index_name ~data:map.named ~old_identity:old.id
    && Filename.basename r.patches_file
       = Set.patches_name ~data:map.named ~old_identity:old.id)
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
  let made = ref 0 and bad = ref 0 and unchanged = ref 0 in
  let refused = ref 0 and same = ref 0 in
  for k = 0 to (items - 1) / Set.block_items do
    match Set.block t k with
    | None -> ()
    | Some (offset, length) ->
        List.iter
          (fun (i, (p : Set.patch)) ->
            incr made;
            if Hashtbl.mem held (hash i) then incr unchanged;
            let kind = Option.get (Set.kind t i) in
            let references =
              List.map
                (fun j ->
                  let k, s = old.item j in
                  if Set.old_kind t j <> Some k then incr bad;
                  unpack k s)
                p.references
            in
            let patch = String.sub patches p.offset p.length in
            if digest (U.repack kind (apply ~references patch)) <> hash i then
              incr bad;
            for _ = 1 to 3 do
              match
                survives ~what:(name ^ ": corrupt patches: Format_error")
                  ~limit:5e8 (fun () ->
                    U.repack kind (apply ~references (mutate patch)))
              with
              | None -> incr refused
              | Some s -> if digest s = hash i then incr same else incr refused
            done)
          (Set.read_block t k (String.sub index offset length))
  done;
  let changed = ref 0 and seen = Hashtbl.create 1000 in
  for i = 0 to items - 1 do
    if not (Hashtbl.mem held (hash i) || (once && Hashtbl.mem seen (hash i)))
    then incr changed;
    Hashtbl.replace seen (hash i) ()
  done;
  let all = Patch_build.total r in
  check
    (Printf.sprintf
       "%s: %d patches of %d changed items give their bytes: %d kB for %d, %d \
        items left (%d kB)"
       name !made !changed (all.patch_bytes / 1000) (all.whole_bytes / 1000)
       all.left (all.left_bytes / 1000))
    (!bad = 0 && !unchanged = 0 && !made = all.patches && !made > 0
    && !made + all.left = !changed
    && all.patch_bytes = String.length patches)
    (Printf.sprintf "%d bad, %d of unchanged items" !bad !unchanged);
  check
    (Printf.sprintf "%s: %d corrupt patches refused, %d harmless" name !refused
       !same)
    true ""

let refuses_itself name write =
  check
    (name ^ ": no patches from a build to itself")
    (match write () with
    | (_ : Patch_build.result) -> false
    | exception Failure _ -> true)
    ""

let check_map_update name ~old_file ~new_file ~dir =
  let write old_file () =
    Map_patch.write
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
  let write a b () =
    Route_patch.write ~old:(Route_patch.read_pack a) (Route_patch.read_pack b)
      ~dir
  in
  check_update ~once:true "old to new" ~old ~map
    ~write:(write old_file new_file);
  check_update ~once:true "new to old" ~old:map ~map:old
    ~write:(write new_file old_file);
  refuses_itself "new pack" (write new_file new_file)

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
  check_map_update (name ^ ", 32 to 20 kB") ~old_file ~new_file:other ~dir:work;
  check_map_update (name ^ ", 20 to 32 kB") ~old_file:other ~new_file:old_file
    ~dir:work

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
  | _ :: files ->
      test_zlib ();
      test_patches ();
      test_index ();
      test_routing ();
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
