(* Round trip, parallelism, error handling and order checking of the PBF
   reader, on synthetic files written by Pbf_encoder, and domains:1 against
   domains:4 on the real extracts in data/ when present. *)

open Osm_pbf
module E = Pbf_encoder
module G = QCheck.Gen

(* ------------------------------------------------------------------------ *)
(* Decoded blocks as lists of elements, in file order. *)

let a1 = Bigarray.Array1.get

let tags_of (b : Block.t) (t : Block.tags) i =
  let o = Int32.to_int (a1 t.offsets i) in
  List.init
    (Int32.to_int (a1 t.offsets (i + 1)) - o)
    (fun j ->
      ( Block.string b (Int32.to_int (a1 t.keys (o + j))),
        Block.string b (Int32.to_int (a1 t.values (o + j))) ))

let slice offsets i f =
  let o = Int32.to_int (a1 offsets i) in
  List.init (Int32.to_int (a1 offsets (i + 1)) - o) (fun j -> f (o + j))

let element (b : Block.t) (kind : Block.kind) i : E.element =
  match kind with
  | Node ->
      let n = b.nodes in
      N
        ( Int64.to_int (a1 n.ids i),
          Int32.to_int (a1 n.lons i),
          Int32.to_int (a1 n.lats i),
          tags_of b n.tags i )
  | Way ->
      let w = b.ways in
      W
        ( Int64.to_int (a1 w.ids i),
          slice w.ref_offsets i (fun k -> Int64.to_int (a1 w.refs k)),
          tags_of b w.tags i )
  | Relation ->
      let r = b.relations in
      R
        ( Int64.to_int (a1 r.ids i),
          slice r.member_offsets i (fun k ->
              ( a1 r.member_types k,
                Int64.to_int (a1 r.member_ids k),
                Block.string b (Int32.to_int (a1 r.member_roles k)) )),
          tags_of b r.tags i )

let elements (b : Block.t) =
  Array.to_list b.segments
  |> List.concat_map (fun (s : Block.segment) ->
      List.init s.count (fun j -> element b s.kind (s.first + j)))

let kind_of_element : E.element -> Block.kind = function
  | N _ -> Node
  | W _ -> Way
  | R _ -> Relation

(* Segments: maximal runs, covering each kind's columns in order. *)
let segments_ok (b : Block.t) =
  let next = Hashtbl.create 3 in
  let ok = ref true and prev = ref None in
  Array.iter
    (fun (s : Block.segment) ->
      let expected_first =
        Option.value ~default:0 (Hashtbl.find_opt next s.kind)
      in
      if s.first <> expected_first || s.count <= 0 || !prev = Some s.kind then
        ok := false;
      Hashtbl.replace next s.kind (s.first + s.count);
      prev := Some s.kind)
    b.segments;
  let total k = Option.value ~default:0 (Hashtbl.find_opt next k) in
  !ok
  && total Node = Block.node_count b
  && total Way = Block.way_count b
  && total Relation = Block.relation_count b

(* ------------------------------------------------------------------------ *)
(* Reading *)

let temp_file contents =
  let path = Filename.temp_file "pbf_test" ".osm.pbf" in
  E.write_file path contents;
  path

let read_blocks ?window ~domains path =
  Reader.with_file path (fun r ->
      let l = ref [] in
      Reader.iter ~domains ?window r (fun b -> l := b :: !l);
      (Reader.header r, List.rev !l))

(* Outcome of reading a file: the blocks, or the exception raised and the
   number of blocks delivered before it. *)
type outcome = Blocks of Block.t list | Failed of string * int

let outcome ?window ~domains path =
  let n = ref [] in
  match
    Reader.with_file path (fun r ->
        Reader.iter ~domains ?window r (fun b -> n := b :: !n))
  with
  | () -> Blocks (List.rev !n)
  | exception Wire.Malformed m -> Failed ("Malformed: " ^ m, List.length !n)
  | exception Wire.Unsupported m -> Failed ("Unsupported: " ^ m, List.length !n)

(* ------------------------------------------------------------------------ *)
(* Generators *)

let gen_block = Pbf_gen.block ()
let gen_file = G.list_size (G.int_range 0 12) gen_block

let print_file blocks =
  Printf.sprintf "%d blocks: %s" (List.length blocks)
    (String.concat "; "
       (List.map
          (fun (b : E.block) ->
            Printf.sprintf "g=%d off=%d,%d groups=%d" b.granularity b.lat_offset
              b.lon_offset (List.length b.groups))
          blocks))

let arb_file = QCheck.make ~print:print_file gen_file

(* ------------------------------------------------------------------------ *)
(* Properties *)

let check_blocks model blocks =
  List.length model = List.length blocks
  && List.for_all2
       (fun m b -> elements b = E.expected m && segments_ok b)
       model blocks

let roundtrip_block =
  QCheck.Test.make ~name:"Block.decode (encode_block x) = x" ~count:500
    (QCheck.make ~print:(fun b -> print_file [ b ]) gen_block)
    (fun blk ->
      let b = Block.decode (E.encode_block blk) in
      elements b = E.expected blk
      && segments_ok b
      && List.map kind_of_element (elements b)
         = List.map kind_of_element (E.expected blk))

let roundtrip_file =
  QCheck.Test.make
    ~name:"read (encode_file x) = x, domains 1, 2 and 4 identical" ~count:150
    arb_file (fun model ->
      let path = temp_file (E.encode_file model) in
      Fun.protect
        ~finally:(fun () -> Sys.remove path)
        (fun () ->
          let h, b1 = read_blocks ~domains:1 path in
          let _, b2 = read_blocks ~domains:2 ~window:1 path in
          let _, b4 = read_blocks ~domains:4 ~window:3 path in
          h.required_features = E.default_header.required
          && Header.sorted_type_then_id h
          && h.bbox
             = Some
                 {
                   left = -1_800_000_000;
                   right = 1_800_000_000;
                   top = 900_000_000;
                   bottom = -900_000_000;
                 }
          && h.writing_program = Some "pbf_encoder"
          && check_blocks model b1 && b1 = b2 && b1 = b4))

(* Mutated input: only the library's exceptions may escape. *)
let mutate =
  let open G in
  let* s = gen_block >|= E.encode_block in
  let n = String.length s in
  if n = 0 then return s
  else
    oneof_weighted
      [
        (2, int_range 0 (n - 1) >|= fun k -> String.sub s 0 k);
        ( 5,
          list_size (int_range 1 4)
            (pair (int_range 0 (n - 1)) (int_range 0 255))
          >|= fun l ->
          let b = Bytes.of_string s in
          List.iter (fun (i, c) -> Bytes.set b i (Char.chr c)) l;
          Bytes.to_string b );
        ( 1,
          pair (int_range 0 n) (string_size ~gen:char (int_range 1 4))
          >|= fun (i, ins) -> String.sub s 0 i ^ ins ^ String.sub s i (n - i) );
      ]

let fuzz_block =
  QCheck.Test.make
    ~name:"Block.decode on mutated input raises only Malformed/Unsupported"
    ~count:3000 (QCheck.make mutate) (fun s ->
      match Block.decode s with
      | _ -> true
      | exception (Wire.Malformed _ | Wire.Unsupported _) -> true
      | exception e ->
          (* Report where the unexpected exception comes from. *)
          QCheck.Test.fail_reportf "%s\n%s\ninput: %S" (Printexc.to_string e)
            (Printexc.get_backtrace ())
            s)

let mutate_file =
  let open G in
  let* model = list_size (int_range 1 6) gen_block in
  let s = E.encode_file model in
  let n = String.length s in
  oneof_weighted
    [
      (1, int_range 0 (n - 1) >|= fun k -> String.sub s 0 k);
      ( 4,
        list_size (int_range 1 3) (pair (int_range 0 (n - 1)) (int_range 0 255))
        >|= fun l ->
        let b = Bytes.of_string s in
        List.iter (fun (i, c) -> Bytes.set b i (Char.chr c)) l;
        Bytes.to_string b );
    ]

let same_outcome a b =
  match (a, b) with
  | Blocks x, Blocks y -> x = y
  | Failed (m, n), Failed (m', n') -> m = m' && n = n'
  | _ -> false

let fuzz_file =
  QCheck.Test.make
    ~name:
      "mutated files: same outcome (blocks or first error) with 1 and 4 domains"
    ~count:300 (QCheck.make mutate_file) (fun s ->
      let path = temp_file s in
      Fun.protect
        ~finally:(fun () -> Sys.remove path)
        (fun () ->
          let o1 =
            try outcome ~domains:1 path
            with Wire.Malformed m -> Failed ("open: " ^ m, 0)
          in
          let o4 =
            try outcome ~domains:4 ~window:2 path
            with Wire.Malformed m -> Failed ("open: " ^ m, 0)
          in
          same_outcome o1 o4))

(* ------------------------------------------------------------------------ *)
(* Hand-written cases *)

let failures = ref 0

let check name cond =
  if not cond then begin
    incr failures;
    Printf.printf "FAIL: %s\n%!" name
  end
  else Printf.printf "ok: %s\n%!" name

let simple ?(compression = E.Zlib) groups =
  {
    E.granularity = 100;
    lat_offset = 0;
    lon_offset = 0;
    groups;
    metadata = false;
    compression;
  }

let node id = { E.nid = id; lat = id mod 1000; lon = -(id mod 777); ntags = [] }
let dense ids = E.Dense (List.map node ids)

let ways ids =
  E.Ways (List.map (fun id -> { E.wid = id; refs = [ 1; 2 ]; wtags = [] }) ids)

let relations ids =
  E.Relations
    (List.map (fun id -> { E.rid = id; members = []; rtags = [] }) ids)

let blocks_file n =
  List.init n (fun i -> simple [ dense [ (2 * i) + 1; (2 * i) + 2 ] ])

let frames model =
  List.map
    (fun blk ->
      E.frame "OSMData"
        (E.blob ~compression:blk.E.compression (E.encode_block blk)))
    model

let header_frame =
  E.frame "OSMHeader" (E.blob (E.encode_header E.default_header))

let starts_with ~prefix s =
  String.length s >= String.length prefix
  && String.sub s 0 (String.length prefix) = prefix

let contains ~sub s =
  let n = String.length sub in
  let rec go i =
    i + n <= String.length s && (String.sub s i n = sub || go (i + 1))
  in
  go 0

let with_temp contents f =
  let path = temp_file contents in
  Fun.protect ~finally:(fun () -> Sys.remove path) (fun () -> f path)

let for_domains f =
  List.iter f [ (1, None); (4, Some 2); (4, None); (3, Some 1) ]

let test_errors () =
  (* A corrupt blob (bad zlib) in the middle: blocks before it are
     delivered, then the error, whatever the parallelism. *)
  let fr = frames (blocks_file 10) in
  let bad = E.frame "OSMData" (E.blob_with_field 3 "this is not zlib") in
  let contents =
    String.concat ""
      ((header_frame :: List.filteri (fun i _ -> i < 5) fr)
      @ (bad :: List.filteri (fun i _ -> i > 5) fr))
  in
  with_temp contents (fun path ->
      for_domains (fun (domains, window) ->
          match outcome ~domains ?window path with
          | Failed (m, n) ->
              check
                (Printf.sprintf "corrupt zlib blob, domains %d: %s" domains m)
                (n = 5 && starts_with ~prefix:"Malformed: blob 5 at offset" m)
          | Blocks _ -> check "corrupt zlib blob detected" false));
  (* A block that inflates but does not decode: coordinate not
     representable at 1e-7 degrees. *)
  let bad_coord =
    {
      (simple [ E.Nodes [ { (node 100) with lat = 1 } ] ]) with
      granularity = 1;
    }
  in
  with_temp
    (String.concat ""
       (header_frame :: frames (blocks_file 3 @ [ bad_coord ] @ blocks_file 3)))
    (fun path ->
      for_domains (fun (domains, window) ->
          match outcome ~domains ?window path with
          | Failed (m, n) ->
              check
                (Printf.sprintf "non-representable coordinate, domains %d: %s"
                   domains m)
                (n = 3 && contains ~sub:"not a multiple of 1e-7" m)
          | Blocks _ -> check "non-representable coordinate detected" false));
  (* Truncated file, in the middle of blob 7. *)
  let full = String.concat "" (header_frame :: fr) in
  let cut =
    String.length
      (String.concat "" (header_frame :: List.filteri (fun i _ -> i < 7) fr))
    + 10
  in
  with_temp (String.sub full 0 cut) (fun path ->
      for_domains (fun (domains, window) ->
          match outcome ~domains ?window path with
          | Failed (m, n) ->
              check
                (Printf.sprintf "truncated file, domains %d: %s" domains m)
                (n = 7 && contains ~sub:"truncated" m)
          | Blocks _ -> check "truncated file detected" false));
  (* The consumer raises: the exception propagates, workers are joined. *)
  with_temp full (fun path ->
      for_domains (fun (domains, window) ->
          let n = ref 0 in
          match
            Reader.with_file path (fun r ->
                Reader.iter ~domains ?window r (fun _ ->
                    incr n;
                    if !n = 3 then raise Exit))
          with
          | () -> check "consumer exception propagated" false
          | exception Exit ->
              check
                (Printf.sprintf "consumer exception, domains %d" domains)
                (!n = 3)));
  (* lzma blob. *)
  let lzma = E.frame "OSMData" (E.blob_with_field 4 "whatever") in
  with_temp (header_frame ^ lzma) (fun path ->
      match outcome ~domains:1 path with
      | Failed (m, 0) ->
          check ("lzma blob: " ^ m) (starts_with ~prefix:"Unsupported: lzma" m)
      | _ -> check "lzma blob rejected" false);
  (* Unknown blob types are skipped. *)
  with_temp
    (String.concat ""
       ([ header_frame; E.frame "Other" "xyz" ] @ fr @ [ E.frame "Other" "" ]))
    (fun path ->
      match outcome ~domains:4 path with
      | Blocks l -> check "unknown blob types skipped" (List.length l = 10)
      | Failed (m, _) -> check ("unknown blob types skipped: " ^ m) false);
  (* Unsupported required feature. *)
  let history =
    E.encode_file
      ~header:
        {
          E.default_header with
          required = [ "OsmSchema-V0.6"; "HistoricalInformation" ];
        }
      []
  in
  with_temp history (fun path ->
      match Reader.open_file path with
      | _ -> check "HistoricalInformation rejected" false
      | exception Wire.Unsupported m ->
          check
            ("HistoricalInformation rejected: " ^ m)
            (contains ~sub:"HistoricalInformation" m));
  (* First blob is not a header. *)
  with_temp (String.concat "" fr) (fun path ->
      match Reader.open_file path with
      | _ -> check "missing header rejected" false
      | exception Wire.Malformed m ->
          check ("missing header rejected: " ^ m) true);
  (* Empty file. *)
  with_temp "" (fun path ->
      match Reader.open_file path with
      | _ -> check "empty file rejected" false
      | exception Wire.Malformed m -> check ("empty file rejected: " ^ m) true);
  (* Coordinates out of the int32 range. *)
  (match
     Block.decode
       (E.encode_block
          (simple [ dense [ 1 ]; E.Nodes [ { (node 2) with lon = 1 lsl 31 } ] ]))
   with
  | _ -> check "coordinate out of int32 rejected" false
  | exception Wire.Malformed m ->
      check ("coordinate out of int32 rejected: " ^ m) true);
  (* Index 0 of the string table is the empty string, and is a valid
     role. *)
  let b =
    Block.decode
      (E.encode_block
         (simple
            [
              E.Relations
                [
                  {
                    E.rid = 1;
                    members = [ { mtype = 1; mref = 5; role = "" } ];
                    rtags = [];
                  };
                ];
            ]))
  in
  check "empty role is string 0"
    (Block.string b 0 = "" && a1 b.relations.member_roles 0 = 0l)

let order_of model =
  with_temp (E.encode_file model) (fun path ->
      let o = Order.create () in
      Reader.with_file path (fun r -> Reader.iter ~domains:2 r (Order.add o));
      Option.map Order.to_string (Order.violation o))

let test_order () =
  check "order: sorted file"
    (order_of
       [
         simple [ dense [ 1; 2; 3 ] ];
         simple [ dense [ 7 ]; ways [ 1; 9 ] ];
         simple [ relations [ 1; 2 ] ];
       ]
    = None);
  check "order: node after way"
    (order_of
       [
         simple [ dense [ 1; 2; 3 ] ];
         simple [ ways [ 10 ] ];
         simple [ dense [ 4 ] ];
       ]
    = Some "block 2: node 4 after way 10");
  check "order: duplicate id"
    (order_of [ simple [ dense [ 1; 2; 2 ] ] ]
    = Some "block 0: node 2 after node 2");
  check "order: decreasing ids across blocks"
    (order_of [ simple [ ways [ 5; 6 ] ]; simple [ ways [ 4 ] ] ]
    = Some "block 1: way 4 after way 6");
  check "order: ways group before nodes group in one block"
    (order_of [ simple [ ways [ 5 ]; dense [ 1 ] ] ]
    = Some "block 0: node 1 after way 5");
  check "order: way after relation"
    (order_of [ simple [ relations [ 1 ]; ways [ 2 ] ] ]
    = Some "block 0: way 2 after relation 1");
  check "order: negative ids increasing"
    (order_of [ simple [ dense [ -5; -3; 2 ] ] ] = None);
  check "order: first violation kept"
    (order_of [ simple [ dense [ 3; 1 ] ]; simple [ dense [ 0 ] ] ]
    = Some "block 0: node 1 after node 3")

(* Real extracts: domains 1 and 4 give identical blocks. *)
let test_real_files () =
  List.iter
    (fun name ->
      let path = Filename.concat "../../data" name in
      if not (Sys.file_exists path) then
        Printf.printf "SKIP: %s not found (domains 1 vs 4 comparison)\n%!" name
      else begin
        let h1, b1 = read_blocks ~domains:1 path in
        let h4, b4 = read_blocks ~domains:4 ~window:3 path in
        check
          (Printf.sprintf "%s: %d blocks, domains 1 and 4 identical" name
             (List.length b1))
          (h1 = h4 && b1 = b4 && b1 <> [] && List.for_all segments_ok b1)
      end)
    [ "monaco-latest.osm.pbf"; "liechtenstein-latest.osm.pbf" ]

let () =
  Printexc.record_backtrace true;
  test_errors ();
  test_order ();
  test_real_files ();
  let qcheck =
    QCheck_base_runner.run_tests ~verbose:true
      [ roundtrip_block; roundtrip_file; fuzz_block; fuzz_file ]
  in
  if !failures > 0 || qcheck <> 0 then begin
    Printf.printf "test_pbf: %d failure(s)\n"
      (!failures + if qcheck <> 0 then 1 else 0);
    exit 1
  end
  else print_endline "test_pbf: all checks passed"
