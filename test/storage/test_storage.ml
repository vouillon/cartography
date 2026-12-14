(* Tests of stored tables: encodings round-trip, tables round-trip through a
   database (every type, nulls, nested lists, empty tables, row-group
   boundaries), declared properties verified on write, queries over stored
   tables equal to the same queries in memory, corrupted files rejected with
   Storage_error. *)

open Engine
module G = QCheck.Gen
module S = Engine_storage
module A = Bigarray.Array1
module B = Engine_buffer

(* ---- Temporary directories ---- *)

let rec remove path =
  match (Unix.lstat path).st_kind with
  | Unix.S_DIR ->
      Array.iter (fun f -> remove (Filename.concat path f)) (Sys.readdir path);
      Unix.rmdir path
  | _ -> Sys.remove path
  | exception Unix.Unix_error _ -> ()

let counter = ref 0

let with_dir f =
  incr counter;
  let dir =
    Filename.concat
      (Filename.get_temp_dir_name ())
      (Printf.sprintf "osmng-test-%d-%d" (Unix.getpid ()) !counter)
  in
  remove dir;
  Fun.protect ~finally:(fun () -> remove dir) (fun () -> f dir)

(* ---- Rows ---- *)

let show_rows rows =
  String.concat "\n"
    (List.map
       (fun r -> "  [" ^ String.concat "; " (List.map Value.to_string r) ^ "]")
       rows)

let same_rows a b =
  List.length a = List.length b
  && List.for_all2 (fun r s -> List.compare Value.compare r s = 0) a b

let check_rows ~name expected actual =
  same_rows expected actual
  || QCheck.Test.fail_reportf "%s:\nexpected\n%s\ngot\n%s" name
       (show_rows expected) (show_rows actual)

let sort_rows rows = List.sort (List.compare Value.compare) rows

(* ---- Codec kernels ---- *)

let gen_int64 =
  G.(
    oneof_weighted
      [
        (3, map Int64.of_int (int_range (-5) 5));
        (2, return Int64.min_int);
        (2, return Int64.max_int);
        (2, return (Int64.of_int min_int));
        (2, return (Int64.of_int max_int));
        (3, map Int64.of_int int);
        (3, int64);
      ])

let gen_int64s =
  G.(
    oneof
      [
        list_size (int_range 0 200) gen_int64;
        (* Slowly increasing, as ids. *)
        map
          (fun (start, steps) ->
            List.rev
              (List.fold_left
                 (fun acc d -> Int64.add (List.hd acc) (Int64.of_int d) :: acc)
                 [ start ] steps))
          (pair gen_int64 (list_size (int_range 0 200) (int_range 0 1000)));
        map
          (fun (v, n) -> List.init n (fun _ -> v))
          (pair gen_int64 (int_range 0 100));
      ])

let to_buffer l =
  let a = Array.of_list l in
  B.init B.int64 (Array.length a) (fun i -> a.(i))

let codec_test =
  QCheck.Test.make ~name:"codec: pack/unpack and delta round-trip, any width"
    ~count:500
    (QCheck.make
       G.(pair gen_int64s (int_range 0 64))
       ~print:(fun (l, w) ->
         Printf.sprintf "width %d: [%s]" w
           (String.concat "; " (List.map Int64.to_string l))))
    (fun (l, width) ->
      let x = to_buffer l in
      let n = A.dim x in
      let m = S.Codec.packed_words ~len:n ~width:64 + 2 in
      let words = B.create B.int64 m in
      let out = B.create B.int64 n in
      let ok = ref true in
      (* Frame of reference with the minimal width, and with any larger one. *)
      if n > 0 then begin
        let mn, mx = S.Codec.min_max x ~pos:0 ~len:n in
        let w = max width (S.Codec.bit_width (Int64.sub mx mn)) in
        S.Codec.pack x ~pos:0 ~len:n ~base:mn ~width:w words ~dst:1;
        S.Codec.unpack words ~pos:1 ~width:w ~base:mn out ~dst:0 ~len:n;
        for i = 0 to n - 1 do
          if A.get out i <> A.get x i then ok := false
        done
      end;
      if n >= 2 then begin
        let dmn, dmx = S.Codec.delta_min_max x ~pos:0 ~len:n in
        let w = max width (S.Codec.bit_width (Int64.sub dmx dmn)) in
        S.Codec.pack_deltas x ~pos:0 ~len:n ~base:dmn ~width:w words ~dst:0;
        A.set out 0 (A.get x 0);
        S.Codec.unpack words ~pos:0 ~width:w ~base:dmn out ~dst:1 ~len:(n - 1);
        S.Codec.prefix_sum out ~pos:0 ~len:n;
        for i = 0 to n - 1 do
          if A.get out i <> A.get x i then ok := false
        done
      end;
      !ok)

(* Pages of integers: each class of values is chosen to make one encoding the
   cheapest, which the test checks (the encoding is the third word of the
   page, after the row and null counts), along with the round trip. *)
let gen_page_case =
  let open G in
  let n = int_range 300 2000 in
  oneof
    [
      map
        (fun l -> (0L, l))
        ( list_size n gen_int64 >>= fun l ->
          return (l @ [ Int64.min_int; Int64.max_int ]) );
      map
        (fun l -> (1L, l))
        (list_size n (map Int64.of_int (int_range (-500) 500)));
      map
        (fun (start, steps) ->
          ( 2L,
            List.rev
              (List.fold_left
                 (fun acc d -> Int64.add (List.hd acc) (Int64.of_int d) :: acc)
                 [ start ] steps) ))
        (pair gen_int64 (list_size n (int_range 1 1000)));
      map
        (fun runs ->
          ( 3L,
            List.concat_map
              (fun (v, k) -> List.init k (fun _ -> Int64.of_int v))
              (List.sort compare runs) ))
        (list_size (int_range 100 600)
           (pair (int_range 0 1_000_000_000) (int_range 3 9)));
    ]

let page_test =
  QCheck.Test.make ~name:"page: every integer encoding chosen and round-tripped"
    ~count:200
    (QCheck.make gen_page_case ~print:(fun (e, l) ->
         Printf.sprintf "encoding %Ld, %d values" e (List.length l)))
    (fun (encoding, l) ->
      let x = to_buffer l in
      let c = Engine_core.Column.of_ints x in
      let w = S.Words.create () in
      S.Page.encode w c;
      let words = S.Words.buffer w in
      let d =
        S.Page.decode Engine_core.Type.Int
          ~dict:(Engine_core.Dict.create ())
          words ~pos:0 ~len:(S.Words.length w) ~rows:(A.dim x)
      in
      let same = ref true in
      for i = 0 to A.dim x - 1 do
        if
          Int64.of_int (Engine_core.Column.get d i)
          <> Int64.of_int (Int64.to_int (A.get x i))
        then same := false
      done;
      (match Engine_core.Column.data d with
      | Engine_core.Column.Ints y ->
          for i = 0 to A.dim x - 1 do
            if A.get y i <> A.get x i then same := false
          done
      | Engine_core.Column.Ints32 y ->
          for i = 0 to A.dim x - 1 do
            if Int64.of_int32 (A.get y i) <> A.get x i then same := false
          done);
      (!same || QCheck.Test.fail_report "values differ")
      && (A.get words 2 = encoding
         || QCheck.Test.fail_reportf "encoding %Ld chosen" (A.get words 2)))

(* ---- Test table: every type ---- *)

module T = struct
  let def = Table.define "t"
  let i = Table.int def "i"
  let s = Table.string def "s"
  let f = Table.float def "f"
  let b = Table.bool def "b"
  let l = Table.list def Type.int "l"
  let sl = Table.list def Type.string "sl"
  let ill = Table.list def (Type.list Type.int) "ill"
end

let rec of_value : type a. a Type.t -> Value.t -> a =
 fun ty v ->
  match (ty, v) with
  | Engine_core.Type.Int, Value.Int x -> x
  | Engine_core.Type.Float, Value.Float x -> x
  | Engine_core.Type.Bool, Value.Bool x -> x
  | Engine_core.Type.String, Value.String x -> x
  | Engine_core.Type.List t, Value.List l -> List.map (of_value t) l
  | _ -> invalid_arg "of_value"

let values_of (type a) (e : a E.t) (ty : a Type.t) k rows =
  Table.values_opt e
    (List.map
       (fun r ->
         match List.nth r k with
         | Value.Null -> None
         | v -> Some (of_value ty v))
       rows)

let build ?sorted_by ?unique rows =
  Table.build ?sorted_by ?unique T.def
    [
      values_of T.i Type.int 0 rows;
      values_of T.s Type.string 1 rows;
      values_of T.f Type.float 2 rows;
      values_of T.b Type.bool 3 rows;
      values_of T.l (Type.list Type.int) 4 rows;
      values_of T.sl (Type.list Type.string) 5 rows;
      values_of T.ill (Type.list (Type.list Type.int)) 6 rows;
    ]

let nullable g = G.(oneof_weighted [ (1, return Value.Null); (5, g) ])
let int_v g = G.map (fun i -> Value.Int i) g
let list_v g = G.map (fun l -> Value.List l) (G.list_size (G.int_range 0 4) g)

let gen_i =
  int_v
    G.(
      oneof_weighted
        [
          (5, int_range (-3) 3);
          (1, return min_int);
          (1, return max_int);
          (2, int);
        ])

let gen_str =
  G.(
    map
      (fun s -> Value.String s)
      (oneof_weighted
         [
           (4, oneof_list [ "highway"; "name"; ""; "x"; "caf\xc3\xa9" ]);
           (1, string_size (int_range 0 5));
         ]))

let gen_f =
  G.(
    map
      (fun x -> Value.Float x)
      (oneof_list [ 0.5; -1.; nan; infinity; 0.; -0.; 1e300 ]))

let gen_b = G.map (fun b -> Value.Bool b) G.bool

let gen_row =
  G.flatten_list
    [
      nullable gen_i;
      nullable gen_str;
      nullable gen_f;
      nullable gen_b;
      nullable (list_v (int_v G.(int_range (-2) 1000)));
      nullable (list_v gen_str);
      nullable (list_v (list_v (int_v G.(int_range 0 3))));
    ]

let gen_rows =
  G.(
    list_size
      (oneof_weighted
         [
           (1, return 0);
           (1, return 1);
           (4, int_range 2 30);
           (2, int_range 31 150);
         ])
      gen_row)

let gen_rgs = G.oneof_list [ 1; 2; 3; 7; 64; 65_536 ]

(* Splits a table into chunks of random sizes, as columns. *)
let chunks_of sizes (table : Table.t) =
  let rows = Table.to_rows table in
  let rec go rows sizes acc =
    match (rows, sizes) with
    | [], _ -> List.rev acc
    | _, [] -> List.rev (rows :: acc)
    | _, n :: ns ->
        let chunk = List.filteri (fun i _ -> i < n) rows in
        let rest = List.filteri (fun i _ -> i >= n) rows in
        go rest ns (chunk :: acc)
  in
  go rows sizes []

let write_rows ?sorted_by ?unique ?row_group_size db name chunks =
  let w = Db.Writer.create ?sorted_by ?unique ?row_group_size db name T.def in
  List.iter
    (fun rows ->
      let t = build rows in
      Q.iter_batches (fun b -> Db.Writer.add_batch w b) (Q.scan t))
    chunks;
  Db.Writer.commit w

let print_case (rows, rgs, _) =
  Printf.sprintf "row groups of %d\n%s" rgs (show_rows rows)

let gen_case =
  G.(triple gen_rows gen_rgs (list_size (int_range 0 5) (int_range 0 40)))

let roundtrip_test =
  QCheck.Test.make ~name:"db: tables round-trip (every type, nulls, row groups)"
    ~count:200 (QCheck.make gen_case ~print:print_case)
    (fun (rows, rgs, sizes) ->
      with_dir (fun dir ->
          let db = Db.create dir in
          let chunks = chunks_of sizes (build rows) in
          write_rows ~row_group_size:rgs db "x/t" chunks;
          (* Read back through a fresh handle, as another process would. *)
          let db = Db.open_ dir in
          let t = Db.table db "x/t" ~def:T.def in
          let untyped = Db.table db "x/t" in
          check_rows ~name:"bound" rows (Table.to_rows t)
          && check_rows ~name:"scan" rows (Q.to_rows ~batch_size:5 (Q.scan t))
          && check_rows ~name:"untyped" rows (Table.to_rows untyped)
          && Table.length t = List.length rows
          && (Db.info db "x/t").row_groups = (List.length rows + rgs - 1) / rgs))

(* ---- Declared properties, verified on write ---- *)

let sorted_rows rows =
  List.stable_sort (fun a b -> Value.compare (List.nth a 0) (List.nth b 0)) rows

let order_test =
  QCheck.Test.make
    ~name:"db: declared order and keys verified on write, across chunks"
    ~count:200 (QCheck.make gen_case ~print:print_case)
    (fun (rows, rgs, sizes) ->
      with_dir (fun dir ->
          let db = Db.create dir in
          let keys = List.map (fun r -> List.nth r 0) rows in
          let is_sorted =
            let rec go = function
              | a :: (b :: _ as r) -> Value.compare a b <= 0 && go r
              | _ -> true
            in
            go keys
          in
          let is_unique =
            List.length (List.sort_uniq Value.compare keys) = List.length keys
          in
          let outcome f =
            match f () with () -> true | exception Storage_error _ -> false
          in
          let sorted =
            outcome (fun () ->
                write_rows ~sorted_by:[ T.i ] ~row_group_size:rgs db "s"
                  (chunks_of sizes (build rows)))
          in
          let unique =
            outcome (fun () ->
                write_rows ~unique:[ T.i ] ~row_group_size:rgs db "u"
                  (chunks_of sizes (build rows)))
          in
          let sorted_rows = sorted_rows rows in
          let both =
            outcome (fun () ->
                write_rows ~sorted_by:[ T.i; T.s ] ~unique:[ T.i ]
                  ~row_group_size:rgs db "b"
                  (chunks_of sizes (build sorted_rows)))
          in
          (sorted = is_sorted
          || QCheck.Test.fail_reportf "sorted: verified %b, actual %b" sorted
               is_sorted)
          && (unique = is_unique
             || QCheck.Test.fail_reportf "unique: verified %b, actual %b" unique
                  is_unique)
          && (both = is_unique
             || QCheck.Test.fail_reportf "sorted+unique: verified %b, actual %b"
                  both is_unique)
          (* A failed write leaves nothing behind. *)
          && Db.mem db "s" = sorted
          && Db.mem db "u" = unique
          && Sys.readdir (Filename.concat dir ".tmp") = [||]))

(* ---- Queries over stored tables = the same queries in memory ---- *)

module U = struct
  let def = Table.define "u"
  let k = Table.int def "k"
  let s = Table.string def "s"
  let v = Table.int def "v"
end

let gen_u_rows =
  G.(
    list_size (int_range 0 60)
      (triple
         (oneof_weighted
            [ (1, return None); (6, map Option.some (int_range 0 5)) ])
         (oneof_weighted
            [
              (1, return None);
              (6, map Option.some (oneof_list [ "highway"; "name"; "x"; "" ]));
            ])
         (int_range (-10) 10)))

let build_u ?sorted_by ?unique rows =
  Table.build ?sorted_by ?unique U.def
    [
      Table.values_opt U.k (List.map (fun (k, _, _) -> k) rows);
      Table.values_opt U.s (List.map (fun (_, s, _) -> s) rows);
      Table.values U.v (List.map (fun (_, _, v) -> v) rows);
    ]

let queries t u =
  let t = Q.scan t and u = Q.scan u in
  [
    ("filter", t |> Q.filter E.(T.s = string "highway" || T.i > int 0));
    ( "join on strings",
      t
      |> Q.select [ T.i; T.s ]
      |> Q.join ~on:[ (T.s, U.s) ] u
      |> Q.select [ T.i; U.k; U.v ] );
    ("semi join on ints", t |> Q.semi_join ~on:[ (T.i, U.k) ] u);
    ( "group_by string",
      t
      |> Q.group_by [ T.s ]
           [
             Agg.count;
             Agg.sum T.i |> as_ "sum";
             Agg.xor T.i |> as_ "xor";
             Agg.min T.i |> as_ "min";
             Agg.max T.s |> as_ "smax";
             Agg.first T.f;
             Agg.list T.s |> as_ "ss";
           ] );
    ("order_by", t |> Q.order_by [ T.s; T.f; T.i ]);
    ("group_by join", u |> Q.group_by [ U.s; U.k ] [ Agg.count; Agg.sum U.v ]);
    (* Column pruning: these read a few columns of the stored tables. *)
    ( "select lists",
      t |> Q.filter E.(T.b = bool true) |> Q.select [ T.sl; T.ill ] );
    ( "window on u",
      u
      |> Q.group_by [ U.k; U.s ] [ Agg.max U.v |> as_ "v" ]
      |> Q.window ~within:[ U.k ] ~order_by:[ U.s ]
           [
             Win.lag (col "v") |> as_ "pv";
             Win.running_count E.(col "v" > int 0) |> as_ "n";
           ]
      |> Q.select [ U.k; col "pv"; col "n" ] );
    ("limit", u |> Q.select [ U.v ] |> Q.limit 7);
  ]

let query_test =
  QCheck.Test.make
    ~name:"db: queries over stored tables equal queries in memory" ~count:100
    (QCheck.make
       G.(triple gen_rows gen_u_rows gen_rgs)
       ~print:(fun (r, _, rgs) -> print_case (r, rgs, [])))
    (fun (rows, urows, rgs) ->
      with_dir (fun dir ->
          let db = Db.create dir in
          let t = build rows in
          let u = build_u ~sorted_by:[ U.k ] (List.sort compare urows) in
          Db.materialize ~row_group_size:rgs db "t" (Q.scan t);
          Db.materialize ~row_group_size:rgs db "u" (Q.scan u);
          let td = Db.table db "t" ~def:T.def
          and ud = Db.table db "u" ~def:U.def in
          (* The stored table keeps the declared order. *)
          Plan.sorted_by (Q.plan (Q.scan ud)) = [ "u.k" ]
          (* Only the columns used are decoded. *)
          && Plan.scanned_columns
               (List.hd
                  (Plan.inputs (Q.plan (Q.scan td |> Q.select [ T.s; T.l ]))))
             = Some [ "s"; "l" ]
          && List.for_all2
               (fun (name, mem) (_, disk) ->
                 let expected = sort_rows (Q.to_rows mem) in
                 check_rows ~name expected
                   (sort_rows (Q.to_rows ~batch_size:3 disk))
                 &&
                 (* Materializing the query gives the same rows. *)
                 (Db.materialize ~row_group_size:rgs db "out" disk;
                  check_rows ~name:(name ^ " materialized") expected
                    (sort_rows (Table.to_rows (Db.table db "out")))))
               (queries t u) (queries td ud)))

(* ---- Corruption ---- *)

let expect_error name f =
  match f () with
  | _ -> failwith (name ^ ": no Storage_error")
  | exception Storage_error _ -> ()

let read_all db name = ignore (Table.to_rows (Db.table db name))

let corrupt path f =
  let s = In_channel.with_open_bin path In_channel.input_all in
  Out_channel.with_open_bin path (fun oc -> Out_channel.output_string oc (f s))

let sample_rows =
  QCheck.Gen.generate1
    ~rand:(Random.State.make [| 7 |])
    G.(list_size (return 300) gen_row)

let with_sample f =
  with_dir (fun dir ->
      let db = Db.create dir in
      write_rows ~row_group_size:64 db "t" [ sample_rows ];
      f dir (Filename.concat dir "t"))

let replace_first s a b =
  let n = String.length a in
  let rec find i =
    if i + n > String.length s then failwith ("no " ^ a)
    else if String.sub s i n = a then i
    else find (i + 1)
  in
  let i = find 0 in
  String.sub s 0 i ^ b ^ String.sub s (i + n) (String.length s - i - n)

let corruption_tests () =
  let cases =
    [
      ("empty manifest", "manifest", fun _ -> "");
      ( "truncated manifest",
        "manifest",
        fun s -> String.sub s 0 (String.length s / 2) );
      ( "manifest version",
        "manifest",
        fun s -> "osm-ng table 99" ^ String.sub s 15 (String.length s - 15) );
      ( "manifest rows",
        "manifest",
        fun s -> replace_first s "rows 300" "rows 301" );
      ( "manifest type",
        "manifest",
        fun s -> replace_first s "\"i\" int" "\"i\" string" );
      ("manifest garbage", "manifest", fun s -> s ^ "what\n");
      ( "manifest dictionary",
        "manifest",
        fun s -> replace_first s "dictionary " "dictionary 9" );
      ( "truncated column",
        "0.col",
        fun s -> String.sub s 0 (String.length s - 8) );
      ( "column not words",
        "0.col",
        fun s -> String.sub s 0 (String.length s - 3) );
      ("empty column", "1.col", fun _ -> "");
      ("bad magic", "2.col", fun s -> "X" ^ String.sub s 1 (String.length s - 1));
      ( "flipped page bit",
        "5.col",
        fun s ->
          let b = Bytes.of_string s in
          Bytes.set b 40 (Char.chr (Char.code (Bytes.get b 40) lxor 4));
          Bytes.to_string b );
    ]
  in
  List.iter
    (fun (name, file, f) ->
      with_sample (fun dir tdir ->
          corrupt (Filename.concat tdir file) f;
          expect_error name (fun () -> read_all (Db.open_ dir) "t")))
    cases;
  with_sample (fun dir tdir ->
      Sys.remove (Filename.concat tdir "3.col");
      expect_error "missing column" (fun () -> read_all (Db.open_ dir) "t"));
  with_sample (fun dir _ ->
      corrupt (Filename.concat dir "_strings/ends") (fun s -> String.sub s 0 8);
      expect_error "dictionary shorter than the table needs" (fun () ->
          read_all (Db.open_ dir) "t"));
  with_sample (fun dir _ ->
      corrupt (Filename.concat dir "_strings/data") (fun _ -> "");
      expect_error "dictionary data missing" (fun () ->
          read_all (Db.open_ dir) "t"));
  with_dir (fun dir ->
      expect_error "not a database" (fun () -> Db.open_ dir);
      Unix.mkdir dir 0o755;
      Out_channel.with_open_bin (Filename.concat dir "x") ignore;
      expect_error "create in a non-empty directory" (fun () -> Db.create dir));
  with_sample (fun dir _ ->
      expect_error "missing table" (fun () -> read_all (Db.open_ dir) "nope"))

(* Any byte of any file changed: the table reads the same, or raises Storage_error. *)
let mutation_test =
  let sizes =
    lazy
      (with_sample (fun _ tdir ->
           List.map
             (fun f -> (f, (Unix.stat (Filename.concat tdir f)).st_size))
             (List.sort compare (Array.to_list (Sys.readdir tdir)))))
  in
  QCheck.Test.make
    ~name:"db: a corrupted byte gives the same rows or Storage_error" ~count:300
    (QCheck.make
       G.(triple (int_range 0 1000) (int_range 0 max_int) (int_range 1 255))
       ~print:(fun (f, p, x) -> Printf.sprintf "file %d, byte %d, xor %d" f p x))
    (fun (fi, pos, x) ->
      let files = Lazy.force sizes in
      let file, size = List.nth files (fi mod List.length files) in
      let pos = pos mod size in
      with_sample (fun dir tdir ->
          corrupt (Filename.concat tdir file) (fun s ->
              let b = Bytes.of_string s in
              Bytes.set b pos (Char.chr (Char.code (Bytes.get b pos) lxor x));
              Bytes.to_string b);
          match Table.to_rows (Db.table (Db.open_ dir) "t" ~def:T.def) with
          | rows -> check_rows ~name:(file ^ " changed") sample_rows rows
          | exception Storage_error _ -> true))

(* ---- Database behaviour ---- *)

let db_tests () =
  with_dir (fun dir ->
      let db = Db.create dir in
      write_rows db "a/t" [ sample_rows ];
      write_rows db "a/b/t" [ [] ];
      (* Replacing a table. *)
      write_rows db "a/t" [ List.filteri (fun i _ -> i < 5) sample_rows ];
      assert (Db.tables db = [ "a/b/t"; "a/t" ]);
      assert (Table.length (Db.table db "a/t") = 5);
      assert (Table.length (Db.table db "a/b/t") = 0);
      (* A failed writer leaves nothing. *)
      let w = Db.Writer.create db "c" T.def in
      (match Db.Writer.add w [] with
      | () -> failwith "missing values accepted"
      | exception Query_error _ -> ());
      Db.Writer.abort w;
      assert (not (Db.mem db "c"));
      assert (Sys.readdir (Filename.concat dir ".tmp") = [||]);
      (* Strings are shared: both tables use the database dictionary. *)
      let n, _ = Db.dictionary_info db in
      write_rows db "d" [ sample_rows ];
      assert (fst (Db.dictionary_info db) = n);
      (match Db.table db "a/t" ~def:U.def with
      | _ -> failwith "declaration mismatch accepted"
      | exception Storage_error _ -> ());
      (try ignore (Db.table db "../x") with Invalid_argument _ -> ());
      (match Db.Writer.create db "a/t/x" T.def with
      | _ -> failwith "table inside a table accepted"
      | exception Storage_error _ -> ());
      (match Db.Writer.create db "a" T.def with
      | _ -> failwith "table over a directory of tables accepted"
      | exception Storage_error _ -> ());
      Db.drop db "d";
      assert (Db.tables db = [ "a/b/t"; "a/t" ]))

let unit name f =
  QCheck.Test.make ~name ~count:1 QCheck.unit (fun () ->
      f ();
      true)

(* Violations exactly at the boundary between two chunks given to a writer (the first
   row of a chunk against the last row of the previous one), and within a chunk. *)
let boundary_tests () =
  let row i s =
    [
      Value.Int i;
      Value.String s;
      Value.Null;
      Value.Null;
      Value.Null;
      Value.Null;
      Value.Null;
    ]
  in
  let with_db f = with_dir (fun dir -> f (Db.create dir)) in
  let rejected ?sorted_by ?unique chunks =
    with_db (fun db ->
        match write_rows ?sorted_by ?unique db "t" chunks with
        | () -> false
        | exception Storage_error _ -> not (Db.mem db "t"))
  in
  let accepted ?sorted_by ?unique chunks =
    with_db (fun db ->
        write_rows ?sorted_by ?unique db "t" chunks;
        Db.mem db "t")
  in
  let check name ok =
    if not ok then failwith ("boundary check failed: " ^ name)
  in
  check "order across chunks"
    (rejected ~sorted_by:[ T.i ] [ [ row 1 "a"; row 2 "a" ]; [ row 0 "a" ] ]);
  check "order within a chunk"
    (rejected ~sorted_by:[ T.i ] [ [ row 2 "a"; row 1 "a" ] ]);
  check "equal across chunks is sorted"
    (accepted ~sorted_by:[ T.i ] [ [ row 1 "a" ]; [ row 1 "a" ] ]);
  check "unique (sorted) across chunks"
    (rejected ~sorted_by:[ T.i ] ~unique:[ T.i ]
       [ [ row 1 "a" ]; [ row 1 "b" ] ]);
  check "unique (unsorted) across chunks"
    (rejected ~unique:[ T.i ]
       [ [ row 1 "a"; row 5 "a" ]; [ row 3 "b"; row 1 "b" ] ]);
  check "unique with a sort prefix, across chunks"
    (rejected ~sorted_by:[ T.s ] ~unique:[ T.s; T.i ]
       [ [ row 1 "a"; row 2 "a" ]; [ row 1 "a" ] ]);
  check "unique with a sort prefix, new run"
    (accepted ~sorted_by:[ T.s ] ~unique:[ T.s; T.i ]
       [ [ row 1 "a"; row 2 "a" ]; [ row 1 "b" ] ]);
  check "unique with nulls"
    (rejected ~unique:[ T.i ]
       [
         [
           row 1 "a";
           [
             Value.Null;
             Value.Null;
             Value.Null;
             Value.Null;
             Value.Null;
             Value.Null;
             Value.Null;
           ];
         ];
         [
           [
             Value.Null;
             Value.String "x";
             Value.Null;
             Value.Null;
             Value.Null;
             Value.Null;
             Value.Null;
           ];
         ];
       ]);
  (* Fast paths for (string, int) and (int, string, int) sort/unique checks. *)
  check "(string, int) sorted+unique valid"
    (accepted ~sorted_by:[ T.s; T.i ] ~unique:[ T.s; T.i ]
       [ [ row 1 "a"; row 2 "a"; row 1 "b" ]; [ row 2 "b"; row 0 "c" ] ]);
  check "(string, int) out of order within chunk"
    (rejected ~sorted_by:[ T.s; T.i ] [ [ row 2 "a"; row 1 "a" ] ]);
  check "(string, int) string out of order within chunk"
    (rejected ~sorted_by:[ T.s; T.i ] [ [ row 1 "b"; row 2 "a" ] ]);
  check "(string, int) duplicate within chunk"
    (rejected ~sorted_by:[ T.s; T.i ] ~unique:[ T.s; T.i ]
       [ [ row 1 "a"; row 1 "a" ] ]);
  let module T3 = struct
    let def = Table.define "t3"
    let h = Table.int def "h"
    let s = Table.string def "s"
    let id = Table.int def "id"
  end in
  let write3 ?sorted_by ?unique chunks =
    with_db (fun db ->
        match
          let w = Db.Writer.create ?sorted_by ?unique db "t3" T3.def in
          List.iter
            (fun rows ->
              let t =
                Table.build T3.def
                  [
                    Table.values T3.h (List.map (fun (h, _, _) -> h) rows);
                    Table.values T3.s (List.map (fun (_, s, _) -> s) rows);
                    Table.values T3.id (List.map (fun (_, _, id) -> id) rows);
                  ]
              in
              Q.iter_batches (fun b -> Db.Writer.add_batch w b) (Q.scan t))
            chunks;
          Db.Writer.commit w
        with
        | () -> true
        | exception Storage_error _ -> false)
  in
  check "(int, string, int) valid"
    (write3 ~sorted_by:[ T3.h; T3.s; T3.id ] ~unique:[ T3.h; T3.s; T3.id ]
       [ [ (1, "a", 1); (1, "a", 2); (1, "b", 0); (2, "a", 0) ] ]);
  check "(int, string, int) int0 out of order"
    (not
       (write3 ~sorted_by:[ T3.h; T3.s; T3.id ]
          [ [ (2, "a", 1); (1, "a", 2) ] ]));
  check "(int, string, int) string out of order on tie"
    (not
       (write3 ~sorted_by:[ T3.h; T3.s; T3.id ]
          [ [ (1, "b", 1); (1, "a", 2) ] ]));
  check "(int, string, int) int2 out of order on tie"
    (not
       (write3 ~sorted_by:[ T3.h; T3.s; T3.id ]
          [ [ (1, "a", 2); (1, "a", 1) ] ]));
  check "(int, string, int) duplicate on tie"
    (not
       (write3 ~sorted_by:[ T3.h; T3.s; T3.id ] ~unique:[ T3.h; T3.s; T3.id ]
          [ [ (1, "a", 2); (1, "a", 2) ] ]))

(* A group_by without keys has one row, known unique on the empty key ("at most one row"):
   stored, the key is kept, read back and used by the planner; a manifest declaring it
   over several rows is rejected. *)
let empty_key_tests () =
  with_dir (fun dir ->
      let db = Db.create dir in
      write_rows db "t" [ sample_rows ];
      let q =
        Q.scan (Db.table db "t" ~def:T.def)
        |> Q.group_by [] [ Agg.count; Agg.max T.i |> as_ "max" ]
      in
      assert (Plan.unique (Q.plan q) = [ [] ]);
      Db.materialize db "one" q;
      assert ((Db.info db "one").unique = [ [] ]);
      let one = Db.table db "one" in
      assert (Table.length one = 1);
      assert (Table.to_rows one = Q.to_rows q);
      (* The planner still knows it: no sort, a lookup join on any int column. *)
      let p = Q.plan (Q.scan one |> Q.order_by [ col "max" ]) in
      assert (Plan.count (( = ) Plan.Sort) p = 0);
      let j =
        Q.scan (Db.table db "t" ~def:T.def)
        |> Q.join ~on:[ (T.i, col "count") ] (Q.scan one)
      in
      assert (
        Plan.count
          (function Plan.Lookup_join _ -> true | _ -> false)
          (Q.plan j)
        = 1);
      (* Empty: still readable. *)
      Db.materialize db "none" (Q.scan one |> Q.filter E.(col "count" < int 0));
      assert (
        Table.length (Db.table db "none") = 0
        && (Db.info db "none").unique = [ [] ]);
      (* A manifest claiming at most one row over two rows is corrupted. *)
      let m = Filename.concat dir "t/manifest" in
      let text = In_channel.with_open_bin m In_channel.input_all in
      let text =
        String.concat "\n"
          (List.concat_map
             (fun l -> if l = "end" then [ "unique"; l ] else [ l ])
             (String.split_on_char '\n' text))
      in
      Out_channel.with_open_bin m (fun oc -> Out_channel.output_string oc text);
      match Db.table db "t" with
      | _ -> failwith "an empty key over several rows accepted"
      | exception Storage_error _ -> ())

let () =
  QCheck_base_runner.run_tests_main
    [
      unit "db: order and keys checked across chunk boundaries" boundary_tests;
      unit "db: the empty unique key (at most one row)" empty_key_tests;
      codec_test;
      page_test;
      roundtrip_test;
      order_test;
      query_test;
      mutation_test;
      unit "db: corrupted and truncated files raise Storage_error"
        corruption_tests;
      unit "db: replace, abort, shared dictionary, drop" db_tests;
    ]
