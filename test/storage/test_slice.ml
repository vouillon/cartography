(* Row-range reads (Table.slice) and zone-map pruning of scans, on in-memory and stored
   tables, against the rows of the table filtered in OCaml. Pruning is checked by
   counting the chunks actually read, with a chunked table whose reader counts. *)

open Engine
module G = QCheck.Gen
module P = Engine_plan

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
      (Printf.sprintf "osmng-slice-%d-%d" (Unix.getpid ()) !counter)
  in
  remove dir;
  Fun.protect ~finally:(fun () -> remove dir) (fun () -> f dir)

module T = struct
  let def = Table.define "t"
  let k = Table.int def "k"
  let v = Table.int def "v"
  let s = Table.string def "s"
  let l = Table.list def Type.int "l"
end

(* Rows (k, v, s, l): k increasing (a unique key), v random with nulls. *)
type row = { k : int; v : int option; s : string; l : int list }

let gen_rows =
  G.(
    int_range 0 300 >>= fun n ->
    list_size (return n)
      (quad (int_range 1 3)
         (option (int_range (-50) 50))
         (oneof_list [ "a"; "b"; "cc" ])
         (list_size (int_range 0 4) (int_range (-9) 9)))
    >|= fun l ->
    let k = ref 0 in
    List.map
      (fun (d, v, s, l) ->
        k := !k + d;
        { k = !k; v; s; l })
      l)

let values rows =
  [
    Table.values T.k (List.map (fun r -> r.k) rows);
    Table.values_opt T.v (List.map (fun r -> r.v) rows);
    Table.values T.s (List.map (fun r -> r.s) rows);
    Table.values T.l (List.map (fun r -> r.l) rows);
  ]

let to_values r =
  Value.
    [
      Int r.k;
      (match r.v with None -> Null | Some v -> Int v);
      String r.s;
      List (List.map (fun x -> Int x) r.l);
    ]

(* Increasing, disjoint ranges within [0, n), some empty. *)
let gen_ranges n =
  G.(
    list_size (int_range 0 8) (pair (int_range 0 n) (int_range 0 n))
    >|= fun l ->
    let points =
      List.sort_uniq compare (List.concat_map (fun (a, b) -> [ a; b ]) l)
    in
    let rec pairs = function
      | a :: b :: rest -> (a, b) :: pairs rest
      | _ -> []
    in
    pairs points @ match points with [ a ] -> [ (a, a) ] | _ -> [])

let in_ranges ranges i = List.exists (fun (a, b) -> a <= i && i < b) ranges

let check name expected actual =
  expected = actual
  || QCheck.Test.fail_reportf "%s: expected %d rows, got %d" name
       (List.length expected) (List.length actual)

let slice_test =
  QCheck.Test.make
    ~name:"Table.slice: the rows of the ranges, memory and stored" ~count:200
    (QCheck.make
       G.(
         gen_rows >>= fun rows ->
         pair (return rows)
           (pair
              (gen_ranges (List.length rows))
              (oneof_list [ 1; 2; 7; 64; 65536 ]))))
    (fun (rows, (ranges, rgs)) ->
      let expected =
        List.filteri (fun i _ -> in_ranges ranges i) rows |> List.map to_values
      in
      let mem =
        Table.build ~sorted_by:[ T.k ] ~unique:[ T.k ] T.def (values rows)
      in
      with_dir (fun dir ->
          let db = Db.create dir in
          let w =
            Db.Writer.create ~sorted_by:[ T.k ] ~row_group_size:rgs db "t" T.def
          in
          Db.Writer.add w (values rows);
          Db.Writer.commit w;
          let stored = Db.table db "t" ~def:T.def in
          List.for_all
            (fun (name, t) ->
              let s = Table.slice t ranges in
              check name expected (Q.to_rows (Q.scan s))
              (* Descriptors and order are kept: no sort needed. *)
              && check (name ^ " select")
                   (List.map (fun r -> [ List.hd r ]) expected)
                   (Q.to_rows
                      (Q.scan s |> Q.order_by [ T.k ] |> Q.select [ T.k ]))
              && Plan.count (( = ) Plan.Sort)
                   (Q.plan (Q.scan s |> Q.order_by [ T.k ]))
                 = 0
              (* A slice of a slice. *)
              &&
              let n = Table.length s in
              let inner = [ (n / 3, (2 * n / 3) + 1 |> min n) ] in
              check (name ^ " twice")
                (List.filteri (fun i _ -> in_ranges inner i) expected)
                (Q.to_rows (Q.scan (Table.slice s inner))))
            [ ("memory", mem); ("stored", stored) ]))

let chunks_test =
  QCheck.Test.make
    ~name:"Table.read_chunk, chunk_start, chunk_count: the row groups"
    ~count:100
    (QCheck.make G.(pair gen_rows (oneof_list [ 1; 3; 64; 65536 ])))
    (fun (rows, rgs) ->
      with_dir (fun dir ->
          let db = Db.create dir in
          let w = Db.Writer.create ~row_group_size:rgs db "t" T.def in
          Db.Writer.add w (values rows);
          Db.Writer.commit w;
          let t = Db.table db "t" ~def:T.def in
          let n = List.length rows in
          let count = P.Table.chunk_count t in
          count = (n + rgs - 1) / rgs
          && P.Table.chunk_start t count = n
          && List.for_all
               (fun i ->
                 let start = P.Table.chunk_start t i in
                 let cols = P.Table.read_chunk ~columns:[ 0 ] t i in
                 let (Engine_core.Column.Any c) = cols.(0) in
                 let ks =
                   List.init (Engine_core.Column.length c) (fun j ->
                       Engine_core.Column.value c j)
                 in
                 start = i * rgs
                 && ks
                    = List.map
                        (fun r -> Value.Int r.k)
                        (List.filteri
                           (fun j _ -> j >= start && j < start + rgs)
                           rows))
               (List.init count Fun.id)))

let invalid_ranges_test () =
  let t = Table.build T.def (values [ { k = 1; v = None; s = "a"; l = [] } ]) in
  List.iter
    (fun ranges ->
      match Table.slice t ranges with
      | _ -> failwith "invalid ranges accepted"
      | exception Invalid_argument _ -> ())
    [ [ (0, 2) ]; [ (1, 0) ]; [ (-1, 0) ]; [ (0, 1); (0, 1) ] ]

(* ---- Zone maps ---- *)

type cmp = Lt | Le | Gt | Ge | Eq | Ne

let gen_pred =
  G.(pair (oneof_list [ Lt; Le; Gt; Ge; Eq; Ne ]) (int_range (-60) 400))

let expr (cmp, c) (column : int E.t) =
  let c = E.int c in
  match cmp with
  | Lt -> E.(column < c)
  | Le -> E.(column <= c)
  | Gt -> E.(c < column) (* constant on the left *)
  | Ge -> E.(column >= c)
  | Eq -> E.(column = c)
  | Ne -> E.(column <> c)

let holds (cmp, c) = function
  | None -> false
  | Some x -> (
      match cmp with
      | Lt -> x < c
      | Le -> x <= c
      | Gt -> x > c
      | Ge -> x >= c
      | Eq -> x = c
      | Ne -> x <> c)

(* A chunked table over in-memory columns, with exact zones, counting chunk reads. *)
let counting_table rows ~chunk_rows =
  let full = Table.build T.def (values rows) in
  let reads = ref 0 in
  let n = List.length rows in
  let arr = Array.of_list rows in
  let zone i j =
    let lo = i * chunk_rows and hi = min n ((i + 1) * chunk_rows) in
    let get r = match j with 0 -> Some r.k | 1 -> r.v | _ -> None in
    if j > 1 then P.Table.Unknown
    else
      let vs =
        List.filter_map
          (fun r -> get r)
          (Array.to_list (Array.sub arr lo (hi - lo)))
      in
      match vs with
      | [] -> P.Table.No_value
      | v :: _ ->
          P.Table.Range
            ( Int64.of_int (List.fold_left min v vs),
              Int64.of_int (List.fold_left max v vs) )
  in
  let read i columns =
    incr reads;
    let lo = i * chunk_rows and hi = min n ((i + 1) * chunk_rows) in
    let s = Table.slice full [ (lo, hi) ] in
    let out = ref [||] in
    P.Table.iter_chunks ~columns s (fun c -> out := c);
    if hi = lo then [||] else !out
  in
  ( P.Table.chunked T.def ~length:n ~chunk_rows ~read ~zone ~sorted_by:[ 0 ]
      ~unique:[ [ 0 ] ] (),
    reads,
    zone )

let zone_test =
  QCheck.Test.make
    ~name:"zone maps: filtered scans read only the chunks that may match"
    ~count:300
    (QCheck.make G.(triple gen_rows (pair gen_pred gen_pred) (int_range 1 40)))
    (fun (rows, (p1, p2), chunk_rows) ->
      let t, reads, zone = counting_table rows ~chunk_rows in
      let q =
        Q.scan t |> Q.filter E.(expr p1 T.k && expr p2 T.v) |> Q.select [ T.k ]
      in
      let expected =
        List.filter (fun r -> holds p1 (Some r.k) && holds p2 r.v) rows
        |> List.map (fun r -> [ Value.Int r.k ])
      in
      reads := 0;
      let actual = Q.to_rows q in
      (* The chunks that may match, by their zones. *)
      let may (cmp, c) z =
        match z with
        | P.Table.Unknown -> true
        | P.Table.No_value -> false
        | P.Table.Range (mn, mx) -> (
            let mn = Int64.to_int mn and mx = Int64.to_int mx in
            match cmp with
            | Eq -> mn <= c && c <= mx
            | Ne -> not (mn = c && mx = c)
            | Lt -> mn < c
            | Le -> mn <= c
            | Gt -> mx > c
            | Ge -> mx >= c)
      in
      let chunks = (List.length rows + chunk_rows - 1) / chunk_rows in
      let expected_reads =
        List.length
          (List.filter
             (fun i -> may p1 (zone i 0) && may p2 (zone i 1))
             (List.init chunks Fun.id))
      in
      check "rows" expected actual
      && (!reads = expected_reads
         || QCheck.Test.fail_reportf "read %d chunks, expected %d of %d" !reads
              expected_reads chunks))

let stored_zone_test =
  QCheck.Test.make
    ~name:"zone maps: stored tables, same rows as without pruning" ~count:100
    (QCheck.make G.(triple gen_rows gen_pred (oneof_list [ 1; 3; 16; 64 ])))
    (fun (rows, p, rgs) ->
      with_dir (fun dir ->
          let db = Db.create dir in
          let w = Db.Writer.create ~row_group_size:rgs db "t" T.def in
          Db.Writer.add w (values rows);
          Db.Writer.commit w;
          let t = Db.table db "t" ~def:T.def in
          let expected =
            List.filter (fun r -> holds p r.v) rows
            |> List.map (fun r -> [ Value.Int r.k ])
          in
          check "stored" expected
            (Q.to_rows (Q.scan t |> Q.filter (expr p T.v) |> Q.select [ T.k ]))))

let unit name f =
  QCheck.Test.make ~name ~count:1 QCheck.unit (fun () ->
      f ();
      true)

let () =
  QCheck_base_runner.run_tests_main
    [
      slice_test;
      chunks_test;
      unit "Table.slice: invalid ranges" invalid_ranges_test;
      zone_test;
      stored_zone_test;
    ]
