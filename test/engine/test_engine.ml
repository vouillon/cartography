(* Differential tests of every operator against Reference, property
   soundness of the planner, sort elision, plan-time errors. *)

open Engine
module R = Reference
module G = QCheck.Gen

(* Temporary files (the scratch of queries over in-memory tables) in the build tree. *)
let () = Test_tmp.setup ()

(* ---- Test tables ---- *)

module A = struct
  let def = Table.define "a"
  let k1 = Table.int def "k1"
  let k2 = Table.string def "k2"
  let v = Table.int def "v"
  let f = Table.float def "f"
end

module B = struct
  let def = Table.define "b"
  let k1 = Table.int def "k1"
  let k2 = Table.string def "k2"
  let w = Table.int def "w"
  let l = Table.list def Type.int "l"
end

let a_columns = [ E.Any A.k1; E.Any A.k2; E.Any A.v; E.Any A.f ]
let b_columns = [ E.Any B.k1; E.Any B.k2; E.Any B.w; E.Any B.l ]

let column_of (type a) (ty : a Type.t) i rows : a option list =
  List.map
    (fun r : a option ->
      match (ty, List.nth r i) with
      | _, Value.Null -> None
      | Engine_core.Type.Int, Value.Int x -> Some x
      | Engine_core.Type.Float, Value.Float x -> Some x
      | Engine_core.Type.String, Value.String x -> Some x
      | Engine_core.Type.List Engine_core.Type.Int, Value.List l ->
          Some (List.map (function Value.Int x -> x | _ -> assert false) l)
      | _ -> assert false)
    rows

let build_a ?sorted_by ?unique rows =
  Table.build ?sorted_by ?unique A.def
    [
      Table.values_opt A.k1 (column_of Type.int 0 rows);
      Table.values_opt A.k2 (column_of Type.string 1 rows);
      Table.values_opt A.v (column_of Type.int 2 rows);
      Table.values_opt A.f (column_of Type.float 3 rows);
    ]

let build_b ?sorted_by ?unique rows =
  Table.build ?sorted_by ?unique B.def
    [
      Table.values_opt B.k1 (column_of Type.int 0 rows);
      Table.values_opt B.k2 (column_of Type.string 1 rows);
      Table.values_opt B.w (column_of Type.int 2 rows);
      Table.values_opt B.l (column_of (Type.list Type.int) 3 rows);
    ]

(* A table whose rows are first sorted by [keys] (positions), declared so. *)
let sorted_table build columns keys rows =
  let rows = R.sort_by keys rows in
  ( rows,
    build ~sorted_by:(Exprs.of_list (List.map (List.nth columns) keys)) rows )

(* ---- Generators ---- *)

(* Two profiles of generated data, chosen at random for each case of every test: small
   values with nulls (the default), or no nulls, integers over the whole range and more
   rows, which take the typed paths of the executor (no validity buffers, radix sort over
   wide keys, lookup joins, batches crossed by groups and partitions). *)
type profile = Default | Dense

let profile = ref Default
let dense () = !profile = Dense

let nullable g =
  let with_nulls = G.(oneof_weighted [ (1, return Value.Null); (6, g) ]) in
  fun st -> if dense () then g st else with_nulls st

let wide_ints = [| min_int; -(1 lsl 40); -3; 0; 7; 1 lsl 50; max_int |]

let gen_k1 =
  let small = G.(map (fun i -> Value.Int i) (int_range 0 3)) in
  let wide = G.(map (fun i -> Value.Int wide_ints.(i)) (int_range 0 6)) in
  nullable (fun st -> if dense () then wide st else small st)

let gen_k2 =
  nullable
    G.(
      map
        (fun s -> Value.String s)
        (oneof_list [ "x"; "y"; "z"; ""; "highway" ]))

let gen_v =
  let small = G.(map (fun i -> Value.Int i) (int_range (-20) 20)) in
  let wide =
    G.(
      oneof_weighted
        [
          (3, small);
          (1, map (fun i -> Value.Int i) int);
          (1, map (fun i -> Value.Int wide_ints.(i)) (int_range 0 6));
        ])
  in
  nullable (fun st -> if dense () then wide st else small st)

let gen_f =
  nullable
    G.(map (fun x -> Value.Float x) (oneof_list [ 0.5; -1.; 2.25; 0.; 1e10 ]))

let gen_l =
  G.(
    map
      (fun l -> Value.List (List.map (fun i -> Value.Int i) l))
      (list_size (int_range 0 3) (int_range 0 9)))

let gen_size =
  let default =
    G.(
      oneof_weighted
        [
          (1, return 0); (1, return 1); (4, int_range 2 12); (3, int_range 13 40);
        ])
  in
  let dense =
    G.(
      oneof_weighted
        [ (1, return 1); (2, int_range 2 40); (2, int_range 41 300) ])
  in
  fun st -> if !profile = Dense then dense st else default st

let gen_a_rows =
  G.(list_size gen_size (flatten_list [ gen_k1; gen_k2; gen_v; gen_f ]))

let gen_b_rows =
  G.(
    list_size gen_size (flatten_list [ gen_k1; gen_k2; gen_v; nullable gen_l ]))

let gen_batch_size = G.oneof_list [ 1; 2; 3; 7; 4096 ]

let show_rows rows =
  String.concat "\n"
    (List.map
       (fun r -> "  [" ^ String.concat "; " (List.map Value.to_string r) ^ "]")
       rows)

let arb gen print = QCheck.make gen ~print

let check_rows ~name expected actual =
  if expected <> actual then
    QCheck.Test.fail_reportf "%s:\nexpected\n%s\ngot\n%s" name
      (show_rows expected) (show_rows actual)
  else true

(* Value lists compare with [=] safely: no NaN is generated. *)
let check_bags ~name expected actual =
  check_rows ~name (R.sort_rows expected) (R.sort_rows actual)

let test ?(count = 300) name gen print prop =
  let gen st =
    profile := if Random.State.int st 3 = 0 then Dense else Default;
    gen st
  in
  QCheck.Test.make ~name ~count (arb gen print) prop

(* ---- Scan ---- *)

let scan_test =
  test "scan: rows in table order"
    G.(pair gen_a_rows gen_batch_size)
    (fun (rows, bs) -> Printf.sprintf "batch=%d\n%s" bs (show_rows rows))
    (fun (rows, batch_size) ->
      check_rows ~name:"a" rows (Q.to_rows ~batch_size (Q.scan (build_a rows)))
      && check_rows ~name:"to_table" rows
           (Table.to_rows (Q.to_table ~batch_size (Q.scan (build_a rows)))))

let scan_list_test =
  test "scan: list columns"
    G.(pair gen_b_rows gen_batch_size)
    (fun (rows, bs) -> Printf.sprintf "batch=%d\n%s" bs (show_rows rows))
    (fun (rows, batch_size) ->
      check_rows ~name:"b" rows (Q.to_rows ~batch_size (Q.scan (build_b rows))))

(* ---- Filter and computed columns ---- *)

(* Int expressions over table A and their reference semantics. *)
type iexpr = Const of int | V | K1 | Bin of char * iexpr * iexpr

let rec gen_iexpr n =
  if n = 0 then
    G.(
      oneof_weighted
        [
          (1, map (fun i -> Const i) (int_range (-3) 3));
          (2, return V);
          (1, return K1);
        ])
  else
    G.(
      oneof_weighted
        [
          (1, gen_iexpr 0);
          ( 2,
            map3
              (fun op a b -> Bin (op, a, b))
              (oneof_list [ '+'; '-'; '*'; '/'; '%' ])
              (gen_iexpr (n / 2))
              (gen_iexpr (n / 2)) );
        ])

let rec iexpr_to_string = function
  | Const i -> string_of_int i
  | V -> "v"
  | K1 -> "k1"
  | Bin (op, a, b) ->
      Printf.sprintf "(%s %c %s)" (iexpr_to_string a) op (iexpr_to_string b)

let rec engine_iexpr = function
  | Const i -> E.int i
  | V -> A.v
  | K1 -> A.k1
  | Bin (op, a, b) -> (
      let a = engine_iexpr a and b = engine_iexpr b in
      match op with
      | '+' -> E.(a + b)
      | '-' -> E.(a - b)
      | '*' -> E.(a * b)
      | '/' -> E.(a / b)
      | _ -> E.(a mod b))

let rec ref_iexpr row = function
  | Const i -> Some i
  | V -> ( match R.get row 2 with Value.Int i -> Some i | _ -> None)
  | K1 -> ( match R.get row 0 with Value.Int i -> Some i | _ -> None)
  | Bin (op, a, b) -> (
      match (ref_iexpr row a, ref_iexpr row b) with
      | Some x, Some y -> (
          match op with
          | '+' -> Some (x + y)
          | '-' -> Some (x - y)
          | '*' -> Some (x * y)
          | '/' -> if y = 0 then None else Some (x / y)
          | _ -> if y = 0 then None else Some (x mod y))
      | _ -> None)

type bexpr =
  | Lt of iexpr * iexpr
  | Eq of iexpr * iexpr
  | K2_is of string
  | K2_lt of string
  | Null_v
  | And of bexpr * bexpr
  | Or of bexpr * bexpr
  | Not of bexpr

let rec gen_bexpr n =
  let leaf =
    G.(
      oneof
        [
          map2 (fun a b -> Lt (a, b)) (gen_iexpr 2) (gen_iexpr 2);
          map2 (fun a b -> Eq (a, b)) (gen_iexpr 1) (gen_iexpr 1);
          map (fun s -> K2_is s) (oneof_list [ "x"; "y"; "absent"; "" ]);
          map (fun s -> K2_lt s) (oneof_list [ "x"; "y"; "a" ]);
          return Null_v;
        ])
  in
  if n = 0 then leaf
  else
    G.(
      oneof_weighted
        [
          (2, leaf);
          ( 1,
            map2 (fun a b -> And (a, b)) (gen_bexpr (n / 2)) (gen_bexpr (n / 2))
          );
          ( 1,
            map2 (fun a b -> Or (a, b)) (gen_bexpr (n / 2)) (gen_bexpr (n / 2))
          );
          (1, map (fun a -> Not a) (gen_bexpr (n / 2)));
        ])

let rec bexpr_to_string = function
  | Lt (a, b) ->
      Printf.sprintf "(%s < %s)" (iexpr_to_string a) (iexpr_to_string b)
  | Eq (a, b) ->
      Printf.sprintf "(%s = %s)" (iexpr_to_string a) (iexpr_to_string b)
  | K2_is s -> Printf.sprintf "(k2 = %S)" s
  | K2_lt s -> Printf.sprintf "(k2 < %S)" s
  | Null_v -> "is_null v"
  | And (a, b) ->
      Printf.sprintf "(%s && %s)" (bexpr_to_string a) (bexpr_to_string b)
  | Or (a, b) ->
      Printf.sprintf "(%s || %s)" (bexpr_to_string a) (bexpr_to_string b)
  | Not a -> Printf.sprintf "not %s" (bexpr_to_string a)

let rec engine_bexpr = function
  | Lt (a, b) -> E.(engine_iexpr a < engine_iexpr b)
  | Eq (a, b) -> E.(engine_iexpr a = engine_iexpr b)
  | K2_is s -> E.(A.k2 = string s)
  | K2_lt s -> E.(A.k2 < string s)
  | Null_v -> E.is_null A.v
  | And (a, b) -> E.(engine_bexpr a && engine_bexpr b)
  | Or (a, b) -> E.(engine_bexpr a || engine_bexpr b)
  | Not a -> E.not (engine_bexpr a)

let rec ref_bexpr row = function
  | Lt (a, b) ->
      Option.bind (ref_iexpr row a) (fun x ->
          Option.map (fun y -> x < y) (ref_iexpr row b))
  | Eq (a, b) ->
      Option.bind (ref_iexpr row a) (fun x ->
          Option.map (fun y -> x = y) (ref_iexpr row b))
  | K2_is s -> (
      match R.get row 1 with Value.String x -> Some (x = s) | _ -> None)
  | K2_lt s -> (
      match R.get row 1 with
      | Value.String x -> Some (String.compare x s < 0)
      | _ -> None)
  | Null_v -> Some (R.get row 2 = Value.Null)
  | And (a, b) -> (
      match (ref_bexpr row a, ref_bexpr row b) with
      | Some false, _ | _, Some false -> Some false
      | Some true, Some true -> Some true
      | _ -> None)
  | Or (a, b) -> (
      match (ref_bexpr row a, ref_bexpr row b) with
      | Some true, _ | _, Some true -> Some true
      | Some false, Some false -> Some false
      | _ -> None)
  | Not a -> Option.map not (ref_bexpr row a)

let filter_test =
  test "filter: random predicates"
    G.(triple gen_a_rows (gen_bexpr 4) gen_batch_size)
    (fun (rows, p, bs) ->
      Printf.sprintf "batch=%d %s\n%s" bs (bexpr_to_string p) (show_rows rows))
    (fun (rows, p, batch_size) ->
      let expected = List.filter (fun r -> ref_bexpr r p = Some true) rows in
      check_rows ~name:"filter" expected
        (Q.to_rows ~batch_size
           (Q.scan (build_a rows) |> Q.filter (engine_bexpr p))))

let value_of_int = function Some i -> Value.Int i | None -> Value.Null
let value_of_bool = function Some b -> Value.Bool b | None -> Value.Null

let compute_test =
  test "with_column, select: random expressions"
    G.(quad gen_a_rows (gen_iexpr 6) (gen_bexpr 3) gen_batch_size)
    (fun (rows, e, p, bs) ->
      Printf.sprintf "batch=%d %s %s\n%s" bs (iexpr_to_string e)
        (bexpr_to_string p) (show_rows rows))
    (fun (rows, e, p, batch_size) ->
      let q =
        Q.scan (build_a rows)
        |> Q.filter E.(not (is_null A.k1))
        |> Q.with_column "e" (engine_iexpr e)
        |> Q.select
             [
               col "e";
               engine_bexpr p |> as_ "p";
               A.k2;
               E.coalesce A.v (E.int 100) |> as_ "c";
               E.(if_ (A.v > int 0) ~then_:(null Type.int) ~else_:A.v)
               |> as_ "n";
             ]
      in
      let expected =
        List.filter (fun r -> R.get r 0 <> Value.Null) rows
        |> List.map (fun r ->
            [
              value_of_int (ref_iexpr r e);
              value_of_bool (ref_bexpr r p);
              R.get r 1;
              (match R.get r 2 with Value.Null -> Value.Int 100 | v -> v);
              (match R.get r 2 with
              | Value.Int x when x > 0 -> Value.Null
              | v -> v);
            ])
      in
      check_rows ~name:"select" expected (Q.to_rows ~batch_size q))

let list_functions_test =
  test "list functions, if_, to_float"
    G.(pair gen_b_rows gen_batch_size)
    (fun (rows, bs) -> Printf.sprintf "batch=%d\n%s" bs (show_rows rows))
    (fun (rows, batch_size) ->
      let q =
        Q.scan (build_b rows)
        |> Q.select
             [
               E.list_length B.l |> as_ "n";
               E.list_min B.l |> as_ "lo";
               E.list_max B.l |> as_ "hi";
               E.(if_ (B.w > int 0) ~then_:(to_float B.w) ~else_:(float 0.5))
               |> as_ "x";
               E.list_append B.l B.w |> as_ "app";
             ]
      in
      let expected =
        List.map
          (fun r ->
            let l = match R.get r 3 with Value.List l -> Some l | _ -> None in
            let ext pick =
              match l with
              | None | Some [] -> Value.Null
              | Some (x :: xs) ->
                  List.fold_left
                    (fun a y -> if pick (Value.compare y a) then y else a)
                    x xs
            in
            [
              (match l with
              | Some l -> Value.Int (List.length l)
              | None -> Value.Null);
              ext (fun c -> c < 0);
              ext (fun c -> c > 0);
              (match R.get r 2 with
              | Value.Int w when w > 0 -> Value.Float (float_of_int w)
              | _ -> Value.Float 0.5);
              (match (R.get r 3, R.get r 2) with
              | Value.List l, (Value.Int _ as w) -> Value.List (l @ [ w ])
              | _ -> Value.Null);
            ])
          rows
      in
      check_rows ~name:"lists" expected (Q.to_rows ~batch_size q))

(* ---- Order by ---- *)

let gen_keys n =
  G.(
    map
      (fun l -> List.sort_uniq compare l)
      (list_size (int_range 1 3) (int_range 0 (n - 1)))
    >>= shuffle_list)

let order_by_test =
  test "order_by: multi-column keys, stable"
    G.(triple gen_a_rows (gen_keys 4) gen_batch_size)
    (fun (rows, keys, bs) ->
      Printf.sprintf "batch=%d keys=%s\n%s" bs
        (String.concat "," (List.map string_of_int keys))
        (show_rows rows))
    (fun (rows, keys, batch_size) ->
      let q =
        Q.scan (build_a rows)
        |> Q.order_by (Exprs.of_list (List.map (List.nth a_columns) keys))
      in
      check_rows ~name:"order_by" (R.sort_by keys rows)
        (Q.to_rows ~batch_size q))

(* ---- Joins ---- *)

type key_choice = K1 | K2 | K12 | K21

let key_positions = function
  | K1 -> [ 0 ]
  | K2 -> [ 1 ]
  | K12 -> [ 0; 1 ]
  | K21 -> [ 1; 0 ]

let on_of = function
  | K1 -> On.[ (A.k1, B.k1) ]
  | K2 -> On.[ (A.k2, B.k2) ]
  | K12 -> On.[ (A.k1, B.k1); (A.k2, B.k2) ]
  | K21 -> On.[ (A.k2, B.k2); (A.k1, B.k1) ]

(* How an input table is declared: unsorted, sorted by the keys of the
   operator under test or by another column, or deduplicated on the keys and
   declared unique on them (sorted or not). *)
type layout = Unsorted | By_keys | By_other | Unique_sorted | Unique_unsorted

let layouts = [ Unsorted; By_keys; By_other; Unique_sorted; Unique_unsorted ]

(* The first row of each key value. *)
let dedupe_on keys rows =
  List.rev
    (List.fold_left
       (fun acc r ->
         if List.exists (fun r' -> R.compare_on keys r r' = 0) acc then acc
         else r :: acc)
       [] rows)

let make_input build columns layout keys rows =
  let exprs keys = Exprs.of_list (List.map (List.nth columns) keys) in
  match layout with
  | Unsorted -> (rows, build ?sorted_by:None ?unique:None rows)
  | By_keys ->
      sorted_table
        (fun ~sorted_by rows ->
          build ?sorted_by:(Some sorted_by) ?unique:None rows)
        columns keys rows
  | By_other ->
      sorted_table
        (fun ~sorted_by rows ->
          build ?sorted_by:(Some sorted_by) ?unique:None rows)
        columns [ 2 ] rows
  | Unique_sorted ->
      let rows = R.sort_by keys (dedupe_on keys rows) in
      ( rows,
        build ?sorted_by:(Some (exprs keys)) ?unique:(Some (exprs keys)) rows )
  | Unique_unsorted ->
      let rows = dedupe_on keys rows in
      (rows, build ?sorted_by:None ?unique:(Some (exprs keys)) rows)

let gen_join =
  G.(
    tup6 gen_a_rows gen_b_rows
      (oneof_list [ R.Inner; R.Left; R.Semi; R.Anti ])
      (oneof_list [ K1; K2; K12; K21 ])
      (pair (oneof_list layouts) (oneof_list layouts))
      (pair gen_batch_size bool))

let kind_name = function
  | R.Inner -> "inner"
  | R.Left -> "left"
  | R.Semi -> "semi"
  | R.Anti -> "anti"

let join_test =
  test ~count:500 "join: all kinds, key sets and input orders" gen_join
    (fun (a, b, kind, _, _, (bs, filtered)) ->
      Printf.sprintf "%s batch=%d filtered=%b\na:\n%s\nb:\n%s" (kind_name kind)
        bs filtered (show_rows a) (show_rows b))
    (fun (a, b, kind, keys, (la, lb), (batch_size, filtered)) ->
      let pos = key_positions keys in
      let a, ta = make_input build_a a_columns la pos a in
      let b, tb = make_input build_b b_columns lb pos b in
      (* Optionally, a filter on the left input: its batches then have a selection. *)
      let a, left =
        if filtered then
          ( List.filter
              (fun r ->
                match R.get r 2 with Value.Int v -> v > 0 | _ -> false)
              a,
            Q.scan ta |> Q.filter E.(A.v > int 0) )
        else (a, Q.scan ta)
      in
      let join =
        match kind with
        | R.Inner -> Q.join
        | R.Left -> Q.left_join
        | R.Semi -> Q.semi_join
        | R.Anti -> Q.anti_join
      in
      let q = left |> join ~on:(on_of keys) (Q.scan tb) in
      let expected = R.join kind ~lkeys:pos ~rkeys:pos ~right_width:4 a b in
      check_bags ~name:"join" expected (Q.to_rows ~batch_size q)
      (* A lookup join keeps the left order, as the reference does. *)
      && (Plan.count
            (function Plan.Lookup_join _ -> true | _ -> false)
            (Q.plan q)
          = 0
         || check_rows ~name:"lookup join order" expected
              (Q.to_rows ~batch_size q)))

let self_join_test =
  test "join: self-join through an alias"
    G.(pair gen_a_rows gen_batch_size)
    (fun (rows, bs) -> Printf.sprintf "batch=%d\n%s" bs (show_rows rows))
    (fun (rows, batch_size) ->
      let t = build_a rows in
      let q =
        Q.scan t
        |> Q.join ~on:[ (A.k1, A.k1) ] (Q.scan t |> Q.alias "r")
        |> Q.select [ A.v; col "r.v" |> as_ "rv"; col "r.k2" |> as_ "rk2" ]
      in
      let expected =
        R.join R.Inner ~lkeys:[ 0 ] ~rkeys:[ 0 ] ~right_width:4 rows rows
        |> List.map (fun r -> [ R.get r 2; R.get r 6; R.get r 5 ])
      in
      check_bags ~name:"self join" expected (Q.to_rows ~batch_size q))

(* A left join then [is_null] on a right key is an anti join. *)
let left_join_nulls_test =
  test "left_join + is_null = anti_join"
    G.(triple gen_a_rows gen_b_rows gen_batch_size)
    (fun (a, b, bs) ->
      Printf.sprintf "batch=%d\n%s\n--\n%s" bs (show_rows a) (show_rows b))
    (fun (a, b, batch_size) ->
      let ta = build_a a and tb = build_b b in
      let via_left =
        Q.scan ta
        |> Q.left_join
             ~on:[ (A.k1, B.k1) ]
             (Q.scan tb |> Q.filter E.(not (is_null B.k1)))
        |> Q.filter (E.is_null B.k1)
        |> Q.select [ A.k1; A.k2; A.v; A.f ]
      in
      let anti = Q.scan ta |> Q.anti_join ~on:[ (A.k1, B.k1) ] (Q.scan tb) in
      check_bags ~name:"anti"
        (Q.to_rows ~batch_size anti)
        (Q.to_rows ~batch_size via_left))

(* ---- Group by ---- *)

let udf_weighted =
  Agg.udf "weighted" Type.int [ A.v ] (fun g out ->
      let v = Group.column g A.v in
      let s = ref 0 in
      for i = 0 to Slice.length v - 1 do
        Option.iter (fun x -> s := !s + ((i + 1) * x)) (Slice.get_opt v i)
      done;
      Builder.add out !s)

let udf_concat =
  Agg.udf "concat" Type.string [ A.k2; A.v ] (fun g out ->
      let k2 = Group.column g A.k2 in
      if Group.length g = 0 then Builder.add_null out
      else
        Builder.add out
          (String.concat ","
             (List.init (Slice.length k2) (fun i ->
                  Option.value (Slice.get_opt k2 i) ~default:"?"))))

let ref_weighted rows =
  Value.Int
    (List.fold_left ( + ) 0
       (List.mapi
          (fun i r ->
            match R.get r 2 with Value.Int x -> (i + 1) * x | _ -> 0)
          rows))

let ref_concat = function
  | [] -> Value.Null
  | rows ->
      Value.String
        (String.concat ","
           (List.map
              (fun r -> match R.get r 1 with Value.String s -> s | _ -> "?")
              rows))

let all_aggs =
  Exprs.
    [
      Agg.count;
      Agg.sum A.v |> as_ "sum_v";
      Agg.min A.v |> as_ "min_v";
      Agg.max A.v |> as_ "max_v";
      Agg.first A.v |> as_ "first_v";
      Agg.last A.k2 |> as_ "last_k2";
      Agg.list A.v |> as_ "vs";
      Agg.min A.k2 |> as_ "min_k2";
      Agg.max A.f |> as_ "max_f";
      Agg.sum_float A.f |> as_ "sum_f";
      Agg.list A.k2 |> as_ "k2s";
      Agg.first E.(A.v * int 2) |> as_ "first_2v";
      udf_weighted;
      udf_concat;
    ]

let ref_aggs =
  R.
    [
      count;
      sum 2;
      min 2;
      max 2;
      first 2;
      last 1;
      list 2;
      min 1;
      max 3;
      sum_float 3;
      list 1;
      (fun rs ->
        match first 2 rs with Value.Int x -> Value.Int (2 * x) | v -> v);
      ref_weighted;
      ref_concat;
    ]

let group_by_test =
  test ~count:500 "group_by: all aggregates, sorted and unsorted inputs"
    G.(
      quad gen_a_rows
        (oneof_list [ []; [ 0 ]; [ 1 ]; [ 0; 1 ]; [ 1; 0 ] ])
        (oneof_list layouts) gen_batch_size)
    (fun (rows, keys, _, bs) ->
      Printf.sprintf "batch=%d keys=%s\n%s" bs
        (String.concat "," (List.map string_of_int keys))
        (show_rows rows))
    (fun (rows, keys, layout, batch_size) ->
      let rows, t =
        make_input build_a a_columns
          (if keys = [] then Unsorted else layout)
          keys rows
      in
      let key_exprs = Exprs.of_list (List.map (List.nth a_columns) keys) in
      let q = Q.scan t |> Q.group_by key_exprs all_aggs in
      let expected = R.group_by keys ref_aggs rows in
      let nk = List.length keys in
      (* The output order of groups is checked by the property tests; here
         the rows, and then the order once fixed with order_by. *)
      check_bags ~name:"group_by" expected (Q.to_rows ~batch_size q)
      && check_rows ~name:"group_by + order_by"
           (R.sort_by (List.init nk Fun.id) expected)
           (Q.to_rows ~batch_size (q |> Q.order_by key_exprs)))

let group_by_left_join_test =
  test "group_by over a left join: null keys and values"
    G.(triple gen_a_rows gen_b_rows gen_batch_size)
    (fun (a, b, bs) ->
      Printf.sprintf "batch=%d\n%s\n--\n%s" bs (show_rows a) (show_rows b))
    (fun (a, b, batch_size) ->
      let q =
        Q.scan (build_a a)
        |> Q.left_join ~on:[ (A.k1, B.k1) ] (Q.scan (build_b b))
        |> Q.group_by [ B.w ]
             [
               Agg.count; Agg.sum A.v; Agg.min B.k2; Agg.max B.l |> as_ "max_l";
             ]
      in
      let joined = R.join R.Left ~lkeys:[ 0 ] ~rkeys:[ 0 ] ~right_width:4 a b in
      let expected = R.group_by [ 6 ] R.[ count; sum 2; min 5; max 7 ] joined in
      check_bags ~name:"group_by left join" expected (Q.to_rows ~batch_size q))

(* ---- Distinct ---- *)

let distinct_test =
  test "distinct"
    G.(triple gen_a_rows (oneof_list layouts) gen_batch_size)
    (fun (rows, _, bs) -> Printf.sprintf "batch=%d\n%s" bs (show_rows rows))
    (fun (rows, layout, batch_size) ->
      let rows, t = make_input build_a a_columns layout [ 1; 0 ] rows in
      let narrow = Q.scan t |> Q.select [ A.k1; A.k2 ] |> Q.distinct in
      let wide = Q.scan t |> Q.distinct in
      check_bags ~name:"narrow"
        (R.distinct (List.map (fun r -> [ R.get r 0; R.get r 1 ]) rows))
        (Q.to_rows ~batch_size narrow)
      && check_bags ~name:"wide" (R.distinct rows) (Q.to_rows ~batch_size wide))

let sorts q = Plan.count (( = ) Plan.Sort) (Q.plan q)

(* ---- Window ---- *)

(* Within/order choices; each is total on rows deduplicated on (k1, v). *)
type win_keys = { within : int list; order : int list }

let win_choices =
  [
    { within = [ 0 ]; order = [ 2 ] };
    { within = []; order = [ 0; 2 ] };
    { within = [ 1; 0 ]; order = [ 2 ] };
    { within = [ 2 ]; order = [ 0 ] };
  ]

let win_funcs =
  Exprs.
    [
      Win.index;
      Win.is_first;
      Win.is_last;
      Win.running_sum A.v |> as_ "rs";
      Win.running_sum ~exclusive:true A.v |> as_ "rsx";
      Win.running_count E.(A.v > int 0) |> as_ "rc";
      Win.running_count ~exclusive:true E.(A.k2 = string "x") |> as_ "rcx";
      Win.lag A.k2 |> as_ "prev_k2";
      Win.lead A.f |> as_ "next_f";
      Win.lag A.v |> as_ "prev_v";
    ]

let ref_win_funcs =
  R.
    [
      Index;
      Is_first;
      Is_last;
      Running_sum { exclusive = false; col = 2 };
      Running_sum { exclusive = true; col = 2 };
      Running_count
        {
          exclusive = false;
          cond =
            (fun r ->
              match get r 2 with Value.Int x -> Some (x > 0) | _ -> None);
        };
      Running_count
        {
          exclusive = true;
          cond =
            (fun r ->
              match get r 1 with Value.String s -> Some (s = "x") | _ -> None);
        };
      Lag 1;
      Lead 3;
      Lag 2;
    ]

let window_test =
  test ~count:500
    "window: all functions, partitions, input orders, upstream filter"
    G.(
      quad gen_a_rows (oneof_list win_choices)
        (pair
           (oneof_list [ Unsorted; By_keys; Unique_sorted; Unique_unsorted ])
           bool)
        gen_batch_size)
    (fun (rows, k, _, bs) ->
      Printf.sprintf "batch=%d within=%s order=%s\n%s" bs
        (String.concat "," (List.map string_of_int k.within))
        (String.concat "," (List.map string_of_int k.order))
        (show_rows rows))
    (fun (rows, { within; order }, (layout, filtered), batch_size) ->
      (* Unique on (k1, v), declared so; the layout only changes the input order. *)
      let rows = dedupe_on [ 0; 2 ] rows in
      let rows, t =
        match layout with
        | Unsorted | Unique_unsorted ->
            (rows, build_a ~unique:[ A.k1; A.v ] rows)
        | By_keys | Unique_sorted | By_other ->
            let rows = R.sort_by (within @ order) rows in
            ( rows,
              build_a
                ~sorted_by:
                  (Exprs.of_list
                     (List.map (List.nth a_columns) (within @ order)))
                ~unique:[ A.k1; A.v ] rows )
      in
      let keep r = match R.get r 2 with Value.Int 3 -> false | _ -> true in
      let input = Q.scan t in
      let input =
        if filtered then input |> Q.filter E.(coalesce A.v (int 0) <> int 3)
        else input
      in
      let exprs l = Exprs.of_list (List.map (List.nth a_columns) l) in
      let q =
        input
        |> Q.window ~within:(exprs within) ~order_by:(exprs order) win_funcs
      in
      let expected =
        R.window ~within ~order ref_win_funcs
          (if filtered then List.filter keep rows else rows)
      in
      check_bags ~name:"window" expected (Q.to_rows ~batch_size q))

(* After a running count, the output is sorted by (within, count, order):
   grouping on (within, count) and re-ordering by (within, order) need no
   sort, and give the right rows. *)
let window_order_test =
  test "window: running count order, then group_by and order_by without sorts"
    G.(pair gen_a_rows gen_batch_size)
    (fun (rows, bs) -> Printf.sprintf "batch=%d\n%s" bs (show_rows rows))
    (fun (rows, batch_size) ->
      let rows = dedupe_on [ 0; 2 ] rows in
      let t = build_a ~unique:[ A.k1; A.v ] rows in
      let w =
        Q.scan t
        |> Q.window ~within:[ A.k1 ] ~order_by:[ A.v ]
             [ Win.running_count E.(A.k2 = string "x") |> as_ "seg" ]
      in
      let grouped =
        w
        |> Q.group_by
             [ A.k1; col "seg" ]
             [ Agg.count; Agg.list A.v |> as_ "vs" ]
      in
      let reordered = w |> Q.order_by [ A.k1; A.v ] in
      let windowed =
        R.window ~within:[ 0 ] ~order:[ 2 ]
          [
            R.Running_count
              {
                exclusive = false;
                cond =
                  (fun r ->
                    match R.get r 1 with
                    | Value.String s -> Some (s = "x")
                    | _ -> None);
              };
          ]
          rows
      in
      if sorts grouped <> 1 || sorts reordered <> 1 then
        QCheck.Test.fail_reportf "unexpected sorts:\n%s\n%s" (Q.explain grouped)
          (Q.explain reordered);
      check_rows ~name:"order_by" windowed (Q.to_rows ~batch_size reordered)
      && check_rows ~name:"group_by"
           (R.group_by [ 0; 4 ] R.[ count; list 2 ] windowed)
           (Q.to_rows ~batch_size grouped))

(* ---- Limit ---- *)

let limit_test =
  test "limit: first rows, after a sort, upstream of a group_by"
    G.(triple gen_a_rows (int_range 0 15) gen_batch_size)
    (fun (rows, n, bs) ->
      Printf.sprintf "batch=%d n=%d\n%s" bs n (show_rows rows))
    (fun (rows, n, batch_size) ->
      let t = build_a rows in
      let first l = List.filteri (fun i _ -> i < n) l in
      check_rows ~name:"scan" (first rows)
        (Q.to_rows ~batch_size (Q.scan t |> Q.limit n))
      && check_rows ~name:"sorted"
           (first (R.sort_by [ 2 ] rows))
           (Q.to_rows ~batch_size (Q.scan t |> Q.order_by [ A.v ] |> Q.limit n))
      && check_rows ~name:"count"
           [ [ Value.Int (min n (List.length rows)) ] ]
           (Q.to_rows ~batch_size
              (Q.scan t |> Q.limit n |> Q.group_by [] [ Agg.count ])))

(* ---- Planner: claimed properties hold ---- *)

module Fm = struct
  let def = Table.define "fm"
  let x = Table.int def "x"
  let s = Table.string def "s"
  let l = Table.list def Type.int "fl"
end

(* From (v, k2): |v| mod 4 rows (none for a null v), the j-th with x = v + j, s = k2 on
   odd j only (null otherwise), fl = [0; ...; j-1]. *)
let replicate ?ordinal q =
  q
  |> Q.flat_map ?ordinal "replicate" Fm.def [ A.v; A.k2 ] (fun row out ->
      match Row.get_opt row A.v with
      | None -> ()
      | Some v ->
          for j = 0 to (abs v mod 4) - 1 do
            Rows.add out (fun r ->
                Record.set r Fm.x (v + j);
                if j mod 2 = 1 then Record.set_opt r Fm.s (Row.get_opt row A.k2);
                Record.set r Fm.l (List.init j Fun.id))
          done)

let holds_sorted rows positions =
  let rec go = function
    | a :: (b :: _ as rest) -> R.compare_on positions a b <= 0 && go rest
    | _ -> true
  in
  go rows

let holds_unique rows key =
  let keys = List.map (fun r -> R.project r key) rows in
  List.length (List.sort_uniq (List.compare Value.compare) keys)
  = List.length keys

let steps tb =
  [|
    ("filter v > 0", Q.filter E.(A.v > int 0));
    ("filter k2 = x", Q.filter E.(A.k2 = string "x"));
    ("order_by k1", Q.order_by [ A.k1 ]);
    ("order_by k2, v", Q.order_by [ A.k2; A.v ]);
    ("order_by v, k1", Q.order_by [ A.v; A.k1 ]);
    ("select k1, k2, v", Q.select [ A.k1; A.k2; A.v ]);
    ("select k2, v as vv, k1", Q.select [ A.k2; A.v |> as_ "vv"; A.k1 ]);
    ("with_column c", Q.with_column "c" E.(A.v + int 1));
    ("group_by k1", Q.group_by [ A.k1 ] [ Agg.count; Agg.min A.v |> as_ "v" ]);
    ("group_by k1, k2", Q.group_by [ A.k1; A.k2 ] [ Agg.sum A.v |> as_ "v" ]);
    ("group_by k2", Q.group_by [ A.k2 ] [ Agg.first A.k1 |> as_ "k1" ]);
    (* No key: one row, unique on the empty key. *)
    ( "group_by ()",
      Q.group_by [] [ Agg.min A.k1 |> as_ "k1"; Agg.count |> as_ "v" ] );
    ("distinct", Q.distinct);
    ("join b", Q.join ~on:[ (A.k1, B.k1) ] (Q.scan tb));
    ("left_join b", Q.left_join ~on:[ (A.k1, B.k1) ] (Q.scan tb));
    ("semi_join b", Q.semi_join ~on:[ (A.k2, B.k2) ] (Q.scan tb));
    ("anti_join b", Q.anti_join ~on:[ (A.k1, B.k1); (A.k2, B.k2) ] (Q.scan tb));
    ( "join b grouped",
      Q.join
        ~on:[ (A.k1, B.k1) ]
        (Q.scan tb |> Q.group_by [ B.k1 ] [ Agg.max B.w |> as_ "w" ]) );
    ("alias", Q.alias "x");
    ( "window k1 by k2",
      Q.window ~within:[ A.k1 ] ~order_by:[ A.k2 ]
        [
          Win.index;
          Win.running_count E.(A.v > int 0) |> as_ "rc";
          Win.lag A.v |> as_ "pv";
        ] );
    ( "window by k2, k1",
      Q.window ~within:[] ~order_by:[ A.k2; A.k1 ]
        [ Win.is_last; Win.running_sum A.v |> as_ "rs" ] );
    ("group_by k1, rc", Q.group_by [ A.k1; col "rc" ] [ Agg.count |> as_ "n" ]);
    ("order_by k1, k2", Q.order_by [ A.k1; A.k2 ]);
    ("limit 5", Q.limit 5);
    ( "flat_map with ordinal",
      fun q ->
        q |> replicate ~ordinal:"n"
        |> Q.select [ A.k1; A.k2; A.v; col "n"; Fm.x ] );
    ("flat_map", fun q -> q |> replicate |> Q.select [ A.k1; A.k2; A.v; Fm.s ]);
    ("union with itself", fun q -> Q.union [ q; q |> Q.filter E.(A.v > int 0) ]);
    (* Window then a step relying on its order, made more frequent. *)
    ( "window k1 by k2, group_by k1, rc",
      fun q ->
        q
        |> Q.window ~within:[ A.k1 ] ~order_by:[ A.k2 ]
             [ Win.running_count E.(A.v > int 0) |> as_ "rc" ]
        |> Q.group_by [ A.k1; col "rc" ] [ Agg.count |> as_ "n" ] );
    ( "window k1 by k2, filter, order_by k1, k2",
      fun q ->
        q
        |> Q.window ~within:[ A.k1 ] ~order_by:[ A.k2 ]
             [
               Win.running_count ~exclusive:true E.(A.v > int 0) |> as_ "rc2";
               Win.index |> as_ "ix";
             ]
        |> Q.filter E.(A.v <> int 1)
        |> Q.order_by [ A.k1; A.k2 ] );
    ( "window k1 by k2, select without rc",
      fun q ->
        q
        |> Q.window ~within:[ A.k1 ] ~order_by:[ A.k2 ]
             [ Win.running_count E.(A.v > int 0) |> as_ "rc3" ]
        |> Q.select [ A.k1; A.k2; A.v ] );
  |]

(* Chained steps can join on repeated keys into millions of rows: seed 29 of the parallel
   test made 1.5 million rows, whose two lists of rows took 3 GB (the query itself, 0.2
   GB); seed 539 went beyond 2 GB in the engine itself (three joins then a sort, of some
   16 million rows by its key counts). A case is skipped (passes) when an upper bound of
   the rows of its query, before or after any step, exceeds [max_rows]. The bound comes
   from the rows of the tables (deduplicated for a unique layout), nothing is run: a join
   on k1 multiplies the rows by the largest number of rows of b sharing a k1 ([fan_out]), the
   row functions by 3 (replicate), the union with itself by 2; a step added to [steps]
   that can give more rows than it gets must be added to [step_rows]. With
   ENGINE_TEST_SKIPPED set, tests say on stderr which cases they skip. *)
let max_rows = 100_000

let step_rows name ~fan_out rows =
  match name with
  | "join b" -> rows * fan_out
  | "left_join b" -> rows * max 1 fan_out
  | "flat_map with ordinal" | "flat_map" -> 3 * rows
  | "union with itself" -> 2 * rows
  | "group_by ()" -> 1
  | _ -> rows

let fan_out b_rows =
  let counts = Hashtbl.create 16 in
  List.iter
    (fun r ->
      match R.get r 0 with
      | Value.Null -> ()
      | k ->
          Hashtbl.replace counts k
            (1 + Option.value ~default:0 (Hashtbl.find_opt counts k)))
    b_rows;
  Hashtbl.fold (fun _ n m -> max n m) counts 0

(* The query of the chosen steps over [q] (a step that does not apply left out), and the
   bound of its rows (at most [max_rows + 1]) at the step where it is largest; [rows]: the
   rows of [q]. *)
let apply_steps steps ~fan_out ~rows chosen q =
  List.fold_left
    (fun (q, rows, most) i ->
      let name, step = steps.(i) in
      match step q with
      | q' ->
          let rows = min (max_rows + 1) (step_rows name ~fan_out rows) in
          (q', rows, max most rows)
      | exception Query_error _ -> (q, rows, most))
    (q, rows, rows) chosen

let skipped name =
  if Option.is_some (Sys.getenv_opt "ENGINE_TEST_SKIPPED") then
    Printf.eprintf "\n%s: case skipped, more than %d rows\n%!" name max_rows;
  true

let properties_test =
  let gen =
    G.(
      tup5 gen_a_rows gen_b_rows (oneof_list layouts)
        (list_size (int_range 1 6)
           (int_range 0 (Array.length (steps (build_b [])) - 1)))
        gen_batch_size)
  in
  test ~count:500 "planner: claimed sorted_by and unique hold, at every step"
    gen
    (fun (_, _, _, steps, bs) ->
      Printf.sprintf "batch=%d steps=%s" bs
        (String.concat "," (List.map string_of_int steps)))
    (fun (a, b, layout, chosen, batch_size) ->
      let b_rows, tb = make_input build_b b_columns layout [ 0 ] b in
      let a_rows, ta = make_input build_a a_columns layout [ 0; 1 ] a in
      let steps = steps tb in
      let q = ref (Q.scan ta) in
      let fan_out = fan_out b_rows and bound = ref (List.length a_rows) in
      let exception Skipped in
      try
        List.for_all
          (fun i ->
            let name, step = steps.(i) in
            (* A step may not apply (a column was dropped): skip it. *)
            (match step !q with
            | q' ->
                q := q';
                bound := min (max_rows + 1) (step_rows name ~fan_out !bound)
            | exception Query_error _ -> ());
            if !bound > max_rows then raise Skipped;
            let p = Q.plan !q in
            let rows = Q.to_rows ~batch_size !q in
            let sorted = Plan.sorted_by_positions p in
            if not (holds_sorted rows sorted) then
              QCheck.Test.fail_reportf "after %s: not sorted by %s\n%s\n%s" name
                (String.concat ", " (Plan.sorted_by p))
                (Plan.to_string p) (show_rows rows);
            List.iter
              (fun m ->
                let without = List.filter (( <> ) m) sorted in
                if not (holds_sorted rows without) then
                  QCheck.Test.fail_reportf
                    "after %s: monotone column %d cannot be skipped\n%s\n%s"
                    name m (Plan.to_string p) (show_rows rows))
              (Plan.monotone_positions p);
            List.iter
              (fun key ->
                if not (holds_unique rows key) then
                  QCheck.Test.fail_reportf "after %s: not unique\n%s\n%s" name
                    (Plan.to_string p) (show_rows rows))
              (Plan.unique_positions p);
            true)
          chosen
      with Skipped -> skipped "planner")

(* ---- Out of core: results do not depend on the memory budget ---- *)

let scratch_dir =
  Filename.concat (Filename.get_temp_dir_name ()) "osm-ng-scratch"

let scratch_entries () =
  if Sys.file_exists scratch_dir then
    List.filter
      (fun f ->
        String.starts_with
          ~prefix:(Printf.sprintf "query.%d." (Unix.getpid ()))
          f)
      (Array.to_list (Sys.readdir scratch_dir))
  else []

(* Random queries (the steps of the property test), run without a budget and with a
   budget of a few bytes, which spills every buffered batch: sorts merge runs of one
   batch, merge joins read their right side from scratch files, lookup joins partition
   one chunk per partition. Same rows in the same order; no memory reserved and no
   scratch file left afterwards. *)
let budget_test =
  let gen =
    G.(
      tup5 gen_a_rows gen_b_rows (oneof_list layouts)
        (list_size (int_range 1 6)
           (int_range 0 (Array.length (steps (build_b [])) - 1)))
        (pair (oneof_list [ 3; 7; 64; 4096 ]) (oneof_list [ 1; 100; 5000 ])))
  in
  test ~count:200 "out of core: same rows under a tiny memory budget" gen
    (fun (_, _, _, steps, (bs, budget)) ->
      Printf.sprintf "batch=%d budget=%d steps=%s" bs budget
        (String.concat "," (List.map string_of_int steps)))
    (fun (a, b, layout, chosen, (batch_size, budget)) ->
      let b_rows, tb = make_input build_b b_columns layout [ 0 ] b in
      let a_rows, ta = make_input build_a a_columns layout [ 0; 1 ] a in
      let steps = steps tb in
      let q, _, most =
        apply_steps steps ~fan_out:(fan_out b_rows) ~rows:(List.length a_rows)
          chosen (Q.scan ta)
      in
      if most > max_rows then skipped "out of core"
      else
        let unlimited = Q.to_rows ~batch_size q in
        Config.set_memory_budget (Some budget);
        let limited =
          Fun.protect
            ~finally:(fun () -> Config.set_memory_budget None)
            (fun () -> Q.to_rows ~batch_size q)
        in
        if Engine_exec.Budget.reserved () <> 0 then
          QCheck.Test.fail_reportf "%d bytes still reserved"
            (Engine_exec.Budget.reserved ());
        if scratch_entries () <> [] then
          QCheck.Test.fail_reportf "scratch left: %s"
            (String.concat " " (scratch_entries ()));
        check_rows ~name:"budget" unlimited limited)

(* The same table, read in chunks of [rows] rows (as the row groups of a stored table),
   so that scans run in parallel. *)
let chunked rows def (t : Table.t) =
  if Table.length t = 0 then t
  else
    let all = Engine_plan.Table.read_chunk t 0 in
    let n = Table.length t in
    Engine_plan.Table.chunked def ~length:n ~chunk_rows:rows
      ~read:(fun i cols ->
        let pos = i * rows in
        let len = min rows (n - pos) in
        Array.of_list
          (List.map
             (fun j ->
               let (Engine_core.Column.Any c) = all.(j) in
               Engine_core.Column.Any (Engine_core.Column.sub c ~pos ~len))
             cols))
      ~sorted_by:(Engine_plan.Table.sorted_by t)
      ~unique:(Engine_plan.Table.unique t)
      ()

(* Random queries over chunked tables, on 1 domain and on several, with or without a
   memory budget: the same rows in the same order. *)
let domains_test =
  let gen =
    G.(
      tup5 gen_a_rows gen_b_rows (oneof_list layouts)
        (list_size (int_range 1 6)
           (int_range 0 (Array.length (steps (build_b [])) - 1)))
        (quad
           (oneof_list [ 3; 64; 4096 ])
           (int_range 1 20)
           (oneof_list [ 2; 4 ])
           (oneof_list [ None; Some 1; Some 2000 ])))
  in
  test ~count:200 "parallel: same rows on 1 and several domains" gen
    (fun (_, _, _, steps, (bs, rows, d, budget)) ->
      Printf.sprintf "batch=%d chunk=%d domains=%d budget=%s steps=%s" bs rows d
        (match budget with None -> "none" | Some b -> string_of_int b)
        (String.concat "," (List.map string_of_int steps)))
    (fun (a, b, layout, chosen, (batch_size, rows, domains, budget)) ->
      if Table.length (build_a a) = 0 then true
      else
        let b_rows, tb = make_input build_b b_columns layout [ 0 ] b in
        let tb = chunked rows B.def tb in
        let a_rows, ta = make_input build_a a_columns layout [ 0; 1 ] a in
        let ta = chunked rows A.def ta in
        let steps = steps tb in
        let q, _, most =
          apply_steps steps ~fan_out:(fan_out b_rows) ~rows:(List.length a_rows)
            chosen (Q.scan ta)
        in
        if most > max_rows then skipped "parallel"
        else
          let sequential = Q.to_rows ~batch_size q in
          Config.set_domains domains;
          Config.set_memory_budget budget;
          (* Chunks of a parallel group_by or window: of a few rows, so that runs are cut. *)
          Config.set_parallel_chunk_rows (1 + (rows mod 7));
          let parallel =
            Fun.protect
              ~finally:(fun () ->
                Config.set_domains 1;
                Config.set_memory_budget None;
                Config.set_parallel_chunk_rows 65_536)
              (fun () -> Q.to_rows ~batch_size q)
          in
          Engine_exec.Budget.reserved () = 0
          && scratch_entries () = []
          && check_rows ~name:"domains" sequential parallel)

(* An empty right side, under a budget already exceeded by other operators (seed
   487056102 of the test above: a left join on both branches of a union under a sort,
   budget of 1 byte; the sort buffering the rows of the first branch is enough, on one
   domain as on two). Its index of 0 bytes then did not fit, the lookup
   join was partitioned, and its one partition had no right chunk: Invalid_argument
   "index out of bounds". Every kind of join, by lookup (unique int key) or merge, on 1
   and 2 domains, with and without a reservation held beyond the budget: the rows of
   the reference, in the left order for a lookup join. *)
let empty_right_tests () =
  let a_rows =
    [
      [ Value.Int 1; Value.String "x"; Value.Int 2; Value.Float 0.5 ];
      [ Value.Null; Value.String "y"; Value.Int (-1); Value.Null ];
      [ Value.Int 0; Value.String "x"; Value.Int 5; Value.Float 2.25 ];
    ]
  in
  let ta = chunked 1 A.def (build_a a_rows) in
  let unique_b = build_b ~unique:(Exprs.of_list [ E.Any B.k1 ]) [] in
  let plain_b = build_b [] in
  let failures = ref [] in
  List.iter
    (fun (kind, join) ->
      List.iter
        (fun (tb, lookup) ->
          let q = Q.scan ta |> join ~on:(on_of K1) (Q.scan tb) in
          let is_lookup =
            Plan.count
              (function Plan.Lookup_join _ -> true | _ -> false)
              (Q.plan q)
            = 1
          in
          (* Semi and anti joins look up a non-unique right side too. *)
          if lookup && not is_lookup then
            failwith "empty right side: not a lookup join";
          let expected =
            R.join kind ~lkeys:[ 0 ] ~rkeys:[ 0 ] ~right_width:4 a_rows []
          in
          let union =
            Q.union [ q; q |> Q.filter E.(A.v > int 0) ] |> Q.order_by [ A.v ]
          in
          let union_expected =
            R.sort_by [ 2 ]
              (expected
              @ List.filter
                  (fun r ->
                    match R.get r 2 with Value.Int v -> v > 0 | _ -> false)
                  expected)
          in
          List.iter
            (fun (domains, budget, held) ->
              Config.set_domains domains;
              Config.set_memory_budget budget;
              Engine_exec.Budget.force held;
              let run q =
                match Q.to_rows ~batch_size:64 q with
                | rows -> Ok rows
                | exception e -> Error (Printexc.to_string e)
              in
              let rows, union_rows =
                Fun.protect
                  ~finally:(fun () ->
                    Engine_exec.Budget.release held;
                    Config.set_domains 1;
                    Config.set_memory_budget None)
                  (fun () -> (run q, run union))
              in
              let ok rows expected ~ordered =
                match rows with
                | Ok rows ->
                    if ordered then rows = expected
                    else R.sort_rows rows = R.sort_rows expected
                | Error _ -> false
              in
              if
                not
                  (ok rows expected ~ordered:is_lookup
                  && ok union_rows union_expected ~ordered:true
                  && Engine_exec.Budget.reserved () = 0
                  && scratch_entries () = [])
              then
                failures :=
                  Printf.sprintf "%s %s domains=%d budget=%s held=%d: %s"
                    (kind_name kind)
                    (if is_lookup then "lookup" else "merge")
                    domains
                    (match budget with
                    | None -> "none"
                    | Some b -> string_of_int b)
                    held
                    (match (rows, union_rows) with
                    | Error e, _ | _, Error e -> e
                    | Ok _, Ok _ -> "wrong rows, reservation or scratch left")
                  :: !failures)
            [
              (1, None, 0);
              (1, Some 1, 0);
              (1, Some 1, 64);
              (2, Some 1, 0);
              (2, Some 1, 64);
              (2, Some 2000, 4000);
            ])
        [ (unique_b, true); (plain_b, false) ])
    [
      (R.Inner, Q.join);
      (R.Left, Q.left_join);
      (R.Semi, Q.semi_join);
      (R.Anti, Q.anti_join);
    ];
  if !failures <> [] then failwith (String.concat "\n" (List.rev !failures))

(* The failing run itself: the test above with the state the runner makes from
   [--seed 487056102] (its cases change if the generators do). *)
let domains_seed_test () =
  QCheck2.Test.check_exn ~rand:(Random.State.make [| 487056102 |]) domains_test

(* An empty right side is not partitioned: under a budget exceeded by other operators (a
   held reservation), a lookup join of thousands of left rows writes no scratch file
   (partitioned, it spilled every left row and merged them back), on 1 and 2 domains,
   every kind; the rows of the reference in the left order, nothing left reserved. *)
let empty_right_no_spill_tests () =
  let a_rows =
    List.init 5000 (fun i ->
        [
          (if i mod 11 = 0 then Value.Null else Value.Int (i mod 97));
          Value.String (if i mod 3 = 0 then "x" else "y");
          Value.Int i;
          Value.Float 0.5;
        ])
  in
  let ta = chunked 512 A.def (build_a a_rows) in
  let tb = build_b ~unique:(Exprs.of_list [ E.Any B.k1 ]) [] in
  let failures = ref [] in
  List.iter
    (fun (kind, join) ->
      let q = Q.scan ta |> join ~on:(on_of K1) (Q.scan tb) in
      if
        Plan.count
          (function Plan.Lookup_join _ -> true | _ -> false)
          (Q.plan q)
        <> 1
      then failwith "empty right side: not a lookup join";
      let expected =
        R.join kind ~lkeys:[ 0 ] ~rkeys:[ 0 ] ~right_width:4 a_rows []
      in
      List.iter
        (fun domains ->
          Config.set_domains domains;
          Config.set_memory_budget (Some 1);
          Engine_exec.Budget.force 64;
          Atomic.set Engine_exec.Scratch.max_peak 0;
          let rows =
            Fun.protect
              ~finally:(fun () ->
                Engine_exec.Budget.release 64;
                Config.set_domains 1;
                Config.set_memory_budget None)
              (fun () -> Q.to_rows ~batch_size:64 q)
          in
          let spilled = Atomic.get Engine_exec.Scratch.max_peak in
          if
            not
              (rows = expected && spilled = 0
              && Engine_exec.Budget.reserved () = 0
              && scratch_entries () = [])
          then
            failures :=
              Printf.sprintf
                "%s domains=%d: %d rows (%d expected), %d scratch bytes"
                (kind_name kind) domains (List.length rows)
                (List.length expected) spilled
              :: !failures)
        [ 1; 2 ])
    [
      (R.Inner, Q.join);
      (R.Left, Q.left_join);
      (R.Semi, Q.semi_join);
      (R.Anti, Q.anti_join);
    ];
  if !failures <> [] then failwith (String.concat "\n" (List.rev !failures))

(* Lookup joins whose right side does not fit: partitioned by key range, the outputs
   merged back into the left order. Larger inputs with spread keys, unsorted on both
   sides, so that the right side spills into many partitions. *)
module Lk = struct
  let def = Table.define "lk"
  let k = Table.int def "k"
  let x = Table.int def "x"
end

module Rk = struct
  let def = Table.define "rk"
  let k = Table.int def "k"
  let y = Table.string def "y"
end

let partitioned_lookup_test =
  let gen =
    G.(
      let* n = int_range 0 1500 in
      let* m = int_range 0 1500 in
      let* left =
        list_size (return n) (pair (option ~ratio:0.95 (int_range 0 2000)) int)
      in
      let* kind = oneof_list [ R.Inner; R.Left; R.Semi; R.Anti ] in
      (* Semi and anti joins do not need a unique right side: keys then repeat. *)
      let repeat = match kind with R.Semi | R.Anti -> 3 | _ -> 1 in
      let* right =
        shuffle_list (List.init (m * repeat) (fun i -> (2 * (i / repeat)) + 1))
      in
      let+ params =
        pair (oneof_list [ 7; 64; 512 ]) (oneof_list [ 1; 3000; 40000 ])
      in
      (left, right, kind, params))
  in
  QCheck.Test.make
    ~name:"lookup join: partitioned under a tiny budget = reference" ~count:150
    (arb gen (fun (l, r, kind, (bs, budget)) ->
         Printf.sprintf "%s left=%d right=%d batch=%d budget=%d"
           (kind_name kind) (List.length l) (List.length r) bs budget))
    (fun (left, right, kind, (batch_size, budget)) ->
      let lt =
        Table.build Lk.def
          [
            Table.values_opt Lk.k (List.map fst left);
            Table.values Lk.x (List.map snd left);
          ]
      in
      let rt =
        Table.build Rk.def
          ~unique:(match kind with R.Inner | R.Left -> [ Rk.k ] | _ -> [])
          [
            Table.values Rk.k right;
            Table.values Rk.y
              (List.map (fun k -> string_of_int (k mod 97)) right);
          ]
      in
      let join =
        match kind with
        | R.Inner -> Q.join
        | R.Left -> Q.left_join
        | R.Semi -> Q.semi_join
        | R.Anti -> Q.anti_join
      in
      let q = Q.scan lt |> join ~on:[ (Lk.k, Rk.k) ] (Q.scan rt) in
      let lrows =
        List.map
          (fun (k, x) ->
            [
              (match k with Some k -> Value.Int k | None -> Value.Null);
              Value.Int x;
            ])
          left
      and rrows =
        List.map
          (fun k -> [ Value.Int k; Value.String (string_of_int (k mod 97)) ])
          right
      in
      let expected =
        R.join kind ~lkeys:[ 0 ] ~rkeys:[ 0 ] ~right_width:2 lrows rrows
      in
      let limited q =
        Config.set_memory_budget (Some budget);
        Fun.protect
          ~finally:(fun () -> Config.set_memory_budget None)
          (fun () -> Q.to_rows ~batch_size q)
      in
      let actual = limited q in
      (* The right side as a stored table of several chunks (read in place when too large
         for the budget), unsorted, then sorted and declared so. *)
      let sorted_rt =
        let right = List.sort compare right in
        Table.build Rk.def ~sorted_by:[ Rk.k ]
          ~unique:(match kind with R.Inner | R.Left -> [ Rk.k ] | _ -> [])
          [
            Table.values Rk.k right;
            Table.values Rk.y
              (List.map (fun k -> string_of_int (k mod 97)) right);
          ]
      in
      let from_tables =
        List.map
          (fun t ->
            limited
              (Q.scan lt
              |> join ~on:[ (Lk.k, Rk.k) ] (Q.scan (chunked 37 Rk.def t))))
          [ rt; sorted_rt ]
      in
      Plan.count (function Plan.Lookup_join _ -> true | _ -> false) (Q.plan q)
      = 1
      && Engine_exec.Budget.reserved () = 0
      && scratch_entries () = []
      && check_rows ~name:"partitioned lookup" expected actual
      && List.for_all
           (check_rows ~name:"partitioned lookup, chunked right table" expected)
           from_tables)

(* The same on several domains, with a right side of wide rows (a list column) too large
   for the budget and a left side large enough that the partitions' outputs are merged
   back by ranges of left positions on the pool. Same rows in the same order as on one
   domain without budget. *)
module Rw = struct
  let def = Table.define "rw"
  let k = Table.int def "k"
  let ys = Table.list def Type.int "ys"
end

let parallel_partitioned_lookup_test =
  QCheck.Test.make
    ~name:
      "lookup join: partitioned on several domains, outputs merged by ranges"
    ~count:30
    (arb
       G.(
         quad (int_range 6000 16000) (int_range 2000 5000) (int_range 2 4)
           (pair
              (oneof_list [ 16; 64; 512 ])
              (oneof_list [ 150_000; 300_000; 600_000 ])))
       (fun (n, m, d, (bs, budget)) ->
         Printf.sprintf "left=%d right=%d domains=%d batch=%d budget=%d" n m d
           bs budget))
    (fun (n, m, domains, (batch_size, budget)) ->
      let st = Random.State.make [| n; m; domains |] in
      let lt =
        Table.build Lk.def
          [
            Table.values_opt Lk.k
              (List.init n (fun _ ->
                   if Random.State.int st 30 = 0 then None
                   else Some (Random.State.int st (2 * m))));
            Table.values Lk.x (List.init n Fun.id);
          ]
      in
      let keys = Array.init m (fun i -> 2 * i) in
      for i = m - 1 downto 1 do
        let j = Random.State.int st (i + 1) in
        let t = keys.(i) in
        keys.(i) <- keys.(j);
        keys.(j) <- t
      done;
      let rt =
        Table.build Rw.def ~unique:[ Rw.k ]
          [
            Table.values Rw.k (Array.to_list keys);
            Table.values Rw.ys
              (List.map
                 (fun k -> List.init 30 (fun i -> k + i))
                 (Array.to_list keys));
          ]
      in
      let q = Q.scan lt |> Q.left_join ~on:[ (Lk.k, Rw.k) ] (Q.scan rt) in
      let sequential = Q.to_rows ~batch_size q in
      Config.set_domains domains;
      Config.set_memory_budget (Some budget);
      let parallel =
        Fun.protect
          ~finally:(fun () ->
            Config.set_domains 1;
            Config.set_memory_budget None)
          (fun () -> Q.to_rows ~batch_size q)
      in
      Plan.count (function Plan.Lookup_join _ -> true | _ -> false) (Q.plan q)
      = 1
      && check_rows ~name:"partitioned, parallel" sequential parallel
      && (Engine_exec.Budget.reserved () = 0
         || QCheck.Test.fail_reportf "%d bytes still reserved"
              (Engine_exec.Budget.reserved ()))
      && (scratch_entries () = []
         || QCheck.Test.fail_reportf "scratch left: %s"
              (String.concat " " (scratch_entries ()))))

(* Joins in parallel pipelines: the left rows cut into pieces (the row groups of a
   chunked scan, or pieces of a sort's output of [chunk_rows] rows), each piece joined in
   a pool task, the merge join seeking its first key in the shared right side; then a
   projection and a filter above the join, in the same tasks. Keys repeat on both sides
   (runs straddle pieces and right chunks), with nulls, on an int key or a string and an
   int; the right side a chunked stored table (read in place) or a filtered one (copied
   to a store, spilled under a budget). Same rows in the same order as on one domain,
   and the reference's rows. *)
let parallel_join_test =
  let gen =
    G.(
      let key = option ~ratio:0.9 (int_range 0 30) in
      let k2 = option ~ratio:0.95 (oneof_list [ "a"; "b"; "c" ]) in
      let row = triple key k2 (int_range (-5) 50) in
      let* n = int_range 0 500 in
      let* m = int_range 0 400 in
      let* left = list_size (return n) row in
      let* right = list_size (return m) row in
      let* kind = oneof_list [ R.Inner; R.Left; R.Semi; R.Anti ] in
      let* keys = oneof_list [ K1; K12 ] in
      let* left_sorted = bool in
      let* right_filtered = bool in
      let+ params =
        quad
          (oneof_list [ 1; 2; 7; 64 ])
          (pair (int_range 1 40) (int_range 1 40))
          (oneof_list [ 2; 3; 4 ])
          (pair
             (oneof_list [ None; Some 500; Some 20_000 ])
             (oneof_list [ 1; 3; 50; 65_536 ]))
      in
      (left, right, kind, keys, left_sorted, right_filtered, params))
  in
  QCheck.Test.make
    ~name:"parallel joins: pieces joined by tasks = one domain = reference"
    ~count:300
    (arb gen (fun (l, r, kind, keys, ls, rf, (bs, (lc, rc), d, (budget, cr))) ->
         Printf.sprintf
           "%s %s left=%d (sorted %b, chunk %d) right=%d (filtered %b, chunk \
            %d) batch=%d domains=%d budget=%s chunk_rows=%d"
           (kind_name kind)
           (match keys with K1 -> "k1" | _ -> "k1,k2")
           (List.length l) ls lc (List.length r) rf rc bs d
           (match budget with None -> "none" | Some b -> string_of_int b)
           cr))
    (fun ( left,
           right,
           kind,
           keys,
           left_sorted,
           right_filtered,
           (batch_size, (lc, rc), domains, (budget, chunk_rows)) )
       ->
      let to_row (k, s, v) =
        [
          (match k with Some k -> Value.Int k | None -> Value.Null);
          (match s with Some s -> Value.String s | None -> Value.Null);
          Value.Int v;
        ]
      in
      let a = List.map (fun r -> to_row r @ [ Value.Float 0.5 ]) left in
      let b =
        List.map (fun r -> to_row r @ [ Value.List [ Value.Int 1 ] ]) right
      in
      let pos = key_positions keys in
      let a, ta =
        if left_sorted then
          sorted_table
            (fun ~sorted_by rows -> build_a ~sorted_by rows)
            a_columns pos a
        else (a, build_a a)
      in
      let b, tb =
        sorted_table
          (fun ~sorted_by rows -> build_b ~sorted_by rows)
          b_columns pos b
      in
      let ta = chunked lc A.def ta and tb = chunked rc B.def tb in
      let right_q, b =
        if right_filtered then
          ( Q.scan tb |> Q.filter E.(B.w > int 3),
            List.filter
              (fun r ->
                match R.get r 2 with Value.Int w -> w > 3 | _ -> false)
              b )
        else (Q.scan tb, b)
      in
      let join =
        match kind with
        | R.Inner -> Q.join
        | R.Left -> Q.left_join
        | R.Semi -> Q.semi_join
        | R.Anti -> Q.anti_join
      in
      let q =
        Q.scan ta
        |> join ~on:(on_of keys) right_q
        |> Q.with_column "c" E.(A.v * int 2)
        |> Q.filter E.(col "c" <> int 8)
      in
      let width = match kind with R.Inner | R.Left -> 8 | _ -> 4 in
      let expected =
        R.join kind ~lkeys:pos ~rkeys:pos ~right_width:4 a b
        |> List.map (fun r ->
            r
            @ [
                (match R.get r 2 with
                | Value.Int v -> Value.Int (2 * v)
                | _ -> Value.Null);
              ])
        |> List.filter (fun r -> R.get r width <> Value.Int 8)
      in
      let sequential = Q.to_rows ~batch_size q in
      Config.set_domains domains;
      Config.set_memory_budget budget;
      Config.set_parallel_chunk_rows chunk_rows;
      let parallel =
        Fun.protect
          ~finally:(fun () ->
            Config.set_domains 1;
            Config.set_memory_budget None;
            Config.set_parallel_chunk_rows 65_536)
          (fun () -> Q.to_rows ~batch_size q)
      in
      check_bags ~name:"reference" expected sequential
      && check_rows ~name:"parallel" sequential parallel
      && (Engine_exec.Budget.reserved () = 0
         || QCheck.Test.fail_reportf "%d bytes still reserved"
              (Engine_exec.Budget.reserved ()))
      && (scratch_entries () = []
         || QCheck.Test.fail_reportf "scratch left: %s"
              (String.concat " " (scratch_entries ()))))

(* A limit over a parallel join stops the query early: the pieces in flight are waited
   for before the right side's store is freed; nothing stays reserved. *)
let parallel_join_limit_test =
  QCheck.Test.make
    ~name:"parallel joins: a limit stops early, releasing everything" ~count:60
    (arb
       G.(triple (int_range 0 3000) (int_range 0 50) (oneof_list [ 2; 4 ]))
       (fun (n, k, d) -> Printf.sprintf "n=%d limit=%d domains=%d" n k d))
    (fun (n, k, domains) ->
      let lt =
        chunked 50 Lk.def
          (Table.build Lk.def ~sorted_by:[ Lk.k ]
             [
               Table.values_opt Lk.k (List.init n (fun i -> Some (i / 3)));
               Table.values Lk.x (List.init n Fun.id);
             ])
      in
      let rt =
        chunked 20 Rk.def
          (Table.build Rk.def ~sorted_by:[ Rk.k ]
             [
               Table.values Rk.k (List.init 2000 (fun i -> i / 2));
               Table.values Rk.y (List.init 2000 string_of_int);
             ])
      in
      let q =
        Q.scan lt
        |> Q.join ~on:[ (Lk.k, Rk.k) ] (Q.scan rt |> Q.filter E.(Rk.k >= int 0))
        |> Q.limit k
      in
      let sequential = Q.to_rows q in
      Config.set_memory_budget (Some 3000);
      Config.set_domains domains;
      Config.set_parallel_chunk_rows 7;
      let parallel =
        Fun.protect
          ~finally:(fun () ->
            Config.set_memory_budget None;
            Config.set_domains 1;
            Config.set_parallel_chunk_rows 65_536)
          (fun () -> Q.to_rows q)
      in
      check_rows ~name:"limit" sequential parallel
      && (Engine_exec.Budget.reserved () = 0
         || QCheck.Test.fail_reportf "%d bytes still reserved"
              (Engine_exec.Budget.reserved ()))
      && (scratch_entries () = []
         || QCheck.Test.fail_reportf "scratch left: %s"
              (String.concat " " (scratch_entries ()))))

(* Sorts spilling runs whose final merge runs by ranges of keys on several domains: narrow
   rows (the data a quarter of what buffering them reserves), a budget between the two,
   so that runs are written and the ranges in flight fit. Keys repeat (ties keep the
   input order), with nulls. Same rows in the same order as on one domain without budget,
   and the reference's stable sort. *)
let parallel_sort_merge_test =
  QCheck.Test.make
    ~name:"sorts: spilled runs merged by ranges on the pool = one domain"
    ~count:60
    (arb
       G.(
         quad (int_range 2000 12000)
           (oneof_list [ 5; 300; 100_000 ])
           (int_range 2 4)
           (pair (oneof_list [ 16; 64; 256 ]) (int_range 18 40)))
       (fun (n, keys, d, (bs, per)) ->
         Printf.sprintf "n=%d keys=%d domains=%d batch=%d budget=%d*n" n keys d
           bs per))
    (fun (n, nkeys, domains, (batch_size, per_row)) ->
      let st = Random.State.make [| n; nkeys; domains |] in
      let ks =
        List.init n (fun _ ->
            if Random.State.int st 20 = 0 then None
            else Some (Random.State.int st nkeys))
      in
      let lt =
        Table.build Lk.def
          [ Table.values_opt Lk.k ks; Table.values Lk.x (List.init n Fun.id) ]
      in
      let q = Q.scan lt |> Q.order_by [ Lk.k ] in
      let expected =
        List.stable_sort compare (List.mapi (fun i k -> (k, i)) ks)
        |> List.map (fun (k, i) ->
            [
              (match k with Some k -> Value.Int k | None -> Value.Null);
              Value.Int i;
            ])
      in
      let sequential = Q.to_rows ~batch_size q in
      Config.set_domains domains;
      Config.set_memory_budget (Some (per_row * n));
      let parallel =
        Fun.protect
          ~finally:(fun () ->
            Config.set_domains 1;
            Config.set_memory_budget None)
          (fun () -> Q.to_rows ~batch_size q)
      in
      check_rows ~name:"reference" expected sequential
      && check_rows ~name:"parallel" sequential parallel
      && (Engine_exec.Budget.reserved () = 0
         || QCheck.Test.fail_reportf "%d bytes still reserved"
              (Engine_exec.Budget.reserved ()))
      && (scratch_entries () = []
         || QCheck.Test.fail_reportf "scratch left: %s"
              (String.concat " " (scratch_entries ()))))

(* A failure in the middle of a query (a user function raising on some row), under a
   tiny budget (sorts spilling runs, written by tasks on several domains, join build sides
   spilled): the exception comes out unchanged, nothing stays reserved, no scratch file
   is left. *)
exception Boom of int

let failure_test =
  QCheck.Test.make
    ~name:"out of core: a failing query releases its memory and scratch files"
    ~count:60
    (arb
       G.(
         quad (int_range 50 3000) (int_range 0 3000)
           (oneof_list [ 1; 3 ])
           (oneof_list [ 7; 64 ]))
       (fun (n, k, d, bs) ->
         Printf.sprintf "n=%d fail at %d domains=%d batch=%d" n k d bs))
    (fun (n, k, domains, batch_size) ->
      let lt =
        chunked 100 Lk.def
          (Table.build Lk.def
             [
               Table.values_opt Lk.k
                 (List.init n (fun i -> Some (i * 7919 mod 1000)));
               Table.values Lk.x (List.init n Fun.id);
             ])
      in
      let rt =
        Table.build Rk.def ~unique:[ Rk.k ]
          [
            Table.values Rk.k (List.init 1000 (fun i -> 999 - i));
            Table.values Rk.y (List.init 1000 string_of_int);
          ]
      in
      let fails =
        E.func1 "boom" Type.int Type.int (fun x ->
            if x = k then raise (Boom x) else x)
      in
      let q =
        Q.scan lt
        |> Q.with_column "y" (fails Lk.x)
        |> Q.order_by [ Lk.k; col "y" ]
        |> Q.join ~on:[ (Lk.k, Rk.k) ] (Q.scan rt |> Q.order_by [ Rk.y ])
        |> Q.order_by [ Rk.y; Lk.x ]
      in
      Config.set_memory_budget (Some 2000);
      Config.set_domains domains;
      let outcome =
        Fun.protect
          ~finally:(fun () ->
            Config.set_memory_budget None;
            Config.set_domains 1)
          (fun () ->
            match Q.to_rows ~batch_size q with
            | _ -> None
            | exception Boom x -> Some x)
      in
      (outcome = if k < n then Some k else None)
      && (Engine_exec.Budget.reserved () = 0
         || QCheck.Test.fail_reportf "%d bytes still reserved"
              (Engine_exec.Budget.reserved ()))
      && (scratch_entries () = []
         || QCheck.Test.fail_reportf "scratch left: %s"
              (String.concat " " (scratch_entries ()))))

(* ---- Planner: sort elision (fixed plans) ---- *)

module Wn = struct
  let def = Table.define "way_nodes"
  let way = Table.int def "way"
  let seq = Table.int def "seq"
  let node = Table.int def "node"

  let table =
    Table.build def ~sorted_by:[ way; seq ] ~unique:[ way; seq ]
      [
        Table.values way [ 1; 1; 2; 2; 2 ];
        Table.values seq [ 0; 1; 0; 1; 2 ];
        Table.values node [ 7; 8; 8; 9; 7 ];
      ]
end

module Nd = struct
  let def = Table.define "nodes"
  let id = Table.int def "id"
  let x = Table.int def "x"

  let table =
    Table.build def ~sorted_by:[ id ] ~unique:[ id ]
      [ Table.values id [ 7; 8; 9 ]; Table.values x [ 70; 80; 90 ] ]
end

let expect name cond =
  if not cond then failwith ("planner check failed: " ^ name)

let elision_tests () =
  let wn = Q.scan Wn.table and nd = Q.scan Nd.table in
  expect "order_by declared order"
    (sorts (wn |> Q.order_by [ Wn.way; Wn.seq ]) = 0);
  expect "order_by prefix" (sorts (wn |> Q.order_by [ Wn.way ]) = 0);
  expect "order_by beyond a unique prefix"
    (sorts (wn |> Q.order_by [ Wn.way; Wn.seq; Wn.node ]) = 0);
  expect "order_by other column" (sorts (wn |> Q.order_by [ Wn.seq ]) = 1);
  expect "order_by through filter and select"
    (sorts
       (wn
       |> Q.filter E.(Wn.node > int 7)
       |> Q.select [ Wn.way; Wn.seq ]
       |> Q.order_by [ Wn.way ])
    = 0);
  expect "order_by after rename keeps the order"
    (sorts
       (wn |> Q.select [ Wn.way |> as_ "w"; Wn.seq ] |> Q.order_by [ col "w" ])
    = 0);
  expect "order_by twice"
    (sorts (wn |> Q.order_by [ Wn.node ] |> Q.order_by [ Wn.node ]) = 1);
  expect "merge join, both sorted"
    (sorts (wn |> Q.semi_join ~on:[ (Wn.way, Wn.way) ] (wn |> Q.alias "w")) = 0);
  let lookups q =
    Plan.count (function Plan.Lookup_join _ -> true | _ -> false) (Q.plan q)
  in
  expect
    "lookup join: right side unique on an int key, left side not sorted on it"
    (sorts (wn |> Q.join ~on:[ (Wn.node, Nd.id) ] nd) = 0
    && lookups (wn |> Q.join ~on:[ (Wn.node, Nd.id) ] nd) = 1);
  expect "lookup join keeps the left order: no sort to order back"
    (sorts
       (wn
       |> Q.join ~on:[ (Wn.node, Nd.id) ] nd
       |> Q.order_by [ Wn.way; Wn.seq ])
    = 0);
  expect "lookup left join"
    (sorts (wn |> Q.left_join ~on:[ (Wn.node, Nd.id) ] nd) = 0
    && lookups (wn |> Q.left_join ~on:[ (Wn.node, Nd.id) ] nd) = 1);
  expect "lookup semi join: right side need not be unique"
    (sorts (nd |> Q.semi_join ~on:[ (Nd.id, Wn.node) ] wn) = 0
    && lookups (nd |> Q.semi_join ~on:[ (Nd.id, Wn.node) ] wn) = 1);
  expect "merge join, both sorted: no lookup"
    (lookups (wn |> Q.semi_join ~on:[ (Wn.way, Wn.way) ] (wn |> Q.alias "w"))
    = 0);
  expect "merge join, right side not unique: both sorted"
    (sorts (wn |> Q.join ~on:[ (Wn.node, Wn.node) ] (wn |> Q.alias "w")) = 2
    && lookups (wn |> Q.join ~on:[ (Wn.node, Wn.node) ] (wn |> Q.alias "w")) = 0
    );
  expect "merge join, two keys: no lookup"
    (lookups
       (wn
       |> Q.join ~on:[ (Wn.node, Wn.node); (Wn.seq, Wn.seq) ] (wn |> Q.alias "w")
       )
    = 0);
  expect "join keys in the inputs' common order"
    (sorts
       (wn
       |> Q.join ~on:[ (Wn.seq, Wn.seq); (Wn.way, Wn.way) ] (wn |> Q.alias "w")
       )
    = 0);
  expect "group_by sorted input"
    (sorts (wn |> Q.group_by [ Wn.way ] [ Agg.count ]) = 0);
  expect "group_by keys in any order"
    (sorts (wn |> Q.group_by [ Wn.seq; Wn.way ] [ Agg.count ]) = 0);
  expect "group_by unsorted input"
    (sorts (wn |> Q.group_by [ Wn.node ] [ Agg.count ]) = 1);
  expect "group_by then order_by keys"
    (sorts (wn |> Q.group_by [ Wn.node ] [ Agg.count ] |> Q.order_by [ Wn.node ])
    = 1);
  let unique_unsorted = wn |> Q.order_by [ Wn.node ] in
  expect "group_by on a unique key needs no adjacency"
    (sorts (unique_unsorted |> Q.group_by [ Wn.seq; Wn.way ] [ Agg.count ]) = 1);
  expect "distinct on unique input is dropped"
    (Plan.count (( = ) Plan.Distinct) (Q.plan (wn |> Q.distinct)) = 0);
  expect "distinct on non-unique input"
    (Plan.count (( = ) Plan.Distinct)
       (Q.plan (wn |> Q.select [ Wn.way ] |> Q.distinct))
     = 1
    && sorts (wn |> Q.select [ Wn.way ] |> Q.distinct) = 0);
  let p = Q.plan (wn |> Q.join ~on:[ (Wn.node, Nd.id) ] nd) in
  expect "join keeps left uniqueness when the right side is unique on the key"
    (Plan.unique p = [ [ "way_nodes.way"; "way_nodes.seq" ] ]);
  expect "join output sorted like its left input"
    (Plan.sorted_by p = [ "way_nodes.way"; "way_nodes.seq" ]);
  (* A union of sorted inputs tagged by increasing constants is sorted by tag then key. *)
  let tagged tag q =
    q
    |> Q.select
         [ E.string tag |> as_ "kind"; Wn.way |> as_ "id"; Wn.seq |> as_ "k" ]
  in
  let nodes tag =
    nd
    |> Q.select
         [ E.string tag |> as_ "kind"; Nd.id |> as_ "id"; Nd.x |> as_ "k" ]
  in
  let u = Q.union [ tagged "a" wn; nodes "b" ] in
  expect
    "union tagged by increasing constants: sorted by tag, then the common key"
    (Plan.sorted_by (Q.plan u) = [ "kind"; "id" ]
    && sorts (u |> Q.order_by [ col "kind"; col "id" ]) = 0
    && sorts
         (u
         |> Q.group_by
              [ col ~ty:Type.string "kind"; col ~ty:Type.int "id" ]
              [ Agg.count ])
       = 0);
  expect "union tagged by increasing constants: rows in that order"
    (let rows = Q.to_rows u in
     rows = R.sort_by [ 0; 1 ] rows);
  expect "union tagged: unique on tag and a key unique in every input"
    (Plan.unique (Q.plan u) = [ [ "kind"; "id"; "k" ] ]
    && Plan.unique
         (Q.plan
            (Q.union
               [
                 tagged "a" wn;
                 wn
                 |> Q.select
                      [
                        E.string "b" |> as_ "kind";
                        Wn.way |> as_ "id";
                        Wn.node |> as_ "k";
                      ];
               ]))
       = []);
  expect "union with decreasing or repeated tags: no order"
    (Plan.sorted_by (Q.plan (Q.union [ nodes "b"; tagged "a" wn ])) = []
    && Plan.sorted_by (Q.plan (Q.union [ tagged "a" wn; nodes "a" ])) = []);
  expect "union without a constant column: no order"
    (Plan.sorted_by
       (Q.plan
          (Q.union [ wn |> Q.select [ Wn.way ]; wn |> Q.select [ Wn.way ] ]))
    = [])

(* ---- The second sketch's join, resolved by the naming rule ---- *)

let naming_tests () =
  let wn = Q.scan Wn.table in
  let refcount = wn |> Q.group_by [ Wn.node ] [ Agg.count |> as_ "uses" ] in
  let marked =
    wn
    |> Q.join ~on:[ (Wn.node, Wn.node) ] (refcount |> Q.alias "rc")
    |> Q.order_by [ Wn.way; Wn.seq ]
    |> Q.with_column "is_vertex" E.(col "uses" >= int 2)
  in
  expect "columns"
    (Q.columns marked
    = [
        "way_nodes.way";
        "way_nodes.seq";
        "way_nodes.node";
        "rc.node";
        "rc.uses";
        "is_vertex";
      ]);
  let rows =
    Q.to_rows
      (marked
      |> Q.select [ Wn.node; col "rc.node" |> as_ "rc_node"; col "is_vertex" ])
  in
  expect "sketch 2 join"
    (rows
    = Value.
        [
          [ Int 7; Int 7; Bool true ];
          [ Int 8; Int 8; Bool true ];
          [ Int 8; Int 8; Bool true ];
          [ Int 9; Int 9; Bool false ];
          [ Int 7; Int 7; Bool true ];
        ]);
  (* Typed access to results. *)
  let seen = ref [] in
  Q.iter_rows
    (fun r ->
      seen :=
        ( Row.get r Wn.way,
          Row.get r (col ~ty:Type.int "rc.uses"),
          Row.get r (col ~ty:Type.bool "is_vertex") )
        :: !seen)
    marked;
  expect "rows"
    (List.rev !seen
    = [ (1, 2, true); (1, 2, true); (2, 2, true); (2, 1, false); (2, 2, true) ]
    );
  let total = ref 0 in
  Q.iter_batches ~batch_size:2
    (fun b ->
      let s = Batch.column b Wn.seq in
      for i = 0 to Slice.length s - 1 do
        total := !total + Slice.get s i
      done)
    (wn |> Q.filter E.(Wn.seq > int 0));
  expect "batches" (!total = 4)

(* ---- Bind ---- *)

let bind_test =
  test "bind: same rows, read through the declaration's descriptors"
    G.(pair gen_a_rows gen_batch_size)
    (fun (rows, bs) -> Printf.sprintf "batch=%d\n%s" bs (show_rows rows))
    (fun (rows, batch_size) ->
      let q =
        Q.scan (build_a rows)
        |> Q.select [ A.v |> as_ "x"; A.k1 |> as_ "id" ]
        |> Q.bind Nd.def
        |> Q.filter E.(Nd.x > int 0)
      in
      let expected =
        List.filter_map
          (fun r ->
            match R.get r 2 with
            | Value.Int x when x > 0 -> Some [ R.get r 0; R.get r 2 ]
            | _ -> None)
          rows
      in
      let t = Q.to_table ~batch_size ~def:Nd.def q in
      check_rows ~name:"bind" expected (Q.to_rows ~batch_size q)
      && check_rows ~name:"to_table ~def" expected
           (Q.to_rows ~batch_size (Q.scan t |> Q.select [ Nd.id; Nd.x ])))

(* ---- Window, bind, naming, pruning (fixed plans) ---- *)

let scanned q =
  let rec go p =
    (match Plan.scanned_columns p with Some c -> [ c ] | None -> [])
    @ List.concat_map go (Plan.inputs p)
  in
  go (Q.plan q)

let api_tests () =
  let wn = Q.scan Wn.table and nd = Q.scan Nd.table in
  (* The second sketch of PLAN.md: no sort at all on (way, seq) input. *)
  let w =
    wn
    |> Q.window ~within:[ Wn.way ] ~order_by:[ Wn.seq ]
         [ Win.is_first; Win.is_last; Win.lead Wn.node |> as_ "next" ]
  in
  expect "window on sorted input" (sorts w = 0);
  let seg =
    w
    |> Q.window ~within:[ Wn.way ] ~order_by:[ Wn.seq ]
         [ Win.running_count (col "is_first") |> as_ "seg" ]
  in
  expect "second window on the same order" (sorts seg = 0);
  expect "group_by on a running count"
    (sorts (seg |> Q.group_by [ Wn.way; col "seg" ] [ Agg.count ]) = 0);
  expect "window rows"
    (Q.to_rows (w |> Q.select [ col "is_first"; col "is_last"; col "next" ])
    = Value.
        [
          [ Bool true; Bool false; Int 8 ];
          [ Bool false; Bool true; Null ];
          [ Bool true; Bool false; Int 9 ];
          [ Bool false; Bool false; Int 7 ];
          [ Bool false; Bool true; Null ];
        ]);
  expect "window on another order sorts"
    (sorts
       (wn
       |> Q.window ~within:[ Wn.way ] ~order_by:[ Wn.node; Wn.seq ]
            [ Win.index ])
    = 1);
  (* Default names of aggregates of the same column. *)
  expect "aggregate names"
    (Q.columns
       (wn
       |> Q.group_by [ Wn.way ]
            [
              Agg.min Wn.node;
              Agg.max Wn.node;
              Agg.first Wn.way;
              Agg.list Wn.seq;
            ])
    = [ "way_nodes.way"; "min_node"; "max_node"; "first_way"; "seq" ]);
  (* Bind: results read through descriptors. *)
  let bound =
    wn |> Q.select [ Wn.node |> as_ "x"; Wn.way |> as_ "id" ] |> Q.bind Nd.def
  in
  expect "bind columns" (Q.columns bound = [ "nodes.id"; "nodes.x" ]);
  let seen = ref [] in
  Q.iter_rows
    (fun r -> seen := (Row.get r Nd.id, Row.get r Nd.x) :: !seen)
    bound;
  expect "bind rows"
    (List.rev !seen = [ (1, 7); (1, 8); (2, 8); (2, 9); (2, 7) ]);
  expect "bind keeps the order" (Plan.sorted_by (Q.plan bound) = [ "nodes.id" ]);
  (* Limit stops early and keeps properties. *)
  expect "limit"
    (Q.to_rows (wn |> Q.select [ Wn.node ] |> Q.limit 2)
    = Value.[ [ Int 7 ]; [ Int 8 ] ]);
  (* Pruning: scans read only the columns used. *)
  expect "prune filter/select"
    (scanned (wn |> Q.filter E.(Wn.node > int 7) |> Q.select [ Wn.way ])
    = [ [ "way"; "node" ] ]);
  expect "prune semi join right side"
    (scanned (nd |> Q.semi_join ~on:[ (Nd.id, Wn.node) ] wn)
    = [ [ "id"; "x" ]; [ "node" ] ]);
  expect "prune count"
    (scanned (wn |> Q.group_by [] [ Agg.count ]) = [ [ "way" ] ]);
  expect "prune join"
    (scanned (wn |> Q.join ~on:[ (Wn.node, Nd.id) ] nd |> Q.select [ Nd.x ])
    = [ [ "node" ]; [ "id"; "x" ] ]);
  expect "prune window"
    (scanned (w |> Q.select [ col "next" ]) = [ [ "way"; "node" ] ]);
  expect "no pruning at the root" (scanned wn = [ [ "way"; "seq"; "node" ] ])

(* ---- String dictionaries ---- *)

module S1 = struct
  let def = Table.define "s1"
  let k = Table.string def "k"
  let n = Table.int def "n"
end

module S2 = struct
  let def = Table.define "s2"
  let k = Table.string def "k"
end

let string_tests () =
  (* Dictionary codes follow first appearance, not byte order. *)
  let t1 =
    Table.build S1.def
      [
        Table.values S1.k [ "pear"; "apple"; "fig"; "apple" ];
        Table.values S1.n [ 1; 2; 3; 4 ];
      ]
  in
  let t2 =
    Table.build S2.def ~sorted_by:[ S2.k ]
      [ Table.values S2.k [ "apple"; "fig"; "kiwi" ] ]
  in
  let sorted =
    Q.to_rows (Q.scan t1 |> Q.order_by [ S1.k ] |> Q.select [ S1.n ])
  in
  expect "order_by string"
    (sorted = Value.[ [ Int 2 ]; [ Int 4 ]; [ Int 3 ]; [ Int 1 ] ]);
  let joined =
    Q.to_rows
      (Q.scan t1 |> Q.join ~on:[ (S1.k, S2.k) ] (Q.scan t2) |> Q.select [ S1.n ])
  in
  expect "join on strings across dictionaries"
    (joined = Value.[ [ Int 2 ]; [ Int 4 ]; [ Int 3 ] ]);
  let lt =
    Q.to_rows (Q.scan t1 |> Q.filter E.(S1.k < string "g") |> Q.select [ S1.n ])
  in
  expect "string order comparison"
    (lt = Value.[ [ Int 2 ]; [ Int 3 ]; [ Int 4 ] ]);
  match
    Table.build S2.def ~sorted_by:[ S2.k ] [ Table.values S2.k [ "b"; "a" ] ]
  with
  | _ -> failwith "declared string order not verified"
  | exception Query_error _ -> ()

(* ---- Plan-time errors ---- *)

let contains s sub =
  let n = String.length sub in
  let rec go i =
    i + n <= String.length s && (String.sub s i n = sub || go (i + 1))
  in
  go 0

let error_test name ~expect:fragments f =
  match f () with
  | _ -> failwith (name ^ ": no error")
  | exception Query_error msg ->
      List.iter
        (fun frag ->
          if not (contains msg frag) then
            failwith (Printf.sprintf "%s: %S lacks %S" name msg frag))
        fragments

let error_tests () =
  let wn = Q.scan Wn.table and nd = Q.scan Nd.table in
  error_test "unknown descriptor"
    ~expect:
      [
        "unknown column nodes.x"; "way_nodes.way : int"; "way_nodes.node : int";
      ] (fun () -> wn |> Q.filter E.(Nd.x > int 0));
  error_test "unknown name"
    ~expect:[ "Q.order_by"; "col \"wat\""; "Available columns" ] (fun () ->
      wn |> Q.order_by [ col "wat" ]);
  error_test "ambiguous self-join"
    ~expect:[ "ambiguous column way_nodes.way"; "Q.alias" ] (fun () ->
      wn |> Q.join ~on:[ (Wn.node, Wn.node) ] wn |> Q.order_by [ Wn.way ]);
  error_test "ambiguous name" ~expect:[ "ambiguous"; "col \"way\"" ] (fun () ->
      wn |> Q.join ~on:[ (Wn.node, Wn.node) ] wn |> Q.order_by [ col "way" ]);
  error_test "type of col"
    ~expect:
      [ "comparison of col \"node\", of type int, with \"x\", of type string" ]
    (fun () -> wn |> Q.filter E.(col "node" = string "x"));
  error_test "join key types" ~expect:[ "cannot join"; "string" ] (fun () ->
      Q.scan (Table.build S2.def [ Table.values S2.k [] ])
      |> Q.join ~on:[ (col "k", Nd.id) ] nd);
  error_test "aggregate outside group_by"
    ~expect:[ "Agg.count"; "only allowed" ] (fun () ->
      wn |> Q.with_column "n" Agg.count);
  error_test "not an aggregate" ~expect:[ "is not an aggregate" ] (fun () ->
      wn |> Q.group_by [ Wn.way ] [ Wn.node ]);
  error_test "unnamed computed column" ~expect:[ "needs a name" ] (fun () ->
      wn |> Q.select [ E.(Wn.way + int 1) ]);
  error_test "duplicate output names"
    ~expect:[ "named way (way_nodes.way and way_nodes.way)" ] (fun () ->
      wn |> Q.select [ Wn.way; Wn.way ]);
  error_test "explicit name like a key"
    ~expect:[ "named way (way_nodes.way and way)" ] (fun () ->
      wn |> Q.group_by [ Wn.way ] [ Agg.first Wn.node |> as_ "way" ]);
  error_test "window order not total" ~expect:[ "not total"; "way_nodes.node" ]
    (fun () -> wn |> Q.window ~within:[ Wn.node ] ~order_by:[] [ Win.index ]);
  error_test "window function outside a window"
    ~expect:[ "only allowed in the list of Q.window" ] (fun () ->
      wn |> Q.with_column "i" Win.index);
  error_test "window function needs a name" ~expect:[ "needs a name" ]
    (fun () ->
      wn |> Q.window ~within:[ Wn.way ] ~order_by:[ Wn.seq ] [ Win.lag Wn.node ]);
  error_test "bind: missing column" ~expect:[ "no output column x" ] (fun () ->
      wn |> Q.select [ Wn.way |> as_ "id"; Wn.seq |> as_ "y" ] |> Q.bind Nd.def);
  error_test "existing column" ~expect:[ "already exists" ] (fun () ->
      wn |> Q.with_column "seq" (E.int 1));
  error_test "aggregate result is a new column" ~expect:[ "col \"node\"" ]
    (fun () ->
      wn
      |> Q.group_by [ Wn.way ] [ Agg.list Wn.node ]
      |> Q.filter E.(Wn.node > int 1));
  error_test "join key must be a column" ~expect:[ "not a column reference" ]
    (fun () -> wn |> Q.join ~on:[ (E.(Wn.node + int 1), Nd.id) ] nd);
  error_test "to_table duplicate names"
    ~expect:[ "several output columns are named way (way_nodes.way, r.way)" ]
    (fun () ->
      Q.to_table (wn |> Q.join ~on:[ (Wn.node, Wn.node) ] (wn |> Q.alias "r")));
  error_test "declared order"
    ~expect:[ "declared sorted by (id)"; "row 0 (id=2)" ] (fun () ->
      Table.build Nd.def ~sorted_by:[ Nd.id ]
        [ Table.values Nd.id [ 2; 1 ]; Table.values Nd.x [ 0; 0 ] ]);
  error_test "declared unique"
    ~expect:[ "declared unique on (id)"; "rows 0 and 1" ] (fun () ->
      Table.build Nd.def ~unique:[ Nd.id ]
        [ Table.values Nd.id [ 1; 1 ]; Table.values Nd.x [ 0; 0 ] ]);
  error_test "missing values" ~expect:[ "no values for column x" ] (fun () ->
      Table.build Nd.def [ Table.values Nd.id [ 1 ] ]);
  error_test "length mismatch" ~expect:[ "has 2 values" ] (fun () ->
      Table.build Nd.def
        [ Table.values Nd.id [ 1 ]; Table.values Nd.x [ 1; 2 ] ]);
  error_test "untyped col read from OCaml" ~expect:[ "not known" ] (fun () ->
      Q.iter_rows (fun r -> ignore (Row.get r (col "way") : int)) wn);
  error_test "udf must add one value" ~expect:[ "exactly one value" ] (fun () ->
      Q.to_rows
        (wn
        |> Q.group_by [ Wn.way ]
             [ Agg.udf "bad" Type.int [ Wn.node ] (fun _ _ -> ()) ]));
  error_test "udf input not declared" ~expect:[ "not one of the inputs" ]
    (fun () ->
      Q.to_rows
        (wn
        |> Q.group_by [ Wn.way ]
             [
               Agg.udf "bad" Type.int [ Wn.node ] (fun g out ->
                   Builder.add out (Slice.length (Group.column g Wn.seq)));
             ]))

(* ---- Hilbert keys ---- *)

let hilbert_tests () =
  for order = 1 to 5 do
    let n = 1 lsl order in
    let seen = Array.make (n * n) false in
    for x = 0 to n - 1 do
      for y = 0 to n - 1 do
        let d = Spatial.Hilbert.key ~order x y in
        expect "hilbert roundtrip" (Spatial.Hilbert.coords ~order d = (x, y));
        seen.(d) <- true
      done
    done;
    expect "hilbert bijective" (Array.for_all Fun.id seen);
    for d = 1 to (n * n) - 1 do
      let x0, y0 = Spatial.Hilbert.coords ~order (d - 1)
      and x1, y1 = Spatial.Hilbert.coords ~order d in
      expect "hilbert adjacency" (abs (x1 - x0) + abs (y1 - y0) = 1)
    done
  done

(* ---- User functions of any arity ---- *)

let func_test =
  test "func: three and four arguments, nulls, no argument"
    G.(pair gen_b_rows gen_batch_size)
    (fun (rows, bs) -> Printf.sprintf "batch=%d\n%s" bs (show_rows rows))
    (fun (rows, batch_size) ->
      let f3 =
        E.func "f3" Type.int
          [ (Type.int, B.k1); (Type.string, B.k2); (Type.int, B.w) ]
          (fun k s w -> (100 * k) + (10 * String.length s) + w)
      in
      let f4 =
        E.func "f4"
          Type.(list int)
          [
            (Type.(list int), B.l);
            (Type.int, B.w);
            (Type.int, col "k1");
            (Type.string, B.k2);
          ]
          (fun l w k s -> List.map (fun x -> x + w + k + String.length s) l)
      in
      let f0 = E.func "f0" Type.string [] "c" in
      let q =
        Q.scan (build_b rows)
        |> Q.select [ f3 |> as_ "f3"; f4 |> as_ "f4"; f0 |> as_ "f0" ]
      in
      let expected =
        List.map
          (fun r ->
            let k = R.get r 0
            and s = R.get r 1
            and w = R.get r 2
            and l = R.get r 3 in
            [
              (match (k, s, w) with
              | Value.Int k, Value.String s, Value.Int w ->
                  Value.Int ((100 * k) + (10 * String.length s) + w)
              | _ -> Value.Null);
              (match (l, w, k, s) with
              | Value.List l, Value.Int w, Value.Int k, Value.String s ->
                  Value.List
                    (List.map
                       (function
                         | Value.Int x -> Value.Int (x + w + k + String.length s)
                         | _ -> assert false)
                       l)
              | _ -> Value.Null);
              Value.String "c";
            ])
          rows
      in
      check_rows ~name:"func" expected (Q.to_rows ~batch_size q))

(* ---- Multi-output aggregates ---- *)

module Stats = struct
  let def = Table.define "stats"
  let n = Table.int def "n"
  let total = Table.int def "total"
  let names = Table.list def Type.string "names"
  let last_f = Table.float def "last_f"
end

module Ends = struct
  let def = Table.define "ends"
  let first_k2 = Table.string def "first_k2"
  let rows = Table.int def "rows"
end

(* Non-null [v]: how many, their sum (null if none); non-null [k2] values; the
   last [f], null or not. *)
let stats =
  Agg.udf_record "stats" Stats.def [ A.v; A.k2; A.f ] (fun g r ->
      let v = Group.column g A.v
      and k2 = Group.column g A.k2
      and f = Group.column g A.f in
      let vs =
        List.filter_map (Slice.get_opt v) (List.init (Slice.length v) Fun.id)
      in
      Record.set r Stats.n (List.length vs);
      if vs <> [] then Record.set r Stats.total (List.fold_left ( + ) 0 vs);
      Record.set r Stats.names
        (List.filter_map (Slice.get_opt k2)
           (List.init (Slice.length k2) Fun.id));
      let n = Group.length g in
      Record.set_opt r Stats.last_f
        (if n = 0 then None else Slice.get_opt f (n - 1)))

let ends =
  Agg.udf_record "ends" Ends.def [ A.k2 ] (fun g r ->
      let k2 = Group.column g A.k2 in
      if Group.length g > 0 then
        Record.set_opt r Ends.first_k2 (Slice.get_opt k2 0);
      Record.set r (col ~ty:Type.int "rows") (Group.length g))

let ref_stats rows =
  let vs =
    List.filter_map
      (fun r -> match R.get r 2 with Value.Int x -> Some x | _ -> None)
      rows
  in
  [
    Value.Int (List.length vs);
    (if vs = [] then Value.Null else Value.Int (List.fold_left ( + ) 0 vs));
    Value.List
      (List.filter (( <> ) Value.Null) (List.map (fun r -> R.get r 1) rows));
    (match List.rev rows with [] -> Value.Null | r :: _ -> R.get r 3);
  ]

let ref_ends rows =
  [
    (match rows with [] -> Value.Null | r :: _ -> R.get r 1);
    Value.Int (List.length rows);
  ]

let udf_record_test =
  test ~count:500 "udf_record: several outputs, with other aggregates, subsets"
    G.(
      quad gen_a_rows
        (oneof_list [ []; [ 0 ]; [ 1 ]; [ 0; 1 ] ])
        (oneof_list layouts) gen_batch_size)
    (fun (rows, keys, _, bs) ->
      Printf.sprintf "batch=%d keys=%s\n%s" bs
        (String.concat "," (List.map string_of_int keys))
        (show_rows rows))
    (fun (rows, keys, layout, batch_size) ->
      let rows, t =
        make_input build_a a_columns
          (if keys = [] then Unsorted else layout)
          keys rows
      in
      let key_exprs = Exprs.of_list (List.map (List.nth a_columns) keys) in
      let q =
        Q.scan t
        |> Q.group_by key_exprs
             (Exprs.of_list
                [
                  E.Any stats;
                  E.Any Agg.count;
                  E.Any ends;
                  E.Any (Agg.max A.v |> as_ "mx");
                ])
      in
      let gs = R.groups keys rows in
      let gs = if keys = [] && gs = [] then [ ([], []) ] else gs in
      let expected =
        List.map
          (fun (k, rs) ->
            k @ ref_stats rs @ [ R.count rs ] @ ref_ends rs @ [ R.max 2 rs ])
          gs
      in
      let nk = List.length keys in
      (* A subset of the outputs, through their descriptors. *)
      let subset = q |> Q.select [ Stats.names; Ends.rows; col "mx" ] in
      let expected_subset =
        List.map
          (fun r -> [ R.get r (nk + 2); R.get r (nk + 6); R.get r (nk + 7) ])
          expected
      in
      let total_only = q |> Q.select [ Stats.total ] in
      check_bags ~name:"udf_record" expected (Q.to_rows ~batch_size q)
      && check_bags ~name:"subset" expected_subset
           (Q.to_rows ~batch_size subset)
      && check_bags ~name:"one output"
           (List.map (fun r -> [ R.get r (nk + 1) ]) expected)
           (Q.to_rows ~batch_size total_only))

(* ---- Row functions ---- *)

let ref_replicate ~ordinal rows =
  List.concat_map
    (fun r ->
      match R.get r 2 with
      | Value.Int v ->
          List.init
            (abs v mod 4)
            (fun j ->
              r
              @ [
                  Value.Int (v + j);
                  (if j mod 2 = 1 then R.get r 1 else Value.Null);
                  Value.List (List.init j (fun i -> Value.Int i));
                ]
              @ if ordinal then [ Value.Int j ] else [])
      | _ -> [])
    rows

let flat_map_test =
  test ~count:500 "flat_map: rows per row, in order; pruning; unnest"
    G.(triple gen_a_rows (oneof_list layouts) gen_batch_size)
    (fun (rows, _, bs) -> Printf.sprintf "batch=%d\n%s" bs (show_rows rows))
    (fun (rows, layout, batch_size) ->
      let rows, t = make_input build_a a_columns layout [ 0 ] rows in
      let with_ord = Q.scan t |> replicate ~ordinal:"n" in
      let without = Q.scan t |> replicate in
      let expected = ref_replicate ~ordinal:true rows in
      let pick ks = List.map (fun r -> List.map (R.get r) ks) in
      check_rows ~name:"flat_map" expected (Q.to_rows ~batch_size with_ord)
      && check_rows ~name:"flat_map, no ordinal"
           (ref_replicate ~ordinal:false rows)
           (Q.to_rows ~batch_size without)
      && check_rows ~name:"flat_map, outputs only"
           (pick [ 4; 7 ] expected)
           (Q.to_rows ~batch_size (with_ord |> Q.select [ Fm.x; col "n" ]))
      && check_rows ~name:"flat_map, input only" (pick [ 0 ] expected)
           (Q.to_rows ~batch_size (with_ord |> Q.select [ A.k1 ]))
      (* Unnest of the list output back: one row per element, the ordinal its position. *)
      && check_rows ~name:"unnest"
           (List.concat_map
              (fun r ->
                match R.get r 6 with
                | Value.List l ->
                    List.mapi
                      (fun i e -> [ R.get r 0; e; R.get r 4; Value.Int i ])
                      l
                | _ -> [])
              expected)
           (Q.to_rows ~batch_size
              (with_ord
              |> Q.select [ A.k1; Fm.l; Fm.x ]
              |> Q.unnest ~ordinal:"i" [ Fm.l ]))
      (* Two lists of different lengths: padded with nulls. *)
      && check_rows ~name:"unnest, two lists"
           (List.concat_map
              (fun r ->
                match (R.get r 6, R.get r 4) with
                | Value.List l, x ->
                    let l2 = l @ [ x; x ] in
                    List.mapi
                      (fun i e ->
                        [
                          (match List.nth_opt l i with
                          | Some v -> v
                          | None -> Value.Null);
                          e;
                        ])
                      l2
                | _ -> [])
              expected)
           (Q.to_rows ~batch_size
              (with_ord
              |> Q.select
                   [
                     Fm.l;
                     E.(list_append (list_append Fm.l Fm.x) Fm.x) |> as_ "l2";
                   ]
              |> Q.unnest [ Fm.l; col "l2" ])))

let flat_map_api_tests () =
  let t =
    build_a [ [ Value.Int 1; Value.String "x"; Value.Int 2; Value.Float 0.5 ] ]
  in
  (* After a group_by without keys: the ordinal alone is unique, and orders the rows. *)
  let one =
    Q.scan t
    |> Q.group_by [] [ Agg.max A.v |> as_ "v"; Agg.first A.k2 |> as_ "k2" ]
  in
  let fm =
    one
    |> Q.flat_map ~ordinal:"n" "rep" Fm.def
         [ col ~ty:Type.int "v" ]
         (fun row out ->
           for j = 1 to Row.get row (col ~ty:Type.int "v") do
             Rows.add out (fun r -> Record.set r Fm.x j)
           done)
  in
  expect "flat_map: ordinal unique" (Plan.unique (Q.plan fm) = [ [ "n" ] ]);
  expect "flat_map: ordinal order"
    (Plan.count (( = ) Plan.Sort) (Q.plan (fm |> Q.order_by [ col "n" ])) = 0);
  expect "flat_map: rows"
    (Q.to_rows (fm |> Q.select [ Fm.x; col "n" ])
    = [ [ Value.Int 1; Value.Int 0 ]; [ Value.Int 2; Value.Int 1 ] ]);
  (* Errors. *)
  let fails name f =
    match f () with
    | _ -> failwith (name ^ " accepted")
    | exception Query_error _ -> ()
  in
  fails "ordinal named like a column" (fun () ->
      Q.scan t |> replicate ~ordinal:"v");
  fails "unnest of a non-list" (fun () -> Q.scan t |> Q.unnest [ A.v ]);
  fails "unnamed computed input" (fun () ->
      Q.scan t |> Q.flat_map "f" Fm.def [ E.(A.v + int 1) ] (fun _ _ -> ()));
  fails "reading a column that is not an input" (fun () ->
      Q.scan t
      |> Q.flat_map "f" Fm.def [ A.v ] (fun row _ -> ignore (Row.get row A.k1))
      |> Q.to_rows);
  fails "setting a foreign column" (fun () ->
      Q.scan t
      |> Q.flat_map "f" Fm.def [ A.v ] (fun _ out ->
          Rows.add out (fun r -> Record.set r A.v 1))
      |> Q.to_rows);
  expect "explain"
    (contains
       (Q.explain (Q.scan t |> replicate ~ordinal:"n"))
       "flat_map replicate")

(* ---- Union ---- *)

let union_test =
  test "union: rows of each input in turn, then other operators"
    G.(
      quad gen_a_rows gen_b_rows
        (pair (oneof_list layouts) (oneof_list layouts))
        gen_batch_size)
    (fun (a, b, _, bs) ->
      Printf.sprintf "batch=%d\n%s\n--\n%s" bs (show_rows a) (show_rows b))
    (fun (a, b, (la, lb), batch_size) ->
      let a, ta = make_input build_a a_columns la [ 0 ] a in
      let b, tb = make_input build_b b_columns lb [ 1 ] b in
      let left =
        Q.scan ta |> Q.filter E.(A.v > int 0) |> Q.select [ A.k1; A.k2; A.v ]
      in
      let right = Q.scan tb |> Q.select [ B.k1; B.k2; B.w |> as_ "v" ] in
      let u = Q.union [ left; right; left ] in
      let left_rows =
        List.filter_map
          (fun r ->
            match R.get r 2 with
            | Value.Int v when v > 0 -> Some [ R.get r 0; R.get r 1; R.get r 2 ]
            | _ -> None)
          a
      in
      let right_rows =
        List.map (fun r -> [ R.get r 0; R.get r 1; R.get r 2 ]) b
      in
      let all = left_rows @ right_rows @ left_rows in
      let grouped =
        u
        |> Q.group_by
             [ col "k2" ]
             [
               Agg.count;
               Agg.sum (col "v") |> as_ "s";
               Agg.list (col "k1") |> as_ "ks";
             ]
      in
      let joined =
        u
        |> Q.select [ col "k2" ]
        |> Q.join ~on:[ (col "k2", A.k2) ] (Q.scan ta |> Q.alias "t")
        |> Q.select [ col "k2"; col "t.v" ]
      in
      check_rows ~name:"union" all (Q.to_rows ~batch_size u)
      && check_rows ~name:"union, no column used"
           [ [ Value.Int (List.length all) ] ]
           (Q.to_rows ~batch_size (u |> Q.group_by [] [ Agg.count ]))
      && check_bags ~name:"union + group_by"
           (R.group_by [ 1 ] R.[ count; sum 2; list 0 ] all)
           (Q.to_rows ~batch_size grouped)
      && check_rows ~name:"union + order_by"
           (R.sort_by [ 1; 2 ] all)
           (Q.to_rows ~batch_size (u |> Q.order_by [ col "k2"; col "v" ]))
      && check_bags ~name:"union, one column, join"
           (R.join R.Inner ~lkeys:[ 0 ] ~rkeys:[ 1 ] ~right_width:4
              (List.map (fun r -> [ R.get r 1 ]) all)
              a
           |> List.map (fun r -> [ R.get r 0; R.get r 3 ]))
           (Q.to_rows ~batch_size joined))

let union_api_tests () =
  (* Descriptors still refer to the columns when every input is bound to the same
     declaration. *)
  let t =
    build_a [ [ Value.Int 1; Value.String "x"; Value.Int 2; Value.Float 0.5 ] ]
  in
  let u = Q.union [ Q.scan t; Q.scan t |> Q.filter E.(A.v > int 0) ] in
  expect "union keeps origin"
    (Q.to_rows (u |> Q.select [ A.k2 ])
    = [ [ Value.String "x" ]; [ Value.String "x" ] ]);
  expect "union plan" (Plan.count (( = ) Plan.Union) (Q.plan u) = 1);
  expect "union: nothing known"
    (Plan.sorted_by (Q.plan u) = [] && Plan.unique (Q.plan u) = []);
  (match Q.union [ Q.scan t; Q.scan t |> Q.select [ A.k1 ] ] with
  | _ -> failwith "union of different schemas accepted"
  | exception Query_error _ -> ());
  (match Q.union [] with
  | _ -> failwith "empty union accepted"
  | exception Query_error _ -> ());
  (* A record aggregate under as_, or in a select, is refused. *)
  (match Q.scan t |> Q.group_by [ A.k1 ] [ stats |> as_ "s" ] with
  | _ -> failwith "udf_record under as_ accepted"
  | exception Query_error _ -> ());
  (match
     Q.scan t
     |> Q.group_by [ A.k1 ]
          [
            Agg.udf_record "bad" Ends.def [ A.k2 ] (fun _ r ->
                Record.set r Stats.n 1);
          ]
     |> Q.to_rows
   with
  | _ -> failwith "Record.set of a foreign column accepted"
  | exception Query_error _ -> ());
  let explain = Q.explain (Q.scan t |> Q.group_by [ A.k1 ] [ stats ]) in
  expect "explain shows the record once"
    (List.length (String.split_on_char '(' explain) < 12)

let unit name f =
  QCheck.Test.make ~name ~count:1 QCheck.unit (fun () ->
      f ();
      true)

let zone_map_string_bool_tests () =
  let d = Engine_core.Dict.create () in
  let c_rel = Engine_core.Dict.add d "relation" in
  let c_way = Engine_core.Dict.add d "way" in
  let c_node = Engine_core.Dict.add d "node" in
  let def = Table.define "zm_test" in
  let kind_col = Table.string def "kind" in
  let flag_col = Table.bool def "flag" in
  let id_col = Table.int def "id" in
  let module C = Engine_core.Column in
  let module T = Engine_core.Type in
  let mk_chunk vals flags ids =
    let bk = C.Builder.create ~dict:d T.String in
    List.iter
      (function Some s -> C.Builder.add bk s | None -> C.Builder.add_null bk)
      vals;
    let bf = C.Builder.create T.Bool in
    List.iter
      (function Some b -> C.Builder.add bf b | None -> C.Builder.add_null bf)
      flags;
    let bi = C.Builder.create T.Int in
    List.iter (C.Builder.add bi) ids;
    [|
      C.Any (C.Builder.finish bk);
      C.Any (C.Builder.finish bf);
      C.Any (C.Builder.finish bi);
    |]
  in
  let chunks =
    [|
      mk_chunk
        [ Some "relation"; Some "relation" ]
        [ Some true; Some true ] [ 1; 2 ];
      mk_chunk [ Some "way"; Some "way" ] [ Some false; Some false ] [ 3; 4 ];
      mk_chunk [ Some "way"; Some "node" ] [ Some true; Some false ] [ 5; 6 ];
      mk_chunk [ None; None ] [ None; None ] [ 7; 8 ];
    |]
  in
  let reads = Array.make 4 0 in
  let read c cols =
    reads.(c) <- reads.(c) + 1;
    Array.of_list (List.map (fun j -> chunks.(c).(j)) cols)
  in
  let zone c col =
    match (c, col) with
    | 0, 0 -> Engine_plan.Table.Range (Int64.of_int c_rel, Int64.of_int c_rel)
    | 1, 0 -> Engine_plan.Table.Range (Int64.of_int c_way, Int64.of_int c_way)
    | 2, 0 ->
        Engine_plan.Table.Range
          (Int64.of_int (min c_way c_node), Int64.of_int (max c_way c_node))
    | 3, 0 -> Engine_plan.Table.Unknown
    | 0, 1 -> Engine_plan.Table.Range (1L, 1L)
    | 1, 1 -> Engine_plan.Table.Range (0L, 0L)
    | 2, 1 -> Engine_plan.Table.Range (0L, 1L)
    | 3, 1 -> Engine_plan.Table.No_value
    | _ -> Engine_plan.Table.Unknown
  in
  let tbl =
    Engine_plan.Table.chunked def ~length:8 ~chunk_rows:2 ~read ~zone ~dict:d
      ~sorted_by:[] ~unique:[] ()
  in
  let run_ids pred =
    Array.fill reads 0 4 0;
    let q = Q.scan tbl |> Q.filter pred |> Q.select [ id_col ] in
    let res = Q.to_table q in
    ( Table.to_rows res
      |> List.map (function [ Value.Int x ] -> x | _ -> assert false),
      Array.copy reads )
  in
  let ids1, r1 = run_ids E.(kind_col = string "relation") in
  assert (ids1 = [ 1; 2 ]);
  assert (r1.(1) = 0 && r1.(2) = 0);
  let ids2, r2 = run_ids E.(kind_col = string "absent_value") in
  assert (ids2 = []);
  assert (r2 = [| 0; 0; 0; 0 |]);
  let ids3, r3 = run_ids E.(kind_col <> string "way") in
  assert (ids3 = [ 1; 2; 6 ]);
  assert (r3.(1) = 0);
  let ids4, r4 =
    run_ids E.(kind_col = string "relation" || kind_col = string "node")
  in
  assert (ids4 = [ 1; 2; 6 ]);
  assert (r4.(1) = 0);
  let ids5, r5 = run_ids flag_col in
  assert (ids5 = [ 1; 2; 5 ]);
  assert (r5.(1) = 0 && r5.(3) = 0);
  let ids6, r6 = run_ids E.(not flag_col) in
  assert (ids6 = [ 3; 4; 6 ]);
  assert (r6.(0) = 0 && r6.(3) = 0)

let fused_window_chunked_tests () =
  let def = Table.define "fw_in" in
  let k = Table.int def "k" in
  let seq = Table.int def "seq" in
  let v = Table.int def "v" in
  let ks = ref [] and seqs = ref [] and vs = ref [] in
  for g = 0 to 199 do
    let m = 2 + (g mod 13) in
    for s = 0 to m - 1 do
      ks := g :: !ks;
      seqs := s :: !seqs;
      vs := (((g * 31) + (s * 7)) mod 17) :: !vs
    done
  done;
  let tbl =
    Table.build ~sorted_by:[ k; seq ] ~unique:[ k; seq ] def
      [
        Table.values k (List.rev !ks);
        Table.values seq (List.rev !seqs);
        Table.values v (List.rev !vs);
      ]
  in
  let q =
    Q.scan tbl
    |> Q.window ~within:[ k ] ~order_by:[ seq ]
         [ Win.is_first; Win.is_last; Win.lead v |> as_ "next_v" ]
    |> Q.with_column "cut" E.(col "is_first" || col "is_last" || v >= int 10)
    |> Q.window ~within:[ k ] ~order_by:[ seq ]
         [ Win.running_count (col "cut") |> as_ "piece" ]
    |> Q.filter E.(v > int 1)
    |> Q.select
         [
           k;
           seq;
           v;
           col "piece";
           E.(coalesce (col "next_v") (int (-1))) |> as_ "nv";
         ]
  in
  Config.set_domains 1;
  let expected = Table.to_rows (Q.to_table q) in
  let prev_cr = Engine_exec.Settings.chunk_rows () in
  Engine_exec.Settings.set_chunk_rows 64;
  Config.set_domains 4;
  let actual =
    Fun.protect
      ~finally:(fun () ->
        Config.set_domains 1;
        Engine_exec.Settings.set_chunk_rows prev_cr)
      (fun () -> Table.to_rows (Q.to_table q))
  in
  assert (expected = actual)

(* ENGINE_TEST_ONLY=substring runs only the tests whose name contains it. Every test
   draws from its own copy of the seeded state, so a test run alone with [--seed s]
   sees the same cases as in the whole suite. *)
let only tests =
  match Sys.getenv_opt "ENGINE_TEST_ONLY" with
  | None | Some "" -> tests
  | Some sub ->
      let contains s =
        let n = String.length sub in
        let rec at i =
          i + n <= String.length s && (String.sub s i n = sub || at (i + 1))
        in
        at 0
      in
      List.filter
        (fun (QCheck2.Test.Test cell) -> contains (QCheck2.Test.get_name cell))
        tests

let () =
  QCheck_base_runner.run_tests_main
  @@ only
       [
         scan_test;
         scan_list_test;
         filter_test;
         compute_test;
         list_functions_test;
         order_by_test;
         join_test;
         self_join_test;
         left_join_nulls_test;
         group_by_test;
         group_by_left_join_test;
         distinct_test;
         window_test;
         window_order_test;
         limit_test;
         bind_test;
         func_test;
         udf_record_test;
         flat_map_test;
         union_test;
         properties_test;
         budget_test;
         partitioned_lookup_test;
         domains_test;
         parallel_join_test;
         parallel_sort_merge_test;
         parallel_partitioned_lookup_test;
         parallel_join_limit_test;
         failure_test;
         unit "planner: sort elision" elision_tests;
         unit "naming: sketch 2 join, typed rows" naming_tests;
         unit "window, bind, aggregate names, limit, pruning" api_tests;
         unit "strings: dictionaries and order" string_tests;
         unit "errors: plan-time and table declarations" error_tests;
         unit "hilbert keys" hilbert_tests;
         unit "joins: empty right side under an exceeded budget"
           empty_right_tests;
         unit "parallel: same rows on 1 and several domains, seed 487056102"
           domains_seed_test;
         unit "joins: an empty right side neither partitions nor spills"
           empty_right_no_spill_tests;
         unit "union and udf_record: API" union_api_tests;
         unit "flat_map and unnest: API" flat_map_api_tests;
         unit "zone maps: string codes and bools prune chunks"
           zone_map_string_bool_tests;
         unit "parallel: fused window->project->window->filter->project"
           fused_window_chunked_tests;
       ]
