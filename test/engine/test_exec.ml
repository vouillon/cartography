(* Differential tests of the executor's typed paths against their generic oracles:
   Eval against Eval_ref, Permutation.sort (radix) against the comparison sort, and
   Key_index against a list lookup. Columns are generated with and without nulls, with
   small and full-range integers. *)

module G = QCheck.Gen
module B = Engine_buffer
module C = Engine_core.Column
module T = Engine_core.Type
module V = Engine_core.Value
module R = Engine_plan.Rexpr
module X = Engine_exec

(* ---- Columns ---- *)

let wide = [| min_int; -(1 lsl 40); -3; -1; 0; 1; 7; 1 lsl 50; max_int |]

let gen_int =
  G.(
    oneof_weighted
      [
        (3, int_range (-5) 5);
        (1, map (fun i -> wide.(i)) (int_range 0 (Array.length wide - 1)));
        (1, int);
      ])

let strings = [| ""; "a"; "ab"; "b"; "highway"; "z"; "\xff" |]

(* A column of [n] values, with nulls or not. *)
let gen_opt ~nulls g = if nulls then G.(option ~ratio:0.8 g) else G.map Option.some g

let gen_column (type a) (ty : a T.t) n ~nulls : a C.t G.t =
  let col g = G.(map (C.of_options ty) (list_size (return n) (gen_opt ~nulls g))) in
  match ty with
  | T.Int -> col gen_int
  | T.Float -> col G.(oneof_list [ 0.; -0.; 1.5; -2.; nan; infinity; neg_infinity ])
  | T.Bool -> col G.bool
  | T.String -> col G.(map (fun i -> strings.(i)) (int_range 0 (Array.length strings - 1)))
  | T.List T.Int -> col G.(list_size (int_range 0 3) gen_int)
  | _ -> assert false

(* A batch of five columns (int, int, bool, string, float) and a random selection. *)
let gen_batch =
  G.(
    let* n = oneof_weighted [ (1, return 1); (3, int_range 2 40); (1, int_range 41 300) ] in
    let* nulls = list_size (return 6) bool in
    let nl k = List.nth nulls k in
    let* i1 = gen_column T.Int n ~nulls:(nl 0) in
    let* i2 = gen_column T.Int n ~nulls:(nl 1) in
    let* b = gen_column T.Bool n ~nulls:(nl 2) in
    let* s = gen_column T.String n ~nulls:(nl 3) in
    let* f = gen_column T.Float n ~nulls:(nl 4) in
    let* l = gen_column (T.List T.Int) n ~nulls:(nl 5) in
    let* select = bool in
    let+ keep = list_size (return n) (float_bound_inclusive 1.) in
    let columns = [| C.Any i1; C.Any i2; C.Any b; C.Any s; C.Any f; C.Any l |] in
    let selection =
      if not select then None
      else
        let rows = List.filteri (fun i _ -> List.nth keep i < 0.6) (List.init n Fun.id) in
        Some (B.init B.int32 (List.length rows) (fun k -> Int32.of_int (List.nth rows k)))
    in
    { Engine_core.Batch.length = n; columns; selection })

(* ---- Expressions over the batch ---- *)

let i1 = R.Input (T.Int, 0)
and i2 = R.Input (T.Int, 1)
and b = R.Input (T.Bool, 2)
and s = R.Input (T.String, 3)
and f = R.Input (T.Float, 4)
and l = R.Input (T.List T.Int, 5)

let ops = Engine_plan.Expr.[| Add; Sub; Mul; Div; Mod |]
let cmps = Engine_plan.Expr.[| Eq; Ne; Lt; Le; Gt; Ge |]

let rec gen_int_expr d : int R.t G.t =
  let leaf =
    G.(
      oneof
        [
          return i1;
          return i2;
          map (fun k -> R.Const (T.Int, k)) gen_int;
          return (R.Null T.Int);
          return (R.List_length l);
          return (R.List_min l);
          return (R.List_max l);
        ])
  in
  if d = 0 then leaf
  else
    G.(
      oneof_weighted
        [
          (2, leaf);
          ( 3,
            map3
              (fun o x y -> R.Int_op (ops.(o), x, y))
              (int_range 0 4) (gen_int_expr (d - 1)) (gen_int_expr (d - 1)) );
          (1, map (fun c -> R.Int_of_bool c) (gen_bool_expr (d - 1)));
          ( 1,
            map2 (fun x y -> R.Coalesce (x, y)) (gen_int_expr (d - 1)) (gen_int_expr (d - 1)) );
          ( 1,
            map3
              (fun c x y -> R.If (c, x, y))
              (gen_bool_expr (d - 1)) (gen_int_expr (d - 1)) (gen_int_expr (d - 1)) );
        ])

and gen_bool_expr d : bool R.t G.t =
  let cmp g =
    G.(map3 (fun c x y -> R.Compare (cmps.(c), x, y)) (int_range 0 5) g g)
  in
  let leaf =
    G.(
      oneof
        [
          return b;
          return (R.Const (T.Bool, true));
          return (R.Null T.Bool);
          cmp (oneof [ return s; map (fun i -> R.Const (T.String, strings.(i))) (int_range 0 6); return (R.Const (T.String, "absent")) ]);
          cmp (oneof [ return f; return (R.Const (T.Float, 0.)); return (R.Const (T.Float, nan)) ]);
          cmp (oneof [ return b; return (R.Const (T.Bool, false)) ]);
          return (R.Is_null i1); return (R.Is_null s); return (R.Is_null l);
        ])
  in
  if d = 0 then leaf
  else
    G.(
      oneof_weighted
        [
          (2, leaf);
          (2, cmp (gen_int_expr (d - 1)));
          (1, map2 (fun x y -> R.And (x, y)) (gen_bool_expr (d - 1)) (gen_bool_expr (d - 1)));
          (1, map2 (fun x y -> R.Or (x, y)) (gen_bool_expr (d - 1)) (gen_bool_expr (d - 1)));
          (1, map (fun x -> R.Not x) (gen_bool_expr (d - 1)));
        ])

let gen_any_expr =
  G.(
    oneof
      [
        map (fun e -> R.Any e) (gen_int_expr 3);
        map (fun e -> R.Any e) (gen_bool_expr 3);
        map (fun e -> R.Any (R.Float_of_int e)) (gen_int_expr 2);
        map
          (fun (x, y) -> R.Any (R.Float_op (Engine_plan.Expr.Fdiv, x, y)))
          (pair (oneof [ return f; return (R.Float_of_int i1) ]) (oneof [ return f; return (R.Const (T.Float, 0.)) ]));
        map (fun e -> R.Any (R.List_append (l, e))) (gen_int_expr 1);
        map
          (fun e ->
            R.Any
              (R.Func
                 {
                   name = "f";
                   ret = T.Int;
                   args = R.Arg (e, R.Arg (s, R.Nil));
                   f = (fun x s -> x + String.length s);
                 }))
          (gen_int_expr 1);
      ])

let show_batch (bt : Engine_core.Batch.t) =
  String.concat "\n"
    (List.init bt.length (fun i ->
         Printf.sprintf "%s %d: %s"
           (if
              match bt.selection with
              | None -> true
              | Some sel -> List.mem (Int32.of_int i) (List.init (B.length sel) (Bigarray.Array1.get sel))
            then "*"
            else " ")
           i
           (String.concat ", "
              (Array.to_list (Array.map (fun (C.Any c) -> V.to_string (C.value c i)) bt.columns)))))

let values_at (bt : Engine_core.Batch.t) c =
  let out = ref [] in
  Engine_core.Batch.iter_rows bt (fun i -> out := C.value c i :: !out);
  List.rev !out

let eval_test =
  QCheck.Test.make ~name:"Eval = Eval_ref (typed paths against the generic evaluator)" ~count:2000
    (QCheck.make
       G.(pair gen_batch gen_any_expr)
       ~print:(fun (bt, R.Any e) ->
         Printf.sprintf "%s\n%s" (R.to_string (Printf.sprintf "c%d") e) (show_batch bt)))
    (fun (bt, R.Any e) ->
      let typed = values_at bt (X.Eval.eval e bt) and generic = values_at bt (X.Eval_ref.eval e bt) in
      (* NaN compares equal to itself in the engine's order. *)
      List.compare V.compare typed generic = 0
      || QCheck.Test.fail_reportf "typed:   %s\ngeneric: %s"
           (String.concat " " (List.map V.to_string typed))
           (String.concat " " (List.map V.to_string generic)))

let filter_test =
  QCheck.Test.make ~name:"Eval.filter = rows where Eval_ref is true" ~count:1000
    (QCheck.make G.(pair gen_batch (gen_bool_expr 3)) ~print:(fun (bt, e) ->
         Printf.sprintf "%s\n%s" (R.to_string (Printf.sprintf "c%d") e) (show_batch bt)))
    (fun (bt, e) ->
      let generic = X.Eval_ref.eval e bt in
      let expected = ref [] in
      Engine_core.Batch.iter_rows bt (fun i ->
          if C.get_opt generic i = Some true then expected := i :: !expected);
      let actual =
        match X.Eval.filter e bt with
        | None -> []
        | Some b' -> List.init (Engine_core.Batch.rows b') (Engine_core.Batch.row b')
      in
      actual = List.rev !expected)

(* ---- Sort permutations ---- *)

let gen_sort_case =
  G.(
    let* bt = gen_batch in
    let* keys = list_size (int_range 1 4) (int_range 0 3) in
    let+ with_float = bool in
    (bt, if with_float then keys @ [ 4 ] else keys))

let permutation_test =
  QCheck.Test.make ~name:"Permutation.sort (radix) = stable comparison sort" ~count:2000
    (QCheck.make gen_sort_case ~print:(fun (bt, keys) ->
         Printf.sprintf "keys=%s\n%s" (String.concat "," (List.map string_of_int keys)) (show_batch bt)))
    (fun (bt, keys) ->
      let ocaml = X.Permutation.sort bt.columns keys in
      Engine_kernels.Active.set Engine_kernels.Active.Rust;
      let rust = X.Permutation.sort bt.columns keys in
      Engine_kernels.Active.set Engine_kernels.Active.Ocaml;
      let expected = X.Permutation.sort_by_comparison bt.columns keys in
      ocaml = expected && rust = expected)

(* ---- Key index ---- *)

let gen_keys =
  G.(
    let* n = oneof_weighted [ (1, return 0); (1, return 1); (3, int_range 2 50); (1, int_range 51 2000) ] in
    let* kind = int_range 0 3 in
    let key =
      match kind with
      | 0 -> int_range 0 (2 * n + 1) (* dense *)
      | 1 -> int (* sparse, any sign *)
      | 2 -> map (fun i -> (i / 10 * 100_000) + (i mod 10)) (int_range 0 (3 * n + 1)) (* clustered *)
      | _ -> gen_int
    in
    let* keys = list_size (return n) (option ~ratio:0.95 key) in
    let+ probes = list_size (return 50) (oneof [ key; gen_int ]) in
    (keys, probes))

let key_index_test =
  QCheck.Test.make ~name:"Key_index.find = first row of the key (or -1)" ~count:1000
    (QCheck.make gen_keys ~print:(fun (keys, probes) ->
         Printf.sprintf "keys=%s\nprobes=%s"
           (String.concat "," (List.map (function None -> "null" | Some k -> string_of_int k) keys))
           (String.concat "," (List.map string_of_int probes))))
    (fun (keys, probes) ->
      let c = C.of_options T.Int keys in
      let first k =
        let rec go i = function
          | [] -> -1
          | Some k' :: _ when k' = k -> i
          | _ :: rest -> go (i + 1) rest
        in
        go 0 keys
      in
      let unique =
        let present = List.filter_map Fun.id keys in
        List.length (List.sort_uniq compare present) = List.length present
      in
      let lookup = X.Key_index.build ~unique:false c in
      List.for_all (fun k -> X.Key_index.find lookup k = first k) (probes @ List.filter_map Fun.id keys)
      &&
      match X.Key_index.build c with
      | idx -> unique && List.for_all (fun k -> X.Key_index.find idx k = first k) probes
      | exception Invalid_argument _ -> not unique)

(* ---- Domain pool ---- *)

module Pool = Engine_pool.Pool

exception Task of int

let pool_test =
  QCheck.Test.make ~name:"Pool.map_ordered: results in order, first exception by index" ~count:200
    (QCheck.make
       G.(triple (int_range 1 6) (int_range 0 200) (option (int_range 0 199)))
       ~print:(fun (d, n, f) ->
         Printf.sprintf "domains=%d n=%d fail=%s" d n
           (match f with None -> "-" | Some i -> string_of_int i)))
    (fun (domains, n, fail) ->
      Pool.set_domains domains;
      Fun.protect
        ~finally:(fun () -> Pool.set_domains 1)
        (fun () ->
          let seen = ref [] in
          let f i =
            (* Uneven work, so that tasks finish out of order. *)
            let s = ref 0 in
            for k = 0 to (i * 7919 mod 13) * 1000 do
              s := !s + k
            done;
            ignore (Sys.opaque_identity !s);
            match fail with Some j when i >= j && i mod 2 = j mod 2 -> raise (Task i) | _ -> i * i
          in
          let result =
            match Pool.map_ordered ~n f (fun i v -> seen := (i, v) :: !seen) with
            | () -> None
            | exception Task i -> Some i
          in
          let expected_fail = match fail with Some j when j < n -> Some j | _ -> None in
          let upto = match expected_fail with Some j -> j | None -> n in
          result = expected_fail
          && List.rev !seen = List.init upto (fun i -> (i, i * i))
          (* Nested use runs inline. *)
          && Pool.map_ordered ~n:3 (fun i -> i) (fun _ _ -> ()) = ()))

(* A chunk spilled to disk comes back in pieces of about 1 MB at most (so that a merge
   holding one chunk per run holds little), the same rows in the same order; a chunk of
   at most 1 MB stays whole. Rows of equal size, so that a piece is at most 1 MB and a
   row. *)
let store_pieces_test =
  QCheck.Test.make ~name:"Store: spilled chunks cut into pieces of about 1 MB, same rows" ~count:30
    (QCheck.make
       ~print:(fun (n, len) -> Printf.sprintf "%d rows of %d ints" n len)
       G.(pair (int_range 1 6000) (oneof_list [ 0; 1; 10; 100; 400 ])))
    (fun (n, len) ->
      let ty = T.List T.Int in
      let rows = List.init n (fun i -> List.init len (fun k -> i + k)) in
      let col = [| C.Any (C.of_list ty rows) |] in
      let mb = 1 lsl 20 in
      X.Scratch.with_scratch (Filename.get_temp_dir_name ()) (fun s ->
          let st = X.Store.create s [| T.Any ty |] in
          X.Store.add_columns st col;
          X.Store.spill st;
          let pieces = List.init (X.Store.chunk_count st) (X.Store.read st) in
          X.Store.free st;
          let back =
            List.concat_map
              (fun cols ->
                let c = C.cast ty cols.(0) in
                List.init (C.length c) (C.get c))
              pieces
          in
          let bytes = X.Store.columns_bytes col in
          back = rows
          && List.for_all (fun p -> X.Store.columns_bytes p <= mb + (bytes / n)) pieces
          && (List.length pieces = 1) = (bytes <= mb)))

(* Chunked.sink (parallel group_by and window): every row comes out once, in order,
   and no run of equal keys is split between two instances of the operator. Batches of
   one to a few rows with runs from one row to thousands of batches (a long run used to
   be searched back to its start on every push, copying the batch list at each step:
   cubic in the run's batches). *)
let chunked_test =
  QCheck.Test.make ~name:"Chunked.sink: rows in order, runs never split, long runs" ~count:40
    (QCheck.make
       ~print:(fun (d, runs, bs) ->
         Printf.sprintf "domains=%d batch=%d runs=%s" d bs (String.concat "," (List.map string_of_int runs)))
       G.(triple (int_range 1 4) (list_size (int_range 1 12) (oneof_list [ 1; 2; 5; 40; 4000 ])) (int_range 1 3)))
    (fun (domains, runs, batch_size) ->
      let keys = List.concat (List.mapi (fun k n -> List.init n (fun _ -> k)) runs) in
      let batches =
        let rec go acc = function
          | [] -> List.rev acc
          | l ->
              let n = min batch_size (List.length l) in
              go (List.filteri (fun i _ -> i < n) l :: acc) (List.filteri (fun i _ -> i >= n) l)
        in
        List.map
          (fun ks -> { Engine_core.Batch.length = List.length ks; columns = [| C.Any (C.of_list T.Int ks) |]; selection = None })
          (go [] keys)
      in
      Pool.set_domains domains;
      X.Settings.set_chunk_rows 3;
      Fun.protect
        ~finally:(fun () ->
          Pool.set_domains 1;
          X.Settings.set_chunk_rows 65_536)
        (fun () ->
          X.Scratch.with_scratch (Filename.get_temp_dir_name ()) (fun scratch ->
              (* Each instance outputs its rows' keys as one batch. *)
              let make ~prime:_ (down : X.Sink.t) =
                let seen = ref [] in
                {
                  X.Sink.push =
                    (fun (b : Engine_core.Batch.t) ->
                      let c = C.cast T.Int b.columns.(0) in
                      seen := !seen @ List.init b.length (C.get c));
                  finish =
                    (fun () ->
                      if !seen <> [] then
                        down.push
                          { Engine_core.Batch.length = List.length !seen; columns = [| C.Any (C.of_list T.Int !seen) |]; selection = None });
                }
              in
              let out = ref [] in
              let sink =
                X.Chunked.sink ~scratch ~keys:[ 0 ] ~columns:[ 0 ] ~make
                  { X.Sink.push = (fun b -> out := b :: !out); finish = ignore }
              in
              List.iter sink.push batches;
              sink.finish ();
              let chunks = List.rev_map (fun (b : Engine_core.Batch.t) -> List.init b.length (C.get (C.cast T.Int b.columns.(0)))) !out in
              let last l = List.nth l (List.length l - 1) in
              List.concat chunks = keys
              && List.for_all2 (fun a b -> last a <> List.hd b)
                   (List.filteri (fun i _ -> i < List.length chunks - 1) chunks)
                   (List.tl chunks))))

(* Dictionaries: a base read in place, strings added after it (enough to grow the index
   several times), against an association list. *)
module D = Engine_core.Dict

let dict_test =
  let gen_string = G.(oneof_weighted [ (4, string_size ~gen:(char_range 'a' 'e') (int_range 0 4)); (1, string_size (int_range 0 40)) ]) in
  QCheck.Test.make ~name:"Dict: find and add (index off the heap) = association list" ~count:300
    (QCheck.make
       ~print:(fun (b, a) -> Printf.sprintf "base %s, added %s" (String.concat "," (List.map String.escaped b)) (String.concat "," (List.map String.escaped a)))
       G.(pair (list_size (int_range 0 60) gen_string) (list_size (int_range 0 300) gen_string)))
    (fun (base, added) ->
      let base = List.sort_uniq compare base in
      let data = Bigarray.Array1.create Bigarray.char Bigarray.c_layout (List.fold_left (fun n s -> n + String.length s) 0 base) in
      let ends = B.create B.int64 (List.length base) in
      let pos = ref 0 in
      List.iteri
        (fun i s ->
          String.iteri (fun k c -> Bigarray.Array1.set data (!pos + k) c) s;
          pos := !pos + String.length s;
          Bigarray.Array1.set ends i (Int64.of_int !pos))
        base;
      let d = D.of_buffers ~data ~ends in
      let known = ref (List.mapi (fun i s -> (s, i)) base) in
      List.for_all (fun (s, i) -> D.find d s = Some i) !known
      && List.for_all
           (fun s ->
             let expected = List.assoc_opt s !known in
             D.find d s = expected
             &&
             let code = D.add d s in
             (match expected with Some c -> code = c | None -> code = List.length !known)
             && (if expected = None then known := (s, code) :: !known;
                 D.get d code = s))
           added
      && List.for_all (fun (s, i) -> D.find d s = Some i && D.get d i = s) !known
      && D.size d = List.length !known
      && D.find d "not\000there" = None)

let dict_duplicate_test =
  QCheck.Test.make ~name:"Dict: a duplicated base string is refused when indexed" ~count:1 QCheck.unit (fun () ->
      let data = Bigarray.Array1.create Bigarray.char Bigarray.c_layout 4 in
      String.iteri (fun k c -> Bigarray.Array1.set data k c) "abab";
      let ends = B.create B.int64 2 in
      Bigarray.Array1.set ends 0 2L;
      Bigarray.Array1.set ends 1 4L;
      match D.find (D.of_buffers ~data ~ends) "ab" with _ -> false | exception Invalid_argument _ -> true)

let () =
  QCheck_base_runner.run_tests_main
    [
      eval_test; filter_test; permutation_test; key_index_test; pool_test; store_pieces_test; chunked_test; dict_test;
      dict_duplicate_test;
    ]
