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
module D = Engine_core.Dict

(* Temporary files (the scratch of the stores tested) in the build tree. *)
let () = Test_tmp.setup ()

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
let gen_opt ~nulls g =
  if nulls then G.(option ~ratio:0.8 g) else G.map Option.some g

let gen_column (type a) (ty : a T.t) n ~nulls : a C.t G.t =
  let col g =
    G.(map (C.of_options ty) (list_size (return n) (gen_opt ~nulls g)))
  in
  match ty with
  | T.Int -> col gen_int
  | T.Float ->
      col G.(oneof_list [ 0.; -0.; 1.5; -2.; nan; infinity; neg_infinity ])
  | T.Bool -> col G.bool
  | T.String ->
      col
        G.(map (fun i -> strings.(i)) (int_range 0 (Array.length strings - 1)))
  | T.List T.Int -> col G.(list_size (int_range 0 3) gen_int)
  | _ -> assert false

(* A batch of five columns (int, int, bool, string, float) and a random selection. *)
let gen_batch =
  G.(
    let* n =
      oneof_weighted
        [ (1, return 1); (3, int_range 2 40); (1, int_range 41 300) ]
    in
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
    let columns =
      [| C.Any i1; C.Any i2; C.Any b; C.Any s; C.Any f; C.Any l |]
    in
    let selection =
      if not select then None
      else
        let rows =
          List.filteri (fun i _ -> List.nth keep i < 0.6) (List.init n Fun.id)
        in
        Some
          (B.init B.int32 (List.length rows) (fun k ->
               Int32.of_int (List.nth rows k)))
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
              (int_range 0 4)
              (gen_int_expr (d - 1))
              (gen_int_expr (d - 1)) );
          (1, map (fun c -> R.Int_of_bool c) (gen_bool_expr (d - 1)));
          ( 1,
            map2
              (fun x y -> R.Coalesce (x, y))
              (gen_int_expr (d - 1))
              (gen_int_expr (d - 1)) );
          ( 1,
            map3
              (fun c x y -> R.If (c, x, y))
              (gen_bool_expr (d - 1))
              (gen_int_expr (d - 1))
              (gen_int_expr (d - 1)) );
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
          cmp
            (oneof
               [
                 return s;
                 map (fun i -> R.Const (T.String, strings.(i))) (int_range 0 6);
                 return (R.Const (T.String, "absent"));
               ]);
          cmp
            (oneof
               [
                 return f;
                 return (R.Const (T.Float, 0.));
                 return (R.Const (T.Float, nan));
               ]);
          cmp (oneof [ return b; return (R.Const (T.Bool, false)) ]);
          return (R.Is_null i1);
          return (R.Is_null s);
          return (R.Is_null l);
        ])
  in
  if d = 0 then leaf
  else
    G.(
      oneof_weighted
        [
          (2, leaf);
          (2, cmp (gen_int_expr (d - 1)));
          ( 1,
            map2
              (fun x y -> R.And (x, y))
              (gen_bool_expr (d - 1))
              (gen_bool_expr (d - 1)) );
          ( 1,
            map2
              (fun x y -> R.Or (x, y))
              (gen_bool_expr (d - 1))
              (gen_bool_expr (d - 1)) );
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
          (pair
             (oneof [ return f; return (R.Float_of_int i1) ])
             (oneof [ return f; return (R.Const (T.Float, 0.)) ]));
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
              | Some sel ->
                  List.mem (Int32.of_int i)
                    (List.init (B.length sel) (Bigarray.Array1.get sel))
            then "*"
            else " ")
           i
           (String.concat ", "
              (Array.to_list
                 (Array.map
                    (fun (C.Any c) -> V.to_string (C.value c i))
                    bt.columns)))))

let values_at (bt : Engine_core.Batch.t) c =
  let out = ref [] in
  Engine_core.Batch.iter_rows bt (fun i -> out := C.value c i :: !out);
  List.rev !out

let eval_test =
  QCheck.Test.make
    ~name:"Eval = Eval_ref (typed paths against the generic evaluator)"
    ~count:2000
    (QCheck.make
       G.(pair gen_batch gen_any_expr)
       ~print:(fun (bt, R.Any e) ->
         Printf.sprintf "%s\n%s"
           (R.to_string (Printf.sprintf "c%d") e)
           (show_batch bt)))
    (fun (bt, R.Any e) ->
      let typed = values_at bt (X.Eval.eval e bt)
      and generic = values_at bt (X.Eval_ref.eval e bt) in
      (* NaN compares equal to itself in the engine's order. *)
      List.compare V.compare typed generic = 0
      || QCheck.Test.fail_reportf "typed:   %s\ngeneric: %s"
           (String.concat " " (List.map V.to_string typed))
           (String.concat " " (List.map V.to_string generic)))

let filter_test =
  QCheck.Test.make ~name:"Eval.filter = rows where Eval_ref is true" ~count:1000
    (QCheck.make
       G.(pair gen_batch (gen_bool_expr 3))
       ~print:(fun (bt, e) ->
         Printf.sprintf "%s\n%s"
           (R.to_string (Printf.sprintf "c%d") e)
           (show_batch bt)))
    (fun (bt, e) ->
      let generic = X.Eval_ref.eval e bt in
      let expected = ref [] in
      Engine_core.Batch.iter_rows bt (fun i ->
          if C.get_opt generic i = Some true then expected := i :: !expected);
      let actual =
        match X.Eval.filter e bt with
        | None -> []
        | Some b' ->
            List.init (Engine_core.Batch.rows b') (Engine_core.Batch.row b')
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
  QCheck.Test.make ~name:"Permutation.sort (radix) = stable comparison sort"
    ~count:2000
    (QCheck.make gen_sort_case ~print:(fun (bt, keys) ->
         Printf.sprintf "keys=%s\n%s"
           (String.concat "," (List.map string_of_int keys))
           (show_batch bt)))
    (fun (bt, keys) ->
      let prev = Engine_kernels.Active.current () in
      Engine_kernels.Active.set Engine_kernels.Active.Ocaml;
      let ocaml = X.Permutation.sort bt.columns keys in
      Engine_kernels.Active.set Engine_kernels.Active.Rust;
      let rust = X.Permutation.sort bt.columns keys in
      Engine_kernels.Active.set prev;
      let expected = X.Permutation.sort_by_comparison bt.columns keys in
      ocaml = expected && rust = expected)

(* ---- Key index ---- *)

let gen_keys =
  G.(
    let* n =
      oneof_weighted
        [
          (1, return 0);
          (1, return 1);
          (3, int_range 2 50);
          (1, int_range 51 2000);
        ]
    in
    let* kind = int_range 0 3 in
    let key =
      match kind with
      | 0 -> int_range 0 ((2 * n) + 1) (* dense *)
      | 1 -> int (* sparse, any sign *)
      | 2 ->
          map
            (fun i -> (i / 10 * 100_000) + (i mod 10))
            (int_range 0 ((3 * n) + 1))
          (* clustered *)
      | _ -> gen_int
    in
    let* keys = list_size (return n) (option ~ratio:0.95 key) in
    let+ probes = list_size (return 50) (oneof [ key; gen_int ]) in
    (keys, probes))

let key_index_test =
  QCheck.Test.make ~name:"Key_index.find = first row of the key (or -1)"
    ~count:1000
    (QCheck.make gen_keys ~print:(fun (keys, probes) ->
         Printf.sprintf "keys=%s\nprobes=%s"
           (String.concat ","
              (List.map
                 (function None -> "null" | Some k -> string_of_int k)
                 keys))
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
      let check_batch idx ps =
        let n = List.length ps in
        let pb = Engine_buffer.create Engine_buffer.int64 n in
        let out = Engine_buffer.create Engine_buffer.int32 n in
        List.iteri (fun i k -> Bigarray.Array1.set pb i (Int64.of_int k)) ps;
        X.Key_index.find_batch idx pb ~pos:0 ~len:n ~out ~dst:0;
        let ok = ref true in
        List.iteri
          (fun i k ->
            if Int32.to_int (Bigarray.Array1.get out i) <> first k then
              ok := false)
          ps;
        !ok
      in
      let all_probes = probes @ List.filter_map Fun.id keys in
      let ok_nonuniq =
        List.for_all (fun k -> X.Key_index.find lookup k = first k) all_probes
        && check_batch lookup all_probes
      in
      X.Key_index.free lookup;
      ok_nonuniq
      &&
      match X.Key_index.build c with
      | idx ->
          let ok_uniq =
            unique
            && List.for_all (fun k -> X.Key_index.find idx k = first k) probes
            && check_batch idx all_probes
          in
          X.Key_index.free idx;
          ok_uniq
      | exception Invalid_argument _ -> not unique)

(* ---- Domain pool ---- *)

module Pool = Engine_pool.Pool

exception Task of int

let pool_test =
  QCheck.Test.make
    ~name:"Pool.map_ordered: results in order, first exception by index"
    ~count:200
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
            for k = 0 to i * 7919 mod 13 * 1000 do
              s := !s + k
            done;
            ignore (Sys.opaque_identity !s);
            match fail with
            | Some j when i >= j && i mod 2 = j mod 2 -> raise (Task i)
            | _ -> i * i
          in
          let result =
            match
              Pool.map_ordered ~n f (fun i v -> seen := (i, v) :: !seen)
            with
            | () -> None
            | exception Task i -> Some i
          in
          let expected_fail =
            match fail with Some j when j < n -> Some j | _ -> None
          in
          let upto = match expected_fail with Some j -> j | None -> n in
          result = expected_fail
          && List.rev !seen = List.init upto (fun i -> (i, i * i))
          (* Nested use runs inline. *)
          && Pool.map_ordered ~n:3 (fun i -> i) (fun _ _ -> ()) = ()))

let pool_iter_test =
  QCheck.Test.make
    ~name:"Pool.iter: lock-free dispatch, lowest exception, mixed async"
    ~count:200
    (QCheck.make
       G.(triple (int_range 1 8) (int_range 0 300) (option (int_range 0 299)))
       ~print:(fun (d, n, f) ->
         Printf.sprintf "domains=%d n=%d fail=%s" d n
           (match f with None -> "-" | Some i -> string_of_int i)))
    (fun (domains, n, fail) ->
      Pool.set_domains domains;
      Fun.protect
        ~finally:(fun () -> Pool.set_domains 1)
        (fun () ->
          (* Launch background async tasks first to verify [iter] coexists cleanly. *)
          let bg = Array.init 6 (fun k -> Pool.async (fun () -> k * 3)) in
          let counts = Array.init n (fun _ -> Atomic.make 0) in
          let nested_ok = Atomic.make true in
          let f i =
            if Pool.parallel () then Atomic.set nested_ok false;
            ignore (Atomic.fetch_and_add counts.(i) 1 : int);
            let s = ref 0 in
            for k = 0 to i * 7919 mod 11 * 200 do
              s := !s + k
            done;
            ignore (Sys.opaque_identity !s);
            match fail with
            | Some j when i >= j && i mod 3 = j mod 3 -> raise (Task i)
            | _ -> ()
          in
          let result =
            match Pool.iter ~n f with () -> None | exception Task i -> Some i
          in
          let bg_ok =
            Array.for_all Fun.id
              (Array.mapi (fun k p -> Pool.await p = k * 3) bg)
          in
          let expected_fail =
            match fail with Some j when j < n -> Some j | _ -> None
          in
          let counts_ok =
            match expected_fail with
            | None -> Array.for_all (fun a -> Atomic.get a = 1) counts
            | Some j ->
                let ok = ref true in
                for i = 0 to j do
                  if Atomic.get counts.(i) <> 1 then ok := false
                done;
                !ok
          in
          bg_ok && Atomic.get nested_ok && result = expected_fail && counts_ok))

(* A chunk spilled to disk comes back in pieces of about 1 MB at most (so that a merge
   holding one chunk per run holds little), the same rows in the same order; a chunk of
   at most 1 MB stays whole. Rows of equal size, so that a piece is at most 1 MB and a
   row. *)
let store_pieces_test =
  QCheck.Test.make
    ~name:"Store: spilled chunks cut into pieces of about 1 MB, same rows"
    ~count:30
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
          && List.for_all
               (fun p -> X.Store.columns_bytes p <= mb + (bytes / n))
               pieces
          && List.length pieces = 1 = (bytes <= mb)))

(* 200 interleaved spilled multi-column stores: open writer FDs stay strictly bounded by
   [Scratch.max_open_writers], drop to 0 once closed, and every chunk + cached first_key
   round-trips identically across multiple rounds of LRU eviction and reopen. *)
let store_fd_cap_test =
  QCheck.Test.make
    ~name:"Store: 200 spilled stores stay within FD cap and round-trip" ~count:1
    QCheck.unit (fun () ->
      Pool.set_domains 4;
      Fun.protect
        ~finally:(fun () -> Pool.set_domains 1)
        (fun () ->
          X.Scratch.with_scratch (Filename.get_temp_dir_name ()) (fun scratch ->
              let n_stores = X.Scratch.max_open_writers + 100 in
              let types =
                [| T.Any T.Int; T.Any T.String; T.Any (T.List T.Int) |]
              in
              let dict = D.create () in
              let stores =
                Array.init n_stores (fun _ ->
                    X.Store.create ~first_keys:[ 0 ] scratch types)
              in
              let peak_fds = Atomic.make 0 in
              let record_fds () =
                let cur = X.Scratch.open_writers scratch in
                let rec bump () =
                  let p = Atomic.get peak_fds in
                  if cur > p && not (Atomic.compare_and_set peak_fds p cur) then
                    bump ()
                in
                bump ()
              in
              for round = 0 to 2 do
                Pool.iter ~n:n_stores (fun p ->
                    let k0 = (p * 1000) + (round * 10) in
                    let ints = C.of_list T.Int [ k0; k0 + 1; k0 + 2 ] in
                    let strs =
                      let b = C.Builder.create ~capacity:3 ~dict T.String in
                      C.Builder.add b (Printf.sprintf "s%d_%d" p round);
                      C.Builder.add b "shared";
                      C.Builder.add b (Printf.sprintf "z%d" k0);
                      C.Builder.finish b
                    in
                    let lists =
                      C.of_list (T.List T.Int) [ [ p; round ]; []; [ k0 ] ]
                    in
                    X.Store.add_to_disk stores.(p)
                      [| C.Any ints; C.Any strs; C.Any lists |];
                    record_fds ())
              done;
              let ok_peak = Atomic.get peak_fds <= X.Scratch.max_open_writers in
              Pool.iter ~n:n_stores (fun p ->
                  ignore (X.Store.chunk_count stores.(p) : int));
              let ok_closed = X.Scratch.open_writers scratch = 0 in
              let ok_data = Atomic.make true in
              Pool.iter ~n:n_stores (fun p ->
                  let fk =
                    Option.get (X.Store.first_keys stores.(p) ~keys:[ 0 ])
                  in
                  for round = 0 to 2 do
                    let cols = X.Store.read stores.(p) round in
                    let fcols = fk round in
                    let k0 = (p * 1000) + (round * 10) in
                    let c0 = C.cast T.Int cols.(0) in
                    let fc0 = C.cast T.Int fcols.(0) in
                    let c1 = C.cast T.String cols.(1) in
                    let c2 = C.cast (T.List T.Int) cols.(2) in
                    if
                      C.get c0 0 <> k0
                      || C.get c0 2 <> k0 + 2
                      || C.get fc0 0 <> k0
                      || (not
                            (String.equal (C.get c1 0)
                               (Printf.sprintf "s%d_%d" p round)))
                      || (not (String.equal (C.get c1 1) "shared"))
                      || (not (List.equal Int.equal (C.get c2 0) [ p; round ]))
                      || (not (List.equal Int.equal (C.get c2 1) []))
                      || not (List.equal Int.equal (C.get c2 2) [ k0 ])
                    then Atomic.set ok_data false
                  done);
              Array.iter X.Store.free stores;
              ok_peak && ok_closed && Atomic.get ok_data)))

(* Chunked.sink (parallel group_by and window): every row comes out once, in order,
   and no run of equal keys is split between two instances of the operator. Batches of
   one to a few rows with runs from one row to thousands of batches (a long run used to
   be searched back to its start on every push, copying the batch list at each step:
   cubic in the run's batches). *)
let chunked_test =
  QCheck.Test.make
    ~name:"Chunked.sink: rows in order, runs never split, long runs" ~count:40
    (QCheck.make
       ~print:(fun (d, runs, bs) ->
         Printf.sprintf "domains=%d batch=%d runs=%s" d bs
           (String.concat "," (List.map string_of_int runs)))
       G.(
         triple (int_range 1 4)
           (list_size (int_range 1 12) (oneof_list [ 1; 2; 5; 40; 4000 ]))
           (int_range 1 3)))
    (fun (domains, runs, batch_size) ->
      let keys =
        List.concat (List.mapi (fun k n -> List.init n (fun _ -> k)) runs)
      in
      let batches =
        let rec go acc = function
          | [] -> List.rev acc
          | l ->
              let n = min batch_size (List.length l) in
              go
                (List.filteri (fun i _ -> i < n) l :: acc)
                (List.filteri (fun i _ -> i >= n) l)
        in
        List.map
          (fun ks ->
            {
              Engine_core.Batch.length = List.length ks;
              columns = [| C.Any (C.of_list T.Int ks) |];
              selection = None;
            })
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
                          {
                            Engine_core.Batch.length = List.length !seen;
                            columns = [| C.Any (C.of_list T.Int !seen) |];
                            selection = None;
                          });
                }
              in
              let out = ref [] in
              let sink =
                X.Chunked.sink ~scratch ~keys:[ 0 ] ~columns:[ 0 ] ~make
                  { X.Sink.push = (fun b -> out := b :: !out); finish = ignore }
              in
              List.iter sink.push batches;
              sink.finish ();
              let chunks =
                List.rev_map
                  (fun (b : Engine_core.Batch.t) ->
                    List.init b.length (C.get (C.cast T.Int b.columns.(0))))
                  !out
              in
              let last l = List.nth l (List.length l - 1) in
              List.concat chunks = keys
              && List.for_all2
                   (fun a b -> last a <> List.hd b)
                   (List.filteri (fun i _ -> i < List.length chunks - 1) chunks)
                   (List.tl chunks))))

(* Join_op.lookup_join_partitioned over a right store of no chunk. The executor no longer
   partitions an empty right side (it joins it in memory), so only this test reaches the
   case: before 5d0d967, its one partition read a right chunk that did not exist
   (Invalid_argument). Every kind, the right side known sorted or not, on 1 and 2
   domains, under a budget of 1 byte exceeded by a held reservation: the rows of
   [lookup_join] over one empty chunk, in the left order (null keys, a batch with a
   selection); nothing left reserved. *)
let empty_partitioned_test =
  QCheck.Test.make
    ~name:
      "Join_op: partitioned lookup join over an empty right store = lookup join"
    ~count:1 QCheck.unit (fun () ->
      let n = 1000 and batch = 64 in
      let keys =
        C.of_options T.Int
          (List.init n (fun i -> if i mod 7 = 0 then None else Some (i mod 13)))
      in
      let strs = C.of_list T.String (List.init n string_of_int) in
      let left_types = [| T.Any T.Int; T.Any T.String |] in
      let right_types = [| T.Any T.Int; T.Any T.Int |] in
      let batches =
        List.init
          ((n + batch - 1) / batch)
          (fun k ->
            let pos = k * batch in
            let len = min batch (n - pos) in
            {
              Engine_core.Batch.length = len;
              columns =
                [| C.Any (C.sub keys ~pos ~len); C.Any (C.sub strs ~pos ~len) |];
              selection =
                (if k = 1 then begin
                   let sel = B.create B.int32 (len / 2) in
                   for i = 0 to (len / 2) - 1 do
                     Bigarray.Array1.set sel i (Int32.of_int (2 * i))
                   done;
                   Some sel
                 end
                 else None);
            })
      in
      let run join =
        let out = ref [] in
        let sink =
          join
            {
              X.Sink.push = (fun b -> out := X.Keys.compact b :: !out);
              finish = ignore;
            }
        in
        List.iter sink.X.Sink.push batches;
        sink.finish ();
        List.concat_map
          (fun (b : Engine_core.Batch.t) ->
            List.init b.length (fun i ->
                Array.to_list
                  (Array.map (fun (C.Any c) -> C.value c i) b.columns)))
          (List.rev !out)
      in
      let empty =
        [| C.Any (C.of_list T.Int []); C.Any (C.of_list T.Int []) |]
      in
      List.for_all
        (fun (kind : Engine_plan.Logical.join_kind) ->
          let expected = run (X.Join_op.lookup_join kind 0 0 [| empty |]) in
          List.for_all
            (fun (domains, sorted) ->
              Pool.set_domains domains;
              X.Settings.set_memory (Some 1);
              X.Budget.force 64;
              let rows =
                Fun.protect
                  ~finally:(fun () ->
                    X.Budget.release 64;
                    X.Settings.set_memory None;
                    Pool.set_domains 1)
                  (fun () ->
                    X.Scratch.with_scratch (Filename.get_temp_dir_name ())
                      (fun scratch ->
                        let build = X.Store.create scratch right_types in
                        if X.Store.chunk_count build <> 0 then
                          failwith "a store of no chunk expected";
                        run
                          (X.Join_op.lookup_join_partitioned ~sorted
                             ~batch_size:batch ~scratch ~budget:1 kind 0 0
                             left_types right_types build)))
              in
              (rows = expected && X.Budget.reserved () = 0)
              || QCheck.Test.fail_reportf
                   "kind %s, %d domains, sorted %b: %d rows, %d expected, %d \
                    bytes reserved"
                   (match kind with
                   | Engine_plan.Logical.Inner -> "inner"
                   | Left -> "left"
                   | Semi -> "semi"
                   | Anti -> "anti")
                   domains sorted (List.length rows) (List.length expected)
                   (X.Budget.reserved ()))
            [ (1, false); (1, true); (2, false); (2, true) ])
        [ Engine_plan.Logical.Inner; Left; Semi; Anti ])

(* Merge.parallel_merge against Merge.merge: sorted runs (keys repeating within and across
   runs, with nulls) cut into chunks of random lengths, empty ones included, held in
   memory or in spilled stores; cut into ranges as small as one row, on 1 to 4 domains.
   The same rows in the same order (the third column numbers the rows of each run, so
   that a tie broken the wrong way shows). *)
let parallel_merge_test =
  let gen =
    G.(
      let row =
        pair
          (option ~ratio:0.85 (int_range 0 12))
          (option ~ratio:0.9 (oneof_list [ "a"; "b"; "zz" ]))
      in
      let run =
        pair
          (list_size (int_range 0 200) row)
          (list_size (int_range 1 8) (oneof_list [ 0; 1; 3; 17; 60 ]))
      in
      let* runs = list_size (int_range 1 6) (triple run bool bool) in
      let+ params =
        quad
          (oneof_list [ [ 0 ]; [ 0; 1 ]; [ 1 ] ])
          (oneof_list [ 1; 2; 5; 40; 1000 ])
          (int_range 1 4)
          (oneof_list [ 1; 3; 64 ])
      in
      (runs, params))
  in
  QCheck.Test.make
    ~name:"Merge.parallel_merge = Merge.merge (ranges of keys on the pool)"
    ~count:400
    (QCheck.make
       ~print:(fun (runs, (keys, range_rows, d, bs)) ->
         Printf.sprintf "runs=%s keys=%s range_rows=%d domains=%d batch=%d"
           (String.concat ";"
              (List.map
                 (fun ((rows, cuts), stored, persistent) ->
                   Printf.sprintf "%d rows%s%s cut %s" (List.length rows)
                     (if stored then " stored" else "")
                     (if persistent then " persistent" else "")
                     (String.concat "," (List.map string_of_int cuts)))
                 runs))
           (String.concat "," (List.map string_of_int keys))
           range_rows d bs)
       gen)
    (fun (runs, (keys, range_rows, domains, batch_size)) ->
      let types = [| T.Any T.Int; T.Any T.String; T.Any T.Int |] in
      (* The strings of a run: on the database's dictionary [db] (shared by such runs), or
         on its own with strings of its own, which a merge adds to [db] when its builder
         is on [db]. *)
      let sorted_run db r ((rows, _), _, persistent) =
        let strings =
          let b =
            C.Builder.create
              ?dict:(if persistent then Some db else None)
              T.String
          in
          List.iter
            (fun (_, s) ->
              match s with
              | None -> C.Builder.add_null b
              | Some s ->
                  C.Builder.add b
                    (if persistent then s else s ^ string_of_int r))
            rows;
          C.Builder.finish b
        in
        let cols =
          [|
            C.Any (C.of_options T.Int (List.map fst rows));
            C.Any strings;
            C.Any (C.of_list T.Int (List.mapi (fun i _ -> (r * 1000) + i) rows));
          |]
        in
        let perm = X.Permutation.sort_by_comparison cols keys in
        Array.map (fun (C.Any c) -> C.Any (C.gather c perm)) cols
      in
      (* Chunks of the lengths [cuts] in turn (then the rest), empty ones included. A
         non-empty length always among them: with only zeros, the cutting never ended
         (an endless list of empty chunks took 9 GB before the kernel killed it). *)
      let cut cols cuts =
        let n = X.Store.columns_length cols in
        let cuts =
          Array.of_list
            (if List.for_all (( = ) 0) cuts then cuts @ [ 5 ] else cuts)
        in
        let rec go pos k acc =
          if pos >= n then List.rev acc
          else
            let len = min (n - pos) cuts.(k mod Array.length cuts) in
            go (pos + len) (k + 1)
              (Array.map (fun (C.Any c) -> C.Any (C.sub c ~pos ~len)) cols
              :: acc)
        in
        Array.of_list (go 0 0 [])
      in
      let rows_of batches =
        List.concat_map
          (fun (b : Engine_core.Batch.t) ->
            List.init b.length (fun i ->
                Array.to_list
                  (Array.map (fun (C.Any c) -> C.value c i) b.columns)))
          batches
      in
      let new_db () =
        let d = D.create () in
        List.iter (fun s -> ignore (D.add d s : int)) [ "b"; "a" ];
        D.set_persistent d;
        d
      in
      let db_strings d = List.init (D.size d) (D.get d) in
      X.Scratch.with_scratch (Filename.get_temp_dir_name ()) (fun scratch ->
          (* Two copies of the runs, each with its database dictionary: one merged by
             [merge], the other by [parallel_merge]. *)
          let chunked db =
            List.mapi
              (fun r (((_, cuts), _, _) as run) ->
                cut (sorted_run db r run) cuts)
              runs
          in
          let db1 = new_db () and db2 = new_db () in
          let serial_chunks = chunked db1 and parallel_chunks = chunked db2 in
          let stores = ref [] in
          let as_runs =
            Array.of_list
              (List.map2
                 (fun cs (_, stored, _) ->
                   if stored then begin
                     let st = X.Store.create scratch types in
                     stores := st :: !stores;
                     Array.iter (X.Store.add_columns st) cs;
                     X.Store.spill st;
                     X.Merge.run_of_store ~keys st
                   end
                   else X.Merge.run_of_chunks cs)
                 parallel_chunks runs)
          in
          let sources =
            Array.of_list
              (List.map
                 (fun cs ->
                   let i = ref 0 in
                   X.Merge.source (fun () ->
                       if !i < Array.length cs then begin
                         incr i;
                         Some cs.(!i - 1)
                       end
                       else None))
                 serial_chunks)
          in
          (* The outputs written to the database as they come, as a table writer does:
             appended to builders on its dictionary (a string missing from it is added
             where it first appears). *)
          let writer db =
            let b = C.Builder.create ~dict:db T.String in
            fun (bt : Engine_core.Batch.t) ->
              let c = C.cast T.String bt.columns.(1) in
              C.Builder.append b c ~pos:0 ~len:(C.length c)
          in
          let serial = ref [] and write1 = writer db1 and write2 = writer db2 in
          X.Merge.merge ~batch_size ~keys types sources (fun b ->
              write1 b;
              serial := b :: !serial);
          Pool.set_domains domains;
          let parallel = ref [] in
          Fun.protect
            ~finally:(fun () ->
              Pool.set_domains 1;
              List.iter X.Store.free !stores)
            (fun () ->
              X.Merge.parallel_merge ~scratch ~batch_size ~keys ~range_rows
                types as_runs (fun b ->
                  write2 b;
                  parallel := b :: !parallel));
          let expected = rows_of (List.rev !serial)
          and actual = rows_of (List.rev !parallel) in
          (List.compare (List.compare V.compare) expected actual = 0
          || QCheck.Test.fail_reportf "serial %d rows, parallel %d rows"
               (List.length expected) (List.length actual))
          && (db_strings db1 = db_strings db2
             || QCheck.Test.fail_reportf
                  "database dictionary: serial %s, parallel %s"
                  (String.concat "," (db_strings db1))
                  (String.concat "," (db_strings db2)))))

(* Dictionaries: a base read in place, strings added after it (enough to grow the index
   several times), against an association list. *)

let dict_test =
  let gen_string =
    G.(
      oneof_weighted
        [
          (4, string_size ~gen:(char_range 'a' 'e') (int_range 0 4));
          (1, string_size (int_range 0 40));
        ])
  in
  QCheck.Test.make
    ~name:"Dict: find and add (index off the heap) = association list"
    ~count:300
    (QCheck.make
       ~print:(fun (b, a) ->
         Printf.sprintf "base %s, added %s"
           (String.concat "," (List.map String.escaped b))
           (String.concat "," (List.map String.escaped a)))
       G.(
         pair
           (list_size (int_range 0 60) gen_string)
           (list_size (int_range 0 300) gen_string)))
    (fun (base, added) ->
      let base = List.sort_uniq compare base in
      let data =
        Bigarray.Array1.create Bigarray.char Bigarray.c_layout
          (List.fold_left (fun n s -> n + String.length s) 0 base)
      in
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
             (match expected with
               | Some c -> code = c
               | None -> code = List.length !known)
             &&
             (if expected = None then known := (s, code) :: !known;
              D.get d code = s))
           added
      && List.for_all
           (fun (s, i) -> D.find d s = Some i && D.get d i = s)
           !known
      && D.size d = List.length !known
      && D.find d "not\000there" = None)

let dict_duplicate_test =
  QCheck.Test.make
    ~name:"Dict: a duplicated base string is refused when indexed" ~count:1
    QCheck.unit (fun () ->
      let data = Bigarray.Array1.create Bigarray.char Bigarray.c_layout 4 in
      String.iteri (fun k c -> Bigarray.Array1.set data k c) "abab";
      let ends = B.create B.int64 2 in
      Bigarray.Array1.set ends 0 2L;
      Bigarray.Array1.set ends 1 4L;
      match D.find (D.of_buffers ~data ~ends) "ab" with
      | _ -> false
      | exception Invalid_argument _ -> true)

let rows_of_batches batches =
  List.concat_map
    (fun (b : Engine_core.Batch.t) ->
      List.init b.length (fun i ->
          Array.to_list (Array.map (fun (C.Any c) -> C.value c i) b.columns)))
    batches

(* Bounded fan-in multi-pass merge: merging 25 sorted runs (including empty runs and
   duplicate keys across runs) with [max_fan_in:4] forces 3 merge passes (25 -> 7 -> 2 -> 1),
   frees every input run via [on_run_done], and produces bit-exact identical output to
   single-pass [Merge.merge]. *)
let multipass_merge_test =
  QCheck.Test.make
    ~name:"Sort_op.merge_runs: bounded fan-in multi-pass merge = Merge.merge"
    ~count:1 QCheck.unit (fun () ->
      Pool.set_domains 4;
      Fun.protect
        ~finally:(fun () -> Pool.set_domains 1)
        (fun () ->
          X.Scratch.with_scratch (Filename.get_temp_dir_name ()) (fun scratch ->
              let n_runs = 25 in
              let types = [| T.Any T.Int; T.Any T.Int |] in
              let stores =
                Array.init n_runs (fun r ->
                    let st = X.Store.create ~first_keys:[ 0 ] scratch types in
                    if r mod 6 <> 0 then begin
                      (* 3 chunks per non-empty run, keys overlapping heavily across runs. *)
                      for c = 0 to 2 do
                        let base_k = c * 30 in
                        let len = 40 in
                        let kcol =
                          C.of_list T.Int
                            (List.init len (fun i -> base_k + (i / 3)))
                        in
                        let vcol =
                          C.of_list T.Int
                            (List.init len (fun i ->
                                 (r * 100_000) + (c * 1000) + i))
                        in
                        X.Store.add_to_disk st [| C.Any kcol; C.Any vcol |]
                      done
                    end;
                    ignore (X.Store.chunk_count st : int);
                    st)
              in
              let rows =
                Array.fold_left (fun a st -> a + X.Store.length st) 0 stores
              in
              let sources () =
                Array.map
                  (fun st ->
                    let i = ref 0 in
                    X.Merge.source (fun () ->
                        if !i < X.Store.chunk_count st then begin
                          incr i;
                          Some (X.Store.read st (!i - 1))
                        end
                        else None))
                  stores
              in
              let expected = ref [] in
              X.Merge.merge ~batch_size:37 ~keys:[ 0 ] types (sources ())
                (fun b -> expected := b :: !expected);
              let freed = Array.make n_runs false in
              let actual = ref [] in
              Fun.protect
                ~finally:(fun () -> Array.iter X.Store.free stores)
                (fun () ->
                  X.Sort_op.merge_runs ~max_fan_in:4
                    ~on_run_done:(fun i ->
                      freed.(i) <- true;
                      X.Store.free stores.(i))
                    ~batch_size:37 ~scratch ~keys:[ 0 ] ~rows ~bytes:(rows * 16)
                    types
                    (Array.map (X.Merge.run_of_store ~keys:[ 0 ]) stores)
                    sources
                    (fun b -> actual := b :: !actual));
              let exp_rows = rows_of_batches (List.rev !expected)
              and act_rows = rows_of_batches (List.rev !actual) in
              let ok_full =
                Array.for_all Fun.id freed
                && List.compare (List.compare V.compare) exp_rows act_rows = 0
              in
              (* Partial first pass: 10 runs with max_fan_in = 7 merges only 4 runs
                 first, leaving 6 original runs untouched until the final pass. *)
              let n2 = 10 in
              let stores2 =
                Array.init n2 (fun r ->
                    let st = X.Store.create ~first_keys:[ 0 ] scratch types in
                    let len = 30 in
                    let kcol =
                      C.of_list T.Int
                        (List.init len (fun i -> (i / 2) + (r mod 3)))
                    in
                    let vcol =
                      C.of_list T.Int (List.init len (fun i -> (r * 1000) + i))
                    in
                    X.Store.add_to_disk st [| C.Any kcol; C.Any vcol |];
                    ignore (X.Store.chunk_count st : int);
                    st)
              in
              let rows2 = n2 * 30 in
              let sources2 () =
                Array.map
                  (fun st ->
                    let done_ = ref false in
                    X.Merge.source (fun () ->
                        if !done_ then None
                        else (
                          done_ := true;
                          Some (X.Store.read st 0))))
                  stores2
              in
              let exp2 = ref [] in
              X.Merge.merge ~batch_size:19 ~keys:[ 0 ] types (sources2 ())
                (fun b -> exp2 := b :: !exp2);
              let freed2 = Array.make n2 false in
              let act2 = ref [] in
              Fun.protect
                ~finally:(fun () -> Array.iter X.Store.free stores2)
                (fun () ->
                  X.Sort_op.merge_runs ~max_fan_in:7
                    ~on_run_done:(fun i ->
                      freed2.(i) <- true;
                      X.Store.free stores2.(i))
                    ~batch_size:19 ~scratch ~keys:[ 0 ] ~rows:rows2
                    ~bytes:(rows2 * 16) types
                    (Array.map (X.Merge.run_of_store ~keys:[ 0 ]) stores2)
                    sources2
                    (fun b -> act2 := b :: !act2));
              let ok_partial =
                Array.for_all Fun.id freed2
                && List.compare (List.compare V.compare)
                     (rows_of_batches (List.rev !exp2))
                     (rows_of_batches (List.rev !act2))
                   = 0
              in
              ok_full && ok_partial)))

(* Heavy-hitter equal-key ranges: both [Merge.parallel_merge] and in-memory parallel
   [Sort_op.sort] (1-key and 2-key Rust merge_drain* paths) split huge runs of equal keys
   across domains while preserving exact input-order stability. *)
let heavy_hitter_test =
  QCheck.Test.make
    ~name:
      "Merge.parallel_merge & Sort_op: heavy-hitter equal keys split stably \
       across domains" ~count:1 QCheck.unit (fun () ->
      Pool.set_domains 4;
      let old_cr = X.Settings.chunk_rows () in
      X.Settings.set_chunk_rows 64;
      Fun.protect
        ~finally:(fun () ->
          X.Settings.set_chunk_rows old_cr;
          Pool.set_domains 1)
        (fun () ->
          X.Scratch.with_scratch (Filename.get_temp_dir_name ()) (fun scratch ->
              (* 1. Merge.parallel_merge with 6 runs of 12 chunks each, 90% key = 42. *)
              let types2 = [| T.Any T.Int; T.Any T.Int |] in
              let n_runs = 6 in
              let runs_data =
                Array.init n_runs (fun r ->
                    Array.init 12 (fun c ->
                        let len = 32 in
                        let kcol =
                          C.of_list T.Int
                            (List.init len (fun i ->
                                 if c = 0 && i < 4 then 1
                                 else if c = 11 && i >= 28 then 99
                                 else 42))
                        in
                        let vcol =
                          C.of_list T.Int
                            (List.init len (fun i ->
                                 (r * 10_000) + (c * 100) + i))
                        in
                        [| C.Any kcol; C.Any vcol |]))
              in
              let sources () =
                Array.map
                  (fun cs ->
                    let i = ref 0 in
                    X.Merge.source (fun () ->
                        if !i < Array.length cs then begin
                          incr i;
                          Some cs.(!i - 1)
                        end
                        else None))
                  runs_data
              in
              let exp_m = ref [] and act_m = ref [] in
              X.Merge.merge ~batch_size:50 ~keys:[ 0 ] types2 (sources ())
                (fun b -> exp_m := b :: !exp_m);
              X.Merge.parallel_merge ~scratch ~batch_size:50 ~keys:[ 0 ]
                ~range_rows:80 types2
                (Array.map X.Merge.run_of_chunks runs_data) (fun b ->
                  act_m := b :: !act_m);
              let ok_merge =
                List.compare (List.compare V.compare)
                  (rows_of_batches (List.rev !exp_m))
                  (rows_of_batches (List.rev !act_m))
                = 0
              in
              (* 2. In-memory parallel Sort_op.sort (1-key & 2-key Rust merge_drain paths)
                 with heavy-hitter keys across 20 chunks (>= 4 * chunk_rows). *)
              let check_in_mem keys =
                let types3 = [| T.Any T.Int; T.Any T.Int; T.Any T.Int |] in
                let batches =
                  List.init 20 (fun b ->
                      let len = 64 in
                      let k0 =
                        C.of_list T.Int
                          (List.init len (fun i ->
                               let g = (b * len) + i in
                               if g mod 17 = 0 then g mod 5 else 7))
                      in
                      let k1 =
                        C.of_list T.Int
                          (List.init len (fun i ->
                               let g = (b * len) + i in
                               if g mod 13 = 0 then g mod 3 else 11))
                      in
                      let seq =
                        C.of_list T.Int (List.init len (fun i -> (b * len) + i))
                      in
                      {
                        Engine_core.Batch.length = len;
                        columns = [| C.Any k0; C.Any k1; C.Any seq |];
                        selection = None;
                      })
                in
                let run_sort domains =
                  Pool.set_domains domains;
                  let out = ref [] in
                  let s =
                    X.Sort_op.sort ~batch_size:48 ~scratch ~keys types3
                      { push = (fun b -> out := b :: !out); finish = ignore }
                  in
                  List.iter s.push batches;
                  s.finish ();
                  rows_of_batches (List.rev !out)
                in
                let r1 = run_sort 1 and r4 = run_sort 4 in
                List.compare (List.compare V.compare) r1 r4 = 0
              in
              ok_merge && check_in_mem [ 0 ] && check_in_mem [ 0; 1 ])))

let buffer_destroy_realloc_test =
  QCheck.Test.make ~count:1 ~name:"engine_buffer: unsafe_realloc & try_destroy"
    QCheck.unit (fun () ->
      let module A = Bigarray.Array1 in
      let module B = Engine_buffer in
      (* 1. In-place grow & shrink across all 4 kinds, detaching old handle. *)
      let b32 = B.init B.int32 16 (fun i -> Int32.of_int (i * 7)) in
      let b32' = B.unsafe_realloc b32 1024 in
      assert (B.length b32 = 0);
      assert (B.length b32' = 1024);
      for i = 0 to 15 do
        assert (Int32.equal (A.get b32' i) (Int32.of_int (i * 7)))
      done;
      let b32'' = B.unsafe_realloc b32' 8 in
      assert (B.length b32' = 0);
      assert (B.length b32'' = 8);
      for i = 0 to 7 do
        assert (Int32.equal (A.get b32'' i) (Int32.of_int (i * 7)))
      done;
      assert (B.try_destroy b32'');
      assert (B.length b32'' = 0);
      assert (not (B.try_destroy b32''));
      (* 2. int64, float64, uint8 *)
      let b64 = B.init B.int64 12 (fun i -> Int64.of_int (i * 1000)) in
      let b64' = B.unsafe_realloc b64 64 in
      assert (B.length b64 = 0 && B.length b64' = 64);
      for i = 0 to 11 do
        assert (Int64.equal (A.get b64' i) (Int64.of_int (i * 1000)))
      done;
      B.unsafe_destroy b64';
      assert (B.length b64' = 0);
      let bf = B.init B.float64 10 (fun i -> float i +. 0.5) in
      let bf' = B.unsafe_realloc bf 40 in
      assert (B.length bf = 0 && B.length bf' = 40);
      for i = 0 to 9 do
        assert (Float.equal (A.get bf' i) (float i +. 0.5))
      done;
      assert (B.try_destroy bf');
      let bu = B.init B.uint8 10 (fun i -> i + 1) in
      let bu' = B.unsafe_realloc bu 40 in
      assert (B.length bu = 0 && B.length bu' = 40);
      for i = 0 to 9 do
        assert (A.get bu' i = i + 1)
      done;
      assert (B.try_destroy bu');
      (* 3. Empty singleton safety *)
      let e0 = B.create B.int32 0 in
      assert (not (B.try_destroy e0));
      B.unsafe_destroy e0;
      let e1 = B.unsafe_realloc e0 16 in
      assert (B.length e0 = 0 && B.length e1 = 16);
      assert (B.try_destroy e1);
      (* 4. Proxied buffer: try_destroy returns false, realloc copies safely *)
      let p = B.init B.int64 32 (fun i -> Int64.of_int i) in
      let sub = B.sub p ~pos:4 ~len:8 in
      assert (not (B.try_destroy p));
      assert (B.length p = 32);
      let p2 = B.unsafe_realloc p 64 in
      assert (B.length p = 32 && B.length p2 = 64);
      for i = 0 to 7 do
        assert (Int64.equal (A.get sub i) (Int64.of_int (i + 4)))
      done;
      for i = 0 to 31 do
        assert (Int64.equal (A.get p2 i) (Int64.of_int i))
      done;
      assert (B.try_destroy p2);
      Gc.full_major ();
      true)

let () =
  QCheck_base_runner.run_tests_main
    [
      eval_test;
      filter_test;
      permutation_test;
      key_index_test;
      pool_test;
      pool_iter_test;
      store_pieces_test;
      store_fd_cap_test;
      chunked_test;
      empty_partitioned_test;
      parallel_merge_test;
      multipass_merge_test;
      heavy_hitter_test;
      dict_test;
      dict_duplicate_test;
      buffer_destroy_realloc_test;
    ]
