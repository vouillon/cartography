module A = Bigarray.Array1
module B = Engine_buffer
module Builder = Column.Builder

(* A batch received but not emitted yet: its rows (compacted), the evaluated arguments
   of the functions, and where partitions start. *)
type pending = { batch : Batch.t; args : Column.any option array; starts : bool array }

let arg (Rexpr.Any_win w) b : Column.any option =
  let ev e = Some (Column.Any (Eval.eval e b)) in
  match w with
  | Rexpr.Running_sum { x; _ } -> ev x
  | Rexpr.Running_count { cond; _ } -> ev cond
  | Rexpr.Lag e | Rexpr.Lead e -> ev e
  | Rexpr.Index | Rexpr.Is_first | Rexpr.Is_last | Rexpr.Has_peers -> None

let bools_of f n =
  let out = B.create B.uint8 n in
  for i = 0 to n - 1 do
    A.unsafe_set out i (if f i then 1 else 0)
  done;
  Column.Any (Column.of_bools out)

let lag_validity ~n ~(starts : bool array) ~(a_val : B.uint8s option)
    ~(prev_val : B.uint8s option) ~prev_last =
  let v = B.create B.uint8 n in
  let has_null = ref false in
  if Array.unsafe_get starts 0 then begin
    A.unsafe_set v 0 0;
    has_null := true
  end
  else begin
    let ok = match prev_val with None -> 1 | Some pv -> A.unsafe_get pv prev_last in
    if ok = 0 then has_null := true;
    A.unsafe_set v 0 ok
  end;
  (match a_val with
  | None ->
      for i = 1 to n - 1 do
        if Array.unsafe_get starts i then begin
          A.unsafe_set v i 0;
          has_null := true
        end
        else A.unsafe_set v i 1
      done
  | Some av ->
      for i = 1 to n - 1 do
        if Array.unsafe_get starts i then begin
          A.unsafe_set v i 0;
          has_null := true
        end
        else begin
          let ok = A.unsafe_get av (i - 1) in
          if ok = 0 then has_null := true;
          A.unsafe_set v i ok
        end
      done);
  if !has_null then Some v else None

let lead_validity ~n ~(starts : bool array) ~last_ends ~(a_val : B.uint8s option)
    ~(next_val : B.uint8s option) =
  let v = B.create B.uint8 n in
  let has_null = ref false in
  (match a_val with
  | None ->
      for i = 0 to n - 2 do
        if Array.unsafe_get starts (i + 1) then begin
          A.unsafe_set v i 0;
          has_null := true
        end
        else A.unsafe_set v i 1
      done
  | Some av ->
      for i = 0 to n - 2 do
        if Array.unsafe_get starts (i + 1) then begin
          A.unsafe_set v i 0;
          has_null := true
        end
        else begin
          let ok = A.unsafe_get av (i + 1) in
          if ok = 0 then has_null := true;
          A.unsafe_set v i ok
        end
      done);
  if last_ends then begin
    A.unsafe_set v (n - 1) 0;
    has_null := true
  end
  else begin
    let ok = match next_val with None -> 1 | Some nv -> A.unsafe_get nv 0 in
    if ok = 0 then has_null := true;
    A.unsafe_set v (n - 1) ok
  end;
  if !has_null then Some v else None

(* Input sorted by partition, then by the window's order. Each batch is held back until
   the first row of the next one is known, which tells whether its last row ends a
   partition and gives [lead] its value. *)
let window within (funcs : Rexpr.any_win array) (sink : Sink.t) =
  (* State carried from row to row, across batches. *)
  let counters = Array.make (Array.length funcs) 0 in
  let previous = ref None (* the last emitted batch *) in
  let pending = ref None in
  let emit p ~last_ends ~(next : pending option) =
    let n = p.batch.length in
    let starts = p.starts in
    let ends i = if i < n - 1 then Array.unsafe_get starts (i + 1) else last_ends in
    let column k (Rexpr.Any_win w) =
      let ty = Rexpr.win_ty w in
      match w with
      | Rexpr.Index ->
          let out = B.create B.int64 n in
          let c = ref (Array.unsafe_get counters k) in
          for i = 0 to n - 1 do
            c := if Array.unsafe_get starts i then 0 else !c + 1;
            A.unsafe_set out i (Int64.of_int !c)
          done;
          Array.unsafe_set counters k !c;
          Column.Any (Column.of_ints out)
      | Rexpr.Is_first -> bools_of (fun i -> Array.unsafe_get starts i) n
      | Rexpr.Is_last -> bools_of ends n
      | Rexpr.Has_peers -> bools_of (fun i -> not (Array.unsafe_get starts i && ends i)) n
      | Rexpr.Running_sum { exclusive; _ } ->
          let x = Column.cast Type.Int (Option.get p.args.(k)) in
          let out = B.create B.int64 n in
          let acc = ref (Array.unsafe_get counters k) in
          for i = 0 to n - 1 do
            if Array.unsafe_get starts i then acc := 0;
            let before = !acc in
            let v = if Column.is_null x i then 0 else Column.get x i in
            acc := before + v;
            A.unsafe_set out i (Int64.of_int (if exclusive then before else !acc))
          done;
          Array.unsafe_set counters k !acc;
          Column.Any (Column.of_ints out)
      | Rexpr.Running_count { exclusive; _ } ->
          let c = Column.cast Type.Bool (Option.get p.args.(k)) in
          let out = B.create B.int64 n in
          let acc = ref (Array.unsafe_get counters k) in
          let (Column.Bools cb) = Column.data c in
          (match Column.validity c with
          | None ->
              for i = 0 to n - 1 do
                if Array.unsafe_get starts i then acc := 0;
                let before = !acc in
                if A.unsafe_get cb i <> 0 then acc := before + 1;
                A.unsafe_set out i (Int64.of_int (if exclusive then before else !acc))
              done
          | Some cv ->
              for i = 0 to n - 1 do
                if Array.unsafe_get starts i then acc := 0;
                let before = !acc in
                if A.unsafe_get cv i <> 0 && A.unsafe_get cb i <> 0 then acc := before + 1;
                A.unsafe_set out i (Int64.of_int (if exclusive then before else !acc))
              done);
          Array.unsafe_set counters k !acc;
          Column.Any (Column.of_ints out)
      | Rexpr.Lag _ -> (
          let a = Column.cast ty (Option.get p.args.(k)) in
          let prev_col_opt =
            if Array.unsafe_get starts 0 then None
            else
              let q = Option.get !previous in
              Some (Column.cast ty (Option.get q.args.(k)), q.batch.length - 1)
          in
          let prev_val, prev_last =
            match prev_col_opt with Some (pc, pl) -> (Column.validity pc, pl) | None -> (None, 0)
          in
          let validity () =
            lag_validity ~n ~starts ~a_val:(Column.validity a) ~prev_val ~prev_last
          in
          match Column.data a with
          | Column.Ints src ->
              let dst = B.create B.int64 n in
              (match prev_col_opt with
              | Some (pc, pl) -> (
                  match Column.data pc with
                  | Column.Ints ps -> A.unsafe_set dst 0 (A.unsafe_get ps pl)
                  | Column.Ints32 ps -> A.unsafe_set dst 0 (Int64.of_int32 (A.unsafe_get ps pl)))
              | None -> A.unsafe_set dst 0 0L);
              for i = 1 to n - 1 do
                A.unsafe_set dst i
                  (if Array.unsafe_get starts i then 0L else A.unsafe_get src (i - 1))
              done;
              Column.Any (Column.of_ints ?validity:(validity ()) dst)
          | Column.Ints32 src -> (
              match prev_col_opt with
              | Some (pc, pl) -> (
                  match Column.data pc with
                  | Column.Ints ps ->
                      let dst = B.create B.int64 n in
                      A.unsafe_set dst 0 (A.unsafe_get ps pl);
                      for i = 1 to n - 1 do
                        A.unsafe_set dst i
                          (if Array.unsafe_get starts i then 0L
                           else Int64.of_int32 (A.unsafe_get src (i - 1)))
                      done;
                      Column.Any (Column.of_ints ?validity:(validity ()) dst)
                  | Column.Ints32 ps ->
                      let dst = B.create B.int32 n in
                      A.unsafe_set dst 0 (A.unsafe_get ps pl);
                      for i = 1 to n - 1 do
                        A.unsafe_set dst i
                          (if Array.unsafe_get starts i then 0l else A.unsafe_get src (i - 1))
                      done;
                      Column.Any (Column.of_ints32 ?validity:(validity ()) dst))
              | None ->
                  let dst = B.create B.int32 n in
                  A.unsafe_set dst 0 0l;
                  for i = 1 to n - 1 do
                    A.unsafe_set dst i
                      (if Array.unsafe_get starts i then 0l else A.unsafe_get src (i - 1))
                  done;
                  Column.Any (Column.of_ints32 ?validity:(validity ()) dst))
          | Column.Floats src ->
              let dst = B.create B.float64 n in
              (match prev_col_opt with
              | Some (pc, pl) ->
                  let (Column.Floats ps) = Column.data pc in
                  A.unsafe_set dst 0 (A.unsafe_get ps pl)
              | None -> A.unsafe_set dst 0 0.);
              for i = 1 to n - 1 do
                A.unsafe_set dst i
                  (if Array.unsafe_get starts i then 0. else A.unsafe_get src (i - 1))
              done;
              Column.Any (Column.of_floats ?validity:(validity ()) dst)
          | Column.Bools src ->
              let dst = B.create B.uint8 n in
              (match prev_col_opt with
              | Some (pc, pl) ->
                  let (Column.Bools ps) = Column.data pc in
                  A.unsafe_set dst 0 (if A.unsafe_get ps pl <> 0 then 1 else 0)
              | None -> A.unsafe_set dst 0 0);
              for i = 1 to n - 1 do
                A.unsafe_set dst i
                  (if Array.unsafe_get starts i then 0
                   else if A.unsafe_get src (i - 1) <> 0 then 1
                   else 0)
              done;
              Column.Any (Column.of_bools ?validity:(validity ()) dst)
          | Column.Strings _ | Column.Lists _ ->
              let out = Builder.create ~capacity:n ?dict:(Column.dict a) ty in
              for i = 0 to n - 1 do
                if Array.unsafe_get starts i then Builder.add_null out
                else if i > 0 then Builder.add_from out a (i - 1)
                else
                  let pc, pl = Option.get prev_col_opt in
                  Builder.add_from out pc pl
              done;
              Column.Any (Builder.finish out))
      | Rexpr.Lead _ -> (
          let a = Column.cast ty (Option.get p.args.(k)) in
          let next_col_opt =
            if last_ends then None
            else Some (Column.cast ty (Option.get (Option.get next).args.(k)))
          in
          let next_val = Option.bind next_col_opt Column.validity in
          let validity () =
            lead_validity ~n ~starts ~last_ends ~a_val:(Column.validity a) ~next_val
          in
          match Column.data a with
          | Column.Ints src ->
              let dst = B.create B.int64 n in
              for i = 0 to n - 2 do
                A.unsafe_set dst i
                  (if Array.unsafe_get starts (i + 1) then 0L else A.unsafe_get src (i + 1))
              done;
              (match next_col_opt with
              | Some nc -> (
                  match Column.data nc with
                  | Column.Ints ns -> A.unsafe_set dst (n - 1) (A.unsafe_get ns 0)
                  | Column.Ints32 ns -> A.unsafe_set dst (n - 1) (Int64.of_int32 (A.unsafe_get ns 0)))
              | None -> A.unsafe_set dst (n - 1) 0L);
              Column.Any (Column.of_ints ?validity:(validity ()) dst)
          | Column.Ints32 src -> (
              match next_col_opt with
              | Some nc -> (
                  match Column.data nc with
                  | Column.Ints ns ->
                      let dst = B.create B.int64 n in
                      for i = 0 to n - 2 do
                        A.unsafe_set dst i
                          (if Array.unsafe_get starts (i + 1) then 0L
                           else Int64.of_int32 (A.unsafe_get src (i + 1)))
                      done;
                      A.unsafe_set dst (n - 1) (A.unsafe_get ns 0);
                      Column.Any (Column.of_ints ?validity:(validity ()) dst)
                  | Column.Ints32 ns ->
                      let dst = B.create B.int32 n in
                      for i = 0 to n - 2 do
                        A.unsafe_set dst i
                          (if Array.unsafe_get starts (i + 1) then 0l else A.unsafe_get src (i + 1))
                      done;
                      A.unsafe_set dst (n - 1) (A.unsafe_get ns 0);
                      Column.Any (Column.of_ints32 ?validity:(validity ()) dst))
              | None ->
                  let dst = B.create B.int32 n in
                  for i = 0 to n - 2 do
                    A.unsafe_set dst i
                      (if Array.unsafe_get starts (i + 1) then 0l else A.unsafe_get src (i + 1))
                  done;
                  A.unsafe_set dst (n - 1) 0l;
                  Column.Any (Column.of_ints32 ?validity:(validity ()) dst))
          | Column.Floats src ->
              let dst = B.create B.float64 n in
              for i = 0 to n - 2 do
                A.unsafe_set dst i
                  (if Array.unsafe_get starts (i + 1) then 0. else A.unsafe_get src (i + 1))
              done;
              (match next_col_opt with
              | Some nc ->
                  let (Column.Floats ns) = Column.data nc in
                  A.unsafe_set dst (n - 1) (A.unsafe_get ns 0)
              | None -> A.unsafe_set dst (n - 1) 0.);
              Column.Any (Column.of_floats ?validity:(validity ()) dst)
          | Column.Bools src ->
              let dst = B.create B.uint8 n in
              for i = 0 to n - 2 do
                A.unsafe_set dst i
                  (if Array.unsafe_get starts (i + 1) then 0
                   else if A.unsafe_get src (i + 1) <> 0 then 1
                   else 0)
              done;
              (match next_col_opt with
              | Some nc ->
                  let (Column.Bools ns) = Column.data nc in
                  A.unsafe_set dst (n - 1) (if A.unsafe_get ns 0 <> 0 then 1 else 0)
              | None -> A.unsafe_set dst (n - 1) 0);
              Column.Any (Column.of_bools ?validity:(validity ()) dst)
          | Column.Strings _ | Column.Lists _ ->
              let out = Builder.create ~capacity:n ?dict:(Column.dict a) ty in
              for i = 0 to n - 1 do
                if ends i then Builder.add_null out
                else if i < n - 1 then Builder.add_from out a (i + 1)
                else Builder.add_from out (Option.get next_col_opt) 0
              done;
              Column.Any (Builder.finish out))
    in
    sink.push
      {
        length = n;
        columns = Array.append p.batch.columns (Array.mapi column funcs);
        selection = None;
      };
    previous := Some p
  in
  let push (b : Batch.t) =
    if Batch.rows b > 0 then begin
      let b = Keys.compact b in
      let n = b.length in
      let starts = Array.make n false in
      Array.iter (fun i -> starts.(i) <- true) (Keys.run_starts b.columns within n);
      (match !pending with
      | Some p ->
          starts.(0) <-
            not (Keys.equal_on p.batch.columns b.columns within (p.batch.length - 1) 0)
      | None -> ());
      let e = { batch = b; args = Array.map (fun f -> arg f b) funcs; starts } in
      Option.iter (fun p -> emit p ~last_ends:starts.(0) ~next:(Some e)) !pending;
      pending := Some e
    end
  in
  let finish () =
    Option.iter (fun p -> emit p ~last_ends:true ~next:None) !pending;
    pending := None;
    sink.finish ()
  in
  { Sink.push; finish }
