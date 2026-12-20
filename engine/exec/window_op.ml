module A = Bigarray.Array1
module B = Engine_buffer
module K = Engine_kernels.Active
module Builder = Column.Builder

(* A batch received but not emitted yet: its rows (compacted), the evaluated arguments
   of the functions, and where partitions start (0/1 uint8 buffer). *)
type pending = {
  batch : Batch.t;
  args : Column.any option array;
  starts : B.uint8s;
}

let arg (Rexpr.Any_win w) b : Column.any option =
  let ev e = Some (Column.Any (Eval.eval e b)) in
  match w with
  | Rexpr.Running_sum { x; _ } -> ev x
  | Rexpr.Running_count { cond; _ } -> ev cond
  | Rexpr.Lag e | Rexpr.Lead e -> ev e
  | Rexpr.Index | Rexpr.Is_first | Rexpr.Is_last | Rexpr.Has_peers -> None

let lag_validity ~n ~(starts : B.uint8s) ~(a_val : B.uint8s option)
    ~(prev_val : B.uint8s option) ~prev_last =
  let v = B.create B.uint8 n in
  let null0 =
    if A.unsafe_get starts 0 <> 0 then begin
      A.unsafe_set v 0 0;
      true
    end
    else begin
      let ok =
        match prev_val with None -> 1 | Some pv -> A.unsafe_get pv prev_last
      in
      A.unsafe_set v 0 ok;
      ok = 0
    end
  in
  let null_rest = K.window_lag_validity ~starts ~a_val ~len:n ~out:v in
  if null0 || null_rest then Some v else None

let lead_validity ~n ~(starts : B.uint8s) ~last_ends ~(a_val : B.uint8s option)
    ~(next_val : B.uint8s option) =
  let v = B.create B.uint8 n in
  let null_init = K.window_lead_validity ~starts ~a_val ~len:n ~out:v in
  let null_last =
    if last_ends then begin
      A.unsafe_set v (n - 1) 0;
      true
    end
    else begin
      let ok = match next_val with None -> 1 | Some nv -> A.unsafe_get nv 0 in
      A.unsafe_set v (n - 1) ok;
      ok = 0
    end
  in
  if null_init || null_last then Some v else None

let is_all_index (funcs : Rexpr.any_win array) =
  Array.length funcs > 0
  && Array.for_all
       (function Rexpr.Any_win Rexpr.Index -> true | _ -> false)
       funcs

let fill_index_batch ~base ~nfuncs (b : Batch.t) =
  let b = if Option.is_none b.selection then b else Keys.compact b in
  let n = b.length in
  let out = B.create B.int64 n in
  for i = 0 to n - 1 do
    A.unsafe_set out i (Int64.of_int (base + i))
  done;
  let col = Column.Any (Column.of_ints out) in
  {
    Batch.length = n;
    columns = Array.append b.columns (Array.make nfuncs col);
    selection = None;
  }

(* Input sorted by partition, then by the window's order. Each batch is held back until
   the first row of the next one is known, which tells whether its last row ends a
   partition and gives [lead] its value. *)
let window within (funcs : Rexpr.any_win array) (sink : Sink.t) =
  if List.is_empty within && is_all_index funcs then begin
    let counter = ref 0 and nfuncs = Array.length funcs in
    let push (b : Batch.t) =
      let n = Batch.rows b in
      if n > 0 then begin
        let base = !counter in
        counter := base + n;
        sink.push (fill_index_batch ~base ~nfuncs b)
      end
    in
    { Sink.push; finish = sink.finish }
  end
  else begin
    (* State carried from row to row, across batches. *)
    let counters = Array.make (Array.length funcs) 0 in
    let previous = ref None (* the last emitted batch *) in
    let pending = ref None in
    let emit p ~last_ends ~(next : pending option) =
      let n = p.batch.length in
      let starts = p.starts in
      let ends i =
        if i < n - 1 then A.unsafe_get starts (i + 1) <> 0 else last_ends
      in
      let column k (Rexpr.Any_win w) =
        let ty = Rexpr.win_ty w in
        match w with
        | Rexpr.Index ->
            let out = B.create B.int64 n in
            let c =
              K.window_index ~starts ~len:n
                ~init:(Array.unsafe_get counters k)
                ~out
            in
            Array.unsafe_set counters k c;
            Column.Any (Column.of_ints out)
        | Rexpr.Is_first -> Column.Any (Column.of_bools starts)
        | Rexpr.Is_last ->
            let out = B.create B.uint8 n in
            if n > 1 then B.unsafe_blit_u8 starts 1 out 0 (n - 1);
            A.unsafe_set out (n - 1) (if last_ends then 1 else 0);
            Column.Any (Column.of_bools out)
        | Rexpr.Has_peers ->
            let out = B.create B.uint8 n in
            K.window_has_peers ~starts ~len:n ~last_ends ~out;
            Column.Any (Column.of_bools out)
        | Rexpr.Running_sum { exclusive; _ } ->
            let x = Column.cast Type.Int (Option.get p.args.(k)) in
            let out = B.create B.int64 n in
            let acc = ref (Array.unsafe_get counters k) in
            for i = 0 to n - 1 do
              if A.unsafe_get starts i <> 0 then acc := 0;
              let before = !acc in
              let v = if Column.is_null x i then 0 else Column.get x i in
              acc := before + v;
              A.unsafe_set out i
                (Int64.of_int (if exclusive then before else !acc))
            done;
            Array.unsafe_set counters k !acc;
            Column.Any (Column.of_ints out)
        | Rexpr.Running_count { exclusive; _ } ->
            let c = Column.cast Type.Bool (Option.get p.args.(k)) in
            let out = B.create B.int64 n in
            let (Column.Bools cb) = Column.data c in
            let acc =
              K.window_running_count ~starts ~cond:cb ~valid:(Column.validity c)
                ~len:n
                ~init:(Array.unsafe_get counters k)
                ~exclusive ~out
            in
            Array.unsafe_set counters k acc;
            Column.Any (Column.of_ints out)
        | Rexpr.Lag _ -> (
            let a = Column.cast ty (Option.get p.args.(k)) in
            let prev_col_opt =
              if A.unsafe_get starts 0 <> 0 then None
              else
                let q = Option.get !previous in
                Some (Column.cast ty (Option.get q.args.(k)), q.batch.length - 1)
            in
            let prev_val, prev_last =
              match prev_col_opt with
              | Some (pc, pl) -> (Column.validity pc, pl)
              | None -> (None, 0)
            in
            let validity () =
              lag_validity ~n ~starts ~a_val:(Column.validity a) ~prev_val
                ~prev_last
            in
            match Column.data a with
            | Column.Ints src ->
                let dst = B.create B.int64 n in
                (match prev_col_opt with
                | Some (pc, pl) -> (
                    match Column.data pc with
                    | Column.Ints ps -> A.unsafe_set dst 0 (A.unsafe_get ps pl)
                    | Column.Ints32 ps ->
                        A.unsafe_set dst 0 (Int64.of_int32 (A.unsafe_get ps pl))
                    )
                | None -> A.unsafe_set dst 0 0L);
                K.window_lag_i64 ~starts ~src ~len:n ~dst;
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
                            (if A.unsafe_get starts i <> 0 then 0L
                             else Int64.of_int32 (A.unsafe_get src (i - 1)))
                        done;
                        Column.Any (Column.of_ints ?validity:(validity ()) dst)
                    | Column.Ints32 ps ->
                        let dst = B.create B.int32 n in
                        A.unsafe_set dst 0 (A.unsafe_get ps pl);
                        K.window_lag_i32 ~starts ~src ~len:n ~dst;
                        Column.Any
                          (Column.of_ints32 ?validity:(validity ()) dst))
                | None ->
                    let dst = B.create B.int32 n in
                    A.unsafe_set dst 0 0l;
                    K.window_lag_i32 ~starts ~src ~len:n ~dst;
                    Column.Any (Column.of_ints32 ?validity:(validity ()) dst))
            | Column.Floats src ->
                let dst = B.create B.float64 n in
                (match prev_col_opt with
                | Some (pc, pl) ->
                    let (Column.Floats ps) = Column.data pc in
                    A.unsafe_set dst 0 (A.unsafe_get ps pl)
                | None -> A.unsafe_set dst 0 0.);
                K.window_lag_f64 ~starts ~src ~len:n ~dst;
                Column.Any (Column.of_floats ?validity:(validity ()) dst)
            | Column.Bools src ->
                let dst = B.create B.uint8 n in
                (match prev_col_opt with
                | Some (pc, pl) ->
                    let (Column.Bools ps) = Column.data pc in
                    A.unsafe_set dst 0
                      (if A.unsafe_get ps pl <> 0 then 1 else 0)
                | None -> A.unsafe_set dst 0 0);
                for i = 1 to n - 1 do
                  A.unsafe_set dst i
                    (if A.unsafe_get starts i <> 0 then 0
                     else if A.unsafe_get src (i - 1) <> 0 then 1
                     else 0)
                done;
                Column.Any (Column.of_bools ?validity:(validity ()) dst)
            | Column.Strings _ | Column.Lists _ ->
                let out = Builder.create ~capacity:n ?dict:(Column.dict a) ty in
                for i = 0 to n - 1 do
                  if A.unsafe_get starts i <> 0 then Builder.add_null out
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
              lead_validity ~n ~starts ~last_ends ~a_val:(Column.validity a)
                ~next_val
            in
            match Column.data a with
            | Column.Ints src ->
                let dst = B.create B.int64 n in
                K.window_lead_i64 ~starts ~src ~len:n ~dst;
                (match next_col_opt with
                | Some nc -> (
                    match Column.data nc with
                    | Column.Ints ns ->
                        A.unsafe_set dst (n - 1) (A.unsafe_get ns 0)
                    | Column.Ints32 ns ->
                        A.unsafe_set dst (n - 1)
                          (Int64.of_int32 (A.unsafe_get ns 0)))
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
                            (if A.unsafe_get starts (i + 1) <> 0 then 0L
                             else Int64.of_int32 (A.unsafe_get src (i + 1)))
                        done;
                        A.unsafe_set dst (n - 1) (A.unsafe_get ns 0);
                        Column.Any (Column.of_ints ?validity:(validity ()) dst)
                    | Column.Ints32 ns ->
                        let dst = B.create B.int32 n in
                        K.window_lead_i32 ~starts ~src ~len:n ~dst;
                        A.unsafe_set dst (n - 1) (A.unsafe_get ns 0);
                        Column.Any
                          (Column.of_ints32 ?validity:(validity ()) dst))
                | None ->
                    let dst = B.create B.int32 n in
                    K.window_lead_i32 ~starts ~src ~len:n ~dst;
                    A.unsafe_set dst (n - 1) 0l;
                    Column.Any (Column.of_ints32 ?validity:(validity ()) dst))
            | Column.Floats src ->
                let dst = B.create B.float64 n in
                K.window_lead_f64 ~starts ~src ~len:n ~dst;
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
                    (if A.unsafe_get starts (i + 1) <> 0 then 0
                     else if A.unsafe_get src (i + 1) <> 0 then 1
                     else 0)
                done;
                (match next_col_opt with
                | Some nc ->
                    let (Column.Bools ns) = Column.data nc in
                    A.unsafe_set dst (n - 1)
                      (if A.unsafe_get ns 0 <> 0 then 1 else 0)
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
        let starts = B.create B.uint8 n in
        B.unsafe_fill_u8 starts 0 n 0;
        let rs = Keys.run_starts b.columns within n in
        for j = 0 to Array.length rs - 1 do
          A.unsafe_set starts (Array.unsafe_get rs j) 1
        done;
        (match !pending with
        | Some p ->
            let s0 =
              if
                Keys.equal_on p.batch.columns b.columns within
                  (p.batch.length - 1) 0
              then 0
              else 1
            in
            A.unsafe_set starts 0 s0
        | None -> ());
        let e =
          { batch = b; args = Array.map (fun f -> arg f b) funcs; starts }
        in
        Option.iter
          (fun p ->
            emit p ~last_ends:(A.unsafe_get starts 0 <> 0) ~next:(Some e))
          !pending;
        pending := Some e
      end
    in
    let finish () =
      Option.iter (fun p -> emit p ~last_ends:true ~next:None) !pending;
      pending := None;
      sink.finish ()
    in
    { Sink.push; finish }
  end
