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
  | Rexpr.Index | Rexpr.Is_first | Rexpr.Is_last -> None

let bools_of f n =
  let out = B.create B.uint8 n in
  for i = 0 to n - 1 do
    A.unsafe_set out i (if f i then 1 else 0)
  done;
  Column.Any (Column.of_bools out)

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
    let ends i = if i < n - 1 then p.starts.(i + 1) else last_ends in
    let column k (Rexpr.Any_win w) =
      let ty = Rexpr.win_ty w in
      match w with
      | Rexpr.Index ->
          let out = B.create B.int64 n in
          for i = 0 to n - 1 do
            counters.(k) <- (if p.starts.(i) then 0 else counters.(k) + 1);
            A.unsafe_set out i (Int64.of_int counters.(k))
          done;
          Column.Any (Column.of_ints out)
      | Rexpr.Is_first -> bools_of (fun i -> p.starts.(i)) n
      | Rexpr.Is_last -> bools_of ends n
      | Rexpr.Running_sum { exclusive; _ } ->
          let x = Column.cast Type.Int (Option.get p.args.(k)) in
          let out = B.create B.int64 n in
          for i = 0 to n - 1 do
            if p.starts.(i) then counters.(k) <- 0;
            let before = counters.(k) in
            let v = if Column.is_null x i then 0 else Column.get x i in
            counters.(k) <- before + v;
            A.unsafe_set out i (Int64.of_int (if exclusive then before else counters.(k)))
          done;
          Column.Any (Column.of_ints out)
      | Rexpr.Running_count { exclusive; _ } ->
          let c = Column.cast Type.Bool (Option.get p.args.(k)) in
          let out = B.create B.int64 n in
          for i = 0 to n - 1 do
            if p.starts.(i) then counters.(k) <- 0;
            let before = counters.(k) in
            if (not (Column.is_null c i)) && Column.get c i then counters.(k) <- before + 1;
            A.unsafe_set out i (Int64.of_int (if exclusive then before else counters.(k)))
          done;
          Column.Any (Column.of_ints out)
      | Rexpr.Lag _ | Rexpr.Lead _ ->
          let (Column.Any a) = Option.get p.args.(k) in
          let a = Column.cast ty (Column.Any a) in
          let out = Builder.create ~capacity:n ?dict:(Column.dict a) ty in
          let from (c : Column.any option) i =
            Builder.add_from out (Column.cast ty (Option.get c)) i
          in
          (match w with
          | Rexpr.Lag _ ->
              for i = 0 to n - 1 do
                if p.starts.(i) then Builder.add_null out
                else if i > 0 then Builder.add_from out a (i - 1)
                else
                  let q = Option.get !previous in
                  from q.args.(k) (q.batch.length - 1)
              done
          | _ ->
              for i = 0 to n - 1 do
                if ends i then Builder.add_null out
                else if i < n - 1 then Builder.add_from out a (i + 1)
                else from (Option.get next).args.(k) 0
              done);
          Column.Any (Builder.finish out)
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
