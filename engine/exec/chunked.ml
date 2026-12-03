module Pool = Engine_pool.Pool

let length (b : Batch.t) = b.length

let slice (b : Batch.t) pos len =
  {
    Batch.length = len;
    columns = Array.map (fun (Column.Any c) -> Column.Any (Column.sub c ~pos ~len)) b.columns;
    selection = None;
  }

(* The pending batches cut before the start of the last run: [Some (chunk, tail)], or
   [None] when they are all one run. *)
let cut keys (pending : Batch.t array) =
  let rec go i =
    if i < 0 then None
    else
      let b = pending.(i) in
      let starts = Keys.run_starts b.columns keys b.length in
      let s = starts.(Array.length starts - 1) in
      let before = Array.to_list (Array.sub pending 0 i)
      and after = Array.to_list (Array.sub pending (i + 1) (Array.length pending - i - 1)) in
      if s > 0 then Some (before @ [ slice b 0 s ], (slice b s (b.length - s) :: after))
      else if i = 0 then None
      else
        let p = pending.(i - 1) in
        if Keys.equal_on p.columns b.columns keys (p.length - 1) 0 then go (i - 1)
        else Some (before, b :: after)
  in
  go (Array.length pending - 1)

let same_dicts columns (first : Batch.t) (b : Batch.t) =
  let ok = ref true in
  List.iter (fun j ->
    if !ok then
      let (Column.Any a) = first.columns.(j) in
      let (Column.Any c) = b.columns.(j) in
      (* Strings of [c] are added to the dictionary of [a] by the operator's builders:
         harmful only to a stored dictionary (a private one is recoded by value when
         written). *)
      match (Column.dict a, Column.dict c) with
      | Some x, Some y when x != y && Dict.persistent x -> ok := false
      | Some x, None when Dict.persistent x -> ok := false
      | _ -> ())
    columns;
  !ok

let bytes batches = List.fold_left (fun n (b : Batch.t) -> n + Store.columns_bytes b.columns) 0 batches

let sink ~scratch ~keys ~columns ~make (sink : Sink.t) =
  if keys = [] then invalid_arg "Chunked.sink: no key";
  let chunk_rows = Settings.chunk_rows () in
  let first = ref None in
  let pending = ref [] and pending_rows = ref 0 in
  let in_flight = Queue.create () in
  (* Once dictionaries differ: one instance on the calling domain. *)
  let sequential = ref None in
  let downstream = { sink with finish = ignore } in
  let drain_one () =
    let p, n, cell = Queue.pop in_flight in
    let outputs =
      Fun.protect
        ~finally:(fun () ->
          cell := None;
          Scratch.release scratch n)
        (fun () -> Pool.await p)
    in
    List.iter sink.push outputs
  in
  let drain_all () =
    while not (Queue.is_empty in_flight) do
      drain_one ()
    done
  in
  let submit chunk =
    if chunk <> [] then begin
      let n = bytes chunk in
      Scratch.force scratch n;
      let task =
        Pool.async (fun () ->
            let out = ref [] in
            let op = make ~prime:None { Sink.push = (fun b -> out := b :: !out); finish = ignore } in
            List.iter op.Sink.push chunk;
            op.finish ();
            List.rev !out)
      in
      (* If the query fails, the task is waited for before its memory is released (the
         cell is emptied once the outputs are taken, so that they are not kept). *)
      let cell = ref (Some task) in
      Scratch.on_cleanup scratch (fun () ->
          Option.iter (fun t -> ignore (Pool.await t : Batch.t list)) !cell);
      Queue.push (task, n, cell) in_flight;
      while Queue.length in_flight > Pool.domains () do
        drain_one ()
      done
    end
  in
  let go_sequential batches =
    drain_all ();
    let op = make ~prime:!first downstream in
    sequential := Some op;
    List.iter op.push batches
  in
  let push (b : Batch.t) =
    let b = Keys.compact b in
    if length b > 0 then
      match !sequential with
      | Some op -> op.push b
      | None ->
          if !first = None then first := Some b;
          pending := b :: !pending;
          pending_rows := !pending_rows + length b;
          if not (same_dicts columns (Option.get !first) b) then begin
            let batches = List.rev !pending in
            pending := [];
            go_sequential batches
          end
          else if !pending_rows >= chunk_rows then
            match cut keys (Array.of_list (List.rev !pending)) with
            | None -> ()
            | Some (chunk, tail) ->
                pending := List.rev tail;
                pending_rows := List.fold_left (fun n b -> n + length b) 0 tail;
                submit chunk
  in
  let finish () =
    (match !sequential with
    | Some op -> op.finish ()
    | None ->
        submit (List.rev !pending);
        pending := [];
        drain_all ());
    sink.finish ()
  in
  { Sink.push; finish }
