module Pool = Engine_pool.Pool

let length (b : Batch.t) = b.length

let slice (b : Batch.t) pos len =
  {
    Batch.length = len;
    columns =
      Array.map
        (fun (Column.Any c) -> Column.Any (Column.sub c ~pos ~len))
        b.columns;
    selection = None;
  }

(* The pending batches cut before the start of the last run: [Some (chunk, tail)], or
   [None] when they are all one run. [one_run]: the first batches of [pending] known to
   be one run (no run starts inside or between them): the search stops there. Without
   it, a group of many batches (a render tier grouped by class: millions of rows) was
   searched back to its first batch on every push, building lists of the batches at
   each step: cubic in the group's batches. *)
let cut ?(one_run = 0) keys (pending : Batch.t array) =
  let n = Array.length pending in
  let batches a len = Array.to_list (Array.sub pending a len) in
  let rec go i =
    if i < 0 then None
    else
      let b = pending.(i) in
      let s = Keys.last_run_start b.columns keys b.length in
      if s > 0 then
        Some
          ( batches 0 i @ [ slice b 0 s ],
            slice b s (b.length - s) :: batches (i + 1) (n - i - 1) )
      else if i = 0 then None
      else
        let p = pending.(i - 1) in
        if Keys.equal_on p.columns b.columns keys (p.length - 1) 0 then
          if i - 1 < one_run then None else go (i - 1)
        else Some (batches 0 i, batches i (n - i))
  in
  go (n - 1)

let same_dicts columns (first : Batch.t) (b : Batch.t) =
  let ok = ref true in
  List.iter
    (fun j ->
      if !ok then
        let (Column.Any a) = first.columns.(j) in
        let (Column.Any c) = b.columns.(j) in
        (* Strings of [c] are added to the dictionary of [a] by the operator's builders:
         harmful only to a stored dictionary (a private one is recoded by value when
         written). *)
        match (Column.dict a, Column.dict c) with
        | Some x, Some y when x != y && (Dict.persistent x || Dict.persistent y)
          ->
            ok := false
        | Some x, None when Dict.persistent x -> ok := false
        | None, Some y when Dict.persistent y -> ok := false
        | _ -> ())
    columns;
  !ok

let bytes batches =
  List.fold_left
    (fun n (b : Batch.t) -> n + Store.columns_bytes b.columns)
    0 batches

let sink_with_release ~scratch ~keys ~columns ~make (sink : Sink.t) =
  if List.is_empty keys then invalid_arg "Chunked.sink: no key";
  let chunk_rows = Settings.chunk_rows () in
  let first = ref None in
  let pending = ref [] and pending_rows = ref 0 and pending_bytes = ref 0 in
  let pending_cap =
    match Settings.memory () with
    | Some m -> max (4 lsl 20) (min (m / 8) (64 lsl 20))
    | None -> 64 lsl 20
  in
  (* The first batches of [pending] known to be one run (see [cut]). *)
  let one_run = ref 0 in
  let in_flight = Queue.create () in
  let in_flight_bytes = ref 0 in
  (* Once dictionaries differ: one instance on the calling domain. *)
  let sequential = ref None in
  (* Single cleanup callback for the operator (avoids leaking one closure per chunk). *)
  Scratch.on_cleanup scratch (fun () ->
      while not (Queue.is_empty in_flight) do
        let p, n = Queue.pop in_flight in
        in_flight_bytes := !in_flight_bytes - n;
        let ob = try snd (Pool.await p : Batch.t list * int) with _ -> 0 in
        Scratch.release scratch (n + ob)
      done;
      match !sequential with
      | Some (_, rel) ->
          sequential := None;
          rel ()
      | None -> ());
  let downstream = { sink with finish = ignore } in
  let drain_one () =
    let p, n = Queue.pop in_flight in
    in_flight_bytes := !in_flight_bytes - n;
    let outputs =
      match Pool.await p with
      | outputs, ob ->
          Scratch.release scratch (n + ob);
          outputs
      | exception e ->
          Scratch.release scratch n;
          raise e
    in
    List.iter sink.push outputs
  in
  let drain_all () =
    while not (Queue.is_empty in_flight) do
      drain_one ()
    done
  in
  let submit chunk =
    if not (List.is_empty chunk) then begin
      let n = bytes chunk in
      Scratch.force ~site:"parallel group input" scratch n;
      let task =
        Pool.async_urgent (fun () ->
            let out = ref [] in
            let op, rel =
              make ~prime:None
                {
                  Sink.push = (fun b -> out := Keys.compact b :: !out);
                  finish = ignore;
                }
            in
            Fun.protect ~finally:rel (fun () ->
                List.iter op.Sink.push chunk;
                op.finish ());
            let res = List.rev !out in
            let ob = bytes res in
            if ob > 0 then
              Scratch.force ~site:"parallel group output" scratch ob;
            (res, ob))
      in
      Queue.push (task, n) in_flight;
      in_flight_bytes := !in_flight_bytes + n;
      let d = Pool.domains () in
      let max_in_flight =
        match Settings.memory () with
        | Some m when Budget.available () < m / 2 -> max 2 d
        | _ -> max 2 (2 * d)
      in
      let mem_floor =
        match Settings.memory () with
        | Some m -> max (1 lsl 20) (min (m / 12) (d * (2 lsl 20)))
        | None -> max_int
      in
      let mem_cap = max mem_floor (Budget.available () / 3) in
      while
        Queue.length in_flight > max_in_flight
        || (Queue.length in_flight > 1 && !in_flight_bytes > mem_cap)
      do
        drain_one ()
      done
    end
  in
  let go_sequential batches =
    drain_all ();
    let op, rel = make ~prime:!first downstream in
    sequential := Some (op, rel);
    List.iter op.push batches
  in
  let push (b : Batch.t) =
    let b = Keys.compact b in
    if length b > 0 then
      match !sequential with
      | Some (op, _) -> op.push b
      | None -> (
          if Option.is_none !first then first := Some b;
          pending := b :: !pending;
          pending_rows := !pending_rows + length b;
          pending_bytes := !pending_bytes + Store.columns_bytes b.columns;
          if not (same_dicts columns (Option.get !first) b) then begin
            let batches = List.rev !pending in
            pending := [];
            pending_rows := 0;
            pending_bytes := 0;
            go_sequential batches
          end
          else if !pending_rows >= chunk_rows || !pending_bytes >= pending_cap
          then
            let batches = Array.of_list (List.rev !pending) in
            match cut ~one_run:!one_run keys batches with
            | None ->
                if !pending_bytes >= pending_cap then begin
                  let batches = List.rev !pending in
                  pending := [];
                  pending_rows := 0;
                  pending_bytes := 0;
                  go_sequential batches
                end
                else one_run := Array.length batches
            | Some (chunk, tail) ->
                (* The tail starts the last run and is all of it. *)
                pending := List.rev tail;
                pending_rows := List.fold_left (fun n b -> n + length b) 0 tail;
                pending_bytes := bytes tail;
                one_run := List.length tail;
                submit chunk)
  in
  let finish () =
    (match !sequential with
    | Some (op, rel) ->
        sequential := None;
        Fun.protect ~finally:rel (fun () -> op.finish ())
    | None ->
        submit (List.rev !pending);
        pending := [];
        drain_all ());
    sink.finish ()
  in
  { Sink.push; finish }

let sink ~scratch ~keys ~columns ~make sink =
  sink_with_release ~scratch ~keys ~columns
    ~make:(fun ~prime s -> (make ~prime s, ignore))
    sink
