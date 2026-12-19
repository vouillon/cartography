(* Fixed pool of worker domains with lock-free atomic [iter], atomic promise
   completion (avoiding completion mutex/broadcast contention when no caller is
   parked), and batch worker wakeup. *)

type state = {
  lock : Mutex.t;
  work : Condition.t;
  done_ : Condition.t;
  urgent : (unit -> unit) Queue.t;
  queue : (unit -> unit) Queue.t;
  mutable idle_workers : int;  (** Guarded by [lock]. *)
  mutable stop : bool;
  mutable workers : unit Domain.t list;
}

let state =
  {
    lock = Mutex.create ();
    work = Condition.create ();
    done_ = Condition.create ();
    urgent = Queue.create ();
    queue = Queue.create ();
    idle_workers = 0;
    stop = false;
    workers = [];
  }

let wanted = Atomic.make 1
let in_task = Domain.DLS.new_key (fun () -> false)
let domains () = Atomic.get wanted
let parallel () = Atomic.get wanted > 1 && not (Domain.DLS.get in_task)

let run_task task =
  let was = Domain.DLS.get in_task in
  Domain.DLS.set in_task true;
  Fun.protect ~finally:(fun () -> Domain.DLS.set in_task was) task

let pop_locked () =
  if not (Queue.is_empty state.urgent) then Some (Queue.pop state.urgent)
  else if not (Queue.is_empty state.queue) then Some (Queue.pop state.queue)
  else None

let rec worker () =
  Mutex.lock state.lock;
  while
    Queue.is_empty state.urgent && Queue.is_empty state.queue && not state.stop
  do
    state.idle_workers <- state.idle_workers + 1;
    Condition.wait state.work state.lock;
    state.idle_workers <- state.idle_workers - 1
  done;
  if state.stop then Mutex.unlock state.lock
  else begin
    let task =
      if not (Queue.is_empty state.urgent) then Queue.pop state.urgent
      else Queue.pop state.queue
    in
    Mutex.unlock state.lock;
    run_task task;
    worker ()
  end

let stop_workers () =
  Mutex.protect state.lock (fun () ->
      state.stop <- true;
      Condition.broadcast state.work);
  List.iter Domain.join state.workers;
  Mutex.protect state.lock (fun () ->
      state.stop <- false;
      state.workers <- [])

let () = at_exit stop_workers

let set_domains n =
  if n < 1 then invalid_arg "Pool.set_domains";
  if n <> Atomic.get wanted then begin
    stop_workers ();
    Atomic.set wanted n
  end

let ensure_workers () =
  let n = Atomic.get wanted - 1 in
  if List.length state.workers <> n then
    Mutex.protect state.lock (fun () ->
        if List.length state.workers <> n then
          state.workers <- List.init n (fun _ -> Domain.spawn worker))

let wake_locked count =
  let idle = state.idle_workers in
  if idle > 0 then
    if count >= idle then Condition.broadcast state.work
    else
      for _ = 1 to count do
        Condition.signal state.work
      done

let submit_one task =
  Mutex.lock state.lock;
  Queue.push task state.queue;
  wake_locked 1;
  Mutex.unlock state.lock

let submit_urgent task =
  Mutex.lock state.lock;
  Queue.push task state.urgent;
  wake_locked 1;
  Mutex.unlock state.lock

let submit_batch nw task =
  Mutex.lock state.lock;
  for _ = 1 to nw do
    Queue.push task state.queue
  done;
  wake_locked nw;
  Mutex.unlock state.lock

let submit_many tasks =
  let k = List.length tasks in
  if k > 0 then begin
    Mutex.lock state.lock;
    List.iter (fun t -> Queue.push t state.queue) tasks;
    wake_locked k;
    Mutex.unlock state.lock
  end

(* ---- Promises ---- *)

type 'a result =
  | Pending
  | Value of 'a
  | Raised of exn * Printexc.raw_backtrace

type 'a promise = { result : 'a result Atomic.t; waiters : int Atomic.t }

let make_task p f () =
  let r =
    match f () with
    | v -> Value v
    | exception e -> Raised (e, Printexc.get_raw_backtrace ())
  in
  Atomic.set p.result r;
  if Atomic.get p.waiters > 0 then
    Mutex.protect state.lock (fun () ->
        if Atomic.get p.waiters > 0 then Condition.broadcast state.done_)

let submit p f = submit_one (make_task p f)

let async f =
  if parallel () then begin
    let p = { result = Atomic.make Pending; waiters = Atomic.make 0 } in
    ensure_workers ();
    submit p f;
    p
  end
  else
    let r =
      match f () with
      | v -> Value v
      | exception e -> Raised (e, Printexc.get_raw_backtrace ())
    in
    { result = Atomic.make r; waiters = Atomic.make 0 }

let async_urgent f =
  if parallel () then begin
    let p = { result = Atomic.make Pending; waiters = Atomic.make 0 } in
    ensure_workers ();
    submit_urgent (make_task p f);
    p
  end
  else
    let r =
      match f () with
      | v -> Value v
      | exception e -> Raised (e, Printexc.get_raw_backtrace ())
    in
    { result = Atomic.make r; waiters = Atomic.make 0 }

(* Waits for [p], running queued tasks meanwhile (urgent queue first). *)
let wait p =
  Mutex.lock state.lock;
  let rec loop () =
    match Atomic.get p.result with
    | Pending -> (
        match pop_locked () with
        | Some task ->
            Mutex.unlock state.lock;
            run_task task;
            Mutex.lock state.lock;
            loop ()
        | None ->
            Atomic.incr p.waiters;
            (match Atomic.get p.result with
            | Pending -> Condition.wait state.done_ state.lock
            | _ -> ());
            Atomic.decr p.waiters;
            loop ())
    | _ -> ()
  in
  loop ();
  Mutex.unlock state.lock

let await p =
  let r =
    match Atomic.get p.result with
    | Pending ->
        wait p;
        Atomic.get p.result
    | r -> r
  in
  match r with
  | Value v -> v
  | Raised (e, bt) -> Printexc.raise_with_backtrace e bt
  | Pending -> assert false

(* ---- Ordered maps ---- *)

let map_ordered ~n ?window ?window_fn f consume =
  if n <= 0 then ()
  else if not (parallel ()) then
    for i = 0 to n - 1 do
      consume i (f i)
    done
  else if n = 1 then
    let v = run_task (fun () -> f 0) in
    consume 0 v
  else begin
    let cur_window () =
      match window_fn with
      | Some wf -> max 1 (wf ())
      | None -> max 1 (Option.value window ~default:(2 * domains ()))
    in
    ensure_workers ();
    let promises = Array.make n None in
    let started = ref 0 in
    let start_until k =
      let limit = min n k in
      let batch = ref [] in
      while !started < limit do
        let i = !started in
        let p = { result = Atomic.make Pending; waiters = Atomic.make 0 } in
        promises.(i) <- Some p;
        batch := make_task p (fun () -> f i) :: !batch;
        incr started
      done;
      match !batch with
      | [] -> ()
      | [ t ] -> submit_one t
      | ts -> submit_many (List.rev ts)
    in
    start_until (cur_window ());
    let finish_all () =
      for i = 0 to !started - 1 do
        match promises.(i) with
        | Some p -> (
            match Atomic.get p.result with Pending -> wait p | _ -> ())
        | None -> ()
      done
    in
    try
      for i = 0 to n - 1 do
        let p = Option.get promises.(i) in
        let v = await p in
        promises.(i) <- None;
        consume i v;
        start_until (i + 1 + cur_window ())
      done
    with e ->
      let bt = Printexc.get_raw_backtrace () in
      finish_all ();
      Printexc.raise_with_backtrace e bt
  end

(* ---- Lock-free parallel iteration ---- *)

(* Claims indices via a single atomic counter using at most [min (n - 1) (domains - 1)]
   worker tokens plus the calling domain, eliminating O(n) promise/closure allocations
   and mutex contention on large [n] or high core counts while preserving the exact
   lowest-index exception contract. *)
let iter ~n f =
  if n <= 0 then ()
  else if not (parallel ()) then
    for i = 0 to n - 1 do
      f i
    done
  else if n = 1 then run_task (fun () -> f 0)
  else begin
    ensure_workers ();
    let nw = min (n - 1) (domains () - 1) in
    let next = Atomic.make 0 in
    let err : (int * exn * Printexc.raw_backtrace) option Atomic.t =
      Atomic.make None
    in
    let remaining = Atomic.make nw in
    let done_lock = Mutex.create () in
    let done_cond = Condition.create () in
    let rec run_loop () =
      let i = Atomic.fetch_and_add next 1 in
      if i < n then begin
        let skip =
          match Atomic.get err with Some (j, _, _) -> i > j | None -> false
        in
        if not skip then
          begin try f i
          with e ->
            let bt = Printexc.get_raw_backtrace () in
            let rec record () =
              match Atomic.get err with
              | Some (j, _, _) when j <= i -> ()
              | cur ->
                  if not (Atomic.compare_and_set err cur (Some (i, e, bt))) then
                    record ()
            in
            record ()
          end;
        run_loop ()
      end
    in
    let worker_task () =
      Fun.protect
        ~finally:(fun () ->
          if Atomic.fetch_and_add remaining (-1) = 1 then
            Mutex.protect done_lock (fun () -> Condition.signal done_cond))
        run_loop
    in
    submit_batch nw worker_task;
    run_task run_loop;
    while Atomic.get remaining > 0 do
      Mutex.lock state.lock;
      if not (Queue.is_empty state.queue) then begin
        let task = Queue.pop state.queue in
        Mutex.unlock state.lock;
        run_task task
      end
      else begin
        Mutex.unlock state.lock;
        Mutex.lock done_lock;
        while Atomic.get remaining > 0 do
          Condition.wait done_cond done_lock
        done;
        Mutex.unlock done_lock
      end
    done;
    match Atomic.get err with
    | None -> ()
    | Some (_, e, bt) -> Printexc.raise_with_backtrace e bt
  end
