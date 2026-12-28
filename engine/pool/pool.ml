(* Fixed pool of worker domains with sharded work queues (eliminating global
   queue-mutex contention on 32-64+ cores), sharded promise completion condvars,
   lock-free atomic [iter], and batch worker wakeup. *)

(* Separate hot cross-domain atomics onto distinct 64-byte cache lines to avoid
   false sharing on 32-64+ core servers. *)
let padded_atomic v =
  ignore (Sys.opaque_identity (Bytes.create 64) : bytes);
  let a = Atomic.make v in
  ignore (Sys.opaque_identity (Bytes.create 64) : bytes);
  a

let done_shards = 16
let queue_shards = 8
let queue_mask = queue_shards - 1
let next_promise_id = padded_atomic 0
let next_submit_shard = padded_atomic 0

type done_shard = { d_lock : Mutex.t; d_cond : Condition.t }

type work_shard = {
  q_lock : Mutex.t;
  urgent : (unit -> unit) Queue.t;
  queue : (unit -> unit) Queue.t;
  q_urgent : int Atomic.t;
  q_normal : int Atomic.t;
}

type state = {
  idle_lock : Mutex.t;
  work : Condition.t;
  shards : work_shard array;
  done_ : done_shard array;
  pending_tasks : int Atomic.t;
  idle_workers : int Atomic.t;
  stop : bool Atomic.t;
  mutable workers : unit Domain.t list;
}

let state =
  {
    idle_lock = Mutex.create ();
    work = Condition.create ();
    shards =
      Array.init queue_shards (fun _ ->
          {
            q_lock = Mutex.create ();
            urgent = Queue.create ();
            queue = Queue.create ();
            q_urgent = padded_atomic 0;
            q_normal = padded_atomic 0;
          });
    done_ =
      Array.init done_shards (fun _ ->
          { d_lock = Mutex.create (); d_cond = Condition.create () });
    pending_tasks = padded_atomic 0;
    idle_workers = padded_atomic 0;
    stop = padded_atomic false;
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

let try_pop_urgent_shard (sh : work_shard) =
  if Atomic.get sh.q_urgent = 0 then None
  else begin
    Mutex.lock sh.q_lock;
    let res =
      if Queue.is_empty sh.urgent then None
      else begin
        let task = Queue.pop sh.urgent in
        Atomic.decr state.pending_tasks;
        Atomic.decr sh.q_urgent;
        Some task
      end
    in
    Mutex.unlock sh.q_lock;
    res
  end

let try_pop_normal_shard (sh : work_shard) =
  if Atomic.get sh.q_normal = 0 then None
  else begin
    Mutex.lock sh.q_lock;
    let res =
      if Queue.is_empty sh.queue then None
      else begin
        let task = Queue.pop sh.queue in
        Atomic.decr state.pending_tasks;
        Atomic.decr sh.q_normal;
        Some task
      end
    in
    Mutex.unlock sh.q_lock;
    res
  end

let try_pop ~start =
  if Atomic.get state.pending_tasks = 0 then None
  else begin
    let rec scan_urgent i =
      if i = queue_shards then None
      else
        let sh = Array.unsafe_get state.shards ((start + i) land queue_mask) in
        match try_pop_urgent_shard sh with
        | Some _ as r -> r
        | None -> scan_urgent (i + 1)
    in
    match scan_urgent 0 with
    | Some _ as r -> r
    | None ->
        let rec scan_normal i =
          if i = queue_shards then None
          else
            let sh =
              Array.unsafe_get state.shards ((start + i) land queue_mask)
            in
            match try_pop_normal_shard sh with
            | Some _ as r -> r
            | None -> scan_normal (i + 1)
        in
        scan_normal 0
  end

let rec worker home =
  match try_pop ~start:home with
  | Some task ->
      run_task task;
      worker home
  | None ->
      Mutex.lock state.idle_lock;
      Atomic.incr state.idle_workers;
      if Atomic.get state.pending_tasks = 0 && not (Atomic.get state.stop) then
        Condition.wait state.work state.idle_lock;
      Atomic.decr state.idle_workers;
      let stopping =
        Atomic.get state.stop && Atomic.get state.pending_tasks = 0
      in
      Mutex.unlock state.idle_lock;
      if not stopping then worker home

let stop_workers () =
  if not (Domain.DLS.get in_task) then begin
    let ws =
      Mutex.protect state.idle_lock (fun () ->
          match state.workers with
          | [] -> []
          | ws ->
              Atomic.set state.stop true;
              Condition.broadcast state.work;
              ws)
    in
    match ws with
    | [] -> ()
    | ws ->
        List.iter Domain.join ws;
        Mutex.protect state.idle_lock (fun () ->
            Atomic.set state.stop false;
            state.workers <- [])
  end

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
    Mutex.protect state.idle_lock (fun () ->
        if List.length state.workers <> n then
          state.workers <-
            List.init n (fun i ->
                Domain.spawn (fun () -> worker (i land queue_mask))))

let wake_workers count =
  if Atomic.get state.idle_workers > 0 then
    Mutex.protect state.idle_lock (fun () ->
        let idle = Atomic.get state.idle_workers in
        if idle > 0 then
          if count >= idle then Condition.broadcast state.work
          else
            for _ = 1 to count do
              Condition.signal state.work
            done)

let submit_one task =
  let s = Atomic.fetch_and_add next_submit_shard 1 land queue_mask in
  let sh = Array.unsafe_get state.shards s in
  Mutex.lock sh.q_lock;
  Queue.push task sh.queue;
  Atomic.incr sh.q_normal;
  Atomic.incr state.pending_tasks;
  Mutex.unlock sh.q_lock;
  wake_workers 1

let submit_urgent task =
  let s = Atomic.fetch_and_add next_submit_shard 1 land queue_mask in
  let sh = Array.unsafe_get state.shards s in
  Mutex.lock sh.q_lock;
  Queue.push task sh.urgent;
  Atomic.incr sh.q_urgent;
  Atomic.incr state.pending_tasks;
  Mutex.unlock sh.q_lock;
  wake_workers 1

let submit_batch nw task =
  let base = Atomic.fetch_and_add next_submit_shard nw in
  if nw <= queue_shards then begin
    for i = 0 to nw - 1 do
      let sh = Array.unsafe_get state.shards ((base + i) land queue_mask) in
      Mutex.lock sh.q_lock;
      Queue.push task sh.queue;
      Atomic.incr sh.q_normal;
      Atomic.incr state.pending_tasks;
      Mutex.unlock sh.q_lock
    done
  end
  else begin
    let per = nw / queue_shards and rem = nw mod queue_shards in
    for s = 0 to queue_shards - 1 do
      let cnt = per + if s < rem then 1 else 0 in
      let sh = Array.unsafe_get state.shards ((base + s) land queue_mask) in
      Mutex.lock sh.q_lock;
      for _ = 1 to cnt do
        Queue.push task sh.queue
      done;
      ignore (Atomic.fetch_and_add sh.q_normal cnt : int);
      ignore (Atomic.fetch_and_add state.pending_tasks cnt : int);
      Mutex.unlock sh.q_lock
    done
  end;
  wake_workers nw

let submit_many tasks =
  let k = List.length tasks in
  if k > 0 then begin
    let base = Atomic.fetch_and_add next_submit_shard k in
    if k <= 2 then
      List.iteri
        (fun i t ->
          let sh = Array.unsafe_get state.shards ((base + i) land queue_mask) in
          Mutex.lock sh.q_lock;
          Queue.push t sh.queue;
          Atomic.incr sh.q_normal;
          Atomic.incr state.pending_tasks;
          Mutex.unlock sh.q_lock)
        tasks
    else begin
      let buckets = Array.make queue_shards [] in
      let counts = Array.make queue_shards 0 in
      let i = ref 0 in
      List.iter
        (fun t ->
          let s = (base + !i) land queue_mask in
          buckets.(s) <- t :: buckets.(s);
          counts.(s) <- counts.(s) + 1;
          incr i)
        tasks;
      for s = 0 to queue_shards - 1 do
        let cnt = counts.(s) in
        if cnt > 0 then begin
          let sh = Array.unsafe_get state.shards s in
          Mutex.lock sh.q_lock;
          List.iter (fun t -> Queue.push t sh.queue) (List.rev buckets.(s));
          ignore (Atomic.fetch_and_add sh.q_normal cnt : int);
          ignore (Atomic.fetch_and_add state.pending_tasks cnt : int);
          Mutex.unlock sh.q_lock
        end
      done
    end;
    wake_workers k
  end

(* ---- Promises ---- *)

type 'a result =
  | Pending
  | Value of 'a
  | Raised of exn * Printexc.raw_backtrace

type 'a promise = {
  result : 'a result Atomic.t;
  waiters : int Atomic.t;
  shard : int;
}

let make_promise () =
  {
    result = Atomic.make Pending;
    waiters = Atomic.make 0;
    shard = Atomic.fetch_and_add next_promise_id 1 land (done_shards - 1);
  }

let make_task p f () =
  let r =
    match f () with
    | v -> Value v
    | exception e -> Raised (e, Printexc.get_raw_backtrace ())
  in
  Atomic.set p.result r;
  if Atomic.get p.waiters > 0 then
    let sh = Array.unsafe_get state.done_ p.shard in
    Mutex.protect sh.d_lock (fun () ->
        if Atomic.get p.waiters > 0 then Condition.broadcast sh.d_cond)

let submit p f = submit_one (make_task p f)

let async f =
  if parallel () then begin
    let p = make_promise () in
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
    { result = Atomic.make r; waiters = Atomic.make 0; shard = 0 }

let async_urgent f =
  if parallel () then begin
    let p = make_promise () in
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
    { result = Atomic.make r; waiters = Atomic.make 0; shard = 0 }

(* Waits for [p], running queued tasks meanwhile (urgent queue first) and sleeping
   on [p]'s sharded completion condvar (never acquiring global [state.lock] while
   parked, avoiding 64-core completion herds). *)
let wait p =
  let sh = Array.unsafe_get state.done_ p.shard in
  let start = p.shard land queue_mask in
  let rec loop () =
    match Atomic.get p.result with
    | Pending -> (
        match try_pop ~start with
        | Some task ->
            run_task task;
            loop ()
        | None ->
            Mutex.lock sh.d_lock;
            Atomic.incr p.waiters;
            (match Atomic.get p.result with
            | Pending when Atomic.get state.pending_tasks = 0 ->
                Condition.wait sh.d_cond sh.d_lock
            | _ -> ());
            Atomic.decr p.waiters;
            Mutex.unlock sh.d_lock;
            loop ())
    | _ -> ()
  in
  loop ()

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
        let p = make_promise () in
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
      let cur = Atomic.get next in
      if cur < n then begin
        let step =
          if nw >= 15 && n - cur >= 8 * (nw + 1) then
            min 8 ((n - cur) / (8 * (nw + 1)))
          else 1
        in
        let i0 = Atomic.fetch_and_add next step in
        if i0 < n then begin
          let stop = min n (i0 + step) in
          for i = i0 to stop - 1 do
            let skip =
              match Atomic.get err with
              | Some (j, _, _) -> i > j
              | None -> false
            in
            if not skip then
              try f i
              with e ->
                let bt = Printexc.get_raw_backtrace () in
                let rec record () =
                  match Atomic.get err with
                  | Some (j, _, _) when j <= i -> ()
                  | cur ->
                      if not (Atomic.compare_and_set err cur (Some (i, e, bt)))
                      then record ()
                in
                record ()
          done;
          run_loop ()
        end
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
      match try_pop ~start:0 with
      | Some task -> run_task task
      | None ->
          Mutex.lock done_lock;
          while
            Atomic.get remaining > 0 && Atomic.get state.pending_tasks = 0
          do
            Condition.wait done_cond done_lock
          done;
          Mutex.unlock done_lock
    done;
    match Atomic.get err with
    | None -> ()
    | Some (_, e, bt) -> Printexc.raise_with_backtrace e bt
  end
