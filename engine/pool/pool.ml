(* Tasks are closures in one queue, protected by a mutex; [work] signals new tasks,
   [done_] completed ones. *)

type state = {
  lock : Mutex.t;
  work : Condition.t;
  done_ : Condition.t;
  queue : (unit -> unit) Queue.t;
  mutable stop : bool;
  mutable workers : unit Domain.t list;
}

let state =
  {
    lock = Mutex.create ();
    work = Condition.create ();
    done_ = Condition.create ();
    queue = Queue.create ();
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

let rec worker () =
  Mutex.lock state.lock;
  while Queue.is_empty state.queue && not state.stop do
    Condition.wait state.work state.lock
  done;
  if state.stop then Mutex.unlock state.lock
  else begin
    let task = Queue.pop state.queue in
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

(* ---- Promises ---- *)

type 'a result = Pending | Value of 'a | Raised of exn * Printexc.raw_backtrace
type 'a promise = { mutable result : 'a result }

let submit p f =
  let task () =
    let r = match f () with v -> Value v | exception e -> Raised (e, Printexc.get_raw_backtrace ()) in
    Mutex.protect state.lock (fun () ->
        p.result <- r;
        Condition.broadcast state.done_)
  in
  Mutex.protect state.lock (fun () ->
      Queue.push task state.queue;
      Condition.signal state.work)

let async f =
  let p = { result = Pending } in
  if parallel () then begin
    ensure_workers ();
    submit p f
  end
  else p.result <- (match f () with v -> Value v | exception e -> Raised (e, Printexc.get_raw_backtrace ()));
  p

(* Waits for [p], running queued tasks meanwhile. *)
let wait p =
  Mutex.lock state.lock;
  let rec loop () =
    match p.result with
    | Pending ->
        if not (Queue.is_empty state.queue) then begin
          let task = Queue.pop state.queue in
          Mutex.unlock state.lock;
          run_task task;
          Mutex.lock state.lock;
          loop ()
        end
        else begin
          Condition.wait state.done_ state.lock;
          loop ()
        end
    | _ -> ()
  in
  loop ();
  Mutex.unlock state.lock

let await p =
  (match p.result with Pending -> wait p | _ -> ());
  match p.result with
  | Value v -> v
  | Raised (e, bt) -> Printexc.raise_with_backtrace e bt
  | Pending -> assert false

(* ---- Ordered maps ---- *)

let map_ordered ~n ?window ?window_fn f consume =
  if not (parallel ()) then
    for i = 0 to n - 1 do
      consume i (f i)
    done
  else begin
    let cur_window () =
      match window_fn with
      | Some wf -> max 1 (wf ())
      | None -> max 1 (Option.value window ~default:(2 * domains ()))
    in
    let promises = Array.make n None in
    let started = ref 0 in
    let start_until k =
      while !started < min n k do
        let i = !started in
        promises.(i) <- Some (async (fun () -> f i));
        incr started
      done
    in
    start_until (cur_window ());
    let finish_all () =
      for i = 0 to !started - 1 do
        match promises.(i) with Some p -> (match p.result with Pending -> wait p | _ -> ()) | None -> ()
      done
    in
    (try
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
       Printexc.raise_with_backtrace e bt)
  end

let iter ~n f = map_ordered ~n ~window:n f (fun _ () -> ())
