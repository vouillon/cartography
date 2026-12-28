(** A fixed pool of worker domains (stdlib [Domain], [Mutex], [Condition]),
    shared by every query of the process.

    With [d] domains, [d - 1] workers run tasks; the calling domain runs tasks
    too while it waits for results. Results are always consumed in task order,
    so the output of a parallel computation does not depend on the number of
    domains or on scheduling. Called from inside a task (nested parallelism),
    every function runs sequentially in the calling domain. *)

val set_domains : int -> unit
(** Number of domains (default 1: no worker, everything runs in the calling
    domain). The workers are started on first use and replaced when the number
    changes.
    @raise Invalid_argument if less than 1. *)

val stop_workers : unit -> unit
(** Joins and releases all idle worker domains without changing {!domains}; they
    are respawned on demand on the next parallel call. Safe (no-op) if called
    when no workers are running or from inside a pool task. *)

val domains : unit -> int

val parallel : unit -> bool
(** More than one domain, and not inside a task. *)

val map_ordered :
  n:int ->
  ?window:int ->
  ?window_fn:(unit -> int) ->
  (int -> 'a) ->
  (int -> 'a -> unit) ->
  unit
(** [map_ordered ~n f consume] computes [f 0], ..., [f (n - 1)] as tasks, at
    most [window] (default [2 * domains], or [window_fn ()] when provided,
    re-evaluated before each dispatch) ahead of the consumer, and calls
    [consume i (f i)] in the calling domain, in order of [i]. If tasks raise,
    the exception of the lowest index is re-raised once every started task is
    finished; [consume] is not called on the tasks after it. *)

val iter : n:int -> (int -> unit) -> unit
(** [iter ~n f] runs [f 0], ..., [f (n - 1)] as tasks and returns when all are
    done (re-raising the exception of the lowest index, if any). *)

type 'a promise

val async : (unit -> 'a) -> 'a promise
(** Starts a task (runs it at once without workers). *)

val async_urgent : (unit -> 'a) -> 'a promise
(** Starts a high-priority task dequeued ahead of regular {!async} tasks (e.g.
    flush/encode work that drains in-flight memory). *)

val await : 'a promise -> 'a
(** Waits for the task (running queued tasks meanwhile) and returns its result,
    or re-raises its exception. *)
