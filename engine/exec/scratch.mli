(** Scratch space and memory reservations of one query: a directory created on
    first use under a root (the database's [.tmp/], or the system's temporary
    directory for queries over in-memory tables), removed with everything in it
    when the query ends, normally or not. The bytes written are accounted. *)

type t

val with_scratch : string -> (t -> 'a) -> 'a
(** [with_scratch root f] runs [f] with a scratch space under [root]. Afterwards
    (also when [f] raises), the functions given to {!on_cleanup} are called (to
    wait for tasks still running), what the query still holds of the memory
    budget is released, and the directory is removed. *)

val try_reserve : t -> int -> bool
val force : ?site:string -> t -> int -> unit

val release : t -> int -> unit
(** {!Budget.try_reserve}, {!Budget.force}, {!Budget.release}, recorded for the
    query. *)

val reserved_peak : t -> int
(** Peak budget bytes concurrently held by this query. *)

val on_cleanup : t -> (unit -> unit) -> unit

val path : t -> string -> string
(** A fresh path in the scratch directory, its name starting with the given
    prefix. *)

type writer
(** A scratch run file handle managed by an LRU-bounded open-FD pool so queries
    with hundreds of spilled stores never exhaust [ulimit -n]. *)

val max_open_writers : int
val create_writer : t -> string -> writer
val with_writer : writer -> (Out_channel.t -> 'a) -> 'a
val close_writer : writer -> unit
val open_writers : t -> int

val account : t -> int -> unit
(** Records bytes written to ([n > 0]) or removed from ([n < 0]) the scratch
    space. *)

val bytes : t -> int
(** Bytes currently in the scratch space. *)

val peak : t -> int

val max_peak : int Atomic.t
(** The largest peak scratch use of the queries run by the process so far. *)

val remove_tree : string -> unit
val mkdir_p : string -> unit
