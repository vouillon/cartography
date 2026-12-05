let counter = Atomic.make 0

let rec remove_tree path =
  match (Unix.lstat path).st_kind with
  | Unix.S_DIR ->
      Array.iter (fun f -> remove_tree (Filename.concat path f)) (Sys.readdir path);
      Unix.rmdir path
  | _ -> Sys.remove path
  | exception Unix.Unix_error (Unix.ENOENT, _, _) -> ()

let rec mkdir_p dir =
  if not (Sys.file_exists dir) then begin
    mkdir_p (Filename.dirname dir);
    try Unix.mkdir dir 0o755 with Unix.Unix_error (Unix.EEXIST, _, _) -> ()
  end

type t = {
  root : string;
  mutable dir : string option;
  mutable bytes : int;
  mutable peak : int;
  lock : Mutex.t;
  reserved : int Atomic.t;  (** Of the memory budget, by this query. *)
  mutable cleanups : (unit -> unit) list;
}

let create root =
  {
    root;
    dir = None;
    bytes = 0;
    peak = 0;
    lock = Mutex.create ();
    reserved = Atomic.make 0;
    cleanups = [];
  }

let try_reserve t n =
  Budget.try_reserve n
  && begin
       ignore (Atomic.fetch_and_add t.reserved n : int);
       true
     end

let force ?site t n =
  Budget.force ?site n;
  ignore (Atomic.fetch_and_add t.reserved n : int)

let release t n =
  Budget.release n;
  ignore (Atomic.fetch_and_add t.reserved (-n) : int)

let on_cleanup t f = Mutex.protect t.lock (fun () -> t.cleanups <- f :: t.cleanups)

let fresh name = Printf.sprintf "%s.%d.%d" name (Unix.getpid ()) (Atomic.fetch_and_add counter 1)

let dir t =
  Mutex.protect t.lock (fun () ->
      match t.dir with
      | Some d -> d
      | None ->
          mkdir_p t.root;
          let d = Filename.concat t.root (fresh "query") in
          Unix.mkdir d 0o755;
          t.dir <- Some d;
          d)

let path t name = Filename.concat (dir t) (fresh name)

let account t n =
  Mutex.protect t.lock (fun () ->
      t.bytes <- t.bytes + n;
      if t.bytes > t.peak then t.peak <- t.bytes)

let bytes t = t.bytes
let peak t = t.peak

(* Tasks still running for the query are waited for first (they may write files), then
   what the query still holds of the budget is released and its directory removed. *)
let cleanup t =
  let cleanups = Mutex.protect t.lock (fun () -> let c = t.cleanups in t.cleanups <- []; c) in
  List.iter (fun f -> try f () with _ -> ()) (List.rev cleanups);
  Budget.release (Atomic.exchange t.reserved 0);
  Mutex.protect t.lock (fun () ->
      (try Option.iter remove_tree t.dir with Unix.Unix_error _ | Sys_error _ -> ());
      t.dir <- None;
      t.bytes <- 0)

let max_peak = Atomic.make 0

let with_scratch root f =
  let t = create root in
  Fun.protect
    ~finally:(fun () ->
      let rec raise_to v =
        let m = Atomic.get max_peak in
        if v > m && not (Atomic.compare_and_set max_peak m v) then raise_to v
      in
      raise_to t.peak;
      cleanup t)
    (fun () -> f t)
