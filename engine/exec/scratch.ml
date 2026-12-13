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

let max_open_writers = 64

type t = {
  root : string;
  mutable dir : string option;
  mutable bytes : int;
  mutable peak : int;
  lock : Mutex.t;
  fd_lock : Mutex.t;
  mutable open_writers : writer list;
  mutable open_count : int;
  mutable tick : int;
  reserved : int Atomic.t;  (** Of the memory budget, by this query. *)
  mutable cleanups : (unit -> unit) list;
}

and writer = {
  scratch : t;
  path : string;
  mutable oc : Out_channel.t option;
  mutable active : bool;
  mutable created : bool;
  mutable last_use : int;
}

let create root =
  {
    root;
    dir = None;
    bytes = 0;
    peak = 0;
    lock = Mutex.create ();
    fd_lock = Mutex.create ();
    open_writers = [];
    open_count = 0;
    tick = 0;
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

let create_writer t path =
  { scratch = t; path; oc = None; active = false; created = false; last_use = 0 }

let open_writers t = Mutex.protect t.fd_lock (fun () -> t.open_count)

(* Detaches the least-recently-used inactive open writer under [t.fd_lock], returning its
   channel to be closed outside the lock. *)
let detach_lru_locked t =
  let best = ref None in
  List.iter
    (fun w ->
      if (not w.active) && Option.is_some w.oc then
        match !best with
        | None -> best := Some w
        | Some b when w.last_use < b.last_use -> best := Some w
        | Some _ -> ())
    t.open_writers;
  match !best with
  | None -> None
  | Some v ->
      let oc = v.oc in
      v.oc <- None;
      t.open_count <- t.open_count - 1;
      t.open_writers <- List.filter (fun w -> w != v) t.open_writers;
      oc

let acquire_writer w =
  let s = w.scratch in
  let existing, evicted =
    Mutex.protect s.fd_lock (fun () ->
        s.tick <- s.tick + 1;
        w.last_use <- s.tick;
        w.active <- true;
        match w.oc with
        | Some oc -> (Some oc, None)
        | None ->
            let ev = if s.open_count >= max_open_writers then detach_lru_locked s else None in
            s.open_count <- s.open_count + 1;
            (None, ev))
  in
  match existing with
  | Some oc -> oc
  | None ->
      Option.iter Out_channel.close evicted;
      let oc =
        try
          if not w.created then begin
            let oc = Out_channel.open_bin w.path in
            w.created <- true;
            oc
          end
          else open_out_gen [ Open_wronly; Open_append; Open_binary ] 0o600 w.path
        with e ->
          Mutex.protect s.fd_lock (fun () ->
              s.open_count <- s.open_count - 1;
              w.active <- false);
          raise e
      in
      Mutex.protect s.fd_lock (fun () ->
          w.oc <- Some oc;
          s.open_writers <- w :: s.open_writers);
      oc

let with_writer w f =
  let oc = acquire_writer w in
  Fun.protect
    ~finally:(fun () -> Mutex.protect w.scratch.fd_lock (fun () -> w.active <- false))
    (fun () -> f oc)

let close_writer w =
  let s = w.scratch in
  let oc_opt =
    Mutex.protect s.fd_lock (fun () ->
        let oc = w.oc in
        if Option.is_some oc then begin
          w.oc <- None;
          s.open_count <- s.open_count - 1;
          s.open_writers <- List.filter (fun w' -> w' != w) s.open_writers
        end;
        oc)
  in
  Option.iter Out_channel.close_noerr oc_opt

let close_all_writers t =
  let ocs =
    Mutex.protect t.fd_lock (fun () ->
        let ocs =
          List.filter_map
            (fun w ->
              let oc = w.oc in
              w.oc <- None;
              oc)
            t.open_writers
        in
        t.open_writers <- [];
        t.open_count <- 0;
        ocs)
  in
  List.iter Out_channel.close_noerr ocs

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
  close_all_writers t;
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
