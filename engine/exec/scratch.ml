let counter = Atomic.make 0

let rec remove_tree path =
  match (Unix.lstat path).st_kind with
  | Unix.S_DIR ->
      Array.iter
        (fun f -> remove_tree (Filename.concat path f))
        (Sys.readdir path);
      Unix.rmdir path
  | _ -> Sys.remove path
  | exception Unix.Unix_error (Unix.ENOENT, _, _) -> ()

let rec mkdir_p dir =
  if not (Sys.file_exists dir) then begin
    mkdir_p (Filename.dirname dir);
    try Unix.mkdir dir 0o755 with Unix.Unix_error (Unix.EEXIST, _, _) -> ()
  end

let max_open_writers = 256

type t = {
  root : string;
  mutable dir : string option;
  mutable bytes : int;
  mutable peak : int;
  lock : Mutex.t;
  fd_lock : Mutex.t;
  mutable lru_head : writer option;
      (** Most-recently-used inactive open writer. *)
  mutable lru_tail : writer option;
      (** Least-recently-used inactive open writer. *)
  mutable open_head : writer option;
      (** All currently open writers (active + inactive). *)
  mutable open_count : int;
  reserved : int Atomic.t;  (** Of the memory budget, by this query. *)
  reserved_peak : int Atomic.t;
  mutable cleanups : (unit -> unit) list;
}

and writer = {
  scratch : t;
  path : string;
  mutable oc : Out_channel.t option;
  mutable created : bool;
  mutable in_lru : bool;
  mutable lru_prev : writer option;
  mutable lru_next : writer option;
  mutable in_open : bool;
  mutable open_prev : writer option;
  mutable open_next : writer option;
}

let create root =
  {
    root;
    dir = None;
    bytes = 0;
    peak = 0;
    lock = Mutex.create ();
    fd_lock = Mutex.create ();
    lru_head = None;
    lru_tail = None;
    open_head = None;
    open_count = 0;
    reserved = Atomic.make 0;
    reserved_peak = Atomic.make 0;
    cleanups = [];
  }

let rec raise_reserved_peak t v =
  let p = Atomic.get t.reserved_peak in
  if v > p && not (Atomic.compare_and_set t.reserved_peak p v) then
    raise_reserved_peak t v

let try_reserve t n =
  Budget.try_reserve n
  && begin
    let cur = Atomic.fetch_and_add t.reserved n + n in
    raise_reserved_peak t cur;
    true
  end

let force ?site t n =
  Budget.force ?site n;
  let cur = Atomic.fetch_and_add t.reserved n + n in
  raise_reserved_peak t cur

let release t n =
  Budget.release n;
  ignore (Atomic.fetch_and_add t.reserved (-n) : int)

let reserved_peak t = Atomic.get t.reserved_peak

let on_cleanup t f =
  Mutex.protect t.lock (fun () -> t.cleanups <- f :: t.cleanups)

let fresh name =
  Printf.sprintf "%s.%d.%d" name (Unix.getpid ())
    (Atomic.fetch_and_add counter 1)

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
  {
    scratch = t;
    path;
    oc = None;
    created = false;
    in_lru = false;
    lru_prev = None;
    lru_next = None;
    in_open = false;
    open_prev = None;
    open_next = None;
  }

let open_writers t = Mutex.protect t.fd_lock (fun () -> t.open_count)

let lru_remove_locked t w =
  if w.in_lru then begin
    w.in_lru <- false;
    (match w.lru_prev with
    | Some p -> p.lru_next <- w.lru_next
    | None -> t.lru_head <- w.lru_next);
    (match w.lru_next with
    | Some n -> n.lru_prev <- w.lru_prev
    | None -> t.lru_tail <- w.lru_prev);
    w.lru_prev <- None;
    w.lru_next <- None
  end

let lru_push_head_locked t w =
  if not w.in_lru then begin
    w.in_lru <- true;
    w.lru_prev <- None;
    w.lru_next <- t.lru_head;
    (match t.lru_head with
    | Some h -> h.lru_prev <- Some w
    | None -> t.lru_tail <- Some w);
    t.lru_head <- Some w
  end

let open_add_locked t w =
  if not w.in_open then begin
    w.in_open <- true;
    w.open_prev <- None;
    w.open_next <- t.open_head;
    (match t.open_head with Some h -> h.open_prev <- Some w | None -> ());
    t.open_head <- Some w
  end

let open_remove_locked t w =
  if w.in_open then begin
    w.in_open <- false;
    (match w.open_prev with
    | Some p -> p.open_next <- w.open_next
    | None -> t.open_head <- w.open_next);
    (match w.open_next with Some n -> n.open_prev <- w.open_prev | None -> ());
    w.open_prev <- None;
    w.open_next <- None
  end

(* Detaches the least-recently-used inactive open writer in O(1) under [t.fd_lock],
   returning its channel to be closed outside the lock. *)
let detach_lru_locked t =
  match t.lru_tail with
  | None -> None
  | Some v ->
      lru_remove_locked t v;
      open_remove_locked t v;
      let oc = v.oc in
      v.oc <- None;
      t.open_count <- t.open_count - 1;
      oc

let acquire_writer w =
  let s = w.scratch in
  let existing, evicted =
    Mutex.protect s.fd_lock (fun () ->
        lru_remove_locked s w;
        match w.oc with
        | Some oc -> (Some oc, None)
        | None ->
            let ev =
              if s.open_count >= max_open_writers then detach_lru_locked s
              else None
            in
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
          else
            open_out_gen [ Open_wronly; Open_append; Open_binary ] 0o600 w.path
        with e ->
          Mutex.protect s.fd_lock (fun () -> s.open_count <- s.open_count - 1);
          raise e
      in
      Mutex.protect s.fd_lock (fun () ->
          w.oc <- Some oc;
          open_add_locked s w);
      oc

let with_writer w f =
  let oc = acquire_writer w in
  Fun.protect
    ~finally:(fun () ->
      let s = w.scratch in
      Mutex.protect s.fd_lock (fun () ->
          if Option.is_some w.oc then lru_push_head_locked s w))
    (fun () -> f oc)

let close_writer w =
  let s = w.scratch in
  let oc_opt =
    Mutex.protect s.fd_lock (fun () ->
        lru_remove_locked s w;
        open_remove_locked s w;
        let oc = w.oc in
        if Option.is_some oc then begin
          w.oc <- None;
          s.open_count <- s.open_count - 1
        end;
        oc)
  in
  Option.iter Out_channel.close_noerr oc_opt

let close_all_writers t =
  let ocs =
    Mutex.protect t.fd_lock (fun () ->
        let acc = ref [] in
        let rec loop = function
          | None -> ()
          | Some w ->
              let nxt = w.open_next in
              Option.iter (fun oc -> acc := oc :: !acc) w.oc;
              w.oc <- None;
              w.in_open <- false;
              w.open_prev <- None;
              w.open_next <- None;
              w.in_lru <- false;
              w.lru_prev <- None;
              w.lru_next <- None;
              loop nxt
        in
        loop t.open_head;
        t.open_head <- None;
        t.lru_head <- None;
        t.lru_tail <- None;
        t.open_count <- 0;
        !acc)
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
  let cleanups =
    Mutex.protect t.lock (fun () ->
        let c = t.cleanups in
        t.cleanups <- [];
        c)
  in
  List.iter (fun f -> try f () with _ -> ()) (List.rev cleanups);
  close_all_writers t;
  Budget.release (Atomic.exchange t.reserved 0);
  Engine_buffer.trim_cache ();
  Mutex.protect t.lock (fun () ->
      (try Option.iter remove_tree t.dir
       with Unix.Unix_error _ | Sys_error _ -> ());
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
