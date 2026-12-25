let fail = Storage_error.fail
let default_row_group_size = 65_536

type writer = {
  dir : string;
  name : string;
  dict : Dict.t;
  columns : (string * Type.any) array;
  sorted_by : int list;
  unique : int list list;
  row_group_size : int;
  files : Column_file.writer array;
  mutable staged : (Column.any array * int * int) list;
  mutable staged_rows : int;
  mutable staged_bytes : int;
  mutable rows : int;
  mutable groups : int;
  check : Order_check.t option;
  pending_checks : unit Engine_pool.Pool.promise Queue.t;
  pending :
    (Column_file.encoded_page Engine_pool.Pool.promise array
    * Words.t array
    * int)
    Queue.t;
  free_bufs : Words.t array Queue.t;
  max_in_flight : int;
  mutable budget_available : unit -> int;
  mutable on_reserve : int -> unit;
  mutable on_release : int -> unit;
}

let cols_bytes (cols : Column.any array) =
  let s = ref 0 in
  for i = 0 to Array.length cols - 1 do
    let (Column.Any c) = Array.unsafe_get cols i in
    s := !s + Column.bytes c
  done;
  !s

let set_budget w ~available ~reserve ~release =
  w.budget_available <- available;
  w.on_reserve <- reserve;
  w.on_release <- release

let create ~trusted_order ~trusted_unique ~dir ~name ~dict ~columns ~sorted_by
    ~unique ~row_group_size =
  if row_group_size < 1 then invalid_arg "Table_file.create: row_group_size";
  let columns = Array.of_list columns in
  let opened = ref [] in
  let files =
    try
      Array.mapi
        (fun i _ ->
          let f =
            Column_file.create (Filename.concat dir (Manifest.column_file i))
          in
          opened := f :: !opened;
          f)
        columns
    with Sys_error msg ->
      List.iter Column_file.abort !opened;
      fail "table %s: %s" name msg
  in
  {
    dir;
    name;
    dict;
    columns;
    sorted_by;
    unique = unique @ trusted_unique;
    row_group_size;
    files;
    staged = [];
    staged_rows = 0;
    staged_bytes = 0;
    rows = 0;
    groups = 0;
    check =
      (if trusted_order then None
       else
         Some
           (Order_check.create ~table:name ~names:(Array.map fst columns)
              ~sorted_by ~unique));
    pending_checks = Queue.create ();
    pending = Queue.create ();
    free_bufs = Queue.create ();
    max_in_flight =
      (let d = Engine_pool.Pool.domains () in
       let ncols = max 1 (Array.length columns) in
       let has_list =
         Array.exists
           (fun (_, Type.Any ty) ->
             match ty with Type.List _ -> true | _ -> false)
           columns
       in
       if d <= 1 then 1
       else if has_list then
         (* Allow list tables to overlap encoding across cores when budget is
            available; [drain_to_budget] still throttles back to 1 in-flight group
            whenever the memory budget is exhausted. *)
         min 16 (max 3 (d / 2))
       else
         let by_cores = ((d + ncols - 1) / ncols) + 1 in
         min 24 (max 3 (min (max 5 (d / 2)) (max 4 by_cores))));
    budget_available = (fun () -> max_int);
    on_reserve = ignore;
    on_release = ignore;
  }

let rows w = w.rows

(* Cap per-column reusable Words.t buffers at 2 MiB (256K words) so a single giant
   multipolygon row group does not pin multi-tens-of-MB scratch buffers across the write. *)
let max_retained_words = 256 * 1024

let recycle_bufs w bufs =
  for i = 0 to Array.length bufs - 1 do
    let cur = Array.unsafe_get bufs i in
    if Bigarray.Array1.dim (Words.buffer cur) > max_retained_words then begin
      Words.release cur;
      Array.unsafe_set bufs i (Words.acquire ())
    end
  done;
  Queue.push bufs w.free_bufs

(* Pages are encoded concurrently across multiple row groups in the domain pool;
   completed row groups are written to the column files in strict FIFO order so the
   on-disk layout is byte-identical. Each in-flight slot reuses its [Words.t] buffers. *)
let drain_one w =
  let rg, bufs, rg_bytes = Queue.pop w.pending in
  Fun.protect
    ~finally:(fun () ->
      recycle_bufs w bufs;
      if rg_bytes > 0 then w.on_release rg_bytes)
    (fun () ->
      Array.iteri
        (fun i p ->
          let page = Engine_pool.Pool.await p in
          Column_file.write_encoded w.files.(i) page)
        rg)

let drain_to_budget w =
  while
    Queue.length w.pending >= w.max_in_flight
    || (Queue.length w.pending >= 2 && w.budget_available () <= 0)
  do
    drain_one w
  done

let drain_checks w ~max_keep =
  while Queue.length w.pending_checks > max_keep do
    Engine_pool.Pool.await (Queue.pop w.pending_checks)
  done

let wait w =
  drain_checks w ~max_keep:0;
  while not (Queue.is_empty w.pending) do
    drain_one w
  done

let is_list_col (_, Type.Any ty) =
  match ty with Type.List _ -> true | _ -> false

let dispatch_list_first columns f =
  let n = Array.length columns in
  let rg = Array.make n None in
  for i = 0 to n - 1 do
    if is_list_col columns.(i) then rg.(i) <- Some (f i)
  done;
  for i = 0 to n - 1 do
    if not (is_list_col columns.(i)) then rg.(i) <- Some (f i)
  done;
  Array.map Option.get rg

let flush_columns ?reserved w (cols : Column.any array) =
  let rg_bytes =
    match reserved with
    | Some b -> b
    | None ->
        let b = cols_bytes cols in
        if b > 0 then w.on_reserve b;
        b
  in
  let bufs =
    if Queue.is_empty w.free_bufs then
      Array.map (fun _ -> Words.acquire ()) w.columns
    else Queue.pop w.free_bufs
  in
  (* Intern any foreign-dictionary strings synchronously in strict column order before
     dispatching parallel page encoding (list columns first to avoid stragglers). When a
     source dictionary can be pre-interned, defer the code-array rewrite itself to the
     parallel worker domain so the coordinator allocates and copies nothing. *)
  let prepared =
    Array.map
      (fun (Column.Any c as col) ->
        match Column.dict c with
        | Some d when d != w.dict ->
            if Column.can_defer_intern w.dict c then begin
              Column.intern_dict w.dict c ~pos:0 ~len:(Column.length c);
              col
            end
            else Column.Any (Column.with_dict w.dict c)
        | _ -> col)
      cols
  in
  let rg =
    dispatch_list_first w.columns (fun i ->
        let (Column.Any c) = prepared.(i) in
        let buf = bufs.(i) in
        Engine_pool.Pool.async_urgent (fun () ->
            let c' = Column.with_dict w.dict c in
            let page = Column_file.encode_page ~buf c' in
            if c' != c then Column.try_destroy c';
            page))
  in
  Queue.push (rg, bufs, rg_bytes) w.pending;
  w.groups <- w.groups + 1;
  drain_to_budget w

let flush_staged w =
  if w.staged_rows > 0 then begin
    let slices = Array.of_list (List.rev w.staged)
    and nrows = w.staged_rows
    and sb = w.staged_bytes in
    w.staged <- [];
    w.staged_rows <- 0;
    w.staged_bytes <- 0;
    if Array.length slices = 1 then begin
      let cols, p, len = slices.(0) in
      let rg_cols =
        if
          p = 0
          && len
             =
             if Array.length cols = 0 then 0
             else match cols.(0) with Column.Any c -> Column.length c
        then cols
        else
          Array.map
            (fun (Column.Any c) -> Column.Any (Column.sub c ~pos:p ~len))
            cols
      in
      flush_columns ~reserved:sb w rg_cols
    end
    else begin
      (* Intern any foreign-dictionary strings synchronously in strict column-major,
         row-group order (column 0 across all slices, then column 1, ...) so on-disk
         [w.dict] code assignment is identical regardless of upstream batch boundaries.
         When a foreign dictionary can be pre-interned, only populate its code map here
         so code rewriting runs lock-free in parallel inside the worker tasks. *)
      let nslices = Array.length slices in
      let ncols = Array.length w.columns in
      let prep_cols =
        Array.init ncols (fun i ->
            let col_slices = Array.make nslices (Array.unsafe_get slices 0) in
            for k = 0 to nslices - 1 do
              let cols, p, len = Array.unsafe_get slices k in
              let (Column.Any c) = Array.unsafe_get cols i in
              let entry =
                match Column.dict c with
                | Some d when d != w.dict ->
                    if Column.can_defer_intern w.dict c then begin
                      Column.intern_dict w.dict c ~pos:p ~len;
                      (cols, p, len)
                    end
                    else
                      let full = p = 0 && len = Column.length c in
                      let s = if full then c else Column.sub c ~pos:p ~len in
                      let c' = Column.with_dict w.dict s in
                      let arr = Array.copy cols in
                      Array.unsafe_set arr i (Column.Any c');
                      (arr, 0, len)
                | _ -> (cols, p, len)
              in
              Array.unsafe_set col_slices k entry
            done;
            col_slices)
      in
      let bufs =
        if Queue.is_empty w.free_bufs then
          Array.map (fun _ -> Words.acquire ()) w.columns
        else Queue.pop w.free_bufs
      in
      let rg =
        dispatch_list_first w.columns (fun i ->
            let _, Type.Any ty = w.columns.(i) in
            let buf = bufs.(i) in
            let col_slices = prep_cols.(i) in
            Engine_pool.Pool.async_urgent (fun () ->
                let b = Column.Builder.create ~capacity:nrows ~dict:w.dict ty in
                for k = 0 to nslices - 1 do
                  let cols, p, len = Array.unsafe_get col_slices k in
                  Column.Builder.append b
                    (Column.cast ty (Array.unsafe_get cols i))
                    ~pos:p ~len
                done;
                let col = Column.Builder.finish b in
                let page = Column_file.encode_page ~buf col in
                Column.try_destroy col;
                page))
      in
      Queue.push (rg, bufs, sb) w.pending;
      w.groups <- w.groups + 1;
      drain_to_budget w
    end
  end

let stage_slice w (cols : Column.any array) ~pos ~len =
  let slice_bytes =
    let total =
      if Array.length cols = 0 then 0
      else match cols.(0) with Column.Any c -> Column.length c
    in
    if total = 0 then 0 else cols_bytes cols * len / total
  in
  if slice_bytes > 0 then begin
    w.on_reserve slice_bytes;
    w.staged_bytes <- w.staged_bytes + slice_bytes
  end;
  w.staged <- (cols, pos, len) :: w.staged;
  w.staged_rows <- w.staged_rows + len;
  if w.staged_rows = w.row_group_size then flush_staged w

let add w (cols : Column.any array) =
  if Array.length cols <> Array.length w.columns then
    fail "table %s: %d columns given, %d declared" w.name (Array.length cols)
      (Array.length w.columns);
  Array.iteri
    (fun i (Column.Any c) ->
      let name, Type.Any ty = w.columns.(i) in
      if Option.is_none (Type.equal (Column.ty c) ty) then
        fail "table %s: column %s has type %s, declared %s" w.name name
          (Type.to_string (Column.ty c))
          (Type.to_string ty))
    cols;
  let n =
    if Array.length cols = 0 then 0
    else
      let (Column.Any c) = cols.(0) in
      Column.length c
  in
  Array.iteri
    (fun i (Column.Any c) ->
      if Column.length c <> n then
        fail "table %s: column %s has %d rows, column %s has %d" w.name
          (fst w.columns.(i))
          (Column.length c)
          (fst w.columns.(0))
          n)
    cols;
  (match w.check with
  | None -> ()
  | Some chk ->
      if
        n >= 2048
        && Order_check.can_parallel chk
        && Engine_pool.Pool.parallel ()
      then begin
        let thunk = Order_check.prepare_chunk chk cols in
        Queue.push (Engine_pool.Pool.async_urgent thunk) w.pending_checks;
        drain_checks w ~max_keep:w.max_in_flight
      end
      else begin
        drain_checks w ~max_keep:0;
        Order_check.add chk cols
      end);
  let pos = ref 0 in
  while !pos < n do
    let rem = n - !pos in
    if w.staged_rows = 0 && rem >= w.row_group_size then begin
      (* Fast path: encode full row groups directly without copying through builders. *)
      let rg_cols =
        if !pos = 0 && rem = w.row_group_size then cols
        else
          let p = !pos and len = w.row_group_size in
          Array.map
            (fun (Column.Any c) -> Column.Any (Column.sub c ~pos:p ~len))
            cols
      in
      flush_columns w rg_cols;
      pos := !pos + w.row_group_size
    end
    else begin
      let len = min rem (w.row_group_size - w.staged_rows) in
      stage_slice w cols ~pos:!pos ~len;
      pos := !pos + len
    end
  done;
  w.rows <- w.rows + n

let finish w =
  flush_staged w;
  wait w;
  while not (Queue.is_empty w.free_bufs) do
    Array.iter Words.release (Queue.pop w.free_bufs)
  done;
  Array.iter Column_file.close w.files;
  let m =
    {
      Manifest.rows = w.rows;
      row_group_size = w.row_group_size;
      row_groups = w.groups;
      dictionary = Dict.size w.dict;
      columns = Array.to_list w.columns;
      sorted_by = w.sorted_by;
      unique = w.unique;
    }
  in
  Manifest.write w.dir m;
  m

let abort w =
  while not (Queue.is_empty w.pending_checks) do
    let p = Queue.pop w.pending_checks in
    try Engine_pool.Pool.await p with _ -> ()
  done;
  while not (Queue.is_empty w.pending) do
    let rg, bufs, rg_bytes = Queue.pop w.pending in
    Array.iter
      (fun p ->
        try ignore (Engine_pool.Pool.await p : Column_file.encoded_page)
        with _ -> ())
      rg;
    Array.iter Words.release bufs;
    if rg_bytes > 0 then w.on_release rg_bytes
  done;
  if w.staged_bytes > 0 then begin
    let sb = w.staged_bytes in
    w.staged_bytes <- 0;
    w.on_release sb
  end;
  w.staged <- [];
  w.staged_rows <- 0;
  while not (Queue.is_empty w.free_bufs) do
    Array.iter Words.release (Queue.pop w.free_bufs)
  done;
  Array.iter Column_file.abort w.files

(* ---- Reading ---- *)

type t = {
  manifest : Manifest.t;
  dict : Dict.t;
  types : Type.any array;
  files : Column_file.t array;
}

let open_ ~dir ~dict =
  let m = Manifest.read dir in
  if m.dictionary > Dict.size dict then
    fail "%s: the table refers to %d strings, the database dictionary has %d"
      dir m.dictionary (Dict.size dict);
  let files =
    Array.of_list
      (List.mapi
         (fun i _ ->
           Column_file.open_ (Filename.concat dir (Manifest.column_file i)))
         m.columns)
  in
  Array.iteri
    (fun j f ->
      if Column_file.row_groups f <> m.row_groups then
        fail "%s: column %s has %d row groups, the manifest says %d" dir
          (fst (List.nth m.columns j))
          (Column_file.row_groups f) m.row_groups;
      for i = 0 to m.row_groups - 1 do
        let expected = min m.row_group_size (m.rows - (i * m.row_group_size)) in
        if Column_file.rows f i <> expected then
          fail "%s: column %s, row group %d has %d rows, expected %d" dir
            (fst (List.nth m.columns j))
            i (Column_file.rows f i) expected
      done)
    files;
  { manifest = m; dict; types = Array.of_list (List.map snd m.columns); files }

let manifest t = t.manifest

let read_column t i j =
  let (Type.Any ty) = t.types.(j) in
  Column.Any (Column_file.read t.files.(j) ty ~dict:t.dict i)

let advise_column t i j = Column_file.advise_willneed t.files.(j) i
let zone t i j = Column_file.zone t.files.(j) i
let read t i = Array.init (Array.length t.files) (read_column t i)
let release t = Array.iter Column_file.release t.files

let column_bytes dir (m : Manifest.t) =
  List.mapi
    (fun i _ ->
      (Unix.stat (Filename.concat dir (Manifest.column_file i))).st_size)
    m.columns
