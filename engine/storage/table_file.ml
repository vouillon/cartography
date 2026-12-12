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
  mutable builders : Column.Builder.any array option;
  mutable rows : int;
  mutable groups : int;
  check : Order_check.t;
  pending : (Column_file.encoded_page Engine_pool.Pool.promise array * Words.t array) Queue.t;
  free_bufs : Words.t array Queue.t;
  max_in_flight : int;
}

let new_builders ?capacity dict columns =
  Array.map
    (fun (_, Type.Any ty) -> Column.Builder.Any (Column.Builder.create ?capacity ~dict ty))
    columns

let create ~trusted_unique ~dir ~name ~dict ~columns ~sorted_by ~unique ~row_group_size =
  if row_group_size < 1 then invalid_arg "Table_file.create: row_group_size";
  let columns = Array.of_list columns in
  let opened = ref [] in
  let files =
    try
      Array.mapi
        (fun i _ ->
          let f = Column_file.create (Filename.concat dir (Manifest.column_file i)) in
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
    builders = None;
    rows = 0;
    groups = 0;
    check =
      Order_check.create ~table:name ~names:(Array.map fst columns) ~sorted_by ~unique;
    pending = Queue.create ();
    free_bufs = Queue.create ();
    max_in_flight =
      (let d = Engine_pool.Pool.domains () in
       let ncols = max 1 (Array.length columns) in
       if d <= 1 || ncols >= d then 1
       else min 4 ((d + ncols - 1) / ncols));
  }

let rows w = w.rows

(* Pages are encoded concurrently across multiple row groups in the domain pool;
   completed row groups are written to the column files in strict FIFO order so the
   on-disk layout is byte-identical. Each in-flight slot reuses its [Words.t] buffers. *)
let drain_one w =
  let rg, bufs = Queue.pop w.pending in
  Fun.protect
    ~finally:(fun () -> Queue.push bufs w.free_bufs)
    (fun () ->
      Array.iteri
        (fun i p ->
          let page = Engine_pool.Pool.await p in
          Column_file.write_encoded w.files.(i) page)
        rg)

let wait w =
  while not (Queue.is_empty w.pending) do
    drain_one w
  done

let flush_columns w (cols : Column.any array) =
  let bufs =
    if Queue.is_empty w.free_bufs then Array.map (fun _ -> Words.create ()) w.columns
    else Queue.pop w.free_bufs
  in
  let rg =
    Array.mapi
      (fun i (Column.Any c) ->
        (* Intern any foreign-dictionary strings synchronously in strict order before
           dispatching parallel page encoding. *)
        let c = Column.with_dict w.dict c in
        let buf = bufs.(i) in
        Engine_pool.Pool.async (fun () -> Column_file.encode_page ~buf c))
      cols
  in
  Queue.push (rg, bufs) w.pending;
  w.groups <- w.groups + 1;
  while Queue.length w.pending >= w.max_in_flight do
    drain_one w
  done

let flush w =
  match w.builders with
  | None -> ()
  | Some bs ->
      w.builders <- None;
      let cols =
        Array.map (fun (Column.Builder.Any b) -> Column.Any (Column.Builder.finish b)) bs
      in
      flush_columns w cols

let buffered w =
  match w.builders with
  | None -> 0
  | Some bs ->
      if Array.length bs = 0 then 0
      else
        let (Column.Builder.Any b) = bs.(0) in
        Column.Builder.length b

let get_builders w =
  match w.builders with
  | Some bs -> bs
  | None ->
      let bs = new_builders ~capacity:(min w.row_group_size 65_536) w.dict w.columns in
      w.builders <- Some bs;
      bs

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
  Order_check.add w.check cols;
  let pos = ref 0 in
  while !pos < n do
    let rem = n - !pos in
    if Option.is_none w.builders && rem >= w.row_group_size then begin
      (* Fast path: encode full row groups directly without copying through builders. *)
      let rg_cols =
        if !pos = 0 && rem = w.row_group_size then cols
        else
          let p = !pos and len = w.row_group_size in
          Array.map (fun (Column.Any c) -> Column.Any (Column.sub c ~pos:p ~len)) cols
      in
      flush_columns w rg_cols;
      pos := !pos + w.row_group_size
    end
    else begin
      let bs = get_builders w in
      let len = min rem (w.row_group_size - buffered w) in
      Array.iteri
        (fun i (Column.Builder.Any b) ->
          Column.Builder.append b
            (Column.cast (Column.Builder.ty b) cols.(i))
            ~pos:!pos ~len)
        bs;
      pos := !pos + len;
      if buffered w = w.row_group_size then flush w
    end
  done;
  w.rows <- w.rows + n

let finish w =
  if buffered w > 0 then flush w;
  wait w;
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
  while not (Queue.is_empty w.pending) do
    let rg, _ = Queue.pop w.pending in
    Array.iter (fun p -> try ignore (Engine_pool.Pool.await p : Column_file.encoded_page) with _ -> ()) rg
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
    fail "%s: the table refers to %d strings, the database dictionary has %d" dir
      m.dictionary (Dict.size dict);
  let files =
    Array.of_list
      (List.mapi
         (fun i _ -> Column_file.open_ (Filename.concat dir (Manifest.column_file i)))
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

let zone t i j = Column_file.zone t.files.(j) i
let read t i = Array.init (Array.length t.files) (read_column t i)

let column_bytes dir (m : Manifest.t) =
  List.mapi
    (fun i _ -> (Unix.stat (Filename.concat dir (Manifest.column_file i))).st_size)
    m.columns
