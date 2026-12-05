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
  mutable builders : Column.Builder.any array;
  mutable rows : int;
  mutable groups : int;
  check : Order_check.t;
  mutable pending : unit Engine_pool.Pool.promise list;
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
    builders = new_builders dict columns;
    rows = 0;
    groups = 0;
    check =
      Order_check.create ~table:name ~names:(Array.map fst columns) ~sorted_by ~unique;
    pending = [];
  }

let rows w = w.rows

(* Pages are encoded and written by tasks of the domain pool, one per column, while rows
   keep coming; a column file's pages are still written in order, as each flush first
   waits for the previous one. *)
let wait w =
  let pending = w.pending in
  w.pending <- [];
  List.iter Engine_pool.Pool.await pending

let flush w =
  wait w;
  w.pending <-
    Array.to_list
      (Array.mapi
         (fun i (Column.Builder.Any b) ->
           let c = Column.Builder.finish b in
           Engine_pool.Pool.async (fun () -> Column_file.add w.files.(i) c))
         w.builders);
  w.builders <- new_builders ~capacity:(min w.row_group_size 65_536) w.dict w.columns;
  w.groups <- w.groups + 1

let buffered w =
  let (Column.Builder.Any b) = w.builders.(0) in
  Column.Builder.length b

let add w (cols : Column.any array) =
  if Array.length cols <> Array.length w.columns then
    fail "table %s: %d columns given, %d declared" w.name (Array.length cols)
      (Array.length w.columns);
  Array.iteri
    (fun i (Column.Any c) ->
      let name, Type.Any ty = w.columns.(i) in
      if Type.equal (Column.ty c) ty = None then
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
    let len = min (n - !pos) (w.row_group_size - buffered w) in
    Array.iteri
      (fun i (Column.Builder.Any b) ->
        Column.Builder.append b
          (Column.cast (Column.Builder.ty b) cols.(i))
          ~pos:!pos ~len)
      w.builders;
    pos := !pos + len;
    if buffered w = w.row_group_size then flush w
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
  (try wait w with _ -> ());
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
