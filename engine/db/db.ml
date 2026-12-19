let fail = Storage_error.fail
let marker = "osm-ng.db"
let marker_text = "osm-ng database 1\n"

type t = { path : string; strings : Dict_file.t }

(* ---- Files ---- *)

let rec mkdir_p dir =
  if not (Sys.file_exists dir) then begin
    mkdir_p (Filename.dirname dir);
    try Unix.mkdir dir 0o755 with Unix.Unix_error (Unix.EEXIST, _, _) -> ()
  end

let rec remove_tree path =
  match (Unix.lstat path).st_kind with
  | Unix.S_DIR ->
      Array.iter
        (fun f -> remove_tree (Filename.concat path f))
        (Sys.readdir path);
      Unix.rmdir path
  | _ -> Sys.remove path
  | exception Unix.Unix_error (Unix.ENOENT, _, _) -> ()

let is_db dir = Sys.file_exists (Filename.concat dir marker)

let open_ path =
  if not (is_db path) then fail "%s is not a database (no %s file)" path marker;
  let text =
    In_channel.with_open_bin (Filename.concat path marker) In_channel.input_all
  in
  if not (String.equal text marker_text) then
    fail "%s: unsupported database format %S" path text;
  { path; strings = Dict_file.open_ (Filename.concat path "_strings") }

let create path =
  if not (is_db path) then begin
    if Sys.file_exists path && Array.length (Sys.readdir path) <> 0 then
      fail "%s exists, is not empty and is not a database" path;
    mkdir_p path;
    Out_channel.with_open_bin (Filename.concat path marker) (fun oc ->
        Out_channel.output_string oc marker_text)
  end;
  open_ path

let path db = db.path
let dict db = Dict_file.dict db.strings

(* ---- Table paths ---- *)

let check_name name =
  let valid_char = function
    | 'a' .. 'z' | 'A' .. 'Z' | '0' .. '9' | '_' | '-' | '.' -> true
    | _ -> false
  in
  let segments = String.split_on_char '/' name in
  if
    String.equal name ""
    || List.exists
         (fun s ->
           String.equal s ""
           || Char.equal s.[0] '.'
           || Char.equal s.[0] '_'
           || not (String.for_all valid_char s))
         segments
  then
    invalid_arg
      (Printf.sprintf
         "Db: invalid table name %S (segments separated by '/', of letters, \
          digits, '_', '-' and '.', not starting with '.' or '_')"
         name)

let table_dir db name =
  check_name name;
  Filename.concat db.path name

let is_table dir = Sys.file_exists (Filename.concat dir Manifest.file_name)
let mem db name = is_table (table_dir db name)

let tables db =
  let rec walk rel dir acc =
    if is_table dir then rel :: acc
    else
      Array.fold_left
        (fun acc f ->
          let path = Filename.concat dir f in
          if
            Char.equal f.[0] '.'
            || Char.equal f.[0] '_'
            || not (Sys.is_directory path)
          then acc
          else walk (if String.equal rel "" then f else rel ^ "/" ^ f) path acc)
        acc (Sys.readdir dir)
  in
  List.sort String.compare (walk "" db.path [])

(* ---- Reading ---- *)

let open_table db name =
  let dir = table_dir db name in
  if not (is_table dir) then fail "%s: no table %s" db.path name;
  Table_file.open_ ~dir ~dict:(dict db)

let table ?def db name =
  let tf = open_table db name in
  let m = Table_file.manifest tf in
  if
    m.row_group_size < 1
    || m.row_groups <> (m.rows + m.row_group_size - 1) / m.row_group_size
  then
    fail "%s: table %s: %d row groups of %d rows do not hold %d rows" db.path
      name m.row_groups m.row_group_size m.rows;
  let stored = Array.of_list m.columns in
  let def, order =
    match def with
    | None ->
        ( Table.define_like (Filename.basename name) m.columns,
          Array.init (Array.length stored) Fun.id )
    | Some def ->
        let declared = Array.of_list (Table.declared def) in
        let describe cols =
          String.concat ", "
            (List.map
               (fun (n, Type.Any ty) -> n ^ " : " ^ Type.to_string ty)
               (Array.to_list cols))
        in
        let mismatch () =
          fail "table %s stores (%s), but its declaration %s has (%s)" name
            (describe stored) (Table.def_name def) (describe declared)
        in
        if Array.length declared <> Array.length stored then mismatch ();
        let order =
          Array.map
            (fun (n, Type.Any ty) ->
              let rec find i =
                if i = Array.length stored then mismatch ()
                else
                  let n', Type.Any ty' = stored.(i) in
                  if String.equal n n' && Option.is_some (Type.equal ty ty')
                  then i
                  else find (i + 1)
              in
              find 0)
            declared
        in
        (def, order)
  in
  (* Positions in the declaration of stored positions. *)
  let declared_position p =
    let rec go i = if order.(i) = p then i else go (i + 1) in
    go 0
  in
  (* Only the requested columns are decoded. *)
  let read i columns =
    Array.of_list
      (List.map (fun p -> Table_file.read_column tf i order.(p)) columns)
  in
  (* Zone maps of int, bool, and string (code-range) columns. For string columns,
     older tables without recorded string zones have [None] -> [Unknown]. *)
  let zone i p =
    match snd stored.(order.(p)) with
    | Type.Any Type.Int | Type.Any Type.Bool -> (
        match Table_file.zone tf i order.(p) with
        | Some (mn, mx) -> Table.Range (mn, mx)
        | None -> Table.No_value)
    | Type.Any Type.String -> (
        match Table_file.zone tf i order.(p) with
        | Some (mn, mx) -> Table.Range (mn, mx)
        | None -> Table.Unknown)
    | _ -> Table.Unknown
  in
  let advise i columns =
    List.iter (fun p -> Table_file.advise_column tf i order.(p)) columns
  in
  Table.chunked def ~length:m.rows ~chunk_rows:m.row_group_size ~read ~zone
    ~advise ~dict:(dict db)
    ~scratch:(Filename.concat db.path ".tmp")
    ~release:(fun () -> Table_file.release tf)
    ~sorted_by:(List.map declared_position m.sorted_by)
    ~unique:(List.map (List.map declared_position) m.unique)
    ()

let attachment db name file =
  let dir = table_dir db name in
  if not (is_table dir) then fail "%s: no table %s" db.path name;
  let valid_char = function
    | 'a' .. 'z' | '0' .. '9' | '_' | '-' -> true
    | _ -> false
  in
  if String.equal file "" || not (String.for_all valid_char file) then
    invalid_arg
      (Printf.sprintf
         "Db.attachment: invalid name %S (letters a-z, digits, '_', '-')" file);
  Filename.concat dir ("attached-" ^ file)

let drop db name =
  let dir = table_dir db name in
  if not (is_table dir) then fail "%s: no table %s" db.path name;
  remove_tree dir

(* ---- Writing ---- *)

let tmp_counter = ref 0

module Writer = struct
  type nonrec t = {
    db : t;
    name : string;
    tmp : string;
    file : Table_file.writer;
    def : Table.def option;
    mutable state : [ `Open | `Committed | `Aborted ];
  }

  let start ?def ?(row_group_size = Table_file.default_row_group_size)
      ?(trusted_order = false) ?(trusted_unique = []) ~sorted_by ~unique db name
      columns =
    let target = table_dir db name in
    (* Tables do not nest: replacing one moves its whole directory. *)
    let segments = String.split_on_char '/' name in
    List.iteri
      (fun i _ ->
        let prefix =
          String.concat "/" (List.filteri (fun j _ -> j <= i) segments)
        in
        if
          (not (String.equal prefix name))
          && is_table (Filename.concat db.path prefix)
        then
          fail "%s: cannot create table %s inside table %s" db.path name prefix)
      segments;
    if Sys.file_exists target && not (is_table target) then
      fail "%s: %s is a directory of tables, not a table" db.path name;
    let tmp_root = Filename.concat db.path ".tmp" in
    mkdir_p tmp_root;
    incr tmp_counter;
    let tmp =
      Filename.concat tmp_root
        (Printf.sprintf "%s.%d.%d"
           (String.map (fun c -> if Char.equal c '/' then '+' else c) name)
           (Unix.getpid ()) !tmp_counter)
    in
    remove_tree tmp;
    Unix.mkdir tmp 0o755;
    let file =
      try
        Table_file.create ~trusted_order ~trusted_unique ~dir:tmp ~name
          ~dict:(dict db) ~columns ~sorted_by ~unique ~row_group_size
      with e ->
        remove_tree tmp;
        raise e
    in
    { db; name; tmp; file; def; state = `Open }

  let create_columns = start ?def:None

  let create ?(sorted_by = Exprs.[]) ?(unique = Exprs.[])
      ?(trusted_order = false) ?row_group_size db name def =
    let what = "Db.Writer.create " ^ name in
    let sorted_by =
      Table.key_positions ~what:(what ^ " ~sorted_by") def sorted_by
    in
    let unique =
      match Table.key_positions ~what:(what ^ " ~unique") def unique with
      | [] -> []
      | key -> [ key ]
    in
    start ~def ?row_group_size ~trusted_order ~sorted_by ~unique db name
      (Table.declared def)

  let check_open w =
    match w.state with
    | `Open -> ()
    | `Committed | `Aborted ->
        invalid_arg ("Db.Writer: table " ^ w.name ^ " is closed")

  let abort w =
    match w.state with
    | `Open ->
        w.state <- `Aborted;
        Table_file.abort w.file;
        remove_tree w.tmp
    | `Committed | `Aborted -> ()

  (* Aborts on error, so that a failed write leaves nothing behind. *)
  let guard w f =
    check_open w;
    try f ()
    with e ->
      abort w;
      raise e

  let add_columns w cols = guard w (fun () -> Table_file.add w.file cols)
  let rows w = Table_file.rows w.file

  let add w values =
    match w.def with
    | None -> invalid_arg "Db.Writer.add: writer created without a declaration"
    | Some def ->
        guard w (fun () ->
            Table_file.add w.file (Table.bind ~what:"Db.Writer.add" def values))

  let commit w =
    guard w (fun () ->
        ignore (Table_file.finish w.file : Manifest.t);
        Dict_file.persist w.db.strings;
        let target = table_dir w.db w.name in
        mkdir_p (Filename.dirname target);
        let old =
          if Sys.file_exists target then begin
            incr tmp_counter;
            let old =
              Filename.concat
                (Filename.concat w.db.path ".tmp")
                (Printf.sprintf "old.%d.%d" (Unix.getpid ()) !tmp_counter)
            in
            Unix.rename target old;
            Some old
          end
          else None
        in
        (try Unix.rename w.tmp target
         with e ->
           Option.iter (fun old -> Unix.rename old target) old;
           raise e);
        w.state <- `Committed;
        Option.iter remove_tree old)
end

let materialize ?row_group_size ?(unique = Exprs.[]) db name (q : Logical.t) =
  let schema = q.schema in
  let columns =
    Array.to_list (Array.map (fun (e : Schema.entry) -> (e.name, e.ty)) schema)
  in
  List.iteri
    (fun i (n, _) ->
      if
        List.exists
          (fun (n', _) -> String.equal n n')
          (List.filteri (fun j _ -> j < i) columns)
      then
        Error.fail
          "Db.materialize %s: several output columns are named %s; rename with \
           Q.select ... as_"
          name n)
    columns;
  let extra_unique =
    match Exprs.to_list unique with
    | [] -> []
    | ks ->
        [
          List.map
            (fun (Expr.Any e) ->
              Schema.resolve ~context:("Db.materialize " ^ name) schema e)
            ks;
        ]
  in
  let p = Physical.plan q in
  (* The planner's unique keys are verified when that is a comparison of neighbouring
     rows; one outside the sort order is trusted (verifying it kept every key of the
     table in the OCaml heap: France's 57 million polygons, or 17 million lines).
     Caller-declared [~unique] keys are always verified while writing. *)
  let sorted_by = Physical.sorted_by_positions p in
  let checked, trusted_unique =
    List.partition
      (Engine_storage.Order_check.checked_in_order ~sorted_by)
      (Physical.unique_positions p)
  in
  let checked =
    List.fold_left
      (fun acc k ->
        if List.exists (List.equal Int.equal k) acc then acc else k :: acc)
      checked extra_unique
  in
  let trusted_unique =
    List.filter
      (fun k -> not (List.exists (List.equal Int.equal k) checked))
      trusted_unique
  in
  let w =
    Writer.create_columns ?row_group_size ~trusted_unique ~sorted_by
      ~unique:checked db name columns
  in
  Table_file.set_budget w.Writer.file ~available:Engine_exec.Budget.available
    ~reserve:(Engine_exec.Budget.force ~site:"table writer")
    ~release:Engine_exec.Budget.release;
  let push (b : Batch.t) =
    let b = Engine_exec.Keys.compact b in
    Writer.add_columns w b.columns
  in
  (try Engine_exec.Exec.run p { push; finish = ignore }
   with e ->
     Writer.abort w;
     raise e);
  Writer.commit w

(* ---- Information ---- *)

type column_info = { name : string; ty : string; bytes : int }

type info = {
  rows : int;
  row_groups : int;
  row_group_size : int;
  columns : column_info list;
  sorted_by : string list;
  unique : string list list;
  bytes : int;
}

let info db name =
  let dir = table_dir db name in
  if not (is_table dir) then fail "%s: no table %s" db.path name;
  let m = Manifest.read dir in
  let sizes = Table_file.column_bytes dir m in
  let names = List.map (fun p -> fst (List.nth m.columns p)) in
  {
    rows = m.rows;
    row_groups = m.row_groups;
    row_group_size = m.row_group_size;
    columns =
      List.map2
        (fun (name, Type.Any ty) bytes ->
          { name; ty = Type.to_string ty; bytes })
        m.columns sizes;
    sorted_by = names m.sorted_by;
    unique = List.map names m.unique;
    bytes =
      List.fold_left ( + ) 0 sizes
      + (Unix.stat (Filename.concat dir Manifest.file_name)).st_size;
  }

let dictionary_info db =
  (Dict_file.persisted db.strings, Dict_file.bytes db.strings)
