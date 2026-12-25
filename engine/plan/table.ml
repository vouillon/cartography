type decl = Decl : 'a Expr.column_ref -> decl

type def = {
  def_id : Expr.table_id;
  mutable decls : decl list (* in reverse *);
}

type zone = Unknown | No_value | Range of int64 * int64

type data =
  | Columns of Column.any array
  | Chunks of {
      starts : int array;
          (** [count + 1] row offsets: chunk [i] is rows [starts.(i)] to
              [starts.(i+1) - 1]. *)
      read : int -> int list -> Column.any array;
      zone : int -> int -> zone;
      advise : int -> int list -> unit;
    }

type t = {
  id : Expr.table_id;
  schema : (string * Type.any) array;
  data : data;
  length : int;
  sorted_by : int list;
  unique : int list list;
  dict : Dict.t option;
  scratch : string option;
  release_fn : (unit -> unit) option;
}

let next_id = ref 0

let fresh_id table =
  incr next_id;
  { Expr.id = !next_id; table }

let define name = { def_id = fresh_id name; decls = [] }
let def_name def = def.def_id.table
let def_id def = def.def_id

let declared def =
  List.rev_map (fun (Decl c) -> (c.Expr.name, Type.Any c.ty)) def.decls

let check_name ~what name =
  if String.equal name "" then Error.fail "%s: empty column name" what;
  if String.contains name '.' then
    Error.fail "%s: column name %S contains a dot (reserved for alias.name)"
      what name

let column def ty name =
  check_name ~what:("table " ^ def.def_id.table) name;
  if List.exists (fun (Decl c) -> String.equal c.name name) def.decls then
    Error.fail "table %s: column %s declared twice" def.def_id.table name;
  let c =
    { Expr.table = def.def_id; name; ty; index = List.length def.decls }
  in
  def.decls <- Decl c :: def.decls;
  Expr.Column c

let int def = column def Type.Int
let float def = column def Type.Float
let bool def = column def Type.Bool
let string def = column def Type.String
let list def ty = column def (Type.List ty)

type values = Values : 'a Expr.column_ref * 'a Column.t -> values

let descriptor ~what (e : 'a Expr.t) : 'a Expr.column_ref =
  match e with
  | Expr.Column c -> c
  | _ -> Error.fail "%s: %s is not a column descriptor" what (Expr.describe e)

let values e l =
  let c = descriptor ~what:"Table.values" e in
  Values (c, Column.of_list c.ty l)

let values_opt e l =
  let c = descriptor ~what:"Table.values_opt" e in
  Values (c, Column.of_options c.ty l)

let of_column e col =
  let c = descriptor ~what:"Table.of_column" e in
  Values (c, col)

(* The columns of an in-memory table. *)
let columns_of t =
  match t.data with
  | Columns c -> c
  | Chunks _ -> invalid_arg "Table: not in memory"

(* Row [i] restricted to some columns, for error messages. *)
let show_row t keys i =
  "("
  ^ String.concat ", "
      (List.map
         (fun k ->
           let (Column.Any c) = (columns_of t).(k) in
           fst t.schema.(k) ^ "=" ^ Value.to_string (Column.value c i))
         keys)
  ^ ")"

let compare_rows t keys i j =
  let rec go = function
    | [] -> 0
    | k :: ks ->
        let (Column.Any c) = (columns_of t).(k) in
        let r = Column.compare_at c i c j in
        if r <> 0 then r else go ks
  in
  go keys

let key_names t keys =
  String.concat ", " (List.map (fun k -> fst t.schema.(k)) keys)

let verify_sorted t =
  for i = 1 to t.length - 1 do
    if compare_rows t t.sorted_by (i - 1) i > 0 then
      Error.fail
        "table %s is declared sorted by (%s), but row %d %s comes before row \
         %d %s"
        t.id.table (key_names t t.sorted_by) (i - 1)
        (show_row t t.sorted_by (i - 1))
        i (show_row t t.sorted_by i)
  done

(* With the engine's order, so that the declaration means what operators
   assume (e.g. NaN equals NaN, nulls equal each other). *)
let verify_unique t key =
  let rows = Array.init t.length Fun.id in
  Array.stable_sort (compare_rows t key) rows;
  for k = 1 to t.length - 1 do
    let i = rows.(k - 1) and j = rows.(k) in
    if compare_rows t key i j = 0 then
      if List.is_empty key then
        Error.fail
          "table %s has at most one row (unique on the empty key), but has %d"
          t.id.table t.length
      else
        Error.fail
          "table %s is declared unique on (%s), but rows %d and %d are both %s"
          t.id.table (key_names t key) i j (show_row t key j)
  done

let key_positions ~what def (keys : Exprs.t) =
  List.map
    (fun (Expr.Any e) ->
      let c = descriptor ~what e in
      if c.table.id <> def.def_id.id then
        Error.fail "%s: %s is not a column of table %s" what (Expr.describe e)
          def.def_id.table;
      let rec index i = function
        | [] -> assert false
        | Decl d :: r ->
            if String.equal d.name c.name then i else index (i + 1) r
      in
      index 0 (List.rev def.decls))
    (Exprs.to_list keys)

let bind ~what def values =
  let table = def.def_id.table in
  let decls = List.rev def.decls in
  List.iter
    (fun (Values (c, _)) ->
      if c.table.id <> def.def_id.id then
        Error.fail "%s %s: values given for %s.%s" what table c.table.table
          c.name)
    values;
  let column (Decl d) =
    match
      List.filter (fun (Values (c, _)) -> String.equal c.name d.name) values
    with
    | [ Values (_, col) ] -> (d.name, Column.Any col)
    | [] -> Error.fail "%s %s: no values for column %s" what table d.name
    | _ ->
        Error.fail "%s %s: values for column %s given twice" what table d.name
  in
  let columns = Array.of_list (List.map column decls) in
  (if Array.length columns > 0 then
     let _, Column.Any c0 = columns.(0) in
     Array.iter
       (fun (name, Column.Any c) ->
         if Column.length c <> Column.length c0 then
           Error.fail "%s %s: column %s has %d values, column %s has %d" what
             table name (Column.length c)
             (fst columns.(0))
             (Column.length c0))
       columns);
  Array.map snd columns

let schema_of_def def = Array.of_list (declared def)

let build ?chunk_rows ?(sorted_by = Exprs.[]) ?(unique = Exprs.[]) def values =
  let table = def.def_id.table in
  let columns = bind ~what:"Table.build" def values in
  let length =
    if Array.length columns = 0 then 0
    else
      let (Column.Any c) = columns.(0) in
      Column.length c
  in
  let sorted_by =
    key_positions def ~what:("Table.build " ^ table ^ " ~sorted_by") sorted_by
  in
  let unique =
    match
      key_positions def ~what:("Table.build " ^ table ^ " ~unique") unique
    with
    | [] -> []
    | key -> [ key ]
  in
  let data =
    match chunk_rows with
    | Some cr when cr > 0 && length > cr ->
        let nchunks = (length + cr - 1) / cr in
        let starts = Array.init (nchunks + 1) (fun i -> min length (i * cr)) in
        let read i cols =
          let pos = starts.(i) and len = starts.(i + 1) - starts.(i) in
          Array.of_list
            (List.map
               (fun j ->
                 let (Column.Any col) = columns.(j) in
                 Column.Any (Column.sub col ~pos ~len))
               cols)
        in
        Chunks
          {
            starts;
            read;
            zone = (fun _ _ -> Unknown);
            advise = (fun _ _ -> ());
          }
    | _ -> Columns columns
  in
  let t =
    {
      id = def.def_id;
      schema = schema_of_def def;
      data;
      length;
      sorted_by;
      unique;
      dict = None;
      scratch = None;
      release_fn = None;
    }
  in
  verify_sorted t;
  List.iter (verify_unique t) unique;
  t

let of_columns def columns ~sorted_by ~unique =
  let length =
    if Array.length columns = 0 then 0
    else
      let (Column.Any c) = columns.(0) in
      Column.length c
  in
  {
    id = def.def_id;
    schema = schema_of_def def;
    data = Columns columns;
    length;
    sorted_by;
    unique;
    dict = None;
    scratch = None;
    release_fn = None;
  }

let make ?(sorted_by = []) ?(unique = []) ~name columns =
  let schema =
    Array.of_list
      (List.map (fun (n, Column.Any c) -> (n, Type.Any (Column.ty c))) columns)
  in
  let columns = Array.of_list (List.map snd columns) in
  let length =
    if Array.length columns = 0 then 0
    else
      let (Column.Any c) = columns.(0) in
      Column.length c
  in
  {
    id = fresh_id name;
    schema;
    data = Columns columns;
    length;
    sorted_by;
    unique;
    dict = None;
    scratch = None;
    release_fn = None;
  }

let chunked def ~length ~chunk_rows ~read ?(zone = fun _ _ -> Unknown)
    ?(advise = fun _ _ -> ()) ?dict ?scratch ?release ~sorted_by ~unique () =
  if chunk_rows < 1 then invalid_arg "Table.chunked: chunk_rows";
  let count = (length + chunk_rows - 1) / chunk_rows in
  let starts = Array.init (count + 1) (fun i -> min length (i * chunk_rows)) in
  {
    id = def.def_id;
    schema = schema_of_def def;
    data = Chunks { starts; read; zone; advise };
    length;
    sorted_by;
    unique;
    dict;
    scratch;
    release_fn = release;
  }

let define_like name columns =
  let def = define name in
  List.iter
    (fun (n, Type.Any ty) -> ignore (column def ty n : _ Expr.t))
    columns;
  def

let name t = t.id.table
let id t = t.id
let length t = t.length
let column_names t = Array.to_list (Array.map fst t.schema)
let schema t = t.schema
let sorted_by t = t.sorted_by
let unique t = t.unique
let dict t = t.dict
let scratch t = t.scratch
let release t = match t.release_fn with Some f -> f () | None -> ()

(* Chunk boundaries, reader and zones, of any table (an in-memory one is a single
   chunk, without zones). *)
let chunk_view t =
  match t.data with
  | Chunks { starts; read; zone; _ } -> (starts, read, zone)
  | Columns c ->
      ( (if t.length = 0 then [| 0 |] else [| 0; t.length |]),
        (fun _ columns -> Array.of_list (List.map (fun j -> c.(j)) columns)),
        fun _ _ -> Unknown )

let chunk_count t =
  let starts, _, _ = chunk_view t in
  Array.length starts - 1

let chunk_start t i =
  let starts, _, _ = chunk_view t in
  starts.(i)

let zone t ~chunk ~column =
  let _, _, zone = chunk_view t in
  zone chunk column

let read_chunk ?columns t i =
  let all = List.init (Array.length t.schema) Fun.id in
  let starts, read, _ = chunk_view t in
  if i < 0 || i >= Array.length starts - 1 then invalid_arg "Table.read_chunk";
  read i (Option.value columns ~default:all)

let advise_chunk ?columns t i =
  match t.data with
  | Columns _ -> ()
  | Chunks { starts; advise; _ } ->
      if i >= 0 && i < Array.length starts - 1 then
        let columns =
          match columns with
          | Some cols -> cols
          | None -> List.init (Array.length t.schema) Fun.id
        in
        advise i columns

(* The chunk holding row [row] (a row of the table). *)
let chunk_of_row (starts : int array) (row : int) =
  let lo = ref 0 and hi = ref (Array.length starts - 2) in
  while !lo < !hi do
    let mid = (!lo + !hi + 1) / 2 in
    if Array.unsafe_get starts mid <= row then lo := mid else hi := mid - 1
  done;
  !lo

let iter_chunks ?columns ?(keep = fun _ -> true) t f =
  let all = List.init (Array.length t.schema) Fun.id in
  let columns = Option.value columns ~default:all in
  let starts, read, _ = chunk_view t in
  for i = 0 to Array.length starts - 2 do
    if keep i then f (read i columns)
  done

let slice t ranges =
  let starts, read, zone = chunk_view t in
  (* Pieces [(chunk, pos, len)] (positions within the chunk), in row order. *)
  let pieces = ref [] and previous = ref 0 in
  List.iter
    (fun (a, b) ->
      if a < !previous || b < a || b > t.length then
        invalid_arg
          (Printf.sprintf
             "Table.slice %s: range [%d, %d) is not increasing, disjoint and \
              within the %d rows"
             t.id.table a b t.length);
      previous := b;
      (* Split at chunk boundaries. *)
      let rec split a =
        if a < b then begin
          let c = chunk_of_row starts a in
          let stop = min b starts.(c + 1) in
          pieces := (c, a - starts.(c), stop - a) :: !pieces;
          split stop
        end
      in
      split a)
    ranges;
  (* One chunk of the slice per chunk of [t] touched. *)
  let groups =
    List.fold_left
      (fun acc (c, pos, len) ->
        match acc with
        | (c', l) :: rest when c' = c -> (c, (pos, len) :: l) :: rest
        | _ -> (c, [ (pos, len) ]) :: acc)
      [] (List.rev !pieces)
    |> List.rev_map (fun (c, l) -> (c, Array.of_list (List.rev l)))
    |> Array.of_list
  in
  let n = Array.length groups in
  let new_starts = Array.make (n + 1) 0 in
  Array.iteri
    (fun k (_, l) ->
      new_starts.(k + 1) <-
        new_starts.(k) + Array.fold_left (fun s (_, len) -> s + len) 0 l)
    groups;
  let read k columns =
    let c, l = groups.(k) in
    let full = read c columns in
    let chunk_len = starts.(c + 1) - starts.(c) in
    match l with
    | [| (0, len) |] when len = chunk_len -> full
    | [| (pos, len) |] ->
        Array.map
          (fun (Column.Any col) -> Column.Any (Column.sub col ~pos ~len))
          full
    | _ ->
        let rows =
          Array.concat
            (Array.to_list
               (Array.map (fun (pos, len) -> Array.init len (( + ) pos)) l))
        in
        Array.map
          (fun (Column.Any col) ->
            Column.Any (Column.gather_unchecked ~missing:false col rows))
          full
  in
  {
    t with
    data =
      Chunks
        {
          starts = new_starts;
          read;
          zone = (fun k j -> zone (fst groups.(k)) j);
          advise = (fun k cols -> advise_chunk ~columns:cols t (fst groups.(k)));
        };
    length = new_starts.(n);
  }

let with_int8_column t ~name (vals : Engine_buffer.uint8s) ~decode ?keep () =
  if Bigarray.Array1.dim vals <> t.length then
    invalid_arg
      (Printf.sprintf "Table.with_int8_column %s: %d values for %d rows"
         t.id.table (Bigarray.Array1.dim vals) t.length);
  check_name ~what:("table " ^ t.id.table) name;
  if Array.exists (fun (n, _) -> String.equal n name) t.schema then
    Error.fail "table %s: column %s already exists" t.id.table name;
  let new_idx = Array.length t.schema in
  let col_expr =
    Expr.Column { Expr.table = t.id; name; ty = Type.Int; index = new_idx }
  in
  let starts, base_read, base_zone = chunk_view t in
  let nc = Array.length starts - 1 in
  let groups_rev = ref [] in
  (match keep with
  | None ->
      for c = 0 to nc - 1 do
        let len = starts.(c + 1) - starts.(c) in
        if len > 0 then groups_rev := (c, None, len) :: !groups_rev
      done
  | Some pred ->
      for c = 0 to nc - 1 do
        let c0 = starts.(c) and c1 = starts.(c + 1) in
        let kept = ref 0 in
        for r = c0 to c1 - 1 do
          if pred (decode (Bigarray.Array1.unsafe_get vals r)) then incr kept
        done;
        let k = !kept in
        if k > 0 then
          if k = c1 - c0 then groups_rev := (c, None, k) :: !groups_rev
          else groups_rev := (c, Some k, k) :: !groups_rev
      done);
  let groups = Array.of_list (List.rev !groups_rev) in
  let n = Array.length groups in
  let new_starts = Array.make (n + 1) 0 in
  for k = 0 to n - 1 do
    let _, _, len = groups.(k) in
    new_starts.(k + 1) <- new_starts.(k) + len
  done;
  let read k columns =
    let c, kept_opt, len = groups.(k) in
    let c0 = starts.(c) and c1 = starts.(c + 1) in
    let base_cols = List.filter (fun j -> j <> new_idx) columns in
    let need_new = List.exists (fun j -> j = new_idx) columns in
    let base_data =
      if List.is_empty base_cols then [||] else base_read c base_cols
    in
    let base_data, new_col =
      match (kept_opt, keep) with
      | None, _ ->
          let nc_opt =
            if not need_new then None
            else begin
              let buf = Engine_buffer.create Engine_buffer.int32 len in
              for i = 0 to len - 1 do
                Bigarray.Array1.unsafe_set buf i
                  (Int32.of_int
                     (decode (Bigarray.Array1.unsafe_get vals (c0 + i))))
              done;
              Some (Column.Any (Column.of_ints32 buf))
            end
          in
          (base_data, nc_opt)
      | Some kept, Some pred ->
          let rows = Array.make kept 0 in
          let new_buf =
            if need_new then
              Some (Engine_buffer.create Engine_buffer.int32 kept)
            else None
          in
          let w = ref 0 in
          for i = 0 to c1 - c0 - 1 do
            let v = decode (Bigarray.Array1.unsafe_get vals (c0 + i)) in
            if pred v then begin
              let p = !w in
              Array.unsafe_set rows p i;
              (match new_buf with
              | Some b -> Bigarray.Array1.unsafe_set b p (Int32.of_int v)
              | None -> ());
              w := p + 1
            end
          done;
          let gathered =
            Array.map
              (fun (Column.Any col) ->
                Column.Any (Column.gather_unchecked ~missing:false col rows))
              base_data
          in
          let nc_opt =
            Option.map (fun b -> Column.Any (Column.of_ints32 b)) new_buf
          in
          (gathered, nc_opt)
      | Some _, None -> assert false
    in
    let bi = ref 0 in
    Array.of_list
      (List.map
         (fun j ->
           if j = new_idx then Option.get new_col
           else begin
             let col = base_data.(!bi) in
             incr bi;
             col
           end)
         columns)
  in
  let zone k j =
    if j = new_idx then Unknown
    else
      let c, _, _ = groups.(k) in
      base_zone c j
  in
  ( {
      t with
      schema = Array.append t.schema [| (name, Type.Any Type.Int) |];
      data =
        Chunks
          {
            starts = new_starts;
            read;
            zone;
            advise =
              (fun k cols ->
                let c, _, _ = groups.(k) in
                let base_cols = List.filter (fun j -> j <> new_idx) cols in
                if not (List.is_empty base_cols) then
                  advise_chunk ~columns:base_cols t c);
          };
      length = new_starts.(n);
    },
    col_expr )

exception Enough

(* The first [max] rows (all if [None]), as values. *)
let first_rows ?max t =
  let max = Option.value max ~default:t.length in
  let rows = ref [] and n = ref 0 in
  (try
     iter_chunks t (fun columns ->
         let len =
           if Array.length columns = 0 then 0
           else
             let (Column.Any c) = columns.(0) in
             Column.length c
         in
         for i = 0 to len - 1 do
           if !n >= max then raise Enough;
           rows :=
             Array.to_list
               (Array.map (fun (Column.Any c) -> Column.value c i) columns)
             :: !rows;
           incr n
         done;
         if !n >= max then raise Enough)
   with Enough -> ());
  List.rev !rows

let to_rows t = first_rows t

let format ~header ?(total = 0) rows =
  let widths =
    List.fold_left
      (fun ws row -> List.map2 (fun w s -> max w (String.length s)) ws row)
      (List.map String.length header)
      rows
  in
  let line cells =
    let padded =
      List.map2
        (fun w s -> s ^ String.make (w - String.length s) ' ')
        widths cells
    in
    let l = String.concat " | " padded in
    (* No trailing blanks. *)
    let n = ref (String.length l) in
    while !n > 0 && Char.equal l.[!n - 1] ' ' do
      decr n
    done;
    String.sub l 0 !n
  in
  let sep =
    String.concat "-+-" (List.map (fun w -> String.make w '-') widths)
  in
  let more =
    if total > List.length rows then [ Printf.sprintf "... (%d rows)" total ]
    else []
  in
  String.concat "\n" ((line header :: sep :: List.map line rows) @ more) ^ "\n"

let to_string ?max_rows t =
  let rows =
    first_rows ?max:max_rows t |> List.map (List.map Value.to_string)
  in
  format ~header:(column_names t) ~total:t.length rows
