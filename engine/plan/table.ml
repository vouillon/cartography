type decl = Decl : 'a Expr.column_ref -> decl
type def = { def_id : Expr.table_id; mutable decls : decl list (* in reverse *) }

type data =
  | Columns of Column.any array
  | Chunks of { count : int; read : int -> int list -> Column.any array }

type t = {
  id : Expr.table_id;
  schema : (string * Type.any) array;
  data : data;
  length : int;
  sorted_by : int list;
  unique : int list list;
}

let next_id = ref 0

let fresh_id table =
  incr next_id;
  { Expr.id = !next_id; table }

let define name = { def_id = fresh_id name; decls = [] }
let def_name def = def.def_id.table
let def_id def = def.def_id
let declared def = List.rev_map (fun (Decl c) -> (c.Expr.name, Type.Any c.ty)) def.decls

let check_name ~what name =
  if name = "" then Error.fail "%s: empty column name" what;
  if String.contains name '.' then
    Error.fail "%s: column name %S contains a dot (reserved for alias.name)" what name

let column def ty name =
  check_name ~what:("table " ^ def.def_id.table) name;
  if List.exists (fun (Decl c) -> c.name = name) def.decls then
    Error.fail "table %s: column %s declared twice" def.def_id.table name;
  let c = { Expr.table = def.def_id; name; ty } in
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
  match t.data with Columns c -> c | Chunks _ -> invalid_arg "Table: not in memory"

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

let key_names t keys = String.concat ", " (List.map (fun k -> fst t.schema.(k)) keys)

let verify_sorted t =
  for i = 1 to t.length - 1 do
    if compare_rows t t.sorted_by (i - 1) i > 0 then
      Error.fail
        "table %s is declared sorted by (%s), but row %d %s comes before row %d %s"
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
      Error.fail "table %s is declared unique on (%s), but rows %d and %d are both %s"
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
        | Decl d :: r -> if d.name = c.name then i else index (i + 1) r
      in
      index 0 (List.rev def.decls))
    (Exprs.to_list keys)

let bind ~what def values =
  let table = def.def_id.table in
  let decls = List.rev def.decls in
  List.iter
    (fun (Values (c, _)) ->
      if c.table.id <> def.def_id.id then
        Error.fail "%s %s: values given for %s.%s" what table c.table.table c.name)
    values;
  let column (Decl d) =
    match List.filter (fun (Values (c, _)) -> c.name = d.name) values with
    | [ Values (_, col) ] -> (d.name, Column.Any col)
    | [] -> Error.fail "%s %s: no values for column %s" what table d.name
    | _ -> Error.fail "%s %s: values for column %s given twice" what table d.name
  in
  let columns = Array.of_list (List.map column decls) in
  (if Array.length columns > 0 then
     let _, Column.Any c0 = columns.(0) in
     Array.iter
       (fun (name, Column.Any c) ->
         if Column.length c <> Column.length c0 then
           Error.fail "%s %s: column %s has %d values, column %s has %d" what table name
             (Column.length c)
             (fst columns.(0))
             (Column.length c0))
       columns);
  Array.map snd columns

let schema_of_def def = Array.of_list (declared def)

let build ?(sorted_by = Exprs.[]) ?(unique = Exprs.[]) def values =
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
    match key_positions def ~what:("Table.build " ^ table ^ " ~unique") unique with
    | [] -> []
    | key -> [ key ]
  in
  let t =
    {
      id = def.def_id;
      schema = schema_of_def def;
      data = Columns columns;
      length;
      sorted_by;
      unique;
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
  { id = def.def_id; schema = schema_of_def def; data = Columns columns; length; sorted_by; unique }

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
  }

let chunked def ~length ~chunks ~read ~sorted_by ~unique =
  {
    id = def.def_id;
    schema = schema_of_def def;
    data = Chunks { count = chunks; read };
    length;
    sorted_by;
    unique;
  }

let define_like name columns =
  let def = define name in
  List.iter (fun (n, Type.Any ty) -> ignore (column def ty n : _ Expr.t)) columns;
  def

let name t = t.id.table
let id t = t.id
let length t = t.length
let column_names t = Array.to_list (Array.map fst t.schema)
let schema t = t.schema
let sorted_by t = t.sorted_by
let unique t = t.unique

let iter_chunks ?columns t f =
  let all = List.init (Array.length t.schema) Fun.id in
  let columns = Option.value columns ~default:all in
  match t.data with
  | Columns c -> f (Array.of_list (List.map (fun j -> c.(j)) columns))
  | Chunks { count; read } ->
      for i = 0 to count - 1 do
        f (read i columns)
      done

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
             Array.to_list (Array.map (fun (Column.Any c) -> Column.value c i) columns)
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
      List.map2 (fun w s -> s ^ String.make (w - String.length s) ' ') widths cells
    in
    let l = String.concat " | " padded in
    (* No trailing blanks. *)
    let n = ref (String.length l) in
    while !n > 0 && l.[!n - 1] = ' ' do
      decr n
    done;
    String.sub l 0 !n
  in
  let sep = String.concat "-+-" (List.map (fun w -> String.make w '-') widths) in
  let more =
    if total > List.length rows then [ Printf.sprintf "... (%d rows)" total ] else []
  in
  String.concat "\n" ((line header :: sep :: List.map line rows) @ more) ^ "\n"

let to_string ?max_rows t =
  let rows = first_rows ?max:max_rows t |> List.map (List.map Value.to_string) in
  format ~header:(column_names t) ~total:t.length rows
