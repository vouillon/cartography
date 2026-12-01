type decl = Decl : 'a Expr.column_ref -> decl
type def = { def_id : Expr.table_id; mutable decls : decl list (* in reverse *) }

type t = {
  id : Expr.table_id;
  columns : (string * Column.any) array;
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

(* Row [i] restricted to some columns, for error messages. *)
let show_row t keys i =
  "("
  ^ String.concat ", "
      (List.map
         (fun k ->
           let name, Column.Any c = t.columns.(k) in
           name ^ "=" ^ Value.to_string (Column.value c i))
         keys)
  ^ ")"

let compare_rows t keys i j =
  let rec go = function
    | [] -> 0
    | k :: ks ->
        let _, Column.Any c = t.columns.(k) in
        let r = Column.compare_at c i c j in
        if r <> 0 then r else go ks
  in
  go keys

let key_names t keys = String.concat ", " (List.map (fun k -> fst t.columns.(k)) keys)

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

let positions def ~what (keys : Exprs.t) =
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

let build ?(sorted_by = Exprs.[]) ?(unique = Exprs.[]) def values =
  let table = def.def_id.table in
  let decls = List.rev def.decls in
  List.iter
    (fun (Values (c, _)) ->
      if c.table.id <> def.def_id.id then
        Error.fail "Table.build %s: values given for %s.%s" table c.table.table c.name)
    values;
  let column (Decl d) =
    match List.filter (fun (Values (c, _)) -> c.name = d.name) values with
    | [ Values (_, col) ] -> (d.name, Column.Any col)
    | [] -> Error.fail "Table.build %s: no values for column %s" table d.name
    | _ -> Error.fail "Table.build %s: values for column %s given twice" table d.name
  in
  let columns = Array.of_list (List.map column decls) in
  let length =
    if Array.length columns = 0 then 0
    else
      let _, Column.Any c = columns.(0) in
      Column.length c
  in
  Array.iter
    (fun (name, Column.Any c) ->
      if Column.length c <> length then
        Error.fail "Table.build %s: column %s has %d values, column %s has %d" table name
          (Column.length c)
          (fst columns.(0))
          length)
    columns;
  let sorted_by =
    positions def ~what:("Table.build " ^ table ^ " ~sorted_by") sorted_by
  in
  let unique =
    match positions def ~what:("Table.build " ^ table ^ " ~unique") unique with
    | [] -> []
    | key -> [ key ]
  in
  let t = { id = def.def_id; columns; length; sorted_by; unique } in
  verify_sorted t;
  List.iter (verify_unique t) unique;
  t

let make ~name columns =
  let columns = Array.of_list columns in
  let length =
    if Array.length columns = 0 then 0
    else
      let _, Column.Any c = columns.(0) in
      Column.length c
  in
  { id = fresh_id name; columns; length; sorted_by = []; unique = [] }

let name t = t.id.table
let id t = t.id
let length t = t.length
let column_names t = Array.to_list (Array.map fst t.columns)
let columns t = t.columns
let sorted_by t = t.sorted_by
let unique t = t.unique

let to_rows t =
  List.init t.length (fun i ->
      Array.to_list (Array.map (fun (_, Column.Any c) -> Column.value c i) t.columns))

let to_string ?max_rows t =
  let shown = match max_rows with Some m -> min m t.length | None -> t.length in
  let header = column_names t in
  let rows =
    List.filteri (fun i _ -> i < shown) (to_rows t) |> List.map (List.map Value.to_string)
  in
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
    if shown < t.length then [ Printf.sprintf "... (%d rows)" t.length ] else []
  in
  String.concat "\n" ((line header :: sep :: List.map line rows) @ more) ^ "\n"
