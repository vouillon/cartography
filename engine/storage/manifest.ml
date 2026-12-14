module String_tbl = Hashtbl.Make (String)

let fail = Storage_error.fail

type t = {
  rows : int;
  row_group_size : int;
  row_groups : int;
  dictionary : int;
  columns : (string * Type.any) list;
  sorted_by : int list;
  unique : int list list;
}

let version = 1
let file_name = "manifest"
let column_file i = string_of_int i ^ ".col"

let to_string m =
  let b = Buffer.create 256 in
  let line fmt = Printf.bprintf b (fmt ^^ "\n") in
  let names ps =
    String.concat " "
      (List.map (fun p -> Printf.sprintf "%S" (fst (List.nth m.columns p))) ps)
  in
  line "osm-ng table %d" version;
  line "rows %d" m.rows;
  line "row_group_size %d" m.row_group_size;
  line "row_groups %d" m.row_groups;
  line "dictionary %d" m.dictionary;
  List.iter
    (fun (name, Type.Any ty) -> line "column %S %s" name (Type.to_string ty))
    m.columns;
  if not (List.is_empty m.sorted_by) then
    line "sorted_by %s" (names m.sorted_by);
  (* An empty key: at most one row. *)
  List.iter
    (fun u ->
      if List.is_empty u then line "unique" else line "unique %s" (names u))
    m.unique;
  line "end";
  Buffer.contents b

(* Tokens: bare words, or OCaml string literals. *)
let tokens line =
  let n = String.length line in
  let rec go i acc =
    if i >= n then List.rev acc
    else if Char.equal line.[i] ' ' then go (i + 1) acc
    else if Char.equal line.[i] '"' then
      let s, len =
        try
          Scanf.sscanf
            (String.sub line i (n - i))
            "%S%n"
            (fun s len -> (s, len))
        with Scanf.Scan_failure _ | End_of_file | Failure _ ->
          fail "bad string literal"
      in
      go (i + len) (`Name s :: acc)
    else
      let j =
        match String.index_from_opt line i ' ' with Some j -> j | None -> n
      in
      go j (`Word (String.sub line i (j - i)) :: acc)
  in
  go 0 []

let rec type_of = function
  | [ `Word "int" ] -> Type.Any Type.Int
  | [ `Word "float" ] -> Type.Any Type.Float
  | [ `Word "bool" ] -> Type.Any Type.Bool
  | [ `Word "string" ] -> Type.Any Type.String
  | l -> (
      match List.rev l with
      | `Word "list" :: (_ :: _ as rest) ->
          let (Type.Any t) = type_of (List.rev rest) in
          Type.Any (Type.List t)
      | _ -> fail "bad type")

let of_string text =
  let lines = String.split_on_char '\n' text in
  let lines = List.filter (fun l -> not (String.equal l "")) lines in
  let int_of s =
    match int_of_string_opt s with
    | Some n when n >= 0 -> n
    | _ -> fail "bad number %S" s
  in
  let fields = String_tbl.create 8 in
  let columns = ref [] and sorted = ref None and unique = ref [] in
  let header = ref false and ended = ref false in
  List.iteri
    (fun i line ->
      try
        match tokens line with
        | [ `Word "osm-ng"; `Word "table"; `Word v ] ->
            if i <> 0 then fail "header not on the first line";
            if int_of v <> version then
              fail "format version %s, expected %d" v version;
            header := true
        | _ when not !header -> fail "not a table manifest"
        | _ when !ended -> fail "text after the end line"
        | [ `Word "end" ] -> ended := true
        | [
         `Word (("rows" | "row_group_size" | "row_groups" | "dictionary") as k);
         `Word v;
        ] ->
            if String_tbl.mem fields k then fail "%s given twice" k;
            String_tbl.replace fields k (int_of v)
        | `Word "column" :: `Name name :: ty ->
            columns := (name, type_of ty) :: !columns
        | `Word "sorted_by" :: names ->
            if Option.is_some !sorted then fail "sorted_by given twice";
            sorted := Some names
        | `Word "unique" :: names -> unique := names :: !unique
        | _ -> fail "unexpected line"
      with Storage_error.Error msg ->
        fail "manifest line %d: %s: %S" (i + 1) msg line)
    lines;
  if not !header then fail "empty manifest";
  if not !ended then fail "truncated manifest (no end line)";
  let field k =
    match String_tbl.find_opt fields k with
    | Some v -> v
    | None -> fail "manifest: no %s" k
  in
  let columns = List.rev !columns in
  let position = function
    | `Name n ->
        let rec go i = function
          | [] -> fail "manifest: unknown column %S in a key" n
          | (c, _) :: r -> if String.equal c n then i else go (i + 1) r
        in
        go 0 columns
    | `Word w -> fail "manifest: bad column name %s" w
  in
  let key names =
    if List.is_empty names then fail "manifest: empty key";
    List.map position names
  in
  (* A unique key may be empty: the table has at most one row (a [group_by] without
     keys). An order cannot. *)
  let unique_key names = List.map position names in
  List.iteri
    (fun i (n, _) ->
      if
        List.exists
          (fun (n', _) -> String.equal n' n)
          (List.filteri (fun j _ -> j < i) columns)
      then fail "manifest: column %S declared twice" n)
    columns;
  let m =
    {
      rows = field "rows";
      row_group_size = field "row_group_size";
      row_groups = field "row_groups";
      dictionary = field "dictionary";
      columns;
      sorted_by = (match !sorted with None -> [] | Some names -> key names);
      unique = List.rev_map unique_key !unique;
    }
  in
  if m.row_group_size < 1 then fail "manifest: row_group_size must be positive";
  if List.exists List.is_empty m.unique && m.rows > 1 then
    fail
      "manifest: %d rows, but declared unique on the empty key (at most one \
       row)"
      m.rows;
  if m.row_groups <> (m.rows + m.row_group_size - 1) / m.row_group_size then
    fail "manifest: %d row groups for %d rows of %d" m.row_groups m.rows
      m.row_group_size;
  m

let read dir =
  let path = Filename.concat dir file_name in
  let text =
    try In_channel.with_open_bin path In_channel.input_all
    with Sys_error msg -> fail "%s" msg
  in
  try of_string text with Storage_error.Error msg -> fail "%s: %s" path msg

let write dir m =
  Out_channel.with_open_bin (Filename.concat dir file_name) (fun oc ->
      Out_channel.output_string oc (to_string m))
