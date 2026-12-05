(* Rows [pos, pos + len) of [column], or the selected rows of [batch]. *)
type 'a t = { column : 'a Column.t; batch : Batch.t option; pos : int; len : int }
type any = Any : 'a t -> any

let of_column column = { column; batch = None; pos = 0; len = Column.length column }

let of_range column ~pos ~len =
  if pos < 0 || len < 0 || pos + len > Column.length column then
    invalid_arg "Slice.of_range";
  { column; batch = None; pos; len }

let of_batch b column = { column; batch = Some b; pos = 0; len = Batch.rows b }
let ty s = Column.ty s.column
let length s = s.len

let physical s k =
  if k < 0 || k >= s.len then invalid_arg "Slice: index out of bounds";
  match s.batch with None -> s.pos + k | Some b -> Batch.row b k

let is_null s k = Column.is_null s.column (physical s k)
let get_opt s k = Column.get_opt s.column (physical s k)

let get s k =
  match get_opt s k with Some v -> v | None -> invalid_arg "Slice.get: null value"

let get_int_array_opt (s : int list t) k =
  let i = physical s k in
  if Column.is_null s.column i then None else Some (Column.get_int_array s.column i)

let get_int_array (s : int list t) k =
  let i = physical s k in
  if Column.is_null s.column i then invalid_arg "Slice.get_int_array: null value"
  else Column.get_int_array s.column i

let list_length (s : 'a list t) k =
  let i = physical s k in
  if Column.is_null s.column i then invalid_arg "Slice.list_length: null value"
  else Column.list_length s.column i

let int_list_min_max_opt (s : int list t) k =
  Column.int_list_min_max_opt s.column (physical s k)

let to_list s = List.init (length s) (get s)
