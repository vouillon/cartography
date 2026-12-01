type 'a t = { column : 'a Column.t; batch : Batch.t option }
type any = Any : 'a t -> any

let of_column column = { column; batch = None }
let of_batch b column = { column; batch = Some b }
let ty s = Column.ty s.column

let length s =
  match s.batch with None -> Column.length s.column | Some b -> Batch.rows b

let physical s k =
  if k < 0 || k >= length s then invalid_arg "Slice: index out of bounds";
  match s.batch with None -> k | Some b -> Batch.row b k

let is_null s k = Column.is_null s.column (physical s k)
let get_opt s k = Column.get_opt s.column (physical s k)

let get s k =
  match get_opt s k with Some v -> v | None -> invalid_arg "Slice.get: null value"

let to_list s = List.init (length s) (get s)
