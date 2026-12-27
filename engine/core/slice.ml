(* Rows [pos, pos + len) of [column], or the selected rows of [batch]. *)
type 'a t = {
  column : 'a Column.t;
  batch : Batch.t option;
  pos : int;
  len : int;
}

type any = Any : 'a t -> any

let of_column column =
  { column; batch = None; pos = 0; len = Column.length column }

let of_range column ~pos ~len =
  if pos < 0 || len < 0 || pos + len > Column.length column then
    invalid_arg "Slice.of_range";
  { column; batch = None; pos; len }

let of_batch b column = { column; batch = Some b; pos = 0; len = Batch.rows b }
let ty s = Column.ty s.column
let length s = s.len
let column s = s.column

let physical s k =
  if k < 0 || k >= s.len then invalid_arg "Slice: index out of bounds";
  match s.batch with None -> s.pos + k | Some b -> Batch.row b k

let is_null s k = Column.is_null s.column (physical s k)
let get_opt s k = Column.get_opt s.column (physical s k)

let get s k =
  let i = physical s k in
  if Column.is_null s.column i then invalid_arg "Slice.get: null value"
  else Column.get s.column i

let get_int_array_opt (s : int list t) k =
  let i = physical s k in
  if Column.is_null s.column i then None
  else Some (Column.get_int_array s.column i)

let get_int_array (s : int list t) k =
  let i = physical s k in
  if Column.is_null s.column i then
    invalid_arg "Slice.get_int_array: null value"
  else Column.get_int_array s.column i

let list_length (s : 'a list t) k =
  let i = physical s k in
  if Column.is_null s.column i then invalid_arg "Slice.list_length: null value"
  else Column.list_length s.column i

let int_list_min_max_opt (s : int list t) k =
  Column.int_list_min_max_opt s.column (physical s k)

let to_list s = List.init (length s) (get s)

let append_as_list (bld : 'a list Column.Builder.t) (s : 'a t) =
  match s.batch with
  | None ->
      Column.Builder.add_list_from_column bld s.column ~pos:s.pos ~len:s.len
  | Some b -> (
      match b.Batch.selection with
      | None ->
          Column.Builder.add_list_from_column bld s.column ~pos:0 ~len:s.len
      | Some sel ->
          let n = s.len in
          let rows =
            Array.init n (fun k ->
                Int32.to_int (Bigarray.Array1.unsafe_get sel k))
          in
          Column.Builder.add_list_from_rows bld s.column rows n)

let column_and_row s k = (s.column, physical s k)

module Int = struct
  type data = I64 of Engine_buffer.int64s | I32 of Engine_buffer.int32s

  type view = {
    data : data;
    validity : Engine_buffer.uint8s option;
    sel : Engine_buffer.int32s option;
    pos : int;
  }

  let of_slice (s : int t) =
    let data =
      match Column.data s.column with
      | Column.Ints b -> I64 b
      | Column.Ints32 b -> I32 b
    in
    let sel = match s.batch with None -> None | Some b -> b.selection in
    { data; validity = Column.validity s.column; sel; pos = s.pos }

  let physical v k =
    match v.sel with
    | None -> v.pos + k
    | Some s -> Int32.to_int (Bigarray.Array1.unsafe_get s k)

  let is_null v k =
    match v.validity with
    | None -> false
    | Some b -> Bigarray.Array1.unsafe_get b (physical v k) = 0

  let get v k =
    let i = physical v k in
    match v.data with
    | I32 b -> Int32.to_int (Bigarray.Array1.unsafe_get b i)
    | I64 b -> Int64.to_int (Bigarray.Array1.unsafe_get b i)
end

module Bool = struct
  type view = {
    data : Engine_buffer.uint8s;
    validity : Engine_buffer.uint8s option;
    sel : Engine_buffer.int32s option;
    pos : int;
  }

  let of_slice (s : bool t) =
    let (Column.Bools data) = Column.data s.column in
    let sel = match s.batch with None -> None | Some b -> b.selection in
    { data; validity = Column.validity s.column; sel; pos = s.pos }

  let physical v k =
    match v.sel with
    | None -> v.pos + k
    | Some s -> Int32.to_int (Bigarray.Array1.unsafe_get s k)

  let is_null v k =
    match v.validity with
    | None -> false
    | Some b -> Bigarray.Array1.unsafe_get b (physical v k) = 0

  let get v k = Bigarray.Array1.unsafe_get v.data (physical v k) <> 0
end

module Float = struct
  type view = {
    data : Engine_buffer.float64s;
    validity : Engine_buffer.uint8s option;
    sel : Engine_buffer.int32s option;
    pos : int;
  }

  let of_slice (s : float t) =
    let (Column.Floats data) = Column.data s.column in
    let sel = match s.batch with None -> None | Some b -> b.selection in
    { data; validity = Column.validity s.column; sel; pos = s.pos }

  let physical v k =
    match v.sel with
    | None -> v.pos + k
    | Some s -> Int32.to_int (Bigarray.Array1.unsafe_get s k)

  let is_null v k =
    match v.validity with
    | None -> false
    | Some b -> Bigarray.Array1.unsafe_get b (physical v k) = 0

  let get v k = Bigarray.Array1.unsafe_get v.data (physical v k)
end

module String_codes = struct
  type codes = {
    codes : Engine_buffer.int32s;
    dict : Dict.t;
    sel : Engine_buffer.int32s option;
    pos : int;
  }

  type dict_key = int

  let of_slice (s : string t) =
    let (Column.Strings { codes; dict }) = Column.data s.column in
    let sel = match s.batch with None -> None | Some b -> b.selection in
    { codes; dict; sel; pos = s.pos }

  let same_dict a b = a.dict == b.dict
  let dict_key a = Dict.id a.dict
  let same_dict_key d a = d = Dict.id a.dict
  let dict_size a = Dict.size a.dict
  let find_code a s = match Dict.find a.dict s with Some c -> c | None -> -1
  let get_string a c = Dict.get a.dict c

  let code a k =
    let i =
      match a.sel with
      | None -> a.pos + k
      | Some s -> Int32.to_int (Bigarray.Array1.unsafe_get s k)
    in
    Int32.to_int (Bigarray.Array1.unsafe_get a.codes i)
end

module Int_list = struct
  type elems = I64 of Engine_buffer.int64s | I32 of Engine_buffer.int32s

  type view = {
    offsets : Engine_buffer.int64s;
    elems : elems;
    validity : Engine_buffer.uint8s option;
    sel : Engine_buffer.int32s option;
    pos : int;
  }

  let of_slice (s : int list t) =
    let (Column.Lists { offsets; values }) = Column.data s.column in
    let elems =
      match Column.data values with
      | Column.Ints b -> I64 b
      | Column.Ints32 b -> I32 b
    in
    let sel = match s.batch with None -> None | Some b -> b.selection in
    { offsets; elems; validity = Column.validity s.column; sel; pos = s.pos }

  let is_contiguous v = Option.is_none v.sel && Option.is_none v.validity
  let elems v = v.elems

  let physical a k =
    match a.sel with
    | None -> a.pos + k
    | Some s -> Int32.to_int (Bigarray.Array1.unsafe_get s k)

  let row_start a k =
    let i = physical a k in
    match a.validity with
    | Some v when Bigarray.Array1.unsafe_get v i = 0 -> 0
    | _ -> Int64.to_int (Bigarray.Array1.unsafe_get a.offsets i)

  let row_end a k =
    let i = physical a k in
    match a.validity with
    | Some v when Bigarray.Array1.unsafe_get v i = 0 -> 0
    | _ -> Int64.to_int (Bigarray.Array1.unsafe_get a.offsets (i + 1))

  let elem a idx =
    match a.elems with
    | I32 b -> Int32.to_int (Bigarray.Array1.unsafe_get b idx)
    | I64 b -> Int64.to_int (Bigarray.Array1.unsafe_get b idx)
end

module String_list_codes = struct
  type codes = {
    offsets : Engine_buffer.int64s;
    codes : Engine_buffer.int32s;
    dict : Dict.t;
    validity : Engine_buffer.uint8s option;
    sel : Engine_buffer.int32s option;
    pos : int;
  }

  type dict_key = int

  let of_slice (s : string list t) =
    let (Column.Lists { offsets; values }) = Column.data s.column in
    let (Column.Strings { codes; dict }) = Column.data values in
    let sel = match s.batch with None -> None | Some b -> b.selection in
    {
      offsets;
      codes;
      dict;
      validity = Column.validity s.column;
      sel;
      pos = s.pos;
    }

  let same_dict a b = a.dict == b.dict
  let dict_key a = Dict.id a.dict
  let same_dict_key d a = d = Dict.id a.dict
  let dict_size a = Dict.size a.dict
  let find_code a s = match Dict.find a.dict s with Some c -> c | None -> -1
  let get_string a c = Dict.get a.dict c

  let physical a k =
    match a.sel with
    | None -> a.pos + k
    | Some s -> Int32.to_int (Bigarray.Array1.unsafe_get s k)

  let row_start a k =
    let i = physical a k in
    match a.validity with
    | Some v when Bigarray.Array1.unsafe_get v i = 0 -> 0
    | _ -> Int64.to_int (Bigarray.Array1.unsafe_get a.offsets i)

  let row_end a k =
    let i = physical a k in
    match a.validity with
    | Some v when Bigarray.Array1.unsafe_get v i = 0 -> 0
    | _ -> Int64.to_int (Bigarray.Array1.unsafe_get a.offsets (i + 1))

  let code a idx = Int32.to_int (Bigarray.Array1.unsafe_get a.codes idx)
end
