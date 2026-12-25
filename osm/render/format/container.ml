open Bigarray

type int32s = (int32, int32_elt, c_layout) Array1.t
type int64s = (int64, int64_elt, c_layout) Array1.t
type float32s = (float, float32_elt, c_layout) Array1.t
type float64s = (float, float64_elt, c_layout) Array1.t
type uint16s = (int, int16_unsigned_elt, c_layout) Array1.t

exception Format_error of string

let fail fmt = Printf.ksprintf (fun s -> raise (Format_error s)) fmt

type dtype = U8 | U16 | U32 | I32 | F32 | F64 | U64

let dtype_code = function
  | U8 -> 1
  | U16 -> 2
  | U32 -> 4
  | I32 -> 5
  | F32 -> 6
  | F64 -> 7
  | U64 -> 8

let dtype_of_code = function
  | 1 -> Some U8
  | 2 -> Some U16
  | 4 -> Some U32
  | 5 -> Some I32
  | 6 -> Some F32
  | 7 -> Some F64
  | 8 -> Some U64
  | _ -> None

let dtype_size = function
  | U8 -> 1
  | U16 -> 2
  | U32 | I32 | F32 -> 4
  | F64 | U64 -> 8

let dtype_name = function
  | U8 -> "u8"
  | U16 -> "u16"
  | U32 -> "u32"
  | I32 -> "i32"
  | F32 -> "f32"
  | F64 -> "f64"
  | U64 -> "u64"

let header_len = 32
let entry_len = 48
let name_len = 24
let align x = (x + 63) / 64 * 64

(* ---- Writing ---- *)

type payload =
  | Bytes of string
  | U16 of uint16s
  | U32 of int32s
  | I32 of int32s
  | F32 of float32s
  | F64 of float64s
  | U64 of int64s

let payload_info = function
  | Bytes s -> (U8, String.length s)
  | U16 a -> (U16, Array1.dim a)
  | U32 a -> (U32, Array1.dim a)
  | I32 a -> (I32, Array1.dim a)
  | F32 a -> (F32, Array1.dim a)
  | F64 a -> (F64, Array1.dim a)
  | U64 a -> (U64, Array1.dim a)

let blit_payload b off = function
  | Bytes s -> Bytes.blit_string s 0 b off (String.length s)
  | U16 a ->
      for i = 0 to Array1.dim a - 1 do
        Bytes.set_uint16_le b (off + (2 * i)) (Array1.unsafe_get a i)
      done
  | U32 a | I32 a ->
      for i = 0 to Array1.dim a - 1 do
        Bytes.set_int32_le b (off + (4 * i)) (Array1.unsafe_get a i)
      done
  | F32 a ->
      for i = 0 to Array1.dim a - 1 do
        Bytes.set_int32_le b
          (off + (4 * i))
          (Int32.bits_of_float (Array1.unsafe_get a i))
      done
  | F64 a ->
      for i = 0 to Array1.dim a - 1 do
        Bytes.set_int64_le b
          (off + (8 * i))
          (Int64.bits_of_float (Array1.unsafe_get a i))
      done
  | U64 a ->
      for i = 0 to Array1.dim a - 1 do
        Bytes.set_int64_le b (off + (8 * i)) (Array1.unsafe_get a i)
      done

let to_bytes_with ~blit ~magic ~version sections =
  if String.length magic <> 8 then
    invalid_arg "Container.to_bytes: magic must be 8 bytes";
  let names = List.map fst sections in
  List.iter
    (fun n ->
      if String.length n = 0 || String.length n > name_len then
        invalid_arg ("Container.to_bytes: bad section name " ^ n))
    names;
  if List.length (List.sort_uniq String.compare names) <> List.length names then
    invalid_arg "Container.to_bytes: duplicate section names";
  let table_end = header_len + (entry_len * List.length sections) in
  let placed, file_len =
    List.fold_left
      (fun (acc, end_) (name, p) ->
        let dtype, count = payload_info p in
        let off = align end_ in
        ((name, p, dtype, count, off) :: acc, off + (count * dtype_size dtype)))
      ([], table_end) sections
  in
  let placed = List.rev placed in
  let b = Bytes.make file_len '\000' in
  Bytes.blit_string magic 0 b 0 8;
  Bytes.set_int32_le b 8 (Int32.of_int version);
  Bytes.set_int32_le b 12 (Int32.of_int (List.length sections));
  Bytes.set_int64_le b 16 (Int64.of_int file_len);
  List.iteri
    (fun k (name, p, dtype, count, off) ->
      let e = header_len + (entry_len * k) in
      Bytes.blit_string name 0 b e (String.length name);
      Bytes.set_int32_le b (e + 24) (Int32.of_int (dtype_code dtype));
      Bytes.set_int64_le b (e + 32) (Int64.of_int off);
      Bytes.set_int64_le b (e + 40) (Int64.of_int count);
      blit b off p)
    placed;
  b

let to_bytes ~magic ~version sections =
  to_bytes_with ~blit:blit_payload ~magic ~version sections

(* ---- Reading ---- *)

type source = {
  length : int;
  sub_string : pos:int -> len:int -> string;
  uint16s : pos:int -> len:int -> uint16s;
  int32s : pos:int -> len:int -> int32s;
  float32s : pos:int -> len:int -> float32s;
  float64s : pos:int -> len:int -> float64s;
}

let source_of_string s =
  let check pos len size =
    (* Divided, not multiplied: a corrupted length must not overflow. *)
    if
      pos < 0 || len < 0
      || pos > String.length s
      || len > (String.length s - pos) / size
    then
      fail "range %d+%d*%d out of the file (%d bytes)" pos len size
        (String.length s)
  in
  {
    length = String.length s;
    sub_string =
      (fun ~pos ~len ->
        check pos len 1;
        String.sub s pos len);
    uint16s =
      (fun ~pos ~len ->
        check pos len 2;
        let a = Array1.create int16_unsigned c_layout len in
        for i = 0 to len - 1 do
          Array1.unsafe_set a i (String.get_uint16_le s (pos + (2 * i)))
        done;
        a);
    int32s =
      (fun ~pos ~len ->
        check pos len 4;
        let a = Array1.create int32 c_layout len in
        for i = 0 to len - 1 do
          Array1.unsafe_set a i (String.get_int32_le s (pos + (4 * i)))
        done;
        a);
    float32s =
      (fun ~pos ~len ->
        check pos len 4;
        let a = Array1.create float32 c_layout len in
        for i = 0 to len - 1 do
          Array1.unsafe_set a i
            (Int32.float_of_bits (String.get_int32_le s (pos + (4 * i))))
        done;
        a);
    float64s =
      (fun ~pos ~len ->
        check pos len 8;
        let a = Array1.create float64 c_layout len in
        for i = 0 to len - 1 do
          Array1.unsafe_set a i
            (Int64.float_of_bits (String.get_int64_le s (pos + (8 * i))))
        done;
        a);
  }

type entry = { name : string; dtype : dtype; offset : int; count : int }
type t = { src : source; entries : entry list }

let read ?(older = "") ~magic ~version src =
  if src.length < header_len then fail "truncated header (%d bytes)" src.length;
  let h = src.sub_string ~pos:0 ~len:header_len in
  if not (String.equal (String.sub h 0 8) magic) then
    fail "bad magic %S (expected %S)" (String.sub h 0 8) magic;
  let v = Int32.to_int (String.get_int32_le h 8) in
  if v < version && not (String.equal older "") then
    fail "format version %d, older than %d: %s" v version older;
  if v <> version then fail "unsupported version %d (expected %d)" v version;
  let n = Int32.to_int (String.get_int32_le h 12) in
  let file_len = Int64.to_int (String.get_int64_le h 16) in
  if file_len > src.length then
    fail "truncated file: %d bytes of %d" src.length file_len;
  if file_len < src.length then
    fail "trailing bytes after the declared length %d" file_len;
  if n < 0 || header_len + (n * entry_len) > file_len then
    fail "truncated section table";
  let table = src.sub_string ~pos:header_len ~len:(n * entry_len) in
  let entries =
    List.init n (fun k ->
        let e = k * entry_len in
        let raw = String.sub table e name_len in
        let name =
          match String.index_opt raw '\000' with
          | Some i -> String.sub raw 0 i
          | None -> raw
        in
        let code = Int32.to_int (String.get_int32_le table (e + 24)) in
        let dtype =
          match dtype_of_code code with
          | Some d -> d
          | None -> fail "section %s: unknown element type %d" name code
        in
        let offset = Int64.to_int (String.get_int64_le table (e + 32)) in
        let count = Int64.to_int (String.get_int64_le table (e + 40)) in
        if offset mod 64 <> 0 then
          fail "section %s: payload not aligned on 64 bytes" name;
        if
          count < 0 || offset < 0 || offset > file_len
          || count > (file_len - offset) / dtype_size dtype
        then fail "section %s: payload out of the file" name;
        { name; dtype; offset; count })
  in
  { src; entries }

let entries t = t.entries
let find t name = List.find_opt (fun e -> String.equal e.name name) t.entries
let dtype_equal a b = dtype_code a = dtype_code b

let get t name dtype =
  match find t name with
  | None -> fail "missing section %s" name
  | Some e when not (dtype_equal e.dtype dtype) ->
      fail "section %s: element type %s, expected %s" name (dtype_name e.dtype)
        (dtype_name dtype)
  | Some e -> e

let bytes t name =
  let e = get t name U8 in
  t.src.sub_string ~pos:e.offset ~len:e.count

let u16s t name =
  let e = get t name U16 in
  t.src.uint16s ~pos:e.offset ~len:e.count

let u32s t name =
  let e = get t name U32 in
  t.src.int32s ~pos:e.offset ~len:e.count

let i32s t name =
  let e = get t name I32 in
  t.src.int32s ~pos:e.offset ~len:e.count

let f32s t name =
  let e = get t name F32 in
  t.src.float32s ~pos:e.offset ~len:e.count

let f64s t name =
  let e = get t name F64 in
  t.src.float64s ~pos:e.offset ~len:e.count

let u64s t name =
  let e = get t name U64 in
  let a = Array1.create int64 c_layout e.count in
  let chunk = 131_072 in
  let rec go off =
    if off < e.count then begin
      let k = min chunk (e.count - off) in
      let s = t.src.sub_string ~pos:(e.offset + (8 * off)) ~len:(8 * k) in
      for i = 0 to k - 1 do
        Array1.unsafe_set a (off + i) (String.get_int64_le s (8 * i))
      done;
      go (off + k)
    end
  in
  go 0;
  a

let sub_source src ~pos ~len =
  if pos < 0 || len < 0 || pos + len > src.length || pos mod 64 <> 0 then
    fail "sub-source %d+%d out of the source (%d bytes) or not aligned on 64"
      pos len src.length;
  let inside p l size =
    if p < 0 || l < 0 || p > len || l > (len - p) / size then
      fail "range %d+%d*%d out of the sub-source (%d bytes)" p l size len
  in
  {
    length = len;
    sub_string =
      (fun ~pos:p ~len:l ->
        inside p l 1;
        src.sub_string ~pos:(pos + p) ~len:l);
    uint16s =
      (fun ~pos:p ~len:l ->
        inside p l 2;
        src.uint16s ~pos:(pos + p) ~len:l);
    int32s =
      (fun ~pos:p ~len:l ->
        inside p l 4;
        src.int32s ~pos:(pos + p) ~len:l);
    float32s =
      (fun ~pos:p ~len:l ->
        inside p l 4;
        src.float32s ~pos:(pos + p) ~len:l);
    float64s =
      (fun ~pos:p ~len:l ->
        inside p l 8;
        src.float64s ~pos:(pos + p) ~len:l);
  }

let to_u32 x =
  match Int32.unsigned_to_int x with
  | Some i -> i
  | None -> fail "u32 value %lu does not fit in an int on this platform" x
