module A = Bigarray.Array1

type ('a, 'b) t = ('a, 'b, Bigarray.c_layout) A.t
type int32s = (int32, Bigarray.int32_elt) t
type int64s = (int64, Bigarray.int64_elt) t
type uint8s = (int, Bigarray.int8_unsigned_elt) t
type float64s = (float, Bigarray.float64_elt) t

let int32 = Bigarray.int32
let int64 = Bigarray.int64
let uint8 = Bigarray.int8_unsigned
let float64 = Bigarray.float64

let empty_i32 : int32s = A.create Bigarray.int32 Bigarray.c_layout 0
let empty_i64 : int64s = A.create Bigarray.int64 Bigarray.c_layout 0
let empty_u8 : uint8s = A.create Bigarray.int8_unsigned Bigarray.c_layout 0
let empty_f64 : float64s = A.create Bigarray.float64 Bigarray.c_layout 0

external create_i32 : int -> int32s = "caml_ebuf_create_i32"
external create_i64 : int -> int64s = "caml_ebuf_create_i64"
external create_u8 : int -> uint8s = "caml_ebuf_create_u8"
external create_f64 : int -> float64s = "caml_ebuf_create_f64"

let create (type a b) (kind : (a, b) Bigarray.kind) n : (a, b) t =
  if n = 0 then
    match kind with
    | Bigarray.Int32 -> empty_i32
    | Bigarray.Int64 -> empty_i64
    | Bigarray.Int8_unsigned -> empty_u8
    | Bigarray.Float64 -> empty_f64
    | _ -> A.create kind Bigarray.c_layout 0
  else
    match kind with
    | Bigarray.Int32 -> create_i32 n
    | Bigarray.Int64 -> create_i64 n
    | Bigarray.Int8_unsigned -> create_u8 n
    | Bigarray.Float64 -> create_f64 n
    | _ -> A.create kind Bigarray.c_layout n

(* One loop per kind of element, so that each is compiled with inline accesses (a
   loop polymorphic in the kind makes a C call and an allocation per element). *)
let init (type a b) (kind : (a, b) Bigarray.kind) n (f : int -> a) : (a, b) t =
  let b : (a, b) t = create kind n in
  (match kind with
  | Bigarray.Int32 ->
      for i = 0 to n - 1 do
        A.unsafe_set b i (f i)
      done
  | Bigarray.Int64 ->
      for i = 0 to n - 1 do
        A.unsafe_set b i (f i)
      done
  | Bigarray.Int8_unsigned ->
      for i = 0 to n - 1 do
        A.unsafe_set b i (f i)
      done
  | Bigarray.Float64 ->
      for i = 0 to n - 1 do
        A.unsafe_set b i (f i)
      done
  | _ ->
      for i = 0 to n - 1 do
        A.unsafe_set b i (f i)
      done);
  b

let length = A.dim

let check_range b ~pos ~len =
  if pos < 0 || len < 0 || pos > A.dim b - len then
    invalid_arg
      (Printf.sprintf "Engine_buffer: range [%d, %d+%d) out of [0, %d)" pos pos
         len (A.dim b))

let sub b ~pos ~len =
  check_range b ~pos ~len;
  A.sub b pos len

external blit_bytes :
  ('a, 'b) t ->
  (int[@untagged]) ->
  ('a, 'b) t ->
  (int[@untagged]) ->
  (int[@untagged]) ->
  unit = "caml_ebuf_blit_bytes_byte" "caml_ebuf_blit_bytes"
[@@noalloc]

external fill_u8_raw :
  uint8s -> (int[@untagged]) -> (int[@untagged]) -> (int[@untagged]) -> unit
  = "caml_ebuf_fill_u8_byte" "caml_ebuf_fill_u8"
[@@noalloc]

external blit_to_bytes_raw :
  ('a, 'b) t ->
  (int[@untagged]) ->
  bytes ->
  (int[@untagged]) ->
  (int[@untagged]) ->
  unit = "caml_ebuf_blit_to_bytes_byte" "caml_ebuf_blit_to_bytes"
[@@noalloc]

external zero_bytes_raw :
  ('a, 'b) t -> (int[@untagged]) -> (int[@untagged]) -> unit
  = "caml_ebuf_zero_bytes_byte" "caml_ebuf_zero_bytes"
[@@noalloc]

let unsafe_blit_i32 (src : int32s) spos (dst : int32s) dpos len =
  blit_bytes src (spos lsl 2) dst (dpos lsl 2) (len lsl 2)

let unsafe_blit_i64 (src : int64s) spos (dst : int64s) dpos len =
  blit_bytes src (spos lsl 3) dst (dpos lsl 3) (len lsl 3)

let unsafe_blit_f64 (src : float64s) spos (dst : float64s) dpos len =
  blit_bytes src (spos lsl 3) dst (dpos lsl 3) (len lsl 3)

let unsafe_blit_u8 (src : uint8s) spos (dst : uint8s) dpos len =
  blit_bytes src spos dst dpos len

let unsafe_fill_u8 (dst : uint8s) pos len v = fill_u8_raw dst pos len v

let unsafe_blit_to_bytes src sbyte dst dbyte nbytes =
  blit_to_bytes_raw src sbyte dst dbyte nbytes

let unsafe_zero_i32 (dst : int32s) pos len =
  zero_bytes_raw dst (pos lsl 2) (len lsl 2)

let unsafe_zero_i64 (dst : int64s) pos len =
  zero_bytes_raw dst (pos lsl 3) (len lsl 3)

external try_destroy : (_, _) t -> bool = "caml_ebuf_try_destroy" [@@noalloc]

external unsafe_destroy : (_, _) t -> unit = "caml_ebuf_unsafe_destroy"

external unsafe_realloc : ('a, 'b) t -> int -> ('a, 'b) t
  = "caml_ebuf_unsafe_realloc"

external trim_cache : unit -> unit = "caml_ebuf_trim_cache" [@@noalloc]

external madvise_sequential : (_, _) t -> unit
  = "caml_ebuf_madvise_sequential"
[@@noalloc]

external madvise_willneed : (_, _) t -> (int[@untagged]) -> (int[@untagged]) -> unit
  = "caml_ebuf_madvise_willneed_byte" "caml_ebuf_madvise_willneed"
[@@noalloc]

external madvise_dontneed : (_, _) t -> (int[@untagged]) -> (int[@untagged]) -> unit
  = "caml_ebuf_madvise_dontneed_byte" "caml_ebuf_madvise_dontneed"
[@@noalloc]

external fadvise_dontneed_path :
  string -> (int[@untagged]) -> (int[@untagged]) -> unit
  = "caml_ebuf_fadvise_dontneed_path_byte" "caml_ebuf_fadvise_dontneed_path"
[@@noalloc]
