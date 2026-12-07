exception Malformed of string

let malformed fmt = Printf.ksprintf (fun s -> raise (Malformed s)) fmt

exception Unsupported of string

let unsupported fmt = Printf.ksprintf (fun s -> raise (Unsupported s)) fmt

type cursor = { buf : string; mutable pos : int; mutable limit : int }

let cursor ?(pos = 0) ?len buf =
  let len = match len with Some l -> l | None -> String.length buf - pos in
  if pos < 0 || len < 0 || pos > String.length buf - len then
    invalid_arg "Wire.cursor: range out of string";
  { buf; pos; limit = pos + len }

let[@inline] reset c ~pos ~len =
  if pos < 0 || len < 0 || pos > String.length c.buf - len then
    invalid_arg "Wire.reset: range out of string";
  c.pos <- pos;
  c.limit <- pos + len

let[@inline] at_end c = c.pos >= c.limit

let[@inline never] varint_slow c =
  let buf = c.buf and limit = c.limit in
  let rec loop i shift acc =
    if i >= limit then malformed "truncated varint";
    let b = Char.code (String.unsafe_get buf i) in
    (* The 10th byte (shift 63) only carries bit 63, dropped modulo 2^63. *)
    let acc = if shift < 63 then acc lor ((b land 0x7f) lsl shift) else acc in
    if b < 0x80 then begin
      c.pos <- i + 1;
      acc
    end
    else if shift >= 63 then malformed "varint longer than 10 bytes"
    else loop (i + 1) (shift + 7) acc
  in
  loop c.pos 0 0

(* [i < c.limit <= String.length c.buf] is checked before every access, so
   [unsafe_get] is safe here. *)
let[@inline] varint c =
  let i = c.pos in
  if i < c.limit then
    let b = Char.code (String.unsafe_get c.buf i) in
    if b < 0x80 then begin
      c.pos <- i + 1;
      b
    end
    else varint_slow c
  else varint_slow c

let[@inline] zigzag v = (v lsr 1) lxor -(v land 1)
let[@inline] sint c = zigzag (varint c)

let fixed32 c =
  if c.limit - c.pos < 4 then malformed "truncated fixed32";
  let v = Int32.to_int (String.get_int32_le c.buf c.pos) land 0xffff_ffff in
  c.pos <- c.pos + 4;
  v

let fixed64 c =
  if c.limit - c.pos < 8 then malformed "truncated fixed64";
  let v = String.get_int64_le c.buf c.pos in
  c.pos <- c.pos + 8;
  v

let wt_varint = 0
let wt_fixed64 = 1
let wt_length_delimited = 2
let wt_fixed32 = 5
let[@inline] field_number k = k lsr 3
let[@inline] wire_type k = k land 7

let[@inline] key c =
  let k = varint c in
  (match k land 7 with
  | 0 | 1 | 2 | 5 -> ()
  | w -> malformed "unsupported wire type %d" w);
  if k lsr 3 = 0 then malformed "field number 0";
  k

let[@inline] expect k w =
  if k land 7 <> w then
    malformed "field %d: wire type %d, expected %d" (k lsr 3) (k land 7) w

let[@inline] length_delimited c =
  let len = varint c in
  let start = c.pos in
  (* [len] may be huge or negative after wrapping: compare without
     overflow. *)
  if len < 0 || len > c.limit - start then
    malformed "truncated length-delimited field (length %d, %d bytes left)" len
      (c.limit - start);
  c.pos <- start + len;
  start

let skip c k =
  match k land 7 with
  | 0 -> ignore (varint c)
  | 1 ->
      if c.limit - c.pos < 8 then malformed "truncated fixed64";
      c.pos <- c.pos + 8
  | 2 -> ignore (length_delimited c)
  | 5 ->
      if c.limit - c.pos < 4 then malformed "truncated fixed32";
      c.pos <- c.pos + 4
  | w -> malformed "unsupported wire type %d" w

let string c =
  let start = length_delimited c in
  String.sub c.buf start (c.pos - start)

let check_range s ~pos ~len =
  if pos < 0 || len < 0 || pos > String.length s - len then
    invalid_arg "Wire: range out of string"

let packed_count s ~pos ~len =
  check_range s ~pos ~len;
  if len > 0 && Char.code (String.unsafe_get s (pos + len - 1)) >= 0x80 then
    malformed "packed field: truncated varint";
  Engine_kernels.Active.pbf_packed_count s ~pos ~len

let packed_iter f s ~pos ~len =
  let c = cursor ~pos ~len s in
  while not (at_end c) do
    f (varint c)
  done
