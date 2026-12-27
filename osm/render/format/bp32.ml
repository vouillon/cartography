exception Format_error of string

let fail fmt = Printf.ksprintf (fun s -> raise (Format_error s)) fmt

(* Native ints throughout. A block of width [bw] is packed and unpacked with an [int]
   accumulator holding fewer than 8 pending bits plus one value: [bw + 7] bits, so up to
   [Sys.int_size - 8] bits of width (55 natively; 24 with js_of_ocaml's 32-bit ints, 23
   with wasm_of_ocaml's 31-bit ones). Wider blocks (only on those 32-bit platforms) go
   through [Int64]. Natively, whole blocks are unpacked with one unaligned 64-bit load
   per value. *)

let fast_bits = Sys.int_size - 8
let wide_ints = Sys.int_size >= 63

external get64u : string -> int -> int64 = "%caml_string_get64u"

(* The bit length of [v >= 0], below 2{^32}. *)
let bit_length v =
  let n = ref 0 and x = ref v in
  if !x lsr 16 <> 0 then begin
    n := 16;
    x := !x lsr 16
  end;
  if !x lsr 8 <> 0 then begin
    n := !n + 8;
    x := !x lsr 8
  end;
  while !x <> 0 do
    incr n;
    x := !x lsr 1
  done;
  !n

let check_value v =
  if v < 0 || (wide_ints && v lsr 32 <> 0) then
    invalid_arg "Bp32.encode: value outside 0 .. 2^32 - 1"

let encode_len values n =
  if n < 0 || n > Array.length values then invalid_arg "Bp32.encode_len";
  (* At most a header byte per block and 4 bytes per value. *)
  let out = Bytes.create ((4 * n) + ((n + 31) / 32)) in
  let pos = ref 0 in
  let put c =
    Bytes.unsafe_set out !pos (Char.unsafe_chr c);
    incr pos
  in
  let first = ref 0 in
  while !first < n do
    let m = min 32 (n - !first) in
    let last = !first + m - 1 in
    let o = ref 0 in
    for i = !first to last do
      let v = Array.unsafe_get values i in
      check_value v;
      o := !o lor v
    done;
    let bw = bit_length !o in
    put bw;
    if bw > 0 then
      begin if bw <= fast_bits then begin
        let acc = ref 0 and bits = ref 0 in
        for i = !first to last do
          acc := !acc lor (Array.unsafe_get values i lsl !bits);
          bits := !bits + bw;
          while !bits >= 8 do
            put (!acc land 0xff);
            acc := !acc lsr 8;
            bits := !bits - 8
          done
        done;
        if !bits > 0 then put !acc
      end
      else begin
        let acc = ref 0L and bits = ref 0 in
        for i = !first to last do
          acc :=
            Int64.logor !acc
              (Int64.shift_left
                 (Int64.of_int (Array.unsafe_get values i))
                 !bits);
          bits := !bits + bw;
          while !bits >= 8 do
            put (Int64.to_int (Int64.logand !acc 0xffL));
            acc := Int64.shift_right_logical !acc 8;
            bits := !bits - 8
          done
        done;
        if !bits > 0 then put (Int64.to_int !acc)
      end
      end;
    first := !first + m
  done;
  Bytes.sub_string out 0 !pos

let encode values = encode_len values (Array.length values)

(* Unpacks [n] values of width [bw] from [s] at [src] into [out] from [dst], with the
   int accumulator ([bw <= fast_bits]); checks the padding bits. *)
let unpack_bytes s src n bw out dst =
  let mask = (1 lsl bw) - 1 in
  let acc = ref 0 and bits = ref 0 and src = ref src in
  for i = dst to dst + n - 1 do
    while !bits < bw do
      acc := !acc lor (Char.code (String.unsafe_get s !src) lsl !bits);
      incr src;
      bits := !bits + 8
    done;
    Array.unsafe_set out i (!acc land mask);
    acc := !acc lsr bw;
    bits := !bits - bw
  done;
  (* Fewer than 8 bits left: those of the last byte past the values. *)
  if !acc <> 0 then fail "non-zero padding bits"

let unpack_int64 s src n bw out dst =
  let mask = Int64.pred (Int64.shift_left 1L bw) in
  let acc = ref 0L and bits = ref 0 and src = ref src in
  for i = dst to dst + n - 1 do
    while !bits < bw do
      acc :=
        Int64.logor !acc
          (Int64.shift_left
             (Int64.of_int (Char.code (String.unsafe_get s !src)))
             !bits);
      incr src;
      bits := !bits + 8
    done;
    let v = Int64.logand !acc mask in
    if Int64.compare v (Int64.of_int max_int) > 0 then
      fail "value %Ld does not fit in an int here" v;
    Array.unsafe_set out i (Int64.to_int v);
    acc := Int64.shift_right_logical !acc bw;
    bits := !bits - bw
  done;
  if not (Int64.equal !acc 0L) then fail "non-zero padding bits"

(* Natively: a whole block of 32 values (exactly [4 * bw] bytes, no padding), with 8
   readable bytes from each value's first byte. *)
let unpack_words s src bw out dst =
  let mask = (1 lsl bw) - 1 in
  for i = 0 to 31 do
    let bit = i * bw in
    let w = Int64.to_int (get64u s (src + (bit lsr 3))) in
    Array.unsafe_set out (dst + i) ((w lsr (bit land 7)) land mask)
  done

(* Tests: 1 never takes [unpack_words], 2 always [unpack_int64] (the paths of the 32-bit
   and 31-bit platforms, natively). *)
let path = ref 0

(* The [n] values of width [bw] whose [((n * bw) + 7) / 8] bytes start at [src] (the
   caller checked they are in [s]). *)
let unpack_block s ~src ~n ~bw out ~dst =
  if bw = 0 then Array.fill out dst n 0
  else if
    wide_ints && n = 32 && src + (4 * bw) + 8 <= String.length s && !path = 0
  then unpack_words s src bw out dst
  else if bw <= fast_bits && !path < 2 then unpack_bytes s src n bw out dst
  else unpack_int64 s src n bw out dst

let decode_into s ~pos ~len ~count out ~dst =
  if count < 0 || dst < 0 || dst > Array.length out - count then
    invalid_arg "Bp32.decode_into";
  if pos < 0 || len < 0 || pos > String.length s - len then
    invalid_arg "Bp32.decode_into: range";
  let stop = pos + len in
  let at = ref pos and d = ref dst and remaining = ref count in
  while !remaining > 0 do
    if !at >= stop then fail "truncated block header";
    let n = if !remaining < 32 then !remaining else 32 in
    let bw = Char.code (String.unsafe_get s !at) in
    incr at;
    if bw > 32 then fail "invalid bit width %d" bw;
    let bytes = ((n * bw) + 7) lsr 3 in
    if bytes > stop - !at then fail "truncated block payload";
    unpack_block s ~src:!at ~n ~bw out ~dst:!d;
    at := !at + bytes;
    d := !d + n;
    remaining := !remaining - n
  done;
  if !at <> stop then fail "trailing bytes";
  ()

(* Before allocating from a count read in the data: a block of up to 32 values has at
   least its header byte. *)
let decode s ~count =
  if count < 0 then invalid_arg "Bp32.decode: negative count";
  if count / 32 > String.length s then
    fail "%d values in %d bytes" count (String.length s);
  let out = Array.make count 0 in
  decode_into s ~pos:0 ~len:(String.length s) ~count out ~dst:0;
  out

let bit_length64 v =
  let n = ref 0 and x = ref v in
  if not (Int64.equal (Int64.shift_right_logical !x 16) 0L) then begin
    n := 16;
    x := Int64.shift_right_logical !x 16
  end;
  if not (Int64.equal (Int64.shift_right_logical !x 8) 0L) then begin
    n := !n + 8;
    x := Int64.shift_right_logical !x 8
  end;
  while not (Int64.equal !x 0L) do
    incr n;
    x := Int64.shift_right_logical !x 1
  done;
  !n

let encode_u32 values =
  let n = Array.length values in
  let out = Bytes.create ((4 * n) + ((n + 31) / 32)) in
  let pos = ref 0 in
  let put c =
    Bytes.unsafe_set out !pos (Char.unsafe_chr c);
    incr pos
  in
  let first = ref 0 in
  while !first < n do
    let m = min 32 (n - !first) in
    let last = !first + m - 1 in
    let o = ref 0L in
    for i = !first to last do
      let v = Array.unsafe_get values i in
      if Int64.compare v 0L < 0 || Int64.compare v 0xFFFF_FFFFL > 0 then
        invalid_arg "Bp32.encode_u32: value outside 0 .. 2^32 - 1";
      o := Int64.logor !o v
    done;
    let bw = bit_length64 !o in
    put bw;
    if bw > 0 then begin
      let acc = ref 0L and bits = ref 0 in
      for i = !first to last do
        acc :=
          Int64.logor !acc (Int64.shift_left (Array.unsafe_get values i) !bits);
        bits := !bits + bw;
        while !bits >= 8 do
          put (Int64.to_int (Int64.logand !acc 0xffL));
          acc := Int64.shift_right_logical !acc 8;
          bits := !bits - 8
        done
      done;
      if !bits > 0 then put (Int64.to_int !acc)
    end;
    first := !first + m
  done;
  Bytes.sub_string out 0 !pos

let decode_u32 s ~count =
  if count < 0 then invalid_arg "Bp32.decode_u32: negative count";
  if count / 32 > String.length s then
    fail "%d values in %d bytes" count (String.length s);
  let out = Array.make count 0L in
  let stop = String.length s in
  let at = ref 0 and d = ref 0 and remaining = ref count in
  while !remaining > 0 do
    if !at >= stop then fail "truncated block header";
    let n = if !remaining < 32 then !remaining else 32 in
    let bw = Char.code (String.unsafe_get s !at) in
    incr at;
    if bw > 32 then fail "invalid bit width %d" bw;
    let bytes = ((n * bw) + 7) lsr 3 in
    if bytes > stop - !at then fail "truncated block payload";
    if bw = 0 then Array.fill out !d n 0L
    else begin
      let mask = Int64.pred (Int64.shift_left 1L bw) in
      let acc = ref 0L and bits = ref 0 and src = ref !at in
      for i = !d to !d + n - 1 do
        while !bits < bw do
          acc :=
            Int64.logor !acc
              (Int64.shift_left
                 (Int64.of_int (Char.code (String.unsafe_get s !src)))
                 !bits);
          incr src;
          bits := !bits + 8
        done;
        Array.unsafe_set out i (Int64.logand !acc mask);
        acc := Int64.shift_right_logical !acc bw;
        bits := !bits - bw
      done;
      if not (Int64.equal !acc 0L) then fail "non-zero padding bits"
    end;
    at := !at + bytes;
    d := !d + n;
    remaining := !remaining - n
  done;
  if !at <> stop then fail "trailing bytes";
  out

let zigzag32 d =
  if wide_ints && (d < -(1 lsl 31) || d >= 1 lsl 31) then
    invalid_arg "Bp32.zigzag32: outside the i32 range";
  if d >= 0 then d lsl 1 else (-d lsl 1) - 1

let unzigzag32 z = (z lsr 1) lxor -(z land 1)

let decode_zigzag s ~count =
  let out = decode s ~count in
  for i = 0 to count - 1 do
    Array.unsafe_set out i (unzigzag32 (Array.unsafe_get out i))
  done;
  out

(* [v] as an unsigned 64-bit value. *)
let put_uleb128 b v =
  let v = ref v in
  while Int64.unsigned_compare !v 0x80L >= 0 do
    Buffer.add_char b
      (Char.chr (Int64.to_int (Int64.logor (Int64.logand !v 0x7fL) 0x80L)));
    v := Int64.shift_right_logical !v 7
  done;
  Buffer.add_char b (Char.chr (Int64.to_int !v))

let get_uleb128 s ~pos =
  let value = ref 0L and shift = ref 0 in
  let done_ = ref false in
  while not !done_ do
    if !pos >= String.length s || !shift >= 64 then
      fail "truncated or overlong uleb128";
    let c = Char.code (String.unsafe_get s !pos) in
    incr pos;
    if !shift = 63 && c > 1 then fail "overlong uleb128";
    value :=
      Int64.logor !value (Int64.shift_left (Int64.of_int (c land 0x7f)) !shift);
    done_ := c land 0x80 = 0;
    shift := !shift + 7
  done;
  !value

(* Small unsigned LEB128 values (multi_parts): as ints, up to [max_int]. *)
let put_uleb_int b v =
  if v < 0 then invalid_arg "Bp32.put_uleb_int: negative value";
  let v = ref v in
  while !v >= 0x80 do
    Buffer.add_char b (Char.unsafe_chr (!v land 0x7f lor 0x80));
    v := !v lsr 7
  done;
  Buffer.add_char b (Char.unsafe_chr !v)

let get_uleb_int s ~pos =
  let len = String.length s in
  let p = !pos in
  if p >= len then fail "truncated or overlong uleb128";
  let b0 = Char.code (String.unsafe_get s p) in
  if b0 < 0x80 then begin
    pos := p + 1;
    b0
  end
  else if p + 1 < len then
    let b1 = Char.code (String.unsafe_get s (p + 1)) in
    if b1 < 0x80 then begin
      pos := p + 2;
      b0 land 0x7f lor (b1 lsl 7)
    end
    else if p + 2 < len then
      let b2 = Char.code (String.unsafe_get s (p + 2)) in
      if b2 < 0x80 then begin
        pos := p + 3;
        b0 land 0x7f lor ((b1 land 0x7f) lsl 7) lor (b2 lsl 14)
      end
      else if p + 3 < len then
        let b3 = Char.code (String.unsafe_get s (p + 3)) in
        if b3 < 0x80 then begin
          pos := p + 4;
          b0 land 0x7f
          lor ((b1 land 0x7f) lsl 7)
          lor ((b2 land 0x7f) lsl 14)
          lor (b3 lsl 21)
        end
        else begin
          let v = get_uleb128 s ~pos in
          (* Unsigned: a value of 2^63 or more reads as a negative int64. *)
          if
            Int64.compare v 0L < 0 || Int64.compare v (Int64.of_int max_int) > 0
          then fail "uleb128 value %Lu too large" v;
          Int64.to_int v
        end
      else fail "truncated or overlong uleb128"
    else fail "truncated or overlong uleb128"
  else fail "truncated or overlong uleb128"

let encode_rle3_len values n =
  if n < 0 || n > Array.length values then invalid_arg "Bp32.encode_rle3_len";
  let out = Buffer.create n in
  let i = ref 0 in
  while !i < n do
    let v = Array.unsafe_get values !i in
    if v < 0 || v > 7 then invalid_arg "Bp32.encode_rle3: value outside 0..7";
    let j = ref (!i + 1) in
    while !j < n && Array.unsafe_get values !j = v && !j - !i < 32 do
      incr j
    done;
    Buffer.add_char out (Char.chr ((v lsl 5) lor (!j - !i - 1)));
    i := !j
  done;
  Buffer.contents out

let encode_rle3 values = encode_rle3_len values (Array.length values)

let decode_rle3 s ~count =
  if count < 0 then invalid_arg "Bp32.decode_rle3: negative count";
  (* At most 32 values per byte: checked before allocating. *)
  if count / 32 > String.length s then fail "RLE exceeds feature count";
  let out = Array.make count 0 and dst = ref 0 in
  String.iter
    (fun c ->
      let v = Char.code c lsr 5 and n = (Char.code c land 31) + 1 in
      if !dst + n > count then fail "RLE exceeds feature count";
      Array.fill out !dst n v;
      dst := !dst + n)
    s;
  if !dst <> count then fail "RLE feature count mismatch";
  out

let zigzag64 d = Int64.logxor (Int64.shift_left d 1) (Int64.shift_right d 63)

let unzigzag64 z =
  Int64.logxor (Int64.shift_right_logical z 1) (Int64.neg (Int64.logand z 1L))

let encode_deltas64_len values n =
  if n < 0 || n > Array.length values then
    invalid_arg "Bp32.encode_deltas64_len";
  let out = Buffer.create (n * 2) in
  let last = ref 0L in
  for i = 0 to n - 1 do
    let id = Array.unsafe_get values i in
    put_uleb128 out (zigzag64 (Int64.sub id !last));
    last := id
  done;
  Buffer.contents out

let encode_deltas64_ba
    (values : (int64, Bigarray.int64_elt, Bigarray.c_layout) Bigarray.Array1.t)
    n =
  if n < 0 || n > Bigarray.Array1.dim values then
    invalid_arg "Bp32.encode_deltas64_ba";
  let out = Buffer.create (n * 2) in
  let last = ref 0L in
  for i = 0 to n - 1 do
    let id = Bigarray.Array1.unsafe_get values i in
    put_uleb128 out (zigzag64 (Int64.sub id !last));
    last := id
  done;
  Buffer.contents out

let encode_deltas64 values = encode_deltas64_len values (Array.length values)

let decode_deltas64 s ~count =
  if count < 0 then invalid_arg "Bp32.decode_deltas64: negative count";
  (* At least a byte per value: checked before allocating. *)
  if count > String.length s then fail "truncated or overlong uleb128";
  let out = Array.make count 0L and pos = ref 0 and last = ref 0L in
  for i = 0 to count - 1 do
    let z = get_uleb128 s ~pos in
    let d = unzigzag64 z in
    (* Two's complement: the deltas of the encoder wrap, so do these. *)
    let id = Int64.add !last d in
    out.(i) <- id;
    last := id
  done;
  if !pos <> String.length s then fail "trailing feature id bytes";
  out

let encode_multi_parts_len entries n =
  if n < 0 || n > Array.length entries then
    invalid_arg "Bp32.encode_multi_parts_len";
  let out = Buffer.create (n * 2) and previous = ref 0 in
  for k = 0 to n - 1 do
    let feature, extra = Array.unsafe_get entries k in
    if feature < 0 || (k > 0 && feature <= !previous) || extra < 1 then
      invalid_arg "Bp32.encode_multi_parts: invalid entry";
    put_uleb_int out (feature - !previous);
    put_uleb_int out extra;
    previous := feature
  done;
  Buffer.contents out

let encode_multi_parts_flat feats extras n =
  if n < 0 || n > Array.length feats || n > Array.length extras then
    invalid_arg "Bp32.encode_multi_parts_flat";
  let out = Buffer.create (n * 2) and previous = ref 0 in
  for k = 0 to n - 1 do
    let feature = Array.unsafe_get feats k
    and extra = Array.unsafe_get extras k in
    if feature < 0 || (k > 0 && feature <= !previous) || extra < 1 then
      invalid_arg "Bp32.encode_multi_parts: invalid entry";
    put_uleb_int out (feature - !previous);
    put_uleb_int out extra;
    previous := feature
  done;
  Buffer.contents out

let encode_multi_parts entries =
  encode_multi_parts_len entries (Array.length entries)

let decode_multi_parts s =
  let pos = ref 0 and previous = ref 0 and first = ref true and out = ref [] in
  while !pos < String.length s do
    let delta = get_uleb_int s ~pos in
    let extra = get_uleb_int s ~pos in
    if ((not !first) && delta < 1) || extra < 1 then
      fail "invalid multi_parts entry";
    if delta > max_int - !previous then
      fail "multi_parts feature index overflow";
    let feature = !previous + delta in
    out := (feature, extra) :: !out;
    previous := feature;
    first := false
  done;
  Array.of_list (List.rev !out)

module For_testing = struct
  let path = path
end
