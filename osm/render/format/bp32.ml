exception Format_error of string

let fail fmt = Printf.ksprintf (fun s -> raise (Format_error s)) fmt

let width v =
  if v < 0 then invalid_arg "Bp32.encode: negative value";
  let n = ref 0 and x = ref v in
  while !x <> 0 do
    incr n;
    x := !x lsr 1
  done;
  min 32 !n

let encode values =
  let out = Buffer.create (Array.length values / 2) in
  let first = ref 0 in
  while !first < Array.length values do
    let n = min 32 (Array.length values - !first) in
    let bw = ref 0 in
    for i = 0 to n - 1 do
      let v = values.(!first + i) in
      if v < 0 then invalid_arg "Bp32.encode: negative value";
      bw := max !bw (width v)
    done;
    Buffer.add_char out (Char.chr !bw);
    if !bw > 0 then begin
      let acc = ref 0L and bits = ref 0 in
      for i = 0 to n - 1 do
        let v = Int64.of_int values.(!first + i) in
        acc := Int64.logor !acc (Int64.shift_left v !bits);
        bits := !bits + !bw;
        while !bits >= 8 do
          Buffer.add_char out (Char.chr (Int64.to_int (Int64.logand !acc 0xffL)));
          acc := Int64.shift_right_logical !acc 8;
          bits := !bits - 8
        done
      done;
      if !bits > 0 then Buffer.add_char out (Char.chr (Int64.to_int !acc))
    end;
    first := !first + n
  done;
  Buffer.contents out

let decode s ~count =
  if count < 0 then invalid_arg "Bp32.decode: negative count";
  let out = Array.make count 0 in
  let pos = ref 0 and dst = ref 0 in
  while !dst < count do
    if !pos >= String.length s then fail "truncated block header";
    let n = min 32 (count - !dst) in
    let bw = Char.code (String.unsafe_get s !pos) in
    incr pos;
    if bw > 32 then fail "invalid bit width %d" bw;
    let bytes = (n * bw + 7) / 8 in
    if bytes > String.length s - !pos then fail "truncated block payload";
    if bw = 0 then ()
    else begin
      let acc = ref 0L and bits = ref 0 and src = ref !pos in
      let read_byte () =
        let v = Char.code (String.unsafe_get s !src) in
        incr src;
        v
      in
      for i = 0 to n - 1 do
        while !bits < bw do
          acc := Int64.logor !acc (Int64.shift_left (Int64.of_int (read_byte ())) !bits);
          bits := !bits + 8
        done;
        let mask = if bw = 32 then 0xffff_ffffL else Int64.pred (Int64.shift_left 1L bw) in
        out.(!dst + i) <- Int64.to_int (Int64.logand !acc mask);
        acc := Int64.shift_right_logical !acc bw;
        bits := !bits - bw
      done;
      if !bits > 0 && Int64.logand !acc (Int64.pred (Int64.shift_left 1L !bits)) <> 0L then
        fail "non-zero padding bits"
    end;
    pos := !pos + bytes;
    dst := !dst + n
  done;
  if !pos <> String.length s then fail "trailing bytes";
  out

let zigzag32 d =
  let d = Int64.of_int d in
  Int64.to_int (Int64.logand (Int64.logxor (Int64.shift_left d 1) (Int64.shift_right d 63)) 0xffff_ffffL)

let unzigzag32 z =
  let z = Int64.logand (Int64.of_int z) 0xffff_ffffL in
  Int64.to_int (Int64.logxor (Int64.shift_right_logical z 1) (Int64.neg (Int64.logand z 1L)))

let put_uleb128 b v =
  if v < 0L then invalid_arg "Bp32.put_uleb128: negative value";
  let v = ref v in
  while !v >= 0x80L do
    Buffer.add_char b (Char.chr (Int64.to_int (Int64.logor (Int64.logand !v 0x7fL) 0x80L)));
    v := Int64.shift_right_logical !v 7
  done;
  Buffer.add_char b (Char.chr (Int64.to_int !v))

let get_uleb128 s ~pos =
  let value = ref 0L and shift = ref 0 in
  let done_ = ref false in
  while not !done_ do
    if !pos >= String.length s || !shift >= 64 then fail "truncated or overlong uleb128";
    let c = Char.code (String.unsafe_get s !pos) in
    incr pos;
    if !shift = 63 && c > 1 then fail "overlong uleb128";
    value := Int64.logor !value (Int64.shift_left (Int64.of_int (c land 0x7f)) !shift);
    done_ := c land 0x80 = 0;
    shift := !shift + 7
  done;
  !value

let encode_rle3 values =
  let out = Buffer.create (Array.length values) in
  let i = ref 0 in
  while !i < Array.length values do
    let v = values.(!i) in
    if v < 0 || v > 7 then invalid_arg "Bp32.encode_rle3: value outside 0..7";
    let j = ref (!i + 1) in
    while !j < Array.length values && values.(!j) = v && !j - !i < 32 do
      incr j
    done;
    Buffer.add_char out (Char.chr ((v lsl 5) lor (!j - !i - 1)));
    i := !j
  done;
  Buffer.contents out

let decode_rle3 s ~count =
  if count < 0 then invalid_arg "Bp32.decode_rle3: negative count";
  let out = Array.make count 0 and dst = ref 0 in
  String.iter
    (fun c ->
      let v = Char.code c lsr 5 and n = (Char.code c land 31) + 1 in
      if !dst + n > count then fail "RLE exceeds feature count";
      for i = 0 to n - 1 do out.(!dst + i) <- v done;
      dst := !dst + n)
    s;
  if !dst <> count then fail "RLE feature count mismatch";
  out

let zigzag64 d = Int64.logxor (Int64.shift_left d 1) (Int64.shift_right d 63)

let unzigzag64 z = Int64.logxor (Int64.shift_right_logical z 1) (Int64.neg (Int64.logand z 1L))

let encode_deltas64 values =
  let out = Buffer.create (Array.length values * 2) in
  let last = ref 0L in
  Array.iter
    (fun id ->
      put_uleb128 out (zigzag64 (Int64.sub id !last));
      last := id)
    values;
  Buffer.contents out

let decode_deltas64 s ~count =
  if count < 0 then invalid_arg "Bp32.decode_deltas64: negative count";
  let out = Array.make count 0L and pos = ref 0 and last = ref 0L in
  for i = 0 to count - 1 do
    let z = get_uleb128 s ~pos in
    let d = unzigzag64 z in
    let id = Int64.add !last d in
    (* Overflow is malformed rather than silently wrapping the metadata. *)
    if (d > 0L && id < !last) || (d < 0L && id > !last) then fail "feature id delta overflow";
    out.(i) <- id;
    last := id
  done;
  if !pos <> String.length s then fail "trailing feature id bytes";
  out

let encode_multi_parts entries =
  let out = Buffer.create (List.length entries * 2) and previous = ref 0 and first = ref true in
  List.iter
    (fun (feature, extra) ->
      if feature < 0 || (not !first && feature <= !previous) || extra < 1 then
        invalid_arg "Bp32.encode_multi_parts: invalid entry";
      put_uleb128 out (Int64.of_int (feature - !previous));
      put_uleb128 out (Int64.of_int extra);
      previous := feature;
      first := false)
    entries;
  Buffer.contents out

let decode_multi_parts s =
  let pos = ref 0 and previous = ref 0 and first = ref true and out = ref [] in
  while !pos < String.length s do
    let delta = get_uleb128 s ~pos and extra = get_uleb128 s ~pos in
    if (not !first && delta < 1L) || extra < 1L then fail "invalid multi_parts entry";
    let feature =
      try Int64.to_int (Int64.add (Int64.of_int !previous) delta)
      with _ -> fail "multi_parts feature index overflow"
    in
    if (not !first && feature <= !previous) then fail "multi_parts indices not increasing";
    out := (feature, Int64.to_int extra) :: !out;
    previous := feature;
    first := false
  done;
  List.rev !out
