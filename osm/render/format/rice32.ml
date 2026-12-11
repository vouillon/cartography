let fail fmt = Printf.ksprintf (fun s -> raise (Bp32.Format_error s)) fmt

(* A quotient of [cap] or more is an escape. *)
let cap = 16

(* The bit length of [v >= 0], below 2{^32}, a bit at a time. *)
let bit_length_loop v =
  let n = ref 0 and x = ref v in
  if !x lsr 16 <> 0 then begin
    n := 16;
    x := !x lsr 16
  end;
  while !x <> 0 do
    incr n;
    x := !x lsr 1
  done;
  !n

(* The bit length of each byte. *)
let byte_length = Array.init 256 bit_length_loop

(* The same by bytes, the encoder's parameter search calling it for every escape. *)
let bit_length v =
  if v < 0x100 then byte_length.(v)
  else if v < 0x10000 then 8 + byte_length.(v lsr 8)
  else if v < 0x1000000 then 16 + byte_length.(v lsr 16)
  else bit_length_loop v

(* ---- Encoding ---- *)

(* Bits, little-endian, fewer than 8 pending in [cur]: with any int size (fields of at
   most 16 bits at a time). *)
type writer = { buf : Buffer.t; mutable cur : int; mutable nbits : int }

let writer n = { buf = Buffer.create n; cur = 0; nbits = 0 }

(* The [n <= 32] low bits of [v >= 0]. *)
let rec put w v n =
  if n > 16 then begin
    put w (v land 0xffff) 16;
    put w (v lsr 16) (n - 16)
  end
  else begin
    let acc = ref (w.cur lor ((v land ((1 lsl n) - 1)) lsl w.nbits)) and bits = ref (w.nbits + n) in
    while !bits >= 8 do
      Buffer.add_char w.buf (Char.unsafe_chr (!acc land 0xff));
      acc := !acc lsr 8;
      bits := !bits - 8
    done;
    w.cur <- !acc;
    w.nbits <- !bits
  end

(* Pads with zero bits to a byte. *)
let flush w =
  if w.nbits > 0 then begin
    Buffer.add_char w.buf (Char.unsafe_chr w.cur);
    w.cur <- 0;
    w.nbits <- 0
  end

let check_value v =
  if v < 0 || (Sys.int_size > 33 && v lsr 32 <> 0) then invalid_arg "Rice32.encode: value outside 0 .. 2^32 - 1"

(* The bits of the [m] values from [first] at parameter [k]: remainders (padded to a
   byte), unary, escapes; or, as soon as they exceed [limit], some number above it (the
   sum so far: it only grows). *)
let cost a first m k limit =
  let bits = ref (8 * (((m * k) + 7) / 8)) and i = ref first in
  let stop = first + m in
  while !i < stop && !bits <= limit do
    let q = Array.unsafe_get a !i lsr k in
    bits := !bits + if q < cap then q + 1 else cap + 1 + 6 + bit_length (q - cap);
    incr i
  done;
  !bits

(* The smallest [k] in [0 .. w] of fewest bits ({!cost}) for the [m] values from
   [first], [w] the bit length of the largest: the choice of trying every [k] in turn.
   A first [k] about the bit length of their mean bounds the others: a [k] is costed
   only until its bits pass the best so far (or reach it, above the best [k]), and none
   is tried above the best once its remainders and the unary stream's ones alone (a bit
   per value) reach the best: they only grow with [k]. *)
let parameter a first m =
  let o = ref 0 and sum = ref 0 in
  for i = first to first + m - 1 do
    let v = Array.unsafe_get a i in
    o := !o lor v;
    (* A 32nd of each: no overflow with 31- or 32-bit ints. *)
    sum := !sum + (v lsr 5)
  done;
  let w = bit_length !o in
  let guess = Int.min w (bit_length !sum) in
  let best = ref guess and best_bits = ref (cost a first m guess max_int) in
  (try
     for k = 0 to w do
       if k > !best && (8 * (((m * k) + 7) / 8)) + m >= !best_bits then raise Exit;
       if k <> guess then begin
         (* Below the best, as few bits win (the smaller k); above, fewer only. *)
         let limit = if k < !best then !best_bits else !best_bits - 1 in
         let b = cost a first m k limit in
         if b <= limit then begin
           best := k;
           best_bits := b
         end
       end
     done
   with Exit -> ());
  !best

let encode values =
  let n = Array.length values in
  Array.iter check_value values;
  let unary = writer (n / 2) and blocks = writer (2 * n) and esc = writer 16 in
  let first = ref 0 in
  while !first < n do
    let m = Int.min 32 (n - !first) in
    let last = !first + m - 1 in
    let k = parameter values !first m in
    put blocks k 8;
    for i = !first to last do
      let v = values.(i) in
      let q = v lsr k in
      put blocks (v land ((1 lsl k) - 1)) k;
      let c = Int.min q cap in
      put unary (1 lsl c) (c + 1);
      if q >= cap then begin
        let l = bit_length (q - cap) in
        put esc l 6;
        put esc (q - cap) l
      end
    done;
    flush blocks;
    first := !first + m
  done;
  flush unary;
  flush esc;
  let b = Buffer.create (Buffer.length unary.buf + Buffer.length blocks.buf + Buffer.length esc.buf + 4) in
  Bp32.put_uleb128 b (Int64.of_int (Buffer.length unary.buf));
  Buffer.add_buffer b unary.buf;
  Buffer.add_buffer b blocks.buf;
  Buffer.add_buffer b esc.buf;
  Buffer.contents b

(* ---- Decoding ---- *)

(* Trailing zeros of a non-zero byte. *)
let ctz =
  Array.init 256 (fun c ->
      let rec go t = if t >= 8 || (c lsr t) land 1 = 1 then t else go (t + 1) in
      go 0)

let int_bits = ref Sys.int_size

(* The largest value: 2{^32} - 1, or [max_int] (of [!int_bits]) where ints are
   narrower. *)
let limit () =
  if !int_bits > 33 then (1 lsl 32) - 1 else if !int_bits = Sys.int_size then max_int else (1 lsl (!int_bits - 1)) - 1

(* The largest quotient at [k]: [limit lsr k], without shifting by the int size or more. *)
let room limit k = if k >= !int_bits - 1 then 0 else limit lsr k

(* Unsigned LEB128 within [!p .. stop - 1], as {!Bp32.get_uleb128} reads it. *)
let get_uleb s p stop =
  let value = ref 0L and shift = ref 0 and continue = ref true in
  while !continue do
    if !p >= stop || !shift >= 64 then fail "truncated or overlong unary length";
    let c = Char.code (String.unsafe_get s !p) in
    incr p;
    if !shift = 63 && c > 1 then fail "overlong unary length";
    value := Int64.logor !value (Int64.shift_left (Int64.of_int (c land 0x7f)) !shift);
    continue := c land 0x80 <> 0;
    shift := !shift + 7
  done;
  !value

(* The quotients (capped at 16) of the unary stream [s.[u0 .. u1 - 1]] into
   [out.(dst .. dst + count - 1)]: exactly [count] ones, at most 16 zeros before each.
   (A function of its own: its variables stay in registers.) *)
let unary s u0 u1 ~count out ~dst =
  let k = ref 0 and run = ref 0 in
  for i = u0 to u1 - 1 do
    let c = Char.code (String.unsafe_get s i) in
    if c = 0 then begin
      run := !run + 8;
      if !run > cap then fail "unary: more than 16 zero bits before a one"
    end
    else begin
      let c = ref c and base = ref 0 in
      while !c <> 0 do
        let t = Array.unsafe_get ctz !c in
        let q = !run + t - !base in
        if q > cap then fail "unary: more than 16 zero bits before a one";
        if !k >= count then fail "unary: more quotients than the %d values" count;
        Array.unsafe_set out (dst + !k) q;
        incr k;
        c := !c land (!c - 1);
        base := t + 1;
        run := 0
      done;
      run := 8 - !base
    end
  done;
  if !k <> count then fail "unary: %d quotients for %d values" !k count

let decode_into s ~pos ~len ~count out ~dst =
  if count < 0 || dst < 0 || dst > Array.length out - count then invalid_arg "Rice32.decode_into";
  if pos < 0 || len < 0 || pos > String.length s - len then invalid_arg "Rice32.decode_into: range";
  let stop = pos + len in
  let limit = limit () in
  let rooms = Array.init 33 (room limit) in
  let p = ref pos in
  let u = get_uleb s p stop in
  if Int64.unsigned_compare u (Int64.of_int (stop - !p)) > 0 then fail "unary stream beyond the section";
  let u0 = !p in
  let u1 = u0 + Int64.to_int u in
  (* 1. The quotients (capped at 16) into [out]. *)
  unary s u0 u1 ~count out ~dst;
  if u1 > u0 && String.unsafe_get s (u1 - 1) = '\000' then fail "unary: trailing zero byte";
  (* 2. The blocks: remainders, combined with the quotients; escapes noted. *)
  let too_large q kb = fail "value of quotient %d at k = %d: over 2^32 - 1 or an int here" q kb in
  let at = ref u1 and rem = Array.make 32 0 and escaped = ref [] in
  let first = ref 0 in
  while !first < count do
    let m = min 32 (count - !first) in
    if !at >= stop then fail "truncated remainder block";
    let kb = Char.code (String.unsafe_get s !at) in
    incr at;
    if kb > 32 then fail "invalid parameter k = %d" kb;
    let bytes = ((m * kb) + 7) lsr 3 in
    if bytes > stop - !at then fail "truncated remainder block";
    Bp32.unpack_block s ~src:!at ~n:m ~bw:kb rem ~dst:0;
    at := !at + bytes;
    (* A remainder may exceed [limit] only where ints are narrower than [kb + 1] bits
       (there unpack_block refuses it, but not with a simulated [!int_bits]). *)
    if kb >= !int_bits - 1 then
      for j = 0 to m - 1 do
        if Array.unsafe_get rem j > limit then fail "remainder %d: over an int here" (Array.unsafe_get rem j)
      done;
    (* [q <= room] ([limit lsr k]) makes [q * 2^k + r] at most [limit] (all ones), [r]
       being at most [limit]. A quotient of 16 is an escape: its remainder stored, its
       index and [k] noted. *)
    let room = Array.unsafe_get rooms kb and base = dst + !first in
    for j = 0 to m - 1 do
      let i = base + j in
      let q = Array.unsafe_get out i and r = Array.unsafe_get rem j in
      if q = cap then begin
        escaped := (i, kb) :: !escaped;
        Array.unsafe_set out i r
      end
      else if q > room then too_large q kb
      else Array.unsafe_set out i ((q lsl kb) lor r)
    done;
    first := !first + m
  done;
  (* 3. The escapes, in value order: the rest of the section, exactly. *)
  let e0 = !at in
  let nbits = 8 * (stop - e0) and bit = ref 0 in
  let get n =
    if n > nbits - !bit then fail "truncated escape stream";
    let v = ref 0L in
    for j = 0 to n - 1 do
      let b = !bit + j in
      if (Char.code (String.unsafe_get s (e0 + (b lsr 3))) lsr (b land 7)) land 1 = 1 then
        v := Int64.logor !v (Int64.shift_left 1L j)
    done;
    bit := !bit + n;
    !v
  in
  List.iter
    (fun (i, kb) ->
      let l = Int64.to_int (get 6) in
      if l > 32 then fail "escape of %d bits" l;
      let q = Int64.add (Int64.of_int cap) (get l) in
      let r = Array.unsafe_get out i in
      if Int64.compare q (Int64.of_int rooms.(kb)) > 0 then fail "escaped value over 2^32 - 1 or an int here";
      Array.unsafe_set out i ((Int64.to_int q lsl kb) lor r))
    (List.rev !escaped);
  if (!bit + 7) / 8 <> stop - e0 then fail "escape stream: %d bytes for %d bits" (stop - e0) !bit;
  if !bit land 7 <> 0 && Char.code (String.unsafe_get s (stop - 1)) lsr (!bit land 7) <> 0 then
    fail "escape stream: non-zero padding bits"

let decode s ~count =
  if count < 0 then invalid_arg "Rice32.decode: negative count";
  (* A one bit per value in the unary stream: checked before allocating. *)
  if count / 8 > String.length s then fail "unary: %d values in %d bytes" count (String.length s);
  let out = Array.make count 0 in
  decode_into s ~pos:0 ~len:(String.length s) ~count out ~dst:0;
  out

let decode_zigzag s ~count =
  let out = decode s ~count in
  for i = 0 to count - 1 do
    Array.unsafe_set out i (Bp32.unzigzag32 (Array.unsafe_get out i))
  done;
  out

module For_testing = struct
  let int_bits = int_bits
end
