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
let[@inline always] bit_length v =
  if v < 0x100 then Array.unsafe_get byte_length v
  else if v < 0x10000 then 8 + Array.unsafe_get byte_length (v lsr 8)
  else if v < 0x1000000 then 16 + Array.unsafe_get byte_length (v lsr 16)
  else 24 + Array.unsafe_get byte_length (v lsr 24)

(* ---- Encoding ---- *)

let fast64 = Sys.int_size >= 63

(* Growable byte buffer with pending low bits in [cur] ([nbits] bits). *)
type writer = {
  mutable b : bytes;
  mutable pos : int;
  mutable cur : int;
  mutable nbits : int;
}

let writer n = { b = Bytes.create (max 16 n); pos = 0; cur = 0; nbits = 0 }

let[@inline never] grow_writer w need =
  let cap = ref (Bytes.length w.b) in
  while !cap < need do
    cap := !cap * 2
  done;
  let b' = Bytes.create !cap in
  Bytes.blit w.b 0 b' 0 w.pos;
  w.b <- b'

let[@inline always] ensure_writer w extra =
  let need = w.pos + extra in
  if need > Bytes.length w.b then grow_writer w need

(* The [n <= 32] low bits of [v >= 0]. *)
let rec put w v n =
  if fast64 then begin
    ensure_writer w 8;
    let mask = if n >= 32 then 0xffff_ffff else (1 lsl n) - 1 in
    let acc = ref (w.cur lor ((v land mask) lsl w.nbits))
    and bits = ref (w.nbits + n) in
    let p = ref w.pos and b = w.b in
    while !bits >= 32 do
      Bytes.set_int32_le b !p (Int32.of_int !acc);
      p := !p + 4;
      acc := !acc lsr 32;
      bits := !bits - 32
    done;
    while !bits >= 8 do
      Bytes.unsafe_set b !p (Char.unsafe_chr (!acc land 0xff));
      incr p;
      acc := !acc lsr 8;
      bits := !bits - 8
    done;
    w.pos <- !p;
    w.cur <- !acc;
    w.nbits <- !bits
  end
  else if n > 16 then begin
    put w (v land 0xffff) 16;
    put w (v lsr 16) (n - 16)
  end
  else begin
    ensure_writer w 4;
    let acc = ref (w.cur lor ((v land ((1 lsl n) - 1)) lsl w.nbits))
    and bits = ref (w.nbits + n) in
    let p = ref w.pos and b = w.b in
    while !bits >= 8 do
      Bytes.unsafe_set b !p (Char.unsafe_chr (!acc land 0xff));
      incr p;
      acc := !acc lsr 8;
      bits := !bits - 8
    done;
    w.pos <- !p;
    w.cur <- !acc;
    w.nbits <- !bits
  end

(* Pads with zero bits to a byte. *)
let flush w =
  if w.nbits > 0 then begin
    ensure_writer w 8;
    let acc = ref w.cur and bits = ref w.nbits and p = ref w.pos and b = w.b in
    while !bits >= 8 do
      Bytes.unsafe_set b !p (Char.unsafe_chr (!acc land 0xff));
      incr p;
      acc := !acc lsr 8;
      bits := !bits - 8
    done;
    if !bits > 0 then begin
      Bytes.unsafe_set b !p (Char.unsafe_chr !acc);
      incr p
    end;
    w.pos <- !p;
    w.cur <- 0;
    w.nbits <- 0
  end

let check_value v =
  if v < 0 || (Sys.int_size > 33 && v lsr 32 <> 0) then
    invalid_arg "Rice32.encode: value outside 0 .. 2^32 - 1"

(* The bits of the [m] values from [first] at parameter [k]: remainders (padded to a
   byte), unary, escapes; or, as soon as they exceed [limit], some number above it (the
   sum so far: it only grows). *)
let cost a first m k limit =
  let bits = ref (((m * k) + 7) land lnot 7) and i = ref first in
  let stop = first + m in
  while !i < stop && !bits <= limit do
    let q = Array.unsafe_get a !i lsr k in
    bits := !bits + if q < cap then q + 1 else cap + 1 + 6 + bit_length (q - cap);
    incr i
  done;
  !bits

(* The smallest [k] in [0 .. w] of fewest bits ({!cost}) for the [m] values from
   [first], [w] the bit length of the largest. Uses a 1-pass bit-length histogram to
   compute an O(1) exact lower bound per [k] and skips any [k] whose lower bound cannot
   beat the current best. *)
let parameter cnt suf a first m =
  let o = ref 0 and sum = ref 0 in
  for i = first to first + m - 1 do
    let v = Array.unsafe_get a i in
    o := !o lor v;
    sum := !sum + (v lsr 5);
    let bl = bit_length v in
    Array.unsafe_set cnt bl (Array.unsafe_get cnt bl + 1)
  done;
  let w = bit_length !o in
  if w = 0 then begin
    Array.unsafe_set cnt 0 0;
    0
  end
  else begin
    let s = ref 0 in
    for b = w downto 0 do
      s := !s + Array.unsafe_get cnt b;
      Array.unsafe_set suf b !s
    done;
    for b = w + 1 to w + 5 do
      Array.unsafe_set cnt b 0;
      Array.unsafe_set suf b 0
    done;
    let guess = Int.min w (bit_length !sum) in
    let best = ref guess and best_bits = ref (cost a first m guess max_int) in
    let[@inline always] try_k k =
      let limit = if k < !best then !best_bits else !best_bits - 1 in
      let rem_bits = ((m * k) + 7) land lnot 7 in
      let lb =
        rem_bits + m
        + Array.unsafe_get cnt (k + 1)
        + (Array.unsafe_get cnt (k + 2) lsl 1)
        + (Array.unsafe_get cnt (k + 3) lsl 2)
        + (Array.unsafe_get cnt (k + 4) lsl 3)
        + (22 * Array.unsafe_get suf (k + 5))
      in
      if lb <= limit then begin
        let b = if k >= w - 1 then lb else cost a first m k limit in
        if b <= limit then begin
          best := k;
          best_bits := b
        end
      end
    in
    if guess > 0 then try_k (guess - 1);
    if guess < w then try_k (guess + 1);
    let k = ref 0 in
    let stop = ref false in
    while !k <= w && not !stop do
      let kk = !k in
      if kk > !best && (((m * kk) + 7) land lnot 7) + m >= !best_bits then
        stop := true
      else begin
        if kk <> guess && kk <> guess - 1 && kk <> guess + 1 then try_k kk;
        incr k
      end
    done;
    for b = 0 to w do
      Array.unsafe_set cnt b 0
    done;
    !best
  end

let[@inline always] zigzag32_fast d =
  if fast64 && (d < -(1 lsl 31) || d >= 1 lsl 31) then
    invalid_arg "Bp32.zigzag32: outside the i32 range";
  if d >= 0 then d lsl 1 else (-d lsl 1) - 1

let encode_gen ~zigzag values =
  let n = Array.length values in
  if not zigzag then
    for i = 0 to n - 1 do
      check_value (Array.unsafe_get values i)
    done;
  let unary = writer ((n / 2) + 16)
  and blocks = writer ((2 * n) + 16)
  and esc = writer 16 in
  let cnt = Array.make 38 0 and suf = Array.make 38 0 in
  let blk = if zigzag then Array.make 32 0 else [||] in
  let first = ref 0 in
  while !first < n do
    let m = Int.min 32 (n - !first) in
    let arr, base =
      if zigzag then begin
        let f = !first in
        for j = 0 to m - 1 do
          let z = zigzag32_fast (Array.unsafe_get values (f + j)) in
          Array.unsafe_set blk j z
        done;
        (blk, 0)
      end
      else (values, !first)
    in
    let k = parameter cnt suf arr base m in
    if fast64 then begin
      ensure_writer blocks (1 + (((m * k) + 7) lsr 3) + 8);
      ensure_writer unary ((m * 3) + 8);
      let bb = blocks.b and bp = ref blocks.pos in
      Bytes.unsafe_set bb !bp (Char.unsafe_chr k);
      incr bp;
      let ub = unary.b and up = ref unary.pos in
      let u_acc = ref unary.cur and u_bits = ref unary.nbits in
      if k = 0 then begin
        for j = 0 to m - 1 do
          let q = Array.unsafe_get arr (base + j) in
          let c = if q < cap then q else cap in
          u_acc := !u_acc lor (1 lsl (!u_bits + c));
          u_bits := !u_bits + c + 1;
          if !u_bits >= 32 then begin
            Bytes.set_int32_le ub !up (Int32.of_int !u_acc);
            up := !up + 4;
            u_acc := !u_acc lsr 32;
            u_bits := !u_bits - 32
          end;
          if q >= cap then begin
            let d = q - cap in
            let l = bit_length d in
            put esc l 6;
            put esc d l
          end
        done
      end
      else begin
        let b_acc = ref 0 and b_bits = ref 0 in
        let mask = if k >= 32 then 0xffff_ffff else (1 lsl k) - 1 in
        for j = 0 to m - 1 do
          let v = Array.unsafe_get arr (base + j) in
          let q = v lsr k in
          b_acc := !b_acc lor ((v land mask) lsl !b_bits);
          b_bits := !b_bits + k;
          if !b_bits >= 32 then begin
            Bytes.set_int32_le bb !bp (Int32.of_int !b_acc);
            bp := !bp + 4;
            b_acc := !b_acc lsr 32;
            b_bits := !b_bits - 32
          end;
          let c = if q < cap then q else cap in
          u_acc := !u_acc lor (1 lsl (!u_bits + c));
          u_bits := !u_bits + c + 1;
          if !u_bits >= 32 then begin
            Bytes.set_int32_le ub !up (Int32.of_int !u_acc);
            up := !up + 4;
            u_acc := !u_acc lsr 32;
            u_bits := !u_bits - 32
          end;
          if q >= cap then begin
            let d = q - cap in
            let l = bit_length d in
            put esc l 6;
            put esc d l
          end
        done;
        while !b_bits >= 8 do
          Bytes.unsafe_set bb !bp (Char.unsafe_chr (!b_acc land 0xff));
          incr bp;
          b_acc := !b_acc lsr 8;
          b_bits := !b_bits - 8
        done;
        if !b_bits > 0 then begin
          Bytes.unsafe_set bb !bp (Char.unsafe_chr !b_acc);
          incr bp
        end
      end;
      blocks.pos <- !bp;
      unary.pos <- !up;
      unary.cur <- !u_acc;
      unary.nbits <- !u_bits
    end
    else begin
      (* 31-bit (wasm_of_ocaml) and 32-bit (js_of_ocaml) fast path: unboxed int
         accumulators for unary (<= 24 bits) and k <= 22 remainders (<= 29 bits). *)
      ensure_writer unary ((m * 3) + 4);
      let ub = unary.b and up = ref unary.pos in
      let u_acc = ref unary.cur and u_bits = ref unary.nbits in
      if k = 0 then begin
        ensure_writer blocks 2;
        Bytes.unsafe_set blocks.b blocks.pos '\000';
        blocks.pos <- blocks.pos + 1;
        for j = 0 to m - 1 do
          let q = Array.unsafe_get arr (base + j) in
          let c = if q < cap then q else cap in
          u_acc := !u_acc lor (1 lsl (!u_bits + c));
          u_bits := !u_bits + c + 1;
          while !u_bits >= 8 do
            Bytes.unsafe_set ub !up (Char.unsafe_chr (!u_acc land 0xff));
            incr up;
            u_acc := !u_acc lsr 8;
            u_bits := !u_bits - 8
          done;
          if q >= cap then begin
            let d = q - cap in
            let l = bit_length d in
            put esc l 6;
            put esc d l
          end
        done
      end
      else if k <= 22 then begin
        ensure_writer blocks (1 + (((m * k) + 7) lsr 3) + 4);
        let bb = blocks.b and bp = ref blocks.pos in
        Bytes.unsafe_set bb !bp (Char.unsafe_chr k);
        incr bp;
        let b_acc = ref 0 and b_bits = ref 0 in
        let mask = (1 lsl k) - 1 in
        for j = 0 to m - 1 do
          let v = Array.unsafe_get arr (base + j) in
          let q = v lsr k in
          b_acc := !b_acc lor ((v land mask) lsl !b_bits);
          b_bits := !b_bits + k;
          while !b_bits >= 8 do
            Bytes.unsafe_set bb !bp (Char.unsafe_chr (!b_acc land 0xff));
            incr bp;
            b_acc := !b_acc lsr 8;
            b_bits := !b_bits - 8
          done;
          let c = if q < cap then q else cap in
          u_acc := !u_acc lor (1 lsl (!u_bits + c));
          u_bits := !u_bits + c + 1;
          while !u_bits >= 8 do
            Bytes.unsafe_set ub !up (Char.unsafe_chr (!u_acc land 0xff));
            incr up;
            u_acc := !u_acc lsr 8;
            u_bits := !u_bits - 8
          done;
          if q >= cap then begin
            let d = q - cap in
            let l = bit_length d in
            put esc l 6;
            put esc d l
          end
        done;
        if !b_bits > 0 then begin
          Bytes.unsafe_set bb !bp (Char.unsafe_chr !b_acc);
          incr bp
        end;
        blocks.pos <- !bp
      end
      else begin
        put blocks k 8;
        let mask = if k >= Sys.int_size - 1 then max_int else (1 lsl k) - 1 in
        for j = 0 to m - 1 do
          let v = Array.unsafe_get arr (base + j) in
          let q = v lsr k in
          put blocks (v land mask) k;
          let c = if q < cap then q else cap in
          u_acc := !u_acc lor (1 lsl (!u_bits + c));
          u_bits := !u_bits + c + 1;
          while !u_bits >= 8 do
            Bytes.unsafe_set ub !up (Char.unsafe_chr (!u_acc land 0xff));
            incr up;
            u_acc := !u_acc lsr 8;
            u_bits := !u_bits - 8
          done;
          if q >= cap then begin
            let d = q - cap in
            let l = bit_length d in
            put esc l 6;
            put esc d l
          end
        done;
        flush blocks
      end;
      unary.pos <- !up;
      unary.cur <- !u_acc;
      unary.nbits <- !u_bits
    end;
    first := !first + m
  done;
  flush unary;
  flush esc;
  let ulen = unary.pos and blen = blocks.pos and elen = esc.pos in
  let hbuf = Buffer.create 8 in
  Bp32.put_uleb128 hbuf (Int64.of_int ulen);
  let hlen = Buffer.length hbuf in
  let out = Bytes.create (hlen + ulen + blen + elen) in
  Bytes.blit_string (Buffer.contents hbuf) 0 out 0 hlen;
  Bytes.blit unary.b 0 out hlen ulen;
  Bytes.blit blocks.b 0 out (hlen + ulen) blen;
  Bytes.blit esc.b 0 out (hlen + ulen + blen) elen;
  Bytes.unsafe_to_string out

let encode values = encode_gen ~zigzag:false values
let encode_zigzag values = encode_gen ~zigzag:true values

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
  if !int_bits > 33 then (1 lsl 32) - 1
  else if !int_bits = Sys.int_size then max_int
  else (1 lsl (!int_bits - 1)) - 1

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
    value :=
      Int64.logor !value (Int64.shift_left (Int64.of_int (c land 0x7f)) !shift);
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
        if !k >= count then
          fail "unary: more quotients than the %d values" count;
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
  if count < 0 || dst < 0 || dst > Array.length out - count then
    invalid_arg "Rice32.decode_into";
  if pos < 0 || len < 0 || pos > String.length s - len then
    invalid_arg "Rice32.decode_into: range";
  let stop = pos + len in
  let limit = limit () in
  let rooms = Array.init 33 (room limit) in
  let p = ref pos in
  let u = get_uleb s p stop in
  if Int64.unsigned_compare u (Int64.of_int (stop - !p)) > 0 then
    fail "unary stream beyond the section";
  let u0 = !p in
  let u1 = u0 + Int64.to_int u in
  (* 1. The quotients (capped at 16) into [out]. *)
  unary s u0 u1 ~count out ~dst;
  if u1 > u0 && Char.equal (String.unsafe_get s (u1 - 1)) '\000' then
    fail "unary: trailing zero byte";
  (* 2. The blocks: remainders, combined with the quotients; escapes noted. *)
  let too_large q kb =
    fail "value of quotient %d at k = %d: over 2^32 - 1 or an int here" q kb
  in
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
        if Array.unsafe_get rem j > limit then
          fail "remainder %d: over an int here" (Array.unsafe_get rem j)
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
      if
        (Char.code (String.unsafe_get s (e0 + (b lsr 3))) lsr (b land 7)) land 1
        = 1
      then v := Int64.logor !v (Int64.shift_left 1L j)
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
      if Int64.compare q (Int64.of_int rooms.(kb)) > 0 then
        fail "escaped value over 2^32 - 1 or an int here";
      Array.unsafe_set out i ((Int64.to_int q lsl kb) lor r))
    (List.rev !escaped);
  if (!bit + 7) / 8 <> stop - e0 then
    fail "escape stream: %d bytes for %d bits" (stop - e0) !bit;
  if
    !bit land 7 <> 0
    && Char.code (String.unsafe_get s (stop - 1)) lsr (!bit land 7) <> 0
  then fail "escape stream: non-zero padding bits"

let decode s ~count =
  if count < 0 then invalid_arg "Rice32.decode: negative count";
  (* A one bit per value in the unary stream: checked before allocating. *)
  if count / 8 > String.length s then
    fail "unary: %d values in %d bytes" count (String.length s);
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
