(* deflate.c (deflate_slow, longest_match) and trees.c of zlib, with the parameters of
   level 6: good_length 8, max_lazy 16, nice_length 128, max_chain 128; lit_bufsize 16384
   (memLevel 8), hash of 15 bits.

   zlib slides its input through a window of 64 kB; here the input is read in place, at
   absolute positions. The two agree: a match is never longer than the bytes left and
   zlib refills its window as soon as it holds less than 262 bytes, which is more than a
   match and the strings hashed after it; and what a slide forgets is out of reach
   anyway ([max_dist]), but for position 0, which zlib never matches either (its NIL). *)

let w_mask = 32767
let min_lookahead = 262
let max_dist = 32768 - min_lookahead
let good_match = 8
let max_lazy = 16
let nice_match = 128
let max_chain = 128
let too_far = 4096

(* Symbols per block. *)
let block_symbols = 16383

(* ---- The tables of the format ---- *)

let l_codes = 286
let d_codes = 30
let bl_codes = 19
let end_block = 256

let extra_lbits =
  [|
    0; 0; 0; 0; 0; 0; 0; 0; 1; 1; 1; 1; 2; 2; 2; 2; 3; 3; 3; 3; 4; 4; 4; 4; 5;
    5; 5; 5; 0;
  |]
[@@ocamlformat "disable"]

let extra_dbits =
  [|
    0; 0; 0; 0; 1; 1; 2; 2; 3; 3; 4; 4; 5; 5; 6; 6; 7; 7; 8; 8; 9; 9; 10; 10;
    11; 11; 12; 12; 13; 13;
  |]
[@@ocamlformat "disable"]

let extra_blbits =
  [| 0; 0; 0; 0; 0; 0; 0; 0; 0; 0; 0; 0; 0; 0; 0; 0; 2; 3; 7 |]
[@@ocamlformat "disable"]

let bl_order =
  [| 16; 17; 18; 0; 8; 7; 9; 6; 10; 5; 11; 4; 12; 3; 13; 2; 14; 1; 15 |]
[@@ocamlformat "disable"]

(* The code of each length (less 3) and the first length of each code; a length of 258
   has a code of its own. *)
let base_length = Array.make 29 0

let length_code =
  let t = Array.make 256 0 in
  let l = ref 0 in
  for code = 0 to 27 do
    base_length.(code) <- !l;
    for _ = 1 to 1 lsl extra_lbits.(code) do
      t.(!l) <- code;
      incr l
    done
  done;
  t.(255) <- 28;
  t

let base_dist = Array.make 30 0

(* As zlib: distances (less 1) below 256, then in units of 128. *)
let dist_code =
  let t = Array.make 512 0 in
  let d = ref 0 in
  for code = 0 to 15 do
    base_dist.(code) <- !d;
    for _ = 1 to 1 lsl extra_dbits.(code) do
      t.(!d) <- code;
      incr d
    done
  done;
  d := !d lsr 7;
  for code = 16 to 29 do
    base_dist.(code) <- !d lsl 7;
    for _ = 1 to 1 lsl (extra_dbits.(code) - 7) do
      t.(256 + !d) <- code;
      incr d
    done
  done;
  t

let d_code d = if d < 256 then dist_code.(d) else dist_code.(256 + (d lsr 7))

let bit_reverse code len =
  let r = ref 0 and c = ref code in
  for _ = 1 to len do
    r := (!r lsl 1) lor (!c land 1);
    c := !c lsr 1
  done;
  !r

(* The codes of a tree from its lengths. *)
let gen_codes ~len ~codes ~max_code bl_count =
  let next = Array.make 16 0 and code = ref 0 in
  for bits = 1 to 15 do
    code := (!code + bl_count.(bits - 1)) lsl 1;
    next.(bits) <- !code
  done;
  for n = 0 to max_code do
    let l = len.(n) in
    if l <> 0 then begin
      codes.(n) <- bit_reverse next.(l) l;
      next.(l) <- next.(l) + 1
    end
  done

let static_llen =
  Array.init 288 (fun n ->
      if n < 144 then 8 else if n < 256 then 9 else if n < 280 then 7 else 8)

let static_lcode =
  let codes = Array.make 288 0 and bl_count = Array.make 16 0 in
  Array.iter (fun l -> bl_count.(l) <- bl_count.(l) + 1) static_llen;
  gen_codes ~len:static_llen ~codes ~max_code:287 bl_count;
  codes

let static_dlen = Array.make 30 5
let static_dcode = Array.init 30 (fun n -> bit_reverse n 5)

(* ---- Trees ---- *)

let heap_size = (2 * l_codes) + 1

type tree = {
  freq : int array;
  len : int array;  (** One more than the symbols: a guard. *)
  codes : int array;
  dad : int array;
  static : int array;  (** The lengths of the static tree ([[||]]: none). *)
  extra : int array;
  extra_base : int;
  elems : int;
  max_length : int;
  mutable max_code : int;
}

let tree ~static ~extra ~extra_base ~elems ~max_length =
  {
    freq = Array.make heap_size 0;
    len = Array.make heap_size 0;
    codes = Array.make heap_size 0;
    dad = Array.make heap_size 0;
    static;
    extra;
    extra_base;
    elems;
    max_length;
    max_code = 0;
  }

type t = {
  out : Buffer.t;
  mutable bits : int;
  mutable n_bits : int;  (** Below 8 between two calls. *)
  l : tree;
  d : tree;
  bl : tree;
  heap : int array;
  depth : int array;
  mutable heap_len : int;
  mutable heap_max : int;
  bl_count : int array;
  mutable opt_len : int;
  mutable static_len : int;
  sym_dist : int array;  (** 0: a literal. *)
  sym_lc : int array;  (** The literal, or the length less 3. *)
  mutable syms : int;
}

let send t v n =
  t.bits <- t.bits lor (v lsl t.n_bits);
  t.n_bits <- t.n_bits + n;
  while t.n_bits >= 8 do
    Buffer.add_char t.out (Char.unsafe_chr (t.bits land 255));
    t.bits <- t.bits lsr 8;
    t.n_bits <- t.n_bits - 8
  done

let windup t = if t.n_bits > 0 then send t 0 (8 - t.n_bits)

let init_block t =
  Array.fill t.l.freq 0 l_codes 0;
  Array.fill t.d.freq 0 d_codes 0;
  Array.fill t.bl.freq 0 bl_codes 0;
  t.l.freq.(end_block) <- 1;
  t.opt_len <- 0;
  t.static_len <- 0;
  t.syms <- 0

let smaller t freq n m =
  freq.(n) < freq.(m) || (freq.(n) = freq.(m) && t.depth.(n) <= t.depth.(m))

let down_heap t freq k =
  let v = t.heap.(k) in
  let rec go k =
    let j = 2 * k in
    if j > t.heap_len then k
    else
      let j =
        if j < t.heap_len && smaller t freq t.heap.(j + 1) t.heap.(j) then j + 1
        else j
      in
      if smaller t freq v t.heap.(j) then k
      else begin
        t.heap.(k) <- t.heap.(j);
        go j
      end
  in
  let k = go k in
  t.heap.(k) <- v

(* The lengths of the codes, those beyond the longest allowed shortened. *)
let gen_bitlen t tr =
  let len = tr.len and freq = tr.freq in
  Array.fill t.bl_count 0 16 0;
  len.(t.heap.(t.heap_max)) <- 0;
  let overflow = ref 0 in
  for h = t.heap_max + 1 to heap_size - 1 do
    let n = t.heap.(h) in
    let bits = len.(tr.dad.(n)) + 1 in
    let bits =
      if bits > tr.max_length then begin
        incr overflow;
        tr.max_length
      end
      else bits
    in
    len.(n) <- bits;
    if n <= tr.max_code then begin
      t.bl_count.(bits) <- t.bl_count.(bits) + 1;
      let extra =
        if n >= tr.extra_base then tr.extra.(n - tr.extra_base) else 0
      in
      t.opt_len <- t.opt_len + (freq.(n) * (bits + extra));
      if Array.length tr.static > 0 then
        t.static_len <- t.static_len + (freq.(n) * (tr.static.(n) + extra))
    end
  done;
  if !overflow > 0 then begin
    while !overflow > 0 do
      let bits = ref (tr.max_length - 1) in
      while t.bl_count.(!bits) = 0 do
        decr bits
      done;
      t.bl_count.(!bits) <- t.bl_count.(!bits) - 1;
      t.bl_count.(!bits + 1) <- t.bl_count.(!bits + 1) + 2;
      t.bl_count.(tr.max_length) <- t.bl_count.(tr.max_length) - 1;
      overflow := !overflow - 2
    done;
    let h = ref heap_size in
    for bits = tr.max_length downto 1 do
      let n = ref t.bl_count.(bits) in
      while !n <> 0 do
        decr h;
        let m = t.heap.(!h) in
        if m <= tr.max_code then begin
          if len.(m) <> bits then begin
            t.opt_len <- t.opt_len + ((bits - len.(m)) * freq.(m));
            len.(m) <- bits
          end;
          decr n
        end
      done
    done
  end

let build_tree t tr =
  let freq = tr.freq in
  t.heap_len <- 0;
  t.heap_max <- heap_size;
  let max_code = ref (-1) in
  let push n =
    t.heap_len <- t.heap_len + 1;
    t.heap.(t.heap_len) <- n;
    t.depth.(n) <- 0
  in
  for n = 0 to tr.elems - 1 do
    if freq.(n) <> 0 then begin
      push n;
      max_code := n
    end
    else tr.len.(n) <- 0
  done;
  (* At least two codes. *)
  while t.heap_len < 2 do
    let n =
      if !max_code < 2 then begin
        incr max_code;
        !max_code
      end
      else 0
    in
    push n;
    freq.(n) <- 1;
    t.opt_len <- t.opt_len - 1;
    if Array.length tr.static > 0 then
      t.static_len <- t.static_len - tr.static.(n)
  done;
  tr.max_code <- !max_code;
  for k = t.heap_len / 2 downto 1 do
    down_heap t freq k
  done;
  let node = ref tr.elems in
  let take n =
    t.heap_max <- t.heap_max - 1;
    t.heap.(t.heap_max) <- n
  in
  let continue = ref true in
  while !continue do
    let n = t.heap.(1) in
    t.heap.(1) <- t.heap.(t.heap_len);
    t.heap_len <- t.heap_len - 1;
    down_heap t freq 1;
    let m = t.heap.(1) in
    take n;
    take m;
    freq.(!node) <- freq.(n) + freq.(m);
    t.depth.(!node) <- 1 + max t.depth.(n) t.depth.(m);
    tr.dad.(n) <- !node;
    tr.dad.(m) <- !node;
    t.heap.(1) <- !node;
    incr node;
    down_heap t freq 1;
    continue := t.heap_len >= 2
  done;
  take t.heap.(1);
  gen_bitlen t tr;
  gen_codes ~len:tr.len ~codes:tr.codes ~max_code:tr.max_code t.bl_count

(* The lengths of a tree as runs: [f ~previous length count] for each. *)
let runs tr f =
  let len = tr.len in
  len.(tr.max_code + 1) <- 0xffff;
  let previous = ref (-1) and count = ref 0 in
  let limits next current =
    if next = 0 then (138, 3) else if current = next then (6, 3) else (7, 4)
  in
  let limit = ref (limits len.(0) (-1)) in
  for n = 0 to tr.max_code do
    let current = len.(n) and next = len.(n + 1) in
    incr count;
    let max_count, min_count = !limit in
    if not (!count < max_count && current = next) then begin
      f ~previous:!previous ~min_count current !count;
      count := 0;
      previous := current;
      limit := limits next current
    end
  done

let scan_tree t tr =
  let freq = t.bl.freq in
  let add k n = freq.(k) <- freq.(k) + n in
  runs tr (fun ~previous ~min_count len count ->
      if count < min_count then add len count
      else if len <> 0 then begin
        if len <> previous then add len 1;
        add 16 1
      end
      else if count <= 10 then add 17 1
      else add 18 1)

let send_tree t tr =
  let code k = send t t.bl.codes.(k) t.bl.len.(k) in
  runs tr (fun ~previous ~min_count len count ->
      if count < min_count then
        for _ = 1 to count do
          code len
        done
      else if len <> 0 then begin
        let count =
          if len <> previous then begin
            code len;
            count - 1
          end
          else count
        in
        code 16;
        send t (count - 3) 2
      end
      else if count <= 10 then begin
        code 17;
        send t (count - 3) 3
      end
      else begin
        code 18;
        send t (count - 11) 7
      end)

let compress_block t ~lcodes ~llen ~dcodes ~dlen =
  for i = 0 to t.syms - 1 do
    let dist = t.sym_dist.(i) and lc = t.sym_lc.(i) in
    if dist = 0 then send t lcodes.(lc) llen.(lc)
    else begin
      let code = length_code.(lc) in
      send t lcodes.(code + 257) llen.(code + 257);
      let extra = extra_lbits.(code) in
      if extra <> 0 then send t (lc - base_length.(code)) extra;
      let dist = dist - 1 in
      let code = d_code dist in
      send t dcodes.(code) dlen.(code);
      let extra = extra_dbits.(code) in
      if extra <> 0 then send t (dist - base_dist.(code)) extra
    end
  done;
  send t lcodes.(end_block) llen.(end_block)

let flush_block t s ~first ~length ~last =
  let last = if last then 1 else 0 in
  build_tree t t.l;
  build_tree t t.d;
  scan_tree t t.l;
  scan_tree t t.d;
  build_tree t t.bl;
  let max_bl = ref 18 in
  while !max_bl >= 3 && t.bl.len.(bl_order.(!max_bl)) = 0 do
    decr max_bl
  done;
  t.opt_len <- t.opt_len + (3 * (!max_bl + 1)) + 14;
  let static = (t.static_len + 10) lsr 3 in
  let best = min static ((t.opt_len + 10) lsr 3) in
  (* A stored block has a length of 16 bits, enough: it holds hardly more bytes than
     symbols. *)
  if length + 4 <= best && length < 65536 then begin
    send t last 3;
    windup t;
    Buffer.add_uint16_le t.out length;
    Buffer.add_uint16_le t.out (length lxor 0xffff);
    Buffer.add_substring t.out s first length
  end
  else if static = best then begin
    send t (2 + last) 3;
    compress_block t ~lcodes:static_lcode ~llen:static_llen ~dcodes:static_dcode
      ~dlen:static_dlen
  end
  else begin
    send t (4 + last) 3;
    send t (t.l.max_code - 256) 5;
    send t t.d.max_code 5;
    send t (!max_bl - 3) 4;
    for k = 0 to !max_bl do
      send t t.bl.len.(bl_order.(k)) 3
    done;
    send_tree t t.l;
    send_tree t t.d;
    compress_block t ~lcodes:t.l.codes ~llen:t.l.len ~dcodes:t.d.codes
      ~dlen:t.d.len
  end;
  init_block t

(* Whether the block is full. *)
let symbol t ~dist lc =
  t.sym_dist.(t.syms) <- dist;
  t.sym_lc.(t.syms) <- lc;
  t.syms <- t.syms + 1;
  let count (tr : tree) k = tr.freq.(k) <- tr.freq.(k) + 1 in
  if dist = 0 then count t.l lc
  else begin
    count t.l (length_code.(lc) + 257);
    count t.d (d_code (dist - 1))
  end;
  t.syms = block_symbols

(* ---- Matches ---- *)

type state = { t : t; head : int array; prev : int array }

let make_state () =
  let t =
    {
      out = Buffer.create 16384;
      bits = 0;
      n_bits = 0;
      l =
        tree ~static:static_llen ~extra:extra_lbits ~extra_base:257
          ~elems:l_codes ~max_length:15;
      d =
        tree ~static:static_dlen ~extra:extra_dbits ~extra_base:0 ~elems:d_codes
          ~max_length:15;
      bl =
        tree ~static:[||] ~extra:extra_blbits ~extra_base:0 ~elems:bl_codes
          ~max_length:7;
      heap = Array.make (heap_size + 1) 0;
      depth = Array.make heap_size 0;
      heap_len = 0;
      heap_max = 0;
      bl_count = Array.make 16 0;
      opt_len = 0;
      static_len = 0;
      sym_dist = Array.make block_symbols 0;
      sym_lc = Array.make block_symbols 0;
      syms = 0;
    }
  in
  { t; head = Array.make 32768 0; prev = Array.make 32768 0 }

let state_key = Domain.DLS.new_key make_state

let raw s =
  let n = String.length s in
  let st = Domain.DLS.get state_key in
  let t = st.t and head = st.head and prev = st.prev in
  Buffer.clear t.out;
  t.bits <- 0;
  t.n_bits <- 0;
  init_block t;
  (* The last position of each hash, and before each position the one of the same hash;
     0: none. Only [head] needs clearing: [prev] is only followed through entries
     written by [insert] during this call. *)
  Array.fill head 0 32768 0;
  let byte i = Char.code (String.unsafe_get s i) in
  (* [i + 2 < n]. The position before of the same hash. *)
  let insert i =
    let h =
      (byte i lsl 10) lxor (byte (i + 1) lsl 5) lxor byte (i + 2) land 32767
    in
    let p = head.(h) in
    prev.(i land w_mask) <- p;
    head.(h) <- i;
    p
  in
  let at = ref 0 and block = ref 0 in
  let length = ref 2 and start = ref 0 in
  let available = ref false in
  let flush ~last =
    flush_block t s ~first:!block ~length:(!at - !block) ~last;
    block := !at
  in
  let longest cur =
    let here = !at in
    let left = n - here in
    let most = min 258 left and nice = min nice_match left in
    let limit = max 0 (here - max_dist) in
    let best = ref !length in
    let rec go cur chain =
      let b = !best in
      let better =
        (* A match longer than the best one agrees with it at its end. *)
        b < most
        && String.unsafe_get s (cur + b) == String.unsafe_get s (here + b)
        && String.unsafe_get s (cur + b - 1)
           == String.unsafe_get s (here + b - 1)
        && begin
          let l = ref 0 in
          while
            !l < most
            && String.unsafe_get s (cur + !l) == String.unsafe_get s (here + !l)
          do
            incr l
          done;
          !l > b
          && begin
            start := cur;
            best := !l;
            true
          end
        end
      in
      if not (better && !best >= nice) then begin
        let next = prev.(cur land w_mask) in
        if next > limit && chain > 1 then go next (chain - 1)
      end
    in
    go cur (if !length >= good_match then max_chain / 4 else max_chain);
    min !best left
  in
  while !at < n do
    let p = if !at + 2 < n then insert !at else 0 in
    let prev_length = !length and prev_start = !start in
    let found =
      if p <> 0 && prev_length < max_lazy && !at - p <= max_dist then
        let l = longest p in
        if l = 3 && !at - !start > too_far then 2 else l
      else 2
    in
    length := found;
    if prev_length >= 3 && found <= prev_length then begin
      (* The match of the byte before was the better one. *)
      let full = symbol t ~dist:(!at - 1 - prev_start) (prev_length - 3) in
      for i = !at + 1 to !at + prev_length - 2 do
        if i + 2 < n then ignore (insert i : int)
      done;
      at := !at + prev_length - 1;
      available := false;
      length := 2;
      if full then flush ~last:false
    end
    else begin
      if !available then
        begin if symbol t ~dist:0 (byte (!at - 1)) then flush ~last:false
        end
      else available := true;
      incr at
    end
  done;
  if !available then ignore (symbol t ~dist:0 (byte (n - 1)) : bool);
  flush ~last:true;
  windup t;
  let res = Buffer.contents t.out in
  if Buffer.length t.out > 262144 then Buffer.reset t.out
  else Buffer.clear t.out;
  res
