(* RFC 1951 raw deflate decompression with two-level Huffman lookup tables
   (9-bit primary + overflow subtables), safe on 31-bit OCaml ints (wasm_of_ocaml). *)

let fail fmt = Printf.ksprintf (fun s -> raise (Container.Format_error s)) fmt

let base_len =
  [|
    3; 4; 5; 6; 7; 8; 9; 10; 11; 13; 15; 17; 19; 23; 27; 31; 35; 43; 51; 59;
    67; 83; 99; 115; 131; 163; 195; 227; 258;
  |]
[@@ocamlformat "disable"]

let extra_lbits =
  [|
    0; 0; 0; 0; 0; 0; 0; 0; 1; 1; 1; 1; 2; 2; 2; 2; 3; 3; 3; 3; 4; 4; 4; 4; 5;
    5; 5; 5; 0;
  |]
[@@ocamlformat "disable"]

let base_dist =
  [|
    1; 2; 3; 4; 5; 7; 9; 13; 17; 25; 33; 49; 65; 97; 129; 193; 257; 385; 513;
    769; 1025; 1537; 2049; 3073; 4097; 6145; 8193; 12289; 16385; 24577;
  |]
[@@ocamlformat "disable"]

let extra_dbits =
  [|
    0; 0; 0; 0; 1; 1; 2; 2; 3; 3; 4; 4; 5; 5; 6; 6; 7; 7; 8; 8; 9; 9; 10; 10;
    11; 11; 12; 12; 13; 13;
  |]
[@@ocamlformat "disable"]

let bl_order =
  [| 16; 17; 18; 0; 8; 7; 9; 6; 10; 5; 11; 4; 12; 3; 13; 2; 14; 1; 15 |]
[@@ocamlformat "disable"]

(* Two-level canonical Huffman table with [root_bits]-bit primary table.
   Entries:
     > 0 : (nbits lsl 16) lor sym
     = 0 : invalid code
     < 0 : -((sub_offset lsl 4) lor sub_bits)  (primary table only) *)

let build_table ~root_bits ~allow_empty lengths n =
  let count = Array.make 16 0 in
  let max_len = ref 0 in
  for i = 0 to n - 1 do
    let l = Array.unsafe_get lengths i in
    if l < 0 || l > 15 then fail "inflate: invalid code length %d" l;
    if l > 0 then begin
      Array.unsafe_set count l (Array.unsafe_get count l + 1);
      if l > !max_len then max_len := l
    end
  done;
  let max_len = !max_len in
  if max_len = 0 then
    if allow_empty then Array.make (1 lsl root_bits) 0
    else fail "inflate: empty Huffman tree"
  else begin
    let left = ref 1 in
    for len = 1 to 15 do
      left := (!left lsl 1) - Array.unsafe_get count len;
      if !left < 0 then fail "inflate: oversubscribed Huffman tree"
    done;
    (* A single code of length 1 is allowed (common for distance trees);
       otherwise require a complete tree. *)
    if !left > 0 && not (max_len = 1 && Array.unsafe_get count 1 = 1) then
      fail "inflate: incomplete Huffman tree";
    let offs = Array.make 16 0 in
    let acc = ref 0 in
    for len = 1 to 15 do
      Array.unsafe_set offs len !acc;
      acc := !acc + Array.unsafe_get count len
    done;
    let total_syms = !acc in
    let syms = Array.make total_syms 0 in
    for i = 0 to n - 1 do
      let l = Array.unsafe_get lengths i in
      if l > 0 then begin
        let o = Array.unsafe_get offs l in
        Array.unsafe_set syms o i;
        Array.unsafe_set offs l (o + 1)
      end
    done;
    let root_size = 1 lsl root_bits in
    let root_mask = root_size - 1 in
    (* Worst-case total size: zlib's ENOUGH_LENS=852 for root=9, ENOUGH_DISTS=592
       for root=6; allocate generously up to root_size + 1024 and grow if needed. *)
    let tbl =
      ref (Array.make (root_size + if max_len > root_bits then 1024 else 0) 0)
    in
    let next_sub = ref root_size in
    let ensure need =
      let len = Array.length !tbl in
      if need > len then begin
        let cap = ref len in
        while !cap < need do
          cap := !cap * 2
        done;
        let a = Array.make !cap 0 in
        Array.blit !tbl 0 a 0 len;
        tbl := a
      end
    in
    (* Reverse [len] bits of [code]. *)
    let rev code len =
      let r = ref 0 and c = ref code in
      for _ = 1 to len do
        r := (!r lsl 1) lor (!c land 1);
        c := !c lsr 1
      done;
      !r
    in
    (* First pass: compute canonical code for each sorted symbol, and for codes
       longer than [root_bits], record the maximum code length per primary slot. *)
    let sub_max =
      if max_len > root_bits then Array.make root_size 0 else [||]
    in
    let codes = Array.make total_syms 0 in
    let sym_len = Array.make total_syms 0 in
    let code = ref 0 and idx = ref 0 in
    for len = 1 to max_len do
      let c = Array.unsafe_get count len in
      for _ = 1 to c do
        let r = rev !code len in
        Array.unsafe_set codes !idx r;
        Array.unsafe_set sym_len !idx len;
        if len > root_bits then begin
          let slot = r land root_mask in
          if len > Array.unsafe_get sub_max slot then
            Array.unsafe_set sub_max slot len
        end;
        incr code;
        incr idx
      done;
      code := !code lsl 1
    done;
    (* Allocate subtables for primary slots that have codes > root_bits. *)
    if max_len > root_bits then
      for slot = 0 to root_size - 1 do
        let m = Array.unsafe_get sub_max slot in
        if m > 0 then begin
          let sub_bits = m - root_bits in
          let off = !next_sub in
          let sub_size = 1 lsl sub_bits in
          ensure (off + sub_size);
          Array.unsafe_set !tbl slot (-((off lsl 4) lor sub_bits));
          next_sub := off + sub_size
        end
      done;
    let t = !tbl in
    (* Second pass: populate primary and secondary tables. *)
    for i = 0 to total_syms - 1 do
      let len = Array.unsafe_get sym_len i in
      let r = Array.unsafe_get codes i in
      let sym = Array.unsafe_get syms i in
      if len <= root_bits then begin
        let entry = (len lsl 16) lor sym in
        let step = 1 lsl len in
        let j = ref r in
        while !j < root_size do
          Array.unsafe_set t !j entry;
          j := !j + step
        done
      end
      else begin
        let slot = r land root_mask in
        let ptr = -Array.unsafe_get t slot in
        let off = ptr lsr 4 and sub_bits = ptr land 15 in
        let sub_size = 1 lsl sub_bits in
        let sub_len = len - root_bits in
        let entry = (sub_len lsl 16) lor sym in
        let step = 1 lsl sub_len in
        let j = ref (r lsr root_bits) in
        while !j < sub_size do
          Array.unsafe_set t (off + !j) entry;
          j := !j + step
        done
      end
    done;
    t
  end

let fixed_lit =
  let lengths =
    Array.init 288 (fun n ->
        if n < 144 then 8 else if n < 256 then 9 else if n < 280 then 7 else 8)
  in
  build_table ~root_bits:9 ~allow_empty:false lengths 288

let fixed_dist =
  let lengths = Array.make 32 5 in
  build_table ~root_bits:6 ~allow_empty:false lengths 32

let raw ?(pos = 0) ?len ~length s =
  let slen = String.length s in
  let len = match len with None -> slen - pos | Some l -> l in
  if pos < 0 || len < 0 || pos > slen - len then
    fail "inflate: invalid slice (%d, %d of %d)" pos len slen;
  if length < 0 then fail "inflate: negative length %d" length;
  let stop = pos + len in
  let at = ref pos in
  let bitbuf = ref 0 and bitcnt = ref 0 in
  let out = Bytes.create length in
  let out_pos = ref 0 in
  let[@inline always] refill () =
    while !bitcnt <= 21 && !at < stop do
      bitbuf := !bitbuf lor (Char.code (String.unsafe_get s !at) lsl !bitcnt);
      incr at;
      bitcnt := !bitcnt + 8
    done
  in
  let[@inline always] get_bits n =
    if !bitcnt < n then refill ();
    if !bitcnt < n then fail "inflate: truncated input";
    let v = !bitbuf land ((1 lsl n) - 1) in
    bitbuf := !bitbuf lsr n;
    bitcnt := !bitcnt - n;
    v
  in
  let[@inline always] decode_sym tbl root_bits root_mask =
    if !bitcnt < 15 then refill ();
    let entry = Array.unsafe_get tbl (!bitbuf land root_mask) in
    if entry > 0 then begin
      let nb = entry lsr 16 in
      if nb > !bitcnt then fail "inflate: truncated input";
      bitbuf := !bitbuf lsr nb;
      bitcnt := !bitcnt - nb;
      entry land 0xffff
    end
    else if entry = 0 then fail "inflate: invalid Huffman code"
    else begin
      if !bitcnt < root_bits then fail "inflate: truncated input";
      bitbuf := !bitbuf lsr root_bits;
      bitcnt := !bitcnt - root_bits;
      let ptr = -entry in
      let off = ptr lsr 4 and sub_bits = ptr land 15 in
      if !bitcnt < sub_bits then refill ();
      let sub =
        Array.unsafe_get tbl (off + (!bitbuf land ((1 lsl sub_bits) - 1)))
      in
      if sub <= 0 then fail "inflate: invalid Huffman code";
      let nb = sub lsr 16 in
      if nb > !bitcnt then fail "inflate: truncated input";
      bitbuf := !bitbuf lsr nb;
      bitcnt := !bitcnt - nb;
      sub land 0xffff
    end
  in
  let decode_block lit_tbl dist_tbl =
    let done_ = ref false in
    while not !done_ do
      let sym = decode_sym lit_tbl 9 511 in
      if sym < 256 then begin
        let p = !out_pos in
        if p >= length then fail "inflate: output exceeds %d bytes" length;
        Bytes.unsafe_set out p (Char.unsafe_chr sym);
        out_pos := p + 1
      end
      else if sym = 256 then done_ := true
      else begin
        let lc = sym - 257 in
        if lc >= 29 then fail "inflate: invalid length code %d" sym;
        let eb = Array.unsafe_get extra_lbits lc in
        let mlen =
          Array.unsafe_get base_len lc + if eb = 0 then 0 else get_bits eb
        in
        let dc = decode_sym dist_tbl 6 63 in
        if dc >= 30 then fail "inflate: invalid distance code %d" dc;
        let eb = Array.unsafe_get extra_dbits dc in
        let dist =
          Array.unsafe_get base_dist dc + if eb = 0 then 0 else get_bits eb
        in
        let p = !out_pos in
        if dist > p then fail "inflate: distance %d past output %d" dist p;
        if mlen > length - p then fail "inflate: output exceeds %d bytes" length;
        if dist >= mlen then Bytes.blit out (p - dist) out p mlen
        else if dist = 1 then
          Bytes.fill out p mlen (Bytes.unsafe_get out (p - 1))
        else begin
          (* Overlapping copy: double copied prefix via blit. *)
          Bytes.blit out (p - dist) out p dist;
          let copied = ref dist in
          while !copied < mlen do
            let n = Int.min !copied (mlen - !copied) in
            Bytes.blit out p out (p + !copied) n;
            copied := !copied + n
          done
        end;
        out_pos := p + mlen
      end
    done
  in
  let bl_lens = Array.make 19 0 in
  let lens = Array.make (286 + 32) 0 in
  let final = ref false in
  while not !final do
    final := get_bits 1 = 1;
    match get_bits 2 with
    | 0 ->
        (* Stored block: discard padding bits up to next byte boundary. *)
        let drop = !bitcnt land 7 in
        if drop > 0 then begin
          bitbuf := !bitbuf lsr drop;
          bitcnt := !bitcnt - drop
        end;
        (* Return any unread whole bytes from bitbuf back to [at]. *)
        let back = !bitcnt lsr 3 in
        at := !at - back;
        bitbuf := 0;
        bitcnt := 0;
        if stop - !at < 4 then fail "inflate: truncated stored block header";
        let lo = Char.code (String.unsafe_get s !at)
        and hi = Char.code (String.unsafe_get s (!at + 1)) in
        let nlo = Char.code (String.unsafe_get s (!at + 2))
        and nhi = Char.code (String.unsafe_get s (!at + 3)) in
        at := !at + 4;
        let blen = lo lor (hi lsl 8) and nlen = nlo lor (nhi lsl 8) in
        if blen <> nlen lxor 0xffff then fail "inflate: invalid stored length";
        if blen > stop - !at then fail "inflate: truncated stored block";
        let p = !out_pos in
        if blen > length - p then fail "inflate: output exceeds %d bytes" length;
        Bytes.blit_string s !at out p blen;
        at := !at + blen;
        out_pos := p + blen
    | 1 -> decode_block fixed_lit fixed_dist
    | 2 ->
        let hlit = get_bits 5 + 257 in
        let hdist = get_bits 5 + 1 in
        let hclen = get_bits 4 + 4 in
        if hlit > 286 || hdist > 32 then
          fail "inflate: invalid dynamic header (%d, %d)" hlit hdist;
        Array.fill bl_lens 0 19 0;
        for i = 0 to hclen - 1 do
          Array.unsafe_set bl_lens (Array.unsafe_get bl_order i) (get_bits 3)
        done;
        let bl_tbl = build_table ~root_bits:7 ~allow_empty:false bl_lens 19 in
        let total = hlit + hdist in
        let i = ref 0 in
        while !i < total do
          let sym = decode_sym bl_tbl 7 127 in
          if sym < 16 then begin
            Array.unsafe_set lens !i sym;
            incr i
          end
          else if sym = 16 then begin
            if !i = 0 then fail "inflate: repeat with no previous length";
            let rep = get_bits 2 + 3 in
            if !i + rep > total then fail "inflate: code lengths overflow";
            let prev = Array.unsafe_get lens (!i - 1) in
            for j = 0 to rep - 1 do
              Array.unsafe_set lens (!i + j) prev
            done;
            i := !i + rep
          end
          else if sym = 17 then begin
            let rep = get_bits 3 + 3 in
            if !i + rep > total then fail "inflate: code lengths overflow";
            for j = 0 to rep - 1 do
              Array.unsafe_set lens (!i + j) 0
            done;
            i := !i + rep
          end
          else begin
            let rep = get_bits 7 + 11 in
            if !i + rep > total then fail "inflate: code lengths overflow";
            for j = 0 to rep - 1 do
              Array.unsafe_set lens (!i + j) 0
            done;
            i := !i + rep
          end
        done;
        if Array.unsafe_get lens 256 = 0 then
          fail "inflate: missing end-of-block symbol";
        let lit_tbl = build_table ~root_bits:9 ~allow_empty:false lens hlit in
        let dist_lens = Array.sub lens hlit hdist in
        let dist_tbl =
          build_table ~root_bits:6 ~allow_empty:true dist_lens hdist
        in
        decode_block lit_tbl dist_tbl
    | _ -> fail "inflate: invalid block type 3"
  done;
  if !out_pos <> length then
    fail "inflate: %d bytes, expected %d" !out_pos length;
  Bytes.unsafe_to_string out
