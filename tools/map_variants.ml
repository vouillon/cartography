(* osmq map-sizes --variants: other codings of the points of format 3 (pt_anchors_rice
   and pt_deltas_rice, Rice32; BP32 before), measured in exact bytes on the chunks as converted or stored, and the
   container's overhead. Measurements only: none of them is a format.

   Each coding is applied per chunk, to the chunk's streams ("all"), and to the
   sub-streams of a scope's groups alone (a scope: some class groups of
   Map_sizes_cmd.categories), as if they were a chunk of their own: so the scopes do not
   add up to "all" exactly (block boundaries).

   Vertices (stored vertices of format 3, chunk-local integer quanta) have roles, after
   MapLibre Tile's "predicted vertices": anchor (first vertex of a feature: pt_anchors);
   start (first vertex of a later part); in Raw and Closed groups (rings, stored
   without their closing vertex) ring, or corner (the 4th of a 4-vertex part); in Open
   groups (lines) line2 (the 2nd vertex of a part) and line (3rd onward).

   Numbered as in the write-up (bench/m10-france.md, "Format variants measured"): 1, 2
   block variants and predictors; 3 the container; 4, 5 role streams; 6 Rice; 7 runs;
   8 other block sizes (BPn); 9 split-stream Rice. *)

module V3 = Map_format.Map_chunk_v3

let zz v = if v >= 0 then 2 * v else (-2 * v) - 1

let bit_length v =
  let rec go v n = if v = 0 then n else go (v lsr 1) (n + 1) in
  go v 0

let varint_len v =
  let rec go v n = if v < 128 then n else go (v lsr 7) (n + 1) in
  go v 1

(* Growable int arrays. *)
type vec = { mutable a : int array; mutable n : int }

let vec () = { a = Array.make 64 0; n = 0 }

let push v x =
  if v.n = Array.length v.a then begin
    let b = Array.make (2 * v.n) 0 in
    Array.blit v.a 0 b 0 v.n;
    v.a <- b
  end;
  v.a.(v.n) <- x;
  v.n <- v.n + 1

(* ---- Codings of unsigned values: bytes (or bits) ---- *)

(* Blocks of [block] values (the last one 1 to [block]): [f acc m w] for each, [m] its
   values and [w] its bit width. *)
let fold_blocks block v f init =
  let acc = ref init and i = ref 0 in
  while !i < v.n do
    let m = min block (v.n - !i) in
    let o = ref 0 in
    for j = !i to !i + m - 1 do
      o := !o lor v.a.(j)
    done;
    acc := f !acc m (bit_length !o);
    i := !i + m
  done;
  !acc

(* 8: BPn, blocks of n values each packed at its width, a block's payload padded to a
   byte (a full block's is whole bytes for n a multiple of 8). The widths: a byte per
   block before its payload; or packed in 5 bits each, all the stream's widths together
   (padded to a byte once per stream). *)
let bp_blocks block v = (v.n + block - 1) / block

let bp_payload block v =
  fold_blocks block v (fun a m w -> a + (((m * w) + 7) / 8)) 0

let bp_byte block v = bp_blocks block v + bp_payload block v
let bp_w5 block v = (((5 * bp_blocks block v) + 7) / 8) + bp_payload block v

(* Blocks of width 32, which 5 bits cannot code. *)
let wide_blocks block v =
  fold_blocks block v (fun a _ w -> if w >= 32 then a + 1 else a) 0

(* BP32 (§4.3). *)
let bp32 v = bp_byte 32 v

(* Patched BP32 (PFOR-like): per block, the width b minimising its bytes; the values
   wider than b are exceptions. Layout: a byte (b, and a flag: exceptions follow); with
   the flag, a byte of exception count e, a byte of the block's widest width w, e bytes
   of positions, then the e high parts (w - b bits each) packed. Without exceptions, a
   block is exactly BP32's. [pfor_block a first m stride]: the bytes of the block of the
   [m] values [a.(first + stride * i)]. *)
let hist = Array.make 34 0

let pfor_block a first m stride =
  Array.fill hist 0 34 0;
  let w = ref 0 in
  for i = 0 to m - 1 do
    let l = bit_length a.(first + (stride * i)) in
    hist.(l) <- hist.(l) + 1;
    if l > !w then w := l
  done;
  let best = ref max_int and exc = ref 0 in
  for b = !w downto 0 do
    let e = !exc in
    let cost =
      1
      + (((m * b) + 7) / 8)
      + if e > 0 then 2 + e + (((e * (!w - b)) + 7) / 8) else 0
    in
    if cost < !best then best := cost;
    exc := !exc + hist.(b)
  done;
  !best

let pfor v =
  let bytes = ref 0 and i = ref 0 in
  while !i < v.n do
    let m = min 32 (v.n - !i) in
    bytes := !bytes + pfor_block v.a !i m 1;
    i := !i + m
  done;
  !bytes

(* Blocks of 32 values of an interleaved x, y stream (16 vertices) with a width byte for
   the x values and one for the y values, packed together. *)
let bp32_xy v =
  let bytes = ref 0 and i = ref 0 in
  while !i < v.n do
    let m = min 32 (v.n - !i) in
    let ox = ref 0 and oy = ref 0 in
    for j = !i to !i + m - 1 do
      if (j - !i) land 1 = 0 then ox := !ox lor v.a.(j)
      else oy := !oy lor v.a.(j)
    done;
    let nx = (m + 1) / 2 and ny = m / 2 in
    bytes :=
      !bytes + 2 + (((nx * bit_length !ox) + (ny * bit_length !oy) + 7) / 8);
    i := !i + m
  done;
  !bytes

(* The same blocks, each half (x, y) a patched block of its own. *)
let pfor_xy v =
  let bytes = ref 0 and i = ref 0 in
  while !i < v.n do
    let m = min 32 (v.n - !i) in
    bytes := !bytes + pfor_block v.a !i ((m + 1) / 2) 2;
    if m > 1 then bytes := !bytes + pfor_block v.a (!i + 1) (m / 2) 2;
    i := !i + m
  done;
  !bytes

(* Rice codes with the best k in 0 .. 15 (q = v lsr k: q zeros, a one and the k low bits;
   q >= 16: 16 zeros, 6 bits of width n, the n bits of v - 16 lsl k): bits. *)
let rice_costs = Array.make 16 0

let rice_bits v =
  if v.n = 0 then 0
  else begin
    Array.fill rice_costs 0 16 0;
    for i = 0 to v.n - 1 do
      let x = v.a.(i) in
      for k = 0 to 15 do
        let q = x lsr k in
        rice_costs.(k) <-
          (rice_costs.(k)
          + if q < 16 then q + 1 + k else 22 + bit_length (x - (16 lsl k)))
      done
    done;
    Array.fold_left min max_int rice_costs
  end

(* 9: Split-stream Rice. v = q 2^k + r; three bit streams: the remainders, k bits each,
   bit-packed at fixed positions (no per-value length: unpacked like BP32); the
   quotients in unary, q zeros then a one, q capped at 16; for q >= 16 (written as 16
   zeros and the one) the escape stream holds 6 bits of length n, then the n bits of
   q - 16. Every value has exactly one set bit in the quotient stream, so its decoder
   turns each set bit into a value without looking at the escapes, which are patched in
   a later pass. Against the interleaved Rice above (same k), an escape costs
   1 + k + bit_length (q - 16) - bit_length (v - 16 lsl k) more bits: 1 when q > 16.
   Each stream is padded to a byte once per section; the section also holds the
   parameters (a byte for k_x and k_y, or a byte per block of 32) and the escape stream's
   byte length as a varint (the remainders' length follows from the counts and k, the
   quotients run to the section's end). *)
type split = {
  mutable rem : int;
  mutable quot : int;
  mutable esc : int;
  mutable escapes : int;
  mutable params : int;
}

let split () = { rem = 0; quot = 0; esc = 0; escapes = 0; params = 0 }
let esc_bits q = 6 + bit_length (q - 16)

let split_bytes s =
  let e = (s.esc + 7) / 8 in
  s.params + ((s.rem + 7) / 8) + ((s.quot + 7) / 8) + e + varint_len e

(* The values [a.(first + i)], [i < m], at parameter [k] into [s] (remainders not
   counted); their bits, remainders included. *)
let split_values s a first m k =
  let bits = ref (m * k) in
  for i = first to first + m - 1 do
    let q = a.(i) lsr k in
    s.quot <- s.quot + min q 16 + 1;
    bits := !bits + min q 16 + 1;
    if q >= 16 then begin
      s.esc <- s.esc + esc_bits q;
      s.escapes <- s.escapes + 1;
      bits := !bits + esc_bits q
    end
  done;
  !bits

let scratch = split ()

(* A sub-stream with its own k in 0 .. 15 (the k of fewest bits). *)
let split_stream s v =
  if v.n > 0 then begin
    let best = ref 0 and best_bits = ref max_int in
    for k = 0 to 15 do
      let b = split_values scratch v.a 0 v.n k in
      if b < !best_bits then begin
        best := k;
        best_bits := b
      end
    done;
    s.rem <- s.rem + (v.n * !best);
    ignore (split_values s v.a 0 v.n !best)
  end

(* Sub-streams of x and y values with a k each (a parameter byte for the two). *)
let split_xy s (xs, ys) =
  if xs.n > 0 then s.params <- s.params + 1;
  split_stream s xs;
  split_stream s ys

(* An interleaved stream in blocks of 32 values, a k per block (a byte; k from 0 to the
   block's width, the one of fewest bits, its remainders padded to a byte as in BP32): BP32
   of the remainders plus a unary overflow. *)
let split_blocks s v =
  let i = ref 0 in
  while !i < v.n do
    let m = min 32 (v.n - !i) in
    let o = ref 0 in
    for j = !i to !i + m - 1 do
      o := !o lor v.a.(j)
    done;
    let best = ref 0 and best_bits = ref max_int in
    for k = 0 to bit_length !o do
      let b =
        split_values scratch v.a !i m k - (m * k) + (8 * (((m * k) + 7) / 8))
      in
      if b < !best_bits then begin
        best := k;
        best_bits := b
      end
    done;
    s.params <- s.params + 1;
    s.rem <- s.rem + (8 * (((m * !best) + 7) / 8));
    ignore (split_values s v.a !i m !best);
    i := !i + m
  done

(* The stored coding of format 3 (Rice32, §4.3.1): B3 with the unary stream's byte
   length as a varint in front (B3 above counts the escape stream's): exactly the bytes
   of pt_anchors_rice and pt_deltas_rice. *)
let rice32 v =
  let s = split () in
  split_blocks s v;
  let u = (s.quot + 7) / 8 in
  varint_len u + u + s.params + (s.rem / 8) + ((s.esc + 7) / 8)

(* ---- Vertices of a chunk ---- *)

let anchor = 0
and start = 1
and ring = 2
and corner = 3
and line2 = 4
and line = 5

type vertices = {
  nv : int;
  cat : int array;  (** Class group (category) of the vertex's group. *)
  group : int array;
  role : int array;
  len : int array;  (** Stored vertices of its part. *)
  x : int array;
  y : int array;
  dx : int array;
      (** Residual of the plain delta (the anchor's for an anchor). *)
  dy : int array;
  ddx : int array;
      (** Second order (2 p[i-1] - p[i-2]) from the 3rd vertex of a part, else
          dx. *)
  ddy : int array;
  px : int array;
      (** Corner: parallelogram p[i-3] + p[i-1] - p[i-2]; else dx. *)
  py : int array;
}

let vertices ~category (t : V3.t) =
  let nv = Array.fold_left ( + ) 0 t.part_lens in
  let mk () = Array.make nv 0 in
  let v =
    {
      nv;
      cat = mk ();
      group = mk ();
      role = mk ();
      len = mk ();
      x = mk ();
      y = mk ();
      dx = mk ();
      dy = mk ();
      ddx = mk ();
      ddy = mk ();
      px = mk ();
      py = mk ();
    }
  in
  let extra = Array.make (V3.features t.head) 0 in
  Array.iter (fun (f, e) -> extra.(f) <- e) t.multi_parts;
  let i = ref 0 and part = ref 0 and delta = ref 0 in
  Array.iteri
    (fun gi (g : V3.group) ->
      let cat = category g.cls in
      let ax = ref 0 and ay = ref 0 in
      for f = g.feature_first to g.feature_first + g.feature_count - 1 do
        ax := !ax + t.anchors.(2 * f);
        ay := !ay + t.anchors.((2 * f) + 1);
        let cx = ref !ax and cy = ref !ay in
        for p = 0 to extra.(f) do
          let l = t.part_lens.(!part) in
          incr part;
          for k = 0 to l - 1 do
            let j = !i in
            incr i;
            v.cat.(j) <- cat;
            v.group.(j) <- gi;
            v.len.(j) <- l;
            if k = 0 && p = 0 then begin
              v.role.(j) <- anchor;
              v.dx.(j) <- t.anchors.(2 * f);
              v.dy.(j) <- t.anchors.((2 * f) + 1)
            end
            else begin
              let ddx = t.deltas.(!delta) and ddy = t.deltas.(!delta + 1) in
              delta := !delta + 2;
              cx := !cx + ddx;
              cy := !cy + ddy;
              v.dx.(j) <- ddx;
              v.dy.(j) <- ddy;
              v.role.(j) <-
                (if k = 0 then start
                 else
                   match g.layout with
                   | Open -> if k = 1 then line2 else line
                   | Raw | Closed -> if l = 4 && k = 3 then corner else ring)
            end;
            v.x.(j) <- !cx;
            v.y.(j) <- !cy;
            if k >= 2 then begin
              v.ddx.(j) <- v.x.(j) - (2 * v.x.(j - 1)) + v.x.(j - 2);
              v.ddy.(j) <- v.y.(j) - (2 * v.y.(j - 1)) + v.y.(j - 2)
            end
            else begin
              v.ddx.(j) <- v.dx.(j);
              v.ddy.(j) <- v.dy.(j)
            end;
            if v.role.(j) = corner then begin
              v.px.(j) <- v.x.(j) - (v.x.(j - 3) + v.x.(j - 1) - v.x.(j - 2));
              v.py.(j) <- v.y.(j) - (v.y.(j - 3) + v.y.(j - 1) - v.y.(j - 2))
            end
            else begin
              v.px.(j) <- v.dx.(j);
              v.py.(j) <- v.dy.(j)
            end
          done
        done
      done)
    t.head.groups;
  v

(* ---- Accumulation ---- *)

type t = {
  sums : (int * string * string, int) Hashtbl.t;  (** (tier, scope, measure) *)
  mutable values : Buffer.t option;
      (** Plain delta values per chunk, for the decode benchmark. *)
}

let create () = { sums = Hashtbl.create 256; values = None }

let add t k n =
  Hashtbl.replace t.sums k
    (n + Option.value ~default:0 (Hashtbl.find_opt t.sums k))

let get t k = Option.value ~default:0 (Hashtbl.find_opt t.sums k)

(* Scopes: names and class groups (categories of Map_sizes_cmd). *)
let scopes =
  [
    ("all", fun _ -> true);
    ("buildings", fun c -> c = 0);
    ("roads", fun c -> c = 1);
    ("landuse+water", fun c -> c = 3 || c = 5);
  ]

(* The values of the selected vertices into fresh vectors. *)
let stream v sel f =
  let s = vec () in
  for j = 0 to v.nv - 1 do
    if sel j then f s j
  done;
  s

let both s a b j =
  push s (zz a.(j));
  push s (zz b.(j))

let measure_scope acc ~tier ~scope (v : vertices) in_scope =
  let add k n = add acc (tier, scope, k) n in
  let is r j = in_scope j && v.role.(j) = r in
  let anchors = stream v (is anchor) (fun s j -> both s v.dx v.dy j) in
  let not_anchor j = in_scope j && v.role.(j) <> anchor in
  let deltas = stream v not_anchor (fun s j -> both s v.dx v.dy j) in
  (* The base: the stored coding (Rice32); BP32 (the coding of the first format-3
     maps) and its variants below. *)
  let base_a = rice32 anchors and base_d = rice32 deltas in
  add "base anchors" base_a;
  add "base deltas" base_d;
  add "base" (base_a + base_d);
  let bp_a = bp32 anchors and bp_d = bp32 deltas in
  add "bp32 anchors" bp_a;
  add "bp32 deltas" bp_d;
  add "bp32" (bp_a + bp_d);
  add "values" (anchors.n + deltas.n);
  (* 1: block variants. *)
  add "xy" (bp32_xy anchors + bp32_xy deltas);
  add "pfor" (pfor anchors + pfor deltas);
  add "pfor xy" (pfor_xy anchors + pfor_xy deltas);
  (* 2: second order, always, and chosen per group (on its own sub-stream). *)
  let dd = stream v not_anchor (fun s j -> both s v.ddx v.ddy j) in
  add "dd always" (bp_a + bp32 dd);
  let ngroups = Array.fold_left max (-1) (Array.sub v.group 0 v.nv) + 1 in
  let use_dd = Array.make ngroups false in
  let gp = Array.init ngroups (fun _ -> vec ())
  and gd = Array.init ngroups (fun _ -> vec ()) in
  for j = 0 to v.nv - 1 do
    if not_anchor j then begin
      both gp.(v.group.(j)) v.dx v.dy j;
      both gd.(v.group.(j)) v.ddx v.ddy j
    end
  done;
  for g = 0 to ngroups - 1 do
    if gp.(g).n > 0 then begin
      let p = bp32 gp.(g) and d = bp32 gd.(g) in
      add "groups" 1;
      if d < p then begin
        use_dd.(g) <- true;
        add "groups dd" 1
      end
    end
  done;
  let chosen =
    stream v not_anchor (fun s j ->
        if use_dd.(v.group.(j)) then both s v.ddx v.ddy j
        else both s v.dx v.dy j)
  in
  add "dd per group" (bp_a + bp32 chosen);
  (* 4, 5: role streams. *)
  let role_bp r a b = bp32 (stream v (is r) (fun s j -> both s a b j)) in
  let st = role_bp start v.dx v.dy
  and ri = role_bp ring v.dx v.dy
  and l2 = role_bp line2 v.dx v.dy in
  let cp = role_bp corner v.px v.py and cd = role_bp corner v.dx v.dy in
  let lp = role_bp line v.dx v.dy and le = role_bp line v.ddx v.ddy in
  let long j = v.len.(j) >= 6 in
  let l6 =
    bp32
      (stream v (is line) (fun s j ->
           if long j then both s v.ddx v.ddy j else both s v.dx v.dy j))
  in
  List.iter2 add
    [
      "role start";
      "role ring";
      "role corner";
      "role corner plain";
      "role line2";
      "role line";
      "role line extrap";
      "role line extrap6";
    ]
    [ st; ri; cp; cd; l2; lp; le; l6 ];
  let common = bp_a + st + ri + cp + l2 in
  add "roles" (common + lp);
  add "roles extrap" (common + le);
  add "roles extrap6" (common + l6);
  for j = 0 to v.nv - 1 do
    if is corner j then begin
      add "corners" 1;
      if v.px.(j) = 0 && v.py.(j) = 0 then add "corners zero" 1
    end;
    if is line j then add "line vertices" 1
  done;
  (* 6: Rice per role and axis (a parameter byte per role present). *)
  let rice r a b =
    let xs = stream v (is r) (fun s j -> push s (zz a.(j)))
    and ys = stream v (is r) (fun s j -> push s (zz b.(j))) in
    (rice_bits xs + rice_bits ys, if xs.n > 0 then 1 else 0)
  in
  let sum l =
    List.fold_left (fun (b, p) (b', p') -> (b + b', p + p')) (0, 0) l
  in
  let fixed =
    [
      rice anchor v.dx v.dy;
      rice start v.dx v.dy;
      rice ring v.dx v.dy;
      rice corner v.px v.py;
      rice line2 v.dx v.dy;
    ]
  in
  let rline a b sel6 =
    let xs =
      stream v (is line) (fun s j ->
          push s (zz (if sel6 j then a.(j) else v.dx.(j))))
    and ys =
      stream v (is line) (fun s j ->
          push s (zz (if sel6 j then b.(j) else v.dy.(j))))
    in
    (rice_bits xs + rice_bits ys, if xs.n > 0 then 1 else 0)
  in
  List.iter
    (fun (name, l) ->
      let bits, params = sum (l :: fixed) in
      add name (((bits + 7) / 8) + params))
    [
      ("rice", rline v.dx v.dy (fun _ -> false));
      ("rice extrap", rline v.ddx v.ddy (fun _ -> true));
      ("rice extrap6", rline v.ddx v.ddy long);
    ];
  (* 8: BPn on the stored layout (pt_anchors, pt_deltas). *)
  List.iter
    (fun (name, f) -> add name (f anchors + f deltas))
    [
      ("bp8", bp_byte 8);
      ("bp16", bp_byte 16);
      ("bp16 w5", bp_w5 16);
      ("bp32 w5", bp_w5 32);
      ("bp64", bp_byte 64);
      ("bp128", bp_byte 128);
    ];
  add "bp16 wide" (wide_blocks 16 anchors + wide_blocks 16 deltas);
  add "bp32 wide" (wide_blocks 32 anchors + wide_blocks 32 deltas);
  (* 9: split-stream Rice. B1 and the interleaved Rice it compares with: pt_anchors and
     pt_deltas each a section, k per axis. *)
  let axes sel a b =
    ( stream v sel (fun s j -> push s (zz a.(j))),
      stream v sel (fun s j -> push s (zz b.(j))) )
  in
  let sections = [ axes (is anchor) v.dx v.dy; axes not_anchor v.dx v.dy ] in
  let rice1 (xs, ys) =
    (if xs.n > 0 then 1 else 0) + ((rice_bits xs + rice_bits ys + 7) / 8)
  in
  let split1 xy =
    let s = split () in
    split_xy s xy;
    s
  in
  let s1 = List.map split1 sections in
  add "rice1" (List.fold_left (fun a xy -> a + rice1 xy) 0 sections);
  add "split1" (List.fold_left (fun a s -> a + split_bytes s) 0 s1);
  add "split1 escapes" (List.fold_left (fun a s -> a + s.escapes) 0 s1);
  add "rice1 deltas" (rice1 (List.nth sections 1));
  add "split1 deltas" (split_bytes (List.nth s1 1));
  (* B2: the role streams of "rice extrap" in one section. *)
  let s2 = split () in
  List.iter (split_xy s2)
    [
      axes (is anchor) v.dx v.dy;
      axes (is start) v.dx v.dy;
      axes (is ring) v.dx v.dy;
      axes (is corner) v.px v.py;
      axes (is line2) v.dx v.dy;
      axes (is line) v.ddx v.ddy;
    ];
  add "split2" (split_bytes s2);
  add "split2 escapes" s2.escapes;
  (* B3: k per block of 32 on the stored layout. *)
  let s3a = split () and s3d = split () in
  split_blocks s3a anchors;
  split_blocks s3d deltas;
  add "split3" (split_bytes s3a + split_bytes s3d);
  add "split3 escapes" (s3a.escapes + s3d.escapes);
  add "split3 deltas" (split_bytes s3d)

(* 7: runs of 3 or more consecutive vertices equal to a run of an earlier feature of the
   chunk, forwards or backwards (greedy, longest of the first 16 candidates). Their
   vertices per class group, and their bytes in BP32 streams (each value's block width,
   plus a byte per block of 32 shared out) against 4 bytes per run. *)
let runs acc ~tier (v : vertices) (t : V3.t) =
  let ncat = 7 in
  (* Bits of each value in BP32 streams (pt_anchors and pt_deltas as BP32 codes them). *)
  let widths a =
    let count = Array.length a in
    let b = Array.make count 0. in
    let i = ref 0 in
    while !i < count do
      let m = min 32 (count - !i) in
      let o = ref 0 in
      for k = !i to !i + m - 1 do
        o := !o lor zz a.(k)
      done;
      let bw = bit_length !o in
      for k = !i to !i + m - 1 do
        b.(k) <- float bw +. (8. /. float m)
      done;
      i := !i + m
    done;
    b
  in
  let wa = widths t.anchors in
  let wd = widths t.deltas in
  let bits = Array.make v.nv 0. in
  let ia = ref 0 and id = ref 0 in
  for j = 0 to v.nv - 1 do
    if v.role.(j) = anchor then begin
      bits.(j) <- wa.(!ia) +. wa.(!ia + 1);
      ia := !ia + 2
    end
    else begin
      bits.(j) <- wd.(!id) +. wd.(!id + 1);
      id := !id + 2
    end
  done;
  (* Parts: first vertex and length; features: their parts. *)
  let key j = ((v.x.(j) + (1 lsl 30)) lsl 31) lor (v.y.(j) + (1 lsl 30)) in
  let edges : (int * int, int * int * int * int) Hashtbl.t =
    Hashtbl.create 4096
  in
  (* (a, b) -> (j, dir, part first, part last): b follows a at j in direction dir. *)
  let part_first = Array.make v.nv 0 in
  let j = ref 0 in
  while !j < v.nv do
    for k = !j to !j + v.len.(!j) - 1 do
      part_first.(k) <- !j
    done;
    j := !j + v.len.(!j)
  done;
  let run_vertices = Array.make ncat 0
  and run_bits = Array.make ncat 0.
  and run_count = Array.make ncat 0 in
  let stored = Array.make ncat 0 in
  let pending = ref [] in
  let feature_of = Array.make v.nv 0 in
  let f = ref (-1) in
  for j = 0 to v.nv - 1 do
    if v.role.(j) = anchor then incr f;
    feature_of.(j) <- !f
  done;
  let flush () =
    List.iter
      (fun j ->
        let pf = part_first.(j) in
        let pl = pf + v.len.(j) - 1 in
        if j < pl then begin
          Hashtbl.add edges (key j, key (j + 1)) (j, 1, pf, pl);
          Hashtbl.add edges (key (j + 1), key j) (j + 1, -1, pf, pl)
        end)
      !pending;
    pending := []
  in
  let j = ref 0 in
  while !j < v.nv do
    if !j > 0 && feature_of.(!j) <> feature_of.(!j - 1) then flush ();
    let pl = part_first.(!j) + v.len.(!j) - 1 in
    let best = ref 0 in
    if !j < pl then begin
      let cands = Hashtbl.find_all edges (key !j, key (!j + 1)) in
      List.iteri
        (fun n (i, dir, qf, ql) ->
          if n < 16 then begin
            let k = ref 0 in
            while
              !j + !k <= pl
              && i + (dir * !k) >= qf
              && i + (dir * !k) <= ql
              && v.x.(!j + !k) = v.x.(i + (dir * !k))
              && v.y.(!j + !k) = v.y.(i + (dir * !k))
            do
              incr k
            done;
            if !k > !best then best := !k
          end)
        cands
    end;
    let c = v.cat.(!j) in
    if !best >= 3 then begin
      run_count.(c) <- run_count.(c) + 1;
      for k = !j to !j + !best - 1 do
        stored.(c) <- stored.(c) + 1;
        run_vertices.(c) <- run_vertices.(c) + 1;
        run_bits.(c) <- run_bits.(c) +. bits.(k);
        pending := k :: !pending
      done;
      j := !j + !best
    end
    else begin
      stored.(c) <- stored.(c) + 1;
      pending := !j :: !pending;
      incr j
    end
  done;
  for c = 0 to ncat - 1 do
    let name = string_of_int c in
    add acc (tier, name, "stored") stored.(c);
    add acc (tier, name, "run vertices") run_vertices.(c);
    add acc (tier, name, "runs") run_count.(c);
    add acc (tier, name, "run bytes") (int_of_float (run_bits.(c) /. 8.))
  done

(* 3: the container. The chunks as stored, in the compact layout of December 8, 2026
   (map chunk v3 §4.1): magic and version (12 bytes), the header (64), the groups as
   varints (count; per group cls, bucket + 16 layout in a byte, the point, index and
   feature counts), a varint length per prefix section, the sections unpadded, then the
   tail (the varint length of feat_info_rle, feat_info_rle, feat_id_delta). Against the
   layout before it, in the shared Container, computed exactly from the same section
   sizes: header (32 bytes), section table (48 per section, 10 sections), each section
   at a multiple of 64, the header floats in a section of their own (64) and a groups
   table of 36 bytes per group. *)
let prefix_sections =
  [
    "part_lens";
    "multi_parts";
    "pt_anchors_rice";
    "pt_deltas_rice";
    "tri_topology";
    "tri_bits";
  ]

let container acc ~tier (t : V3.t) s =
  let module C = Map_format.Container in
  let src = C.source_of_string s in
  let secs = V3.sections src in
  let size n = String.length (List.assoc n secs) in
  let data = prefix_sections @ [ "feat_info_rle"; "feat_id_delta" ] in
  let payload = List.fold_left (fun a n -> a + size n) 0 data in
  let ng = Array.length t.head.groups in
  let align n = (n + 63) / 64 * 64 in
  let table = 32 + (48 * 10) in
  let old_file =
    List.fold_left
      (fun end_ n -> align end_ + n)
      table
      (64 :: (36 * ng) :: List.map size data)
  in
  let vgroups =
    varint_len ng
    + Array.fold_left
        (fun a (g : V3.group) ->
          a + varint_len g.cls + 1 + varint_len g.point_count
          + varint_len g.index_count + varint_len g.feature_count)
        0 t.head.groups
  in
  let lengths =
    List.fold_left
      (fun a n -> a + varint_len (size n))
      0
      (prefix_sections @ [ "feat_info_rle" ])
  in
  let add k n = add acc (tier, "all", k) n in
  add "file" (String.length s);
  add "model" (12 + 64 + vgroups + lengths + payload);
  add "varint groups" vgroups;
  add "lengths" lengths;
  add "prefix" (V3.geometry_length src);
  add "old file" old_file;
  add "old header+table" table;
  add "old padding" (old_file - table - 64 - (36 * ng) - payload);
  add "old groups table" (36 * ng);
  add "old chunk" 64;
  add "payload" payload

let chunk acc ~category ~tier (t : V3.t) s =
  let v = vertices ~category t in
  List.iter
    (fun (scope, sel) ->
      measure_scope acc ~tier ~scope v (fun j -> sel v.cat.(j)))
    scopes;
  (* The walk above against the stored streams: their exact sizes. *)
  let secs = V3.sections (Map_format.Container.source_of_string s) in
  let stored n = String.length (List.assoc n secs) in
  add acc (tier, "all", "stored anchors") (stored "pt_anchors_rice");
  add acc (tier, "all", "stored deltas") (stored "pt_deltas_rice");
  (* part_lens: stored in BP32; Rice32 measured. *)
  let pl = vec () in
  Array.iter (push pl) t.part_lens;
  add acc (tier, "all", "part_lens stored") (stored "part_lens");
  add acc (tier, "all", "part_lens bp32") (bp32 pl);
  add acc (tier, "all", "part_lens rice") (rice32 pl);
  add acc (tier, "all", "part_lens values") pl.n;
  runs acc ~tier v t;
  container acc ~tier t s;
  Option.iter
    (fun b ->
      let n = ref 0 in
      for j = 0 to v.nv - 1 do
        if v.role.(j) <> anchor then n := !n + 2
      done;
      Buffer.add_int32_le b (Int32.of_int !n);
      for j = 0 to v.nv - 1 do
        if v.role.(j) <> anchor then begin
          Buffer.add_int32_le b (Int32.of_int (zz v.dx.(j)));
          Buffer.add_int32_le b (Int32.of_int (zz v.dy.(j)))
        end
      done)
    acc.values

(* ---- Report ---- *)

let print acc ~tiers ~categories =
  let kb n = Printf.sprintf "%.1f" (float n /. 1e3) in
  let pct a b =
    if b = 0 then "-"
    else Printf.sprintf "%+.1f%%" (100. *. float (a - b) /. float b)
  in
  let rows f =
    for k = 0 to tiers - 1 do
      List.iter
        (fun (scope, _) ->
          f (Printf.sprintf "tier %d %s" k scope) (fun m ->
              get acc (k, scope, m)))
        scopes
    done;
    List.iter
      (fun (scope, _) ->
        f (Printf.sprintf "all tiers %s" scope) (fun m ->
            let s = ref 0 in
            for k = 0 to tiers - 1 do
              s := !s + get acc (k, scope, m)
            done;
            !s))
      scopes
  in
  Printf.printf
    "\n\
     Format variants (kB = 10^3 bytes, the points: pt_anchors + pt_deltas; %% \
     against base = the stored coding, split-stream Rice with a k per block of \
     32 (Rice32); BP32 = the coding of the first format-3 maps):\n\
     1. BP32 blocks: xy = a width byte for the 16 x values of a block and one \
     for its 16 y values; pfor = patched blocks; pfor xy = both (each half \
     patched).\n\
     2. Second-order predictor (delta of deltas from a part's 3rd vertex): \
     always; per group (best of the two on the group's own stream; groups won).\n";
  for k = 0 to tiers - 1 do
    let g m = get acc (k, "all", m) in
    if
      g "base anchors" <> g "stored anchors"
      || g "base deltas" <> g "stored deltas"
    then
      Printf.printf
        "MISMATCH tier %d: anchors %d measured, %d stored; deltas %d measured, \
         %d stored\n"
        k (g "base anchors") (g "stored anchors") (g "base deltas")
        (g "stored deltas")
    else
      Printf.printf
        "tier %d: base = the stored pt_anchors_rice + pt_deltas_rice exactly \
         (%d bytes)\n"
        k (g "base")
  done;
  for k = 0 to tiers - 1 do
    let g m = get acc (k, "all", m) in
    if g "part_lens values" > 0 then
      Printf.printf
        "tier %d: part_lens (%d values) stored %d bytes (BP32 recomputed %d), \
         Rice32 %d (%s)\n"
        k (g "part_lens values") (g "part_lens stored") (g "part_lens bp32")
        (g "part_lens rice")
        (pct (g "part_lens rice") (g "part_lens bp32"))
  done;
  Printf.printf
    "| %-24s | %9s | %9s | %16s | %16s | %16s | %16s | %16s | %16s | %11s |\n"
    "" "values" "base kB" "BP32" "xy" "pfor" "pfor xy" "dd always"
    "dd per group" "groups dd won";
  rows (fun name g ->
      let b = g "base" in
      if g "values" > 0 then
        Printf.printf
          "| %-24s | %9d | %9s | %8s %7s | %8s %7s | %8s %7s | %8s %7s | %8s \
           %7s | %8s %7s | %5d/%5d |\n"
          name (g "values") (kb b)
          (kb (g "bp32"))
          (pct (g "bp32") b)
          (kb (g "xy"))
          (pct (g "xy") b)
          (kb (g "pfor"))
          (pct (g "pfor") b)
          (kb (g "pfor xy"))
          (pct (g "pfor xy") b)
          (kb (g "dd always"))
          (pct (g "dd always") b)
          (kb (g "dd per group"))
          (pct (g "dd per group") b)
          (g "groups dd") (g "groups"));
  Printf.printf
    "\n\
     4, 5. Role streams, each BP32 (kB): anchors as stored; corner = \
     parallelogram (plain: its plain delta); line: plain, extrapolated (2 \
     p[i-1] - p[i-2]) always, in parts of 6 vertices or more. Totals against \
     base (the stored single stream, Rice32); anchors in BP32.\n";
  Printf.printf
    "| %-24s | %8s | %8s | %8s | %8s | %8s | %8s | %8s | %8s | %8s | %16s | \
     %16s | %16s | %13s |\n"
    "" "anchors" "start" "ring" "corner" "(plain)" "line2" "line" "extrap"
    "extrap6" "roles" "roles extrap" "roles extrap6" "corners zero";
  rows (fun name g ->
      let b = g "base" in
      if g "values" > 0 then
        Printf.printf
          "| %-24s | %8s | %8s | %8s | %8s | %8s | %8s | %8s | %8s | %8s | %8s \
           %7s | %8s %7s | %8s %7s | %6d %5.1f%% |\n"
          name
          (kb (g "bp32 anchors"))
          (kb (g "role start"))
          (kb (g "role ring"))
          (kb (g "role corner"))
          (kb (g "role corner plain"))
          (kb (g "role line2"))
          (kb (g "role line"))
          (kb (g "role line extrap"))
          (kb (g "role line extrap6"))
          (kb (g "roles"))
          (pct (g "roles") b)
          (kb (g "roles extrap"))
          (pct (g "roles extrap") b)
          (kb (g "roles extrap6"))
          (pct (g "roles extrap6") b)
          (g "corners")
          (100. *. float (g "corners zero") /. float (max 1 (g "corners"))));
  Printf.printf
    "\n\
     6. Rice per role and axis (best k per chunk; a parameter byte per role) \
     against the same role streams in BP32 (kB).\n";
  Printf.printf "| %-24s | %16s | %16s | %16s | %16s | %16s | %16s |\n" ""
    "BP32 roles" "Rice roles" "BP32 extrap" "Rice extrap" "BP32 extrap6"
    "Rice extrap6";
  rows (fun name g ->
      let b = g "base" in
      if g "values" > 0 then
        Printf.printf
          "| %-24s | %8s %7s | %8s %7s | %8s %7s | %8s %7s | %8s %7s | %8s %7s |\n"
          name
          (kb (g "roles"))
          (pct (g "roles") b)
          (kb (g "rice"))
          (pct (g "rice") b)
          (kb (g "roles extrap"))
          (pct (g "roles extrap") b)
          (kb (g "rice extrap"))
          (pct (g "rice extrap") b)
          (kb (g "roles extrap6"))
          (pct (g "roles extrap6") b)
          (kb (g "rice extrap6"))
          (pct (g "rice extrap6") b));
  Printf.printf
    "\n\
     7. Runs of 3+ vertices equal to a run of an earlier feature of the chunk \
     (either direction): share of stored vertices; their bytes in the streams; \
     saving at 4 bytes per run.\n";
  Printf.printf "| %-26s | %10s | %10s | %8s | %8s | %10s | %10s |\n" ""
    "stored" "in runs" "share" "runs" "bytes kB" "saved kB";
  let sum_t c m =
    let s = ref 0 in
    for k = 0 to tiers - 1 do
      s := !s + get acc (k, string_of_int c, m)
    done;
    !s
  in
  let row name g =
    if g "stored" > 0 then
      Printf.printf "| %-26s | %10d | %10d | %7.1f%% | %8d | %10s | %10s |\n"
        name (g "stored") (g "run vertices")
        (100. *. float (g "run vertices") /. float (g "stored"))
        (g "runs")
        (kb (g "run bytes"))
        (kb (g "run bytes" - (4 * g "runs")))
  in
  for k = 0 to tiers - 1 do
    Array.iteri
      (fun c name ->
        row (Printf.sprintf "tier %d %s" k name) (fun m ->
            get acc (k, string_of_int c, m)))
      categories
  done;
  Array.iteri
    (fun c name -> row (Printf.sprintf "all tiers %s" name) (sum_t c))
    categories;
  row "all" (fun m ->
      let s = ref 0 in
      Array.iteri (fun c _ -> s := !s + sum_t c m) categories;
      !s);
  Printf.printf
    "\n\
     3. Container (kB; overhead: share of the chunk bytes). Stored: the \
     compact layout (12 bytes of magic and version, the 64-byte header, varint \
     groups, varint section lengths, sections unpadded); before: the shared \
     Container (header and section table, padding, groups table, the header's \
     section), from the same sections. Prefix: the geometry prefix (what \
     drawing fetches).\n";
  for k = 0 to tiers - 1 do
    let g m = get acc (k, "all", m) in
    if g "file" <> g "model" then
      Printf.printf "MISMATCH tier %d: stored %d bytes, layout computed %d\n" k
        (g "file") (g "model")
    else if g "file" > 0 then
      Printf.printf
        "tier %d: stored = the layout computed from its sections exactly (%d \
         bytes)\n"
        k (g "file")
  done;
  Printf.printf
    "| %-10s | %9s | %12s | %9s | %9s | %6s | %16s | %9s | %9s | %9s | %16s | \
     %16s | %16s |\n"
    "" "before kB" "header+table" "padding" "groups" "chunk" "overhead"
    "stored kB" "groups" "lengths" "overhead" "stored/before" "prefix kB";
  let crow name g =
    let file = g "file" and old = g "old file" in
    let share x f =
      Printf.sprintf "%s %5.1f%%" (kb x) (100. *. float x /. float (max 1 f))
    in
    let o = old - g "payload" and n = file - g "payload" in
    if file > 0 then
      Printf.printf
        "| %-10s | %9s | %12s | %9s | %9s | %6s | %16s | %9s | %9s | %9s | \
         %16s | %16s | %16s |\n"
        name (kb old)
        (kb (g "old header+table"))
        (kb (g "old padding"))
        (kb (g "old groups table"))
        (kb (g "old chunk"))
        (share o old) (kb file)
        (kb (g "varint groups"))
        (kb (g "lengths"))
        (share n file) (pct file old)
        (share (g "prefix") file)
  in
  for k = 0 to tiers - 1 do
    crow (Printf.sprintf "tier %d" k) (fun m -> get acc (k, "all", m))
  done;
  let all_tiers m =
    let s = ref 0 in
    for k = 0 to tiers - 1 do
      s := !s + get acc (k, "all", m)
    done;
    !s
  in
  crow "all" all_tiers;
  Printf.printf
    "\n\
     8. BPn on pt_anchors and pt_deltas (kB, against base = the stored Rice32; \
     BP32 = blocks of 32 with a width byte): blocks of n values, a width byte \
     per block; w5 = the widths in 5 bits, all of a stream's together, padded \
     to a byte per stream.\n";
  Printf.printf
    "blocks of width 32 (not codable in 5 bits), all tiers: %d of 16 values, \
     %d of 32 values\n"
    (all_tiers "bp16 wide") (all_tiers "bp32 wide");
  Printf.printf
    "| %-24s | %9s | %16s | %16s | %16s | %16s | %16s | %16s | %16s |\n" ""
    "base kB" "BP8" "BP16" "BP16 w5" "BP32" "BP32 w5" "BP64" "BP128";
  rows (fun name g ->
      let b = g "base" in
      let c m = Printf.sprintf "%8s %7s" (kb (g m)) (pct (g m) b) in
      if g "values" > 0 then
        Printf.printf "| %-24s | %9s | %s | %s | %s | %s | %s | %s | %s |\n"
          name (kb b) (c "bp8") (c "bp16") (c "bp16 w5") (c "bp32")
          (c "bp32 w5") (c "bp64") (c "bp128"));
  Printf.printf
    "\n\
     9. Split-stream Rice (kB, against base): remainders bit-packed (k bits \
     each), quotients in unary (capped at 16), escapes apart. Rice 1 = the \
     interleaved Rice of 6 on pt_anchors and pt_deltas, k per section and \
     axis; B1 = the same split; Rice roles extrap = 6's; B2 = the same split; \
     B3 = split, k per block of 32 (a byte), single stream, as measured (the \
     escape stream's length as a varint; base, the stored Rice32, has the \
     unary stream's). esc = values escaped (q >= 16).\n";
  Printf.printf
    "deltas alone, all tiers (bytes, for the decoding benchmark): BP32 %d, \
     Rice 1 %d, B1 %d, B3 %d, stored %d\n"
    (all_tiers "bp32 deltas") (all_tiers "rice1 deltas")
    (all_tiers "split1 deltas")
    (all_tiers "split3 deltas")
    (all_tiers "base deltas");
  Printf.printf
    "| %-24s | %9s | %16s | %16s | %16s | %8s | %16s | %16s | %8s | %16s | %8s |\n"
    "" "base kB" "BP32" "Rice 1" "B1 split" "esc" "Rice roles extr" "B2 split"
    "esc" "B3 split" "esc";
  rows (fun name g ->
      let b = g "base" in
      let c m = Printf.sprintf "%8s %7s" (kb (g m)) (pct (g m) b) in
      if g "values" > 0 then
        Printf.printf
          "| %-24s | %9s | %s | %s | %s | %8d | %s | %s | %8d | %s | %8d |\n"
          name (kb b) (c "bp32") (c "rice1") (c "split1") (g "split1 escapes")
          (c "rice extrap") (c "split2") (g "split2 escapes") (c "split3")
          (g "split3 escapes"))
