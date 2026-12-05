(* Two bits per triangle (see tri_codec.mli), ported from the connectivity part of
   ~/mountains/Corine/clc_codec.ml. The encoder follows clc_codec's: half-edges, the
   boundary loops traced by turning round each point through its fan, the cuts, the
   walk of each component and the preorder of its tree. The difference is the vertex
   numbering: clc_codec's vertices are the positions of the traced rings, ours are the
   chunk's points, given, so a walk is stored as runs of points. The decoder is the
   iterative walk of [decode_clc.wat] (no recursion: a fan gives a tree as deep as its
   walk is long). *)

let format_error fmt = Printf.ksprintf (fun s -> raise (Container.Format_error s)) fmt

(* ---- Encoding ---- *)

type failure = Repeated_vertex | Shared_edge | Interior_vertex | Open_boundary | Not_a_disc | Against_walk | Round_trip

let failures = [ Repeated_vertex; Shared_edge; Interior_vertex; Open_boundary; Not_a_disc; Against_walk; Round_trip ]

let failure_name = function
  | Repeated_vertex -> "repeated vertex"
  | Shared_edge -> "shared directed edge"
  | Interior_vertex -> "interior vertex"
  | Open_boundary -> "open boundary"
  | Not_a_disc -> "not a disc"
  | Against_walk -> "against the walk"
  | Round_trip -> "round trip"

exception Fail of failure

module Int_tbl = Hashtbl.Make (Int)

let fail f = raise (Fail f)

(* Half-edge [h = 3t + i] goes from corner [i] of triangle [t] to the next corner; it
   also names the corner it leaves from. *)
let next h = if h mod 3 = 2 then h - 2 else h + 1
let prev h = if h mod 3 = 0 then h + 2 else h - 1

type enc_scratch = {
  mutable twin : int array;
  mutable nxt : int array;
  mutable seen : bool array;
  mutable pos : int array;
  mutable loop_of : int array;
  mutable par : int array;
  mutable comp : int array;
  a_key : int array;
  a_val : int array;
  enc_stack : int array;
}

let new_enc_scratch () =
  {
    twin = Array.make 64 (-1);
    nxt = Array.make 64 (-1);
    seen = Array.make 64 false;
    pos = Array.make 64 (-1);
    loop_of = Array.make 64 (-1);
    par = Array.make 32 0;
    comp = Array.make 32 (-1);
    a_key = Array.make 16 0;
    a_val = Array.make 16 0;
    enc_stack = Array.make 17 0;
  }

let ensure_int a n v =
  let a = if Array.length a >= n then a else Array.make (max n (2 * Array.length a)) v in
  Array.fill a 0 n v;
  a

let ensure_bool a n v =
  let a = if Array.length a >= n then a else Array.make (max n (2 * Array.length a)) v in
  Array.fill a 0 n v;
  a

let twins_into sc tris =
  let n = Array.length tris in
  let out = ensure_int sc.twin n (-1) in
  sc.twin <- out;
  if n <= 24 then begin
    for h = 0 to n - 1 do
      let u = Array.unsafe_get tris h and v = Array.unsafe_get tris (next h) in
      if u = v then fail Repeated_vertex;
      for h2 = 0 to h - 1 do
        let u2 = Array.unsafe_get tris h2 and v2 = Array.unsafe_get tris (next h2) in
        if u2 = u && v2 = v then fail Shared_edge;
        if u2 = v && v2 = u then begin
          Array.unsafe_set out h h2;
          Array.unsafe_set out h2 h
        end
      done
    done;
    out
  end
  else begin
    let nv = 1 + Array.fold_left max 0 tris in
    let tbl = Int_tbl.create (2 * n) in
    for h = 0 to n - 1 do
      let u = Array.unsafe_get tris h and v = Array.unsafe_get tris (next h) in
      if u = v then fail Repeated_vertex;
      let k = (u * nv) + v in
      if Int_tbl.mem tbl k then fail Shared_edge;
      Int_tbl.replace tbl k h
    done;
    for h = 0 to n - 1 do
      match Int_tbl.find_opt tbl ((Array.unsafe_get tris (next h) * nv) + Array.unsafe_get tris h) with
      | Some h' -> Array.unsafe_set out h h'
      | None -> ()
    done;
    out
  end

(* The boundary loops: arrays of the half-edges without a twin ([twin h < 0]), each
   followed by the boundary half-edge leaving its end, found by turning round that
   point through its fan. *)
let trace_into sc n twin =
  let nxt = ensure_int sc.nxt n (-1) in
  sc.nxt <- nxt;
  for h = 0 to n - 1 do
    if twin h < 0 then begin
      let h1 = ref (next h) and guard = ref 0 in
      while twin !h1 >= 0 do
        h1 := next (twin !h1);
        incr guard;
        if !guard > n then fail Open_boundary
      done;
      Array.unsafe_set nxt h !h1
    end
  done;
  let seen = ensure_bool sc.seen n false in
  sc.seen <- seen;
  let loops = ref [] in
  for h = 0 to n - 1 do
    if Array.unsafe_get nxt h >= 0 && not (Array.unsafe_get seen h) then begin
      let loop = ref [] and x = ref h in
      while not (Array.unsafe_get seen !x) do
        Array.unsafe_set seen !x true;
        loop := !x :: !loop;
        x := Array.unsafe_get nxt !x
      done;
      if !x <> h then fail Open_boundary;
      loops := Array.of_list (List.rev !loop) :: !loops
    end
  done;
  Array.of_list (List.rev !loops)

(* The loop and the position in it of every corner (each corner of a fan has the
   position of the boundary half-edge that starts the fan); -1 for a corner on no
   loop, a point inside. *)
let fans_into sc n twin loops =
  let pos = ensure_int sc.pos n (-1) and loop_of = ensure_int sc.loop_of n (-1) in
  sc.pos <- pos;
  sc.loop_of <- loop_of;
  Array.iteri
    (fun l loop ->
      Array.iteri
        (fun p h ->
          Array.unsafe_set pos h p;
          Array.unsafe_set loop_of h l;
          let x = ref (twin (prev h)) in
          while !x >= 0 do
            if Array.unsafe_get pos !x >= 0 then fail Not_a_disc;
            Array.unsafe_set pos !x p;
            Array.unsafe_set loop_of !x l;
            x := twin (prev !x)
          done)
        loop)
    loops;
  (loop_of, pos)

let rec find par x =
  let p = Array.unsafe_get par x in
  if p = x then x
  else begin
    let r = find par p in
    Array.unsafe_set par x r;
    r
  end

(* Where to start a walk (a cyclic sequence of points) so that it splits into few
   runs: at a jump (a step other than +1 or -1), the first one, if any. *)
let rotation_loop tris loop =
  let m = Array.length loop in
  let rec go i =
    if i = m then 0
    else
      let prev_i = if i = 0 then m - 1 else i - 1 in
      let d = Array.unsafe_get tris (Array.unsafe_get loop i) - Array.unsafe_get tris (Array.unsafe_get loop prev_i) in
      if d <> 1 && d <> -1 then i else go (i + 1)
  in
  go 0

let encode_feature_with sc tris =
  try
    let n = Array.length tris in
    if n = 0 || n mod 3 <> 0 then invalid_arg "Tri_codec.encode_feature";
    for i = 0 to n - 1 do
      if Array.unsafe_get tris i < 0 then invalid_arg "Tri_codec.encode_feature: negative point"
    done;
    let nt = n / 3 in
    let twin = twins_into sc tris in
    let twin_of h = Array.unsafe_get twin h in
    let loops = trace_into sc n twin_of in
    let ring_of, ring_pos = fans_into sc n twin_of loops in
    for h = 0 to n - 1 do
      if Array.unsafe_get ring_of h < 0 then fail Interior_vertex
    done;
    (* Connected components, numbered in the order of their first triangle. *)
    let par =
      let a = if Array.length sc.par >= nt then sc.par else Array.make (max nt (2 * Array.length sc.par)) 0 in
      sc.par <- a;
      for t = 0 to nt - 1 do
        Array.unsafe_set a t t
      done;
      a
    in
    for h = 0 to n - 1 do
      let h' = Array.unsafe_get twin h in
      if h' >= 0 then Array.unsafe_set par (find par (h / 3)) (find par (h' / 3))
    done;
    let comp = ensure_int sc.comp nt (-1) in
    sc.comp <- comp;
    let ncomp = ref 0 in
    for t = 0 to nt - 1 do
      let r = find par t in
      if Array.unsafe_get comp r < 0 then begin
        Array.unsafe_set comp r !ncomp;
        incr ncomp
      end;
      Array.unsafe_set comp t (Array.unsafe_get comp r)
    done;
    let nl = Array.length loops in
    let by_comp, walk_of, wpos =
      if nl = 1 && !ncomp = 1 then begin
        (* Fast path (99%+ of polygons): single loop, single component, no cuts needed. *)
        let loop = loops.(0) in
        let m = Array.length loop in
        let r = rotation_loop tris loop in
        if r = 0 then ([| loop |], ring_of, ring_pos)
        else begin
          let rot = Array.init m (fun i -> Array.unsafe_get loop ((i + r) mod m)) in
          for h = 0 to n - 1 do
            let p = Array.unsafe_get ring_pos h in
            let p' = p - r in
            Array.unsafe_set ring_pos h (if p' < 0 then p' + m else p')
          done;
          ([| rot |], ring_of, ring_pos)
        end
      end
      else begin
        (* The cuts: interior edges joining two loops not yet joined. *)
        let lpar = Array.init nl Fun.id in
        let cut = Array.make n false in
        let any_cut = ref false in
        for h = 0 to n - 1 do
          let h' = Array.unsafe_get twin h in
          if h' >= 0 && Array.unsafe_get tris h < Array.unsafe_get tris (next h) then begin
            let a = find lpar (Array.unsafe_get ring_of h)
            and b = find lpar (Array.unsafe_get ring_of (next h)) in
            if a <> b then begin
              Array.unsafe_set lpar a b;
              Array.unsafe_set cut h true;
              Array.unsafe_set cut h' true;
              any_cut := true
            end
          end
        done;
        let twin_cut h = if Array.unsafe_get cut h then -1 else Array.unsafe_get twin h in
        let walks = if !any_cut then trace_into sc n twin_cut else loops in
        if Array.length walks <> !ncomp then fail Not_a_disc;
        (* Walk [c] is component [c]'s, rotated to start at a jump. *)
        let by_comp = Array.make !ncomp [||] in
        Array.iter
          (fun loop ->
            let c = Array.unsafe_get comp (loop.(0) / 3) in
            if Array.length by_comp.(c) <> 0 then fail Not_a_disc;
            let r = rotation_loop tris loop and m = Array.length loop in
            by_comp.(c) <- if r = 0 then loop else Array.init m (fun i -> Array.unsafe_get loop ((i + r) mod m)))
          walks;
        let walk_of, wpos = fans_into sc n twin_cut by_comp in
        (by_comp, walk_of, wpos)
      end
    in
    (* The apex of the triangle on each walk edge (i, j), i < j. *)
    let masks = ref [] in
    if !ncomp = 1 && nt <= 16 then begin
      let m = Array.length by_comp.(0) in
      if nt <> m - 2 then fail Not_a_disc;
      let a_key = sc.a_key and a_val = sc.a_val in
      for t = 0 to nt - 1 do
        let h0 = 3 * t in
        if Array.unsafe_get walk_of h0 <> 0 || Array.unsafe_get walk_of (h0 + 1) <> 0 || Array.unsafe_get walk_of (h0 + 2) <> 0 then
          fail Not_a_disc;
        let a = Array.unsafe_get wpos h0
        and b = Array.unsafe_get wpos (h0 + 1)
        and d = Array.unsafe_get wpos (h0 + 2) in
        let i, k, j = if a < b && a < d then (a, b, d) else if b < d then (b, d, a) else (d, a, b) in
        if not (i < k && k < j) then fail Against_walk;
        let key = (i * m) + j in
        for prev = 0 to t - 1 do
          if Array.unsafe_get a_key prev = key then fail Against_walk
        done;
        Array.unsafe_set a_key t key;
        Array.unsafe_set a_val t k
      done;
      let stack = sc.enc_stack in
      let sp = ref 1 in
      Array.unsafe_set stack 0 (m - 1);
      let visited = ref 0 in
      while !sp > 0 do
        decr sp;
        let packed = Array.unsafe_get stack !sp in
        let i = packed lsr 16 and j = packed land 0xffff in
        let key = (i * m) + j in
        let k = ref (-1) in
        for idx = 0 to nt - 1 do
          if Array.unsafe_get a_key idx = key then k := Array.unsafe_get a_val idx
        done;
        let k = !k in
        if k < 0 then fail Not_a_disc;
        incr visited;
        let left = k > i + 1 and right = j > k + 1 in
        masks := ((if left then 1 else 0) lor if right then 2 else 0) :: !masks;
        if right then begin
          Array.unsafe_set stack !sp ((k lsl 16) lor j);
          incr sp
        end;
        if left then begin
          Array.unsafe_set stack !sp ((i lsl 16) lor k);
          incr sp
        end
      done;
      if !visited <> m - 2 then fail Not_a_disc
    end
    else begin
      let apex = Array.map (fun w -> Int_tbl.create (Array.length w)) by_comp in
      let count = Array.make !ncomp 0 in
      for t = 0 to nt - 1 do
        let h0 = 3 * t in
        let c = Array.unsafe_get walk_of h0 in
        if c <> Array.unsafe_get comp t || Array.unsafe_get walk_of (h0 + 1) <> c || Array.unsafe_get walk_of (h0 + 2) <> c then
          fail Not_a_disc;
        let a = Array.unsafe_get wpos h0
        and b = Array.unsafe_get wpos (h0 + 1)
        and d = Array.unsafe_get wpos (h0 + 2) in
        let i, k, j = if a < b && a < d then (a, b, d) else if b < d then (b, d, a) else (d, a, b) in
        if not (i < k && k < j) then fail Against_walk;
        let m = Array.length by_comp.(c) in
        if Int_tbl.mem apex.(c) ((i * m) + j) then fail Against_walk;
        Int_tbl.replace apex.(c) ((i * m) + j) k;
        count.(c) <- count.(c) + 1
      done;
      Array.iteri
        (fun c w ->
          let m = Array.length w in
          if count.(c) <> m - 2 then fail Not_a_disc;
          let stack = Stack.create () in
          Stack.push (0, m - 1) stack;
          let visited = ref 0 in
          while not (Stack.is_empty stack) do
            let i, j = Stack.pop stack in
            let k = match Int_tbl.find_opt apex.(c) ((i * m) + j) with Some k -> k | None -> fail Not_a_disc in
            incr visited;
            let left = k > i + 1 and right = j > k + 1 in
            masks := ((if left then 1 else 0) lor if right then 2 else 0) :: !masks;
            if right then Stack.push (k, j) stack;
            if left then Stack.push (i, k) stack
          done;
          if !visited <> m - 2 then fail Not_a_disc)
        by_comp
    end;
    Ok (Array.to_list (Array.map (Array.map (fun h -> Array.unsafe_get tris h)) by_comp), List.rev !masks)
  with Fail f -> Error f

let encode_feature tris = encode_feature_with (new_enc_scratch ()) tris

(* ---- Streams ---- *)

let put_varint b v =
  assert (v >= 0);
  let v = ref v in
  while !v >= 0x80 do
    Buffer.add_char b (Char.chr (!v land 0x7F lor 0x80));
    v := !v lsr 7
  done;
  Buffer.add_char b (Char.chr !v)

let zigzag v = if v >= 0 then 2 * v else (-2 * v) - 1

(* Bits: a buffer of whole bytes, the byte being filled and the masks in it. *)
type bits = { buf : Buffer.t; mutable byte : int; mutable count : int }

let put_mask b m =
  b.byte <- b.byte lor (m lsl (2 * (b.count land 3)));
  b.count <- b.count + 1;
  if b.count land 3 = 0 then begin
    Buffer.add_char b.buf (Char.chr b.byte);
    b.byte <- 0
  end

let bits_contents b = Buffer.contents b.buf ^ if b.count land 3 <> 0 then String.make 1 (Char.chr b.byte) else ""
let new_bits () = { buf = Buffer.create 256; byte = 0; count = 0 }

(* The runs of a walk: (start, len), len < 0 going down. *)
let runs w =
  let m = Array.length w in
  let acc = ref [] and i = ref 0 in
  while !i < m do
    let s = w.(!i) in
    let dir = if !i + 1 < m && w.(!i + 1) - s = -1 then -1 else 1 in
    let l = ref 1 in
    while !i + !l < m && w.(!i + !l) - w.(!i + !l - 1) = dir do
      incr l
    done;
    acc := (s, dir * !l) :: !acc;
    i := !i + !l
  done;
  List.rev !acc

let is_identity_walk (w : int array) =
  let m = Array.length w in
  let rec go i = i = m || (Array.unsafe_get w i = i && go (i + 1)) in
  go 0

let write_coded topo bits (walks, masks) =
  (match walks with
  | [ w ] when is_identity_walk w -> put_varint topo (4 * Array.length w)
  | _ ->
      put_varint topo ((4 * List.length walks) + 2);
      let cursor = ref 0 in
  List.iter
    (fun w ->
      let rs = runs w in
      put_varint topo (List.length rs);
      List.iter
        (fun (s, l) ->
          put_varint topo (zigzag (s - !cursor));
          put_varint topo (zigzag l);
          cursor := s + l)
        rs)
    walks);
  List.iter (put_mask bits) masks

let write_explicit topo tris =
  put_varint topo ((2 * (Array.length tris / 3)) + 1);
  Array.iter (put_varint topo) tris

(* ---- Decoding ---- *)

(* The indices are first written to an int array (cheap stores in both browser builds,
   where a typed array store is a call), then converted once to bytes or a Bigarray. *)
type state = {
  topo : string;
  mutable tp : int;
  bits : string;
  mutable mp : int;  (** Masks read. *)
  out : int array;
  mutable ni : int;  (** Indices written. *)
  mutable walk : int array;
  mutable stack : int array;  (** Slot * 4 + state of the triangles waiting. *)
}

let varint st =
  let s = st.topo in
  let len = String.length s in
  let v = ref 0 and shift = ref 0 and continue = ref true in
  while !continue do
    if st.tp >= len then format_error "tri_topology: truncated at byte %d" st.tp;
    if !shift > 21 then format_error "tri_topology: varint too long at byte %d" st.tp;
    let c = Char.code (String.unsafe_get s st.tp) in
    st.tp <- st.tp + 1;
    v := !v lor ((c land 0x7F) lsl !shift);
    shift := !shift + 7;
    if c < 0x80 then continue := false
  done;
  !v

let unzigzag z = (z lsr 1) lxor -(z land 1)

let grow a n =
  if Array.length a >= n then a
  else begin
    let b = Array.make (max n (2 * Array.length a)) 0 in
    Array.blit a 0 b 0 (Array.length a);
    b
  end

(* The triangles of a walk of [m] points ([st.walk]), from the masks, into the indices
   [st.ni ..], up to [limit]. A position [at] goes round the walk: a triangle's first
   point is where it stands when the triangle comes, its second where it stands once the
   left subtree is done (one step on if there is none), its third likewise after the
   right subtree. A triangle waiting for a subtree is on the stack with 0 (its left one,
   no right one), 1 (its left one, a right one to come) or 2 (its right one); its slots
   are written as if known, then again once they are (as decode_clc.wat: the masks are
   about as random as two bits can be, so as few branches as can be). *)
let tree st ~m ~limit =
  if m < 3 then format_error "a walk of %d points" m;
  let nt = m - 2 in
  if 3 * nt > limit - st.ni then format_error "a walk of %d points past its group" m;
  if st.mp + nt > 4 * String.length st.bits then format_error "tri_bits: truncated (%d masks)" (st.mp + nt);
  st.stack <- grow st.stack m;
  let w = st.walk and stack = st.stack and out = st.out and bits = st.bits in
  (* m - 2 triangles exactly: the masks of a well-formed tree end it there. *)
  let at = ref 0 and sp = ref 0 and mp = ref st.mp and slot = ref st.ni in
  let last = m - 1 in
  for _ = 1 to nt do
    let i = !mp in
    let msk = (Char.code (String.unsafe_get bits (i lsr 2)) lsr ((i land 3) lsl 1)) land 3 in
    mp := i + 1;
    let s = !slot in
    slot := s + 3;
    let a = !at in
    Array.unsafe_set out s (Array.unsafe_get w a);
    let a = a + (1 - (msk land 1)) in
    if a > last then format_error "walk: past its end";
    Array.unsafe_set out (s + 1) (Array.unsafe_get w a);
    let a = a + ((msk - 1) lsr (Sys.int_size - 1)) (* one more step without children *) in
    if a > last then format_error "walk: past its end";
    Array.unsafe_set out (s + 2) (Array.unsafe_get w a);
    at := a;
    if msk <> 0 then begin
      (* State 0 for a mask of 1, 2 for 2, 1 for 3. *)
      Array.unsafe_set stack !sp ((s lsl 2) lor ((96 lsr (2 * msk)) land 3));
      incr sp
    end
    else begin
      (* A subtree done: on to the triangles waiting for it. *)
      let unwinding = ref true in
      while !unwinding && !sp > 0 do
        let top = !sp - 1 in
        let e = Array.unsafe_get stack top in
        let s = e lsr 2 in
        match e land 3 with
        | 2 ->
            Array.unsafe_set out (s + 2) (Array.unsafe_get w !at);
            sp := top
        | 0 ->
            Array.unsafe_set out (s + 1) (Array.unsafe_get w !at);
            incr at;
            if !at > last then format_error "walk: past its end";
            Array.unsafe_set out (s + 2) (Array.unsafe_get w !at);
            sp := top
        | _ ->
            Array.unsafe_set out (s + 1) (Array.unsafe_get w !at);
            Array.unsafe_set stack top ((s lsl 2) lor 2);
            unwinding := false
      done
    end
  done;
  st.mp <- !mp;
  st.ni <- !slot;
  if !sp <> 0 || !at <> last then format_error "walk: ends at %d of %d, %d triangles waiting" !at m !sp

(* One feature, whose points are [base .. base + npts - 1], into the indices
   [st.ni .. limit - 1]. *)
let decode_feature st ~base ~npts ~limit =
  let h = varint st in
  if h = 0 then ()
  else if h land 1 = 1 then begin
    let t = h lsr 1 in
    if 3 * t > limit - st.ni then format_error "explicit feature: %d triangles past its group" t;
    for _ = 1 to 3 * t do
      let v = varint st in
      if v >= npts then format_error "explicit feature: point %d of %d" v npts;
      st.out.(st.ni) <- base + v;
      st.ni <- st.ni + 1
    done
  end
  else if h land 3 = 0 then begin
    (* One component, walking up from the feature's first point. *)
    let m = h lsr 2 in
    if m > npts then format_error "a walk of %d points in a feature of %d" m npts;
    st.walk <- grow st.walk m;
    let w = st.walk in
    for t = 0 to m - 1 do
      Array.unsafe_set w t (base + t)
    done;
    tree st ~m ~limit
  end
  else begin
    let ncomp = h lsr 2 in
    if ncomp > limit - st.ni then format_error "feature: %d components" ncomp;
    let cursor = ref 0 in
    for _ = 1 to ncomp do
      (* The walk: at most as many points as the group has triangles left, plus 2. *)
      let room = ((limit - st.ni) / 3) + 2 in
      let nruns = varint st in
      if nruns < 1 || nruns > room then format_error "component: %d runs" nruns;
      let m = ref 0 in
      for _ = 1 to nruns do
        let s = !cursor + unzigzag (varint st) and l = unzigzag (varint st) in
        let k = abs l in
        if l = 0 || !m + k > room then format_error "run of %d points in a walk of at most %d" l room;
        let e = s + l - if l > 0 then 1 else -1 in
        if s < 0 || s >= npts || e < 0 || e >= npts then format_error "run %d..%d out of the feature's %d points" s e npts;
        st.walk <- grow st.walk (!m + k);
        let step = if l > 0 then 1 else -1 in
        for t = 0 to k - 1 do
          Array.unsafe_set st.walk (!m + t) (base + s + (step * t))
        done;
        m := !m + k;
        cursor := s + l
      done;
      tree st ~m:!m ~limit
    done
  end

let new_state ~topo ~bits ~total =
  { topo; tp = 0; bits; mp = 0; out = Array.make total 0; ni = 0; walk = Array.make 256 0; stack = Array.make 256 0 }

let finish st =
  if st.tp <> String.length st.topo then format_error "tri_topology: %d bytes left" (String.length st.topo - st.tp);
  if (st.mp + 3) / 4 <> String.length st.bits then
    format_error "tri_bits: %d bytes for %d masks" (String.length st.bits) st.mp

let total_indices (c : Map_chunk.t) = Array.fold_left (fun n (g : Map_chunk.group) -> n + max 0 g.index_count) 0 c.groups
let wide c = Map_chunk.points c > Map_chunk.max_u16_points

(* The indices of a chunk, as ints. *)
let decode_ints (c : Map_chunk.t) =
  match c.coded with
  | { topology; bits } ->
      let np = Map_chunk.points c in
      let st = new_state ~topo:topology ~bits ~total:(total_indices c) in
      let nf = Bigarray.Array1.dim c.feat_point in
      Array.iter
        (fun (g : Map_chunk.group) ->
          if g.index_count > 0 then begin
            if g.index_first <> st.ni then format_error "group %d: index range not contiguous" g.cls;
            let limit = g.index_first + g.index_count in
            let last = g.feature_first + g.feature_count - 1 in
            if g.feature_first < 0 || last >= nf then format_error "group %d: features out of range" g.cls;
            let gend = g.point_first + g.point_count in
            for f = g.feature_first to last do
              let base = Int32.to_int c.feat_point.{f} in
              let stop = if f < last then Int32.to_int c.feat_point.{f + 1} else gend in
              if base < 0 || stop < base || stop > np then format_error "feature %d: points %d..%d" f base stop;
              decode_feature st ~base ~npts:(stop - base) ~limit
            done;
            if st.ni <> limit then format_error "group (%d, %d): %d indices decoded, %d expected" g.cls g.bucket (st.ni - g.index_first) g.index_count
          end)
        c.groups;
      finish st;
      st.out

let decode_bytes c =
  let a = decode_ints c in
  let n = Array.length a in
  if wide c then begin
    let b = Bytes.create (4 * n) in
    for i = 0 to n - 1 do
      Bytes.set_int32_le b (4 * i) (Int32.of_int (Array.unsafe_get a i))
    done;
    b
  end
  else begin
    let b = Bytes.create (2 * n) in
    for i = 0 to n - 1 do
      Bytes.set_uint16_le b (2 * i) (Array.unsafe_get a i)
    done;
    b
  end

let decode c : Map_chunk.indices =
  let a = decode_ints c in
  let n = Array.length a in
  if wide c then begin
    let b = Bigarray.Array1.create Bigarray.int32 Bigarray.c_layout n in
    for i = 0 to n - 1 do
      Bigarray.Array1.unsafe_set b i (Int32.of_int (Array.unsafe_get a i))
    done;
    U32 b
  end
  else begin
    let b = Bigarray.Array1.create Bigarray.int16_unsigned Bigarray.c_layout n in
    for i = 0 to n - 1 do
      Bigarray.Array1.unsafe_set b i (Array.unsafe_get a i)
    done;
    U16 b
  end

(* ---- The writer, with a round trip per feature ---- *)

type writer = {
  topology_buf : Buffer.t;
  bits_buf : bits;
  enc : enc_scratch;
  rt_topo : Buffer.t;
  rt_bits : bits;
  mutable rt_walk : int array;
  mutable rt_stack : int array;
  mutable rt_out : int array;
  mutable rt_norm1 : int array;
  mutable rt_norm2 : int array;
}

let writer () =
  {
    topology_buf = Buffer.create 4096;
    bits_buf = new_bits ();
    enc = new_enc_scratch ();
    rt_topo = Buffer.create 64;
    rt_bits = { buf = Buffer.create 64; byte = 0; count = 0 };
    rt_walk = Array.make 64 0;
    rt_stack = Array.make 64 0;
    rt_out = Array.make 64 0;
    rt_norm1 = Array.make 32 0;
    rt_norm2 = Array.make 32 0;
  }

let topology w = Buffer.contents w.topology_buf
let bits w = bits_contents w.bits_buf

let pack_tri a b c =
  if a <= b && a <= c then (a lsl 40) lor (b lsl 20) lor c
  else if b <= c then (b lsl 40) lor (c lsl 20) lor a
  else (c lsl 40) lor (a lsl 20) lor b

let insertion_sort_prefix (a : int array) n =
  for i = 1 to n - 1 do
    let x = Array.unsafe_get a i in
    let j = ref (i - 1) in
    while !j >= 0 && Array.unsafe_get a !j > x do
      Array.unsafe_set a (!j + 1) (Array.unsafe_get a !j);
      decr j
    done;
    Array.unsafe_set a (!j + 1) x
  done

(* Triangles as a sorted array of packed 60-bit ints (20 bits per index) when indices fit
   in 20 bits (always true for u16 chunks), avoiding tuple allocations and polymorphic
   compare_val. *)
let normalise_packed_into (tris : int array) (out : int array) nt =
  for t = 0 to nt - 1 do
    let h = 3 * t in
    let a = Array.unsafe_get tris h
    and b = Array.unsafe_get tris (h + 1)
    and c = Array.unsafe_get tris (h + 2) in
    Array.unsafe_set out t (pack_tri a b c)
  done;
  if nt <= 16 then insertion_sort_prefix out nt
  else begin
    let tmp = Array.sub out 0 nt in
    Array.sort Int.compare tmp;
    Array.blit tmp 0 out 0 nt
  end

let equal_int_prefix (a : int array) (b : int array) n =
  let rec go i =
    if i = n then true
    else if Array.unsafe_get a i = Array.unsafe_get b i then go (i + 1)
    else false
  in
  go 0

let normalise_tuples (tris : int array) nt =
  let a =
    Array.init nt (fun t ->
        let x = tris.(3 * t) and y = tris.((3 * t) + 1) and z = tris.((3 * t) + 2) in
        if x <= y && x <= z then (x, y, z) else if y <= z then (y, z, x) else (z, x, y))
  in
  Array.sort
    (fun (a1, b1, c1) (a2, b2, c2) ->
      let c = Int.compare a1 a2 in
      if c <> 0 then c
      else
        let c = Int.compare b1 b2 in
        if c <> 0 then c else Int.compare c1 c2)
    a;
  a

let equal_tuple_arrays (a : (int * int * int) array) (b : (int * int * int) array) =
  let n = Array.length a in
  if n <> Array.length b then false
  else
    let rec go i =
      if i = n then true
      else
        let a1, b1, c1 = Array.unsafe_get a i and a2, b2, c2 = Array.unsafe_get b i in
        if a1 = a2 && b1 = b2 && c1 = c2 then go (i + 1) else false
    in
    go 0

let round_trip w tris coding =
  Buffer.clear w.rt_topo;
  Buffer.clear w.rt_bits.buf;
  w.rt_bits.byte <- 0;
  w.rt_bits.count <- 0;
  write_coded w.rt_topo w.rt_bits coding;
  let n = Array.length tris in
  let nt = n / 3 in
  let npts =
    let m = ref 0 in
    for i = 0 to n - 1 do
      let v = Array.unsafe_get tris i in
      if v > !m then m := v
    done;
    !m + 1
  in
  if Array.length w.rt_out < n then w.rt_out <- Array.make (max n (2 * Array.length w.rt_out)) 0;
  let st =
    {
      topo = Buffer.contents w.rt_topo;
      tp = 0;
      bits = bits_contents w.rt_bits;
      mp = 0;
      out = w.rt_out;
      ni = 0;
      walk = w.rt_walk;
      stack = w.rt_stack;
    }
  in
  let res =
    match
      decode_feature st ~base:0 ~npts ~limit:n;
      finish st;
      st.ni
    with
    | ni when ni = n ->
        if npts < 1 lsl 20 then begin
          if Array.length w.rt_norm1 < nt then begin
            let cap = max nt (2 * Array.length w.rt_norm1) in
            w.rt_norm1 <- Array.make cap 0;
            w.rt_norm2 <- Array.make cap 0
          end;
          normalise_packed_into st.out w.rt_norm1 nt;
          normalise_packed_into tris w.rt_norm2 nt;
          equal_int_prefix w.rt_norm1 w.rt_norm2 nt
        end
        else equal_tuple_arrays (normalise_tuples st.out nt) (normalise_tuples tris nt)
    | _ -> false
    | exception Container.Format_error _ -> false
  in
  w.rt_walk <- st.walk;
  w.rt_stack <- st.stack;
  res

let tri_012 = (0 lsl 40) lor (1 lsl 20) lor 2
let tri_023 = (0 lsl 40) lor (2 lsl 20) lor 3
let tri_013 = (0 lsl 40) lor (1 lsl 20) lor 3
let tri_123 = (1 lsl 40) lor (2 lsl 20) lor 3

let add_feature w tris =
  let n = Array.length tris in
  if n = 0 then begin
    put_varint w.topology_buf 0;
    None
  end
  else if n = 3 then begin
    let a = Array.unsafe_get tris 0 and b = Array.unsafe_get tris 1 and c = Array.unsafe_get tris 2 in
    if a >= 0 && b >= 0 && c >= 0 && a < 3 && b < 3 && c < 3 && pack_tri a b c = tri_012 then begin
      put_varint w.topology_buf 12;
      put_mask w.bits_buf 0;
      None
    end
    else
      match encode_feature_with w.enc tris with
      | Error f ->
          write_explicit w.topology_buf tris;
          Some f
      | Ok coding ->
          if round_trip w tris coding then begin
            Buffer.add_buffer w.topology_buf w.rt_topo;
            List.iter (put_mask w.bits_buf) (snd coding);
            None
          end
          else begin
            write_explicit w.topology_buf tris;
            Some Round_trip
          end
  end
  else if n = 6 then begin
    let a0 = Array.unsafe_get tris 0 and b0 = Array.unsafe_get tris 1 and c0 = Array.unsafe_get tris 2
    and a1 = Array.unsafe_get tris 3 and b1 = Array.unsafe_get tris 4 and c1 = Array.unsafe_get tris 5 in
    let fast_mask =
      if (a0 lor b0 lor c0 lor a1 lor b1 lor c1) land lnot 3 = 0 then
        let t0 = pack_tri a0 b0 c0 and t1 = pack_tri a1 b1 c1 in
        let p0 = min t0 t1 and p1 = max t0 t1 in
        if p0 = tri_012 && p1 = tri_023 then 1
        else if p0 = tri_013 && p1 = tri_123 then 2
        else 0
      else 0
    in
    if fast_mask <> 0 then begin
      put_varint w.topology_buf 16;
      put_mask w.bits_buf fast_mask;
      put_mask w.bits_buf 0;
      None
    end
    else
      match encode_feature_with w.enc tris with
      | Error f ->
          write_explicit w.topology_buf tris;
          Some f
      | Ok coding ->
          if round_trip w tris coding then begin
            Buffer.add_buffer w.topology_buf w.rt_topo;
            List.iter (put_mask w.bits_buf) (snd coding);
            None
          end
          else begin
            write_explicit w.topology_buf tris;
            Some Round_trip
          end
  end
  else
    match encode_feature_with w.enc tris with
    | Error f ->
        write_explicit w.topology_buf tris;
        Some f
    | Ok coding ->
        if round_trip w tris coding then begin
          Buffer.add_buffer w.topology_buf w.rt_topo;
          List.iter (put_mask w.bits_buf) (snd coding);
          None
        end
        else begin
          write_explicit w.topology_buf tris;
          Some Round_trip
        end
