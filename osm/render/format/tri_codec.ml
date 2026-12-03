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

let fail f = raise (Fail f)

(* Half-edge [h = 3t + i] goes from corner [i] of triangle [t] to the next corner; it
   also names the corner it leaves from. *)
let next h = if h mod 3 = 2 then h - 2 else h + 1
let prev h = if h mod 3 = 0 then h + 2 else h - 1

let twins tris =
  let n = Array.length tris in
  let nv = 1 + Array.fold_left max 0 tris in
  let tbl = Hashtbl.create (2 * n) in
  for h = 0 to n - 1 do
    let u = tris.(h) and v = tris.(next h) in
    if u = v then fail Repeated_vertex;
    let k = (u * nv) + v in
    if Hashtbl.mem tbl k then fail Shared_edge;
    Hashtbl.replace tbl k h
  done;
  Array.init n (fun h -> match Hashtbl.find_opt tbl ((tris.(next h) * nv) + tris.(h)) with Some h' -> h' | None -> -1)

(* The boundary loops: arrays of the half-edges without a twin ([twin h < 0]), each
   followed by the boundary half-edge leaving its end, found by turning round that
   point through its fan. *)
let trace n twin =
  let nxt = Array.make n (-1) in
  for h = 0 to n - 1 do
    if twin h < 0 then begin
      let h1 = ref (next h) and guard = ref 0 in
      while twin !h1 >= 0 do
        h1 := next (twin !h1);
        incr guard;
        if !guard > n then fail Open_boundary
      done;
      nxt.(h) <- !h1
    end
  done;
  let seen = Array.make n false in
  let loops = ref [] in
  for h = 0 to n - 1 do
    if nxt.(h) >= 0 && not seen.(h) then begin
      let loop = ref [] and x = ref h in
      while not seen.(!x) do
        seen.(!x) <- true;
        loop := !x :: !loop;
        x := nxt.(!x)
      done;
      if !x <> h then fail Open_boundary;
      loops := Array.of_list (List.rev !loop) :: !loops
    end
  done;
  Array.of_list (List.rev !loops)

(* The loop and the position in it of every corner (each corner of a fan has the
   position of the boundary half-edge that starts the fan); -1 for a corner on no
   loop, a point inside. *)
let fans n twin loops =
  let pos = Array.make n (-1) and loop_of = Array.make n (-1) in
  Array.iteri
    (fun l loop ->
      Array.iteri
        (fun p h ->
          pos.(h) <- p;
          loop_of.(h) <- l;
          let x = ref (twin (prev h)) in
          while !x >= 0 do
            if pos.(!x) >= 0 then fail Not_a_disc;
            pos.(!x) <- p;
            loop_of.(!x) <- l;
            x := twin (prev !x)
          done)
        loop)
    loops;
  (loop_of, pos)

let rec find par x =
  if par.(x) = x then x
  else begin
    let r = find par par.(x) in
    par.(x) <- r;
    r
  end

(* Where to start a walk (a cyclic sequence of points) so that it splits into few
   runs: at a jump (a step other than +1 or -1), the first one, if any. *)
let rotation walk =
  let m = Array.length walk in
  let rec go i =
    if i = m then 0
    else
      let d = walk.(i) - walk.((i + m - 1) mod m) in
      if d <> 1 && d <> -1 then i else go (i + 1)
  in
  go 0

let encode_feature tris =
  try
    let n = Array.length tris in
    if n = 0 || n mod 3 <> 0 then invalid_arg "Tri_codec.encode_feature";
    Array.iter (fun v -> if v < 0 then invalid_arg "Tri_codec.encode_feature: negative point") tris;
    let nt = n / 3 in
    let twin = twins tris in
    let twin_of h = twin.(h) in
    let loops = trace n twin_of in
    let ring_of, _ = fans n twin_of loops in
    if Array.exists (fun l -> l < 0) ring_of then fail Interior_vertex;
    (* Connected components, numbered in the order of their first triangle. *)
    let par = Array.init nt Fun.id in
    for h = 0 to n - 1 do
      let h' = twin.(h) in
      if h' >= 0 then par.(find par (h / 3)) <- find par (h' / 3)
    done;
    let comp = Array.make nt (-1) and ncomp = ref 0 in
    for t = 0 to nt - 1 do
      let r = find par t in
      if comp.(r) < 0 then begin
        comp.(r) <- !ncomp;
        incr ncomp
      end;
      comp.(t) <- comp.(r)
    done;
    (* The cuts: interior edges joining two loops not yet joined. *)
    let nl = Array.length loops in
    let lpar = Array.init nl Fun.id in
    let cut = Array.make n false in
    for h = 0 to n - 1 do
      let h' = twin.(h) in
      if h' >= 0 && tris.(h) < tris.(next h) then begin
        let a = find lpar ring_of.(h) and b = find lpar ring_of.(next h) in
        if a <> b then begin
          lpar.(a) <- b;
          cut.(h) <- true;
          cut.(h') <- true
        end
      end
    done;
    let twin_cut h = if cut.(h) then -1 else twin.(h) in
    let walks = trace n twin_cut in
    if Array.length walks <> !ncomp then fail Not_a_disc;
    (* Walk [c] is component [c]'s, rotated to start at a jump. *)
    let by_comp = Array.make !ncomp [||] in
    Array.iter
      (fun loop ->
        let c = comp.(loop.(0) / 3) in
        if by_comp.(c) <> [||] then fail Not_a_disc;
        let pts = Array.map (fun h -> tris.(h)) loop in
        let r = rotation pts and m = Array.length loop in
        by_comp.(c) <- Array.init m (fun i -> loop.((i + r) mod m)))
      walks;
    let walk_of, wpos = fans n twin_cut by_comp in
    (* The apex of the triangle on each walk edge (i, j), i < j. *)
    let apex = Array.map (fun w -> Hashtbl.create (Array.length w)) by_comp in
    let count = Array.make !ncomp 0 in
    for t = 0 to nt - 1 do
      let c = walk_of.(3 * t) in
      if c <> comp.(t) || walk_of.((3 * t) + 1) <> c || walk_of.((3 * t) + 2) <> c then fail Not_a_disc;
      let a = wpos.(3 * t) and b = wpos.((3 * t) + 1) and d = wpos.((3 * t) + 2) in
      let i, k, j = if a < b && a < d then (a, b, d) else if b < d then (b, d, a) else (d, a, b) in
      if not (i < k && k < j) then fail Against_walk;
      let m = Array.length by_comp.(c) in
      if Hashtbl.mem apex.(c) ((i * m) + j) then fail Against_walk;
      Hashtbl.replace apex.(c) ((i * m) + j) k;
      count.(c) <- count.(c) + 1
    done;
    let masks = ref [] in
    Array.iteri
      (fun c w ->
        let m = Array.length w in
        if count.(c) <> m - 2 then fail Not_a_disc;
        let stack = Stack.create () in
        Stack.push (0, m - 1) stack;
        let visited = ref 0 in
        while not (Stack.is_empty stack) do
          let i, j = Stack.pop stack in
          let k = match Hashtbl.find_opt apex.(c) ((i * m) + j) with Some k -> k | None -> fail Not_a_disc in
          incr visited;
          let left = k > i + 1 and right = j > k + 1 in
          masks := ((if left then 1 else 0) lor if right then 2 else 0) :: !masks;
          if right then Stack.push (k, j) stack;
          if left then Stack.push (i, k) stack
        done;
        if !visited <> m - 2 then fail Not_a_disc)
      by_comp;
    Ok (Array.to_list (Array.map (Array.map (fun h -> tris.(h))) by_comp), List.rev !masks)
  with Fail f -> Error f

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

let write_coded topo bits (walks, masks) =
  (match walks with
  | [ w ] when runs w = [ (0, Array.length w) ] -> put_varint topo (4 * Array.length w)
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
  | None -> format_error "the chunk has no coded triangles"
  | Some { topology; bits } ->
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

let with_indices (c : Map_chunk.t) = if Map_chunk.has_indices c then c else { c with indices = decode c }

(* ---- The writer, with a round trip per feature ---- *)

type writer = { topology_buf : Buffer.t; bits_buf : bits }

let writer () = { topology_buf = Buffer.create 4096; bits_buf = new_bits () }
let topology w = Buffer.contents w.topology_buf
let bits w = bits_contents w.bits_buf

(* Triangles as a sorted list of triples, each starting from its smallest point. *)
let normalise tris =
  List.init
    (Array.length tris / 3)
    (fun t ->
      let a = tris.(3 * t) and b = tris.((3 * t) + 1) and c = tris.((3 * t) + 2) in
      if a <= b && a <= c then (a, b, c) else if b <= c then (b, c, a) else (c, a, b))
  |> List.sort compare

let round_trip tris coding =
  let topo = Buffer.create 64 and bits = new_bits () in
  write_coded topo bits coding;
  let n = Array.length tris in
  let st = new_state ~topo:(Buffer.contents topo) ~bits:(bits_contents bits) ~total:n in
  match
    decode_feature st ~base:0 ~npts:(1 + Array.fold_left max 0 tris) ~limit:n;
    finish st;
    st.ni
  with
  | ni when ni = n -> if normalise st.out = normalise tris then Some (topo, bits) else None
  | _ -> None
  | exception Container.Format_error _ -> None

let add_feature w tris =
  if Array.length tris = 0 then begin
    put_varint w.topology_buf 0;
    None
  end
  else
    let explicit reason =
      write_explicit w.topology_buf tris;
      Some reason
    in
    match encode_feature tris with
    | Error f -> explicit f
    | Ok coding -> (
        match round_trip tris coding with
        | None -> explicit Round_trip
        | Some _ ->
            write_coded w.topology_buf w.bits_buf coding;
            None)
