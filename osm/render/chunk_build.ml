open Engine
open Map_format
module T = Tiers.Feature

type options = {
  target_bytes : int;
  fanout : int;
  tiers : Tiers.tier array;
  join_lines : bool;
  labels : bool;
  label_bytes : int;
  format_v3 : bool;
  check_fills : bool;
  pois : bool;
  poi_label_bytes : int;
  drop_intermediate : bool;
  origin : (float * float) option;
  part_bytes : int option;
}

let default_options =
  {
    target_bytes = 128 * 1024;
    fanout = 16;
    tiers = Tiers.defaults;
    join_lines = true;
    labels = true;
    label_bytes = 32 * 1024;
    format_v3 = false;
    check_fills = false;
    pois = false;
    poi_label_bytes = 8 * 1024;
    drop_intermediate = false;
    origin = None;
    part_bytes = None;
  }

type fill_stats = {
  filled : int array;
  zero_area : int array;
  uncovered : int array;
  area2 : int array;
  area2_error : int array;
  fallback : int array;
  fallback_uncovered : int array;
  overdrawn : int array;
}

let new_fill_stats () =
  let z () = Array.make Style.count 0 in
  {
    filled = z ();
    zero_area = z ();
    uncovered = z ();
    area2 = z ();
    area2_error = z ();
    fallback = z ();
    fallback_uncovered = z ();
    overdrawn = z ();
  }

type tier_stats = {
  tier : Tiers.stats;
  chunks : int;
  jump_cuts : int;
      (** Chunks cut before a row that would grow their box too much ({!jump}).
      *)
  bytes : int;
  chunk_sizes : int array;
  features : int;
  points : int;
  triangles : int;
  point_bytes : int;
  feature_bytes : int;
  coded_bytes : int;
  coded_features : int;
  explicit_features : (Tri_codec.failure * int) list;
  tier_seconds : float;
  chunk_seconds : float;
  chunk_wall_seconds : float;
  triangulation_seconds : float;
  oracle_seconds : float;
  fills : fill_stats;
}

type label_cut = {
  pieces : int;
  piece_bytes : int;
  next_piece_bytes : int;
  barrier : bool;
  fallback : bool;
}

type label_stats = {
  labels : int;
  label_points : int;
  label_chunks : int;
  label_chunk_bytes : int;
  text_bytes : int;
  label_jump_cuts : int;
  label_target : int;
  label_pieces : int;
  label_merge_jumps : int;
  label_fallbacks : int;
  label_cuts : label_cut array;
}

type stats = {
  lines : Line_merge.stats option;
  coarse_lines : Line_merge.stats option;
  line_seconds : float;
  line_memory : Memory.usage;
  tiers : tier_stats array;
  label_sources : Labels.stats option;
  label_seconds : float;
  label_tiers : label_stats array;
  poi_sources : Pois.stats option;
}

let point_layout ~cls ~closed parts =
  let stroke = Style.has_stroke cls in
  let n = ref 0 in
  for k = 0 to Array.length parts - 2 do
    let len = parts.(k + 1) - parts.(k) in
    n := !n + len + if closed then if stroke then 2 else 0 else 1
  done;
  !n

let[@inline always] point_layout_sub_i32 ~cls ~closed
    (parts : Engine_buffer.int32s) p0 np =
  if np <= 0 then 0
  else
    let module A = Bigarray.Array1 in
    let extra = if closed then if Style.has_stroke cls then 2 else 0 else 1 in
    Int32.to_int (A.unsafe_get parts (p0 + np))
    - Int32.to_int (A.unsafe_get parts p0)
    + (np * extra)

(* ---- Features read from a tier table ---- *)

type feature = {
  cls : int;
  bucket : int;
  osm_type : Map_chunk.osm_type;
  osm_id : int;
  piece : bool;
  closed : bool;
  xs : float array;  (** Format v2: frame coordinates, float64. *)
  ys : float array;
  parts : int array;
  triangles : int array;  (** Indices into the feature's vertices. *)
  points : int;  (** {!point_layout}. *)
}

(* The bytes a feature adds to a chunk, to cut chunks of about the target size: coded
   triangles are counted as a few bytes of walk per ring and two bits per triangle. *)
let[@inline always] feature_bytes_raw ~points ~np ~nt_indices =
  let nt = nt_indices / 3 in
  (8 * points) + (if nt > 0 then (4 * np) + 1 + ((nt + 3) / 4) else 0) + 16

(* [3 * triangles] of a fill of [nv] vertices, [nr] rings and [npoly] polygons, before
   triangulating it: a simple polygon of [v] vertices and [h] holes has [v + 2 h - 2].
   The builder drops the few of zero area, so this is an estimate. *)
let[@inline always] fill_indices ~nv ~nr ~npoly =
  max 0 (3 * (nv + (2 * nr) - (4 * npoly)))

let feature_bytes f =
  feature_bytes_raw ~points:f.points
    ~np:(Array.length f.parts - 1)
    ~nt_indices:(Array.length f.triangles)

let v3_quantum tier = match tier with 0 | 1 -> 10. | 2 | 3 -> 1. | _ -> 0.1

(* ---- Cuts at jumps ---- *)

(* A chunk is a run of rows of the tier table, in the order of its key (a Hilbert curve
   in Web Mercator, Tiers.Feature.hilbert), cut at about [target_bytes]. Where the data
   is sparse along the curve, two consecutive rows can lie far apart, and a chunk holding
   both gets a box spanning the gap, which every view over it fetches (a chunk of 990 x 861
   km at Iceland's tier 2). So a chunk is also cut before a row across a gap: when its box, grown to
   the row's nearest point and then by a square of [jump_px] pixels at the tier's detail
   zoom, would be more than twice ([Content_cuts.jump_factor]) as large in area as without the row. The
   box grown by a view has an area proportional to the number of views, placed uniformly,
   that meet it: such a row would double the fetches of the chunk's bytes. The square is
   of the order of a view at the tier's zooms (a view 800 pixels wide is 800 to 2263
   pixels at the detail zoom in the last tier, from zoom 16 to 14.5); 1024 pixels gave
   the same bytes per view with twice the chunks cut, and a box grown to the whole row
   (not its nearest point) cut a chunk before every large row next to small ones. Measured in bench/m10-france.md,
   "Chunk order in Mercator and cuts at jumps". *)
let jump_px = 2048.

(* Whether adding a row of box [r] to a chunk of box [b] (min_x, min_y, max_x, max_y) is a
   jump, [margin] the side of the square in the boxes' units. Only the gap counts: the box
   is grown to the row's nearest point, not to the whole row (a row as large as a cell
   next to a chunk of small rows is no jump). *)
let jump_coords = Content_cuts.jump_coords
let[@inline always] fmin (a : float) (b : float) = if a <. b then a else b
let[@inline always] fmax (a : float) (b : float) = if a >. b then a else b

let jump ~margin (x0, y0, x1, y1) (a0, b0, a1, b1) =
  jump_coords ~margin x0 y0 x1 y1 a0 b0 a1 b1

let jump_margin ~format_v3 ~index (tr : Tiers.tier) =
  jump_px
  *. Tiers.pixel_m tr.detail_zoom
  /. if format_v3 then v3_quantum index else 1.

let project_and_box ~format_v3 frame (lons : int array) (lats : int array) =
  let n = Array.length lons in
  if Array.length lats <> n then invalid_arg "Chunk_build.project_and_box";
  let xs = Array.create_float n and ys = Array.create_float n in
  let x0 = ref infinity
  and y0 = ref infinity
  and x1 = ref neg_infinity
  and y1 = ref neg_infinity in
  if format_v3 then
    for i = 0 to n - 1 do
      let x = float (Array.unsafe_get lons i)
      and y = float (Array.unsafe_get lats i) in
      Array.unsafe_set xs i x;
      Array.unsafe_set ys i y;
      if x <. !x0 then x0 := x;
      if x >. !x1 then x1 := x;
      if y <. !y0 then y0 := y;
      if y >. !y1 then y1 := y
    done
  else
    for i = 0 to n - 1 do
      let x = Map_pack.x_of_lon frame (Array.unsafe_get lons i)
      and y = Map_pack.y_of_lat frame (Array.unsafe_get lats i) in
      Array.unsafe_set xs i x;
      Array.unsafe_set ys i y;
      if x <. !x0 then x0 := x;
      if x >. !x1 then x1 := x;
      if y <. !y0 then y0 := y;
      if y >. !y1 then y1 := y
    done;
  (xs, ys, (!x0, !y0, !x1, !y1))

let fast_blit_payload b off = function
  | Container.F32 a -> Engine_kernels.Active.blit_f32_to_bytes a b ~off
  | Container.U32 a | Container.I32 a ->
      Engine_kernels.Active.blit_i32_to_bytes a b ~off
  | Container.F64 a -> Engine_kernels.Active.blit_f64_to_bytes a b ~off
  | p -> Container.blit_payload b off p

(* ---- Growable arrays ---- *)

module Grow = struct
  type 'a t = { mutable a : 'a array; mutable n : int; zero : 'a }

  let create zero = { a = Array.make 1024 zero; n = 0; zero }

  let add t x =
    if t.n = Array.length t.a then begin
      let b = Array.make (2 * t.n) t.zero in
      Array.blit t.a 0 b 0 t.n;
      t.a <- b
    end;
    t.a.(t.n) <- x;
    t.n <- t.n + 1

  let length t = t.n
  let to_array t = Array.sub t.a 0 t.n
end

(* ---- One chunk ---- *)

(* Coded features, and those left explicit by reason. *)
type coded_stats = {
  mutable coded : int;
  explicit : int array (* by Tri_codec.failures *);
}

let failure_index (f : Tri_codec.failure) =
  let rec go i = function
    | [] -> assert false
    | g :: rest -> if Poly.(g = f) then i else go (i + 1) rest
  in
  go 0 Tri_codec.failures

(* ---- One chunk of format v3, from features on the tier's grid ---- *)

(* The layout of a group, from what the builder knows of its features: rings of a class
   with a stroke are closed again, so Closed; rings of a fill alone are a run of
   vertices, Raw; lines, Open, and so are outlines (rings of a class with a stroke and
   no fill) in a group that also has lines (their pieces once shattered): those store
   their closing vertex (§4.2). *)

(* Fill-only polygons with holes: one part per ring (Raw groups) instead of one part per
   feature. Measured larger (see bench/m10-france.md, "Map chunk v3, phase 2"). *)
let raw_ring_parts = false

(* ---- Flat off-heap v3 feature staging ----
   All per-slice and per-chunk v3 staging lives in off-heap [Engine_buffer.int32s] /
   [int64s] Bigarrays (and unboxed [float array] boxes), avoiding OCaml major-heap
   marking/sweeping, [caml_uniform_array_make], [caml_uniform_array_blit] write
   barriers, and [int array -> int32s] copies before earcut triangulation. *)

let[@inline always] i32_get (a : Engine_buffer.int32s) i =
  Int32.to_int (Bigarray.Array1.unsafe_get a i)

let[@inline always] i32_set (a : Engine_buffer.int32s) i v =
  Bigarray.Array1.unsafe_set a i (Int32.of_int v)

let[@inline always] fits_i32 (x : int) =
  (x + 0x80000000) land lnot 0xffffffff = 0

(* Slice metadata packed into one int32s of length [7 * s_stride] where [s_stride] is
   the number of features + 1:
   slot 0: cls, 1: bucket, 2: flags ((info_code lsl 1) lor closed), 3: points,
   4: v_off, 5: p_off, 6: t_off. *)
type v3_slice = {
  s_stride : int;
  s_meta : Engine_buffer.int32s;
  s_id : Engine_buffer.int64s;
  s_ixs : Engine_buffer.int32s;
  s_iys : Engine_buffer.int32s;
  s_parts : Engine_buffer.int32s;
  s_tris : Engine_buffer.int32s;
}

(* Chunk metadata packed into one int32s of length [7 * c_stride] where [c_stride = c_cap + 1]:
   slot 0: cls, 1: bucket, 2: flags, 3: points, 4: v_off, 5: p_off, 6: t_off. *)
type v3_chunk_buf = {
  mutable c_nf : int;
  mutable c_cap : int;
  mutable c_meta : Engine_buffer.int32s;
  mutable c_id : Engine_buffer.int64s;
  mutable c_v_len : int;
  mutable c_ixs : Engine_buffer.int32s;
  mutable c_iys : Engine_buffer.int32s;
  mutable c_p_len : int;
  mutable c_parts : Engine_buffer.int32s;
  mutable c_t_len : int;
  mutable c_tris : Engine_buffer.int32s;
}

let new_v3_chunk_buf ~nf_cap ~v_cap ~p_cap ~t_cap =
  let stride = nf_cap + 1 in
  let c_meta = Engine_buffer.create Engine_buffer.int32 (7 * stride) in
  i32_set c_meta (4 * stride) 0;
  i32_set c_meta (5 * stride) 0;
  i32_set c_meta (6 * stride) 0;
  {
    c_nf = 0;
    c_cap = nf_cap;
    c_meta;
    c_id = Engine_buffer.create Engine_buffer.int64 nf_cap;
    c_v_len = 0;
    c_ixs = Engine_buffer.create Engine_buffer.int32 v_cap;
    c_iys = Engine_buffer.create Engine_buffer.int32 v_cap;
    c_p_len = 0;
    c_parts = Engine_buffer.create Engine_buffer.int32 p_cap;
    c_t_len = 0;
    c_tris = Engine_buffer.create Engine_buffer.int32 t_cap;
  }

let reset_v3_chunk_buf (c : v3_chunk_buf) =
  let stride = c.c_cap + 1 in
  c.c_nf <- 0;
  c.c_v_len <- 0;
  c.c_p_len <- 0;
  c.c_t_len <- 0;
  i32_set c.c_meta (4 * stride) 0;
  i32_set c.c_meta (5 * stride) 0;
  i32_set c.c_meta (6 * stride) 0

let destroy_v3_chunk_buf (c : v3_chunk_buf) =
  ignore (Engine_buffer.try_destroy c.c_meta);
  ignore (Engine_buffer.try_destroy c.c_id);
  ignore (Engine_buffer.try_destroy c.c_ixs);
  ignore (Engine_buffer.try_destroy c.c_iys);
  ignore (Engine_buffer.try_destroy c.c_parts);
  ignore (Engine_buffer.try_destroy c.c_tris)

type v3_slice_buf = {
  sb_cap : int;
  sb_meta : Engine_buffer.int32s;
  sb_id : Engine_buffer.int64s;
  sb_bx0 : float array;
  sb_by0 : float array;
  sb_bx1 : float array;
  sb_by1 : float array;
  mutable sb_ixs : Engine_buffer.int32s;
  mutable sb_iys : Engine_buffer.int32s;
  mutable sb_parts : Engine_buffer.int32s;
  mutable sb_tris : Engine_buffer.int32s;
  sb_fb : bytes;
}

let new_v3_slice_buf ~cap ~v_cap ~p_cap ~t_cap =
  let stride = cap + 1 in
  {
    sb_cap = cap;
    sb_meta = Engine_buffer.create Engine_buffer.int32 (7 * stride);
    sb_id = Engine_buffer.create Engine_buffer.int64 cap;
    sb_bx0 = Array.create_float cap;
    sb_by0 = Array.create_float cap;
    sb_bx1 = Array.create_float cap;
    sb_by1 = Array.create_float cap;
    sb_ixs = Engine_buffer.create Engine_buffer.int32 v_cap;
    sb_iys = Engine_buffer.create Engine_buffer.int32 v_cap;
    sb_parts = Engine_buffer.create Engine_buffer.int32 p_cap;
    sb_tris = Engine_buffer.create Engine_buffer.int32 t_cap;
    sb_fb = Bytes.create cap;
  }

let destroy_v3_slice_buf (sb : v3_slice_buf) =
  ignore (Engine_buffer.try_destroy sb.sb_meta);
  ignore (Engine_buffer.try_destroy sb.sb_id);
  ignore (Engine_buffer.try_destroy sb.sb_ixs);
  ignore (Engine_buffer.try_destroy sb.sb_iys);
  ignore (Engine_buffer.try_destroy sb.sb_parts);
  ignore (Engine_buffer.try_destroy sb.sb_tris)

let ensure_i32_cap (a : Engine_buffer.int32s) need min_cap =
  let cur = Bigarray.Array1.dim a in
  if cur >= need then a
  else begin
    let cap = ref (max min_cap cur) in
    while !cap < need do
      cap := 2 * !cap
    done;
    let b = Engine_buffer.create Engine_buffer.int32 !cap in
    ignore (Engine_buffer.try_destroy a);
    b
  end

type v3_worker_scratch = {
  mutable ws_slice : v3_slice_buf option;
  mutable ws_chunk : v3_chunk_buf option;
}

let v3_worker_scratch_key =
  Domain.DLS.new_key (fun () -> { ws_slice = None; ws_chunk = None })

let acquire_v3_worker_bufs () =
  let sc = Domain.DLS.get v3_worker_scratch_key in
  let sb =
    match sc.ws_slice with
    | Some s -> s
    | None ->
        let s =
          new_v3_slice_buf ~cap:1024 ~v_cap:16384 ~p_cap:4096 ~t_cap:32768
        in
        sc.ws_slice <- Some s;
        s
  in
  let cb =
    match sc.ws_chunk with
    | Some c ->
        reset_v3_chunk_buf c;
        c
    | None ->
        let c =
          new_v3_chunk_buf ~nf_cap:2048 ~v_cap:32768 ~p_cap:8192 ~t_cap:65536
        in
        sc.ws_chunk <- Some c;
        c
  in
  (sc, sb, cb)

let trim_v3_worker_bufs sc =
  (match sc.ws_slice with
  | Some sb
    when sb.sb_cap > 4096
         || Bigarray.Array1.dim sb.sb_ixs > 262144
         || Bigarray.Array1.dim sb.sb_parts > 131072
         || Bigarray.Array1.dim sb.sb_tris > 524288 ->
      sc.ws_slice <- None;
      destroy_v3_slice_buf sb
  | _ -> ());
  match sc.ws_chunk with
  | Some c
    when c.c_cap > 32768
         || Bigarray.Array1.dim c.c_ixs > 262144
         || Bigarray.Array1.dim c.c_parts > 131072
         || Bigarray.Array1.dim c.c_tris > 524288 ->
      sc.ws_chunk <- None;
      destroy_v3_chunk_buf c
  | Some c -> reset_v3_chunk_buf c
  | None -> ()

let grow_i32_buf (a : Engine_buffer.int32s) used need =
  let cap = ref (max 16 (Bigarray.Array1.dim a)) in
  while !cap < need do
    cap := 2 * !cap
  done;
  let b = Engine_buffer.create Engine_buffer.int32 !cap in
  if used > 0 then Engine_buffer.unsafe_blit_i32 a 0 b 0 used;
  ignore (Engine_buffer.try_destroy a);
  b

let append_slice_run (c : v3_chunk_buf) (s : v3_slice) k0 k1 =
  let m = k1 - k0 in
  if m > 0 then begin
    let nf0 = c.c_nf in
    let nf1 = nf0 + m in
    if nf1 > c.c_cap then begin
      let old_stride = c.c_cap + 1 in
      let ncap = ref (max 256 c.c_cap) in
      while !ncap < nf1 do
        ncap := 2 * !ncap
      done;
      let ncap = !ncap in
      let nstride = ncap + 1 in
      let nmeta = Engine_buffer.create Engine_buffer.int32 (7 * nstride) in
      let old = c.c_meta in
      if nf0 > 0 then begin
        Engine_buffer.unsafe_blit_i32 old 0 nmeta 0 nf0;
        Engine_buffer.unsafe_blit_i32 old old_stride nmeta nstride nf0;
        Engine_buffer.unsafe_blit_i32 old (2 * old_stride) nmeta (2 * nstride)
          nf0;
        Engine_buffer.unsafe_blit_i32 old (3 * old_stride) nmeta (3 * nstride)
          nf0
      end;
      Engine_buffer.unsafe_blit_i32 old (4 * old_stride) nmeta (4 * nstride)
        (nf0 + 1);
      Engine_buffer.unsafe_blit_i32 old (5 * old_stride) nmeta (5 * nstride)
        (nf0 + 1);
      Engine_buffer.unsafe_blit_i32 old (6 * old_stride) nmeta (6 * nstride)
        (nf0 + 1);
      let old_id = c.c_id in
      let nid = Engine_buffer.create Engine_buffer.int64 ncap in
      if nf0 > 0 then Engine_buffer.unsafe_blit_i64 old_id 0 nid 0 nf0;
      c.c_cap <- ncap;
      c.c_meta <- nmeta;
      c.c_id <- nid;
      ignore (Engine_buffer.try_destroy old);
      ignore (Engine_buffer.try_destroy old_id)
    end;
    let cs = c.c_cap + 1 and ss = s.s_stride in
    let cm = c.c_meta and sm = s.s_meta in
    Engine_buffer.unsafe_blit_i32 sm k0 cm nf0 m;
    Engine_buffer.unsafe_blit_i32 sm (ss + k0) cm (cs + nf0) m;
    Engine_buffer.unsafe_blit_i32 sm ((2 * ss) + k0) cm ((2 * cs) + nf0) m;
    Engine_buffer.unsafe_blit_i32 sm ((3 * ss) + k0) cm ((3 * cs) + nf0) m;
    Engine_buffer.unsafe_blit_i64 s.s_id k0 c.c_id nf0 m;
    let sv_base = 4 * ss and cv_base = 4 * cs in
    let vs = i32_get sm (sv_base + k0) in
    let vc = i32_get sm (sv_base + k1) - vs in
    if vc > 0 then begin
      let need = c.c_v_len + vc in
      if need > Bigarray.Array1.dim c.c_ixs then begin
        c.c_ixs <- grow_i32_buf c.c_ixs c.c_v_len need;
        c.c_iys <- grow_i32_buf c.c_iys c.c_v_len need
      end;
      Engine_buffer.unsafe_blit_i32 s.s_ixs vs c.c_ixs c.c_v_len vc;
      Engine_buffer.unsafe_blit_i32 s.s_iys vs c.c_iys c.c_v_len vc
    end;
    let dv = c.c_v_len - vs in
    for i = 0 to m - 1 do
      i32_set cm (cv_base + nf0 + 1 + i) (i32_get sm (sv_base + k0 + 1 + i) + dv)
    done;
    c.c_v_len <- c.c_v_len + vc;
    let sp_base = 5 * ss and cp_base = 5 * cs in
    let ps = i32_get sm (sp_base + k0) in
    let pc = i32_get sm (sp_base + k1) - ps in
    if pc > 0 then begin
      let need = c.c_p_len + pc in
      if need > Bigarray.Array1.dim c.c_parts then
        c.c_parts <- grow_i32_buf c.c_parts c.c_p_len need;
      Engine_buffer.unsafe_blit_i32 s.s_parts ps c.c_parts c.c_p_len pc
    end;
    let dp = c.c_p_len - ps in
    for i = 0 to m - 1 do
      i32_set cm (cp_base + nf0 + 1 + i) (i32_get sm (sp_base + k0 + 1 + i) + dp)
    done;
    c.c_p_len <- c.c_p_len + pc;
    let st_base = 6 * ss and ct_base = 6 * cs in
    let ts = i32_get sm (st_base + k0) in
    let tc = i32_get sm (st_base + k1) - ts in
    if tc > 0 then begin
      let need = c.c_t_len + tc in
      if need > Bigarray.Array1.dim c.c_tris then
        c.c_tris <- grow_i32_buf c.c_tris c.c_t_len need;
      Engine_buffer.unsafe_blit_i32 s.s_tris ts c.c_tris c.c_t_len tc
    end;
    let dt = c.c_t_len - ts in
    for i = 0 to m - 1 do
      i32_set cm (ct_base + nf0 + 1 + i) (i32_get sm (st_base + k0 + 1 + i) + dt)
    done;
    c.c_t_len <- c.c_t_len + tc;
    c.c_nf <- nf1
  end

external rust_tri_fast_walk_i32 :
  Engine_buffer.int32s ->
  (int[@untagged]) ->
  (int[@untagged]) ->
  int array ->
  (int[@untagged])
  = "caml_osmg_tri_fast_walk_i32_byte" "caml_osmg_tri_fast_walk_i32"
[@@noalloc]

external rust_tri_encode_general_i32 :
  Engine_buffer.int32s ->
  (int[@untagged]) ->
  (int[@untagged]) ->
  int array ->
  int array ->
  int array ->
  (int[@untagged])
  = "caml_osmg_tri_encode_general_i32_byte" "caml_osmg_tri_encode_general_i32"
[@@noalloc]

external rust_tri_encode_general_arr :
  int array ->
  (int[@untagged]) ->
  (int[@untagged]) ->
  int array ->
  int array ->
  int array ->
  (int[@untagged])
  = "caml_osmg_tri_encode_general_arr_byte" "caml_osmg_tri_encode_general_arr"
[@@noalloc]

external rust_slice_boxes_i32 :
  Engine_buffer.int32s ->
  Engine_buffer.int32s ->
  Engine_buffer.int32s ->
  (int[@untagged]) ->
  (int[@untagged]) ->
  float array ->
  float array ->
  float array ->
  float array ->
  (int[@untagged])
  = "caml_osmg_slice_boxes_i32_byte" "caml_osmg_slice_boxes_i32"
[@@noalloc]

external rust_check_fill_i32_p32 :
  Engine_buffer.int32s ->
  Engine_buffer.int32s ->
  (int[@untagged]) ->
  Engine_buffer.int32s ->
  (int[@untagged]) ->
  Engine_buffer.int32s ->
  (int[@untagged]) ->
  (int[@untagged]) ->
  (int[@untagged]) ->
  Engine_buffer.int32s ->
  (int[@untagged]) ->
  (int[@untagged]) ->
  int array ->
  unit = "caml_osmg_check_fill_i32_byte" "caml_osmg_check_fill_i32"
[@@noalloc]

external rust_check_fill_i32_p64 :
  Engine_buffer.int32s ->
  Engine_buffer.int32s ->
  (int[@untagged]) ->
  Engine_buffer.int32s ->
  (int[@untagged]) ->
  Engine_buffer.int64s ->
  (int[@untagged]) ->
  (int[@untagged]) ->
  (int[@untagged]) ->
  Engine_buffer.int32s ->
  (int[@untagged]) ->
  (int[@untagged]) ->
  int array ->
  unit = "caml_osmg_check_fill_i32_byte" "caml_osmg_check_fill_i32"
[@@noalloc]

external rust_v3_pack_group_points_i32 :
  int array ->
  (int[@untagged]) ->
  (int[@untagged]) ->
  (int[@untagged]) ->
  (int[@untagged]) ->
  (int[@untagged]) ->
  (int[@untagged]) ->
  (int[@untagged]) ->
  Engine_buffer.int32s ->
  (int[@untagged]) ->
  Engine_buffer.int32s ->
  Engine_buffer.int32s ->
  Engine_buffer.int32s ->
  int array ->
  int array ->
  int array ->
  (int[@untagged]) ->
  (int[@untagged]) ->
  (int[@untagged]) ->
  int array ->
  unit
  = "caml_osmg_v3_pack_group_points_i32_byte"
    "caml_osmg_v3_pack_group_points_i32"
[@@noalloc]

let empty_i64_ba : Engine_buffer.int64s =
  Bigarray.Array1.create Bigarray.int64 Bigarray.c_layout 0

type encode_v3_scratch = {
  mutable order : int array;
  mutable anchors : int array;
  mutable feat_info : int array;
  mutable feat_id : Engine_buffer.int64s;
  mutable part_lens : int array;
  mutable deltas : int array;
  mutable mp_feat : int array;
  mutable mp_extra : int array;
  mutable at_buf : int array;
  mutable remap_buf : int array;
  pack_state : int array;
}

let encode_v3_scratch_key =
  Domain.DLS.new_key (fun () ->
      {
        order = [||];
        anchors = [||];
        feat_info = [||];
        feat_id = empty_i64_ba;
        part_lens = [||];
        deltas = [||];
        mp_feat = [||];
        mp_extra = [||];
        at_buf = [||];
        remap_buf = [||];
        pack_state = Array.make 3 0;
      })

let[@inline] ensure_int_scratch cur need =
  if Array.length cur >= need then cur
  else Array.make (max need (max 64 (2 * Array.length cur))) 0

let[@inline] ensure_i64_ba_scratch (cur : Engine_buffer.int64s) need =
  let dim = Bigarray.Array1.dim cur in
  if dim >= need then cur
  else begin
    let next =
      Engine_buffer.create Engine_buffer.int64 (max need (max 64 (2 * dim)))
    in
    if dim > 0 then ignore (Engine_buffer.try_destroy cur);
    next
  end

let ic_way_f = Map_chunk_v3.info_code Map_chunk.Way ~piece:false
let ic_way_t = Map_chunk_v3.info_code Map_chunk.Way ~piece:true

let is_route_line_cls =
  let pitch_marking_cls = Style.index "pitch_marking" in
  Array.init Style.count (fun cls ->
      Style.classes.(cls).geometry == Style.Line && cls <> pitch_marking_cls)

let encode_v3_flat_to_bytes ~route_flags ~tier ~quantum
    ~bounds:(bx0, by0, bx1, by1) ~coded_stats (c : v3_chunk_buf) :
    Map_chunk_v3.head * int * bytes =
  let x0 = int_of_float bx0
  and y0 = int_of_float by0
  and x1 = int_of_float bx1
  and y1 = int_of_float by1 in
  let oxq = Float.to_int (Float.round (float (x0 + x1) /. 2.))
  and oyq = Float.to_int (Float.round (float (y0 + y1) /. 2.)) in
  let box =
    {
      Map_chunk.min_x = float x0 *. quantum;
      min_y = float y0 *. quantum;
      max_x = float x1 *. quantum;
      max_y = float y1 *. quantum;
    }
  in
  let nf = c.c_nf in
  let cs = c.c_cap + 1 in
  let cm = c.c_meta and c_id = c.c_id in
  let o_cls = 0 and o_bucket = cs and o_flags = 2 * cs and o_pts = 3 * cs in
  let o_voff = 4 * cs and o_poff = 5 * cs and o_toff = 6 * cs in
  let c_ixs = c.c_ixs
  and c_iys = c.c_iys
  and c_parts = c.c_parts
  and c_tris = c.c_tris in
  (* Within each (class, bucket), order features by membership: neither,
     bike, both, hike. Either route then occupies just one contiguous draw
     range per group. Ignore non-way ids (node crossings, relation pitch
     markings, areas), which can collide numerically with way ids. *)
  let masks =
    match route_flags with
    | None -> Bytes.empty
    | Some flags ->
        let masks = Bytes.make nf '\000' and any = ref false in
        for i = 0 to nf - 1 do
          let cls = i32_get cm (o_cls + i) in
          let info = i32_get cm (o_flags + i) lsr 1 in
          if
            Array.unsafe_get is_route_line_cls cls
            && (info = ic_way_f || info = ic_way_t)
          then begin
            let mask = flags (Int64.to_int c_id.{i}) in
            if mask <> 0 then begin
              Bytes.set_uint8 masks i mask;
              any := true
            end
          end
        done;
        if !any then masks else Bytes.empty
  in
  let sort_bucket i =
    let b = i32_get cm (o_bucket + i) in
    if Bytes.length masks = 0 then b
    else
      let mask = Bytes.get_uint8 masks i in
      (b lsl 2) lor (mask lxor (mask lsr 1))
  in
  let sorted = ref true and can_pack = ref (nf < 1 lsl 24) in
  let total_points = ref 0 in
  for i = 0 to nf - 1 do
    let ci = i32_get cm (o_cls + i) and bi = sort_bucket i in
    total_points := !total_points + i32_get cm (o_pts + i);
    if ci < 0 || ci >= 1024 || bi < 0 || bi >= 65536 then can_pack := false;
    if !sorted && i > 0 then begin
      let cp = i32_get cm (o_cls + i - 1) in
      if ci < cp || (ci = cp && bi < sort_bucket (i - 1)) then sorted := false
    end
  done;
  let scratch = Domain.DLS.get encode_v3_scratch_key in
  let order =
    if !sorted then begin
      let a = ensure_int_scratch scratch.order nf in
      scratch.order <- a;
      for i = 0 to nf - 1 do
        Array.unsafe_set a i i
      done;
      a
    end
    else if !can_pack then begin
      let a = ensure_int_scratch scratch.order nf in
      scratch.order <- a;
      for i = 0 to nf - 1 do
        Array.unsafe_set a i
          ((i32_get cm (o_cls + i) lsl 40) lor (sort_bucket i lsl 24) lor i)
      done;
      Int_sort.sort_range a 0 nf;
      for i = 0 to nf - 1 do
        Array.unsafe_set a i (Array.unsafe_get a i land 0xffffff)
      done;
      a
    end
    else begin
      let a = Array.init nf Fun.id in
      Array.stable_sort
        (fun i j ->
          let cmp =
            Int.compare (i32_get cm (o_cls + i)) (i32_get cm (o_cls + j))
          in
          if cmp <> 0 then cmp else Int.compare (sort_bucket i) (sort_bucket j))
        a;
      a
    end
  in
  (* Group runs and exact section sizes in one pass. *)
  let n_parts_tot = ref 0 and n_stored_tot = ref 0 and n_multi = ref 0 in
  let group_runs = ref [] in
  let gi = ref 0 in
  while !gi < nf do
    let g0 = !gi in
    let f0 = Array.unsafe_get order g0 in
    let cls = i32_get cm (o_cls + f0) and bucket = i32_get cm (o_bucket + f0) in
    let all_closed = ref true
    and any_closed = ref false
    and has_tris = ref false in
    let g1 = ref g0 in
    while
      !g1 < nf
      &&
      let fi = Array.unsafe_get order !g1 in
      i32_get cm (o_cls + fi) = cls && i32_get cm (o_bucket + fi) = bucket
    do
      let fi = Array.unsafe_get order !g1 in
      let closed = i32_get cm (o_flags + fi) land 1 <> 0 in
      if closed then any_closed := true else all_closed := false;
      if i32_get cm (o_toff + fi + 1) > i32_get cm (o_toff + fi) then
        has_tris := true;
      incr g1
    done;
    let g1 = !g1 in
    let stroke = Style.has_stroke cls in
    let layout =
      if !all_closed then if stroke then Map_chunk_v3.Closed else Raw
      else if !any_closed && not stroke then
        invalid_arg
          (Printf.sprintf
             "render-chunks: class %s has unstroked rings and lines"
             (Style.name cls))
      else Open
    in
    (match layout with
    | Raw ->
        for idx = g0 to g1 - 1 do
          let fi = Array.unsafe_get order idx in
          let p0 = i32_get cm (o_poff + fi) in
          let np = i32_get cm (o_poff + fi + 1) - p0 - 1 in
          let nparts = if raw_ring_parts then np else 1 in
          n_parts_tot := !n_parts_tot + nparts;
          if nparts > 1 then incr n_multi;
          n_stored_tot :=
            !n_stored_tot + (i32_get c_parts (p0 + np) - i32_get c_parts p0)
        done
    | Closed | Open ->
        let is_open =
          match layout with Map_chunk_v3.Open -> true | _ -> false
        in
        for idx = g0 to g1 - 1 do
          let fi = Array.unsafe_get order idx in
          let p0 = i32_get cm (o_poff + fi) in
          let np = i32_get cm (o_poff + fi + 1) - p0 - 1 in
          let closed = i32_get cm (o_flags + fi) land 1 <> 0 in
          n_parts_tot := !n_parts_tot + np;
          if np > 1 then incr n_multi;
          let closing = if closed && is_open then 1 else 0 in
          for r = 0 to np - 1 do
            n_stored_tot :=
              !n_stored_tot
              + (i32_get c_parts (p0 + r + 1)
                - i32_get c_parts (p0 + r)
                + closing)
          done
        done);
    group_runs := (cls, bucket, layout, !has_tris, g0, g1) :: !group_runs;
    gi := g1
  done;
  let group_runs = List.rev !group_runs in
  let anchors_len = 2 * nf in
  let part_lens_len = !n_parts_tot in
  let deltas_len = 2 * (!n_stored_tot - nf) in
  let multi_parts_len = !n_multi in
  let anchors = ensure_int_scratch scratch.anchors anchors_len in
  scratch.anchors <- anchors;
  let feat_info = ensure_int_scratch scratch.feat_info nf in
  scratch.feat_info <- feat_info;
  let feat_id = ensure_i64_ba_scratch scratch.feat_id nf in
  scratch.feat_id <- feat_id;
  let part_lens = ensure_int_scratch scratch.part_lens part_lens_len in
  scratch.part_lens <- part_lens;
  let deltas = ensure_int_scratch scratch.deltas deltas_len in
  scratch.deltas <- deltas;
  let mp_feat = ensure_int_scratch scratch.mp_feat multi_parts_len in
  scratch.mp_feat <- mp_feat;
  let mp_extra = ensure_int_scratch scratch.mp_extra multi_parts_len in
  scratch.mp_extra <- mp_extra;
  let writer =
    Tri_codec.writer ~fast_walk_i32:rust_tri_fast_walk_i32
      ~encode_general_i32:rust_tri_encode_general_i32
      ~encode_general_arr:rust_tri_encode_general_arr ()
  in
  let n_points = ref 0 and n_indices = ref 0 and fidx = ref 0 in
  let pl_idx = ref 0 and dl_idx = ref 0 and mp_idx = ref 0 in
  let pack_state = scratch.pack_state in
  let groups =
    List.map
      (fun (cls, bucket, layout, has_tris, g0, g1) ->
        let p0_grp = !n_points and i0_grp = !n_indices and f0_grp = !fidx in
        let is_raw =
          match layout with Map_chunk_v3.Raw -> true | _ -> false
        in
        let is_open =
          match layout with Map_chunk_v3.Open -> true | _ -> false
        in
        let all_no_need_at =
          if not has_tris then true
          else
            let ok = ref true and idx = ref g0 in
            while !ok && !idx < g1 do
              let fi = Array.unsafe_get order !idx in
              let nt =
                i32_get cm (o_toff + fi + 1) - i32_get cm (o_toff + fi)
              in
              if nt > 0 then begin
                let p0 = i32_get cm (o_poff + fi) in
                let np = i32_get cm (o_poff + fi + 1) - p0 - 1 in
                if not ((is_raw || np = 1) && np > 0 && i32_get c_parts p0 = 0)
                then ok := false
              end;
              incr idx
            done;
            !ok
        in
        if all_no_need_at then begin
          let layout_code = if is_raw then 0 else if is_open then 2 else 1 in
          rust_v3_pack_group_points_i32 order g0 g1 f0_grp oxq oyq layout_code
            (if raw_ring_parts then 1 else 0)
            cm cs c_ixs c_iys c_parts anchors deltas part_lens !n_points !dl_idx
            !pl_idx pack_state;
          n_points := Array.unsafe_get pack_state 0;
          dl_idx := Array.unsafe_get pack_state 1;
          pl_idx := Array.unsafe_get pack_state 2;
          let count = g1 - g0 in
          fidx := f0_grp + count;
          for idx = g0 to g1 - 1 do
            let fi = Array.unsafe_get order idx in
            let k = f0_grp + (idx - g0) in
            let flags = i32_get cm (o_flags + fi) in
            Array.unsafe_set feat_info k (flags lsr 1);
            Bigarray.Array1.unsafe_set feat_id k
              (Bigarray.Array1.unsafe_get c_id fi);
            let p0 = i32_get cm (o_poff + fi) in
            let np = i32_get cm (o_poff + fi + 1) - p0 - 1 in
            let nparts = if is_raw && not raw_ring_parts then 1 else np in
            if nparts > 1 then begin
              let mi = !mp_idx in
              Array.unsafe_set mp_feat mi k;
              Array.unsafe_set mp_extra mi (nparts - 1);
              mp_idx := mi + 1
            end;
            if has_tris then begin
              let t0 = i32_get cm (o_toff + fi) in
              let nt = i32_get cm (o_toff + fi + 1) - t0 in
              n_indices := !n_indices + nt;
              let res =
                if nt = 0 then Tri_codec.add_feature_i32_sub writer c_tris 0 0
                else Tri_codec.add_feature_i32_sub writer c_tris t0 nt
              in
              match res with
              | None ->
                  if nt > 0 then coded_stats.coded <- coded_stats.coded + 1
              | Some f ->
                  coded_stats.explicit.(failure_index f) <-
                    coded_stats.explicit.(failure_index f) + 1
            end
          done
        end
        else begin
          let ax = ref 0 and ay = ref 0 in
          for idx = g0 to g1 - 1 do
            let fi = Array.unsafe_get order idx in
            let k = !fidx in
            fidx := k + 1;
            let flags = i32_get cm (o_flags + fi) in
            let closed = flags land 1 <> 0 in
            Array.unsafe_set feat_info k (flags lsr 1);
            Bigarray.Array1.unsafe_set feat_id k
              (Bigarray.Array1.unsafe_get c_id fi);
            let first_point = !n_points in
            let v0 = i32_get cm (o_voff + fi) in
            let nv = i32_get cm (o_voff + fi + 1) - v0 in
            let p0 = i32_get cm (o_poff + fi) in
            let np = i32_get cm (o_poff + fi + 1) - p0 - 1 in
            let t0 = i32_get cm (o_toff + fi) in
            let nt = i32_get cm (o_toff + fi + 1) - t0 in
            let need_at =
              nt > 0
              && not ((is_raw || np = 1) && np > 0 && i32_get c_parts p0 = 0)
            in
            let at =
              if need_at then begin
                if Array.length scratch.at_buf < nv then
                  scratch.at_buf <-
                    Array.make (max nv (2 * Array.length scratch.at_buf)) 0;
                scratch.at_buf
              end
              else [||]
            in
            let px = ref 0
            and py = ref 0
            and first = ref true
            and nparts = ref 0 in
            let cur_p = ref first_point
            and cur_dl = ref !dl_idx
            and cur_pl = ref !pl_idx in
            (match layout with
            | Raw ->
                let do_part a e =
                  let len_p = e - a in
                  Array.unsafe_set part_lens !cur_pl len_p;
                  cur_pl := !cur_pl + 1;
                  nparts := !nparts + 1;
                  if len_p > 0 then begin
                    let v_start =
                      if !first then begin
                        if need_at then Array.unsafe_set at a !cur_p;
                        let x = i32_get c_ixs (v0 + a) - oxq
                        and y = i32_get c_iys (v0 + a) - oyq in
                        Array.unsafe_set anchors (2 * k) (x - !ax);
                        Array.unsafe_set anchors ((2 * k) + 1) (y - !ay);
                        ax := x;
                        ay := y;
                        px := x;
                        py := y;
                        first := false;
                        if need_at then cur_p := !cur_p + 1;
                        a + 1
                      end
                      else a
                    in
                    let mutable_px = ref !px and mutable_py = ref !py in
                    let di = ref !cur_dl in
                    if not need_at then begin
                      for v = v_start to e - 1 do
                        let x = i32_get c_ixs (v0 + v) - oxq
                        and y = i32_get c_iys (v0 + v) - oyq in
                        let d = !di in
                        Array.unsafe_set deltas d (x - !mutable_px);
                        Array.unsafe_set deltas (d + 1) (y - !mutable_py);
                        di := d + 2;
                        mutable_px := x;
                        mutable_py := y
                      done;
                      cur_p := !cur_p + len_p
                    end
                    else begin
                      let cp = ref !cur_p in
                      for v = v_start to e - 1 do
                        Array.unsafe_set at v !cp;
                        cp := !cp + 1;
                        let x = i32_get c_ixs (v0 + v) - oxq
                        and y = i32_get c_iys (v0 + v) - oyq in
                        let d = !di in
                        Array.unsafe_set deltas d (x - !mutable_px);
                        Array.unsafe_set deltas (d + 1) (y - !mutable_py);
                        di := d + 2;
                        mutable_px := x;
                        mutable_py := y
                      done;
                      cur_p := !cp
                    end;
                    cur_dl := !di;
                    px := !mutable_px;
                    py := !mutable_py
                  end
                in
                if raw_ring_parts then
                  for r = 0 to np - 1 do
                    do_part
                      (i32_get c_parts (p0 + r))
                      (i32_get c_parts (p0 + r + 1))
                  done
                else do_part (i32_get c_parts p0) (i32_get c_parts (p0 + np))
            | Closed | Open ->
                let closing = closed && is_open in
                let extra_pts = if closed then 2 else 1 in
                for r = 0 to np - 1 do
                  let a = i32_get c_parts (p0 + r)
                  and e = i32_get c_parts (p0 + r + 1) in
                  let len_p = e - a in
                  Array.unsafe_set part_lens !cur_pl
                    (len_p + if closing then 1 else 0);
                  cur_pl := !cur_pl + 1;
                  nparts := !nparts + 1;
                  if len_p > 0 then begin
                    let v_start =
                      if !first then begin
                        if need_at then Array.unsafe_set at a !cur_p;
                        let x = i32_get c_ixs (v0 + a) - oxq
                        and y = i32_get c_iys (v0 + a) - oyq in
                        Array.unsafe_set anchors (2 * k) (x - !ax);
                        Array.unsafe_set anchors ((2 * k) + 1) (y - !ay);
                        ax := x;
                        ay := y;
                        px := x;
                        py := y;
                        first := false;
                        if need_at then cur_p := !cur_p + 1;
                        a + 1
                      end
                      else a
                    in
                    let mutable_px = ref !px and mutable_py = ref !py in
                    let di = ref !cur_dl in
                    if not need_at then begin
                      for v = v_start to e - 1 do
                        let x = i32_get c_ixs (v0 + v) - oxq
                        and y = i32_get c_iys (v0 + v) - oyq in
                        let d = !di in
                        Array.unsafe_set deltas d (x - !mutable_px);
                        Array.unsafe_set deltas (d + 1) (y - !mutable_py);
                        di := d + 2;
                        mutable_px := x;
                        mutable_py := y
                      done;
                      cur_p := !cur_p + len_p
                    end
                    else begin
                      let cp = ref !cur_p in
                      for v = v_start to e - 1 do
                        Array.unsafe_set at v !cp;
                        cp := !cp + 1;
                        let x = i32_get c_ixs (v0 + v) - oxq
                        and y = i32_get c_iys (v0 + v) - oyq in
                        let d = !di in
                        Array.unsafe_set deltas d (x - !mutable_px);
                        Array.unsafe_set deltas (d + 1) (y - !mutable_py);
                        di := d + 2;
                        mutable_px := x;
                        mutable_py := y
                      done;
                      cur_p := !cp
                    end;
                    cur_dl := !di;
                    px := !mutable_px;
                    py := !mutable_py
                  end;
                  if closing then begin
                    let x = i32_get c_ixs (v0 + a) - oxq
                    and y = i32_get c_iys (v0 + a) - oyq in
                    let di = !cur_dl in
                    Array.unsafe_set deltas di (x - !px);
                    Array.unsafe_set deltas (di + 1) (y - !py);
                    cur_dl := di + 2;
                    px := x;
                    py := y
                  end;
                  cur_p := !cur_p + extra_pts
                done);
            n_points := !cur_p;
            dl_idx := !cur_dl;
            pl_idx := !cur_pl;
            if !nparts > 1 then begin
              let mi = !mp_idx in
              Array.unsafe_set mp_feat mi k;
              Array.unsafe_set mp_extra mi (!nparts - 1);
              mp_idx := mi + 1
            end;
            n_indices := !n_indices + nt;
            if has_tris then begin
              let res =
                if nt = 0 then Tri_codec.add_feature_i32_sub writer c_tris 0 0
                else if not need_at then
                  Tri_codec.add_feature_i32_sub writer c_tris t0 nt
                else begin
                  if Array.length scratch.remap_buf < nt then
                    scratch.remap_buf <-
                      Array.make (max nt (2 * Array.length scratch.remap_buf)) 0;
                  let rb = scratch.remap_buf in
                  for i = 0 to nt - 1 do
                    Array.unsafe_set rb i
                      (Array.unsafe_get at (i32_get c_tris (t0 + i))
                      - first_point)
                  done;
                  Tri_codec.add_feature_sub writer rb 0 nt
                end
              in
              match res with
              | None ->
                  if nt > 0 then coded_stats.coded <- coded_stats.coded + 1
              | Some f ->
                  coded_stats.explicit.(failure_index f) <-
                    coded_stats.explicit.(failure_index f) + 1
            end
          done
        end;
        {
          Map_chunk_v3.cls;
          bucket;
          layout;
          point_first = p0_grp;
          point_count = !n_points - p0_grp;
          index_first = i0_grp;
          index_count = !n_indices - i0_grp;
          feature_first = f0_grp;
          feature_count = !fidx - f0_grp;
        })
      group_runs
  in
  assert (!n_points = !total_points);
  let head : Map_chunk_v3.head =
    {
      tier;
      origin_x = float oxq *. quantum;
      origin_y = float oyq *. quantum;
      box;
      quantum;
      groups = Array.of_list groups;
    }
  in
  let coded : Map_chunk_v3.coded =
    { topology = Tri_codec.topology writer; bits = Tri_codec.bits writer }
  in
  let coded_bytes = String.length coded.topology + String.length coded.bits in
  let routes =
    if Bytes.length masks = 0 then ""
    else
      String.init
        ((nf + 3) / 4)
        (fun k ->
          let v = ref 0 in
          for i = 4 * k to min ((4 * k) + 3) (nf - 1) do
            v := !v lor (Bytes.get_uint8 masks order.(i) lsl (2 * (i mod 4)))
          done;
          Char.chr !v)
  in
  let bytes =
    Map_chunk_v3.to_bytes_flat ~routes
      ~encode_rice_zigzag:Engine_kernels.Active.rice32_encode_zigzag_len ~head
      ~part_lens ~part_lens_len ~mp_feat ~mp_extra ~multi_parts_len ~anchors
      ~anchors_len ~deltas ~deltas_len ~coded ~feat_info ~feat_id ~nf
  in
  if Array.length scratch.order > 65536 then scratch.order <- [||];
  if Array.length scratch.anchors > 131072 then scratch.anchors <- [||];
  if Array.length scratch.feat_info > 65536 then scratch.feat_info <- [||];
  if Bigarray.Array1.dim scratch.feat_id > 65536 then begin
    ignore (Engine_buffer.try_destroy scratch.feat_id);
    scratch.feat_id <- empty_i64_ba
  end;
  if Array.length scratch.part_lens > 65536 then scratch.part_lens <- [||];
  if Array.length scratch.deltas > 131072 then scratch.deltas <- [||];
  if Array.length scratch.mp_feat > 32768 then begin
    scratch.mp_feat <- [||];
    scratch.mp_extra <- [||]
  end;
  if Array.length scratch.at_buf > 65536 then scratch.at_buf <- [||];
  if Array.length scratch.remap_buf > 65536 then scratch.remap_buf <- [||];
  (head, coded_bytes, bytes)

let encode ~tier ~bounds:(bx0, by0, bx1, by1) ~coded_stats features :
    Map_chunk.t =
  (* Origin: the centre of the features' bounds, rounded to the metre. *)
  let ox = Float.round ((bx0 +. bx1) /. 2.)
  and oy = Float.round ((by0 +. by1) /. 2.) in
  let features =
    List.stable_sort
      (fun a b ->
        let c = Int.compare a.cls b.cls in
        if c <> 0 then c else Int.compare a.bucket b.bucket)
      features
  in
  let total_points, nf =
    List.fold_left (fun (np, nf) f -> (np + f.points, nf + 1)) (0, 0) features
  in
  let points : Map_chunk.float32s =
    Bigarray.Array1.create Bigarray.float32 Bigarray.c_layout (2 * total_points)
  in
  let feat_point : Map_chunk.int32s =
    Bigarray.Array1.create Bigarray.int32 Bigarray.c_layout nf
  in
  let feat_info : Map_chunk.int32s =
    Bigarray.Array1.create Bigarray.int32 Bigarray.c_layout nf
  in
  let feat_id : Map_chunk.float64s =
    Bigarray.Array1.create Bigarray.float64 Bigarray.c_layout nf
  in
  let b_min_x = ref infinity and b_min_y = ref infinity in
  let b_max_x = ref neg_infinity and b_max_y = ref neg_infinity in
  let p_idx = ref 0 and f_idx = ref 0 in
  let at_buf = ref [||] in
  let groups = ref [] in
  let cur_cls = ref (-1) and cur_bucket = ref (-1) in
  let cur_p0 = ref 0 and cur_i0 = ref 0 and cur_f0 = ref 0 in
  (* Coded triangles: the features of a group with triangles, in order (points relative to
     the feature's first one). *)
  let writer = Tri_codec.writer () and pending = ref [] and n_indices = ref 0 in
  let close_group () =
    if !cur_cls >= 0 then begin
      if !n_indices > !cur_i0 then
        List.iter
          (fun tris ->
            match Tri_codec.add_feature writer tris with
            | None ->
                if Array.length tris > 0 then
                  coded_stats.coded <- coded_stats.coded + 1
            | Some f ->
                coded_stats.explicit.(failure_index f) <-
                  coded_stats.explicit.(failure_index f) + 1)
          (List.rev !pending);
      pending := [];
      groups :=
        {
          Map_chunk.cls = !cur_cls;
          bucket = !cur_bucket;
          point_first = !cur_p0;
          point_count = !p_idx - !cur_p0;
          index_first = !cur_i0;
          index_count = !n_indices - !cur_i0;
          feature_first = !cur_f0;
          feature_count = !f_idx - !cur_f0;
        }
        :: !groups
    end
  in
  let rec loop = function
    | [] -> ()
    | f :: rest ->
        if !cur_cls <> f.cls || !cur_bucket <> f.bucket then begin
          close_group ();
          cur_cls := f.cls;
          cur_bucket := f.bucket;
          cur_p0 := !p_idx;
          cur_i0 := !n_indices;
          cur_f0 := !f_idx
        end;
        let first_point = !p_idx in
        let fi = !f_idx in
        f_idx := fi + 1;
        Bigarray.Array1.unsafe_set feat_point fi (Int32.of_int first_point);
        Bigarray.Array1.unsafe_set feat_info fi
          (Map_chunk.info ~cls:f.cls ~bucket:f.bucket ~osm_type:f.osm_type
             ~piece:f.piece);
        Bigarray.Array1.unsafe_set feat_id fi (float f.osm_id);
        let stroke = Style.has_stroke f.cls in
        let xs = f.xs
        and ys = f.ys
        and parts = f.parts
        and tris = f.triangles in
        let nt = Array.length tris in
        let np = Array.length parts - 1 in
        let need_at =
          nt > 0
          && not
               (f.closed && (not stroke) && np > 0
               && Array.unsafe_get parts 0 = 0)
        in
        let at =
          if need_at then begin
            let nv = Array.length xs in
            if Array.length !at_buf < nv then at_buf := Array.make nv 0;
            !at_buf
          end
          else [||]
        in
        let p = ref first_point in
        for k = 0 to np - 1 do
          let a = Array.unsafe_get parts k
          and e = Array.unsafe_get parts (k + 1) in
          if need_at then
            for v = a to e - 1 do
              let cur = !p in
              Array.unsafe_set at v cur;
              let j = cur lsl 1 in
              Bigarray.Array1.unsafe_set points j (Array.unsafe_get xs v -. ox);
              Bigarray.Array1.unsafe_set points (j + 1)
                (Array.unsafe_get ys v -. oy);
              let gx = Bigarray.Array1.unsafe_get points j +. ox
              and gy = Bigarray.Array1.unsafe_get points (j + 1) +. oy in
              if gx <. !b_min_x then b_min_x := gx;
              if gx >. !b_max_x then b_max_x := gx;
              if gy <. !b_min_y then b_min_y := gy;
              if gy >. !b_max_y then b_max_y := gy;
              p := cur + 1
            done
          else
            for v = a to e - 1 do
              let cur = !p in
              let j = cur lsl 1 in
              Bigarray.Array1.unsafe_set points j (Array.unsafe_get xs v -. ox);
              Bigarray.Array1.unsafe_set points (j + 1)
                (Array.unsafe_get ys v -. oy);
              let gx = Bigarray.Array1.unsafe_get points j +. ox
              and gy = Bigarray.Array1.unsafe_get points (j + 1) +. oy in
              if gx <. !b_min_x then b_min_x := gx;
              if gx >. !b_max_x then b_max_x := gx;
              if gy <. !b_min_y then b_min_y := gy;
              if gy >. !b_max_y then b_max_y := gy;
              p := cur + 1
            done;
          if f.closed then
            begin if stroke then begin
              let cur = !p in
              let j = cur lsl 1 in
              Bigarray.Array1.unsafe_set points j (Array.unsafe_get xs a -. ox);
              Bigarray.Array1.unsafe_set points (j + 1)
                (Array.unsafe_get ys a -. oy);
              let gx = Bigarray.Array1.unsafe_get points j +. ox
              and gy = Bigarray.Array1.unsafe_get points (j + 1) +. oy in
              if gx <. !b_min_x then b_min_x := gx;
              if gx >. !b_max_x then b_max_x := gx;
              if gy <. !b_min_y then b_min_y := gy;
              if gy >. !b_max_y then b_max_y := gy;
              let j2 = j + 2 in
              Bigarray.Array1.unsafe_set points j2 Map_pack.break;
              Bigarray.Array1.unsafe_set points (j2 + 1) Map_pack.break;
              p := cur + 2
            end
            end
          else begin
            let cur = !p in
            let j = cur lsl 1 in
            Bigarray.Array1.unsafe_set points j Map_pack.break;
            Bigarray.Array1.unsafe_set points (j + 1) Map_pack.break;
            p := cur + 1
          end
        done;
        p_idx := !p;
        n_indices := !n_indices + nt;
        let remapped =
          if nt = 0 then [||]
          else if not need_at then tris
          else begin
            let out = Array.make nt 0 in
            for i = 0 to nt - 1 do
              Array.unsafe_set out i
                (Array.unsafe_get at (Array.unsafe_get tris i) - first_point)
            done;
            out
          end
        in
        pending := remapped :: !pending;
        loop rest
  in
  loop features;
  close_group ();
  assert (!p_idx = total_points);
  {
    tier;
    origin_x = ox;
    origin_y = oy;
    box =
      { min_x = !b_min_x; min_y = !b_min_y; max_x = !b_max_x; max_y = !b_max_y };
    points;
    groups = Array.of_list (List.rev !groups);
    coded =
      { topology = Tri_codec.topology writer; bits = Tri_codec.bits writer };
    feat_point;
    feat_info;
    feat_id;
  }

(* ---- Label chunks ---- *)

let empty_floats : float array = [||]

type pending_label = {
  label : Map_labels.label;
  px : float;
  py : float;
  (* Empty when the label is a single point (stored in [px]/[py]); otherwise the
     full polyline coordinates (length >= 2). *)
  lxs : float array;
  lys : float array;
}

let[@inline] pending_point_count l =
  let n = Array.length l.lxs in
  if n = 0 then 1 else n

(* The bytes a label adds to a label chunk. *)
let[@inline] label_bytes l =
  48 + String.length l.label.text + (8 * pending_point_count l)

let encode_labels ~tier labels : Map_labels.t =
  let x0 = ref infinity
  and y0 = ref infinity
  and x1 = ref neg_infinity
  and y1 = ref neg_infinity in
  let total_points = ref 0 and nl = ref 0 in
  let rec scan = function
    | [] -> ()
    | l :: rest ->
        let xs = l.lxs and ys = l.lys in
        let n = Array.length xs in
        incr nl;
        if n = 0 then begin
          incr total_points;
          let x = l.px and y = l.py in
          if x <. !x0 then x0 := x;
          if x >. !x1 then x1 := x;
          if y <. !y0 then y0 := y;
          if y >. !y1 then y1 := y
        end
        else begin
          total_points := !total_points + n;
          for i = 0 to n - 1 do
            let x = Array.unsafe_get xs i and y = Array.unsafe_get ys i in
            if x <. !x0 then x0 := x;
            if x >. !x1 then x1 := x;
            if y <. !y0 then y0 := y;
            if y >. !y1 then y1 := y
          done
        end;
        scan rest
  in
  scan labels;
  let ox = Float.round ((!x0 +. !x1) /. 2.)
  and oy = Float.round ((!y0 +. !y1) /. 2.) in
  let points : Map_chunk.float32s =
    Bigarray.Array1.create Bigarray.float32 Bigarray.c_layout (2 * !total_points)
  in
  let b_min_x = ref infinity and b_min_y = ref infinity in
  let b_max_x = ref neg_infinity and b_max_y = ref neg_infinity in
  let p_idx = ref 0 in
  let rec fill acc = function
    | [] -> List.rev acc
    | l :: rest ->
        let xs = l.lxs and ys = l.lys in
        let n_arr = Array.length xs in
        let first = !p_idx in
        let pc =
          if n_arr = 0 then begin
            let j = first lsl 1 in
            Bigarray.Array1.unsafe_set points j (l.px -. ox);
            Bigarray.Array1.unsafe_set points (j + 1) (l.py -. oy);
            let gx = Bigarray.Array1.unsafe_get points j +. ox
            and gy = Bigarray.Array1.unsafe_get points (j + 1) +. oy in
            if gx <. !b_min_x then b_min_x := gx;
            if gx >. !b_max_x then b_max_x := gx;
            if gy <. !b_min_y then b_min_y := gy;
            if gy >. !b_max_y then b_max_y := gy;
            p_idx := first + 1;
            1
          end
          else begin
            let p = ref first in
            for i = 0 to n_arr - 1 do
              let cur = !p in
              let j = cur lsl 1 in
              Bigarray.Array1.unsafe_set points j (Array.unsafe_get xs i -. ox);
              Bigarray.Array1.unsafe_set points (j + 1)
                (Array.unsafe_get ys i -. oy);
              let gx = Bigarray.Array1.unsafe_get points j +. ox
              and gy = Bigarray.Array1.unsafe_get points (j + 1) +. oy in
              if gx <. !b_min_x then b_min_x := gx;
              if gx >. !b_max_x then b_max_x := gx;
              if gy <. !b_min_y then b_min_y := gy;
              if gy >. !b_max_y then b_max_y := gy;
              p := cur + 1
            done;
            p_idx := !p;
            n_arr
          end
        in
        fill
          ({ l.label with point_first = first; point_count = pc } :: acc)
          rest
  in
  let labels = Array.of_list (fill [] labels) in
  {
    Map_labels.tier;
    origin_x = ox;
    origin_y = oy;
    box =
      { min_x = !b_min_x; min_y = !b_min_y; max_x = !b_max_x; max_y = !b_max_y };
    labels;
    points;
  }

(* Format 2 (maps of format 3): the points on the tier's grid ({!Tiers.grid_x}, from
   their frame coordinates), the body deflated with {!Map_format.Zlib_deflate.raw}
   (zlib level 6, bit-for-bit identical to {!Map_format.Chunk_unpack.repack} regardless
   of the host C zlib library; level 9 is 0.01% smaller on Luxembourg,
   bench/m10-france.md, "Label chunks in format 2"). The chunk returned is the body as
   the client reads it. *)

type label_chunk_meta = {
  lbox : Map_chunk.box;
  n_labels : int;
  n_points : int;
  n_text : int;
}

let label_meta_of_chunk (chunk : Map_labels.t) =
  let nt = ref 0 in
  let labels = chunk.Map_labels.labels in
  for i = 0 to Array.length labels - 1 do
    nt := !nt + String.length (Array.unsafe_get labels i).Map_labels.text
  done;
  {
    lbox = chunk.box;
    n_labels = Array.length labels;
    n_points = Bigarray.Array1.dim chunk.points / 2;
    n_text = !nt;
  }

let dummy_label : Map_labels.label =
  {
    Map_labels.cls = 0;
    priority = 0;
    min_zoom = 0.;
    max_zoom = infinity;
    text = "";
    osm_type = 0;
    id = 0.;
    piece = 0;
    point_first = 0;
    point_count = 0;
  }

(* The size the chunks of a label set are cut around, for a size [limit] of these chunks
   ([poi_label_bytes]): filled up to [limit] with whole pieces, as they were before
   [Content_cuts], they were a little smaller. *)
let merge_target limit = limit * 11 / 12
let merged_max limit = Content_cuts.high_of (merge_target limit)

let label_hash (l : Map_labels.label) =
  Content_cuts.row_hash ~osm_type:l.osm_type ~id:(Float.to_int l.id)
    ~piece:l.piece

(* A run of labels encoded: a label chunk, or what those of a label set are merged from
   (then with its labels, to encode them again together). *)
type label_piece = {
  items : pending_label list;
  written : label_chunk_meta * Bytes.t * float array * string;
      (** Its bytes, the union of its labels' boxes, its content hash ([""]: not
          computed). *)
  first_box : float array;  (** Of its first label. *)
  first_hash : int;  (** {!label_hash} of its first label. *)
}

type encode_labels_v2_scratch = {
  mutable l_xs : int array;
  mutable l_ys : int array;
  mutable l_anchors : int array;
  mutable l_deltas : int array;
  mutable l_pfirst : int array;
  mutable l_pcount : int array;
  mutable l_arr : Map_labels.label array;
}

let encode_labels_v2_scratch_key =
  Domain.DLS.new_key (fun () ->
      {
        l_xs = [||];
        l_ys = [||];
        l_anchors = [||];
        l_deltas = [||];
        l_pfirst = [||];
        l_pcount = [||];
        l_arr = [||];
      })

let encode_labels_v2_pieces ?classes ?icons ~tier ~quantum
    (pieces : pending_label list list) =
  let n = ref 0 and nl = ref 0 in
  let rec count_list = function
    | [] -> ()
    | l :: rest ->
        n := !n + pending_point_count l;
        incr nl;
        count_list rest
  in
  List.iter count_list pieces;
  let n = !n and nl = !nl in
  let sc = Domain.DLS.get encode_labels_v2_scratch_key in
  let xs = ensure_int_scratch sc.l_xs n in
  sc.l_xs <- xs;
  let ys = ensure_int_scratch sc.l_ys n in
  sc.l_ys <- ys;
  let anchors = ensure_int_scratch sc.l_anchors (2 * nl) in
  sc.l_anchors <- anchors;
  let deltas = ensure_int_scratch sc.l_deltas (2 * (n - nl)) in
  sc.l_deltas <- deltas;
  let pfirst = ensure_int_scratch sc.l_pfirst nl in
  sc.l_pfirst <- pfirst;
  let pcount = ensure_int_scratch sc.l_pcount nl in
  sc.l_pcount <- pcount;
  let arr =
    if Array.length sc.l_arr >= nl then sc.l_arr
    else
      let a =
        Array.make (max nl (max 64 (2 * Array.length sc.l_arr))) dummy_label
      in
      sc.l_arr <- a;
      a
  in
  let inv_check =
    match icons with
    | Some a -> fun cls -> cls >= 0 && cls < Array.length a && a.(cls) >= 0
    | None -> fun _ -> false
  in
  let no_zoom = 10000 in
  let zoom_code z =
    if z =. infinity then no_zoom else int_of_float (Float.round (z *. 100.))
  in
  let min_x = ref max_int
  and max_x = ref min_int
  and min_y = ref max_int
  and max_y = ref min_int in
  let n_text = ref 0 and first = ref 0 and idx = ref 0 in
  let rec fill = function
    | [] -> ()
    | l :: rest ->
        let lxs = l.lxs and lys = l.lys in
        let n_arr = Array.length lxs in
        let lb = l.label in
        if lb.cls < 0 then
          raise (Container.Format_error "label: negative class");
        (match classes with
        | Some nc when lb.cls >= nc ->
            raise (Container.Format_error "label: class out of range")
        | _ -> ());
        let tl = String.length lb.text in
        if tl = 0 && not (inv_check lb.cls) then
          raise (Container.Format_error "label: empty text");
        if not (String.is_valid_utf_8 lb.text) then
          raise (Container.Format_error "label: text not UTF-8");
        let z0 = zoom_code lb.min_zoom and z1 = zoom_code lb.max_zoom in
        if z0 < 0 || z0 >= no_zoom || z1 > no_zoom || z0 >= z1 then
          raise (Container.Format_error "label: invalid zooms");
        if lb.osm_type < 0 || lb.osm_type > 2 || lb.piece < 0 then
          raise (Container.Format_error "label: invalid type or piece");
        let f = !first in
        let pc =
          if n_arr = 0 then begin
            let gx = Float.to_int (Float.round (l.px /. quantum))
            and gy = Float.to_int (Float.round (l.py /. quantum)) in
            Array.unsafe_set xs f gx;
            Array.unsafe_set ys f gy;
            if gx < !min_x then min_x := gx;
            if gx > !max_x then max_x := gx;
            if gy < !min_y then min_y := gy;
            if gy > !max_y then max_y := gy;
            1
          end
          else begin
            for i = 0 to n_arr - 1 do
              let gx =
                Float.to_int (Float.round (Array.unsafe_get lxs i /. quantum))
              and gy =
                Float.to_int (Float.round (Array.unsafe_get lys i /. quantum))
              in
              Array.unsafe_set xs (f + i) gx;
              Array.unsafe_set ys (f + i) gy;
              if gx < !min_x then min_x := gx;
              if gx > !max_x then max_x := gx;
              if gy < !min_y then min_y := gy;
              if gy > !max_y then max_y := gy
            done;
            n_arr
          end
        in
        let k = !idx in
        Array.unsafe_set arr k lb;
        Array.unsafe_set pfirst k f;
        Array.unsafe_set pcount k pc;
        first := f + pc;
        n_text := !n_text + tl;
        idx := k + 1;
        fill rest
  in
  List.iter fill pieces;
  let body =
    Map_labels.body_v2_sub ?icons
      ~encode_rice_zigzag:Engine_kernels.Active.rice32_encode_zigzag_len ~tier
      ~quantum arr ~point_firsts:pfirst ~point_counts:pcount ~nl ~xs ~ys ~np:n
      ~anchors ~deltas
  in
  (* Clear retained references to label records so major GC doesn't hold them. *)
  for i = 0 to nl - 1 do
    Array.unsafe_set arr i dummy_label
  done;
  if Array.length sc.l_xs > 65536 then sc.l_xs <- [||];
  if Array.length sc.l_ys > 65536 then sc.l_ys <- [||];
  if Array.length sc.l_anchors > 65536 then sc.l_anchors <- [||];
  if Array.length sc.l_deltas > 65536 then sc.l_deltas <- [||];
  if Array.length sc.l_pfirst > 32768 then sc.l_pfirst <- [||];
  if Array.length sc.l_pcount > 32768 then sc.l_pcount <- [||];
  if Array.length sc.l_arr > 32768 then sc.l_arr <- [||];
  let ox = if n = 0 then 0 else (!min_x + !max_x) asr 1
  and oy = if n = 0 then 0 else (!min_y + !max_y) asr 1 in
  let origin_x = float ox *. quantum and origin_y = float oy *. quantum in
  let f32 v = Int32.float_of_bits (Int32.bits_of_float v) in
  let gx v = origin_x +. f32 (float (v - ox) *. quantum)
  and gy v = origin_y +. f32 (float (v - oy) *. quantum) in
  let lbox =
    if n = 0 then Map_chunk.empty_box
    else
      {
        Map_chunk.min_x = gx !min_x;
        min_y = gy !min_y;
        max_x = gx !max_x;
        max_y = gy !max_y;
      }
  in
  let meta = { lbox; n_labels = nl; n_points = n; n_text = !n_text } in
  let deflated =
    Engine_kernels.Active.zlib_deflate_raw ~fallback:Map_format.Zlib_deflate.raw
      body
  in
  (meta, Map_labels.stored_v2 ~body ~deflated)

(* ---- The cuts of format v3 ---- *)

(* The type of a row, as the code [Content_cuts.row_hash] takes, from the codes of its
   dictionary. *)
let hash_type_codes v_type =
  let find = Slice.String_codes.find_code v_type in
  let node = find "node" and way = find "way" and relation = find "relation" in
  fun i ->
    let c = Slice.String_codes.code v_type i in
    if c = node then 0 else if c = way then 1 else if c = relation then 2 else 3

(* The chunks of a segment (runs of rows of batches, in order): the rows (counted from
   the segment's first) before which it is cut, and how many of these cuts are at a jump.
   From the columns alone, before the triangulation, whose result is not needed: the
   triangles are counted from the vertices and rings. *)
let plan_cuts ~target ~margin (seg : (Batch.t * int * int) list) =
  let module T = Tiers.Feature in
  let box = Array.make 4 0. in
  let cuts = ref [] and at = ref 0 and jumps = ref 0 in
  let cutter =
    Content_cuts.create ~margin ~max_points:Map_chunk.max_u16_points
      ~low:(Content_cuts.low_of target) ~high:(Content_cuts.high_of target)
      (fun ~rows ~jump _ ->
        at := !at + rows;
        if jump then incr jumps;
        cuts := !at :: !cuts)
  in
  List.iter
    (fun (b, lo, len) ->
      let ints c = Slice.Int_list.of_slice (Batch.column b c) in
      let v_cls = Slice.Int.of_slice (Batch.column b T.cls)
      and v_closed = Slice.Bool.of_slice (Batch.column b T.closed)
      and v_id = Slice.Int.of_slice (Batch.column b T.osm_id)
      and v_piece = Slice.Int.of_slice (Batch.column b T.piece)
      and osm_type =
        hash_type_codes
          (Slice.String_codes.of_slice (Batch.column b T.osm_type))
      in
      let v_xs = ints T.lons
      and v_ys = ints T.lats
      and v_parts = ints T.parts
      and v_polys = ints T.polygons
      and v_fb = ints T.fallback in
      let length v i =
        Slice.Int_list.row_end v i - Slice.Int_list.row_start v i
      in
      (* Write the row's coordinate range into [box.(0..3)] using register loops
         (zero closures or ref cells on the 45M+ vertex hot loop). *)
      let set_box =
        match (Slice.Int_list.elems v_xs, Slice.Int_list.elems v_ys) with
        | I32 ex, I32 ey ->
            fun i ->
              let ax = Slice.Int_list.row_start v_xs i
              and bx = Slice.Int_list.row_end v_xs i
              and ay = Slice.Int_list.row_start v_ys i
              and by = Slice.Int_list.row_end v_ys i in
              let nx = bx - ax and ny = by - ay in
              if nx = ny && nx > 0 then begin
                let rec go k lx hx ly hy =
                  if k = nx then begin
                    Array.unsafe_set box 0 (float lx);
                    Array.unsafe_set box 1 (float ly);
                    Array.unsafe_set box 2 (float hx);
                    Array.unsafe_set box 3 (float hy)
                  end
                  else
                    let x =
                      Int32.to_int (Bigarray.Array1.unsafe_get ex (ax + k))
                    and y =
                      Int32.to_int (Bigarray.Array1.unsafe_get ey (ay + k))
                    in
                    go (k + 1)
                      (if x < lx then x else lx)
                      (if x > hx then x else hx)
                      (if y < ly then y else ly)
                      (if y > hy then y else hy)
                in
                let x0 = Int32.to_int (Bigarray.Array1.unsafe_get ex ax)
                and y0 = Int32.to_int (Bigarray.Array1.unsafe_get ey ay) in
                go 1 x0 x0 y0 y0
              end
              else begin
                if nx = 0 then begin
                  Array.unsafe_set box 0 infinity;
                  Array.unsafe_set box 2 neg_infinity
                end
                else begin
                  let rec gox k lx hx =
                    if k = bx then begin
                      Array.unsafe_set box 0 (float lx);
                      Array.unsafe_set box 2 (float hx)
                    end
                    else
                      let x = Int32.to_int (Bigarray.Array1.unsafe_get ex k) in
                      gox (k + 1)
                        (if x < lx then x else lx)
                        (if x > hx then x else hx)
                  in
                  let x0 = Int32.to_int (Bigarray.Array1.unsafe_get ex ax) in
                  gox (ax + 1) x0 x0
                end;
                if ny = 0 then begin
                  Array.unsafe_set box 1 infinity;
                  Array.unsafe_set box 3 neg_infinity
                end
                else begin
                  let rec goy k ly hy =
                    if k = by then begin
                      Array.unsafe_set box 1 (float ly);
                      Array.unsafe_set box 3 (float hy)
                    end
                    else
                      let y = Int32.to_int (Bigarray.Array1.unsafe_get ey k) in
                      goy (k + 1)
                        (if y < ly then y else ly)
                        (if y > hy then y else hy)
                  in
                  let y0 = Int32.to_int (Bigarray.Array1.unsafe_get ey ay) in
                  goy (ay + 1) y0 y0
                end
              end
        | _ ->
            let range v at i =
              let a = Slice.Int_list.row_start v i
              and b = Slice.Int_list.row_end v i in
              if a >= b then begin
                Array.unsafe_set box at infinity;
                Array.unsafe_set box (at + 2) neg_infinity
              end
              else
                let rec go k lo hi =
                  if k = b then begin
                    Array.unsafe_set box at (float lo);
                    Array.unsafe_set box (at + 2) (float hi)
                  end
                  else
                    let x = Slice.Int_list.elem v k in
                    go (k + 1)
                      (if x < lo then x else lo)
                      (if x > hi then x else hi)
                in
                let x0 = Slice.Int_list.elem v a in
                go (a + 1) x0 x0
            in
            fun i ->
              range v_xs 0 i;
              range v_ys 1 i
      in
      for i = lo to lo + len - 1 do
        let cls = Slice.Int.get v_cls i
        and closed = Slice.Bool.get v_closed i in
        let nv = length v_xs i and np = max 0 (length v_parts i - 1) in
        let points =
          nv + (np * if closed then if Style.has_stroke cls then 2 else 0 else 1)
        in
        let nt_indices =
          if not (closed && Style.has_fill cls) then 0
          else
            match length v_fb i with
            | 0 -> fill_indices ~nv ~nr:np ~npoly:(max 0 (length v_polys i - 1))
            | n -> n
        in
        set_box i;
        Content_cuts.add cutter ~box
          ~size:(feature_bytes_raw ~points ~np ~nt_indices)
          ~points
          ~hash:
            (Content_cuts.row_hash ~osm_type:(osm_type i)
               ~id:(Slice.Int.get v_id i) ~piece:(Slice.Int.get v_piece i))
          ()
      done)
    seg;
  Content_cuts.finish cutter;
  (Array.of_list (List.rev !cuts), !jumps)

(* ---- The map ---- *)

(* Per-domain triangulation timer and fill counts: avoids contending on a single shared
   Atomic across domains on every filled polygon. *)
type tri_local = {
  mutable ns : int;
  mutable oracle_ns : int;
  fills : fill_stats;
  check_out : int array;
}

let tri_timer_counter = Atomic.make 0

let tri_timer_dls : (int * tri_local) ref Domain.DLS.key =
  Domain.DLS.new_key (fun () ->
      ref
        ( -1,
          {
            ns = 0;
            oracle_ns = 0;
            fills = new_fill_stats ();
            check_out = Array.make 5 0;
          } ))

type tri_timer = {
  tid : int;
  tlock : Mutex.t;
  mutable tlocals : tri_local list;
}

let new_tri_timer () =
  {
    tid = Atomic.fetch_and_add tri_timer_counter 1;
    tlock = Mutex.create ();
    tlocals = [];
  }

let tri_local (tm : tri_timer) =
  let cell = Domain.DLS.get tri_timer_dls in
  let id, r = !cell in
  if id = tm.tid then r
  else begin
    let r =
      {
        ns = 0;
        oracle_ns = 0;
        fills = new_fill_stats ();
        check_out = Array.make 5 0;
      }
    in
    cell := (tm.tid, r);
    Mutex.protect tm.tlock (fun () -> tm.tlocals <- r :: tm.tlocals);
    r
  end

let tri_total_ns (tm : tri_timer) =
  List.fold_left (fun acc r -> acc + r.ns) 0 tm.tlocals

let oracle_total_ns (tm : tri_timer) =
  List.fold_left (fun acc r -> acc + r.oracle_ns) 0 tm.tlocals

let tri_fills (tm : tri_timer) =
  let s = new_fill_stats () in
  let add a b = Array.iteri (fun i v -> a.(i) <- a.(i) + v) b in
  List.iter
    (fun r ->
      add s.filled r.fills.filled;
      add s.zero_area r.fills.zero_area;
      add s.uncovered r.fills.uncovered;
      add s.area2 r.fills.area2;
      add s.area2_error r.fills.area2_error;
      add s.fallback r.fills.fallback;
      add s.fallback_uncovered r.fills.fallback_uncovered;
      add s.overdrawn r.fills.overdrawn)
    tm.tlocals;
  s

(* The triangles of a fill checked against its polygons, exactly on the integer
   coordinates triangulated: a triangle of zero area is counted, and dropped [~on_grid]
   (format v3: Tri_codec refuses a repeated point, and such a triangle draws nothing); the
   feature is [uncovered] when a triangle is wound clockwise or when the triangles' area
   differs from its polygons' (outer rings minus holes), which earcut gives exactly on a
   simple polygon whose holes lie inside it; [overdrawn] when its triangles' areas
   (each counted positive) add up to more than twice its polygons'. *)
let check_fill_arrays (st : fill_stats) ~on_grid ~fallback ~cls (xs : int array)
    (ys : int array) (parts : int array) (polygons : int array)
    (tris : int array) =
  let want = ref 0 in
  let np = Array.length polygons - 1 in
  for p = 0 to np - 1 do
    let r0 = Array.unsafe_get polygons p
    and r1 = Array.unsafe_get polygons (p + 1) in
    for k = r0 to r1 - 1 do
      let pk = Array.unsafe_get parts k
      and pk1 = Array.unsafe_get parts (k + 1) in
      let a = abs (Tiers.ring_area2 xs ys pk (pk1 - pk)) in
      want := !want + if k = r0 then a else -a
    done
  done;
  let nt = Array.length tris / 3 in
  let got = ref 0
  and clockwise = ref false
  and zero = ref 0
  and drawn = ref 0 in
  for t = 0 to nt - 1 do
    let base = 3 * t in
    let a = Array.unsafe_get tris base
    and b = Array.unsafe_get tris (base + 1)
    and c = Array.unsafe_get tris (base + 2) in
    let xa = Array.unsafe_get xs a and ya = Array.unsafe_get ys a in
    let o =
      ((Array.unsafe_get xs b - xa) * (Array.unsafe_get ys c - ya))
      - ((Array.unsafe_get xs c - xa) * (Array.unsafe_get ys b - ya))
    in
    if o = 0 then incr zero else if o < 0 then clockwise := true;
    got := !got + o;
    drawn := !drawn + abs o
  done;
  st.zero_area.(cls) <- st.zero_area.(cls) + !zero;
  st.area2.(cls) <- st.area2.(cls) + !want;
  st.area2_error.(cls) <- st.area2_error.(cls) + abs (!got - !want);
  if !clockwise || !got <> !want then begin
    st.uncovered.(cls) <- st.uncovered.(cls) + 1;
    if fallback then
      st.fallback_uncovered.(cls) <- st.fallback_uncovered.(cls) + 1
  end;
  if !drawn > 2 * !want then st.overdrawn.(cls) <- st.overdrawn.(cls) + 1;
  if (not on_grid) || !zero = 0 then tris
  else begin
    let kept = Array.make (3 * (nt - !zero)) 0 in
    let j = ref 0 in
    for t = 0 to nt - 1 do
      let base = 3 * t in
      let a = Array.unsafe_get tris base
      and b = Array.unsafe_get tris (base + 1)
      and c = Array.unsafe_get tris (base + 2) in
      let xa = Array.unsafe_get xs a and ya = Array.unsafe_get ys a in
      let o =
        ((Array.unsafe_get xs b - xa) * (Array.unsafe_get ys c - ya))
        - ((Array.unsafe_get xs c - xa) * (Array.unsafe_get ys b - ya))
      in
      if o <> 0 then begin
        let p = !j in
        Array.unsafe_set kept p a;
        Array.unsafe_set kept (p + 1) b;
        Array.unsafe_set kept (p + 2) c;
        j := p + 3
      end
    done;
    kept
  end

(* Without the oracle: only the zero-area triangles dropped [~on_grid]. *)
let drop_zero_area_arrays ~on_grid (xs : int array) (ys : int array)
    (tris : int array) =
  if not on_grid then tris
  else begin
    let nt = Array.length tris / 3 in
    let zero = ref 0 in
    for t = 0 to nt - 1 do
      let base = 3 * t in
      let a = Array.unsafe_get tris base
      and b = Array.unsafe_get tris (base + 1)
      and c = Array.unsafe_get tris (base + 2) in
      let xa = Array.unsafe_get xs a and ya = Array.unsafe_get ys a in
      let o =
        ((Array.unsafe_get xs b - xa) * (Array.unsafe_get ys c - ya))
        - ((Array.unsafe_get xs c - xa) * (Array.unsafe_get ys b - ya))
      in
      if o = 0 then incr zero
    done;
    if !zero = 0 then tris
    else begin
      let kept = Array.make (3 * (nt - !zero)) 0 in
      let j = ref 0 in
      for t = 0 to nt - 1 do
        let base = 3 * t in
        let a = Array.unsafe_get tris base
        and b = Array.unsafe_get tris (base + 1)
        and c = Array.unsafe_get tris (base + 2) in
        let xa = Array.unsafe_get xs a and ya = Array.unsafe_get ys a in
        let o =
          ((Array.unsafe_get xs b - xa) * (Array.unsafe_get ys c - ya))
          - ((Array.unsafe_get xs c - xa) * (Array.unsafe_get ys b - ya))
        in
        if o <> 0 then begin
          let p = !j in
          Array.unsafe_set kept p a;
          Array.unsafe_set kept (p + 1) b;
          Array.unsafe_set kept (p + 2) c;
          j := p + 3
        end
      done;
      kept
    end
  end

let osm_type = function
  | "way" -> Map_chunk.Way
  | "relation" -> Relation
  | "node" -> Node
  | "sea" -> Sea
  | t -> failwith ("render-chunks: unknown OSM type " ^ t)

(* Sub-slice oracle and zero-area triangle drop for off-heap v3 staging: returns the
   number of zero-area triangles found in [tris.(t0 .. t1 - 1)]. *)
let check_fill_sub_i32 (st : fill_stats) (out_buf : int array) ~fallback ~cls
    (xs : Engine_buffer.int32s) (ys : Engine_buffer.int32s) v0
    (parts : Engine_buffer.int32s) p0 (polys : Slice.Int_list.view) poly_row
    (tris : Engine_buffer.int32s) t0 t1 =
  let poly_lo = Slice.Int_list.row_start polys poly_row
  and poly_hi = Slice.Int_list.row_end polys poly_row in
  (match Slice.Int_list.elems polys with
  | Slice.Int_list.I32 pb ->
      rust_check_fill_i32_p32 xs ys v0 parts p0 pb 1 poly_lo poly_hi tris t0 t1
        out_buf
  | Slice.Int_list.I64 pb ->
      rust_check_fill_i32_p64 xs ys v0 parts p0 pb 0 poly_lo poly_hi tris t0 t1
        out_buf);
  let want = Array.unsafe_get out_buf 0
  and got = Array.unsafe_get out_buf 1
  and drawn = Array.unsafe_get out_buf 2
  and zero = Array.unsafe_get out_buf 3
  and clockwise = Array.unsafe_get out_buf 4 <> 0 in
  st.zero_area.(cls) <- st.zero_area.(cls) + zero;
  st.area2.(cls) <- st.area2.(cls) + want;
  st.area2_error.(cls) <- st.area2_error.(cls) + abs (got - want);
  if clockwise || got <> want then begin
    st.uncovered.(cls) <- st.uncovered.(cls) + 1;
    if fallback then
      st.fallback_uncovered.(cls) <- st.fallback_uncovered.(cls) + 1
  end;
  if drawn > 2 * want then st.overdrawn.(cls) <- st.overdrawn.(cls) + 1;
  zero

let count_zero_area_sub_i32 (xs : Engine_buffer.int32s)
    (ys : Engine_buffer.int32s) v0 (tris : Engine_buffer.int32s) t0 t1 =
  let nt = (t1 - t0) / 3 in
  let zero = ref 0 in
  for t = 0 to nt - 1 do
    let base = t0 + (3 * t) in
    let a = i32_get tris base
    and b = i32_get tris (base + 1)
    and c = i32_get tris (base + 2) in
    let xa = i32_get xs (v0 + a) and ya = i32_get ys (v0 + a) in
    let o =
      ((i32_get xs (v0 + b) - xa) * (i32_get ys (v0 + c) - ya))
      - ((i32_get xs (v0 + c) - xa) * (i32_get ys (v0 + b) - ya))
    in
    if o = 0 then incr zero
  done;
  !zero

let compact_non_zero_tris_i32 (xs : Engine_buffer.int32s)
    (ys : Engine_buffer.int32s) v0 (tris : Engine_buffer.int32s) t0 t1 w0 =
  let nt = (t1 - t0) / 3 in
  let w = ref w0 in
  for t = 0 to nt - 1 do
    let base = t0 + (3 * t) in
    let a = i32_get tris base
    and b = i32_get tris (base + 1)
    and c = i32_get tris (base + 2) in
    let xa = i32_get xs (v0 + a) and ya = i32_get ys (v0 + a) in
    let o =
      ((i32_get xs (v0 + b) - xa) * (i32_get ys (v0 + c) - ya))
      - ((i32_get xs (v0 + c) - xa) * (i32_get ys (v0 + b) - ya))
    in
    if o <> 0 then begin
      let p = !w in
      i32_set tris p a;
      i32_set tris (p + 1) b;
      i32_set tris (p + 2) c;
      w := p + 3
    end
  done;
  !w

let index_name manifest =
  Filename.remove_extension (Filename.basename manifest) ^ ".mapidx"

let parallel_mapi n f =
  if n <= 1 || not (Engine_pool.Pool.parallel ()) then Array.init n f
  else begin
    let out = Array.make n None in
    Engine_pool.Pool.iter ~n (fun j -> Array.unsafe_set out j (Some (f j)));
    Array.init n (fun j -> Option.get (Array.unsafe_get out j))
  end

let write_manifest m ~manifest =
  let m, index =
    Map_manifest.paginate ~mapi:parallel_mapi ~digest:Map_digest.digest m
      ~index:(index_name manifest)
  in
  Map_manifest.check m;
  (* No index file without pages (and none left from an earlier build). *)
  let path =
    Filename.concat (Filename.dirname manifest) (index_name manifest)
  in
  if String.equal m.paging.index "" then (
    if Sys.file_exists path then Sys.remove path)
  else
    Out_channel.with_open_bin path (fun oc ->
        Out_channel.output_string oc index);
  Out_channel.with_open_bin manifest (fun oc ->
      Out_channel.output_bytes oc (Map_manifest.to_bytes m));
  m

module Chunk_writer = struct
  let buf_cap = 4 lsl 20

  let rec write_all fd b pos len =
    if len > 0 then
      let n =
        try Unix.single_write fd b pos len
        with Unix.Unix_error (Unix.EINTR, _, _) -> 0
      in
      write_all fd b (pos + n) (len - n)

  type direct = {
    base_path : string;
    max_part_bytes : int option;
    mutable fd : Unix.file_descr;
    buf : bytes;
    mutable buf_pos : int;
    mutable part : int;
    mutable part_start : int;
    mutable pos : int;
    mutable cuts : int list;
    mutable closed : bool;
  }

  let flush_direct d =
    if d.buf_pos > 0 then begin
      write_all d.fd d.buf 0 d.buf_pos;
      d.buf_pos <- 0
    end

  let write_pad_direct d pad =
    if pad > 0 then begin
      if d.buf_pos + pad > buf_cap then flush_direct d;
      Bytes.fill d.buf d.buf_pos pad '\000';
      d.buf_pos <- d.buf_pos + pad
    end

  let write_bytes_direct d bytes =
    let len = Bytes.length bytes in
    if len > 0 then
      if d.buf_pos + len <= buf_cap then begin
        Bytes.blit bytes 0 d.buf d.buf_pos len;
        d.buf_pos <- d.buf_pos + len
      end
      else begin
        flush_direct d;
        if len >= buf_cap / 2 then write_all d.fd bytes 0 len
        else begin
          Bytes.blit bytes 0 d.buf 0 len;
          d.buf_pos <- len
        end
      end

  let rotate_part d cut =
    flush_direct d;
    d.closed <- true;
    Unix.close d.fd;
    d.cuts <- cut :: d.cuts;
    d.part <- d.part + 1;
    d.part_start <- cut;
    let next_path = Parts.part_url d.base_path d.part in
    d.fd <-
      Unix.openfile next_path
        [ Unix.O_WRONLY; Unix.O_CREAT; Unix.O_TRUNC ]
        0o666;
    d.closed <- false

  let write_item_direct d pad bytes =
    let len = Bytes.length bytes in
    match d.max_part_bytes with
    | None ->
        write_pad_direct d pad;
        write_bytes_direct d bytes;
        d.pos <- d.pos + pad + len
    | Some max_b ->
        if len > max_b then
          invalid_arg
            (Printf.sprintf
               "Chunk_build: chunk of %d bytes exceeds part_bytes %d" len max_b);
        let o = d.pos + pad in
        let end_ = o + len in
        if end_ - d.part_start > max_b then
          begin if o - d.part_start <= max_b then begin
            write_pad_direct d pad;
            rotate_part d o;
            write_bytes_direct d bytes
          end
          else begin
            if end_ - d.pos > max_b then
              invalid_arg
                (Printf.sprintf
                   "Chunk_build: chunk at %d+%d exceeds part_bytes %d after cut"
                   o len max_b);
            rotate_part d d.pos;
            write_pad_direct d pad;
            write_bytes_direct d bytes
          end
          end
        else begin
          write_pad_direct d pad;
          write_bytes_direct d bytes
        end;
        d.pos <- end_

  let close_direct d =
    if not d.closed then begin
      d.closed <- true;
      Fun.protect
        ~finally:(fun () -> try Unix.close d.fd with _ -> ())
        (fun () -> flush_direct d)
    end

  type async_state = {
    d : direct;
    lock : Mutex.t;
    not_empty : Condition.t;
    not_full : Condition.t;
    q : ((int * bytes) list * int) Queue.t;
    mutable queued_bytes : int;
    max_queued_bytes : int;
    mutable finishing : bool;
    mutable aborting : bool;
    mutable error : exn option;
    mutable dom : unit Domain.t option;
  }

  type t = Direct of direct | Async of async_state

  let create ?part_bytes path =
    (match part_bytes with
    | Some n when n <= 0 ->
        invalid_arg "Chunk_build: part_bytes must be positive"
    | _ -> ());
    let fd =
      Unix.openfile path [ Unix.O_WRONLY; Unix.O_CREAT; Unix.O_TRUNC ] 0o666
    in
    let d =
      {
        base_path = path;
        max_part_bytes = part_bytes;
        fd;
        buf = Bytes.create buf_cap;
        buf_pos = 0;
        part = 0;
        part_start = 0;
        pos = 0;
        cuts = [];
        closed = false;
      }
    in
    if Engine_pool.Pool.domains () <= 1 then Direct d
    else begin
      let max_queued_bytes =
        match Config.memory_budget () with
        | Some m -> min (64 lsl 20) (max (8 lsl 20) (m / 8))
        | None -> 64 lsl 20
      in
      let st =
        {
          d;
          lock = Mutex.create ();
          not_empty = Condition.create ();
          not_full = Condition.create ();
          q = Queue.create ();
          queued_bytes = 0;
          max_queued_bytes;
          finishing = false;
          aborting = false;
          error = None;
          dom = None;
        }
      in
      let rec worker () =
        let next =
          Mutex.protect st.lock (fun () ->
              while
                Queue.is_empty st.q && (not st.finishing) && not st.aborting
              do
                Condition.wait st.not_empty st.lock
              done;
              if st.aborting then `Abort
              else if not (Queue.is_empty st.q) then `Batch (Queue.pop st.q)
              else `Done)
        in
        match next with
        | `Abort ->
            if not st.d.closed then begin
              st.d.closed <- true;
              try Unix.close st.d.fd with _ -> ()
            end
        | `Done -> (
            try close_direct st.d
            with exn ->
              Mutex.protect st.lock (fun () ->
                  if Option.is_none st.error then st.error <- Some exn;
                  Condition.broadcast st.not_full))
        | `Batch (items, sz) ->
            let failed =
              try
                List.iter
                  (fun (pad, bytes) -> write_item_direct st.d pad bytes)
                  items;
                None
              with exn -> Some exn
            in
            Mutex.protect st.lock (fun () ->
                st.queued_bytes <- st.queued_bytes - sz;
                (match failed with
                | Some exn ->
                    if Option.is_none st.error then st.error <- Some exn;
                    st.aborting <- true
                | None -> ());
                Condition.broadcast st.not_full);
            if Option.is_none failed then worker ()
            else if not st.d.closed then begin
              st.d.closed <- true;
              try Unix.close st.d.fd with _ -> ()
            end
      in
      let dom =
        try Domain.spawn worker
        with exn ->
          (try Unix.close fd with _ -> ());
          raise exn
      in
      st.dom <- Some dom;
      Async st
    end

  let write_batch t items sz =
    match items with
    | [] -> ()
    | _ -> (
        match t with
        | Direct d ->
            List.iter (fun (pad, bytes) -> write_item_direct d pad bytes) items
        | Async st ->
            Mutex.protect st.lock (fun () ->
                while
                  st.queued_bytes >= st.max_queued_bytes
                  && Option.is_none st.error
                do
                  Condition.wait st.not_full st.lock
                done;
                (match st.error with Some exn -> raise exn | None -> ());
                Queue.push (items, sz) st.q;
                st.queued_bytes <- st.queued_bytes + sz;
                Condition.signal st.not_empty))

  let write_one t ~pad bytes =
    write_batch t [ (pad, bytes) ] (pad + Bytes.length bytes)

  let close t =
    match t with
    | Direct d -> close_direct d
    | Async st -> (
        (match st.dom with
        | None -> ()
        | Some dom ->
            st.dom <- None;
            Mutex.protect st.lock (fun () ->
                st.finishing <- true;
                Condition.broadcast st.not_empty);
            Domain.join dom);
        match st.error with Some exn -> raise exn | None -> ())

  let abort t =
    match t with
    | Direct d ->
        if not d.closed then begin
          d.closed <- true;
          try Unix.close d.fd with _ -> ()
        end
    | Async st -> (
        match st.dom with
        | None -> ()
        | Some dom -> (
            st.dom <- None;
            Mutex.protect st.lock (fun () ->
                st.aborting <- true;
                Condition.broadcast st.not_empty);
            try Domain.join dom with _ -> ()))

  let cuts t =
    let d = match t with Direct d -> d | Async st -> st.d in
    Array.of_list (List.rev_map float d.cuts)
end

let build ?(options = default_options) ?(keep_caches = false) db tables
    ~manifest ~data =
  let drop_if path =
    if options.drop_intermediate && Db.mem db path then Db.drop db path
  in
  let frame =
    match Build.extent tables with
    | Some (min_lon, min_lat, max_lon, max_lat) ->
        Build.frame_of_extent
          ?origin:(Option.map (fun o -> `At o) options.origin)
          ~min_lon ~min_lat ~max_lon ~max_lat ()
    | None -> failwith "render-chunks: no filled area to frame the map"
  in
  let c0 = Sys.time () in
  Memory.reset_peak ();
  (* The content hashes: SHA-256/128 for format 3 (manifest version 8), BLAKE2b-128 for
     format 2 (version 6, unchanged). *)
  let content_hash =
    if options.format_v3 then Map_manifest.Sha256_128 else Blake2b_128
  in
  (* Lines joined twice when some tiers draw arrows and others not: with one-way keys
     for the former, without for the others (more joins, no one-way buckets). *)
  let directed = Array.exists Tiers.directed options.tiers
  and undirected =
    Array.exists (fun t -> not (Tiers.directed t)) options.tiers
  in
  let lines, line_stats, coarse_lines, coarse_line_stats =
    if options.join_lines then
      if directed && undirected then
        let coarse_arr =
          Array.init Style.count (fun c ->
              Array.exists
                (fun t -> (not (Tiers.directed t)) && Tiers.in_tier t c)
                options.tiers)
        in
        let coarse_keep c = c >= 0 && c < Style.count && coarse_arr.(c) in
        let (t, s), (ct, cs) =
          Line_merge.materialize_both
            ~drop_intermediate:options.drop_intermediate ~coarse_keep db tables
        in
        (Some t, Some s, Some ct, Some cs)
      else
        let sort = not options.drop_intermediate in
        let table, s =
          if directed then
            let t, s = Line_merge.materialize ~sort db tables in
            (Some t, Some s)
          else (None, None)
        in
        let ctable, cs =
          if undirected then
            let t, s = Line_merge.materialize ~sort ~directed:false db tables in
            (Some t, Some s)
          else (None, None)
        in
        (table, s, ctable, cs)
    else (None, None, None, None)
  in
  let line_seconds = Sys.time () -. c0 in
  let line_memory = Memory.peak () in
  Memory.reset_peak ();
  let writer = Chunk_writer.create ?part_bytes:options.part_bytes data in
  let offset = ref 0 in
  let entries = Grow.create None in
  let tiers = ref [] and nodes = ref [] and stats = ref [] in
  let coarse_polygons =
    ref (Tiers.materialize_coarse_polygons db tables options.tiers)
  in
  let drop_coarse_polygons () =
    match !coarse_polygons with
    | None -> ()
    | Some t ->
        coarse_polygons := None;
        Table.release t;
        if Db.mem db Tiers.coarse_polygons_path then
          Db.drop db Tiers.coarse_polygons_path
  in
  let last_tier = Array.length options.tiers - 1 in
  let label_tiers = ref [] and label_nodes = ref [] and label_stats = ref [] in
  let label_sources_ref = ref None
  and poi_sources_ref = ref None
  and label_seconds_ref = ref 0.
  and label_classes_ref = ref [||]
  and extras_ref = ref Map_manifest.no_extras
  and options_ref = ref options in
  Fun.protect
    ~finally:(fun () ->
      Chunk_writer.abort writer;
      drop_coarse_polygons ())
    (fun () ->
      Fun.protect ~finally:drop_coarse_polygons (fun () ->
          Array.iteri
            (fun index (tr : Tiers.tier) ->
              let c0 = Sys.time () in
              let lines = if Tiers.directed tr then lines else coarse_lines in
              (* Keep independent routes below full detail, where some
                 underlying ways may not even be present. *)
              let shared_routes =
                options.format_v3 && index = last_tier && tr.tolerance_px =. 0.
                && tr.drop_px =. 0. && tr.max_zoom =. infinity
              in
              let route_flags =
                if shared_routes then Some (Build.route_flags tables) else None
              in
              let cp = if index < last_tier then !coarse_polygons else None in
              let grid =
                if options.format_v3 then
                  Some { Tiers.frame; quantum = v3_quantum index }
                else None
              in
              let ( tier_source,
                    finish_tstats,
                    release_tier_table,
                    c1_ref,
                    w1_ref,
                    started_chunks ) =
                if options.drop_intermediate then
                  let q, finish_s =
                    Tiers.query ~shared_routes ?coarse_polygons:cp ?lines ?grid
                      tables tr
                  in
                  ( q,
                    finish_s,
                    ignore,
                    ref c0,
                    ref (Unix.gettimeofday ()),
                    ref false )
                else
                  let table, s =
                    Tiers.build ~shared_routes ?coarse_polygons:cp ?lines ?grid
                      db tables ~index tr
                  in
                  let c1 = Sys.time () and w1 = Unix.gettimeofday () in
                  ( Q.scan table,
                    (fun () -> s),
                    (fun () -> Table.release table),
                    ref c1,
                    ref w1,
                    ref true )
              in
              let mark_chunk_start () =
                if not !started_chunks then begin
                  c1_ref := Sys.time ();
                  w1_ref := Unix.gettimeofday ();
                  started_chunks := true
                end
              in
              let timer = new_tri_timer () in
              let first = Grow.length entries in
              let pending = ref []
              and pending_bytes = ref 0
              and pending_points = ref 0 in
              let pending_box = ref (0., 0., 0., 0.) and jump_cuts = ref 0 in
              (* The side of the square of {!jump}, in the units of the rows' coordinates
             (format v3: grid units). *)
              let margin = jump_margin ~format_v3:options.format_v3 ~index tr in
              let sizes = ref []
              and n_features = ref 0
              and n_points = ref 0
              and n_tri = ref 0 in
              let b_points = ref 0 and b_feat = ref 0 and b_coded = ref 0 in
              let coded_stats =
                {
                  coded = 0;
                  explicit = Array.make (List.length Tri_codec.failures) 0;
                }
              in
              (* Encoding a chunk (and serialising, hashing it) runs as a task of the
             engine's pool, at most [2 * domains] ahead; the chunks are written in
             order by the calling domain, so the bytes do not depend on the number of
             domains. Each task counts its coded features in its own record. *)
              let in_flight = Queue.create () in
              let write
                  ( (np, nf, ntri, coded),
                    bytes,
                    prefix,
                    box,
                    (hash, tail_hash),
                    (cs : coded_stats) ) =
                coded_stats.coded <- coded_stats.coded + cs.coded;
                Array.iteri
                  (fun i n ->
                    coded_stats.explicit.(i) <- coded_stats.explicit.(i) + n)
                  cs.explicit;
                let len = Bytes.length bytes in
                let pad = ((!offset + 63) / 64 * 64) - !offset in
                offset := !offset + pad;
                Chunk_writer.write_one writer ~pad bytes;
                Grow.add entries
                  (Some
                     {
                       Map_manifest.offset = float !offset;
                       length = len;
                       prefix;
                       box;
                       features = nf;
                       points = np;
                       hash;
                       tail_hash;
                     });
                offset := !offset + len;
                sizes := len :: !sizes;
                n_features := !n_features + nf;
                n_points := !n_points + np;
                n_tri := !n_tri + ntri;
                b_coded := !b_coded + coded;
                b_points := !b_points + (8 * np);
                b_feat := !b_feat + (16 * nf)
              in
              let drain_to k =
                while Queue.length in_flight > k do
                  write (Engine_pool.Pool.await (Queue.pop in_flight))
                done
              in
              let format_v3 = options.format_v3
              and check_fills = options.check_fills in
              let n_workers = max 1 (Engine_pool.Pool.domains ()) in
              (* Rolling cost-weighted adaptive LPTF slice pipeline shared across all windows
             and row groups of a tier: avoids draining to 0 at every window/batch boundary
             so a giant multipolygon in one row group does not stall all other domains,
             while consuming results in exact FIFO row order for bit-identical outputs. *)
              let with_slice_pipeline ~consume body =
                let q = Queue.create () in
                let q_weight = ref 0 in
                let max_win_weight = max 2_000_000 (n_workers * 250_000) in
                let max_win_rows = max 16_384 (n_workers * 4096) in
                let max_slice_rows = 1024 in
                let max_q_weight =
                  let base = max 4_000_000 (n_workers * 500_000) in
                  match Config.memory_budget () with
                  | Some m -> min base (max 250_000 (m / 32))
                  | None -> base
                in
                let max_q_slices = min 256 (max 16 (8 * n_workers)) in
                let drain_to ~max_slices ~max_weight =
                  while Queue.length q > max_slices || !q_weight > max_weight do
                    let p, w = Queue.pop q in
                    q_weight := !q_weight - w;
                    consume (Engine_pool.Pool.await p)
                  done
                in
                let push ~n ~row_weight ~prepare =
                  if n <= 0 then ()
                  else if n_workers <= 1 then consume (prepare 0 n)
                  else begin
                    let off = ref 0 in
                    while !off < n do
                      drain_to ~max_slices:max_q_slices ~max_weight:max_q_weight;
                      let win_lo = !off in
                      let win_hi = ref win_lo and win_w = ref 0 in
                      while
                        !win_hi < n
                        && (!win_hi = win_lo
                           || !win_hi - win_lo < max_win_rows
                              && !win_w < max_win_weight)
                      do
                        win_w := !win_w + row_weight !win_hi;
                        incr win_hi
                      done;
                      let win_hi = !win_hi and win_w = !win_w in
                      off := win_hi;
                      let target_w = max 4096 (win_w / (4 * n_workers)) in
                      let slices = ref [] in
                      let s_lo = ref win_lo and s_len = ref 0 and s_w = ref 0 in
                      for i = win_lo to win_hi - 1 do
                        let w = row_weight i in
                        if
                          !s_len > 0
                          && (!s_len >= max_slice_rows || !s_w + w > target_w)
                        then begin
                          slices := (!s_lo, !s_len, !s_w) :: !slices;
                          s_lo := i;
                          s_len := 1;
                          s_w := w
                        end
                        else begin
                          s_len := !s_len + 1;
                          s_w := !s_w + w
                        end
                      done;
                      if !s_len > 0 then
                        slices := (!s_lo, !s_len, !s_w) :: !slices;
                      let slices = Array.of_list (List.rev !slices) in
                      let ns = Array.length slices in
                      let order = Array.init ns Fun.id in
                      if ns > 1 then
                        Array.sort
                          (fun a b ->
                            let _, _, wa = Array.unsafe_get slices a
                            and _, _, wb = Array.unsafe_get slices b in
                            let c = Int.compare wb wa in
                            if c <> 0 then c else Int.compare a b)
                          order;
                      let tasks = Array.make ns None in
                      for r = 0 to ns - 1 do
                        let k = Array.unsafe_get order r in
                        let lo, len, _ = Array.unsafe_get slices k in
                        Array.unsafe_set tasks k
                          (Some
                             (Engine_pool.Pool.async (fun () -> prepare lo len)))
                      done;
                      for k = 0 to ns - 1 do
                        let _, _, w = Array.unsafe_get slices k in
                        Queue.push (Option.get (Array.unsafe_get tasks k), w) q;
                        q_weight := !q_weight + w
                      done
                    done
                  end
                in
                let finish () = drain_to ~max_slices:0 ~max_weight:0 in
                Fun.protect
                  ~finally:(fun () ->
                    while not (Queue.is_empty q) do
                      let p, _ = Queue.pop q in
                      try ignore (Engine_pool.Pool.await p) with _ -> ()
                    done)
                  (fun () ->
                    body push;
                    finish ())
              in
              if format_v3 then begin
                (* Phase 2A parallel segment-partitioned format v3 chunk building:
               partition the sorted Hilbert stream into segments, and process each
               segment end-to-end (cut chunks -> prepare -> triangulate -> encode ->
               SHA-256) on a worker domain using domain-local scratch buffers with zero
               cross-domain locks. A segment ends a chunk, so the segments are cut as the
               chunks are ([Content_cuts], on the vertices): they depend on the rows alone
               (not on domains, memory budget or batch sizes), one is at most
               [seg_vert_limit], and an edit moves few of their ends. Encoded chunk bytes
               stream in exact segment order into the buffered async writer. *)
                let ic_way_f = Map_chunk_v3.info_code Map_chunk.Way ~piece:false
                and ic_way_t = Map_chunk_v3.info_code Map_chunk.Way ~piece:true
                and ic_rel_f =
                  Map_chunk_v3.info_code Map_chunk.Relation ~piece:false
                and ic_rel_t =
                  Map_chunk_v3.info_code Map_chunk.Relation ~piece:true
                and ic_node_f =
                  Map_chunk_v3.info_code Map_chunk.Node ~piece:false
                and ic_node_t =
                  Map_chunk_v3.info_code Map_chunk.Node ~piece:true
                and ic_sea_f = Map_chunk_v3.info_code Map_chunk.Sea ~piece:false
                and ic_sea_t =
                  Map_chunk_v3.info_code Map_chunk.Sea ~piece:true
                in
                let quantum = v3_quantum index in
                let target_bytes = options.target_bytes in
                let seg_vert_limit = max 65_536 (4 * target_bytes) in
                let sub_slice_max = 1024 in
                let process_segment_v3 (seg : (Batch.t * int * int) list) =
                  let acc = tri_local timer in
                  let sc, sb, chunk_buf = acquire_v3_worker_bufs () in
                  let cs =
                    {
                      coded = 0;
                      explicit = Array.make (List.length Tri_codec.failures) 0;
                    }
                  in
                  let cuts, seg_jump_cuts =
                    plan_cuts ~target:target_bytes ~margin seg
                  in
                  (* The segment's row being added, the next cut. *)
                  let seg_row = ref 0 and next_cut = ref 0 in
                  let out_chunks = ref [] in
                  let p_nf = ref 0
                  and p_bx0 = ref 0.
                  and p_by0 = ref 0.
                  and p_bx1 = ref 0.
                  and p_by1 = ref 0. in
                  let flush_chunk () =
                    if !p_nf > 0 then begin
                      let h, coded_bytes, bytes =
                        encode_v3_flat_to_bytes ~route_flags ~tier:index
                          ~quantum
                          ~bounds:(!p_bx0, !p_by0, !p_bx1, !p_by1)
                          ~coded_stats:cs chunk_buf
                      in
                      let counts =
                        ( Map_chunk_v3.points h,
                          Map_chunk_v3.features h,
                          Map_chunk_v3.index_count h / 3,
                          coded_bytes )
                      in
                      let s = Bytes.unsafe_to_string bytes in
                      let prefix =
                        Map_chunk_v3.geometry_length
                          (Map_format.Container.source_of_string s)
                      in
                      let hashes =
                        ( Map_digest.substring content_hash s ~pos:0 ~len:prefix,
                          Map_digest.substring content_hash s ~pos:prefix
                            ~len:(String.length s - prefix) )
                      in
                      out_chunks :=
                        (counts, bytes, prefix, h.box, hashes) :: !out_chunks;
                      reset_v3_chunk_buf chunk_buf;
                      p_nf := 0
                    end
                  in
                  Fun.protect
                    ~finally:(fun () -> trim_v3_worker_bufs sc)
                    (fun () ->
                      List.iter
                        (fun (b, seg_lo, seg_len) ->
                          let v_cls =
                            Slice.Int.of_slice (Batch.column b T.cls)
                          in
                          let v_closed =
                            Slice.Bool.of_slice (Batch.column b T.closed)
                          in
                          let v_lons =
                            Slice.Int_list.of_slice (Batch.column b T.lons)
                          in
                          let v_lats =
                            Slice.Int_list.of_slice (Batch.column b T.lats)
                          in
                          let v_parts =
                            Slice.Int_list.of_slice (Batch.column b T.parts)
                          in
                          let v_polys =
                            Slice.Int_list.of_slice (Batch.column b T.polygons)
                          in
                          let v_fb =
                            Slice.Int_list.of_slice (Batch.column b T.fallback)
                          in
                          let v_bucket =
                            Slice.Int.of_slice (Batch.column b T.bucket)
                          in
                          let v_type =
                            Slice.String_codes.of_slice
                              (Batch.column b T.osm_type)
                          in
                          let v_id =
                            Slice.Int.of_slice (Batch.column b T.osm_id)
                          in
                          let v_piece =
                            Slice.Int.of_slice (Batch.column b T.piece)
                          in
                          let code_way =
                            Slice.String_codes.find_code v_type "way"
                          in
                          let code_rel =
                            Slice.String_codes.find_code v_type "relation"
                          in
                          let code_node =
                            Slice.String_codes.find_code v_type "node"
                          in
                          let code_sea =
                            Slice.String_codes.find_code v_type "sea"
                          in
                          let off = ref seg_lo in
                          let seg_end = seg_lo + seg_len in
                          while !off < seg_end do
                            let lo = !off in
                            let len = min sub_slice_max (seg_end - lo) in
                            off := lo + len;
                            let ss = sb.sb_cap + 1 in
                            let sm = sb.sb_meta in
                            let s_id = sb.sb_id in
                            let s_bx0 = sb.sb_bx0
                            and s_by0 = sb.sb_by0
                            and s_bx1 = sb.sb_bx1
                            and s_by1 = sb.sb_by1 in
                            let o_cls = 0
                            and o_bucket = ss
                            and o_flags = 2 * ss
                            and o_pts = 3 * ss in
                            let o_voff = 4 * ss
                            and o_poff = 5 * ss
                            and o_toff = 6 * ss in
                            i32_set sm o_voff 0;
                            i32_set sm o_poff 0;
                            i32_set sm o_toff 0;
                            let has_any_fill = ref false in
                            let v_tot = ref 0 and p_tot = ref 0 in
                            for k = 0 to len - 1 do
                              let i = lo + k in
                              let cls = Slice.Int.get v_cls i in
                              let closed = Slice.Bool.get v_closed i in
                              let tc = Slice.String_codes.code v_type i in
                              let piece = Slice.Int.get v_piece i > 0 in
                              let ic =
                                if tc = code_way then
                                  if piece then ic_way_t else ic_way_f
                                else if tc = code_rel then
                                  if piece then ic_rel_t else ic_rel_f
                                else if tc = code_node then
                                  if piece then ic_node_t else ic_node_f
                                else if tc = code_sea then
                                  if piece then ic_sea_t else ic_sea_f
                                else
                                  failwith
                                    ("render-chunks: unknown OSM type "
                                    ^ Slice.String_codes.get_string v_type tc)
                              in
                              i32_set sm (o_cls + k) cls;
                              i32_set sm (o_bucket + k)
                                (Slice.Int.get v_bucket i);
                              i32_set sm (o_flags + k)
                                ((ic lsl 1) lor if closed then 1 else 0);
                              Bigarray.Array1.unsafe_set s_id k
                                (Int64.of_int (Slice.Int.get v_id i));
                              if closed && Style.has_fill cls then
                                has_any_fill := true;
                              let nv =
                                Slice.Int_list.row_end v_lons i
                                - Slice.Int_list.row_start v_lons i
                              in
                              let np_len =
                                Slice.Int_list.row_end v_parts i
                                - Slice.Int_list.row_start v_parts i
                              in
                              v_tot := !v_tot + nv;
                              p_tot := !p_tot + np_len;
                              i32_set sm (o_voff + k + 1) !v_tot;
                              i32_set sm (o_poff + k + 1) !p_tot
                            done;
                            let s_ixs = ensure_i32_cap sb.sb_ixs !v_tot 16384 in
                            sb.sb_ixs <- s_ixs;
                            let s_iys = ensure_i32_cap sb.sb_iys !v_tot 16384 in
                            sb.sb_iys <- s_iys;
                            let s_parts =
                              ensure_i32_cap sb.sb_parts !p_tot 4096
                            in
                            sb.sb_parts <- s_parts;
                            let copy_i32_or_i64 ~check_coord v dst tot =
                              if tot = 0 then true
                              else
                                match Slice.Int_list.elems v with
                                | Slice.Int_list.I32 b ->
                                    Engine_buffer.unsafe_blit_i32 b
                                      (Slice.Int_list.row_start v lo)
                                      dst 0 tot;
                                    true
                                | Slice.Int_list.I64 b ->
                                    if
                                      Engine_kernels.Active
                                      .try_narrow_i64_to_i32 b
                                        ~pos:(Slice.Int_list.row_start v lo)
                                        dst ~dst:0 ~len:tot
                                    then true
                                    else if check_coord then
                                      invalid_arg
                                        "Chunk_build: coord out of int32 range"
                                    else false
                            in
                            if
                              len > 0
                              && Slice.Int_list.row_end v_lons (lo + len - 1)
                                 - Slice.Int_list.row_start v_lons lo
                                 = !v_tot
                              && Slice.Int_list.row_end v_lats (lo + len - 1)
                                 - Slice.Int_list.row_start v_lats lo
                                 = !v_tot
                              && Slice.Int_list.row_end v_parts (lo + len - 1)
                                 - Slice.Int_list.row_start v_parts lo
                                 = !p_tot
                              && copy_i32_or_i64 ~check_coord:true v_lons s_ixs
                                   !v_tot
                              && copy_i32_or_i64 ~check_coord:true v_lats s_iys
                                   !v_tot
                              && copy_i32_or_i64 ~check_coord:false v_parts
                                   s_parts !p_tot
                            then begin
                              let boxes_done =
                                rust_slice_boxes_i32 s_ixs s_iys sm o_voff len
                                  s_bx0 s_by0 s_bx1 s_by1
                                <> 0
                              in
                              for k = 0 to len - 1 do
                                let i = lo + k in
                                let v0 = i32_get sm (o_voff + k) in
                                let v1 = i32_get sm (o_voff + k + 1) in
                                let nv = v1 - v0 in
                                if
                                  Slice.Int_list.row_end v_lats i
                                  - Slice.Int_list.row_start v_lats i
                                  <> nv
                                then invalid_arg "Chunk_build.int_box";
                                if not boxes_done then
                                  begin if nv = 0 then begin
                                    Array.unsafe_set s_bx0 k infinity;
                                    Array.unsafe_set s_by0 k infinity;
                                    Array.unsafe_set s_bx1 k neg_infinity;
                                    Array.unsafe_set s_by1 k neg_infinity
                                  end
                                  else begin
                                    let x0_v = i32_get s_ixs v0
                                    and y0_v = i32_get s_iys v0 in
                                    let x0 = ref x0_v
                                    and y0 = ref y0_v
                                    and x1 = ref x0_v
                                    and y1 = ref y0_v in
                                    for idx = v0 + 1 to v1 - 1 do
                                      let x = i32_get s_ixs idx
                                      and y = i32_get s_iys idx in
                                      if x < !x0 then x0 := x;
                                      if x > !x1 then x1 := x;
                                      if y < !y0 then y0 := y;
                                      if y > !y1 then y1 := y
                                    done;
                                    Array.unsafe_set s_bx0 k (float !x0);
                                    Array.unsafe_set s_by0 k (float !y0);
                                    Array.unsafe_set s_bx1 k (float !x1);
                                    Array.unsafe_set s_by1 k (float !y1)
                                  end
                                  end;
                                let p0 = i32_get sm (o_poff + k) in
                                let p_len = i32_get sm (o_poff + k + 1) - p0 in
                                let cls = i32_get sm (o_cls + k) in
                                let closed =
                                  i32_get sm (o_flags + k) land 1 <> 0
                                in
                                i32_set sm (o_pts + k)
                                  (point_layout_sub_i32 ~cls ~closed s_parts p0
                                     (p_len - 1))
                              done
                            end
                            else begin
                              for k = 0 to len - 1 do
                                let i = lo + k in
                                let v0 = i32_get sm (o_voff + k) in
                                let nv = i32_get sm (o_voff + k + 1) - v0 in
                                let x_lo = Slice.Int_list.row_start v_lons i in
                                let y_lo = Slice.Int_list.row_start v_lats i in
                                if Slice.Int_list.row_end v_lats i - y_lo <> nv
                                then invalid_arg "Chunk_build.int_box";
                                if nv = 0 then begin
                                  Array.unsafe_set s_bx0 k infinity;
                                  Array.unsafe_set s_by0 k infinity;
                                  Array.unsafe_set s_bx1 k neg_infinity;
                                  Array.unsafe_set s_by1 k neg_infinity
                                end
                                else begin
                                  let x0_v = Slice.Int_list.elem v_lons x_lo in
                                  let y0_v = Slice.Int_list.elem v_lats y_lo in
                                  if not (fits_i32 x0_v && fits_i32 y0_v) then
                                    invalid_arg
                                      "Chunk_build: coord out of int32 range";
                                  i32_set s_ixs v0 x0_v;
                                  i32_set s_iys v0 y0_v;
                                  let x0 = ref x0_v
                                  and y0 = ref y0_v
                                  and x1 = ref x0_v
                                  and y1 = ref y0_v in
                                  for j = 1 to nv - 1 do
                                    let x =
                                      Slice.Int_list.elem v_lons (x_lo + j)
                                    in
                                    let y =
                                      Slice.Int_list.elem v_lats (y_lo + j)
                                    in
                                    if not (fits_i32 x && fits_i32 y) then
                                      invalid_arg
                                        "Chunk_build: coord out of int32 range";
                                    i32_set s_ixs (v0 + j) x;
                                    i32_set s_iys (v0 + j) y;
                                    if x < !x0 then x0 := x;
                                    if x > !x1 then x1 := x;
                                    if y < !y0 then y0 := y;
                                    if y > !y1 then y1 := y
                                  done;
                                  Array.unsafe_set s_bx0 k (float !x0);
                                  Array.unsafe_set s_by0 k (float !y0);
                                  Array.unsafe_set s_bx1 k (float !x1);
                                  Array.unsafe_set s_by1 k (float !y1)
                                end;
                                let p0 = i32_get sm (o_poff + k) in
                                let p_len = i32_get sm (o_poff + k + 1) - p0 in
                                let p_lo = Slice.Int_list.row_start v_parts i in
                                for j = 0 to p_len - 1 do
                                  i32_set s_parts (p0 + j)
                                    (Slice.Int_list.elem v_parts (p_lo + j))
                                done;
                                let cls = i32_get sm (o_cls + k) in
                                let closed =
                                  i32_get sm (o_flags + k) land 1 <> 0
                                in
                                i32_set sm (o_pts + k)
                                  (point_layout_sub_i32 ~cls ~closed s_parts p0
                                     (p_len - 1))
                              done
                            end;
                            let s_tris =
                              if not !has_any_fill then begin
                                for k = 1 to len do
                                  i32_set sm (o_toff + k) 0
                                done;
                                sb.sb_tris
                              end
                              else begin
                                let need_t = max 64 (3 * !v_tot) in
                                let t_buf =
                                  ensure_i32_cap sb.sb_tris need_t 32768
                                in
                                sb.sb_tris <- t_buf;
                                let tris_out = ref t_buf in
                                let tris_len = ref 0 in
                                let fb_a = sb.sb_fb in
                                Fun.protect
                                  ~finally:(fun () -> sb.sb_tris <- !tris_out)
                                  (fun () ->
                                    let t0_time = Unix.gettimeofday () in
                                    for k = 0 to len - 1 do
                                      let cls = i32_get sm (o_cls + k) in
                                      let closed =
                                        i32_get sm (o_flags + k) land 1 <> 0
                                      in
                                      if closed && Style.has_fill cls then begin
                                        let i = lo + k in
                                        let fb_lo =
                                          Slice.Int_list.row_start v_fb i
                                        and fb_hi =
                                          Slice.Int_list.row_end v_fb i
                                        in
                                        let fb_len = fb_hi - fb_lo in
                                        acc.fills.filled.(cls) <-
                                          acc.fills.filled.(cls) + 1;
                                        if fb_len > 0 then begin
                                          Bytes.unsafe_set fb_a k '\001';
                                          acc.fills.fallback.(cls) <-
                                            acc.fills.fallback.(cls) + 1;
                                          let base = !tris_len in
                                          let need = base + fb_len in
                                          if
                                            need > Bigarray.Array1.dim !tris_out
                                          then
                                            tris_out :=
                                              grow_i32_buf !tris_out base need;
                                          let d = !tris_out in
                                          for j = 0 to fb_len - 1 do
                                            i32_set d (base + j)
                                              (Slice.Int_list.elem v_fb
                                                 (fb_lo + j))
                                          done;
                                          tris_len := need
                                        end
                                        else begin
                                          Bytes.unsafe_set fb_a k '\000';
                                          let v0 = i32_get sm (o_voff + k) in
                                          let nv =
                                            i32_get sm (o_voff + k + 1) - v0
                                          in
                                          let p0 = i32_get sm (o_poff + k) in
                                          let nr_len =
                                            i32_get sm (o_poff + k + 1) - p0
                                          in
                                          Build.triangles_sub_i32_into
                                            ~lons:s_ixs ~lats:s_iys ~v_off:v0
                                            ~nv ~rings:s_parts ~r_off:p0 ~nr_len
                                            ~polys:v_polys ~poly_row:i
                                            ~out:tris_out ~out_len:tris_len
                                        end
                                      end;
                                      i32_set sm (o_toff + k + 1) !tris_len
                                    done;
                                    let t1_time = Unix.gettimeofday () in
                                    acc.ns <-
                                      acc.ns
                                      + int_of_float
                                          ((t1_time -. t0_time) *. 1e9);
                                    let tris_arr = !tris_out in
                                    let check_out = acc.check_out in
                                    let w_tris = ref 0
                                    and any_dropped = ref false in
                                    for k = 0 to len - 1 do
                                      let t0 = i32_get sm (o_toff + k) in
                                      let t1 = i32_get sm (o_toff + k + 1) in
                                      let cls = i32_get sm (o_cls + k) in
                                      let closed =
                                        i32_get sm (o_flags + k) land 1 <> 0
                                      in
                                      if closed && Style.has_fill cls then begin
                                        let v0 = i32_get sm (o_voff + k) in
                                        let zero =
                                          if check_fills then
                                            check_fill_sub_i32 acc.fills
                                              check_out
                                              ~fallback:
                                                (Char.code
                                                   (Bytes.unsafe_get fb_a k)
                                                <> 0)
                                              ~cls s_ixs s_iys v0 s_parts
                                              (i32_get sm (o_poff + k))
                                              v_polys (lo + k) tris_arr t0 t1
                                          else
                                            count_zero_area_sub_i32 s_ixs s_iys
                                              v0 tris_arr t0 t1
                                        in
                                        if zero > 0 then begin
                                          any_dropped := true;
                                          i32_set sm (o_toff + k) !w_tris;
                                          w_tris :=
                                            compact_non_zero_tris_i32 s_ixs
                                              s_iys v0 tris_arr t0 t1 !w_tris
                                        end
                                        else if !any_dropped then begin
                                          i32_set sm (o_toff + k) !w_tris;
                                          let cnt = t1 - t0 in
                                          if cnt > 0 then
                                            Engine_buffer.unsafe_blit_i32
                                              tris_arr t0 tris_arr !w_tris cnt;
                                          w_tris := !w_tris + cnt
                                        end
                                        else w_tris := t1
                                      end
                                      else if !any_dropped then
                                        i32_set sm (o_toff + k) !w_tris
                                    done;
                                    if !any_dropped then
                                      i32_set sm (o_toff + len) !w_tris;
                                    acc.oracle_ns <-
                                      acc.oracle_ns
                                      + int_of_float
                                          ((Unix.gettimeofday () -. t1_time)
                                          *. 1e9);
                                    tris_arr)
                              end
                            in
                            let slice : v3_slice =
                              {
                                s_stride = ss;
                                s_meta = sm;
                                s_id;
                                s_ixs;
                                s_iys;
                                s_parts;
                                s_tris;
                              }
                            in
                            let run_start = ref 0 in
                            for k = 0 to len - 1 do
                              let a0 = Array.unsafe_get s_bx0 k
                              and b0 = Array.unsafe_get s_by0 k
                              and a1 = Array.unsafe_get s_bx1 k
                              and b1 = Array.unsafe_get s_by1 k in
                              if !seg_row = cuts.(!next_cut) then begin
                                if k > !run_start then
                                  append_slice_run chunk_buf slice !run_start k;
                                flush_chunk ();
                                run_start := k;
                                incr next_cut
                              end;
                              incr seg_row;
                              if !p_nf = 0 then begin
                                p_bx0 := a0;
                                p_by0 := b0;
                                p_bx1 := a1;
                                p_by1 := b1
                              end
                              else begin
                                p_bx0 := fmin !p_bx0 a0;
                                p_by0 := fmin !p_by0 b0;
                                p_bx1 := fmax !p_bx1 a1;
                                p_by1 := fmax !p_by1 b1
                              end;
                              p_nf := !p_nf + 1
                            done;
                            if len > !run_start then
                              append_slice_run chunk_buf slice !run_start len
                          done)
                        seg;
                      flush_chunk ();
                      (List.rev !out_chunks, seg_jump_cuts, cs))
                in
                let commit_segment (chunks, seg_jc, (cs : coded_stats)) =
                  jump_cuts := !jump_cuts + seg_jc;
                  coded_stats.coded <- coded_stats.coded + cs.coded;
                  Array.iteri
                    (fun i n ->
                      coded_stats.explicit.(i) <- coded_stats.explicit.(i) + n)
                    cs.explicit;
                  let io_items = ref [] and io_sz = ref 0 in
                  List.iter
                    (fun ( (np, nf, ntri, coded),
                           bytes,
                           prefix,
                           box,
                           (hash, tail_hash) ) ->
                      let len = Bytes.length bytes in
                      let pad = ((!offset + 63) / 64 * 64) - !offset in
                      offset := !offset + pad;
                      io_items := (pad, bytes) :: !io_items;
                      io_sz := !io_sz + pad + len;
                      Grow.add entries
                        (Some
                           {
                             Map_manifest.offset = float !offset;
                             length = len;
                             prefix;
                             box;
                             features = nf;
                             points = np;
                             hash;
                             tail_hash;
                           });
                      offset := !offset + len;
                      sizes := len :: !sizes;
                      n_features := !n_features + nf;
                      n_points := !n_points + np;
                      n_tri := !n_tri + ntri;
                      b_coded := !b_coded + coded;
                      b_points := !b_points + (8 * np);
                      b_feat := !b_feat + (16 * nf))
                    chunks;
                  Chunk_writer.write_batch writer (List.rev !io_items) !io_sz
                in
                let seg_in_flight = Queue.create () in
                let max_in_flight_segs =
                  let base = max 4 (3 * n_workers) in
                  match Config.memory_budget () with
                  | Some m -> min base (max (n_workers + 1) (m / (16 lsl 20)))
                  | None -> base
                in
                let drain_segs k =
                  while Queue.length seg_in_flight > k do
                    commit_segment
                      (Engine_pool.Pool.await (Queue.pop seg_in_flight))
                  done
                in
                let run_segment seg =
                  if n_workers <= 1 then commit_segment (process_segment_v3 seg)
                  else begin
                    Queue.push
                      (Engine_pool.Pool.async (fun () -> process_segment_v3 seg))
                      seg_in_flight;
                    drain_segs max_in_flight_segs
                  end
                in
                (* The runs of rows (batch, first, length) in no segment yet. *)
                let waiting = Queue.create () in
                let take_rows rows =
                  let rec go rows acc =
                    if rows = 0 then List.rev acc
                    else
                      let b, lo, len = Queue.peek waiting in
                      if !lo + rows < len then begin
                        let first = !lo in
                        lo := first + rows;
                        List.rev ((b, first, rows) :: acc)
                      end
                      else begin
                        ignore (Queue.pop waiting);
                        go (rows - (len - !lo)) ((b, !lo, len - !lo) :: acc)
                      end
                  in
                  go rows []
                in
                let segments =
                  Content_cuts.create
                    ~low:(seg_vert_limit * 5 / 8)
                    ~high:seg_vert_limit
                    (fun ~rows ~jump:_ _ -> run_segment (take_rows rows))
                in
                Fun.protect
                  ~finally:(fun () ->
                    while not (Queue.is_empty seg_in_flight) do
                      let p = Queue.pop seg_in_flight in
                      try ignore (Engine_pool.Pool.await p) with _ -> ()
                    done)
                  (fun () ->
                    Q.iter_batches
                      (fun b ->
                        mark_chunk_start ();
                        let n = Batch.length b in
                        if n > 0 then begin
                          let v_lons =
                            Slice.Int_list.of_slice (Batch.column b T.lons)
                          and v_id =
                            Slice.Int.of_slice (Batch.column b T.osm_id)
                          and v_piece =
                            Slice.Int.of_slice (Batch.column b T.piece)
                          and osm_type =
                            hash_type_codes
                              (Slice.String_codes.of_slice
                                 (Batch.column b T.osm_type))
                          in
                          Queue.push (b, ref 0, n) waiting;
                          for i = 0 to n - 1 do
                            Content_cuts.add segments
                              ~size:
                                (Slice.Int_list.row_end v_lons i
                                - Slice.Int_list.row_start v_lons i
                                + 4)
                              ~points:0
                              ~hash:
                                (Content_cuts.row_hash ~osm_type:(osm_type i)
                                   ~id:(Slice.Int.get v_id i)
                                   ~piece:(Slice.Int.get v_piece i))
                              ()
                          done
                        end)
                      tier_source;
                    Content_cuts.finish segments;
                    drain_segs 0)
              end
              else begin
                let emit () =
                  if match !pending with [] -> false | _ -> true then begin
                    let features = List.rev !pending in
                    let bounds = !pending_box in
                    Queue.push
                      (Engine_pool.Pool.async (fun () ->
                           let cs =
                             {
                               coded = 0;
                               explicit =
                                 Array.make (List.length Tri_codec.failures) 0;
                             }
                           in
                           let chunk =
                             encode ~tier:index ~bounds ~coded_stats:cs features
                           in
                           let counts =
                             ( Map_chunk.points chunk,
                               Bigarray.Array1.dim chunk.Map_chunk.feat_point,
                               Map_chunk.triangle_count chunk,
                               String.length chunk.coded.topology
                               + String.length chunk.coded.bits )
                           in
                           let bytes =
                             Map_chunk.to_bytes_with ~blit:fast_blit_payload
                               chunk
                           in
                           let prefix = Bytes.length bytes in
                           let hashes =
                             let s = Bytes.unsafe_to_string bytes in
                             ( Map_digest.substring content_hash s ~pos:0
                                 ~len:prefix,
                               Map_manifest.empty_hash content_hash )
                           in
                           (counts, bytes, prefix, chunk.box, hashes, cs)))
                      in_flight;
                    drain_to (2 * Engine_pool.Pool.domains ());
                    pending := [];
                    pending_bytes := 0;
                    pending_points := 0
                  end
                in
                let dummy_feat =
                  {
                    cls = 0;
                    bucket = 0;
                    osm_type = Map_chunk.Way;
                    osm_id = 0;
                    piece = false;
                    closed = false;
                    xs = [||];
                    ys = [||];
                    parts = [||];
                    triangles = [||];
                    points = 0;
                  }
                in
                let consume_slice (feats, fbs, bx0s, by0s, bx1s, by1s) =
                  for k = 0 to Array.length feats - 1 do
                    let f = Array.unsafe_get feats k in
                    let fb = Array.unsafe_get fbs k in
                    let a0 = Array.unsafe_get bx0s k
                    and b0 = Array.unsafe_get by0s k
                    and a1 = Array.unsafe_get bx1s k
                    and b1 = Array.unsafe_get by1s k in
                    if match !pending with [] -> false | _ -> true then
                      begin if
                        !pending_bytes + fb > options.target_bytes
                        || !pending_points + f.points > Map_chunk.max_u16_points
                      then emit ()
                      else
                        let x0, y0, x1, y1 = !pending_box in
                        if jump_coords ~margin x0 y0 x1 y1 a0 b0 a1 b1 then begin
                          incr jump_cuts;
                          emit ()
                        end
                      end;
                    (pending_box :=
                       match !pending with
                       | [] -> (a0, b0, a1, b1)
                       | _ ->
                           let x0, y0, x1, y1 = !pending_box in
                           (fmin x0 a0, fmin y0 b0, fmax x1 a1, fmax y1 b1));
                    pending := f :: !pending;
                    pending_bytes := !pending_bytes + fb;
                    pending_points := !pending_points + f.points
                  done
                in
                with_slice_pipeline ~consume:consume_slice (fun push_slices ->
                    Q.iter_batches
                      (fun b ->
                        mark_chunk_start ();
                        let n = Batch.length b in
                        if n > 0 then begin
                          let c_cls = Batch.column b T.cls
                          and c_closed = Batch.column b T.closed in
                          let c_lons = Batch.column b T.lons
                          and c_lats = Batch.column b T.lats in
                          let c_parts = Batch.column b T.parts
                          and c_polys = Batch.column b T.polygons in
                          let c_fb = Batch.column b T.fallback in
                          let c_bucket = Batch.column b T.bucket
                          and c_type = Batch.column b T.osm_type in
                          let c_id = Batch.column b T.osm_id
                          and c_piece = Batch.column b T.piece in
                          let v_cls = Slice.Int.of_slice c_cls
                          and v_closed = Slice.Bool.of_slice c_closed
                          and v_bucket = Slice.Int.of_slice c_bucket
                          and v_id = Slice.Int.of_slice c_id
                          and v_piece = Slice.Int.of_slice c_piece in
                          let prepare_slice lo len =
                            let acc = tri_local timer in
                            let feats = Array.make len dummy_feat in
                            let fbs = Array.make len 0 in
                            let bx0s = Array.make len 0.
                            and by0s = Array.make len 0. in
                            let bx1s = Array.make len 0.
                            and by1s = Array.make len 0. in
                            let lons_a = Array.make len [||]
                            and lats_a = Array.make len [||] in
                            let parts_a = Array.make len [||]
                            and cls_a = Array.make len 0 in
                            let fill_a = Array.make len false
                            and fb_a = Array.make len false in
                            let tris_a = Array.make len [||] in
                            let polys_a =
                              if check_fills then Array.make len [||] else [||]
                            in
                            let has_any_fill = ref false in
                            for k = 0 to len - 1 do
                              let i = lo + k in
                              let cls = Slice.Int.get v_cls i
                              and closed = Slice.Bool.get v_closed i in
                              Array.unsafe_set cls_a k cls;
                              Array.unsafe_set lons_a k
                                (Slice.get_int_array c_lons i);
                              Array.unsafe_set lats_a k
                                (Slice.get_int_array c_lats i);
                              Array.unsafe_set parts_a k
                                (Slice.get_int_array c_parts i);
                              if closed && Style.has_fill cls then begin
                                Array.unsafe_set fill_a k true;
                                has_any_fill := true
                              end
                            done;
                            if !has_any_fill then begin
                              let t0 = Unix.gettimeofday () in
                              for k = 0 to len - 1 do
                                if Array.unsafe_get fill_a k then begin
                                  let i = lo + k in
                                  let cls = Array.unsafe_get cls_a k in
                                  let fallback = Slice.get_int_array c_fb i in
                                  let has_fb = Array.length fallback > 0 in
                                  Array.unsafe_set fb_a k has_fb;
                                  acc.fills.filled.(cls) <-
                                    acc.fills.filled.(cls) + 1;
                                  if has_fb then begin
                                    acc.fills.fallback.(cls) <-
                                      acc.fills.fallback.(cls) + 1;
                                    Array.unsafe_set tris_a k fallback;
                                    if check_fills then
                                      Array.unsafe_set polys_a k
                                        (Slice.get_int_array c_polys i)
                                  end
                                  else begin
                                    let polygons =
                                      Slice.get_int_array c_polys i
                                    in
                                    if check_fills then
                                      Array.unsafe_set polys_a k polygons;
                                    Array.unsafe_set tris_a k
                                      (Build.triangles_arrays
                                         (Array.unsafe_get lons_a k)
                                         (Array.unsafe_get lats_a k)
                                         (Array.unsafe_get parts_a k)
                                         polygons)
                                  end
                                end
                              done;
                              let t1 = Unix.gettimeofday () in
                              acc.ns <- acc.ns + int_of_float ((t1 -. t0) *. 1e9);
                              for k = 0 to len - 1 do
                                if Array.unsafe_get fill_a k then begin
                                  let r =
                                    if check_fills then
                                      check_fill_arrays acc.fills ~on_grid:false
                                        ~fallback:(Array.unsafe_get fb_a k)
                                        ~cls:(Array.unsafe_get cls_a k)
                                        (Array.unsafe_get lons_a k)
                                        (Array.unsafe_get lats_a k)
                                        (Array.unsafe_get parts_a k)
                                        (Array.unsafe_get polys_a k)
                                        (Array.unsafe_get tris_a k)
                                    else
                                      drop_zero_area_arrays ~on_grid:false
                                        (Array.unsafe_get lons_a k)
                                        (Array.unsafe_get lats_a k)
                                        (Array.unsafe_get tris_a k)
                                  in
                                  Array.unsafe_set tris_a k r
                                end
                              done;
                              acc.oracle_ns <-
                                acc.oracle_ns
                                + int_of_float
                                    ((Unix.gettimeofday () -. t1) *. 1e9)
                            end;
                            for k = 0 to len - 1 do
                              let i = lo + k in
                              let cls = Array.unsafe_get cls_a k
                              and closed = Slice.Bool.get v_closed i in
                              let lons = Array.unsafe_get lons_a k
                              and lats = Array.unsafe_get lats_a k in
                              let parts = Array.unsafe_get parts_a k
                              and triangles = Array.unsafe_get tris_a k in
                              let xs, ys, (a0, b0, a1, b1) =
                                project_and_box ~format_v3:false frame lons lats
                              in
                              let f =
                                {
                                  cls;
                                  bucket = Slice.Int.get v_bucket i;
                                  osm_type = osm_type (Slice.get c_type i);
                                  osm_id = Slice.Int.get v_id i;
                                  piece = Slice.Int.get v_piece i > 0;
                                  closed;
                                  xs;
                                  ys;
                                  parts;
                                  triangles;
                                  points = point_layout ~cls ~closed parts;
                                }
                              in
                              Array.unsafe_set feats k f;
                              Array.unsafe_set fbs k (feature_bytes f);
                              Array.unsafe_set bx0s k a0;
                              Array.unsafe_set by0s k b0;
                              Array.unsafe_set bx1s k a1;
                              Array.unsafe_set by1s k b1
                            done;
                            (feats, fbs, bx0s, by0s, bx1s, by1s)
                          in
                          let v_lons = Slice.Int_list.of_slice c_lons in
                          let row_weight i =
                            let nv =
                              Slice.Int_list.row_end v_lons i
                              - Slice.Int_list.row_start v_lons i
                            in
                            if Slice.Bool.get v_closed i then 16 + (nv lsl 1)
                            else 16 + nv
                          in
                          push_slices ~n ~row_weight ~prepare:prepare_slice
                        end)
                      tier_source);
                emit ()
              end;
              drain_to 0;
              mark_chunk_start ();
              let tstats = finish_tstats () in
              let c1 = !c1_ref and w1 = !w1_ref in
              if options.drop_intermediate then release_tier_table ();
              drop_if (Printf.sprintf "render/tier%d" index);
              if index = last_tier - 1 then drop_coarse_polygons ();
              if options.join_lines then begin
                let more_with pred =
                  let found = ref false in
                  for j = index + 1 to Array.length options.tiers - 1 do
                    if pred options.tiers.(j) then found := true
                  done;
                  !found
                in
                if
                  undirected
                  && not (more_with (fun t -> not (Tiers.directed t)))
                then begin
                  if options.drop_intermediate then
                    Option.iter Table.release coarse_lines;
                  drop_if "render/lines_undirected";
                  drop_if "render/line_chains_undirected"
                end;
                if directed && not (more_with Tiers.directed) then begin
                  if options.drop_intermediate then
                    Option.iter Table.release lines;
                  drop_if "render/lines";
                  drop_if "render/line_chains"
                end
              end;
              let count = Grow.length entries - first in
              let all = Grow.to_array entries in
              let boxes =
                Array.init count (fun i ->
                    (Option.get all.(first + i)).Map_manifest.box)
              in
              nodes :=
                Map_manifest.levels ~fanout:options.fanout boxes :: !nodes;
              tiers :=
                {
                  Map_manifest.min_zoom = tr.min_zoom;
                  max_zoom = tr.max_zoom;
                  tolerance_m = Tiers.tolerance_m tr;
                  (* Format v3: the side of its square cells on the grid (Tiers.grid_cell). *)
                  grid_m =
                    (match grid with
                    | Some g -> float (Tiers.grid_cell g tr) *. g.quantum
                    | None -> Tiers.grid_m tr);
                  chunk_first = first;
                  chunk_count = count;
                }
                :: !tiers;
              let sizes = Array.of_list !sizes in
              Array.sort Int.compare sizes;
              stats :=
                {
                  tier = tstats;
                  chunks = count;
                  jump_cuts = !jump_cuts;
                  bytes = Array.fold_left ( + ) 0 sizes;
                  chunk_sizes = sizes;
                  features = !n_features;
                  points = !n_points;
                  triangles = !n_tri;
                  point_bytes = !b_points;
                  feature_bytes = !b_feat;
                  coded_bytes = !b_coded;
                  coded_features = coded_stats.coded;
                  explicit_features =
                    List.mapi
                      (fun i f -> (f, coded_stats.explicit.(i)))
                      Tri_codec.failures;
                  tier_seconds = c1 -. c0;
                  chunk_seconds = Sys.time () -. c1;
                  chunk_wall_seconds = Unix.gettimeofday () -. w1;
                  triangulation_seconds = float (tri_total_ns timer) *. 1e-9;
                  oracle_seconds = float (oracle_total_ns timer) *. 1e-9;
                  fills = tri_fills timer;
                }
                :: !stats)
            options.tiers);
      (* The labels: their sources once, then per tier its label chunks, after every
     geometry chunk. *)
      let c0 = Sys.time () in
      (* The points of interest (format 3): their own label sets, of the last tier. *)
      if options.pois && not options.format_v3 then
        invalid_arg "Chunk_build: points of interest need format v3";
      (* Points of interest are labels: none without labels. *)
      let options = { options with pois = options.pois && options.labels } in
      let last = Array.length options.tiers - 1 in
      (* With points of interest, the house numbers are in the second pass (December 15,
     2026): in the label set of their zoom, not in the last tier's own label chunks. *)
      let housenumber_cls = Label_style.index "housenumber" in
      let hn_min_zoom = Label_style.classes.(housenumber_cls).min_zoom in
      let hn = E.(Labels.Label.cls = int housenumber_cls) in
      let not_hn = E.(Labels.Label.cls <> int housenumber_cls) in
      let label_sources, label_tables, labels_tables_to_release, hn_table_opt =
        if options.labels then
          if options.drop_intermediate && options.pois then begin
            let coarse_max_zoom = 12.5 in
            let (t_coarse, t_main, t_hn), s =
              Labels.materialize_split ~keep_cache:true ~coarse_max_zoom db
                tables
            in
            drop_if "render/label_ways";
            drop_if "render/label_chains";
            drop_if "render/label_ref_ways";
            drop_if "render/label_ref_chains";
            let tbls =
              Array.mapi
                (fun index tr ->
                  let path = Printf.sprintf "render/labels%d" index in
                  let src =
                    if tr.Tiers.max_zoom +. Labels.margin <=. coarse_max_zoom
                    then t_coarse
                    else t_main
                  in
                  let q = Labels.query src tr in
                  (Some q, None, path))
                options.tiers
            in
            (Some s, tbls, [ t_coarse; t_main; t_hn ], Some (t_hn, E.bool true))
          end
          else begin
            let table, s =
              Labels.materialize ~sort:false
                ~keep_cache:(options.pois || keep_caches)
                db tables
            in
            drop_if "render/label_ways";
            drop_if "render/label_chains";
            drop_if "render/label_ref_ways";
            drop_if "render/label_ref_chains";
            let tbls =
              Array.mapi
                (fun index tr ->
                  let exclude_hn =
                    (options.pois && index = last)
                    || tr.Tiers.max_zoom +. Labels.margin <=. hn_min_zoom
                  in
                  let path = Printf.sprintf "render/labels%d" index in
                  if options.drop_intermediate then
                    let q =
                      if exclude_hn then Labels.query ~where:not_hn table tr
                      else Labels.query table tr
                    in
                    (Some q, None, path)
                  else
                    let t =
                      if exclude_hn then
                        Labels.build ~where:not_hn db table ~index tr
                      else Labels.build db table ~index tr
                    in
                    (Some (Q.scan t), Some t, path))
                options.tiers
            in
            (Some s, tbls, [ table ], Some (table, hn))
          end
        else
          (None, Array.map (fun _ -> (None, None, "")) options.tiers, [], None)
      in
      Build.clear_routes ();
      (* The tiers before the last at whose zooms landmarks show. *)
      let landmark_tiers =
        List.init last Fun.id
        |> List.filter (fun k ->
            options.tiers.(k).Tiers.max_zoom >. Poi_style.first_landmark_zoom)
        |> Array.of_list
      in
      let poi_sources, poi_tables, pois_tables =
        if options.labels && options.pois then
          begin if options.drop_intermediate then begin
            let (t_set0, t_set1, t_lm_raw, t_early), s =
              Pois.materialize_split db tables
            in
            let landmarks = Pois.landmarks db t_lm_raw in
            Table.release t_lm_raw;
            drop_if "render/pois_lm_raw";
            if not keep_caches then begin
              Build.clear_polygon_classes ();
              Build.clear_point_flags ()
            end;
            let hn_set =
              Poi_style.set_of_zoom
                Label_style.classes.(housenumber_cls).min_zoom
            in
            let tbls =
              Array.init Poi_style.set_count (fun set ->
                  let lo, hi = Poi_style.set_bounds set in
                  let path = Printf.sprintf "render/poi_labels%d" set in
                  let also =
                    match hn_table_opt with
                    | Some pair when set = hn_set -> [ pair ]
                    | _ -> []
                  in
                  let where =
                    E.(
                      Labels.Label.min_zoom >= float lo
                      && Labels.Label.min_zoom < float hi)
                  in
                  let table, also =
                    if set = 0 then (landmarks, (t_set0, E.bool true) :: also)
                    else (t_set1, also)
                  in
                  ( Some (Labels.query ~where ~also table options.tiers.(last)),
                    None,
                    path ))
            in
            let early =
              Array.mapi
                (fun i tier ->
                  let tr = options.tiers.(tier) in
                  let path =
                    Printf.sprintf "render/poi_labels%d"
                      (Poi_style.set_count + i)
                  in
                  let from = tr.Tiers.max_zoom +. Labels.margin in
                  let early =
                    if tier = last - 1 then
                      [
                        (t_early, E.bool true);
                        (landmarks, E.(Labels.Label.min_zoom >= float from));
                      ]
                    else []
                  in
                  (Some (Labels.query ~early landmarks tr), None, path))
                landmark_tiers
            in
            ( Some s,
              Array.append tbls early,
              [ t_set0; t_set1; t_early; landmarks ] )
          end
          else begin
            let table, s = Pois.materialize ~sort:false db tables in
            let landmarks = Pois.landmarks db table in
            if not keep_caches then begin
              Build.clear_polygon_classes ();
              Build.clear_point_flags ()
            end;
            let hn_set =
              Poi_style.set_of_zoom
                Label_style.classes.(housenumber_cls).min_zoom
            in
            let tbls =
              Array.init Poi_style.set_count (fun set ->
                  let lo, hi = Poi_style.set_bounds set in
                  let path = Printf.sprintf "render/poi_labels%d" set in
                  let also =
                    match hn_table_opt with
                    | Some pair when set = hn_set -> [ pair ]
                    | _ -> []
                  in
                  let where =
                    E.(
                      Labels.Label.min_zoom >= float lo
                      && Labels.Label.min_zoom < float hi)
                  in
                  (* The landmarks (all in set 0) from their own table, with their
                     zooms. *)
                  let table, also =
                    if set = 0 then
                      (landmarks, (table, E.not Pois.landmark_expr) :: also)
                    else (table, also)
                  in
                  let t =
                    Labels.build ~path ~where ~also db table ~index:last
                      options.tiers.(last)
                  in
                  (Some (Q.scan t), Some t, path))
            in
            let early =
              Array.mapi
                (fun i tier ->
                  let tr = options.tiers.(tier) in
                  let path =
                    Printf.sprintf "render/poi_labels%d"
                      (Poi_style.set_count + i)
                  in
                  let from = tr.Tiers.max_zoom +. Labels.margin in
                  let early =
                    (* All the passes too: in Outdoor from zoom 13. *)
                    if tier = last - 1 then
                      [
                        (table, Pois.early_expr);
                        (landmarks, E.(Labels.Label.min_zoom >= float from));
                      ]
                    else []
                  in
                  let t =
                    Labels.build ~path ~early db landmarks ~index:tier tr
                  in
                  (Some (Q.scan t), Some t, path))
                landmark_tiers
            in
            (Some s, Array.append tbls early, [ table; landmarks ])
          end
          end
        else begin
          if not keep_caches then begin
            Build.clear_polygon_classes ();
            Build.clear_point_flags ()
          end;
          (None, [||], [])
        end
      in
      let label_classes =
        let base =
          if options.pois then
            Array.append (Label_style.styles ()) (Poi_style.styles ())
          else Label_style.styles ()
        in
        if options.format_v3 then base
        else Array.map Map_labels.plain_style base
      in
      let extras =
        if not options.pois then Map_manifest.no_extras
        else
          let icons, poi_class_icons = Poi_style.manifest_icons () in
          {
            Map_manifest.sets =
              Array.init
                (Poi_style.set_count + Array.length landmark_tiers)
                (fun set ->
                  {
                    Map_manifest.set_tier =
                      (if set < Poi_style.set_count then last
                       else landmark_tiers.(set - Poi_style.set_count));
                    set_min_zoom = Poi_style.set_load_zoom set;
                    set_chunk_bytes = options.poi_label_bytes;
                  });
            icons;
            class_icon =
              Array.append (Array.make Label_style.count (-1)) poi_class_icons;
            class_pass =
              Array.append
                (Array.init Label_style.count (fun c ->
                     if c = housenumber_cls then 1 else 0))
                (Array.make Poi_style.count 1);
            icons_file = "";
          }
      in
      let icons = if options.pois then Some extras.class_icon else None in
      options_ref := options;
      label_sources_ref := label_sources;
      poi_sources_ref := poi_sources;
      label_classes_ref := label_classes;
      extras_ref := extras;
      Fun.protect
        ~finally:(fun () ->
          if options.drop_intermediate then begin
            List.iter Table.release pois_tables;
            List.iter Table.release labels_tables_to_release
          end;
          drop_if "render/pois";
          drop_if "render/pois_set0";
          drop_if "render/pois_set1";
          drop_if "render/pois_lm_raw";
          drop_if "render/pois_early";
          drop_if Pois.landmarks_path;
          drop_if "render/labels";
          drop_if "render/labels_coarse";
          drop_if "render/labels_main";
          drop_if "render/labels_hn")
        (fun () ->
          let n_label_classes = Array.length label_classes in
          let hash_bytes bytes =
            Map_digest.digest content_hash (Bytes.unsafe_to_string bytes)
          in
          let dummy_pending_label =
            {
              label = dummy_label;
              px = 0.;
              py = 0.;
              lxs = empty_floats;
              lys = empty_floats;
            }
          in
          let all_label_jobs =
            Array.append
              (Array.mapi
                 (fun index (q, table, path) ->
                   (index, q, table, options.label_bytes, None, path))
                 label_tables)
              (Array.mapi
                 (fun set (q, table, path) ->
                   ( (if set < Poi_style.set_count then last
                      else landmark_tiers.(set - Poi_style.set_count)),
                     q,
                     table,
                     options.poi_label_bytes,
                     Some options.poi_label_bytes,
                     path ))
                 poi_tables)
          in
          let commit_label_tier ~first ~n_labels ~n_points ~n_bytes ~n_text
              ~label_jump_cuts ~merge ~n_pieces ~merge_jumps ~fallbacks ~cuts
              ~table_opt ~path =
            if options.drop_intermediate then
              Option.iter Table.release table_opt;
            if not (String.equal path "") then drop_if path;
            let count = Grow.length entries - first in
            let all = Grow.to_array entries in
            let boxes =
              Array.init count (fun i ->
                  (Option.get all.(first + i)).Map_manifest.box)
            in
            label_nodes :=
              Map_manifest.levels ~fanout:options.fanout boxes :: !label_nodes;
            label_tiers :=
              { Map_manifest.label_first = first; label_count = count }
              :: !label_tiers;
            label_stats :=
              {
                labels = n_labels;
                label_points = n_points;
                label_chunks = count;
                label_chunk_bytes = n_bytes;
                text_bytes = n_text;
                label_jump_cuts;
                label_target = Option.value merge ~default:0;
                label_pieces = n_pieces;
                label_merge_jumps = merge_jumps;
                label_fallbacks = fallbacks;
                label_cuts = Array.of_list (List.rev cuts);
              }
              :: !label_stats
          in
          let run_label_tier ~emit_chunk
              (tier_index, query_opt, _table_opt, target, merge, _path) =
            let label_jump_cuts = ref 0 in
            let label_jumps = options.format_v3 in
            let margin =
              jump_margin ~format_v3:false ~index:tier_index
                options.tiers.(tier_index)
            in
            let n_pieces = ref 0
            and merge_jumps = ref 0
            and fallbacks = ref 0 in
            let cuts = ref [] in
            let label_in_flight = Queue.create () in
            let encode_pieces ~need_hash pieces =
              let meta, bytes =
                if options.format_v3 then
                  let meta, s =
                    encode_labels_v2_pieces ~classes:n_label_classes ?icons
                      ~tier:tier_index ~quantum:(v3_quantum tier_index) pieces
                  in
                  (meta, Bytes.unsafe_of_string s)
                else
                  let items =
                    match pieces with [ xs ] -> xs | _ -> List.concat pieces
                  in
                  let chunk = encode_labels ~tier:tier_index items in
                  Map_labels.check ~classes:n_label_classes ?icons chunk;
                  ( label_meta_of_chunk chunk,
                    Map_labels.to_bytes_with ~blit:fast_blit_payload chunk )
              in
              let hash = if need_hash then hash_bytes bytes else "" in
              (meta, bytes, hash)
            in
            let encode ~need_hash items = encode_pieces ~need_hash [ items ] in
            let out_q = Queue.create () in
            let l_workers = max 1 (Engine_pool.Pool.domains ()) in
            let max_out_q = max 16 (4 * l_workers) in
            let max_label_q =
              if Option.is_some merge then max 64 (8 * l_workers)
              else max 16 (4 * l_workers)
            in
            let drain_out k =
              while Queue.length out_q > k do
                List.iter
                  (fun (w, cut) ->
                    emit_chunk w;
                    if cut.fallback then incr fallbacks;
                    cuts := cut :: !cuts)
                  (Engine_pool.Pool.await (Queue.pop out_q))
              done
            in
            (* Label sets: the pieces in no chunk yet, merged into chunks cut between two
               pieces as the pieces are between two labels. *)
            let group = Queue.create () in
            let merge_pieces limit ~rows:n ~jump:barrier box =
              let box = Array.copy box in
              let ps = List.init n (fun _ -> Queue.pop group) in
              let length p =
                let _, b, _, _ = p.written in
                Bytes.length b
              in
              let next =
                match Queue.peek_opt group with Some p -> length p | None -> 0
              in
              if barrier then incr merge_jumps;
              let cut =
                {
                  pieces = n;
                  piece_bytes = List.fold_left (fun a p -> a + length p) 0 ps;
                  next_piece_bytes = next;
                  barrier;
                  fallback = false;
                }
              in
              let with_hash (meta, b, pbox, h) =
                (meta, b, pbox, if String.length h = 0 then hash_bytes b else h)
              in
              let alone () =
                List.map
                  (fun p ->
                    ( with_hash p.written,
                      {
                        pieces = 1;
                        piece_bytes = length p;
                        next_piece_bytes = 0;
                        barrier = false;
                        fallback = true;
                      } ))
                  ps
              in
              Queue.push
                (Engine_pool.Pool.async (fun () ->
                     match ps with
                     | [ p ] -> [ (with_hash p.written, cut) ]
                     | _ ->
                         let meta, bytes, hash =
                           encode_pieces ~need_hash:true
                             (List.map (fun p -> p.items) ps)
                         in
                         if Bytes.length bytes <= merged_max limit then
                           [ ((meta, bytes, box, hash), cut) ]
                         else alone ()))
                out_q;
              drain_out max_out_q
            in
            let merger =
              Option.map
                (fun limit ->
                  let target = merge_target limit in
                  Content_cuts.create
                    ?margin:(if label_jumps then Some margin else None)
                    ~low:(Content_cuts.low_of target)
                    ~high:(Content_cuts.high_of target)
                    (merge_pieces limit))
                merge
            in
            let take piece =
              incr n_pieces;
              let _, bytes, box, _ = piece.written in
              match merger with
              | None -> emit_chunk piece.written
              | Some merger ->
                  Queue.push piece group;
                  Content_cuts.add merger ~near:piece.first_box ~box
                    ~size:(Bytes.length bytes) ~points:0 ~hash:piece.first_hash
                    ()
            in
            let drain_labels k =
              while Queue.length label_in_flight > k do
                take (Engine_pool.Pool.await (Queue.pop label_in_flight))
              done
            in
            (* A run of labels cut from the others: a piece, encoded. *)
            let emit items first_box box =
              match items with
              | [] -> ()
              | (first : pending_label) :: _ ->
                  let hash = label_hash first.label in
                  let need_hash = Option.is_none merge in
                  Queue.push
                    (Engine_pool.Pool.async (fun () ->
                         let meta, bytes, digest = encode ~need_hash items in
                         {
                           items = (if need_hash then [] else items);
                           written = (meta, bytes, box, digest);
                           first_box;
                           first_hash = hash;
                         }))
                    label_in_flight;
                  drain_labels max_label_q
            in
            let module L = Labels.Tier in
            let module T = Labels.Tier in
            Fun.protect
              ~finally:(fun () ->
                while not (Queue.is_empty label_in_flight) do
                  try
                    ignore (Engine_pool.Pool.await (Queue.pop label_in_flight))
                  with _ -> ()
                done;
                while not (Queue.is_empty out_q) do
                  try ignore (Engine_pool.Pool.await (Queue.pop out_q))
                  with _ -> ()
                done)
              (fun () ->
                let tr = options.tiers.(tier_index) in
                let reach_into = Labels.compile_reach_into tr in
                let prep_q = Queue.create () in
                (* The labels in no piece yet, the first first, each with its box:
                   [merger] needs that of the first label of each piece, and a cut
                   leaves labels waiting, the next piece's. *)
                let waiting = Queue.create () in
                let cutter =
                  (* Format 2 fills its chunks up to the size, as before. *)
                  let low, high =
                    if options.format_v3 then
                      (Content_cuts.low_of target, Content_cuts.high_of target)
                    else (target, target)
                  in
                  Content_cuts.create
                    ?margin:(if label_jumps then Some margin else None)
                    ~low ~high
                    (fun ~rows ~jump box ->
                      if jump then incr label_jump_cuts;
                      let first_box = snd (Queue.peek waiting) in
                      emit
                        (List.init rows (fun _ -> fst (Queue.pop waiting)))
                        first_box (Array.copy box))
                in
                let push_one l lb a0 b0 a1 b1 =
                  let box = [| a0; b0; a1; b1 |] in
                  Queue.push (l, box) waiting;
                  Content_cuts.add cutter ~box ~size:lb ~points:0
                    ~hash:(label_hash l.label) ()
                in
                let push_slice (ls, lbs, bx0s, by0s, bx1s, by1s) =
                  for k = 0 to Array.length ls - 1 do
                    push_one (Array.unsafe_get ls k) (Array.unsafe_get lbs k)
                      (Array.unsafe_get bx0s k) (Array.unsafe_get by0s k)
                      (Array.unsafe_get bx1s k) (Array.unsafe_get by1s k)
                  done
                in
                let drain_prep k =
                  while Queue.length prep_q > k do
                    push_slice (Engine_pool.Pool.await (Queue.pop prep_q))
                  done
                in
                Fun.protect
                  ~finally:(fun () ->
                    while not (Queue.is_empty prep_q) do
                      try ignore (Engine_pool.Pool.await (Queue.pop prep_q))
                      with _ -> ()
                    done)
                  (fun () ->
                    Option.iter
                      (fun q ->
                        q
                        |> Q.iter_batches (fun b ->
                            let n = Batch.length b in
                            if n > 0 then begin
                              let cls_v =
                                Slice.Int.of_slice (Batch.column b L.cls)
                              and priority_v =
                                Slice.Int.of_slice (Batch.column b L.priority)
                              and min_zoom_v =
                                Slice.Float.of_slice (Batch.column b L.min_zoom)
                              and max_zoom_v =
                                Slice.Float.of_slice (Batch.column b L.max_zoom)
                              and text_sc =
                                Slice.String_codes.of_slice
                                  (Batch.column b L.text)
                              and osm_type_v =
                                Slice.Int.of_slice (Batch.column b L.osm_type)
                              and osm_id_v =
                                Slice.Int.of_slice (Batch.column b L.osm_id)
                              and piece_v =
                                Slice.Int.of_slice (Batch.column b L.piece)
                              and lons_v =
                                Slice.Int_list.of_slice (Batch.column b T.lons)
                              and lats_v =
                                Slice.Int_list.of_slice (Batch.column b T.lats)
                              in
                              let prep_slice start len =
                                let ls = Array.make len dummy_pending_label in
                                let lbs = Array.make len 0 in
                                let bx0s = Array.create_float len
                                and by0s = Array.create_float len
                                and bx1s = Array.create_float len
                                and by1s = Array.create_float len in
                                for k = 0 to len - 1 do
                                  let row = start + k in
                                  let a = Slice.Int_list.row_start lons_v row
                                  and e = Slice.Int_list.row_end lons_v row
                                  and la =
                                    Slice.Int_list.row_start lats_v row
                                  in
                                  let np = e - a in
                                  let px, py, lxs, lys, lx0, ly0, lx1, ly1 =
                                    if np = 1 then begin
                                      let fx =
                                        Map_pack.x_of_lon frame
                                          (Slice.Int_list.elem lons_v a)
                                      and fy =
                                        Map_pack.y_of_lat frame
                                          (Slice.Int_list.elem lats_v la)
                                      in
                                      ( fx,
                                        fy,
                                        empty_floats,
                                        empty_floats,
                                        fx,
                                        fy,
                                        fx,
                                        fy )
                                    end
                                    else begin
                                      let xs = Array.create_float np
                                      and ys = Array.create_float np in
                                      let x0 = ref infinity
                                      and y0 = ref infinity
                                      and x1 = ref neg_infinity
                                      and y1 = ref neg_infinity in
                                      for i = 0 to np - 1 do
                                        let fx =
                                          Map_pack.x_of_lon frame
                                            (Slice.Int_list.elem lons_v (a + i))
                                        and fy =
                                          Map_pack.y_of_lat frame
                                            (Slice.Int_list.elem lats_v (la + i))
                                        in
                                        Array.unsafe_set xs i fx;
                                        Array.unsafe_set ys i fy;
                                        if fx <. !x0 then x0 := fx;
                                        if fx >. !x1 then x1 := fx;
                                        if fy <. !y0 then y0 := fy;
                                        if fy >. !y1 then y1 := fy
                                      done;
                                      (0., 0., xs, ys, !x0, !y0, !x1, !y1)
                                    end
                                  in
                                  let cls = Slice.Int.get cls_v row in
                                  let min_zoom =
                                    Slice.Float.get min_zoom_v row
                                  in
                                  let text =
                                    Slice.String_codes.get_string text_sc
                                      (Slice.String_codes.code text_sc row)
                                  in
                                  let l =
                                    {
                                      label =
                                        {
                                          Map_labels.cls;
                                          priority =
                                            Slice.Int.get priority_v row;
                                          min_zoom;
                                          max_zoom =
                                            Slice.Float.get max_zoom_v row;
                                          text;
                                          osm_type =
                                            Slice.Int.get osm_type_v row;
                                          id =
                                            float (Slice.Int.get osm_id_v row);
                                          piece = Slice.Int.get piece_v row;
                                          point_first = 0;
                                          point_count = 0;
                                        };
                                      px;
                                      py;
                                      lxs;
                                      lys;
                                    }
                                  in
                                  Array.unsafe_set ls k l;
                                  Array.unsafe_set lbs k (label_bytes l);
                                  reach_into ~cls ~min_zoom ~text ~lx0 ~ly0 ~lx1
                                    ~ly1 bx0s by0s bx1s by1s k
                                done;
                                (ls, lbs, bx0s, by0s, bx1s, by1s)
                              in
                              if l_workers <= 1 then push_slice (prep_slice 0 n)
                              else begin
                                let slice_sz =
                                  max 512 (min 2048 ((n / l_workers) + 1))
                                in
                                let lo = ref 0 in
                                while !lo < n do
                                  let start = !lo in
                                  let len = min slice_sz (n - start) in
                                  lo := start + len;
                                  Queue.push
                                    (Engine_pool.Pool.async (fun () ->
                                         prep_slice start len))
                                    prep_q;
                                  drain_prep (max 32 (min 256 (3 * l_workers)))
                                done
                              end
                            end))
                      query_opt;
                    drain_prep 0);
                Content_cuts.finish cutter;
                drain_labels 0;
                Option.iter Content_cuts.finish merger;
                drain_out 0);
            (!label_jump_cuts, !n_pieces, !merge_jumps, !fallbacks, !cuts)
          in
          let write_label_chunk n_labels n_points n_bytes n_text
              (meta, bytes, reach, hash) =
            let len = Bytes.length bytes in
            let pad = ((!offset + 63) / 64 * 64) - !offset in
            offset := !offset + pad;
            Chunk_writer.write_one writer ~pad bytes;
            let box =
              {
                Map_chunk.min_x = fmin meta.lbox.min_x reach.(0);
                min_y = fmin meta.lbox.min_y reach.(1);
                max_x = fmax meta.lbox.max_x reach.(2);
                max_y = fmax meta.lbox.max_y reach.(3);
              }
            in
            Grow.add entries
              (Some
                 {
                   Map_manifest.offset = float !offset;
                   length = len;
                   prefix = len;
                   box;
                   features = meta.n_labels;
                   points = meta.n_points;
                   hash;
                   tail_hash = Map_manifest.empty_hash content_hash;
                 });
            offset := !offset + len;
            n_labels := !n_labels + meta.n_labels;
            n_points := !n_points + meta.n_points;
            n_bytes := !n_bytes + len;
            n_text := !n_text + meta.n_text
          in
          let n_jobs = Array.length all_label_jobs in
          let n_coarse = max 0 (Array.length label_tables - 1) in
          let parallel_coarse =
            if
              options.drop_intermediate && options.pois
              && Engine_pool.Pool.domains () > 1
            then min n_coarse n_jobs
            else 0
          in
          if parallel_coarse > 1 then begin
            let promises =
              Array.init parallel_coarse (fun idx ->
                  let job = all_label_jobs.(idx) in
                  Engine_pool.Pool.async (fun () ->
                      let buf = ref [] in
                      let jc, np, mj, fb, cuts =
                        run_label_tier
                          ~emit_chunk:(fun w -> buf := w :: !buf)
                          job
                      in
                      (List.rev !buf, jc, np, mj, fb, cuts)))
            in
            for idx = 0 to parallel_coarse - 1 do
              let _, _, table_opt, _, merge, path = all_label_jobs.(idx) in
              let ( chunks,
                    label_jump_cuts,
                    n_pieces,
                    merge_jumps,
                    fallbacks,
                    cuts ) =
                Engine_pool.Pool.await promises.(idx)
              in
              let first = Grow.length entries in
              let n_labels = ref 0
              and n_points = ref 0
              and n_bytes = ref 0
              and n_text = ref 0 in
              List.iter
                (write_label_chunk n_labels n_points n_bytes n_text)
                chunks;
              commit_label_tier ~first ~n_labels:!n_labels ~n_points:!n_points
                ~n_bytes:!n_bytes ~n_text:!n_text ~label_jump_cuts ~merge
                ~n_pieces ~merge_jumps ~fallbacks ~cuts ~table_opt ~path
            done
          end;
          let start_idx = if parallel_coarse > 1 then parallel_coarse else 0 in
          for idx = start_idx to n_jobs - 1 do
            let ((_, _, table_opt, _, merge, path) as job) =
              all_label_jobs.(idx)
            in
            let first = Grow.length entries in
            let n_labels = ref 0
            and n_points = ref 0
            and n_bytes = ref 0
            and n_text = ref 0 in
            let label_jump_cuts, n_pieces, merge_jumps, fallbacks, cuts =
              run_label_tier
                ~emit_chunk:(write_label_chunk n_labels n_points n_bytes n_text)
                job
            in
            commit_label_tier ~first ~n_labels:!n_labels ~n_points:!n_points
              ~n_bytes:!n_bytes ~n_text:!n_text ~label_jump_cuts ~merge
              ~n_pieces ~merge_jumps ~fallbacks ~cuts ~table_opt ~path
          done);
      label_seconds_ref := Sys.time () -. c0;
      Chunk_writer.close writer);
  let options = !options_ref in
  let data_parts = Chunk_writer.cuts writer in
  if Option.is_some options.part_bytes then begin
    let rec remove_stale p =
      let path = Parts.part_url data p in
      if Sys.file_exists path then (
        Sys.remove path;
        remove_stale (p + 1))
    in
    remove_stale (Array.length data_parts + 1)
  end;
  let label_sources = !label_sources_ref
  and poi_sources = !poi_sources_ref
  and label_seconds = !label_seconds_ref
  and label_classes = !label_classes_ref
  and extras = !extras_ref in
  let m =
    {
      Map_manifest.frame;
      background = Style.background;
      classes = Array.map (fun (c : Style.style_class) -> c.name) Style.classes;
      layers = Layering.layers ~dashes:options.format_v3 ();
      buckets = Layering.buckets;
      layer_step = Layering.step;
      fanout = options.fanout;
      tiers = Array.of_list (List.rev !tiers);
      chunks = Array.map Option.get (Grow.to_array entries);
      nodes = Array.of_list (List.rev !nodes);
      label_classes;
      label_tiers = Array.of_list (List.rev !label_tiers);
      label_nodes = Array.of_list (List.rev !label_nodes);
      data = Filename.basename data;
      data_length = float !offset;
      data_parts;
      chunk_format =
        (if options.format_v3 then Map_chunk_v3.format else Map_chunk.version);
      content_hash;
      paging = Map_manifest.unpaged;
      extras;
    }
  in
  Map_manifest.check m;
  let m = write_manifest m ~manifest in
  ( m,
    {
      lines = line_stats;
      coarse_lines = coarse_line_stats;
      line_seconds;
      line_memory;
      tiers = Array.of_list (List.rev !stats);
      label_sources;
      label_seconds;
      label_tiers = Array.of_list (List.rev !label_stats);
      poi_sources;
    } )
