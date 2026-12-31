open Js_of_ocaml
open Map_format

type kind = Major | Minor | Rail
type polyline = { kind : kind; pts : float array }
type end_buf = { mutable e_data : float array; mutable e_len : int }

type chunk_data = {
  c_id : int;
  c_tier : int;
  c_box : Map_chunk.box;
  c_tunnels : polyline list;
  c_road_ends : float array;
  c_rail_ends : float array;
}

let from_zoom = 12.0
let rail_from_zoom = 13.0
let minor_from_zoom = 14.0

let vertex =
  {|#version 300 es
precision highp float;
uniform highp mat4 u_tilt;
layout(location = 0) in vec3 a_pos;    // dx_merc, dy_merc, h_abs (metres)
layout(location = 1) in vec3 a_other;  // other endpoint of segment
layout(location = 2) in vec4 a_side;   // (side {-1,+1}, core_hw_css, along_m, signed seg_len_m)
uniform vec2 u_centre;
uniform mat2 u_scale;
uniform float u_h0;
uniform vec2 u_half_px;                // half viewport in device pixels
uniform mediump float u_dpr;
uniform vec2 u_haze_d;                 // eye_d, 1 / haze_dist
out float v_across;                    // signed across distance, device pixels
out highp float v_along;
out float v_px_per_m;                  // device pixels per metre along segment
out float v_core_hw;
out float v_core_ink;
out mediump float v_haze;
void main() {
  vec2 p0 = u_scale * (a_pos.xy - u_centre);
  vec2 p1 = u_scale * (a_other.xy - u_centre);
  vec4 c0 = u_tilt * vec4(p0, a_pos.z - u_h0, 1.0);
  vec4 c1 = u_tilt * vec4(p1, a_other.z - u_h0, 1.0);
  float w_min = 0.02;
  if (c0.w <= w_min && c1.w <= w_min) {
    gl_Position = vec4(2.0, 2.0, 2.0, 1.0);
    v_across = 0.0; v_along = 0.0; v_px_per_m = 0.0;
    v_core_hw = 0.0; v_core_ink = 0.0; v_haze = 0.0;
    return;
  }
  float clip_f = 1.0;
  if (c0.w <= w_min) {
    clip_f = (c1.w - w_min) / max(1e-6, c1.w - c0.w);
    c0 = mix(c1, c0, clip_f);
  } else if (c1.w <= w_min) {
    clip_f = (c0.w - w_min) / max(1e-6, c0.w - c1.w);
    c1 = mix(c0, c1, clip_f);
  }
  vec2 s0 = (c0.xy / c0.w) * u_half_px;
  vec2 s1 = (c1.xy / c1.w) * u_half_px;
  vec2 d = s1 - s0;
  float slen = length(d);
  vec2 dir = slen > 1e-4 ? (d / slen) : vec2(1.0, 0.0);
  if (a_side.w < 0.0) dir = -dir;
  vec2 perp = vec2(-dir.y, dir.x);
  float true_hw = a_side.y * u_dpr;
  float core_hw = max(true_hw, 0.95);
  float core_ink = true_hw < core_hw ? pow(true_hw / core_hw, 0.8) : 1.0;
  float expand_hw = core_hw + 1.0;
  vec2 off_ndc = (perp * (a_side.x * expand_hw)) / u_half_px;
  gl_Position = vec4(c0.xy + off_ndc * c0.w, c0.z, c0.w);
  v_across = a_side.x * expand_hw;
  v_along = a_side.z;
  v_px_per_m = slen / max(0.01, abs(a_side.w) * clip_f);
  v_core_hw = core_hw;
  v_core_ink = core_ink;
  v_haze = 1.0 - exp(-pow(max(0.0, c0.w - u_haze_d.x) * u_haze_d.y, 1.3));
}
|}

let fragment =
  {|#version 300 es
precision mediump float;
in float v_across;
in highp float v_along;
in float v_px_per_m;
in float v_core_hw;
in float v_core_ink;
in float v_haze;
uniform vec4 u_col;
uniform mediump float u_dpr;
uniform highp float u_dash_step_m;
uniform vec3 u_haze;
out vec4 o;
void main() {
  float d_across = abs(v_across);
  float across_a = clamp(v_core_hw + 0.5 - d_across, 0.0, 1.0) * v_core_ink;
  // Perspective-stable power-of-2 dashed X-ray pattern: world-pinned along
  // the tunnel axis with smooth octave crossfade in the distance.
  float base_px = float(u_dash_step_m) * v_px_per_m;
  float oct_f = max(0.0, log2((13.0 * u_dpr) / max(1e-3, base_px)));
  float oct = floor(oct_f);
  float frac = oct_f - oct;
  highp float step_lo = u_dash_step_m * exp2(oct);
  highp float step_hi = step_lo * 2.0;
  highp float du_lo = abs(mod(v_along, step_lo) - 0.5 * step_lo);
  float hd_lo = 0.27 * float(step_lo) * v_px_per_m;
  float d_lo = clamp(hd_lo + 0.5 - float(du_lo) * v_px_per_m, 0.0, 1.0);
  highp float du_hi = abs(mod(v_along, step_hi) - 0.5 * step_hi);
  float hd_hi = 0.27 * float(step_hi) * v_px_per_m;
  float d_hi = clamp(hd_hi + 0.5 - float(du_hi) * v_px_per_m, 0.0, 1.0);
  float dash_a = mix(d_lo, d_hi, smoothstep(0.2, 0.8, frac));
  float a = across_a * dash_a * u_col.a;
  if (a <= 0.005) discard;
  vec3 c = mix(u_col.rgb, u_haze, v_haze * 0.7);
  o = vec4(c * a, a);
}
|}

type cache_key = {
  visible_ids : int list;
  ground_stamp : int;
  context_stamp : int;
  distant_ground_stamp : int;
  need_context : bool;
  need_distant_dem : bool;
}

(* A build in progress: the steps left, and what it is of. *)
type job = { mutable todo : (unit -> unit) list; key : unit -> cache_key }

type built_tunnel = {
  bt_min_x : float;
  bt_min_y : float;
  bt_max_x : float;
  bt_max_y : float;
  bt_xs : float array;
  bt_ys : float array;
  bt_zs : float array;
  bt_gs : float array;
  bt_dx : float array;
  bt_dy : float array;
}

(* The numbers held by the cells of a grid, in flat arrays: a table of lists keyed by
   pairs allocated tens of megabytes a build in Paris. The entries of a cell are
   found from the last added to the first. *)
type grid = {
  mutable heads : int array;
      (** By hash of the cell, the last entry added, or -1; a power of two. *)
  mutable mask : int;
  mutable next : int array;  (** The entry before of the same hash, or -1. *)
  mutable cell_x : int array;
  mutable cell_y : int array;
  mutable value : int array;
  mutable used : int;
}

let make_grid () =
  {
    heads = [||];
    mask = 0;
    next = [||];
    cell_x = [||];
    cell_y = [||];
    value = [||];
    used = 0;
  }

(* Empties [g], with room for [n] entries. *)
let clear_grid g n =
  let size = ref 16 in
  while !size < n do
    size := !size * 2
  done;
  if Array.length g.heads < !size then g.heads <- Array.make !size (-1)
  else Array.fill g.heads 0 !size (-1);
  g.mask <- !size - 1;
  if Array.length g.next < n then begin
    g.next <- Array.make n 0;
    g.cell_x <- Array.make n 0;
    g.cell_y <- Array.make n 0;
    g.value <- Array.make n 0
  end;
  g.used <- 0

let slot g cx cy = cx * 73856093 lxor (cy * 19349663) land g.mask

let add_cell g cx cy v =
  let e = g.used and h = slot g cx cy in
  g.next.(e) <- g.heads.(h);
  g.cell_x.(e) <- cx;
  g.cell_y.(e) <- cy;
  g.value.(e) <- v;
  g.heads.(h) <- e;
  g.used <- e + 1

(* The entry [e], or the first after it, of this cell; -1: none. *)
let rec in_cell g cx cy e =
  if e < 0 || (g.cell_x.(e) = cx && g.cell_y.(e) = cy) then e
  else in_cell g cx cy g.next.(e)

let first_in g cx cy = in_cell g cx cy g.heads.(slot g cx cy)
let next_in g cx cy e = in_cell g cx cy g.next.(e)

(* The centre line of a tunnel, cut in short segments. *)
type line = {
  l_xs : float array;
  l_ys : float array;
  l_ds : float array;  (** Distance from the start. *)
  l_orig : bool array;  (** Whether a point of the map. *)
  l_step_min : float;
  l_step_max : float;
      (** The longest segments asked for with which it is cut the same. *)
  l_len : float;
  l_dx : float array;
  l_dy : float array;
  l_min_x : float;
  l_min_y : float;
  l_max_x : float;
  l_max_y : float;
  l_boxes : float array Lazy.t;
      (** The boxes of each {!guide_block} segments: x0, y0, x1, y1. *)
  l_tol : float;
      (** The largest distance {!l_near} is for; what is found does not depend
          on it. *)
  l_near : grid Lazy.t;
      (** By cell of a grid of three times that, the segments within [l_tol] of
          some point there, in order: the tunnels of Paris are of a thousand
          points, each projected on such another. *)
}

type guide = {
  g_kind : kind;
  g_portals : int;
  g_line : line;
  g_zs : float array;
}

(* A line of the map and what was computed of it, which depends on nothing else. *)
type path = {
  parts : float array array;  (** The points of the polylines it is made of. *)
  turned : bool array;  (** Whether each is taken from its end. *)
  pts : float array Lazy.t;
  length : float Lazy.t;
  mutable line : line option;  (** As cut last. *)
}

(* A tunnel from portal to portal. *)
type chain = {
  pieces : int array;
      (** The polylines it is made of ({!lines}): twice the index, plus 1 when
          taken from its end. *)
  path : path Lazy.t;
  mutable portals : int;
      (** Bit 0: a portal at the start; bit 1: at the end; -1: not known yet. *)
}

(* The tunnels of a kind in some chunks. *)
type lines = {
  items : polyline array;
  item_chunk : int array;  (** The rank of the chunk of each. *)
  chains : chain array Lazy.t;
}

(* The tunnels of the chunks of a tier. All here depends on the chunks, their order and
   the scale only, not on what is visible nor on the ground: kept for the next build
   (several follow each move of a still view, as the heights come). With other chunks or
   another scale, the paths that are the same are still taken from it. *)
type tier_lines = {
  tl_chunks : chunk_data array;
  tl_scale : float;
  tl_major : lines;
  tl_rail : lines;
  tl_minor : lines;
}

type f32_ba = (float, Bigarray.float32_elt, Bigarray.c_layout) Bigarray.Array1.t
type buf = { mutable data : f32_ba; mutable len : int }

let make_buf cap =
  {
    data = Bigarray.Array1.create Bigarray.float32 Bigarray.c_layout cap;
    len = 0;
  }

let ensure b extra =
  let need = b.len + extra in
  let dim = Bigarray.Array1.dim b.data in
  if need > dim then begin
    let cap = ref (max 1024 dim) in
    while !cap < need do
      cap := !cap * 2
    done;
    let next = Bigarray.Array1.create Bigarray.float32 Bigarray.c_layout !cap in
    if b.len > 0 then
      Bigarray.Array1.blit
        (Bigarray.Array1.sub b.data 0 b.len)
        (Bigarray.Array1.sub next 0 b.len);
    b.data <- next
  end

type prog = {
  program : WebGL.program Js.t;
  persp : Perspective.locs;
  u_centre : [ `vec2 ] WebGL.uniformLocation Js.t;
  u_scale : [ `mat2 ] WebGL.uniformLocation Js.t;
  u_h0 : Js.number_t WebGL.uniformLocation Js.t;
  u_half_px : [ `vec2 ] WebGL.uniformLocation Js.t;
  u_dpr : Js.number_t WebGL.uniformLocation Js.t;
  u_col : [ `vec4 ] WebGL.uniformLocation Js.t;
  u_dash_step_m : Js.number_t WebGL.uniformLocation Js.t;
  u_haze : [ `vec3 ] WebGL.uniformLocation Js.t;
  u_haze_d : [ `vec2 ] WebGL.uniformLocation Js.t;
}

type t = {
  gl : Gl.ctx;
  frame : Map_pack.frame;
  prog : prog Lazy.t;
  vao : WebGL2.vertexArrayObject Js.t;
  vbo : WebGL.buffer Js.t;
  mutable ref_x : float;
  mutable ref_y : float;
  mutable major_verts : int;
  mutable rail_verts : int;
  mutable minor_verts : int;
  mutable cached : cache_key option;
  mutable built : built_tunnel array;
  mutable built_g_scale : float;
  mutable known_guides : guide list;
  mutable debug_last : string Lazy.t;
  mutable lines : tier_lines list;  (** Of the last build. *)
  mutable version : int;
  mutable job : job option;
      (** A build in progress, over several frames as the view moves: what was
          built before is drawn until its end. *)
  rebuild : Rebuild.t;
  mutable stale : bool;  (** A build put off: another frame must come. *)
  scratch : buf;
}

let create (gl : Gl.ctx) frame =
  let prog =
    lazy
      (let program = Gl.program gl ~name:"tunnels 3d" ~vertex ~fragment in
       let persp = Perspective.locs gl program in
       let u name = Gl.uniform gl program name in
       {
         program;
         persp;
         u_centre = u "u_centre";
         u_scale = u "u_scale";
         u_h0 = u "u_h0";
         u_half_px = u "u_half_px";
         u_dpr = u "u_dpr";
         u_col = u "u_col";
         u_dash_step_m = u "u_dash_step_m";
         u_haze = u "u_haze";
         u_haze_d = u "u_haze_d";
       })
  in
  let vao = gl##createVertexArray in
  let vbo = gl##createBuffer in
  gl##bindVertexArray vao;
  gl##bindBuffer gl##._ARRAY_BUFFER_ vbo;
  let stride = 10 * 4 in
  gl##enableVertexAttribArray 0;
  gl##vertexAttribPointer 0 3 gl##._FLOAT Js._false stride 0;
  gl##enableVertexAttribArray 1;
  gl##vertexAttribPointer 1 3 gl##._FLOAT Js._false stride (3 * 4);
  gl##enableVertexAttribArray 2;
  gl##vertexAttribPointer 2 4 gl##._FLOAT Js._false stride (6 * 4);
  gl##bindVertexArray_ Js.null;
  {
    gl;
    frame;
    prog;
    vao;
    vbo;
    ref_x = 0.;
    ref_y = 0.;
    major_verts = 0;
    rail_verts = 0;
    minor_verts = 0;
    cached = None;
    built = [||];
    built_g_scale = 1.;
    known_guides = [];
    debug_last = lazy "";
    lines = [];
    version = 0;
    job = None;
    rebuild = Rebuild.make ();
    stale = false;
    scratch = make_buf 4096;
  }

let is_break x = (not (Float.is_finite x)) || Float.abs x >. 1e29
let make_end_buf () = { e_data = [||]; e_len = 0 }

let push_end b x y =
  let need = b.e_len + 2 in
  if need > Array.length b.e_data then begin
    let cap = ref (max 64 (Array.length b.e_data)) in
    while !cap < need do
      cap := !cap * 2
    done;
    let next = Array.make !cap 0. in
    if b.e_len > 0 then Array.blit b.e_data 0 next 0 b.e_len;
    b.e_data <- next
  end;
  b.e_data.(b.e_len) <- x;
  b.e_data.(b.e_len + 1) <- y;
  b.e_len <- need

let add_ends b ~origin_x ~origin_y ~read ~first ~count =
  if count >= 2 then begin
    let i = ref first in
    let stop = first + count in
    while !i < stop do
      while !i < stop && is_break (read (2 * !i)) do
        incr i
      done;
      let start = !i in
      while !i < stop && not (is_break (read (2 * !i))) do
        incr i
      done;
      let n = !i - start in
      if n >= 2 then begin
        let last = !i - 1 in
        push_end b
          (origin_x +. read (2 * start))
          (origin_y +. read ((2 * start) + 1));
        push_end b
          (origin_x +. read (2 * last))
          (origin_y +. read ((2 * last) + 1))
      end
    done
  end

let finish_ends b =
  if b.e_len = 0 then [||]
  else if b.e_len = Array.length b.e_data then b.e_data
  else Array.sub b.e_data 0 b.e_len

let extract ~kind ~origin_x ~origin_y ~read ~first ~count =
  if count < 2 then []
  else
    let acc = ref [] in
    let i = ref first in
    let stop = first + count in
    while !i < stop do
      while !i < stop && is_break (read (2 * !i)) do
        incr i
      done;
      let start = !i in
      while !i < stop && not (is_break (read (2 * !i))) do
        incr i
      done;
      let n = !i - start in
      if n >= 2 then begin
        let pts = Array.make (2 * n) 0. in
        let len = ref 0. in
        let px = ref 0. and py = ref 0. in
        for k = 0 to n - 1 do
          let idx = start + k in
          let x = origin_x +. read (2 * idx)
          and y = origin_y +. read ((2 * idx) + 1) in
          pts.(2 * k) <- x;
          pts.((2 * k) + 1) <- y;
          if k > 0 then len := !len +. Float.hypot (x -. !px) (y -. !py);
          px := x;
          py := y
        done;
        if !len >. 1.5 then acc := { kind; pts } :: !acc
      end
    done;
    List.rev !acc

(* In wasm, a float given to a function (Float.min too), captured by one, or stored in a
   Bigarray is allocated: megabytes a build. So the inner loops below compare in place, and
   functions leave their results in arrays kept from a build to the next ({!tip},
   {!found}, {!pen}...), each only used within one step of a build. *)

(* The floats are allocated by the caller, once each: then stored as they are. *)
let push_v (a : f32_ba) o x y z ox oy oz side hw along slen =
  Bigarray.Array1.unsafe_set a o x;
  Bigarray.Array1.unsafe_set a (o + 1) y;
  Bigarray.Array1.unsafe_set a (o + 2) z;
  Bigarray.Array1.unsafe_set a (o + 3) ox;
  Bigarray.Array1.unsafe_set a (o + 4) oy;
  Bigarray.Array1.unsafe_set a (o + 5) oz;
  Bigarray.Array1.unsafe_set a (o + 6) side;
  Bigarray.Array1.unsafe_set a (o + 7) hw;
  Bigarray.Array1.unsafe_set a (o + 8) along;
  Bigarray.Array1.unsafe_set a (o + 9) slen

let emit_seg b ~x0 ~y0 ~z0 ~x1 ~y1 ~z1 ~hw ~along0 ~along1 ~seg_len_m =
  let sl = if seg_len_m >. 0.01 then seg_len_m else 0.01 in
  let nsl = -.sl in
  ensure b 60;
  let a = b.data and o = b.len in
  push_v a o x0 y0 z0 x1 y1 z1 (-1.) hw along0 sl;
  push_v a (o + 10) x0 y0 z0 x1 y1 z1 1. hw along0 sl;
  push_v a (o + 20) x1 y1 z1 x0 y0 z0 1. hw along1 nsl;
  push_v a (o + 30) x0 y0 z0 x1 y1 z1 (-1.) hw along0 sl;
  push_v a (o + 40) x1 y1 z1 x0 y0 z0 1. hw along1 nsl;
  push_v a (o + 50) x1 y1 z1 x0 y0 z0 (-1.) hw along1 nsl;
  b.len <- o + 60

module Int_tbl = Hashtbl.Make (Int)

let cells = make_grid ()

let join (parts : float array array) (turned : bool array) =
  if Array.length parts = 1 && not turned.(0) then parts.(0)
  else begin
    let n = Array.fold_left (fun n p -> n + (Array.length p / 2) - 1) 1 parts in
    let out = Array.make (2 * n) 0. in
    let at = ref 0 in
    for i = 0 to Array.length parts - 1 do
      let src = parts.(i) in
      let np = Array.length src / 2 in
      (* The first point is the last of the part before. *)
      for k = if i = 0 then 0 else 1 to np - 1 do
        let j = if turned.(i) then np - 1 - k else k in
        out.(!at) <- src.(2 * j);
        out.(!at + 1) <- src.((2 * j) + 1);
        at := !at + 2
      done
    done;
    out
  end

let chain_len (pts : float array) =
  let np = Array.length pts / 2 in
  let l = ref 0. in
  for i = 0 to np - 2 do
    l :=
      !l
      +. Float.hypot
           (pts.(2 * (i + 1)) -. pts.(2 * i))
           (pts.((2 * (i + 1)) + 1) -. pts.((2 * i) + 1))
  done;
  !l

let path_key (parts : float array array) =
  let p = parts.(0) in
  (int_of_float p.(0) * 31) + int_of_float p.(1) + Array.length parts

(* The path of these parts, that of [known] if there. *)
let path known parts turned =
  let same p =
    Array.length p.parts = Array.length parts
    && Array.for_all2 ( == ) p.parts parts
    && Array.for_all2 Bool.equal p.turned turned
  in
  match List.find_opt same (Int_tbl.find_all known (path_key parts)) with
  | Some p -> p
  | None ->
      let pts = lazy (join parts turned) in
      {
        parts;
        turned;
        pts;
        length = lazy (chain_len (Lazy.force pts));
        line = None;
      }

let chain_pts ch = Lazy.force (Lazy.force ch.path).pts

(* The end being extended: its position, its outward direction. *)
let tip = Array.make 4 0.

(* Outward unit tangent at the point [k] of [pts], from [px, py] before it. *)
let set_tip (pts : float array) k ~px ~py =
  let x = pts.(2 * k) and y = pts.((2 * k) + 1) in
  let dx = x -. px and dy = y -. py in
  let l = Float.hypot dx dy in
  tip.(0) <- x;
  tip.(1) <- y;
  tip.(2) <- (if l >. 1e-6 then dx /. l else 1.);
  tip.(3) <- (if l >. 1e-6 then dy /. l else 0.)

(* The best continuation at the {!tip}: twice a polyline of [items], plus 1 if by its
   end; -1: none. *)
let find_match (items : polyline array) (free : bool array) ~g_scale =
  let snap_r = 4.5 *. g_scale in
  let snap_r2 = snap_r *. snap_r in
  let inv_cell = 1. /. (6.0 *. g_scale) in
  let x = tip.(0) and y = tip.(1) and dx1 = tip.(2) and dy1 = tip.(3) in
  let gx = int_of_float (Float.floor (x *. inv_cell))
  and gy = int_of_float (Float.floor (y *. inv_cell)) in
  let best = ref (-1) and best_score = ref Float.neg_infinity in
  for cy = gy - 1 to gy + 1 do
    for cx = gx - 1 to gx + 1 do
      let e = ref (first_in cells cx cy) in
      while !e >= 0 do
        let v = cells.value.(!e) in
        if free.(v lsr 1) then begin
          let pts = items.(v lsr 1).pts in
          let n = Array.length pts / 2 in
          let k = if v land 1 = 1 then n - 1 else 0 in
          let x2 = pts.(2 * k) and y2 = pts.((2 * k) + 1) in
          let ddx = x2 -. x and ddy = y2 -. y in
          let d2 = (ddx *. ddx) +. (ddy *. ddy) in
          if d2 <=. snap_r2 then begin
            (* Its outward tangent should oppose that of the tip. *)
            let k' = if v land 1 = 1 then n - 2 else 1 in
            let dx = x2 -. pts.(2 * k') and dy = y2 -. pts.((2 * k') + 1) in
            let l = Float.hypot dx dy in
            let dx2 = if l >. 1e-6 then dx /. l else 1.
            and dy2 = if l >. 1e-6 then dy /. l else 0. in
            let align = -.((dx1 *. dx2) +. (dy1 *. dy2)) in
            let score = align -. (0.2 *. d2 /. snap_r2) in
            if score >. !best_score then begin
              best_score := score;
              best := v
            end
          end
        end;
        e := next_in cells cx cy !e
      done
    done
  done;
  !best

(* Stitches tunnel segments across chunk borders and shatter-grid cuts into
   continuous portal-to-portal chains. When multiple segments meet at a
   junction, prefers the straightest continuation.

   A chain is extended as far as possible from the first polyline left. So those still
   free are whole polylines (of two points at least, see {!extract}), and none of them has
   an end near those of a finished chain. *)
let stitch ~g_scale ~known_paths (items : polyline array) =
  let m = Array.length items in
  let chain pieces =
    let pieces = Array.of_list pieces in
    let path =
      lazy
        (path known_paths
           (Array.map (fun p -> items.(p lsr 1).pts) pieces)
           (Array.map (fun p -> p land 1 = 1) pieces))
    in
    { pieces; path; portals = -1 }
  in
  let inv_cell = 1. /. (6.0 *. g_scale) in
  clear_grid cells (2 * m);
  for i = 0 to m - 1 do
    let pts = items.(i).pts in
    let last = Array.length pts - 2 in
    for e = 0 to 1 do
      let k = e * last in
      add_cell cells
        (int_of_float (Float.floor (pts.(k) *. inv_cell)))
        (int_of_float (Float.floor (pts.(k + 1) *. inv_cell)))
        ((2 * i) + e)
    done
  done;
  let free = Array.make m true in
  let rec extend is_end acc =
    match find_match items free ~g_scale with
    | -1 -> acc
    | v ->
        let j = v lsr 1 and by_end = v land 1 = 1 in
        free.(j) <- false;
        let pts = items.(j).pts in
        let n = Array.length pts / 2 in
        let k = if by_end then 0 else n - 1 in
        (* The point before the new tip; the first of the piece is dropped when put after
           others. *)
        begin if is_end && n = 2 then set_tip pts k ~px:tip.(0) ~py:tip.(1)
        else
          let k' = if by_end then 1 else n - 2 in
          set_tip pts k ~px:pts.(2 * k') ~py:pts.((2 * k') + 1)
        end;
        extend is_end (((2 * j) + Bool.to_int (Bool.equal by_end is_end)) :: acc)
  in
  let out = ref [] in
  for i = 0 to m - 1 do
    if free.(i) then begin
      free.(i) <- false;
      let pts = items.(i).pts in
      let n = Array.length pts / 2 in
      set_tip pts (n - 1) ~px:pts.(2 * (n - 2)) ~py:pts.((2 * (n - 2)) + 1);
      let after = extend true [] in
      set_tip pts 0 ~px:pts.(2) ~py:pts.(3);
      let before = extend false [] in
      out := chain (before @ ((2 * i) :: List.rev after)) :: !out
    end
  done;
  Array.of_list (List.rev !out)

let paths_of (known : tier_lines list) =
  let paths = Int_tbl.create 256 in
  let add lines =
    if Lazy.is_val lines.chains then
      Array.iter
        (fun ch ->
          if Lazy.is_val ch.path then
            let p = Lazy.force ch.path in
            Int_tbl.add paths (path_key p.parts) p)
        (Lazy.force lines.chains)
  in
  List.iter
    (fun l ->
      add l.tl_major;
      add l.tl_rail;
      add l.tl_minor)
    known;
  paths

(* The tunnels of the chunks, those of [known] if they are the same. *)
let tier_lines known ~known_paths ~g_scale (chunks : chunk_data array) =
  let same_chunk (a : chunk_data) (b : chunk_data) =
    a.c_id = b.c_id && a.c_tunnels == b.c_tunnels
    && a.c_road_ends == b.c_road_ends
    && a.c_rail_ends == b.c_rail_ends
  in
  match
    List.find_opt
      (fun l ->
        l.tl_scale =. g_scale
        && Array.length l.tl_chunks = Array.length chunks
        && Array.for_all2 same_chunk l.tl_chunks chunks)
      known
  with
  | Some l -> l
  | None ->
      (* Now: kept by the paths not asked for, [known] would keep the one before it, and
         so on. *)
      let known_paths = Lazy.force known_paths in
      let of_kind kind =
        let items = ref [] and of_chunk = ref [] in
        Array.iteri
          (fun i (c : chunk_data) ->
            List.iter
              (fun (pl : polyline) ->
                if pl.kind == kind then begin
                  items := pl :: !items;
                  of_chunk := i :: !of_chunk
                end)
              c.c_tunnels)
          chunks;
        let items = Array.of_list !items in
        {
          items;
          item_chunk = Array.of_list !of_chunk;
          chains = lazy (stitch ~g_scale ~known_paths items);
        }
      in
      {
        tl_chunks = chunks;
        tl_scale = g_scale;
        tl_major = of_kind Major;
        tl_rail = of_kind Rail;
        tl_minor = of_kind Minor;
      }

let visible_chains lines (chunk_visible : bool array) chains =
  let visible ch =
    Array.exists (fun p -> chunk_visible.(lines.item_chunk.(p lsr 1))) ch.pieces
  in
  Array.of_seq (Seq.filter visible (Array.to_seq chains))

let smoothstep e0 e1 x =
  if e1 <=. e0 then 1.
  else
    let t = Float.max 0. (Float.min 1. ((x -. e0) /. (e1 -. e0))) in
    t *. t *. (3. -. (2. *. t))

let guide_block = 16

let segment_boxes (xs : float array) (ys : float array) =
  let segs = Array.length xs - 1 in
  let n = ((max 1 segs - 1) / guide_block) + 1 in
  let boxes = Array.make (4 * n) 0. in
  for i = 0 to n - 1 do
    let x0 = ref Float.infinity and y0 = ref Float.infinity in
    let x1 = ref Float.neg_infinity and y1 = ref Float.neg_infinity in
    for k = i * guide_block to min segs ((i + 1) * guide_block) do
      let x = xs.(k) and y = ys.(k) in
      if x <. !x0 then x0 := x;
      if x >. !x1 then x1 := x;
      if y <. !y0 then y0 := y;
      if y >. !y1 then y1 := y
    done;
    boxes.(4 * i) <- !x0;
    boxes.((4 * i) + 1) <- !y0;
    boxes.((4 * i) + 2) <- !x1;
    boxes.((4 * i) + 3) <- !y1
  done;
  boxes

let near_segments ~tol (xs : float array) (ys : float array) =
  let inv = 1. /. (3. *. tol) in
  let near = make_grid () in
  (* Counted, then added, from the last: they are found from the first. *)
  let count = ref 0 in
  for pass = 0 to 1 do
    if pass = 1 then clear_grid near !count;
    for k = Array.length xs - 2 downto 0 do
      let xa = xs.(k) and xb = xs.(k + 1) in
      let ya = ys.(k) and yb = ys.(k + 1) in
      let x0 = if xa <. xb then xa else xb
      and x1 = if xa <. xb then xb else xa in
      let y0 = if ya <. yb then ya else yb
      and y1 = if ya <. yb then yb else ya in
      let cx0 = int_of_float (Float.floor ((x0 -. tol) *. inv))
      and cx1 = int_of_float (Float.floor ((x1 +. tol) *. inv))
      and cy0 = int_of_float (Float.floor ((y0 -. tol) *. inv))
      and cy1 = int_of_float (Float.floor ((y1 +. tol) *. inv)) in
      if pass = 0 then count := !count + ((cx1 - cx0 + 1) * (cy1 - cy0 + 1))
      else
        for cy = cy0 to cy1 do
          for cx = cx0 to cx1 do
            add_cell near cx cy k
          done
        done
    done
  done;
  near

(* The points of the line being cut: x, y, distance, whether of the map. *)
let cut_xs = ref (Array.make 256 0.)
let cut_ys = ref (Array.make 256 0.)
let cut_ds = ref (Array.make 256 0.)
let cut_orig = ref (Array.make 256 false)

let cut_room n =
  let have = Array.length !cut_xs in
  if n > have then begin
    let size = max n (2 * have) in
    let grow a zero =
      let next = Array.make size zero in
      Array.blit !a 0 next 0 have;
      a := next
    in
    let grow_floats (a : float array ref) =
      let next = Array.make size 0. in
      Array.blit !a 0 next 0 have;
      a := next
    in
    grow_floats cut_xs;
    grow_floats cut_ys;
    grow_floats cut_ds;
    grow cut_orig false
  end

let subdivide ~g_scale (pts : float array) max_step =
  let np = Array.length pts / 2 in
  cut_room 1;
  !cut_xs.(0) <- pts.(0);
  !cut_ys.(0) <- pts.(1);
  !cut_ds.(0) <- 0.;
  !cut_orig.(0) <- true;
  let n = ref 1 and acc = ref 0. in
  let step_min = ref 0. and step_max = ref Float.infinity in
  for i = 0 to np - 2 do
    let x0 = pts.(2 * i) and y0 = pts.((2 * i) + 1) in
    let x1 = pts.(2 * (i + 1)) and y1 = pts.((2 * (i + 1)) + 1) in
    let seg = Float.hypot (x1 -. x0) (y1 -. y0) in
    if seg >. 1e-4 then begin
      let pieces = max 1 (int_of_float (Float.ceil (seg /. max_step))) in
      (* A little less than between those for one piece more or less, for the rounding. *)
      let least = seg /. float pieces *. 1.000000001 in
      if least >. !step_min then step_min := least;
      if pieces > 1 then begin
        let most = seg /. float (pieces - 1) *. 0.999999999 in
        if most <. !step_max then step_max := most
      end;
      cut_room (!n + pieces);
      let xs = !cut_xs and ys = !cut_ys and ds = !cut_ds in
      for k = 1 to pieces do
        let f = float k /. float pieces in
        let o = !n + k - 1 in
        xs.(o) <- x0 +. (f *. (x1 -. x0));
        ys.(o) <- y0 +. (f *. (y1 -. y0));
        ds.(o) <- !acc +. (f *. seg);
        !cut_orig.(o) <- k = pieces
      done;
      n := !n + pieces;
      acc := !acc +. seg
    end
  done;
  let n = !n in
  let xs = Array.sub !cut_xs 0 n and ys = Array.sub !cut_ys 0 n in
  let dxs = Array.make (n - 1) 1. and dys = Array.make (n - 1) 0. in
  let min_x = ref Float.infinity
  and min_y = ref Float.infinity
  and max_x = ref Float.neg_infinity
  and max_y = ref Float.neg_infinity in
  for k = 0 to n - 1 do
    let x = xs.(k) and y = ys.(k) in
    if x <. !min_x then min_x := x;
    if x >. !max_x then max_x := x;
    if y <. !min_y then min_y := y;
    if y >. !max_y then max_y := y
  done;
  for k = 0 to n - 2 do
    let vx = xs.(k + 1) -. xs.(k) and vy = ys.(k + 1) -. ys.(k) in
    let l = Float.hypot vx vy in
    if l >. 1e-5 then begin
      dxs.(k) <- vx /. l;
      dys.(k) <- vy /. l
    end
  done;
  (* The scale changes a little with the latitude. *)
  let l_tol = 1.1 *. (45. *. g_scale) in
  {
    l_xs = xs;
    l_ys = ys;
    l_ds = Array.sub !cut_ds 0 n;
    l_orig = Array.sub !cut_orig 0 n;
    l_step_min = !step_min;
    l_step_max = !step_max;
    l_len = !acc;
    l_dx = dxs;
    l_dy = dys;
    l_min_x = !min_x;
    l_min_y = !min_y;
    l_max_x = !max_x;
    l_max_y = !max_y;
    l_tol;
    l_boxes = lazy (segment_boxes xs ys);
    l_near = lazy (near_segments ~tol:l_tol xs ys);
  }

let path_line ~g_scale path max_step =
  match path.line with
  | Some l
    when max_step >=. l.l_step_min && max_step <=. l.l_step_max
         && 45. *. g_scale <=. l.l_tol ->
      l
  | _ ->
      let l = subdivide ~g_scale (Lazy.force path.pts) max_step in
      path.line <- Some l;
      l

(* Batch O(T + R) surface portal check: indexes the chain endpoints not checked yet in
   a spatial grid, each in all the cells around it, then scans surface road/rail
   endpoints once across overlapping chunks. *)
let mark_surface_portals ~snap_r ~is_rail (tier_chunks : chunk_data array)
    (chains : chain array) =
  let todo = ref 0 in
  Array.iter (fun ch -> if ch.portals < 0 then incr todo) chains;
  if !todo > 0 then begin
    let r2 = snap_r *. snap_r in
    let inv_cell = 1. /. snap_r in
    clear_grid cells (18 * !todo);
    let min_x = ref Float.infinity
    and min_y = ref Float.infinity
    and max_x = ref Float.neg_infinity
    and max_y = ref Float.neg_infinity in
    for i = 0 to Array.length chains - 1 do
      let ch = chains.(i) in
      if ch.portals < 0 then begin
        ch.portals <- 0;
        let pts = chain_pts ch in
        let last = Array.length pts - 2 in
        for e = 0 to 1 do
          let x = pts.(e * last) and y = pts.((e * last) + 1) in
          if x <. !min_x then min_x := x;
          if x >. !max_x then max_x := x;
          if y <. !min_y then min_y := y;
          if y >. !max_y then max_y := y;
          let gx = int_of_float (Float.floor (x *. inv_cell))
          and gy = int_of_float (Float.floor (y *. inv_cell)) in
          for cy = gy - 1 to gy + 1 do
            for cx = gx - 1 to gx + 1 do
              add_cell cells cx cy ((2 * i) + e)
            done
          done
        done
      end
    done;
    let bx0 = !min_x -. snap_r
    and by0 = !min_y -. snap_r
    and bx1 = !max_x +. snap_r
    and by1 = !max_y +. snap_r in
    for ci = 0 to Array.length tier_chunks - 1 do
      let c = Array.unsafe_get tier_chunks ci in
      let b = c.c_box in
      if
        b.max_x >=. bx0 && b.min_x <=. bx1 && b.max_y >=. by0 && b.min_y <=. by1
      then begin
        let ends = if is_rail then c.c_rail_ends else c.c_road_ends in
        let m = Array.length ends in
        let j = ref 0 in
        while !j < m do
          let ex = Array.unsafe_get ends !j
          and ey = Array.unsafe_get ends (!j + 1) in
          if ex >=. bx0 && ex <=. bx1 && ey >=. by0 && ey <=. by1 then begin
            let gx = int_of_float (Float.floor (ex *. inv_cell))
            and gy = int_of_float (Float.floor (ey *. inv_cell)) in
            let e = ref (first_in cells gx gy) in
            while !e >= 0 do
              let v = cells.value.(!e) in
              let ch = chains.(v lsr 1) and bit = 1 + (v land 1) in
              if ch.portals land bit = 0 then begin
                let pts = chain_pts ch in
                let k = if bit = 1 then 0 else Array.length pts - 2 in
                let ddx = ex -. pts.(k) and ddy = ey -. pts.(k + 1) in
                if (ddx *. ddx) +. (ddy *. ddy) <=. r2 then
                  ch.portals <- ch.portals lor bit
              end;
              e := next_in cells gx gy !e
            done
          end;
          j := !j + 2
        done
      end
    done
  end

(* What {!project_onto_guide} found: the square of the distance, the height. *)
let found = Array.make 2 0.

(* Whether the point [k] of [l], along its segment [sk], is on [g]: see {!found}. *)
let project_onto_guide ~tol (g : guide) (l : line) k sk =
  let x = l.l_xs.(k) and y = l.l_ys.(k) in
  let dx = l.l_dx.(sk) and dy = l.l_dy.(sk) in
  let tol2 = tol *. tol in
  let gl = g.g_line and zs = g.g_zs in
  let xs = gl.l_xs and ys = gl.l_ys and dxs = gl.l_dx and dys = gl.l_dy in
  let best_d2 = ref Float.infinity and best_z = ref Float.nan in
  (* The segments near, or all of them. *)
  let all = tol >. gl.l_tol in
  let near = if all then cells else Lazy.force gl.l_near in
  let inv = 1. /. (3. *. gl.l_tol) in
  let cx = int_of_float (Float.floor (x *. inv))
  and cy = int_of_float (Float.floor (y *. inv)) in
  let segs = Array.length dxs in
  let e = ref (if all then 0 else first_in near cx cy) in
  while if all then !e < segs else !e >= 0 do
    let k = if all then !e else near.value.(!e) in
    if Float.abs ((dx *. dxs.(k)) +. (dy *. dys.(k))) >=. 0.65 then begin
      let x0 = xs.(k) and y0 = ys.(k) in
      let vx = xs.(k + 1) -. x0 and vy = ys.(k + 1) -. y0 in
      let l2 = (vx *. vx) +. (vy *. vy) in
      if l2 >. 1e-10 then begin
        let wx = x -. x0 and wy = y -. y0 in
        let f = ((wx *. vx) +. (wy *. vy)) /. l2 in
        let f = if f >. 0. then if f <. 1. then f else 1. else 0. in
        let px = x0 +. (f *. vx) and py = y0 +. (f *. vy) in
        let rx = x -. px and ry = y -. py in
        let d2 = (rx *. rx) +. (ry *. ry) in
        if d2 <=. tol2 && d2 <. !best_d2 then begin
          best_d2 := d2;
          best_z := zs.(k) +. (f *. (zs.(k + 1) -. zs.(k)))
        end
      end
    end;
    e := if all then !e + 1 else next_in near cx cy !e
  done;
  found.(0) <- !best_d2;
  found.(1) <- !best_z;
  not (Float.is_nan !best_z)

let sample_guide_unaligned (g : guide) (l : line) at =
  let x = l.l_xs.(at) and y = l.l_ys.(at) in
  let xs = g.g_line.l_xs and ys = g.g_line.l_ys and zs = g.g_zs in
  let segs = Array.length xs - 1 in
  let best_d2 = ref Float.infinity in
  let best_z = ref zs.(0) in
  let boxes = Lazy.force g.g_line.l_boxes in
  for i = 0 to (segs - 1) / guide_block do
    let x0 = boxes.(4 * i) and y0 = boxes.((4 * i) + 1) in
    let x1 = boxes.((4 * i) + 2) and y1 = boxes.((4 * i) + 3) in
    let ex = if x <. x0 then x0 -. x else if x >. x1 then x -. x1 else 0.
    and ey = if y <. y0 then y0 -. y else if y >. y1 then y -. y1 else 0. in
    (* A little less, for the rounding: the same segment as if all were tried. *)
    if ((ex *. ex) +. (ey *. ey)) *. 0.999 <. !best_d2 then
      for k = i * guide_block to min segs ((i + 1) * guide_block) - 1 do
        let x0 = xs.(k) and y0 = ys.(k) in
        let vx = xs.(k + 1) -. x0 and vy = ys.(k + 1) -. y0 in
        let l2 = (vx *. vx) +. (vy *. vy) in
        if l2 >. 1e-6 then begin
          let wx = x -. x0 and wy = y -. y0 in
          let f = ((wx *. vx) +. (wy *. vy)) /. l2 in
          let f = if f >. 0. then if f <. 1. then f else 1. else 0. in
          let px = x0 +. (f *. vx) and py = y0 +. (f *. vy) in
          let rx = x -. px and ry = y -. py in
          let d2 = (rx *. rx) +. (ry *. ry) in
          if d2 <. !best_d2 then begin
            best_d2 := d2;
            best_z := zs.(k) +. (f *. (zs.(k + 1) -. zs.(k)))
          end
        end
      done
  done;
  !best_z

(* The mean square of the distance of the line to the guide; NaN: not along it. *)
let line_matches_guide ~tol (g : guide) (l : line) =
  let gl = g.g_line in
  if
    l.l_max_x <. gl.l_min_x -. tol
    || l.l_min_x >. gl.l_max_x +. tol
    || l.l_max_y <. gl.l_min_y -. tol
    || l.l_min_y >. gl.l_max_y +. tol
  then Float.nan
  else
    let n = Array.length l.l_xs in
    let segs = Array.length l.l_dx in
    if n < 2 || segs < 1 then Float.nan
    else begin
      let samples = min 5 n in
      let hits = ref 0 and sum_d2 = ref 0. in
      for s = 0 to samples - 1 do
        let k = if samples = 1 then 0 else s * (n - 1) / (samples - 1) in
        if project_onto_guide ~tol g l k (min k (segs - 1)) then begin
          incr hits;
          sum_d2 := !sum_d2 +. found.(0)
        end
      done;
      if !hits * 5 >= samples * 3 then !sum_d2 /. float !hits else Float.nan
    end

let find_guide ~tol ~kind ~own_portals ~g_scale (l : line) guides =
  let min_extra = 50. *. g_scale in
  let rec go best best_d2 = function
    | [] -> best
    | (g : guide) :: rest ->
        let g_len = g.g_line.l_len in
        let better_than_own =
          g.g_portals > own_portals
          || g.g_portals = 0 && own_portals = 0
             && g_len >. l.l_len +. min_extra
        in
        if g.g_kind == kind && better_than_own then
          let d2 = line_matches_guide ~tol g l in
          let better =
            (not (Float.is_nan d2))
            &&
            match best with
            | None -> true
            | Some (b : guide) ->
                let best_len = b.g_line.l_len in
                g.g_portals > b.g_portals
                || g.g_portals = b.g_portals
                   && (g_len >. best_len +. min_extra
                      || Float.abs (g_len -. best_len) <=. min_extra
                         && d2 <. best_d2)
          in
          if better then go (Some g) d2 rest else go best best_d2 rest
        else go best best_d2 rest
  in
  go None Float.infinity guides

let make_guide ~kind ~portals (l : line) ~h_start ~h_end =
  let n = Array.length l.l_xs in
  let zs = Array.make n 0. in
  for k = 0 to n - 1 do
    let f = if l.l_len >. 1e-6 then l.l_ds.(k) /. l.l_len else 0. in
    zs.(k) <- ((1. -. f) *. h_start) +. (f *. h_end)
  done;
  { g_kind = kind; g_portals = portals; g_line = l; g_zs = zs }

let remember_guide t ~g_scale (g_new : guide) =
  let new_len = g_new.g_line.l_len in
  if new_len <. 350. *. g_scale then ()
  else begin
    let tol = 45. *. g_scale in
    let replaced = ref false in
    let updated =
      List.map
        (fun (g : guide) ->
          if !replaced || g.g_kind != g_new.g_kind then g
          else
            let overlaps =
              (not (Float.is_nan (line_matches_guide ~tol g g_new.g_line)))
              || not (Float.is_nan (line_matches_guide ~tol g_new g.g_line))
            in
            if not overlaps then g
            else begin
              replaced := true;
              if g.g_portals > g_new.g_portals then g
              else if
                g.g_portals = g_new.g_portals
                && g.g_line.l_len >. new_len +. (50. *. g_scale)
              then g
              else g_new
            end)
        t.known_guides
    in
    let next = if !replaced then updated else g_new :: updated in
    t.known_guides <- List.take 64 next
  end

(* Whether the ground along the line changes by [relief] metres, or is not known. *)
let uneven ~ground_nan (pts : float array) relief =
  let np = Array.length pts / 2 in
  let lo = ref Float.infinity
  and hi = ref Float.neg_infinity
  and any_nan = ref false in
  if np >= 2 then begin
    let samples = min 5 np in
    (* With two points, the middle too. *)
    for s = 0 to if np = 2 then samples else samples - 1 do
      let g =
        if s = samples then
          ground_nan (0.5 *. (pts.(0) +. pts.(2))) (0.5 *. (pts.(1) +. pts.(3)))
        else
          let k = s * (np - 1) / (samples - 1) in
          ground_nan pts.(2 * k) pts.((2 * k) + 1)
      in
      if Float.is_nan g then any_nan := true
      else begin
        if g <. !lo then lo := g;
        if g >. !hi then hi := g
      end
    done
  end;
  (if Float.is_finite !lo then !hi -. !lo else 0.) >=. relief || !any_nan

let build_tier_guides t ~g_scale ~ground_nan ~need_distant_dem tl =
  let snap_r = 4.5 *. g_scale in
  let max_step = 160. *. g_scale in
  let min_guide_len = 350. *. g_scale in
  let guides = ref [] in
  let process kind is_rail lines =
    if Array.length lines.items > 0 then begin
      (* Only build cross-tier guides for long tunnels passing through hilly/
         mountain terrain (relief >= 15 m or incomplete DEM). Flat urban
         tunnels never need guides. *)
      let chains =
        Lazy.force lines.chains |> Array.to_seq
        |> Seq.filter (fun ch ->
            Lazy.force (Lazy.force ch.path).length >=. min_guide_len
            && uneven ~ground_nan (chain_pts ch) 15.0)
        |> Array.of_seq
      in
      mark_surface_portals ~snap_r ~is_rail tl.tl_chunks chains;
      let add ~portals l ~h_start ~h_end =
        let g = make_guide ~kind ~portals l ~h_start ~h_end in
        guides := g :: !guides;
        remember_guide t ~g_scale g
      in
      for idx = 0 to Array.length chains - 1 do
        let ch = chains.(idx) in
        let l = path_line ~g_scale (Lazy.force ch.path) max_step in
        let xs = l.l_xs and ys = l.l_ys in
        let n = Array.length xs in
        if n >= 2 && l.l_len >=. min_guide_len then begin
          let p0 = ch.portals land 1 <> 0 and p1 = ch.portals land 2 <> 0 in
          let g0 = ground_nan xs.(0) ys.(0) in
          let g1 = ground_nan xs.(n - 1) ys.(n - 1) in
          if (p0 && Float.is_nan g0) || (p1 && Float.is_nan g1) then
            need_distant_dem := true;
          let h0_ok = p0 && not (Float.is_nan g0)
          and h1_ok = p1 && not (Float.is_nan g1) in
          if h0_ok && h1_ok then add ~portals:2 l ~h_start:g0 ~h_end:g1
          else if h0_ok then add ~portals:1 l ~h_start:g0 ~h_end:g0
          else if h1_ok then add ~portals:1 l ~h_start:g1 ~h_end:g1
          else if (not (Float.is_nan g0)) && not (Float.is_nan g1) then begin
            let lo = ref (Float.min g0 g1) in
            for k = 1 to n - 2 do
              let gk = ground_nan xs.(k) ys.(k) in
              if (not (Float.is_nan gk)) && gk <. !lo then lo := gk
            done;
            let h = !lo -. 4.0 in
            add ~portals:0 l ~h_start:h ~h_end:h
          end
          else need_distant_dem := true
        end
      done
    end
  in
  process Major false tl.tl_major;
  process Rail true tl.tl_rail;
  process Minor false tl.tl_minor;
  !guides

(* A flat tunnel being drawn: the last point (x, y, z), the distance along it, and the
   next point. *)
let pen = Array.make 7 0.

let line_to b ~hw ~rx ~ry ~g_scale =
  let p = pen in
  let px = p.(0) and py = p.(1) and pz = p.(2) in
  let nx = p.(4) and ny = p.(5) and nz = p.(6) in
  let seg_m =
    Float.hypot (Float.hypot (nx -. px) (ny -. py) /. g_scale) (nz -. pz)
  in
  let a0 = p.(3) in
  let a1 = a0 +. seg_m in
  emit_seg b ~x0:(px -. rx) ~y0:(py -. ry) ~z0:pz ~x1:(nx -. rx) ~y1:(ny -. ry)
    ~z1:nz ~hw ~along0:a0 ~along1:a1 ~seg_len_m:seg_m;
  p.(0) <- nx;
  p.(1) <- ny;
  p.(2) <- nz;
  p.(3) <- a1

(* The ground and the tunnel at each point of the line being drawn. *)
let ground_zs = ref (Array.make 256 0.)
let line_zs = ref (Array.make 256 0.)

(* In steps, given to [later], which puts them before those that follow. *)
let emit_kind t b built_acc debug_acc ~later ~kind ~is_rail ~rx ~ry ~g_scale
    ~ground_nan ~hw ~record_labels ~tier_chunks ~guides ~need_context
    ~need_distant_dem (vis_chains : chain array) =
  let n_vis = Array.length vis_chains in
  if n_vis > 0 then begin
    let max_step = 60. *. g_scale in
    let snap_r = 4.5 *. g_scale in
    let guide_tol = 45. *. g_scale in
    let has_guides = not (List.is_empty guides) in
    (* Partition visible chains into fast flat-terrain tunnels (zero portal hash,
     zero subdivision, zero guide matching) and hilly/mountain tunnels. *)
    let hilly_idx = ref [] in
    let emit_flat (pts : float array) =
      let np = Array.length pts / 2 in
      if np >= 2 then begin
        let x0 = pts.(0) and y0 = pts.(1) in
        let x1 = pts.(2) and y1 = pts.(3) in
        let dx0 = x1 -. x0 and dy0 = y1 -. y0 in
        let l0 = Float.hypot dx0 dy0 in
        let ux = if l0 >. 1e-5 then dx0 /. l0 else 1.
        and uy = if l0 >. 1e-5 then dy0 /. l0 else 0. in
        let g0 = ground_nan x0 y0 in
        if not (Float.is_nan g0) then begin
          let p = pen in
          p.(0) <- x0;
          p.(1) <- y0;
          p.(2) <- g0 -. 4.0;
          p.(3) <- ((x0 *. ux) +. (y0 *. uy)) /. g_scale;
          for k = 1 to np - 1 do
            let nx = pts.(2 * k) and ny = pts.((2 * k) + 1) in
            let x0 = p.(0) and y0 = p.(1) in
            let vx = nx -. x0 and vy = ny -. y0 in
            let seg_xy = Float.hypot vx vy in
            if seg_xy >. 1e-4 then begin
              let gk = ground_nan nx ny in
              let nz = if Float.is_nan gk then p.(2) else gk -. 4.0 in
              (* Only seen below the ground: under a dip between two points of the
                 line too. *)
              let pieces = int_of_float (Float.ceil (seg_xy /. max_step)) in
              for j = 1 to pieces - 1 do
                let f = float j /. float pieces in
                let x = x0 +. (f *. vx) and y = y0 +. (f *. vy) in
                let g = ground_nan x y in
                if not (Float.is_nan g) then begin
                  let left = Float.hypot (nx -. p.(0)) (ny -. p.(1)) in
                  let done_ = Float.hypot (x -. p.(0)) (y -. p.(1)) in
                  let z = p.(2) +. (done_ /. left *. (nz -. p.(2))) in
                  if z >. g -. 1.5 then begin
                    p.(4) <- x;
                    p.(5) <- y;
                    p.(6) <- g -. 4.0;
                    line_to b ~hw ~rx ~ry ~g_scale
                  end
                end
              done;
              p.(4) <- nx;
              p.(5) <- ny;
              p.(6) <- nz;
              line_to b ~hw ~rx ~ry ~g_scale
            end
          done
        end
      end
    in
    let near_guide (pts : float array) =
      has_guides
      &&
      let np = Array.length pts / 2 in
      if np < 2 then false
      else
        let x0 = pts.(0) and y0 = pts.(1) in
        let x1 = pts.(2 * (np - 1)) and y1 = pts.((2 * (np - 1)) + 1) in
        let lo_x = Float.min x0 x1
        and hi_x = Float.max x0 x1
        and lo_y = Float.min y0 y1
        and hi_y = Float.max y0 y1 in
        let pad = 60. *. g_scale in
        List.exists
          (fun (g : guide) ->
            let l = g.g_line in
            g.g_kind == kind
            && hi_x >=. l.l_min_x -. pad
            && lo_x <=. l.l_max_x +. pad
            && hi_y >=. l.l_min_y -. pad
            && lo_y <=. l.l_max_y +. pad)
          guides
    in
    let sort_out idx =
      let pts = chain_pts vis_chains.(idx) in
      if uneven ~ground_nan pts 12.0 || near_guide pts then
        hilly_idx := idx :: !hilly_idx
      else emit_flat pts
    in
    let emit ch =
      let l = path_line ~g_scale (Lazy.force ch.path) max_step in
      let xs = l.l_xs and ys = l.l_ys and ds = l.l_ds in
      let dxs = l.l_dx and dys = l.l_dy in
      let total_merc = l.l_len in
      let n = Array.length xs in
      let total_m = total_merc /. g_scale in
      if n >= 2 && total_m >. 2.0 then begin
        if Array.length !ground_zs < n then begin
          let size = max n (2 * Array.length !ground_zs) in
          ground_zs := Array.make size 0.;
          line_zs := Array.make size 0.
        end;
        let gs = !ground_zs and zs = !line_zs in
        let lo = ref Float.infinity and hi = ref Float.neg_infinity in
        for k = 0 to n - 1 do
          let g = ground_nan xs.(k) ys.(k) in
          gs.(k) <- g;
          if not (Float.is_nan g) then begin
            if g <. !lo then lo := g;
            if g >. !hi then hi := g
          end
        done;
        let g_start = gs.(0) and g_end = gs.(n - 1) in
        let p0 = ch.portals land 1 <> 0 and p1 = ch.portals land 2 <> 0 in
        if (p0 && Float.is_nan g_start) || (p1 && Float.is_nan g_end) then
          need_distant_dem := true;
        let h0_ok = p0 && not (Float.is_nan g_start)
        and h1_ok = p1 && not (Float.is_nan g_end) in
        let own_portals = Bool.to_int h0_ok + Bool.to_int h1_ok in
        let matched_guide =
          if own_portals >= 2 || List.is_empty guides || total_m <. 80. then
            None
          else find_guide ~tol:guide_tol ~kind ~own_portals ~g_scale l guides
        in
        let eff_portals =
          match matched_guide with Some g -> g.g_portals | None -> own_portals
        in
        if eff_portals < 2 && total_m >=. 350. then need_context := true;
        if eff_portals = 0 && (Float.is_nan g_start || Float.is_nan g_end) then
          need_distant_dem := true;
        (* No height known here: the ground is drawn at sea level (Camera.ground),
           and these just below until the heights come, if they do. *)
        let no_ground = not (Float.is_finite !lo) in
        let fallback_h = if no_ground then Float.nan else !lo -. 4.0
        and g_relief = if no_ground then 0. else !hi -. !lo in
        if own_portals >= 1 && total_m >=. 350. && g_relief >=. 15.0 then
          remember_guide t ~g_scale
            (make_guide ~kind ~portals:own_portals l
               ~h_start:(if h0_ok then g_start else g_end)
               ~h_end:(if h1_ok then g_end else g_start))
        else if
          Option.is_none matched_guide
          && total_m >=. 350. && g_relief >=. 15.0
          && (not (Float.is_nan g_start))
          && not (Float.is_nan g_end)
        then
          remember_guide t ~g_scale
            (make_guide ~kind ~portals:0 l ~h_start:fallback_h ~h_end:fallback_h);
        if no_ground then need_distant_dem := true;
        let max_overburden = ref 0. in
        let ramp_m = Float.min 14.0 (0.25 *. total_m) in
        (* Anchor dash phase in world space along the tunnel's initial axis
           so adding/removing chunks never shifts dashes on straight tunnels. *)
        let along_acc =
          ref (((xs.(0) *. dxs.(0)) +. (ys.(0) *. dys.(0))) /. g_scale)
        in
        let prev = ref 0 in
        for k = 0 to n - 1 do
          let d_m = ds.(k) /. g_scale in
          let f = ds.(k) /. total_merc in
          let z_lin =
            match matched_guide with
            | _ when no_ground -> -4.0
            | Some g ->
                if project_onto_guide ~tol:guide_tol g l k (min k (n - 2)) then
                  found.(1)
                else sample_guide_unaligned g l k
            | None ->
                if h0_ok && h1_ok then ((1. -. f) *. g_start) +. (f *. g_end)
                else if h0_ok then g_start
                else if h1_ok then g_end
                else fallback_h
          in
          (* 1 past the ramps. *)
          let rs =
            if h0_ok && d_m <. ramp_m then smoothstep 0. ramp_m d_m else 1.
          in
          let re =
            if h1_ok && total_m -. d_m <. ramp_m then
              smoothstep 0. ramp_m (total_m -. d_m)
            else 1.
          in
          let min_depth = 1.5 +. (2.5 *. rs *. re) in
          let gk = gs.(k) in
          let z =
            if Float.is_nan gk then z_lin
            else
              let deep = gk -. min_depth in
              if deep <. z_lin then deep else z_lin
          in
          zs.(k) <- z;
          if not (Float.is_nan gk) then begin
            let ob = gk -. z in
            if ob >. !max_overburden then max_overburden := ob
          end;
          if
            k > 0 && (k = n - 1 || l.l_orig.(k) || Float.abs (z -. z_lin) >. 0.5)
          then begin
            let p = !prev in
            let vx = xs.(k) -. xs.(p) and vy = ys.(k) -. ys.(p) in
            let seg_xy_m = Float.hypot vx vy /. g_scale in
            let dz = z -. zs.(p) in
            let seg_m = Float.hypot seg_xy_m dz in
            let a0 = !along_acc in
            let a1 = a0 +. seg_m in
            along_acc := a1;
            emit_seg b
              ~x0:(xs.(p) -. rx)
              ~y0:(ys.(p) -. ry)
              ~z0:zs.(p)
              ~x1:(xs.(k) -. rx)
              ~y1:(ys.(k) -. ry)
              ~z1:z ~hw ~along0:a0 ~along1:a1 ~seg_len_m:seg_m;
            prev := k
          end
        done;
        let max_overburden = !max_overburden in
        if record_labels && max_overburden >=. 25.0 then
          built_acc :=
            {
              bt_min_x = l.l_min_x;
              bt_min_y = l.l_min_y;
              bt_max_x = l.l_max_x;
              bt_max_y = l.l_max_y;
              bt_xs = xs;
              bt_ys = ys;
              bt_zs = Array.sub zs 0 n;
              bt_gs = Array.sub gs 0 n;
              bt_dx = dxs;
              bt_dy = dys;
            }
            :: !built_acc;
        if total_m >=. 500. then begin
          let guided = Option.is_some matched_guide in
          let z_start = zs.(0) and z_end = zs.(n - 1) in
          (* Written only when asked for. *)
          debug_acc :=
            (fun () ->
              Printf.sprintf
                "len=%.0fm p0=%b(g=%.0f) p1=%b(g=%.0f) own=%d eff=%d g=%b \
                 z=%.0f..%.0f ob=%.0f"
                total_m p0 g_start p1 g_end own_portals eff_portals guided
                z_start z_end max_overburden)
            :: !debug_acc
        end
      end
    in
    let emit_hilly () =
      let hilly_chains =
        Array.of_list (List.rev_map (fun idx -> vis_chains.(idx)) !hilly_idx)
      in
      let n_hilly = Array.length hilly_chains in
      if n_hilly > 0 then begin
        mark_surface_portals ~snap_r ~is_rail tier_chunks hilly_chains;
        later (List.init n_hilly (fun idx () -> emit hilly_chains.(idx)))
      end
    in
    later
      (List.init
         ((n_vis + 7) / 8)
         (fun g () ->
           for idx = 8 * g to min n_vis (8 * (g + 1)) - 1 do
             sort_out idx
           done)
      @ [ emit_hilly ])
  end

(* The labels are placed again only if some were, or are now, on these. *)
let set_built t built =
  if Array.length t.built > 0 || Array.length built > 0 then
    t.version <- t.version + 1;
  t.built <- built

(* The steps of a build; the last one replaces what is drawn. *)
let steps t (cam : Camera.t) ~later ~need_context ~need_distant_dem ~ground_nan
    ~visible ~context =
  let g_scale = Tree_layer.ground t.frame cam.cy in
  let draw_tier =
    List.fold_left (fun acc (c : chunk_data) -> max acc c.c_tier) (-1) visible
  in
  let vis_ids = Int_tbl.create (max 8 (List.length visible)) in
  List.iter (fun (c : chunk_data) -> Int_tbl.replace vis_ids c.c_id ()) visible;
  let all_by_id = Int_tbl.create 64 in
  List.iter (fun (c : chunk_data) -> Int_tbl.replace all_by_id c.c_id c) visible;
  List.iter
    (fun (c : chunk_data) ->
      if not (Int_tbl.mem all_by_id c.c_id) then Int_tbl.add all_by_id c.c_id c)
    context;
  let same_tier_list = ref [] in
  let by_coarse_tier = Int_tbl.create 4 in
  Int_tbl.iter
    (fun _ (c : chunk_data) ->
      if c.c_tier = draw_tier then same_tier_list := c :: !same_tier_list
      else if c.c_tier < draw_tier then begin
        let prev =
          Option.value ~default:[] (Int_tbl.find_opt by_coarse_tier c.c_tier)
        in
        Int_tbl.replace by_coarse_tier c.c_tier (c :: prev)
      end)
    all_by_id;
  let same_tier_arr = Array.of_list !same_tier_list in
  let known_lines = t.lines in
  let known_paths = lazy (paths_of known_lines) in
  t.lines <- [];
  let lines_of chunks =
    let l = tier_lines known_lines ~known_paths ~g_scale chunks in
    t.lines <- l :: t.lines;
    l
  in
  let fresh_guides = ref [] in
  Int_tbl.iter
    (fun _ cs ->
      if
        List.exists (fun (c : chunk_data) -> not (List.is_empty c.c_tunnels)) cs
      then
        let gs =
          build_tier_guides t ~g_scale ~ground_nan ~need_distant_dem
            (lines_of (Array.of_list cs))
        in
        fresh_guides := gs @ !fresh_guides)
    by_coarse_tier;
  let guides = !fresh_guides @ t.known_guides in
  let tl = lines_of same_tier_arr in
  let chunk_visible =
    Array.map (fun (c : chunk_data) -> Int_tbl.mem vis_ids c.c_id) same_tier_arr
  in
  let none l = Array.length l.items = 0 in
  if none tl.tl_major && none tl.tl_rail && none tl.tl_minor then begin
    t.major_verts <- 0;
    t.rail_verts <- 0;
    t.minor_verts <- 0;
    set_built t [||];
    need_context := false;
    need_distant_dem := false
  end
  else begin
    let rx = cam.cx and ry = cam.cy in
    let b = t.scratch in
    b.len <- 0;
    let built_acc = ref [] in
    let debug_acc = ref [] in
    let emit kind ~is_rail ~hw ~record_labels lines () =
      let chains = Lazy.force lines.chains in
      later
        [
          (fun () ->
            emit_kind t b built_acc debug_acc ~later ~kind ~is_rail ~rx ~ry
              ~g_scale ~ground_nan ~hw ~record_labels ~tier_chunks:same_tier_arr
              ~guides ~need_context ~need_distant_dem
              (visible_chains lines chunk_visible chains));
        ]
    in
    let after_major = ref 0 and after_rail = ref 0 in
    let finish () =
      let same = Array.length same_tier_arr
      and coarse = List.length !fresh_guides
      and known = List.length t.known_guides
      and tunnels = !debug_acc in
      t.debug_last <-
        lazy
          (Printf.sprintf "tier=%d same=%d coarse_guides=%d known=%d | %s"
             draw_tier same coarse known
             (String.concat "; " (List.rev_map (fun f -> f ()) tunnels)));
      t.ref_x <- rx;
      t.ref_y <- ry;
      t.built_g_scale <- g_scale;
      let floats = b.len in
      if floats > 0 then begin
        let arr =
          Gl.typed_array Typed_array.Float32
            (Bigarray.Array1.sub b.data 0 floats)
        in
        let gl = t.gl in
        gl##bindBuffer gl##._ARRAY_BUFFER_ t.vbo;
        gl##bufferData gl##._ARRAY_BUFFER_ arr gl##._DYNAMIC_DRAW_
      end;
      t.major_verts <- !after_major;
      t.rail_verts <- !after_rail - !after_major;
      t.minor_verts <- (b.len / 10) - !after_rail;
      set_built t (Array.of_list !built_acc)
    in
    later
      [
        emit Major ~is_rail:false ~hw:1.6 ~record_labels:true tl.tl_major;
        (fun () -> after_major := b.len / 10);
        emit Rail ~is_rail:true ~hw:0.95 ~record_labels:false tl.tl_rail;
        (fun () -> after_rail := b.len / 10);
        emit Minor ~is_rail:false ~hw:1.15 ~record_labels:true tl.tl_minor;
        finish;
      ]
  end

let step job =
  match job.todo with
  | [] -> true
  | f :: rest ->
      job.todo <- rest;
      f ();
      List.is_empty job.todo

let version t = t.version
let stale t = t.stale

let hide t =
  t.stale <- false;
  t.job <- None;
  t.lines <- [];
  set_built t [||];
  t.cached <- None

let debug_summary t = Lazy.force t.debug_last

let deep_height_at t ~x ~y ~tx ~ty =
  let tunnels = t.built in
  let n_t = Array.length tunnels in
  if n_t = 0 then None
  else begin
    let tol = 18. *. t.built_g_scale in
    let tol2 = tol *. tol in
    let best_z = ref Float.infinity in
    let found = ref false in
    for i = 0 to n_t - 1 do
      let s = Array.unsafe_get tunnels i in
      if
        x >=. s.bt_min_x -. tol
        && x <=. s.bt_max_x +. tol
        && y >=. s.bt_min_y -. tol
        && y <=. s.bt_max_y +. tol
      then begin
        let xs = s.bt_xs and ys = s.bt_ys and zs = s.bt_zs and gs = s.bt_gs in
        let dxs = s.bt_dx and dys = s.bt_dy in
        let segs = Array.length dxs in
        for k = 0 to segs - 1 do
          let dx = dxs.(k) and dy = dys.(k) in
          if Float.abs ((tx *. dx) +. (ty *. dy)) >=. 0.72 then begin
            let x0 = xs.(k) and y0 = ys.(k) in
            let vx = xs.(k + 1) -. x0 and vy = ys.(k + 1) -. y0 in
            let l2 = (vx *. vx) +. (vy *. vy) in
            if l2 >. 1e-10 then begin
              let wx = x -. x0 and wy = y -. y0 in
              let f =
                Float.max 0. (Float.min 1. (((wx *. vx) +. (wy *. vy)) /. l2))
              in
              let px = x0 +. (f *. vx) and py = y0 +. (f *. vy) in
              let rx = x -. px and ry = y -. py in
              if (rx *. rx) +. (ry *. ry) <=. tol2 then begin
                let z = zs.(k) +. (f *. (zs.(k + 1) -. zs.(k))) in
                let g0 = gs.(k) and g1 = gs.(k + 1) in
                if (not (Float.is_nan g0)) && not (Float.is_nan g1) then begin
                  let g = g0 +. (f *. (g1 -. g0)) in
                  if g -. z >=. 25.0 && z <. !best_z then begin
                    best_z := z;
                    found := true
                  end
                end
              end
            end
          end
        done
      end
    done;
    if !found then Some !best_z else None
  end

let draw_3d ?(fast = false) t (cam : Camera.t) ~view_zoom ~tilt
    ~(theme : Map_theme.t) ~h0 ~ground_nan ~ground_stamp ~distant_ground_stamp
    ~context_stamp ~visible ~context =
  if view_zoom <. from_zoom then begin
    hide t;
    (0, 0)
  end
  else begin
    t.stale <- false;
    begin
      let visible_ids =
        List.filter_map
          (fun (c : chunk_data) ->
            if List.is_empty c.c_tunnels then None else Some c.c_id)
          visible
      in
      let same =
        match t.cached with
        | Some c ->
            c.ground_stamp = ground_stamp
            && List.equal Int.equal c.visible_ids visible_ids
            && ((not c.need_context) || c.context_stamp = context_stamp)
            && ((not c.need_distant_dem)
               || c.distant_ground_stamp = distant_ground_stamp)
        | None -> false
      in
      let job, first =
        match t.job with
        | Some job when fast -> (Some job, false)
        | _ ->
            (* Still: from what is there now, at once. *)
            t.job <- None;
            if same then (None, false)
            else if Option.is_some t.cached && not (Rebuild.due t.rebuild ~fast)
            then begin
              t.stale <- true;
              (None, false)
            end
            else begin
              let need_context = ref false and need_distant_dem = ref false in
              let job =
                {
                  todo = [];
                  key =
                    (fun () ->
                      {
                        visible_ids;
                        ground_stamp;
                        context_stamp;
                        distant_ground_stamp;
                        need_context = !need_context;
                        need_distant_dem = !need_distant_dem;
                      });
                }
              in
              let later l = job.todo <- l @ job.todo in
              job.todo <-
                [
                  (fun () ->
                    steps t cam ~later ~need_context ~need_distant_dem
                      ~ground_nan ~visible ~context:(context ()));
                ];
              (Some job, true)
            end
      in
      Option.iter
        (fun job ->
          let fast = fast && Option.is_some t.cached in
          if Rebuild.slice t.rebuild ~first ~fast (fun () -> step job) then begin
            t.job <- None;
            t.cached <- Some (job.key ())
          end
          else begin
            t.job <- Some job;
            t.stale <- true
          end)
        job
    end;
    let draw_major = t.major_verts > 0 in
    let draw_rail = t.rail_verts > 0 && view_zoom >=. rail_from_zoom in
    let draw_minor = t.minor_verts > 0 && view_zoom >=. minor_from_zoom in
    if (not draw_major) && (not draw_rail) && not draw_minor then (0, 0)
    else begin
      let gl = t.gl in
      let pr = Lazy.force t.prog in
      let w = float gl##.drawingBufferWidth
      and h = float gl##.drawingBufferHeight in
      let ppu = Camera.pixels_per_unit cam *. cam.dpr in
      let sx = 2. *. ppu /. w and sy = 2. *. ppu /. h in
      let g = Tree_layer.ground t.frame cam.cy in
      gl##useProgram pr.program;
      Perspective.set gl pr.persp (Some tilt);
      Gl.turned_scale gl pr.u_scale ~cos:cam.cos ~sin:cam.sin ~sx ~sy;
      gl##uniform2f pr.u_centre
        (Js.float (cam.cx -. t.ref_x))
        (Js.float (cam.cy -. t.ref_y));
      gl##uniform1f pr.u_h0 (Js.float h0);
      gl##uniform2f pr.u_half_px (Js.float (0.5 *. w)) (Js.float (0.5 *. h));
      gl##uniform1f pr.u_dpr (Js.float cam.dpr);
      let dark = theme == Map_theme.Dark in
      let eye_d = 0.75 *. cam.height in
      let px_per_metre = g *. Camera.pixels_per_unit cam in
      let haze_dist = Float.max (14_000. *. px_per_metre) (2.4 *. eye_d) in
      let hz_r, hz_g, hz_b =
        if dark then (0.09, 0.11, 0.15) else (0.80, 0.87, 0.93)
      in
      gl##uniform3f pr.u_haze (Js.float hz_r) (Js.float hz_g) (Js.float hz_b);
      gl##uniform2f pr.u_haze_d (Js.float eye_d) (Js.float (1. /. haze_dist));
      let view_ppu = Camera.pixels_per_unit { cam with zoom = view_zoom } in
      let view_px_per_m = g *. view_ppu in
      let target_m = 13.0 /. Float.max 1e-4 view_px_per_m in
      let step_m = Float.pow 2. (Float.round (Float.log2 target_m)) in
      gl##uniform1f pr.u_dash_step_m (Js.float step_m);
      (* X-ray underground pass: only draw where strictly behind terrain/buildings. *)
      gl##enable gl##._DEPTH_TEST_;
      gl##depthFunc gl##._GREATER;
      gl##depthMask Js._false;
      gl##disable gl##._CULL_FACE_;
      gl##enable gl##._BLEND;
      gl##blendFunc gl##._ONE gl##._ONE_MINUS_SRC_ALPHA_;
      gl##bindVertexArray t.vao;
      let calls = ref 0 and tris = ref 0 in
      if draw_major then begin
        let r, gr, bl, a =
          if dark then (0.76, 0.72, 0.68, 0.36) else (0.36, 0.30, 0.26, 0.42)
        in
        gl##uniform4f pr.u_col (Js.float r) (Js.float gr) (Js.float bl)
          (Js.float a);
        gl##drawArrays gl##._TRIANGLES 0 t.major_verts;
        incr calls;
        tris := !tris + (t.major_verts / 3)
      end;
      if draw_rail then begin
        let r, gr, bl, a =
          if dark then (0.68, 0.72, 0.78, 0.34) else (0.34, 0.36, 0.40, 0.36)
        in
        gl##uniform4f pr.u_col (Js.float r) (Js.float gr) (Js.float bl)
          (Js.float a);
        gl##drawArrays gl##._TRIANGLES t.major_verts t.rail_verts;
        incr calls;
        tris := !tris + (t.rail_verts / 3)
      end;
      if draw_minor then begin
        let r, gr, bl, a =
          if dark then (0.72, 0.72, 0.74, 0.30) else (0.40, 0.38, 0.36, 0.34)
        in
        gl##uniform4f pr.u_col (Js.float r) (Js.float gr) (Js.float bl)
          (Js.float a);
        gl##drawArrays gl##._TRIANGLES
          (t.major_verts + t.rail_verts)
          t.minor_verts;
        incr calls;
        tris := !tris + (t.minor_verts / 3)
      end;
      gl##bindVertexArray_ Js.null;
      gl##depthFunc gl##._LESS;
      gl##depthMask Js._true;
      gl##disable gl##._DEPTH_TEST_;
      (!calls, !tris)
    end
  end
