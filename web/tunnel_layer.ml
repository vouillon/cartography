open Js_of_ocaml
open Map_format

type kind = Major | Minor | Rail | Water | Cycleway | Track | Footway
type polyline = { kind : kind; pts : float array }
type end_buf = { mutable e_data : float array; mutable e_len : int }

type chunk_data = {
  c_id : int;
  c_tier : int;
  c_box : Map_chunk.box;
  c_tunnels : polyline list;
  c_road_ends : float array;
  c_rail_ends : float array;
  c_water_ends : float array;
  c_path_ends : float array;
}

let all_kinds = [| Major; Rail; Minor; Water; Cycleway; Track; Footway |]
let num_kinds = Array.length all_kinds

let kind_index = function
  | Major -> 0
  | Rail -> 1
  | Minor -> 2
  | Water -> 3
  | Cycleway -> 4
  | Track -> 5
  | Footway -> 6

let from_zoom = 12.0

let kind_min_zoom = function
  | Major -> from_zoom
  | Rail | Cycleway | Track -> 13.0
  | Minor | Water | Footway -> 14.0

let kind_hw = function
  | Major -> 1.6
  | Water -> 1.4
  | Minor -> 1.15
  | Rail | Track -> 0.95
  | Cycleway -> 0.85
  | Footway -> 0.80

let kind_record_labels = function Rail -> false | _ -> true

let kind_colour ~dark = function
  | Major -> if dark then (0.76, 0.72, 0.68, 0.36) else (0.36, 0.30, 0.26, 0.42)
  | Rail -> if dark then (0.68, 0.72, 0.78, 0.34) else (0.34, 0.36, 0.40, 0.36)
  | Minor -> if dark then (0.72, 0.72, 0.74, 0.30) else (0.40, 0.38, 0.36, 0.34)
  | Water -> if dark then (0.42, 0.68, 0.90, 0.38) else (0.18, 0.48, 0.62, 0.42)
  | Cycleway ->
      if dark then (0.46, 0.66, 0.96, 0.36) else (0.24, 0.36, 0.78, 0.38)
  | Track -> if dark then (0.76, 0.64, 0.46, 0.34) else (0.52, 0.38, 0.14, 0.36)
  | Footway ->
      if dark then (0.84, 0.56, 0.48, 0.34) else (0.68, 0.34, 0.28, 0.36)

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

module Cell_tbl = Hashtbl.Make (struct
  type t = int * int

  let equal (a1, b1) (a2, b2) = a1 = a2 && b1 = b2
  let hash (a, b) = a * 73856093 lxor (b * 19349663) land max_int
end)

type guide = {
  g_kind : kind;
  g_portals : int;
  g_len : float;
  g_min_x : float;
  g_min_y : float;
  g_max_x : float;
  g_max_y : float;
  g_xs : float array;
  g_ys : float array;
  g_zs : float array;
  g_dx : float array;
  g_dy : float array;
  g_boxes : float array Lazy.t;
      (** The boxes of each {!guide_block} segments: x0, y0, x1, y1. *)
  g_tol : float;  (** The largest distance {!g_near} is for. *)
  g_near : int array Cell_tbl.t Lazy.t;
      (** By cell of a grid ({!guide_cell}), the segments within [g_tol] of some
          point there, in order: the tunnels of Paris are of a thousand points,
          each projected on such another. *)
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

let push_v b x y z ox oy oz side hw along slen =
  ensure b 10;
  let o = b.len in
  let a = b.data in
  Bigarray.Array1.unsafe_set a o x;
  Bigarray.Array1.unsafe_set a (o + 1) y;
  Bigarray.Array1.unsafe_set a (o + 2) z;
  Bigarray.Array1.unsafe_set a (o + 3) ox;
  Bigarray.Array1.unsafe_set a (o + 4) oy;
  Bigarray.Array1.unsafe_set a (o + 5) oz;
  Bigarray.Array1.unsafe_set a (o + 6) side;
  Bigarray.Array1.unsafe_set a (o + 7) hw;
  Bigarray.Array1.unsafe_set a (o + 8) along;
  Bigarray.Array1.unsafe_set a (o + 9) slen;
  b.len <- o + 10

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
  kind_first : int array;
  kind_verts : int array;
  mutable cached : cache_key option;
  mutable built : built_tunnel array;
  mutable built_g_scale : float;
  mutable known_guides : guide list;
  mutable debug_last : string;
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
    kind_first = Array.make num_kinds 0;
    kind_verts = Array.make num_kinds 0;
    cached = None;
    built = [||];
    built_g_scale = 1.;
    known_guides = [];
    debug_last = "";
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

let emit_seg b ~x0 ~y0 ~z0 ~x1 ~y1 ~z1 ~hw ~along0 ~along1 ~seg_len_m =
  let sl = Float.max 0.01 seg_len_m in
  let nsl = -.sl in
  push_v b x0 y0 z0 x1 y1 z1 (-1.) hw along0 sl;
  push_v b x0 y0 z0 x1 y1 z1 1. hw along0 sl;
  push_v b x1 y1 z1 x0 y0 z0 1. hw along1 nsl;
  push_v b x0 y0 z0 x1 y1 z1 (-1.) hw along0 sl;
  push_v b x1 y1 z1 x0 y0 z0 1. hw along1 nsl;
  push_v b x1 y1 z1 x0 y0 z0 (-1.) hw along1 nsl

module Int_tbl = Hashtbl.Make (Int)

type chain = {
  mutable alive : bool;
  mutable visible : bool;
  mutable pts : float array;
}

let rev_pts (pts : float array) =
  let n = Array.length pts / 2 in
  let out = Array.make (2 * n) 0. in
  for i = 0 to n - 1 do
    let j = n - 1 - i in
    out.(2 * i) <- pts.(2 * j);
    out.((2 * i) + 1) <- pts.((2 * j) + 1)
  done;
  out

(* Outward unit tangent at an endpoint of [pts] (pointing away from the chain). *)
let end_dir (pts : float array) is_end =
  let n = Array.length pts / 2 in
  if n < 2 then (1., 0.)
  else
    let dx, dy =
      if is_end then
        ( pts.(2 * (n - 1)) -. pts.(2 * (n - 2)),
          pts.((2 * (n - 1)) + 1) -. pts.((2 * (n - 2)) + 1) )
      else (pts.(0) -. pts.(2), pts.(1) -. pts.(3))
    in
    let l = Float.hypot dx dy in
    if l >. 1e-6 then (dx /. l, dy /. l) else (1., 0.)

(* Stitches tunnel segments across chunk borders and shatter-grid cuts into
   continuous portal-to-portal chains. When multiple segments meet at a
   junction, prefers the straightest continuation. *)
let stitch ~g_scale (items : (bool * polyline) list) =
  let arr =
    Array.of_list
      (List.map
         (fun (vis, (pl : polyline)) ->
           { alive = true; visible = vis; pts = pl.pts })
         items)
  in
  let m = Array.length arr in
  if m <= 1 then Array.to_list arr
  else begin
    let snap_r = 4.5 *. g_scale in
    let snap_r2 = snap_r *. snap_r in
    let cell_sz = 6.0 *. g_scale in
    let inv_cell = 1. /. cell_sz in
    let grid : (int * bool) list Cell_tbl.t =
      Cell_tbl.create (max 16 (2 * m))
    in
    let cell_of x y =
      ( int_of_float (Float.floor (x *. inv_cell)),
        int_of_float (Float.floor (y *. inv_cell)) )
    in
    let end_xy c is_end =
      let n = Array.length c.pts / 2 in
      let k = if is_end then n - 1 else 0 in
      (c.pts.(2 * k), c.pts.((2 * k) + 1))
    in
    let add_end idx is_end =
      let x, y = end_xy arr.(idx) is_end in
      let key = cell_of x y in
      let prev = Option.value ~default:[] (Cell_tbl.find_opt grid key) in
      Cell_tbl.replace grid key ((idx, is_end) :: prev)
    in
    for i = 0 to m - 1 do
      add_end i false;
      add_end i true
    done;
    let find_match idx is_end =
      let x, y = end_xy arr.(idx) is_end in
      let dx1, dy1 = end_dir arr.(idx).pts is_end in
      let gx, gy = cell_of x y in
      let best = ref None in
      let best_score = ref Float.neg_infinity in
      for dy = -1 to 1 do
        for dx = -1 to 1 do
          match Cell_tbl.find_opt grid (gx + dx, gy + dy) with
          | None -> ()
          | Some entries ->
              List.iter
                (fun (j, j_end) ->
                  if j <> idx && arr.(j).alive then begin
                    let x2, y2 = end_xy arr.(j) j_end in
                    let ddx = x2 -. x and ddy = y2 -. y in
                    let d2 = (ddx *. ddx) +. (ddy *. ddy) in
                    if d2 <=. snap_r2 then begin
                      (* Outward tangent of [j] should oppose outward tangent of [idx]. *)
                      let dx2, dy2 = end_dir arr.(j).pts j_end in
                      let align = -.((dx1 *. dx2) +. (dy1 *. dy2)) in
                      let score = align -. (0.2 *. d2 /. snap_r2) in
                      if score >. !best_score then begin
                        best_score := score;
                        best := Some (j, j_end)
                      end
                    end
                  end)
                entries
        done
      done;
      !best
    in
    let try_extend idx is_end =
      let rec loop () =
        if arr.(idx).alive then
          match find_match idx is_end with
          | None -> ()
          | Some (j, j_end) ->
              let c1 = arr.(idx) and c2 = arr.(j) in
              if is_end then begin
                let p1 = c1.pts in
                let p2 = if not j_end then c2.pts else rev_pts c2.pts in
                let n1 = Array.length p1 / 2 and n2 = Array.length p2 / 2 in
                let merged = Array.make (2 * (n1 + n2 - 1)) 0. in
                Array.blit p1 0 merged 0 (2 * n1);
                Array.blit p2 2 merged (2 * n1) (2 * (n2 - 1));
                c1.pts <- merged;
                c1.visible <- c1.visible || c2.visible;
                c2.alive <- false;
                add_end idx true
              end
              else begin
                let p1 = c1.pts in
                let p2 = if j_end then c2.pts else rev_pts c2.pts in
                let n2 = Array.length p2 / 2 and n1 = Array.length p1 / 2 in
                let merged = Array.make (2 * (n2 + n1 - 1)) 0. in
                Array.blit p2 0 merged 0 (2 * n2);
                Array.blit p1 2 merged (2 * n2) (2 * (n1 - 1));
                c1.pts <- merged;
                c1.visible <- c1.visible || c2.visible;
                c2.alive <- false;
                add_end idx false
              end;
              loop ()
      in
      loop ()
    in
    for i = 0 to m - 1 do
      if arr.(i).alive then begin
        try_extend i true;
        try_extend i false
      end
    done;
    let out = ref [] in
    for i = m - 1 downto 0 do
      if arr.(i).alive then out := arr.(i) :: !out
    done;
    !out
  end

let smoothstep e0 e1 x =
  if e1 <=. e0 then 1.
  else
    let t = Float.max 0. (Float.min 1. ((x -. e0) /. (e1 -. e0))) in
    t *. t *. (3. -. (2. *. t))

let subdivide (pts : float array) max_step =
  let n = Array.length pts / 2 in
  let xs = ref [] and ys = ref [] and ds = ref [] and orig = ref [] in
  let acc = ref 0. in
  let add x y d is_orig =
    xs := x :: !xs;
    ys := y :: !ys;
    ds := d :: !ds;
    orig := is_orig :: !orig
  in
  add pts.(0) pts.(1) 0. true;
  for i = 0 to n - 2 do
    let x0 = pts.(2 * i) and y0 = pts.((2 * i) + 1) in
    let x1 = pts.(2 * (i + 1)) and y1 = pts.((2 * (i + 1)) + 1) in
    let seg = Float.hypot (x1 -. x0) (y1 -. y0) in
    if seg >. 1e-4 then begin
      let pieces = max 1 (int_of_float (Float.ceil (seg /. max_step))) in
      for k = 1 to pieces do
        let f = float k /. float pieces in
        add
          (x0 +. (f *. (x1 -. x0)))
          (y0 +. (f *. (y1 -. y0)))
          (!acc +. (f *. seg))
          (k = pieces)
      done;
      acc := !acc +. seg
    end
  done;
  ( Array.of_list (List.rev !xs),
    Array.of_list (List.rev !ys),
    Array.of_list (List.rev !ds),
    Array.of_list (List.rev !orig),
    !acc )

(* Batch O(T + R) surface portal check: indexes all tunnel chain endpoints in a
   spatial grid, then scans matching surface endpoints once across overlapping
   chunks. *)
let mark_surface_portals ~snap_r ~kind (tier_chunks : chunk_data array)
    (chains : chain array) =
  let n = Array.length chains in
  let p0 = Array.make n false and p1 = Array.make n false in
  if n = 0 || Array.length tier_chunks = 0 then (p0, p1)
  else begin
    let r2 = snap_r *. snap_r in
    let inv_cell = 1. /. snap_r in
    let grid : (int * bool * float * float) list Cell_tbl.t =
      Cell_tbl.create (max 16 (2 * n))
    in
    let min_x = ref Float.infinity
    and min_y = ref Float.infinity
    and max_x = ref Float.neg_infinity
    and max_y = ref Float.neg_infinity in
    let insert idx is_end x y =
      if x <. !min_x then min_x := x;
      if x >. !max_x then max_x := x;
      if y <. !min_y then min_y := y;
      if y >. !max_y then max_y := y;
      let key =
        ( int_of_float (Float.floor (x *. inv_cell)),
          int_of_float (Float.floor (y *. inv_cell)) )
      in
      let prev = Option.value ~default:[] (Cell_tbl.find_opt grid key) in
      Cell_tbl.replace grid key ((idx, is_end, x, y) :: prev)
    in
    for i = 0 to n - 1 do
      let pts = chains.(i).pts in
      let np = Array.length pts / 2 in
      if np >= 2 then begin
        insert i false pts.(0) pts.(1);
        insert i true pts.(2 * (np - 1)) pts.((2 * (np - 1)) + 1)
      end
    done;
    let bx0 = !min_x -. snap_r
    and by0 = !min_y -. snap_r
    and bx1 = !max_x +. snap_r
    and by1 = !max_y +. snap_r in
    let scan_ends (ends : float array) =
      let m = Array.length ends in
      let j = ref 0 in
      while !j < m do
        let ex = Array.unsafe_get ends !j
        and ey = Array.unsafe_get ends (!j + 1) in
        if ex >=. bx0 && ex <=. bx1 && ey >=. by0 && ey <=. by1 then begin
          let gx = int_of_float (Float.floor (ex *. inv_cell))
          and gy = int_of_float (Float.floor (ey *. inv_cell)) in
          for dy = -1 to 1 do
            for dx = -1 to 1 do
              match Cell_tbl.find_opt grid (gx + dx, gy + dy) with
              | None -> ()
              | Some entries ->
                  List.iter
                    (fun (idx, is_end, px, py) ->
                      let hit = if is_end then p1.(idx) else p0.(idx) in
                      if not hit then begin
                        let ddx = ex -. px and ddy = ey -. py in
                        if (ddx *. ddx) +. (ddy *. ddy) <=. r2 then
                          if is_end then p1.(idx) <- true else p0.(idx) <- true
                      end)
                    entries
            done
          done
        end;
        j := !j + 2
      done
    in
    let nc = Array.length tier_chunks in
    for ci = 0 to nc - 1 do
      let c = Array.unsafe_get tier_chunks ci in
      let b = c.c_box in
      if
        b.max_x >=. bx0 && b.min_x <=. bx1 && b.max_y >=. by0 && b.min_y <=. by1
      then
        match kind with
        | Major | Minor -> scan_ends c.c_road_ends
        | Rail -> scan_ends c.c_rail_ends
        | Water -> scan_ends c.c_water_ends
        | Cycleway | Track | Footway ->
            scan_ends c.c_path_ends;
            scan_ends c.c_road_ends
    done;
    (p0, p1)
  end

let guide_cell tol = 3. *. tol
let guide_block = 16

let segment_boxes xs ys =
  let segs = Array.length xs - 1 in
  let n = ((max 1 segs - 1) / guide_block) + 1 in
  let boxes = Array.make (4 * n) 0. in
  for i = 0 to n - 1 do
    let x0 = ref Float.infinity and y0 = ref Float.infinity in
    let x1 = ref Float.neg_infinity and y1 = ref Float.neg_infinity in
    for k = i * guide_block to min segs ((i + 1) * guide_block) do
      x0 := Float.min !x0 xs.(k);
      x1 := Float.max !x1 xs.(k);
      y0 := Float.min !y0 ys.(k);
      y1 := Float.max !y1 ys.(k)
    done;
    boxes.(4 * i) <- !x0;
    boxes.((4 * i) + 1) <- !y0;
    boxes.((4 * i) + 2) <- !x1;
    boxes.((4 * i) + 3) <- !y1
  done;
  boxes

let near_segments ~tol xs ys =
  let inv = 1. /. guide_cell tol in
  let cell v = int_of_float (Float.floor (v *. inv)) in
  let lists = Cell_tbl.create 64 in
  for k = Array.length xs - 2 downto 0 do
    let x0 = Float.min xs.(k) xs.(k + 1) and x1 = Float.max xs.(k) xs.(k + 1) in
    let y0 = Float.min ys.(k) ys.(k + 1) and y1 = Float.max ys.(k) ys.(k + 1) in
    for cy = cell (y0 -. tol) to cell (y1 +. tol) do
      for cx = cell (x0 -. tol) to cell (x1 +. tol) do
        let l = Option.value ~default:[] (Cell_tbl.find_opt lists (cx, cy)) in
        Cell_tbl.replace lists (cx, cy) (k :: l)
      done
    done
  done;
  let near = Cell_tbl.create (Cell_tbl.length lists) in
  Cell_tbl.iter (fun c l -> Cell_tbl.replace near c (Array.of_list l)) lists;
  near

let project_onto_guide ~tol (g : guide) ~x ~y ~dx ~dy =
  let tol2 = tol *. tol in
  let xs = g.g_xs and ys = g.g_ys and zs = g.g_zs in
  let dxs = g.g_dx and dys = g.g_dy in
  let segs = Array.length dxs in
  let best_d2 = ref Float.infinity in
  let best_z = ref Float.nan in
  let try_segment k =
    let gdx = dxs.(k) and gdy = dys.(k) in
    if Float.abs ((dx *. gdx) +. (dy *. gdy)) >=. 0.65 then begin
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
        let d2 = (rx *. rx) +. (ry *. ry) in
        if d2 <=. tol2 && d2 <. !best_d2 then begin
          best_d2 := d2;
          best_z := zs.(k) +. (f *. (zs.(k + 1) -. zs.(k)))
        end
      end
    end
  in
  if tol <=. g.g_tol then begin
    let inv = 1. /. guide_cell g.g_tol in
    let cell v = int_of_float (Float.floor (v *. inv)) in
    match Cell_tbl.find_opt (Lazy.force g.g_near) (cell x, cell y) with
    | Some near -> Array.iter try_segment near
    | None -> ()
  end
  else
    for k = 0 to segs - 1 do
      try_segment k
    done;
  if Float.is_nan !best_z then None else Some (!best_z, !best_d2)

let sample_guide_unaligned (g : guide) ~x ~y =
  let xs = g.g_xs and ys = g.g_ys and zs = g.g_zs in
  let segs = Array.length xs - 1 in
  let best_d2 = ref Float.infinity in
  let best_z = ref zs.(0) in
  let boxes = Lazy.force g.g_boxes in
  let outside v a b = Float.max 0. (Float.max (a -. v) (v -. b)) in
  let search k =
    let x0 = xs.(k) and y0 = ys.(k) in
    let vx = xs.(k + 1) -. x0 and vy = ys.(k + 1) -. y0 in
    let l2 = (vx *. vx) +. (vy *. vy) in
    if l2 >. 1e-6 then begin
      let wx = x -. x0 and wy = y -. y0 in
      let f = Float.max 0. (Float.min 1. (((wx *. vx) +. (wy *. vy)) /. l2)) in
      let px = x0 +. (f *. vx) and py = y0 +. (f *. vy) in
      let rx = x -. px and ry = y -. py in
      let d2 = (rx *. rx) +. (ry *. ry) in
      if d2 <. !best_d2 then begin
        best_d2 := d2;
        best_z := zs.(k) +. (f *. (zs.(k + 1) -. zs.(k)))
      end
    end
  in
  for i = 0 to (segs - 1) / guide_block do
    let ex = outside x boxes.(4 * i) boxes.((4 * i) + 2)
    and ey = outside y boxes.((4 * i) + 1) boxes.((4 * i) + 3) in
    (* A little less, for the rounding: the same segment as if all were tried. *)
    if ((ex *. ex) +. (ey *. ey)) *. 0.999 <. !best_d2 then
      for k = i * guide_block to min segs ((i + 1) * guide_block) - 1 do
        search k
      done
  done;
  !best_z

let chain_matches_guide ~tol (g : guide) ~min_x ~min_y ~max_x ~max_y ~xs ~ys
    ~dxs ~dys =
  if
    max_x <. g.g_min_x -. tol
    || min_x >. g.g_max_x +. tol
    || max_y <. g.g_min_y -. tol
    || min_y >. g.g_max_y +. tol
  then None
  else
    let n = Array.length xs in
    let segs = Array.length dxs in
    if n < 2 || segs < 1 then None
    else begin
      let samples = min 5 n in
      let hits = ref 0 and sum_d2 = ref 0. in
      for s = 0 to samples - 1 do
        let k = if samples = 1 then 0 else s * (n - 1) / (samples - 1) in
        let sk = min k (segs - 1) in
        match
          project_onto_guide ~tol g ~x:xs.(k) ~y:ys.(k) ~dx:dxs.(sk)
            ~dy:dys.(sk)
        with
        | Some (_, d2) ->
            incr hits;
            sum_d2 := !sum_d2 +. d2
        | None -> ()
      done;
      if !hits * 5 >= samples * 3 then Some (!sum_d2 /. float !hits) else None
    end

let find_guide ~tol ~kind ~own_portals ~own_len ~g_scale ~min_x ~min_y ~max_x
    ~max_y ~xs ~ys ~dxs ~dys guides =
  let best = ref None in
  let best_p = ref (-1) in
  let best_len = ref 0. in
  let best_d2 = ref Float.infinity in
  let min_extra = 50. *. g_scale in
  List.iter
    (fun (g : guide) ->
      let better_than_own =
        g.g_portals > own_portals
        || g.g_portals = 0 && own_portals = 0
           && g.g_len >. own_len +. min_extra
      in
      if g.g_kind == kind && better_than_own then
        match
          chain_matches_guide ~tol g ~min_x ~min_y ~max_x ~max_y ~xs ~ys ~dxs
            ~dys
        with
        | Some d2 ->
            let better =
              g.g_portals > !best_p
              || g.g_portals = !best_p
                 && (g.g_len >. !best_len +. min_extra
                    || Float.abs (g.g_len -. !best_len) <=. min_extra
                       && d2 <. !best_d2)
            in
            if better then begin
              best := Some g;
              best_p := g.g_portals;
              best_len := g.g_len;
              best_d2 := d2
            end
        | None -> ())
    guides;
  !best

let make_guide ~tol ~kind ~portals ~total_merc ~xs ~ys ~ds ~h_start ~h_end =
  let n = Array.length xs in
  let zs = Array.make n 0. in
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
    if y >. !max_y then max_y := y;
    let f = if total_merc >. 1e-6 then ds.(k) /. total_merc else 0. in
    zs.(k) <- ((1. -. f) *. h_start) +. (f *. h_end)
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
  let g_tol = 1.1 *. tol in
  {
    g_kind = kind;
    g_portals = portals;
    g_len = total_merc;
    g_min_x = !min_x;
    g_min_y = !min_y;
    g_max_x = !max_x;
    g_max_y = !max_y;
    g_xs = xs;
    g_ys = ys;
    g_zs = zs;
    g_dx = dxs;
    g_dy = dys;
    g_tol;
    g_boxes = lazy (segment_boxes xs ys);
    g_near = lazy (near_segments ~tol:g_tol xs ys);
  }

let remember_guide t ~g_scale (g_new : guide) =
  if g_new.g_len <. 350. *. g_scale then ()
  else begin
    let tol = 45. *. g_scale in
    let replaced = ref false in
    let updated =
      List.map
        (fun (g : guide) ->
          if !replaced || g.g_kind != g_new.g_kind then g
          else
            let overlaps =
              Option.is_some
                (chain_matches_guide ~tol g ~min_x:g_new.g_min_x
                   ~min_y:g_new.g_min_y ~max_x:g_new.g_max_x
                   ~max_y:g_new.g_max_y ~xs:g_new.g_xs ~ys:g_new.g_ys
                   ~dxs:g_new.g_dx ~dys:g_new.g_dy)
              || Option.is_some
                   (chain_matches_guide ~tol g_new ~min_x:g.g_min_x
                      ~min_y:g.g_min_y ~max_x:g.g_max_x ~max_y:g.g_max_y
                      ~xs:g.g_xs ~ys:g.g_ys ~dxs:g.g_dx ~dys:g.g_dy)
            in
            if not overlaps then g
            else begin
              replaced := true;
              if g.g_portals > g_new.g_portals then g
              else if
                g.g_portals = g_new.g_portals
                && g.g_len >. g_new.g_len +. (50. *. g_scale)
              then g
              else g_new
            end)
        t.known_guides
    in
    let next = if !replaced then updated else g_new :: updated in
    let rec take n acc = function
      | [] -> List.rev acc
      | _ when n <= 0 -> List.rev acc
      | x :: xs -> take (n - 1) (x :: acc) xs
    in
    t.known_guides <- take 64 [] next
  end

let chain_relief ~ground_nan (pts : float array) =
  let np = Array.length pts / 2 in
  let lo = ref Float.infinity
  and hi = ref Float.neg_infinity
  and any_nan = ref false in
  let sample k =
    let g = ground_nan pts.(2 * k) pts.((2 * k) + 1) in
    if Float.is_nan g then any_nan := true
    else begin
      if g <. !lo then lo := g;
      if g >. !hi then hi := g
    end
  in
  if np >= 2 then begin
    let samples = min 5 np in
    for s = 0 to samples - 1 do
      let k = if samples = 1 then 0 else s * (np - 1) / (samples - 1) in
      sample k
    done;
    if np = 2 then begin
      let xm = 0.5 *. (pts.(0) +. pts.(2))
      and ym = 0.5 *. (pts.(1) +. pts.(3)) in
      let g = ground_nan xm ym in
      if Float.is_nan g then any_nan := true
      else begin
        if g <. !lo then lo := g;
        if g >. !hi then hi := g
      end
    end
  end;
  let relief = if Float.is_finite !lo then !hi -. !lo else 0. in
  (relief, !any_nan)

let build_tier_guides t ~g_scale ~ground_nan ~need_distant_dem
    (tier_chunks : chunk_data array) =
  let by_kind = Array.make num_kinds [] in
  Array.iter
    (fun (c : chunk_data) ->
      List.iter
        (fun (pl : polyline) ->
          let ki = kind_index pl.kind in
          by_kind.(ki) <- (true, pl) :: by_kind.(ki))
        c.c_tunnels)
    tier_chunks;
  let snap_r = 4.5 *. g_scale in
  let max_step = 160. *. g_scale in
  let min_guide_len = 350. *. g_scale in
  let guides = ref [] in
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
  in
  let process kind items =
    if not (List.is_empty items) then begin
      (* Only build cross-tier guides for long tunnels passing through hilly/
         mountain terrain (relief >= 15 m or incomplete DEM). Flat urban
         tunnels never need guides. *)
      let chains =
        stitch ~g_scale items
        |> List.filter (fun (ch : chain) ->
            chain_len ch.pts >=. min_guide_len
            &&
            let relief, any_nan = chain_relief ~ground_nan ch.pts in
            relief >=. 15.0 || any_nan)
        |> Array.of_list
      in
      let p0_arr, p1_arr =
        mark_surface_portals ~snap_r ~kind tier_chunks chains
      in
      for idx = 0 to Array.length chains - 1 do
        let ch = chains.(idx) in
        let xs, ys, ds, _, total_merc = subdivide ch.pts max_step in
        let n = Array.length xs in
        if n >= 2 && total_merc >=. min_guide_len then begin
          let p0 = p0_arr.(idx) and p1 = p1_arr.(idx) in
          let g0 = ground_nan xs.(0) ys.(0) in
          let g1 = ground_nan xs.(n - 1) ys.(n - 1) in
          if (p0 && Float.is_nan g0) || (p1 && Float.is_nan g1) then
            need_distant_dem := true;
          let h0_ok = p0 && not (Float.is_nan g0)
          and h1_ok = p1 && not (Float.is_nan g1) in
          if h0_ok || h1_ok then begin
            let portals, h_start, h_end =
              if h0_ok && h1_ok then (2, g0, g1)
              else if h0_ok then (1, g0, g0)
              else (1, g1, g1)
            in
            let g =
              make_guide ~tol:(45. *. g_scale) ~kind ~portals ~total_merc ~xs
                ~ys ~ds ~h_start ~h_end
            in
            guides := g :: !guides;
            remember_guide t ~g_scale g
          end
          else if (not (Float.is_nan g0)) && not (Float.is_nan g1) then begin
            let lo = ref (Float.min g0 g1) in
            for k = 1 to n - 2 do
              let gk = ground_nan xs.(k) ys.(k) in
              if (not (Float.is_nan gk)) && gk <. !lo then lo := gk
            done;
            let h = !lo -. 4.0 in
            let g =
              make_guide ~tol:(45. *. g_scale) ~kind ~portals:0 ~total_merc ~xs
                ~ys ~ds ~h_start:h ~h_end:h
            in
            guides := g :: !guides;
            remember_guide t ~g_scale g
          end
          else need_distant_dem := true
        end
      done
    end
  in
  Array.iteri (fun ki kind -> process kind by_kind.(ki)) all_kinds;
  !guides

(* In steps, given to [later], which puts them before those that follow. *)
let emit_kind t b built_acc debug_acc ~later ~kind ~rx ~ry ~g_scale ~ground_nan
    ~hw ~record_labels ~tier_chunks ~guides ~need_context ~need_distant_dem
    (chains : chain list) =
  let vis_chains =
    Array.of_list (List.filter (fun (ch : chain) -> ch.visible) chains)
  in
  let n_vis = Array.length vis_chains in
  if n_vis > 0 then begin
    let max_step = 60. *. g_scale in
    let snap_r = 4.5 *. g_scale in
    let guide_tol = 45. *. g_scale in
    let has_guides = not (List.is_empty guides) in
    (* Partition visible chains into fast flat-terrain tunnels (zero portal hash,
     zero subdivision, zero guide matching) and hilly/mountain tunnels. *)
    let hilly_idx = ref [] in
    let emit_flat (ch : chain) =
      let pts = ch.pts in
      let np = Array.length pts / 2 in
      if np >= 2 then begin
        let x0 = pts.(0) and y0 = pts.(1) in
        let x1 = pts.(2) and y1 = pts.(3) in
        let dx0 = x1 -. x0 and dy0 = y1 -. y0 in
        let l0 = Float.hypot dx0 dy0 in
        let ux = if l0 >. 1e-5 then dx0 /. l0 else 1.
        and uy = if l0 >. 1e-5 then dy0 /. l0 else 0. in
        let along_acc = ref (((x0 *. ux) +. (y0 *. uy)) /. g_scale) in
        let px = ref x0 and py = ref y0 in
        let g0 = ground_nan x0 y0 in
        if not (Float.is_nan g0) then begin
          let pz = ref (g0 -. 4.0) in
          let line_to nx ny nz =
            let vx = nx -. !px and vy = ny -. !py in
            let seg_m =
              Float.hypot (Float.hypot vx vy /. g_scale) (nz -. !pz)
            in
            let a0 = !along_acc in
            let a1 = a0 +. seg_m in
            along_acc := a1;
            emit_seg b ~x0:(!px -. rx) ~y0:(!py -. ry) ~z0:!pz ~x1:(nx -. rx)
              ~y1:(ny -. ry) ~z1:nz ~hw ~along0:a0 ~along1:a1 ~seg_len_m:seg_m;
            px := nx;
            py := ny;
            pz := nz
          in
          for k = 1 to np - 1 do
            let nx = pts.(2 * k) and ny = pts.((2 * k) + 1) in
            let vx = nx -. !px and vy = ny -. !py in
            let seg_xy = Float.hypot vx vy in
            if seg_xy >. 1e-4 then begin
              let gk = ground_nan nx ny in
              let nz = if Float.is_nan gk then !pz else gk -. 4.0 in
              (* Only seen below the ground: under a dip between two points of the
                 line too. *)
              let x0 = !px and y0 = !py in
              let pieces = int_of_float (Float.ceil (seg_xy /. max_step)) in
              for j = 1 to pieces - 1 do
                let f = float j /. float pieces in
                let x = x0 +. (f *. vx) and y = y0 +. (f *. vy) in
                let g = ground_nan x y in
                if not (Float.is_nan g) then begin
                  let left = Float.hypot (nx -. !px) (ny -. !py) in
                  let done_ = Float.hypot (x -. !px) (y -. !py) in
                  let z = !pz +. (done_ /. left *. (nz -. !pz)) in
                  if z >. g -. 1.5 then line_to x y (g -. 4.0)
                end
              done;
              line_to nx ny nz
            end
          done
        end
      end
    in
    let sort_out idx =
      let ch = vis_chains.(idx) in
      let relief, any_nan = chain_relief ~ground_nan ch.pts in
      let near_guide =
        has_guides
        &&
        let pts = ch.pts in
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
              g.g_kind == kind
              && hi_x >=. g.g_min_x -. pad
              && lo_x <=. g.g_max_x +. pad
              && hi_y >=. g.g_min_y -. pad
              && lo_y <=. g.g_max_y +. pad)
            guides
      in
      if relief >=. 12.0 || any_nan || near_guide then
        hilly_idx := idx :: !hilly_idx
      else emit_flat ch
    in
    let emit_hilly () =
      let hilly_chains =
        Array.of_list
          (List.map (fun idx -> vis_chains.(idx)) (List.rev !hilly_idx))
      in
      let n_hilly = Array.length hilly_chains in
      if n_hilly > 0 then begin
        let p0_arr, p1_arr =
          mark_surface_portals ~snap_r ~kind tier_chunks hilly_chains
        in
        let emit idx =
          let ch = hilly_chains.(idx) in
          let xs, ys, ds, orig, total_merc = subdivide ch.pts max_step in
          let n = Array.length xs in
          let total_m = total_merc /. g_scale in
          if n >= 2 && total_m >. 2.0 then begin
            let gs = Array.init n (fun k -> ground_nan xs.(k) ys.(k)) in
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
            let p0 = p0_arr.(idx) and p1 = p1_arr.(idx) in
            if (p0 && Float.is_nan gs.(0)) || (p1 && Float.is_nan gs.(n - 1))
            then need_distant_dem := true;
            let h0_ok = p0 && not (Float.is_nan gs.(0))
            and h1_ok = p1 && not (Float.is_nan gs.(n - 1)) in
            let own_portals =
              (if h0_ok then 1 else 0) + if h1_ok then 1 else 0
            in
            let matched_guide =
              if own_portals >= 2 || List.is_empty guides || total_m <. 80. then
                None
              else
                find_guide ~tol:guide_tol ~kind ~own_portals ~own_len:total_merc
                  ~g_scale ~min_x:!min_x ~min_y:!min_y ~max_x:!max_x
                  ~max_y:!max_y ~xs ~ys ~dxs ~dys guides
            in
            let eff_portals =
              match matched_guide with
              | Some g -> g.g_portals
              | None -> own_portals
            in
            if eff_portals < 2 && total_m >=. 350. then need_context := true;
            if
              eff_portals = 0 && (Float.is_nan gs.(0) || Float.is_nan gs.(n - 1))
            then need_distant_dem := true;
            let fallback_h, g_relief =
              let lo = ref Float.infinity and hi = ref Float.neg_infinity in
              for k = 0 to n - 1 do
                let g = gs.(k) in
                if not (Float.is_nan g) then begin
                  if g <. !lo then lo := g;
                  if g >. !hi then hi := g
                end
              done;
              if Float.is_finite !lo then (!lo -. 4.0, !hi -. !lo)
              else (Float.nan, 0.)
            in
            if own_portals >= 1 && total_m >=. 350. && g_relief >=. 15.0 then begin
              let h_s, h_e =
                if h0_ok && h1_ok then (gs.(0), gs.(n - 1))
                else if h0_ok then (gs.(0), gs.(0))
                else (gs.(n - 1), gs.(n - 1))
              in
              remember_guide t ~g_scale
                (make_guide ~tol:(45. *. g_scale) ~kind ~portals:own_portals
                   ~total_merc ~xs ~ys ~ds ~h_start:h_s ~h_end:h_e)
            end
            else if
              Option.is_none matched_guide
              && total_m >=. 350. && g_relief >=. 15.0
              && (not (Float.is_nan gs.(0)))
              && (not (Float.is_nan gs.(n - 1)))
              && not (Float.is_nan fallback_h)
            then
              remember_guide t ~g_scale
                (make_guide ~tol:(45. *. g_scale) ~kind ~portals:0 ~total_merc
                   ~xs ~ys ~ds ~h_start:fallback_h ~h_end:fallback_h);
            (* No height known here: the ground is drawn at sea level (Camera.ground),
             and these just below until the heights come, if they do. *)
            let no_ground = Float.is_nan fallback_h in
            if no_ground then need_distant_dem := true;
            begin
              let zs = Array.make n 0. in
              let keep = Array.make n false in
              let max_overburden = ref 0. in
              let ramp_m = Float.min 14.0 (0.25 *. total_m) in
              for k = 0 to n - 1 do
                let d_m = ds.(k) /. g_scale in
                let f = ds.(k) /. total_merc in
                let z_lin =
                  match matched_guide with
                  | _ when no_ground -> -4.0
                  | Some g -> (
                      let sk = min k (n - 2) in
                      match
                        project_onto_guide ~tol:guide_tol g ~x:xs.(k) ~y:ys.(k)
                          ~dx:dxs.(sk) ~dy:dys.(sk)
                      with
                      | Some (z, _) -> z
                      | None -> sample_guide_unaligned g ~x:xs.(k) ~y:ys.(k))
                  | None ->
                      if h0_ok && h1_ok then
                        ((1. -. f) *. gs.(0)) +. (f *. gs.(n - 1))
                      else if h0_ok then gs.(0)
                      else if h1_ok then gs.(n - 1)
                      else fallback_h
                in
                let rs = if h0_ok then smoothstep 0. ramp_m d_m else 1. in
                let re =
                  if h1_ok then smoothstep 0. ramp_m (total_m -. d_m) else 1.
                in
                let min_depth = 1.5 +. (2.5 *. rs *. re) in
                let gk = gs.(k) in
                let z =
                  if Float.is_nan gk then z_lin
                  else Float.min z_lin (gk -. min_depth)
                in
                zs.(k) <- z;
                keep.(k) <-
                  k = 0
                  || k = n - 1
                  || orig.(k)
                  || Float.abs (z -. z_lin) >. 0.5;
                if not (Float.is_nan gk) then begin
                  let ob = gk -. z in
                  if ob >. !max_overburden then max_overburden := ob
                end
              done;
              (* Anchor dash phase in world space along the tunnel's initial axis
             so adding/removing chunks never shifts dashes on straight tunnels. *)
              let along_acc =
                ref (((xs.(0) *. dxs.(0)) +. (ys.(0) *. dys.(0))) /. g_scale)
              in
              let prev = ref 0 in
              for k = 1 to n - 1 do
                if keep.(k) then begin
                  let p = !prev in
                  let vx = xs.(k) -. xs.(p) and vy = ys.(k) -. ys.(p) in
                  let seg_xy_m = Float.hypot vx vy /. g_scale in
                  let dz = zs.(k) -. zs.(p) in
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
                    ~z1:zs.(k) ~hw ~along0:a0 ~along1:a1 ~seg_len_m:seg_m;
                  prev := k
                end
              done;
              if record_labels && !max_overburden >=. 25.0 then
                built_acc :=
                  {
                    bt_min_x = !min_x;
                    bt_min_y = !min_y;
                    bt_max_x = !max_x;
                    bt_max_y = !max_y;
                    bt_xs = xs;
                    bt_ys = ys;
                    bt_zs = zs;
                    bt_gs = gs;
                    bt_dx = dxs;
                    bt_dy = dys;
                  }
                  :: !built_acc;
              if total_m >=. 500. then
                debug_acc :=
                  Printf.sprintf
                    "len=%.0fm p0=%b(g=%.0f) p1=%b(g=%.0f) own=%d eff=%d g=%b \
                     z=%.0f..%.0f ob=%.0f"
                    total_m p0 gs.(0) p1
                    gs.(n - 1)
                    own_portals eff_portals
                    (Option.is_some matched_guide)
                    zs.(0)
                    zs.(n - 1)
                    !max_overburden
                  :: !debug_acc
            end
          end
        in
        later (List.init n_hilly (fun idx () -> emit idx))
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
  let fresh_guides = ref [] in
  Int_tbl.iter
    (fun _ cs ->
      if
        List.exists (fun (c : chunk_data) -> not (List.is_empty c.c_tunnels)) cs
      then
        let gs =
          build_tier_guides t ~g_scale ~ground_nan ~need_distant_dem
            (Array.of_list cs)
        in
        fresh_guides := gs @ !fresh_guides)
    by_coarse_tier;
  let guides = !fresh_guides @ t.known_guides in
  let by_kind = Array.make num_kinds [] in
  let any_in = ref false in
  Array.iter
    (fun (c : chunk_data) ->
      let vis = Int_tbl.mem vis_ids c.c_id in
      List.iter
        (fun (pl : polyline) ->
          let ki = kind_index pl.kind in
          by_kind.(ki) <- (vis, pl) :: by_kind.(ki);
          any_in := true)
        c.c_tunnels)
    same_tier_arr;
  if not !any_in then begin
    Array.fill t.kind_first 0 num_kinds 0;
    Array.fill t.kind_verts 0 num_kinds 0;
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
    let starts = Array.make num_kinds 0 and counts = Array.make num_kinds 0 in
    let emit ki kind () =
      let items = by_kind.(ki) in
      starts.(ki) <- b.len / 10;
      if not (List.is_empty items) then begin
        let chains = stitch ~g_scale items in
        later
          [
            (fun () ->
              emit_kind t b built_acc debug_acc ~later ~kind ~rx ~ry ~g_scale
                ~ground_nan ~hw:(kind_hw kind)
                ~record_labels:(kind_record_labels kind)
                ~tier_chunks:same_tier_arr ~guides ~need_context
                ~need_distant_dem chains);
          ]
      end
    in
    let record_end ki () = counts.(ki) <- (b.len / 10) - starts.(ki) in
    let finish () =
      t.debug_last <-
        Printf.sprintf "tier=%d same=%d coarse_guides=%d known=%d | %s"
          draw_tier
          (Array.length same_tier_arr)
          (List.length !fresh_guides)
          (List.length t.known_guides)
          (String.concat "; " (List.rev !debug_acc));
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
      Array.blit starts 0 t.kind_first 0 num_kinds;
      Array.blit counts 0 t.kind_verts 0 num_kinds;
      set_built t (Array.of_list !built_acc)
    in
    let kind_steps =
      Array.to_list all_kinds
      |> List.concat_map (fun kind ->
          let ki = kind_index kind in
          [ emit ki kind; record_end ki ])
    in
    later (kind_steps @ [ finish ])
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
  set_built t [||];
  t.cached <- None

let debug_summary t = t.debug_last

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
    let any_draw = ref false in
    for ki = 0 to num_kinds - 1 do
      if t.kind_verts.(ki) > 0 && view_zoom >=. kind_min_zoom all_kinds.(ki)
      then any_draw := true
    done;
    if not !any_draw then (0, 0)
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
      for ki = 0 to num_kinds - 1 do
        let verts = t.kind_verts.(ki) in
        let kind = all_kinds.(ki) in
        if verts > 0 && view_zoom >=. kind_min_zoom kind then begin
          let r, gr, bl, a = kind_colour ~dark kind in
          gl##uniform4f pr.u_col (Js.float r) (Js.float gr) (Js.float bl)
            (Js.float a);
          gl##drawArrays gl##._TRIANGLES t.kind_first.(ki) verts;
          incr calls;
          tris := !tris + (verts / 3)
        end
      done;
      gl##bindVertexArray_ Js.null;
      gl##depthFunc gl##._LESS;
      gl##depthMask Js._true;
      gl##disable gl##._DEPTH_TEST_;
      (!calls, !tris)
    end
  end
