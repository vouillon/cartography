open Js_of_ocaml
open Map_format

type kind = Major | Minor | Rail

type polyline = {
  kind : kind;
  pts : float array;
  start_edge : bool;
  end_edge : bool;
}

let from_zoom = 12.0
let rail_from_zoom = 13.0
let minor_from_zoom = 14.0

let vertex =
  "#version 300 es\nprecision highp float;\n" ^ Perspective.glsl
  ^ {|
layout(location = 0) in vec3 a_pos;    // dx_merc, dy_merc, h_abs (metres)
layout(location = 1) in vec3 a_other;  // other endpoint of segment
layout(location = 2) in vec4 a_side;   // (side {-1,+1}, core_hw_css, along_m, signed seg_len_m)
uniform vec2 u_centre;
uniform mat2 u_scale;
uniform float u_h0;
uniform vec2 u_half_px;                // half viewport in device pixels
uniform highp float u_dpr;
out float v_across;                    // signed across distance, device pixels
out highp float v_along;
out float v_px_per_m;                  // device pixels per metre along segment
out float v_core_hw;
out float v_core_ink;
out float v_away;
void main() {
  vec2 p0 = u_scale * (a_pos.xy - u_centre);
  vec2 p1 = u_scale * (a_other.xy - u_centre);
  vec4 c0 = u_tilt * vec4(p0, a_pos.z - u_h0, 1.0);
  vec4 c1 = u_tilt * vec4(p1, a_other.z - u_h0, 1.0);
  float w_min = 0.02;
  if (c0.w <= w_min && c1.w <= w_min) {
    gl_Position = vec4(2.0, 2.0, 2.0, 1.0);
    v_across = 0.0; v_along = 0.0; v_px_per_m = 0.0;
    v_core_hw = 0.0; v_core_ink = 0.0; v_away = 0.0;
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
  v_away = c0.w;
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
in float v_away;
uniform vec4 u_col;
uniform highp float u_dpr;
uniform highp float u_dash_step_m;
uniform vec4 u_haze;
uniform float u_eye_d;
out vec4 o;
void main() {
  float d_across = abs(v_across);
  float across_a = clamp(v_core_hw + 0.5 - d_across, 0.0, 1.0) * v_core_ink;
  // Perspective-stable power-of-2 dashed X-ray pattern: world-pinned along
  // the tunnel axis with smooth octave crossfade in the distance.
  float base_px = u_dash_step_m * v_px_per_m;
  float oct_f = max(0.0, log2((13.0 * u_dpr) / max(1e-3, base_px)));
  float oct = floor(oct_f);
  float frac = oct_f - oct;
  highp float step_lo = u_dash_step_m * exp2(oct);
  highp float step_hi = step_lo * 2.0;
  highp float du_lo = abs(mod(v_along, step_lo) - 0.5 * step_lo);
  float hd_lo = 0.27 * step_lo * v_px_per_m;
  float d_lo = clamp(hd_lo + 0.5 - du_lo * v_px_per_m, 0.0, 1.0);
  highp float du_hi = abs(mod(v_along, step_hi) - 0.5 * step_hi);
  float hd_hi = 0.27 * step_hi * v_px_per_m;
  float d_hi = clamp(hd_hi + 0.5 - du_hi * v_px_per_m, 0.0, 1.0);
  float dash_a = mix(d_lo, d_hi, smoothstep(0.2, 0.8, frac));
  float a = across_a * dash_a * u_col.a;
  if (a <= 0.005) discard;
  float haze = 1.0 - exp(-pow(max(0.0, v_away - u_eye_d) / u_haze.w, 1.3));
  vec3 c = mix(u_col.rgb, u_haze.rgb, haze * 0.7);
  o = vec4(c * a, a);
}
|}

type cache_key = {
  chunk_ids : int list;
  ground_stamp : int;
}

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

type t = {
  gl : Gl.ctx;
  frame : Map_pack.frame;
  program : WebGL.program Js.t;
  persp : Perspective.locs;
  vao : WebGL2.vertexArrayObject Js.t;
  vbo : WebGL.buffer Js.t;
  u_centre : [ `vec2 ] WebGL.uniformLocation Js.t;
  u_scale : [ `mat2 ] WebGL.uniformLocation Js.t;
  u_h0 : Js.number_t WebGL.uniformLocation Js.t;
  u_half_px : [ `vec2 ] WebGL.uniformLocation Js.t;
  u_dpr : Js.number_t WebGL.uniformLocation Js.t;
  u_col : [ `vec4 ] WebGL.uniformLocation Js.t;
  u_dash_step_m : Js.number_t WebGL.uniformLocation Js.t;
  u_haze : [ `vec4 ] WebGL.uniformLocation Js.t;
  u_eye_d : Js.number_t WebGL.uniformLocation Js.t;
  mutable ref_x : float;
  mutable ref_y : float;
  mutable major_verts : int;
  mutable rail_verts : int;
  mutable minor_verts : int;
  mutable cached : cache_key option;
  mutable built : built_tunnel array;
  mutable built_g_scale : float;
  mutable version : int;
}

let create (gl : Gl.ctx) frame =
  let program = Gl.program gl ~name:"tunnels 3d" ~vertex ~fragment in
  let persp = Perspective.locs gl program in
  let u name = Gl.uniform gl program name in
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
    program;
    persp;
    vao;
    vbo;
    u_centre = u "u_centre";
    u_scale = u "u_scale";
    u_h0 = u "u_h0";
    u_half_px = u "u_half_px";
    u_dpr = u "u_dpr";
    u_col = u "u_col";
    u_dash_step_m = u "u_dash_step_m";
    u_haze = u "u_haze";
    u_eye_d = u "u_eye_d";
    ref_x = 0.;
    ref_y = 0.;
    major_verts = 0;
    rail_verts = 0;
    minor_verts = 0;
    cached = None;
    built = [||];
    built_g_scale = 1.;
    version = 0;
  }

let is_break x = (not (Float.is_finite x)) || Float.abs x >. 1e29

let on_box_edge (b : Map_chunk.box) x y =
  let eps = Float.max 4.0 (0.004 *. Float.max (b.max_x -. b.min_x) (b.max_y -. b.min_y)) in
  Float.abs (x -. b.min_x) <=. eps
  || Float.abs (x -. b.max_x) <=. eps
  || Float.abs (y -. b.min_y) <=. eps
  || Float.abs (y -. b.max_y) <=. eps

let extract ~kind ~(box : Map_chunk.box) ~origin_x ~origin_y ~read ~first ~count =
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
        if !len >. 1.5 then
          let x0 = pts.(0) and y0 = pts.(1) in
          let xn = pts.(2 * (n - 1)) and yn = pts.((2 * (n - 1)) + 1) in
          acc :=
            {
              kind;
              pts;
              start_edge = on_box_edge box x0 y0;
              end_edge = on_box_edge box xn yn;
            }
            :: !acc
      end
    done;
    List.rev !acc

type buf = { mutable data : float array; mutable len : int }

let make_buf cap = { data = Array.make cap 0.; len = 0 }

let ensure b extra =
  let need = b.len + extra in
  if need > Array.length b.data then begin
    let cap = ref (max 1024 (Array.length b.data)) in
    while !cap < need do
      cap := !cap * 2
    done;
    let next = Array.make !cap 0. in
    Array.blit b.data 0 next 0 b.len;
    b.data <- next
  end

let push_v b x y z ox oy oz side hw along slen =
  ensure b 10;
  let o = b.len in
  let a = b.data in
  a.(o) <- x;
  a.(o + 1) <- y;
  a.(o + 2) <- z;
  a.(o + 3) <- ox;
  a.(o + 4) <- oy;
  a.(o + 5) <- oz;
  a.(o + 6) <- side;
  a.(o + 7) <- hw;
  a.(o + 8) <- along;
  a.(o + 9) <- slen;
  b.len <- o + 10

let emit_seg b ~x0 ~y0 ~z0 ~x1 ~y1 ~z1 ~hw ~along0 ~along1 ~seg_len_m =
  let sl = Float.max 0.01 seg_len_m in
  let nsl = -.sl in
  push_v b x0 y0 z0 x1 y1 z1 (-1.) hw along0 sl;
  push_v b x0 y0 z0 x1 y1 z1 1. hw along0 sl;
  push_v b x1 y1 z1 x0 y0 z0 1. hw along1 nsl;
  push_v b x0 y0 z0 x1 y1 z1 (-1.) hw along0 sl;
  push_v b x1 y1 z1 x0 y0 z0 1. hw along1 nsl;
  push_v b x1 y1 z1 x0 y0 z0 (-1.) hw along1 nsl

module Cell_tbl = Hashtbl.Make (struct
  type t = int * int

  let equal (a1, b1) (a2, b2) = a1 = a2 && b1 = b2
  let hash (a, b) = ((a * 73856093) lxor (b * 19349663)) land max_int
end)

type chain = {
  mutable alive : bool;
  mutable start_edge : bool;
  mutable end_edge : bool;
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

(* Stitches tunnel segments across chunk borders and OSM way splits into
   continuous portal-to-portal chains. *)
let stitch ~g_scale (items : polyline list) =
  let arr =
    Array.of_list
      (List.map
         (fun (pl : polyline) ->
           {
             alive = true;
             start_edge = pl.start_edge;
             end_edge = pl.end_edge;
             pts = pl.pts;
           })
         items)
  in
  let m = Array.length arr in
  if m <= 1 then Array.to_list arr
  else begin
    let snap_r = 3.5 *. g_scale in
    let snap_r2 = snap_r *. snap_r in
    let cell_sz = 5.0 *. g_scale in
    let inv_cell = 1. /. cell_sz in
    let grid : (int * bool) list Cell_tbl.t = Cell_tbl.create (max 16 (2 * m)) in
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
      let gx, gy = cell_of x y in
      let best = ref None in
      let best_d2 = ref snap_r2 in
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
                    if d2 <=. !best_d2 then begin
                      best_d2 := d2;
                      best := Some (j, j_end)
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
                let p2, e2 =
                  if not j_end then (c2.pts, c2.end_edge)
                  else (rev_pts c2.pts, c2.start_edge)
                in
                let n1 = Array.length p1 / 2 and n2 = Array.length p2 / 2 in
                let merged = Array.make (2 * (n1 + n2 - 1)) 0. in
                Array.blit p1 0 merged 0 (2 * n1);
                Array.blit p2 2 merged (2 * n1) (2 * (n2 - 1));
                c1.pts <- merged;
                c1.end_edge <- e2;
                c2.alive <- false;
                add_end idx true
              end
              else begin
                let p1 = c1.pts in
                let p2, s2 =
                  if j_end then (c2.pts, c2.start_edge)
                  else (rev_pts c2.pts, c2.end_edge)
                in
                let n2 = Array.length p2 / 2 and n1 = Array.length p1 / 2 in
                let merged = Array.make (2 * (n2 + n1 - 1)) 0. in
                Array.blit p2 0 merged 0 (2 * n2);
                Array.blit p1 2 merged (2 * n2) (2 * (n1 - 1));
                c1.pts <- merged;
                c1.start_edge <- s2;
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
  let xs = ref [] and ys = ref [] and ds = ref [] in
  let acc = ref 0. in
  let add x y d =
    xs := x :: !xs;
    ys := y :: !ys;
    ds := d :: !ds
  in
  add pts.(0) pts.(1) 0.;
  for i = 0 to n - 2 do
    let x0 = pts.(2 * i) and y0 = pts.((2 * i) + 1) in
    let x1 = pts.(2 * (i + 1)) and y1 = pts.((2 * (i + 1)) + 1) in
    let seg = Float.hypot (x1 -. x0) (y1 -. y0) in
    if seg >. 1e-4 then begin
      let pieces = max 1 (int_of_float (Float.ceil (seg /. max_step))) in
      for k = 1 to pieces do
        let f = float k /. float pieces in
        add (x0 +. (f *. (x1 -. x0))) (y0 +. (f *. (y1 -. y0))) (!acc +. (f *. seg))
      done;
      acc := !acc +. seg
    end
  done;
  ( Array.of_list (List.rev !xs),
    Array.of_list (List.rev !ys),
    Array.of_list (List.rev !ds),
    !acc )

let emit_kind b built_acc ~rx ~ry ~g_scale ~h0 ~ground ~hw ~record_labels
    (chains : chain list) =
  let max_step = 45. *. g_scale in
  List.iter
    (fun (ch : chain) ->
      let xs, ys, ds, total_merc = subdivide ch.pts max_step in
      let n = Array.length xs in
      let total_m = total_merc /. g_scale in
      if n >= 2 && total_m >. 2.0 then begin
        let gs = Array.init n (fun k -> h0 +. ground xs.(k) ys.(k)) in
        let p0_portal = not ch.start_edge and p1_portal = not ch.end_edge in
        let h_start, h_end =
          if p0_portal && p1_portal then (gs.(0), gs.(n - 1))
          else if p0_portal then (gs.(0), gs.(0))
          else if p1_portal then (gs.(n - 1), gs.(n - 1))
          else
            let lo = ref Float.infinity in
            for k = 0 to n - 1 do
              if gs.(k) <. !lo then lo := gs.(k)
            done;
            (!lo -. 4.0, !lo -. 4.0)
        in
        let zs = Array.make n 0. in
        let min_x = ref Float.infinity
        and min_y = ref Float.infinity
        and max_x = ref Float.neg_infinity
        and max_y = ref Float.neg_infinity
        and max_overburden = ref 0. in
        let ramp_m = Float.min 14.0 (0.25 *. total_m) in
        for k = 0 to n - 1 do
          let x = xs.(k) and y = ys.(k) in
          if x <. !min_x then min_x := x;
          if x >. !max_x then max_x := x;
          if y <. !min_y then min_y := y;
          if y >. !max_y then max_y := y;
          let d_m = ds.(k) /. g_scale in
          let f = ds.(k) /. total_merc in
          let z_lin = ((1. -. f) *. h_start) +. (f *. h_end) in
          let rs = if p0_portal then smoothstep 0. ramp_m d_m else 1. in
          let re =
            if p1_portal then smoothstep 0. ramp_m (total_m -. d_m) else 1.
          in
          let min_depth = 1.5 +. (2.5 *. rs *. re) in
          let z = Float.min z_lin (gs.(k) -. min_depth) in
          zs.(k) <- z;
          let ob = gs.(k) -. z in
          if ob >. !max_overburden then max_overburden := ob
        done;
        let along_acc = ref 0. in
        let dxs = Array.make (n - 1) 1. and dys = Array.make (n - 1) 0. in
        for k = 0 to n - 2 do
          let vx = xs.(k + 1) -. xs.(k) and vy = ys.(k + 1) -. ys.(k) in
          let l = Float.hypot vx vy in
          if l >. 1e-5 then begin
            dxs.(k) <- vx /. l;
            dys.(k) <- vy /. l
          end;
          let seg_xy_m = l /. g_scale in
          let dz = zs.(k + 1) -. zs.(k) in
          let seg_m = Float.hypot seg_xy_m dz in
          let a0 = !along_acc in
          let a1 = a0 +. seg_m in
          along_acc := a1;
          emit_seg b
            ~x0:(xs.(k) -. rx) ~y0:(ys.(k) -. ry) ~z0:zs.(k)
            ~x1:(xs.(k + 1) -. rx) ~y1:(ys.(k + 1) -. ry) ~z1:zs.(k + 1)
            ~hw ~along0:a0 ~along1:a1 ~seg_len_m:seg_m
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
            :: !built_acc
      end)
    chains

let build t (cam : Camera.t) ~h0 ~ground ~chunks =
  let g_scale = Tree_layer.ground t.frame cam.cy in
  let major_in = ref [] and rail_in = ref [] and minor_in = ref [] in
  List.iter
    (fun (_, pls) ->
      List.iter
        (fun (pl : polyline) ->
          match pl.kind with
          | Major -> major_in := pl :: !major_in
          | Rail -> rail_in := pl :: !rail_in
          | Minor -> minor_in := pl :: !minor_in)
        pls)
    chunks;
  if
    List.is_empty !major_in && List.is_empty !rail_in && List.is_empty !minor_in
  then begin
    t.major_verts <- 0;
    t.rail_verts <- 0;
    t.minor_verts <- 0;
    t.built <- [||];
    t.version <- t.version + 1
  end
  else begin
    t.ref_x <- cam.cx;
    t.ref_y <- cam.cy;
    t.built_g_scale <- g_scale;
    let b = make_buf 1024 in
    let built_acc = ref [] in
    let major_chains = stitch ~g_scale !major_in in
    emit_kind b built_acc ~rx:t.ref_x ~ry:t.ref_y ~g_scale ~h0 ~ground ~hw:1.6
      ~record_labels:true major_chains;
    let major_verts = b.len / 10 in
    let rail_chains = stitch ~g_scale !rail_in in
    emit_kind b built_acc ~rx:t.ref_x ~ry:t.ref_y ~g_scale ~h0 ~ground ~hw:0.95
      ~record_labels:false rail_chains;
    let after_rail = b.len / 10 in
    let rail_verts = after_rail - major_verts in
    let minor_chains = stitch ~g_scale !minor_in in
    emit_kind b built_acc ~rx:t.ref_x ~ry:t.ref_y ~g_scale ~h0 ~ground ~hw:1.15
      ~record_labels:true minor_chains;
    let total_verts = b.len / 10 in
    let minor_verts = total_verts - after_rail in
    let floats = b.len in
    if floats > 0 then begin
      let arr = new%js Typed_array.float32Array floats in
      for i = 0 to floats - 1 do
        Typed_array.set arr i (Js.float b.data.(i))
      done;
      let gl = t.gl in
      gl##bindBuffer gl##._ARRAY_BUFFER_ t.vbo;
      gl##bufferData gl##._ARRAY_BUFFER_ arr gl##._DYNAMIC_DRAW_
    end;
    t.major_verts <- major_verts;
    t.rail_verts <- rail_verts;
    t.minor_verts <- minor_verts;
    t.built <- Array.of_list !built_acc;
    t.version <- t.version + 1
  end

let version t = t.version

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
        x >=. s.bt_min_x -. tol && x <=. s.bt_max_x +. tol
        && y >=. s.bt_min_y -. tol && y <=. s.bt_max_y +. tol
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
            if l2 >. 1e-6 then begin
              let wx = x -. x0 and wy = y -. y0 in
              let f =
                Float.max 0. (Float.min 1. (((wx *. vx) +. (wy *. vy)) /. l2))
              in
              let px = x0 +. (f *. vx) and py = y0 +. (f *. vy) in
              let rx = x -. px and ry = y -. py in
              if (rx *. rx) +. (ry *. ry) <=. tol2 then begin
                let z = zs.(k) +. (f *. (zs.(k + 1) -. zs.(k))) in
                let g = gs.(k) +. (f *. (gs.(k + 1) -. gs.(k))) in
                if g -. z >=. 25.0 && z <. !best_z then begin
                  best_z := z;
                  found := true
                end
              end
            end
          end
        done
      end
    done;
    if !found then Some !best_z else None
  end

let draw_3d t (cam : Camera.t) ~view_zoom ~tilt ~(theme : Map_theme.t) ~h0
    ~ground ~ground_stamp ~chunks =
  if view_zoom <. from_zoom then (0, 0)
  else begin
    let key = { chunk_ids = List.map fst chunks; ground_stamp } in
    let same =
      match t.cached with
      | Some c ->
          c.ground_stamp = key.ground_stamp
          && List.equal Int.equal c.chunk_ids key.chunk_ids
      | None -> false
    in
    if not same then begin
      build t cam ~h0 ~ground ~chunks;
      t.cached <- Some key
    end;
    let draw_major = t.major_verts > 0 in
    let draw_rail = t.rail_verts > 0 && view_zoom >=. rail_from_zoom in
    let draw_minor = t.minor_verts > 0 && view_zoom >=. minor_from_zoom in
    if (not draw_major) && (not draw_rail) && not draw_minor then (0, 0)
    else begin
      let gl = t.gl in
      let w = float gl##.drawingBufferWidth
      and h = float gl##.drawingBufferHeight in
      let ppu = Camera.pixels_per_unit cam *. cam.dpr in
      let sx = 2. *. ppu /. w and sy = 2. *. ppu /. h in
      let g = Tree_layer.ground t.frame cam.cy in
      gl##useProgram t.program;
      Perspective.set gl t.persp (Some tilt);
      Gl.turned_scale gl t.u_scale ~cos:cam.cos ~sin:cam.sin ~sx ~sy;
      gl##uniform2f t.u_centre
        (Js.float (cam.cx -. t.ref_x))
        (Js.float (cam.cy -. t.ref_y));
      gl##uniform1f t.u_h0 (Js.float h0);
      gl##uniform2f t.u_half_px (Js.float (0.5 *. w)) (Js.float (0.5 *. h));
      gl##uniform1f t.u_dpr (Js.float cam.dpr);
      let dark = theme == Map_theme.Dark in
      let eye_d = 0.75 *. cam.height in
      let px_per_metre = g *. Camera.pixels_per_unit cam in
      let haze_dist = Float.max (14_000. *. px_per_metre) (2.4 *. eye_d) in
      let hz_r, hz_g, hz_b =
        if dark then (0.09, 0.11, 0.15) else (0.80, 0.87, 0.93)
      in
      gl##uniform4f t.u_haze (Js.float hz_r) (Js.float hz_g) (Js.float hz_b)
        (Js.float haze_dist);
      gl##uniform1f t.u_eye_d (Js.float eye_d);
      let view_ppu = Camera.pixels_per_unit { cam with zoom = view_zoom } in
      let view_px_per_m = g *. view_ppu in
      let target_m = 13.0 /. Float.max 1e-4 view_px_per_m in
      let step_m = Float.pow 2. (Float.round (Float.log2 target_m)) in
      gl##uniform1f t.u_dash_step_m (Js.float step_m);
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
        gl##uniform4f t.u_col (Js.float r) (Js.float gr) (Js.float bl) (Js.float a);
        gl##drawArrays gl##._TRIANGLES 0 t.major_verts;
        incr calls;
        tris := !tris + (t.major_verts / 3)
      end;
      if draw_rail then begin
        let r, gr, bl, a =
          if dark then (0.68, 0.72, 0.78, 0.34) else (0.34, 0.36, 0.40, 0.36)
        in
        gl##uniform4f t.u_col (Js.float r) (Js.float gr) (Js.float bl) (Js.float a);
        gl##drawArrays gl##._TRIANGLES t.major_verts t.rail_verts;
        incr calls;
        tris := !tris + (t.rail_verts / 3)
      end;
      if draw_minor then begin
        let r, gr, bl, a =
          if dark then (0.72, 0.72, 0.74, 0.30) else (0.40, 0.38, 0.36, 0.34)
        in
        gl##uniform4f t.u_col (Js.float r) (Js.float gr) (Js.float bl) (Js.float a);
        gl##drawArrays gl##._TRIANGLES (t.major_verts + t.rail_verts) t.minor_verts;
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
