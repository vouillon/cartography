open Js_of_ocaml
open Map_format

let spacing = 8.
let bush_spacing = 1.18
let radius = 2.25
let bush_radius = 0.88

(* Metres on the ground: a tree of a line is left out this close to one mapped alone. *)
let near = 5.

type hedge = { origin_x : float; origin_y : float; points : Map_pack.float32s }

let ground (f : Map_pack.frame) y = Float.cosh ((f.origin_y +. y) /. 6378137.)
let opacity ~zoom = Float.max 0. (Float.min 1. ((zoom -. 16.5) /. 0.5))

let vertex ~shadow =
  {|#version 300 es
precision highp float;
layout(location = 0) in vec2 a_corner;
layout(location = 1) in vec4 a_tree;   // position, radius (metres), seed (+ 1: a conifer)
uniform vec2 u_centre;
uniform vec2 u_rot;          // cosine and sine of the bearing
uniform float u_ppu;         // device pixels per metre
uniform vec2 u_half;         // half the viewport, device pixels
uniform float u_min_radius;  // device pixels
|}
  ^ (if shadow then "uniform mediump float u_shadow;\n" else "")
  ^ {|out vec2 v_q;                // from the centre of the crown, on the screen: its radius is 1
out vec2 v_g;                // the same, on the ground
flat out float v_radius;     // device pixels
flat out float v_seed;
flat out float v_conifer;
flat out mediump vec4 v_p58; // (sin(40s), cos(40s), sin(97s), cos(97s))
flat out mediump vec2 v_p13; // (sin(61s), cos(61s))
void main() {
  vec2 d = (a_tree.xy - u_centre) * u_ppu;
  vec2 p = vec2(d.x * u_rot.x - d.y * u_rot.y, d.x * u_rot.y + d.y * u_rot.x);
  float r = max(a_tree.z * u_ppu, u_min_radius);
  float k = 1.12 + 1. / r;
|}
  ^ (if shadow then
       "  // The light comes from the top left of the screen, as the relief's.\n\
       \  p += u_shadow * r * vec2(0.30, -0.36);\n"
     else "")
  ^ {|  float pad = k * r;
  if (abs(p.x) > u_half.x + pad || abs(p.y) > u_half.y + pad) {
    gl_Position = vec4(2., 2., 2., 1.);
    return;
  }
  v_q = a_corner * k;
  v_g = vec2(v_q.x * u_rot.x + v_q.y * u_rot.y, v_q.y * u_rot.x - v_q.x * u_rot.y);
  v_radius = r;
  float s = fract(a_tree.w);
  v_seed = s;
  v_conifer = step(1., a_tree.w);
  float a5 = s * 40.0, a8 = s * 97.0, a13 = s * 61.0;
  v_p58 = vec4(sin(a5), cos(a5), sin(a8), cos(a8));
  v_p13 = vec2(sin(a13), cos(a13));
  gl_Position = vec4((p + v_q * r) / u_half, 0., 1.);
}
|}

let edge_glsl =
  {|vec2 cmul(vec2 a, vec2 b) {
  return vec2(a.x * b.x - a.y * b.y, a.x * b.y + a.y * b.x);
}
float crown_edge(float len, float detail, out float ray) {
  float edge = v_conifer > 0.5 ? 1.04 : 1.;
  ray = 0.;
  if (detail > 0.0) {
    vec2 e1 = v_g * (1.0 / max(len, 1e-4));
    vec2 e2 = cmul(e1, e1);
    if (v_conifer > 0.5) {
      float a = atan(v_g.y, v_g.x);
      float n = 9. + floor(v_seed * 3.99);
      ray = abs(fract(a * n * 0.15915494 + v_seed * 5.) - 0.5) * 2.;
      vec2 e3 = cmul(e2, e1);
      edge = 1.04 - detail * (0.30 * ray + 0.05 * dot(e3, v_p58.xy));
    } else {
      vec2 e4 = cmul(e2, e2);
      vec2 e5 = cmul(e4, e1);
      vec2 e8 = cmul(e4, e4);
      vec2 e13 = cmul(e8, e5);
      edge = 1. + detail * (0.055 * dot(e5, v_p58.xy)
                            + 0.045 * dot(e8, v_p58.zw)
                            + 0.025 * dot(e13, v_p13));
    }
  }
  return edge;
}
|}

let fragment_shadow =
  {|#version 300 es
precision mediump float;
in vec2 v_q;
in vec2 v_g;
flat in float v_radius;
flat in float v_seed;
flat in float v_conifer;
flat in vec4 v_p58;
flat in vec2 v_p13;
uniform vec4 u_shadow_colour;
out vec4 o;
|}
  ^ edge_glsl
  ^ {|void main() {
  float len = length(v_q);
  float pad = max(1., 0.12 * v_radius);
  float bound = (v_conifer > 0.5 ? 1.09 : 1.125) + 0.5 * pad / v_radius;
  if (len >= bound) discard;
  float detail = v_conifer > 0.5 ? smoothstep(2.5, 6., v_radius) : smoothstep(4., 10., v_radius);
  float ray;
  float edge = crown_edge(len, detail, ray);
  float c = clamp((edge - len) * v_radius / pad + 0.5, 0., 1.);
  if (c <= 0.0) discard;
  o = vec4(u_shadow_colour.rgb, 1.) * (u_shadow_colour.a * c);
}
|}

let fragment_crown =
  {|#version 300 es
precision mediump float;
in vec2 v_q;
in vec2 v_g;
flat in float v_radius;
flat in float v_seed;
flat in float v_conifer;
flat in vec4 v_p58;
flat in vec2 v_p13;
uniform mediump sampler2D u_noise;
uniform vec4 u_colour;       // not premultiplied
uniform vec4 u_conifer;
out vec4 o;
float noise(highp vec2 p) {
  highp vec2 i = floor(p);
  vec2 f = vec2(p - i);
  f = f * f * (3. - 2. * f);
  vec4 h = texelFetch(u_noise, ivec2(i) & 255, 0);
  return mix(mix(h.r, h.g, f.x), mix(h.b, h.a, f.x), f.y);
}
|}
  ^ edge_glsl
  ^ {|void main() {
  float len = length(v_q);
  float bound = (v_conifer > 0.5 ? 1.09 : 1.125) + 0.5 / v_radius;
  if (len >= bound) discard;
  // Small crowns are plain discs; a conifer is told by its outline, sooner.
  float detail = v_conifer > 0.5 ? smoothstep(2.5, 6., v_radius) : smoothstep(4., 10., v_radius);
  float ray;
  float edge = crown_edge(len, detail, ray);
  float cover = clamp((edge - len) * v_radius + 0.5, 0., 1.);
  if (cover <= 0.0) discard;
  float leaves = 0.;
  if (detail > 0.0) {
    highp vec2 g = v_g;
    highp float s = v_seed;
    leaves = noise(g * 2.6 + s * 53.) * 0.65
           + noise(g * 5.5 + s * 19.) * 0.35 - 0.5;
  }
  float light = dot(v_q, vec2(-0.62, 0.78));
  float k = 1. + (v_seed - 0.5) * 0.14
          + detail * (0.17 * light + 0.38 * leaves - 0.12 * smoothstep(0.75, 1., len / edge));
  if (v_conifer > 0.5)
    k = 1. + (v_seed - 0.5) * 0.12
      + detail * (0.20 * light + 0.14 * leaves + 0.20 * (0.5 - ray) * smoothstep(0.1, 0.5, len)
                  + 0.22 * (1. - smoothstep(0., 0.35, len)));
  vec4 u = v_conifer > 0.5 ? u_conifer : u_colour;
  vec3 c = clamp(u.rgb * k, 0., 1.);
  // Some a little yellower.
  c.r *= 1. + 0.09 * (fract(v_seed * 7.3) - 0.5);
  o = vec4(c, 1.) * (u_colour.a * cover);
}
|}

let vertex_3d =
  "#version 300 es\nprecision highp float;\n" ^ Perspective.glsl
  ^ {|
layout(location = 0) in vec3 a_pos;
layout(location = 1) in vec3 a_norm;
layout(location = 2) in float a_part;
layout(location = 3) in vec4 a_tree;   // dx_merc, dy_merc, r_merc, seed
uniform vec2 u_centre;
uniform mat2 u_scale;
uniform float u_inv_ground;
uniform float u_grow;
uniform float u_ruffle;
uniform float u_max_scale;
uniform vec2 u_haze_d;                 // eye_d, 1 / haze_dist
out vec3 v_norm;
out vec3 v_local;
out float v_part;
out mediump float v_haze;
flat out float v_seed;
flat out mediump vec3 v_col_var;
void main() {
  vec2 p_base = u_scale * (a_tree.xy - u_centre);
  highp float g0 = ground(p_base);
  highp vec4 base_clip = u_tilt * vec4(p_base, g0, 1.0);
  highp float h_max = a_tree.z * u_inv_ground * 4.5;
  highp vec4 top_clip = base_clip + u_tilt[2] * (u_raise.x * h_max);
  float dp_max = a_tree.z * u_max_scale * 1.4;
  float rx_clip = dp_max * abs(u_tilt[0].x);
  float ry_clip = dp_max * (abs(u_tilt[1].y) + abs(u_tilt[1].w));
  if (max(base_clip.w, top_clip.w) <= 0.0
      || (base_clip.x < -base_clip.w - rx_clip && top_clip.x < -top_clip.w - rx_clip)
      || (base_clip.x > base_clip.w + rx_clip && top_clip.x > top_clip.w + rx_clip)
      || (base_clip.y < -base_clip.w - ry_clip && top_clip.y < -top_clip.w - ry_clip)
      || (base_clip.y > base_clip.w + ry_clip && top_clip.y > top_clip.w + ry_clip)) {
    gl_Position = vec4(2.0, 2.0, 2.0, 1.0);
    return;
  }
  float s = a_tree.w;
  float ang = s * 6.2831853;
  float ca = cos(ang), sa = sin(ang);
  float h_var = 0.88 + 0.28 * fract(s * 7.31);
  vec3 p = a_pos;
  vec3 n = a_norm;
  if (a_part >= 0.75) {
    float bump = sin(3.2 * p.x + s * 29.0) * cos(3.2 * p.y + s * 47.0)
               + 0.55 * sin(4.4 * p.z + s * 19.0);
    p += n * (u_ruffle * bump);
  }
  if (p.z > 0.0) p.z *= h_var;
  float r_grow = mix(0.25, 1.0, sqrt(u_grow));
  float h_grow = u_grow;
  vec2 p_rot = vec2(p.x * ca - p.y * sa, p.x * sa + p.y * ca);
  vec2 n_rot = vec2(n.x * ca - n.y * sa, n.x * sa + n.y * ca);
  vec2 p_xy = p_base + u_scale * (p_rot * (a_tree.z * r_grow));
  float h_m = p.z * (a_tree.z * u_inv_ground * h_grow);
  gl_Position = u_tilt * vec4(p_xy, g0 + u_raise.x * h_m, 1.0);
  v_norm = normalize(vec3(n_rot, n.z));
  v_local = a_pos;
  v_part = a_part;
  v_haze = 1.0 - exp(-pow(max(0.0, gl_Position.w - u_haze_d.x) * u_haze_d.y, 1.3));
  v_seed = s;
  float sc = 0.93 + 0.14 * s;
  v_col_var = vec3(sc * (1.0 + 0.10 * (fract(s * 7.3) - 0.5)),
                   sc * (1.0 + 0.04 * (fract(s * 13.7) - 0.5)),
                   sc);
}
|}

let fragment_3d =
  {|#version 300 es
precision mediump float;
in vec3 v_norm;
in vec3 v_local;
in float v_part;
in float v_haze;
flat in float v_seed;
flat in vec3 v_col_var;
uniform mediump sampler2D u_noise;
uniform vec3 u_colour;
uniform vec3 u_bark;
uniform vec3 u_light;
uniform mediump float u_dark;
uniform vec3 u_haze;
out vec4 o;
float noise(highp vec2 p) {
  highp vec2 i = floor(p);
  vec2 f = vec2(p - i);
  f = f * f * (3. - 2. * f);
  vec4 h = texelFetch(u_noise, ivec2(i) & 255, 0);
  return mix(mix(h.r, h.g, f.x), mix(h.b, h.a, f.x), f.y);
}
void main() {
  vec3 n = normalize(v_norm);
  float ndl = dot(n, u_light);
  if (v_part < 0.75) {
    float th = clamp(v_part * 2.2222222, 0.0, 1.0);
    float lit = 0.62 + 0.38 * clamp(ndl * 0.6 + 0.4, 0.0, 1.0);
    float ao = mix(0.84, 1.0, smoothstep(0.0, 0.25, th))
             * mix(1.0, 0.66, smoothstep(0.60, 1.0, th));
    vec3 c = clamp(u_bark * lit * ao * (0.92 + 0.16 * v_seed), 0.0, 1.0);
    o = vec4(mix(c, u_haze, v_haze), 1.0);
    return;
  }
  float fh = clamp(v_part - 1.0, 0.0, 1.0);
  highp vec2 gp = v_local.xy * 2.2 + vec2(v_local.z * 1.4, -v_local.z * 1.1) + v_seed * 53.0;
  float leaves = noise(gp) * 0.65 + noise(gp * 2.1 + v_seed * 19.0) * 0.35 - 0.5;
  float wrap = clamp((ndl + 0.55) * 0.6451613, 0.0, 1.0);
  float hemi = 0.5 + 0.5 * n.z;
  float ao = mix(0.76, 1.06, fh);
  float shade = (0.72 + 0.36 * wrap + 0.14 * hemi) * ao + 0.24 * leaves;
  vec3 c = u_colour * shade * v_col_var;
  vec3 tint = mix(vec3(0.92, 0.96, 1.05), vec3(1.04, 1.02, 0.94), wrap);
  c *= mix(tint, vec3(1.0), 0.35 * u_dark);
  c = clamp(c, 0.0, 1.0);
  o = vec4(mix(c, u_haze, v_haze), 1.0);
}
|}

(* ---- Procedural 3D meshes (CCW outward-facing) ---- *)

type mesh_builder = {
  mutable verts : float list;
  mutable vcount : int;
  mutable tris : int list;
}

let create_builder () = { verts = []; vcount = 0; tris = [] }

let add_vert b (x, y, z) (nx, ny, nz) part =
  let len = Float.sqrt ((nx *. nx) +. (ny *. ny) +. (nz *. nz)) in
  let nx, ny, nz =
    if len >. 1e-6 then (nx /. len, ny /. len, nz /. len) else (0., 0., 1.)
  in
  let id = b.vcount in
  b.verts <- part :: nz :: ny :: nx :: z :: y :: x :: b.verts;
  b.vcount <- id + 1;
  id

let add_tri_ccw b verts_pos (cx, cy, cz) i0 i1 i2 =
  let ax, ay, az = verts_pos.(i0)
  and bx, by, bz = verts_pos.(i1)
  and cx', cy', cz' = verts_pos.(i2) in
  let ux, uy, uz = (bx -. ax, by -. ay, bz -. az)
  and vx, vy, vz = (cx' -. ax, cy' -. ay, cz' -. az) in
  let nx = (uy *. vz) -. (uz *. vy)
  and ny = (uz *. vx) -. (ux *. vz)
  and nz = (ux *. vy) -. (uy *. vx) in
  let mx = ((ax +. bx +. cx') /. 3.) -. cx
  and my = ((ay +. by +. cy') /. 3.) -. cy
  and mz = ((az +. bz +. cz') /. 3.) -. cz in
  if (nx *. mx) +. (ny *. my) +. (nz *. mz) >=. 0. then
    b.tris <- i2 :: i1 :: i0 :: b.tris
  else b.tris <- i1 :: i2 :: i0 :: b.tris

let finish_builder b =
  (Array.of_list (List.rev b.verts), Array.of_list (List.rev b.tris))

let add_trunk b ~sides ~r0 ~r1 ~z0 ~z1 =
  let base = b.vcount in
  let r_mid = r0 *. 0.72 and z_mid = 0.08 in
  let rings =
    [|
      (r0, z0, 0.0, (r0 -. r_mid) /. (z_mid -. z0));
      (r_mid, z_mid, 0.14, (r_mid -. r1) /. (z1 -. z_mid));
      (r1, z1, 0.45, (r_mid -. r1) /. (z1 -. z_mid));
    |]
  in
  let nrings = Array.length rings in
  let pos = Array.make (nrings * sides) (0., 0., 0.) in
  for ri = 0 to nrings - 1 do
    let r, z, part, slope = rings.(ri) in
    for i = 0 to sides - 1 do
      let a = 2. *. Float.pi *. float i /. float sides in
      let c = Float.cos a and s = Float.sin a in
      let p = (r *. c, r *. s, z) in
      pos.((ri * sides) + i) <- p;
      ignore (add_vert b p (c, s, slope) part : int)
    done
  done;
  let get_pos idx = pos.(idx - base) in
  let add_checked mz u v w =
    let ax, ay, az = get_pos u
    and bx, by, bz = get_pos v
    and cx, cy, cz = get_pos w in
    let ux, uy, uz = (bx -. ax, by -. ay, bz -. az)
    and vx, vy, vz = (cx -. ax, cy -. ay, cz -. az) in
    let nx = (uy *. vz) -. (uz *. vy)
    and ny = (uz *. vx) -. (ux *. vz)
    and nz = (ux *. vy) -. (uy *. vx) in
    let mx = (ax +. bx +. cx) /. 3.
    and my = (ay +. by +. cy) /. 3.
    and mz' = ((az +. bz +. cz) /. 3.) -. mz in
    if (nx *. mx) +. (ny *. my) +. (nz *. mz') >=. 0. then
      b.tris <- w :: v :: u :: b.tris
    else b.tris <- v :: w :: u :: b.tris
  in
  for ri = 0 to nrings - 2 do
    let _, za, _, _ = rings.(ri) and _, zb, _, _ = rings.(ri + 1) in
    let mz = 0.5 *. (za +. zb) in
    for i = 0 to sides - 1 do
      let j = (i + 1) mod sides in
      let b0 = base + (ri * sides) + i and b1 = base + (ri * sides) + j in
      let t0 = base + ((ri + 1) * sides) + i
      and t1 = base + ((ri + 1) * sides) + j in
      add_checked mz b0 b1 t1;
      add_checked mz b0 t1 t0
    done
  done

(* Sculpted multi-lobe organic canopy dome with recomputed smooth area-weighted
   vertex normals and cavity AO encoded into [a_part]. Zero internal overdraw. *)
let add_sculpted_dome b ~seg_u ~seg_v ~rx ~ry ~rz ~cz ~lobes ~flatten_bottom
    ~part_fn =
  let norm (x, y, z) =
    let l = Float.sqrt ((x *. x) +. (y *. y) +. (z *. z)) in
    if l >. 1e-6 then (x /. l, y /. l, z /. l) else (0., 0., 1.)
  in
  let lobes = List.map (fun (d, w, k) -> (norm d, w, k)) lobes in
  let lobe_radius (ux, uy, uz) =
    let sum =
      List.fold_left
        (fun acc ((lx, ly, lz), w, k) ->
          let d = Float.max 0. ((ux *. lx) +. (uy *. ly) +. (uz *. lz)) in
          acc +. (w *. Float.pow d k))
        0. lobes
    in
    0.85 +. sum
  in
  (* South pole, (seg_v - 1) latitude rings of seg_u vertices, north pole. *)
  let nv = 2 + ((seg_v - 1) * seg_u) in
  let pos = Array.make nv (0., 0., 0.) in
  let parts = Array.make nv 1.0 in
  let place idx (ux, uy, uz) =
    let rl = lobe_radius (ux, uy, uz) in
    (* Gently flatten canopy underside so crowns spread naturally above trunks. *)
    let uz' =
      if uz <. -0.15 then
        let t = (-.uz -. 0.15) /. 0.85 in
        uz +. (flatten_bottom *. t *. t)
      else uz
    in
    pos.(idx) <- (rx *. rl *. ux, ry *. rl *. uy, cz +. (rz *. rl *. uz'));
    parts.(idx) <- part_fn ~uz ~rl
  in
  place 0 (0., 0., -1.);
  for j = 1 to seg_v - 1 do
    let phi = (-0.5 *. Float.pi) +. (Float.pi *. float j /. float seg_v) in
    let cp = Float.cos phi and sp = Float.sin phi in
    for i = 0 to seg_u - 1 do
      let theta = 2. *. Float.pi *. float i /. float seg_u in
      let idx = 1 + ((j - 1) * seg_u) + i in
      place idx (cp *. Float.cos theta, cp *. Float.sin theta, sp)
    done
  done;
  let north = nv - 1 in
  place north (0., 0., 1.);
  (* Build outward-CCW triangles and accumulate area-weighted smooth normals. *)
  let nx_acc = Array.make nv 0.
  and ny_acc = Array.make nv 0.
  and nz_acc = Array.make nv 0. in
  let local_tris = ref [] in
  let emit i0 i1 i2 =
    let ax, ay, az = pos.(i0)
    and bx, by, bz = pos.(i1)
    and cx, cy, cz' = pos.(i2) in
    let ux, uy, uz = (bx -. ax, by -. ay, bz -. az)
    and vx, vy, vz = (cx -. ax, cy -. ay, cz' -. az) in
    let nx = (uy *. vz) -. (uz *. vy)
    and ny = (uz *. vx) -. (ux *. vz)
    and nz = (ux *. vy) -. (uy *. vx) in
    let mx = (ax +. bx +. cx) /. 3.
    and my = (ay +. by +. cy) /. 3.
    and mz = ((az +. bz +. cz') /. 3.) -. cz in
    let a, b', c, nx, ny, nz =
      if (nx *. mx) +. (ny *. my) +. (nz *. mz) >=. 0. then
        (i0, i1, i2, nx, ny, nz)
      else (i0, i2, i1, -.nx, -.ny, -.nz)
    in
    local_tris := (a, b', c) :: !local_tris;
    List.iter
      (fun k ->
        nx_acc.(k) <- nx_acc.(k) +. nx;
        ny_acc.(k) <- ny_acc.(k) +. ny;
        nz_acc.(k) <- nz_acc.(k) +. nz)
      [ a; b'; c ]
  in
  let ring j i = 1 + ((j - 1) * seg_u) + (i mod seg_u) in
  for i = 0 to seg_u - 1 do
    emit 0 (ring 1 (i + 1)) (ring 1 i);
    emit north (ring (seg_v - 1) i) (ring (seg_v - 1) (i + 1))
  done;
  for j = 1 to seg_v - 2 do
    for i = 0 to seg_u - 1 do
      let a = ring j i and b' = ring j (i + 1) in
      let c = ring (j + 1) (i + 1) and d = ring (j + 1) i in
      emit a b' c;
      emit a c d
    done
  done;
  let base = b.vcount in
  for i = 0 to nv - 1 do
    ignore
      (add_vert b pos.(i) (nx_acc.(i), ny_acc.(i), nz_acc.(i)) parts.(i) : int)
  done;
  List.iter
    (fun (i0, i1, i2) ->
      b.tris <- (base + i2) :: (base + i1) :: (base + i0) :: b.tris)
    (List.rev !local_tris)

let add_scalloped_cone b ~sides ~angle_off ~z0 ~z1 ~r0 ~r1 ~p0 ~p1 =
  let base = b.vcount in
  let slope = (r0 -. r1) /. (z1 -. z0) in
  let ring_bot = Array.make sides 0 in
  let ring_top = Array.make sides 0 in
  let all_pos = ref [] in
  let push_v pos norm part =
    let id = add_vert b pos norm part in
    all_pos := (id, pos) :: !all_pos;
    id
  in
  for i = 0 to sides - 1 do
    let a = angle_off +. (2. *. Float.pi *. float i /. float sides) in
    let c = Float.cos a and s = Float.sin a in
    let scallop = if i mod 2 = 0 then 1.0 else 0.78 in
    let rb = r0 *. scallop in
    let rt = r1 *. (0.5 +. (0.5 *. scallop)) in
    ring_bot.(i) <- push_v (rb *. c, rb *. s, z0) (c, s, slope) p0;
    ring_top.(i) <-
      push_v
        (rt *. c, rt *. s, z1)
        (if r1 <=. 1e-4 then (0., 0., 1.) else (c, s, slope))
        p1
  done;
  (* Closed underside skirt so low camera angles never see hollow cones. *)
  let under_center =
    push_v (0., 0., z0 +. 0.04) (0., 0., -1.) (Float.max 1.0 (p0 -. 0.12))
  in
  let under_ring = Array.make sides 0 in
  for i = 0 to sides - 1 do
    let a = angle_off +. (2. *. Float.pi *. float i /. float sides) in
    let c = Float.cos a and s = Float.sin a in
    let scallop = if i mod 2 = 0 then 1.0 else 0.78 in
    let rb = r0 *. scallop in
    under_ring.(i) <-
      push_v (rb *. c, rb *. s, z0) (0., 0., -1.) (Float.max 1.0 (p0 -. 0.08))
  done;
  let pos_arr = Array.make b.vcount (0., 0., 0.) in
  List.iter (fun (id, p) -> pos_arr.(id) <- p) !all_pos;
  let z_mid = 0.5 *. (z0 +. z1) in
  for i = 0 to sides - 1 do
    let j = (i + 1) mod sides in
    if r1 <=. 1e-4 then
      add_tri_ccw b pos_arr (0., 0., z_mid) ring_bot.(i) ring_bot.(j)
        ring_top.(i)
    else begin
      add_tri_ccw b pos_arr (0., 0., z_mid) ring_bot.(i) ring_bot.(j)
        ring_top.(j);
      add_tri_ccw b pos_arr (0., 0., z_mid) ring_bot.(i) ring_top.(j)
        ring_top.(i)
    end;
    (* Reference point slightly above underside so outward normal points -Z. *)
    add_tri_ccw b pos_arr (0., 0., z1) under_center under_ring.(j)
      under_ring.(i)
  done;
  ignore base

let build_broad_geometry () =
  let b = create_builder () in
  add_trunk b ~sides:5 ~r0:0.21 ~r1:0.095 ~z0:(-0.35) ~z1:1.25;
  let clamp01 x = Float.max 0. (Float.min 1. x) in
  add_sculpted_dome b ~seg_u:10 ~seg_v:6 ~rx:1.03 ~ry:1.03 ~rz:0.83 ~cz:1.54
    ~flatten_bottom:0.22
    ~lobes:
      [
        ((0.08, 0.06, 0.99), 0.21, 2.8);
        ((0.86, 0.40, -0.18), 0.26, 3.6);
        ((-0.76, 0.58, 0.14), 0.25, 3.6);
        ((-0.44, -0.85, -0.14), 0.24, 3.6);
        ((0.58, -0.70, 0.34), 0.23, 3.6);
      ]
    ~part_fn:(fun ~uz ~rl ->
      let h = clamp01 ((uz +. 0.85) /. 1.85) in
      let cav = clamp01 ((rl -. 0.85) /. 0.28) in
      1.0 +. clamp01 ((0.68 *. h) +. (0.32 *. cav)));
  finish_builder b

let build_broad_far_geometry () =
  let b = create_builder () in
  let clamp01 x = Float.max 0. (Float.min 1. x) in
  add_sculpted_dome b ~seg_u:7 ~seg_v:4 ~rx:1.03 ~ry:1.03 ~rz:0.83 ~cz:1.54
    ~flatten_bottom:0.22
    ~lobes:
      [
        ((0.08, 0.06, 0.99), 0.21, 2.8);
        ((0.86, 0.40, -0.18), 0.26, 3.6);
        ((-0.76, 0.58, 0.14), 0.25, 3.6);
        ((-0.44, -0.85, -0.14), 0.24, 3.6);
        ((0.58, -0.70, 0.34), 0.23, 3.6);
      ]
    ~part_fn:(fun ~uz ~rl ->
      let h = clamp01 ((uz +. 0.85) /. 1.85) in
      let cav = clamp01 ((rl -. 0.85) /. 0.28) in
      1.0 +. clamp01 ((0.68 *. h) +. (0.32 *. cav)));
  finish_builder b

let build_conifer_geometry () =
  let b = create_builder () in
  add_trunk b ~sides:5 ~r0:0.19 ~r1:0.09 ~z0:(-0.35) ~z1:0.85;
  add_scalloped_cone b ~sides:8 ~angle_off:0.0 ~z0:0.48 ~z1:1.88 ~r0:1.05
    ~r1:0.14 ~p0:1.0 ~p1:1.52;
  add_scalloped_cone b ~sides:8 ~angle_off:(Float.pi /. 8.) ~z0:1.30 ~z1:2.68
    ~r0:0.84 ~r1:0.10 ~p0:1.22 ~p1:1.78;
  add_scalloped_cone b ~sides:8 ~angle_off:0.0 ~z0:2.06 ~z1:3.50 ~r0:0.58
    ~r1:0.0 ~p0:1.48 ~p1:2.0;
  finish_builder b

let build_bush_geometry () =
  let b = create_builder () in
  let clamp01 x = Float.max 0. (Float.min 1. x) in
  add_sculpted_dome b ~seg_u:8 ~seg_v:5 ~rx:1.02 ~ry:1.02 ~rz:0.84 ~cz:0.44
    ~flatten_bottom:0.06
    ~lobes:
      [
        ((0.0, 0.0, 1.0), 0.16, 2.6);
        ((0.88, 0.35, 0.18), 0.24, 3.4);
        ((-0.78, 0.56, 0.15), 0.23, 3.4);
        ((-0.30, -0.90, 0.15), 0.22, 3.4);
        ((0.55, -0.75, 0.28), 0.20, 3.4);
      ]
    ~part_fn:(fun ~uz ~rl ->
      let h = clamp01 ((uz +. 0.65) /. 1.65) in
      let cav = clamp01 ((rl -. 0.85) /. 0.26) in
      1.0 +. clamp01 ((0.70 *. h) +. (0.30 *. cav)));
  finish_builder b

type mesh = {
  vao : WebGL2.vertexArrayObject Js.t;
  index_count : int;
  instance_buf : WebGL.buffer Js.t;
}

let make_mesh (gl : Gl.ctx) (verts, indices) =
  let vao = gl##createVertexArray in
  gl##bindVertexArray vao;
  let vbuf = new%js Typed_array.float32Array (Array.length verts) in
  Array.iteri (fun i v -> Typed_array.set vbuf i (Js.float v)) verts;
  ignore (Gl.static_buffer gl gl##._ARRAY_BUFFER_ vbuf : WebGL.buffer Js.t);
  let stride = 7 * 4 in
  gl##enableVertexAttribArray 0;
  gl##vertexAttribPointer 0 3 gl##._FLOAT Js._false stride 0;
  gl##enableVertexAttribArray 1;
  gl##vertexAttribPointer 1 3 gl##._FLOAT Js._false stride (3 * 4);
  gl##enableVertexAttribArray 2;
  gl##vertexAttribPointer 2 1 gl##._FLOAT Js._false stride (6 * 4);
  let ibuf = new%js Typed_array.uint16Array (Array.length indices) in
  Array.iteri (fun i v -> Typed_array.set ibuf i v) indices;
  ignore
    (Gl.static_buffer gl gl##._ELEMENT_ARRAY_BUFFER_ ibuf : WebGL.buffer Js.t);
  let instance_buf = gl##createBuffer in
  gl##bindBuffer gl##._ARRAY_BUFFER_ instance_buf;
  gl##enableVertexAttribArray 3;
  gl##vertexAttribPointer 3 4 gl##._FLOAT Js._false 0 0;
  gl##vertexAttribDivisor 3 1;
  gl##bindVertexArray_ Js.null;
  { vao; index_count = Array.length indices; instance_buf }

type tree_2d_prog = {
  p : WebGL.program Js.t;
  u_centre : [ `vec2 ] WebGL.uniformLocation Js.t;
  u_rot : [ `vec2 ] WebGL.uniformLocation Js.t;
  u_ppu : Js.number_t WebGL.uniformLocation Js.t;
  u_half : [ `vec2 ] WebGL.uniformLocation Js.t;
  u_min_radius : Js.number_t WebGL.uniformLocation Js.t;
}

type gpu_2d = {
  prog_crown : tree_2d_prog;
  prog_shadow : tree_2d_prog;
  u_shadow : Js.number_t WebGL.uniformLocation Js.t;
  u_colour : [ `vec4 ] WebGL.uniformLocation Js.t;
  u_conifer : [ `vec4 ] WebGL.uniformLocation Js.t;
  u_shadow_colour : [ `vec4 ] WebGL.uniformLocation Js.t;
}

type gpu_3d = {
  prog3d : WebGL.program Js.t;
  persp : Perspective.locs;
  u3_centre : [ `vec2 ] WebGL.uniformLocation Js.t;
  u3_scale : [ `mat2 ] WebGL.uniformLocation Js.t;
  u3_inv_ground : Js.number_t WebGL.uniformLocation Js.t;
  u3_grow : Js.number_t WebGL.uniformLocation Js.t;
  u3_ruffle : Js.number_t WebGL.uniformLocation Js.t;
  u3_max_scale : Js.number_t WebGL.uniformLocation Js.t;
  u3_colour : [ `vec3 ] WebGL.uniformLocation Js.t;
  u3_bark : [ `vec3 ] WebGL.uniformLocation Js.t;
  u3_light : [ `vec3 ] WebGL.uniformLocation Js.t;
  u3_dark : Js.number_t WebGL.uniformLocation Js.t;
  u3_haze : [ `vec3 ] WebGL.uniformLocation Js.t;
  u3_haze_d : [ `vec2 ] WebGL.uniformLocation Js.t;
  broad_mesh : mesh;
  broad_far_mesh : mesh;
  conifer_mesh : mesh;
  bush_mesh : mesh;
}

type t = {
  gl : Gl.ctx;
  frame : Map_pack.frame;
  gpu_2d : gpu_2d Lazy.t;
  vao : WebGL2.vertexArrayObject Js.t;
  buffer : WebGL.buffer Js.t;
  gpu_3d : gpu_3d Lazy.t;
  mutable version : int;
  mutable trees : unit -> float array list;
  mutable built : (int * int list) option;  (** What the tree buffers hold. *)
  mutable ref_x : float;
  mutable ref_y : float;
  mutable count : int;
  mutable broad_count : int;
  mutable conifer_count : int;
  mutable broad_src : float array;
  mutable conif_src : float array;
  mutable built_bushes : int list option;
  mutable bush_ref_x : float;
  mutable bush_ref_y : float;
  mutable bush_count : int;
  mutable bush_src : float array;
  mutable bush_cut : float;  (** How far from there they go. *)
  mutable bush_reach : float;  (** How far they could. *)
  mutable cull_gen : int;
  mutable cull_key :
    (int
    * float
    * float
    * float
    * float
    * float
    * float
    * float
    * float
    * float)
    option;
  mutable vis_broad_near : int;
  mutable vis_broad_far : int;
  mutable vis_conifer : int;
  mutable vis_bush : int;
  mutable scratch_near : Map_pack.float32s;
  mutable scratch_far : Map_pack.float32s;
  mutable build_ms : float;
}

let now () = Js.to_float Performance.performance##now

let create (gl : Gl.ctx) frame =
  let finish_2d pend =
    let p = Gl.finish_program gl pend in
    {
      p;
      u_centre = Gl.uniform gl p "u_centre";
      u_rot = Gl.uniform gl p "u_rot";
      u_ppu = Gl.uniform gl p "u_ppu";
      u_half = Gl.uniform gl p "u_half";
      u_min_radius = Gl.uniform gl p "u_min_radius";
    }
  in
  let gpu_2d =
    lazy
      (let p0 =
         Gl.start_program gl ~name:"trees" ~vertex:(vertex ~shadow:false)
           ~fragment:fragment_crown
       and p1 =
         Gl.start_program gl ~name:"trees shadow" ~vertex:(vertex ~shadow:true)
           ~fragment:fragment_shadow
       in
       let prog_crown = finish_2d p0 and prog_shadow = finish_2d p1 in
       gl##useProgram prog_crown.p;
       gl##uniform1i (Gl.uniform gl prog_crown.p "u_noise") 2;
       {
         prog_crown;
         prog_shadow;
         u_shadow = Gl.uniform gl prog_shadow.p "u_shadow";
         u_colour = Gl.uniform gl prog_crown.p "u_colour";
         u_conifer = Gl.uniform gl prog_crown.p "u_conifer";
         u_shadow_colour = Gl.uniform gl prog_shadow.p "u_shadow_colour";
       })
  in
  let vao = gl##createVertexArray in
  gl##bindVertexArray vao;
  let corners = new%js Typed_array.float32Array 8 in
  Array.iteri
    (fun i v -> Typed_array.set corners i (Js.float v))
    [| -1.; -1.; 1.; -1.; -1.; 1.; 1.; 1. |];
  ignore (Gl.static_buffer gl gl##._ARRAY_BUFFER_ corners : WebGL.buffer Js.t);
  gl##enableVertexAttribArray 0;
  gl##vertexAttribPointer 0 2 gl##._FLOAT Js._false 0 0;
  let buffer = gl##createBuffer in
  gl##bindBuffer gl##._ARRAY_BUFFER_ buffer;
  gl##enableVertexAttribArray 1;
  gl##vertexAttribPointer 1 4 gl##._FLOAT Js._false 0 0;
  gl##vertexAttribDivisor 1 1;
  gl##bindVertexArray_ Js.null;
  let gpu_3d =
    lazy
      (let prog3d =
         Gl.program gl ~name:"trees_3d" ~vertex:vertex_3d ~fragment:fragment_3d
       in
       let persp = Perspective.locs gl prog3d in
       gl##useProgram prog3d;
       gl##uniform1i (Gl.uniform gl prog3d "u_noise") 2;
       let broad_mesh = make_mesh gl (build_broad_geometry ())
       and broad_far_mesh = make_mesh gl (build_broad_far_geometry ())
       and conifer_mesh = make_mesh gl (build_conifer_geometry ())
       and bush_mesh = make_mesh gl (build_bush_geometry ()) in
       {
         prog3d;
         persp;
         u3_centre = Gl.uniform gl prog3d "u_centre";
         u3_scale = Gl.uniform gl prog3d "u_scale";
         u3_inv_ground = Gl.uniform gl prog3d "u_inv_ground";
         u3_grow = Gl.uniform gl prog3d "u_grow";
         u3_ruffle = Gl.uniform gl prog3d "u_ruffle";
         u3_max_scale = Gl.uniform gl prog3d "u_max_scale";
         u3_colour = Gl.uniform gl prog3d "u_colour";
         u3_bark = Gl.uniform gl prog3d "u_bark";
         u3_light = Gl.uniform gl prog3d "u_light";
         u3_dark = Gl.uniform gl prog3d "u_dark";
         u3_haze = Gl.uniform gl prog3d "u_haze";
         u3_haze_d = Gl.uniform gl prog3d "u_haze_d";
         broad_mesh;
         broad_far_mesh;
         conifer_mesh;
         bush_mesh;
       })
  in
  {
    gl;
    frame;
    gpu_2d;
    vao;
    buffer;
    gpu_3d;
    version = 0;
    trees = (fun () -> []);
    built = None;
    ref_x = 0.;
    ref_y = 0.;
    count = 0;
    broad_count = 0;
    conifer_count = 0;
    broad_src = [||];
    conif_src = [||];
    built_bushes = None;
    bush_ref_x = 0.;
    bush_ref_y = 0.;
    bush_count = 0;
    bush_src = [||];
    bush_cut = 0.;
    bush_reach = 0.;
    cull_gen = 0;
    cull_key = None;
    vis_broad_near = 0;
    vis_broad_far = 0;
    vis_conifer = 0;
    vis_bush = 0;
    scratch_near = Bigarray.Array1.create Bigarray.float32 Bigarray.c_layout 0;
    scratch_far = Bigarray.Array1.create Bigarray.float32 Bigarray.c_layout 0;
    build_ms = 0.;
  }

let set_trees t ~version trees =
  t.version <- version;
  t.trees <- trees

(* In [0, 1), always the same for a tree. *)
let seed x y =
  let v =
    Float.sin
      ((Float.round (x *. 4.) *. 12.9898) +. (Float.round (y *. 4.) *. 78.233))
    *. 43758.5453
  in
  v -. Float.floor v

let build t (cam : Camera.t) rows =
  let t0 = now () in
  let g = ground t.frame cam.cy in
  let a =
    Trees.merge ~near:(near *. g) ~trees:(t.trees ()) ~rows:(List.map snd rows)
  in
  let n = Array.length a / 3 in
  let data = new%js Typed_array.float32Array (4 * n) in
  let n_conifer = ref 0 in
  for i = 0 to n - 1 do
    match fst (Trees.decode (int_of_float a.((3 * i) + 2))) with
    | Conifer -> incr n_conifer
    | Unknown | Broadleaved -> ()
  done;
  let nc = !n_conifer in
  let nb = n - nc in
  let broad_src = Array.make (4 * nb) 0.
  and conif_src = Array.make (4 * nc) 0. in
  t.ref_x <- cam.cx;
  t.ref_y <- cam.cy;
  let bi = ref 0 and ci = ref 0 in
  for i = 0 to n - 1 do
    let x = a.(3 * i) and y = a.((3 * i) + 1) in
    let kind, diameter = Trees.decode (int_of_float a.((3 * i) + 2)) in
    let s = Float.min 0.999 (seed x y) in
    let dx = x -. t.ref_x and dy = y -. t.ref_y in
    let r =
      match diameter with
      | Some d -> d /. 2. *. (0.95 +. (0.1 *. seed y x))
      | None -> (
          (* Conifers are narrower. *)
          radius
          *. (0.85 +. (0.35 *. seed y x))
          *. match kind with Conifer -> 0.85 | Unknown | Broadleaved -> 1.)
    in
    let r_merc = r *. g in
    let put arr idx a0 a1 a2 a3 =
      Typed_array.set arr (4 * idx) (Js.float a0);
      Typed_array.set arr ((4 * idx) + 1) (Js.float a1);
      Typed_array.set arr ((4 * idx) + 2) (Js.float a2);
      Typed_array.set arr ((4 * idx) + 3) (Js.float a3)
    in
    let put_arr arr idx a0 a1 a2 a3 =
      let o = 4 * idx in
      Array.unsafe_set arr o a0;
      Array.unsafe_set arr (o + 1) a1;
      Array.unsafe_set arr (o + 2) a2;
      Array.unsafe_set arr (o + 3) a3
    in
    match kind with
    | Conifer ->
        put data i dx dy r_merc (1. +. s);
        put_arr conif_src !ci dx dy r_merc s;
        incr ci
    | Unknown | Broadleaved ->
        put data i dx dy r_merc s;
        put_arr broad_src !bi dx dy r_merc s;
        incr bi
  done;
  let gl = t.gl in
  gl##bindBuffer gl##._ARRAY_BUFFER_ t.buffer;
  gl##bufferData gl##._ARRAY_BUFFER_ data gl##._DYNAMIC_DRAW_;
  t.count <- n;
  t.broad_count <- nb;
  t.conifer_count <- nc;
  t.broad_src <- broad_src;
  t.conif_src <- conif_src;
  t.cull_gen <- t.cull_gen + 1;
  t.cull_key <- None;
  t.build_ms <- Float.max t.build_ms (now () -. t0)

let ensure_trees t cam rows =
  let key = List.map fst rows in
  match t.built with
  | Some (v, k) when v = t.version && List.equal Int.equal k key -> ()
  | _ ->
      build t cam rows;
      t.built <- Some (t.version, key)

(* As many bushes as a phone draws well: some regions have hundreds of thousands in a view.
   Those nearest to the eye; the hedges are green lines on the ground further on. *)
let max_bushes = 8000
let bins = 64

(* Calls [f first count] for each line of [h] that comes nearer than [reach] to (x, y). *)
let near_lines (h : hedge) x y reach f =
  let p = h.points in
  let n = Bigarray.Array1.dim p / 2 in
  let x = x -. h.origin_x and y = y -. h.origin_y in
  let start = ref 0 in
  let min_x = ref Float.infinity and max_x = ref Float.neg_infinity in
  let min_y = ref Float.infinity and max_y = ref Float.neg_infinity in
  let finish stop =
    if
      stop - !start > 1
      && !min_x <=. x +. reach
      && !max_x >=. x -. reach
      && !min_y <=. y +. reach
      && !max_y >=. y -. reach
    then f !start (stop - !start);
    start := stop + 1;
    min_x := Float.infinity;
    max_x := Float.neg_infinity;
    min_y := Float.infinity;
    max_y := Float.neg_infinity
  in
  for i = 0 to n - 1 do
    let px = p.{2 * i} in
    if Map_pack.is_break px then finish i
    else begin
      let py = p.{(2 * i) + 1} in
      min_x := Float.min !min_x px;
      max_x := Float.max !max_x px;
      min_y := Float.min !min_y py;
      max_y := Float.max !max_y py
    end
  done;
  finish n

let build_bushes t ~g ~x ~y ~reach hedges =
  let spacing = bush_spacing *. g in
  (* How many there would be, by distance. *)
  let counts = Array.make bins 0. in
  let each f = List.iter (fun (_, l) -> List.iter f l) hedges in
  each (fun h ->
      let p = h.points in
      near_lines h x y reach (fun first count ->
          for i = first to first + count - 2 do
            let ax = p.{2 * i} and ay = p.{(2 * i) + 1} in
            let dx = p.{(2 * i) + 2} -. ax and dy = p.{(2 * i) + 3} -. ay in
            let len = Float.hypot dx dy in
            (* In parts not longer than a bin. *)
            let n = 1 + int_of_float (len *. float bins /. reach) in
            for k = 0 to n - 1 do
              let u = (float k +. 0.5) /. float n in
              let d =
                Float.hypot
                  (h.origin_x +. ax +. (u *. dx) -. x)
                  (h.origin_y +. ay +. (u *. dy) -. y)
              in
              let b = int_of_float (d *. float bins /. reach) in
              if b < bins then
                counts.(b) <- counts.(b) +. (len /. float n /. spacing)
            done
          done));
  let rec upto b total =
    if b >= bins then bins
    else
      let total = total +. counts.(b) in
      if total >. float max_bushes then max 1 b else upto (b + 1) total
  in
  let cut = reach *. float (upto 0 0.) /. float bins in
  let bush_src = Array.make (4 * max_bushes) 0. in
  let n = ref 0 in
  each (fun h ->
      near_lines h x y cut (fun first count ->
          let a = Trees.along h.points ~first ~count ~spacing in
          for i = 0 to (Array.length a / 2) - 1 do
            let bx = h.origin_x +. a.(2 * i)
            and by = h.origin_y +. a.((2 * i) + 1) in
            let d = Float.hypot (bx -. x) (by -. y) in
            if d <. cut && !n < max_bushes then begin
              let r = bush_radius *. (0.86 +. (0.28 *. seed by bx)) in
              (* Smaller and smaller, not to stop short. *)
              let r = r *. Float.min 1. (5. *. (1. -. (d /. cut))) in
              let k = 4 * !n in
              Array.unsafe_set bush_src k (bx -. x);
              Array.unsafe_set bush_src (k + 1) (by -. y);
              Array.unsafe_set bush_src (k + 2) (r *. g);
              Array.unsafe_set bush_src (k + 3) (Float.min 0.999 (seed bx by));
              incr n
            end
          done));
  t.bush_ref_x <- x;
  t.bush_ref_y <- y;
  t.bush_count <- !n;
  t.bush_src <- Array.sub bush_src 0 (4 * !n);
  t.bush_cut <- cut;
  t.bush_reach <- reach;
  t.cull_gen <- t.cull_gen + 1;
  t.cull_key <- None

(* [cam] is that of the second picture, twice as high as the view, from above: the bottom
   of the view, where the ground is nearest to the eye, is below its middle. *)
let ensure_bushes t (cam : Camera.t) hedges =
  let scale = Camera.pixels_per_unit cam in
  let dx, dy = Camera.unturn cam 0. (-0.2 *. cam.height /. scale) in
  let x = cam.cx +. dx and y = cam.cy +. dy in
  let reach = 1.5 *. cam.height /. scale in
  let key = List.map fst hedges in
  match t.built_bushes with
  | Some k
    when List.equal Int.equal k key
         && Float.hypot (x -. t.bush_ref_x) (y -. t.bush_ref_y)
            <=. 0.1 *. t.bush_cut
         && reach <=. 1.2 *. t.bush_reach
         && t.bush_reach <=. 1.2 *. reach ->
      ()
  | _ ->
      build_bushes t ~g:(ground t.frame cam.cy) ~x ~y ~reach hedges;
      t.built_bushes <- Some key

let leaves : Map_theme.t -> Map_pack.colour = function
  | Dark -> { r = 0.22; g = 0.32; b = 0.24; a = 1. }
  | _ -> { r = 0.52; g = 0.68; b = 0.46; a = 1. }

let shadow : Map_theme.t -> float = function Dark -> 0.35 | _ -> 0.2

let draw ?(shadows_only = false) t (cam : Camera.t) ~size:(w, h)
    ~(theme : Map_theme.t) ~rows ~mask =
  let o = opacity ~zoom:cam.zoom in
  if o <=. 0. then 0
  else begin
    ensure_trees t cam rows;
    if t.count = 0 then 0
    else begin
      let gl = t.gl in
      (* Before this layer's own state: it draws. *)
      let masked = mask () in
      let w = float w and h = float h in
      let ppu = Camera.pixels_per_unit cam *. cam.dpr
      and min_r = 2.2 *. cam.dpr in
      let bind_common (pr : tree_2d_prog) =
        gl##useProgram pr.p;
        gl##uniform2f pr.u_centre
          (Js.float (cam.cx -. t.ref_x))
          (Js.float (cam.cy -. t.ref_y));
        gl##uniform2f pr.u_rot (Js.float cam.cos) (Js.float cam.sin);
        gl##uniform1f pr.u_ppu (Js.float ppu);
        gl##uniform2f pr.u_half (Js.float (w /. 2.)) (Js.float (h /. 2.));
        gl##uniform1f pr.u_min_radius (Js.float min_r)
      in
      gl##bindVertexArray t.vao;
      let { Map_pack.r; g; b; _ } = leaves theme and shadow = shadow theme in
      let (r', g', b'), alpha =
        match theme with
        | Dark -> ((0.17, 0.27, 0.25), 0.85)
        | _ -> ((0.40, 0.57, 0.46), 0.86)
      in
      (* Every shadow under every crown, and none on the buildings.
         In 3D (shadows_only), cast slightly further to match the raised crowns. *)
      if masked then begin
        gl##enable gl##._STENCIL_TEST_;
        gl##stencilFunc gl##._NOTEQUAL 1 0xff;
        gl##stencilOp gl##._KEEP gl##._KEEP gl##._KEEP
      end;
      let g2 = Lazy.force t.gpu_2d in
      bind_common g2.prog_shadow;
      gl##uniform4f g2.u_shadow_colour (Js.float 0.) (Js.float 0.) (Js.float 0.)
        (Js.float (shadow *. o));
      gl##uniform1f g2.u_shadow (Js.float (if shadows_only then 1.4 else 1.));
      gl##drawArraysInstanced gl##._TRIANGLE_STRIP_ 0 4 t.count;
      if masked then gl##disable gl##._STENCIL_TEST_;
      let calls =
        if shadows_only then 1
        else begin
          bind_common g2.prog_crown;
          gl##uniform4f g2.u_colour (Js.float r) (Js.float g) (Js.float b)
            (Js.float (alpha *. o));
          gl##uniform4f g2.u_conifer (Js.float r') (Js.float g') (Js.float b')
            (Js.float (alpha *. o));
          gl##drawArraysInstanced gl##._TRIANGLE_STRIP_ 0 4 t.count;
          2
        end
      in
      gl##bindVertexArray_ Js.null;
      calls
    end
  end

let ensure_scratch (buf : Map_pack.float32s) need =
  let cur = Bigarray.Array1.dim buf in
  if cur >= need then buf
  else
    Bigarray.Array1.create Bigarray.float32 Bigarray.c_layout
      (max need (cur * 2))

let upload_slice (gl : Gl.ctx) (gpu_buf : WebGL.buffer Js.t)
    (ba : Map_pack.float32s) count =
  let sub = Bigarray.Array1.sub ba 0 (4 * count) in
  let ta =
    Typed_array.from_genarray Typed_array.Float32
      (Bigarray.genarray_of_array1 sub)
  in
  gl##bindBuffer gl##._ARRAY_BUFFER_ gpu_buf;
  gl##bufferData gl##._ARRAY_BUFFER_ ta gl##._DYNAMIC_DRAW_

let draw_3d ?(z_range = (-400., 600.)) t (cam : Camera.t)
    ~(tilt : Perspective.t) ~(theme : Map_theme.t) ~rows ~hedges =
  let o = opacity ~zoom:cam.zoom in
  if o <=. 0. then 0
  else begin
    ensure_trees t cam rows;
    ensure_bushes t cam hedges;
    if t.broad_count = 0 && t.conifer_count = 0 && t.bush_count = 0 then 0
    else begin
      let gl = t.gl in
      let w = float gl##.drawingBufferWidth
      and h = float gl##.drawingBufferHeight in
      let cam_ppu = Camera.pixels_per_unit cam in
      let ppu = cam_ppu *. cam.dpr in
      let sx = 2. *. ppu /. w and sy = 2. *. ppu /. h in
      let max_scale = Float.max sx sy in
      let g = ground t.frame cam.cy in
      let inv_g = 1. /. g in
      let eye_d = 0.75 *. cam.height in
      let z_lo, z_hi = z_range in
      let m = tilt.matrix in
      let m0 = m.(0)
      and m5 = m.(5)
      and m7 = m.(7)
      and m9 = m.(9)
      and m11 = m.(11)
      and m13 = m.(13)
      and m15 = m.(15)
      and raise_up = fst tilt.raise_ in
      let same_cull =
        match t.cull_key with
        | Some (cg, cx, cy, zm, br, kw, kh, k5, kz_lo, kz_hi) ->
            cg = t.cull_gen
            (* Of the same size, the view has the same m0. *)
            && cam.width =. kw
            && cam.height =. kh
            && Float.abs (cam.cx -. cx) *. cam_ppu <=. 0.08 *. cam.width
            && Float.abs (cam.cy -. cy) *. cam_ppu <=. 0.08 *. cam.height
            && Float.abs (cam.zoom -. zm) <=. 0.10
            && Float.abs (Camera.difference cam.bearing br) <=. 8.0
            && Float.abs (m5 -. k5) <=. 0.06 *. (1. +. Float.abs k5)
            && z_lo >=. kz_lo && z_hi <=. kz_hi
        | None -> false
      in
      if not same_cull then begin
        let cz_lo = z_lo -. 20. and cz_hi = z_hi +. 20. in
        t.cull_key <-
          Some
            ( t.cull_gen,
              cam.cx,
              cam.cy,
              cam.zoom,
              cam.bearing,
              cam.width,
              cam.height,
              m5,
              cz_lo,
              cz_hi );
        let abs_m0 = Float.abs m0
        and abs_m57 = Float.abs m5 +. Float.abs m7
        and ccos = cam.cos
        and csin = cam.sin in
        let cull_upload (src : float array) total ~rx ~ry ~h_mul
            ~(split_lod : bool) (near_buf : WebGL.buffer Js.t)
            (far_buf : WebGL.buffer Js.t option) =
          let need = 4 * total in
          t.scratch_near <- ensure_scratch t.scratch_near need;
          if split_lod then t.scratch_far <- ensure_scratch t.scratch_far need;
          let out_n = t.scratch_near and out_f = t.scratch_far in
          let cn = ref 0 and cf = ref 0 in
          let ux = cam.cx -. rx and uy = cam.cy -. ry in
          for i = 0 to total - 1 do
            let k = 4 * i in
            let dx = Array.unsafe_get src k
            and dy = Array.unsafe_get src (k + 1)
            and r_merc = Array.unsafe_get src (k + 2) in
            let ox = dx -. ux and oy = dy -. uy in
            let px = sx *. ((ccos *. ox) -. (csin *. oy))
            and py = sy *. ((csin *. ox) +. (ccos *. oy)) in
            let z1 = cz_hi +. (r_merc *. inv_g *. h_mul *. raise_up) in
            let w0 = (m7 *. py) +. (m11 *. cz_lo) +. m15
            and w1 = (m7 *. py) +. (m11 *. z1) +. m15 in
            let w_max = Float.max w0 w1 in
            if w_max >. 0. then begin
              (* 28% clip margin absorbs camera motion between culls so most
                 frames reuse the culled GPU buffer with zero CPU work. *)
              let w_pad = 1.28 *. w_max in
              let dp = r_merc *. max_scale *. 1.5 in
              let rx_clip = dp *. abs_m0 in
              if Float.abs (m0 *. px) <=. w_pad +. rx_clip then begin
                let ry_clip = dp *. abs_m57 in
                let cy0 = (m5 *. py) +. (m9 *. cz_lo) +. m13
                and cy1 = (m5 *. py) +. (m9 *. z1) +. m13 in
                if
                  Float.max cy0 cy1 >=. -.w_pad -. ry_clip
                  && Float.min cy0 cy1 <=. w_pad +. ry_clip
                then begin
                  let s = Array.unsafe_get src (k + 3) in
                  let far =
                    split_lod
                    &&
                    let w_mid = Float.max 1. (0.5 *. (w0 +. w1)) in
                    r_merc *. cam_ppu *. (eye_d /. w_mid) <. 5.5
                  in
                  if far then begin
                    let o = 4 * !cf in
                    Bigarray.Array1.unsafe_set out_f o dx;
                    Bigarray.Array1.unsafe_set out_f (o + 1) dy;
                    Bigarray.Array1.unsafe_set out_f (o + 2) r_merc;
                    Bigarray.Array1.unsafe_set out_f (o + 3) s;
                    incr cf
                  end
                  else begin
                    let o = 4 * !cn in
                    Bigarray.Array1.unsafe_set out_n o dx;
                    Bigarray.Array1.unsafe_set out_n (o + 1) dy;
                    Bigarray.Array1.unsafe_set out_n (o + 2) r_merc;
                    Bigarray.Array1.unsafe_set out_n (o + 3) s;
                    incr cn
                  end
                end
              end
            end
          done;
          if !cn > 0 then upload_slice gl near_buf out_n !cn;
          (match far_buf with
          | Some fb when !cf > 0 -> upload_slice gl fb out_f !cf
          | _ -> ());
          (!cn, !cf)
        in
        let g3 = Lazy.force t.gpu_3d in
        let bn, bf =
          cull_upload t.broad_src t.broad_count ~rx:t.ref_x ~ry:t.ref_y
            ~h_mul:4.5 ~split_lod:true g3.broad_mesh.instance_buf
            (Some g3.broad_far_mesh.instance_buf)
        in
        t.vis_broad_near <- bn;
        t.vis_broad_far <- bf;
        let cn, _ =
          cull_upload t.conif_src t.conifer_count ~rx:t.ref_x ~ry:t.ref_y
            ~h_mul:4.5 ~split_lod:false g3.conifer_mesh.instance_buf None
        in
        t.vis_conifer <- cn;
        let bs, _ =
          cull_upload t.bush_src t.bush_count ~rx:t.bush_ref_x ~ry:t.bush_ref_y
            ~h_mul:2.0 ~split_lod:false g3.bush_mesh.instance_buf None
        in
        t.vis_bush <- bs
      end;
      if
        t.vis_broad_near = 0 && t.vis_broad_far = 0 && t.vis_conifer = 0
        && t.vis_bush = 0
      then 0
      else begin
        let g3 = Lazy.force t.gpu_3d in
        gl##useProgram g3.prog3d;
        Perspective.set gl g3.persp (Some tilt);
        Gl.turned_scale gl g3.u3_scale ~cos:cam.cos ~sin:cam.sin ~sx ~sy;
        gl##uniform1f g3.u3_inv_ground (Js.float inv_g);
        gl##uniform1f g3.u3_grow (Js.float o);
        gl##uniform1f g3.u3_max_scale (Js.float max_scale);
        let lx, ly = Camera.unturn cam (-0.5) 0.58 in
        gl##uniform3f g3.u3_light (Js.float lx) (Js.float ly) (Js.float 0.643);
        let dark = theme == Map_theme.Dark in
        gl##uniform1f g3.u3_dark (Js.float (if dark then 1. else 0.));
        (* Match Terrain_view's horizon haze (cam is v.pictures.(1) at 2x height). *)
        let px_per_metre = g *. cam_ppu in
        let haze_dist = Float.max (14_000. *. px_per_metre) (2.4 *. eye_d) in
        let hz_r, hz_g, hz_b =
          if dark then (0.09, 0.11, 0.15) else (0.80, 0.87, 0.93)
        in
        gl##uniform3f g3.u3_haze (Js.float hz_r) (Js.float hz_g) (Js.float hz_b);
        gl##uniform2f g3.u3_haze_d (Js.float eye_d) (Js.float (1. /. haze_dist));
        let bark_r, bark_g, bark_b =
          if dark then (0.24, 0.19, 0.16) else (0.46, 0.36, 0.27)
        in
        gl##uniform3f g3.u3_bark (Js.float bark_r) (Js.float bark_g)
          (Js.float bark_b);
        let { Map_pack.r = br; g = bg; b = bb; _ } = leaves theme in
        let cr, cg, cb =
          if dark then (0.17, 0.27, 0.25) else (0.38, 0.55, 0.44)
        in
        (* Hedges are slightly deeper and richer green than tall tree crowns. *)
        let hr, hg, hb =
          if dark then (0.19, 0.29, 0.21) else (0.45, 0.63, 0.41)
        in
        gl##enable gl##._DEPTH_TEST_;
        gl##depthMask Js._true;
        gl##depthFunc gl##._LESS;
        gl##enable gl##._CULL_FACE_;
        gl##cullFace gl##._BACK;
        gl##disable gl##._BLEND;
        let calls = ref 0 in
        let draw_mesh (mesh : mesh) count ~rx ~ry ~colour:(r, g, b) ~ruffle =
          if count > 0 then begin
            gl##bindVertexArray mesh.vao;
            gl##uniform2f g3.u3_centre
              (Js.float (cam.cx -. rx))
              (Js.float (cam.cy -. ry));
            gl##uniform3f g3.u3_colour (Js.float r) (Js.float g) (Js.float b);
            gl##uniform1f g3.u3_ruffle (Js.float ruffle);
            gl##drawElementsInstanced gl##._TRIANGLES mesh.index_count
              gl##._UNSIGNED_SHORT_ 0 count;
            incr calls
          end
        in
        draw_mesh g3.broad_mesh t.vis_broad_near ~rx:t.ref_x ~ry:t.ref_y
          ~colour:(br, bg, bb) ~ruffle:0.06;
        draw_mesh g3.broad_far_mesh t.vis_broad_far ~rx:t.ref_x ~ry:t.ref_y
          ~colour:(br, bg, bb) ~ruffle:0.06;
        draw_mesh g3.conifer_mesh t.vis_conifer ~rx:t.ref_x ~ry:t.ref_y
          ~colour:(cr, cg, cb) ~ruffle:0.05;
        draw_mesh g3.bush_mesh t.vis_bush ~rx:t.bush_ref_x ~ry:t.bush_ref_y
          ~colour:(hr, hg, hb) ~ruffle:0.08;
        gl##bindVertexArray_ Js.null;
        gl##disable gl##._CULL_FACE_;
        gl##disable gl##._DEPTH_TEST_;
        gl##enable gl##._BLEND;
        !calls
      end
    end
  end

let count t = t.count
let build_ms t = t.build_ms
