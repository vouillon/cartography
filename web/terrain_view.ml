open Js_of_ocaml

(* The map seen from above is drawn several times, as pictures laid on the ground: near the
   centre, around it at half the resolution, afar from the zoom below, and when the view
   goes further, twice as far as the horizon, each a few times wider than the last. *)

type contents = { chunks : int list; tiles : Relief.shown list }

(* What was not there before. What has gone is no matter: the picture still has it. *)
let news now before =
  List.exists
    (fun i -> not (List.exists (Int.equal i) before.chunks))
    now.chunks
  || List.exists
       (fun i -> not (List.exists (Relief.same_shown i) before.tiles))
       now.tiles

type target = {
  mutable tex : WebGL.texture Js.t;
  tw : int;
  th : int;
  mutable drawn : (Camera.t * int) option;
      (** The view from above, and the version of what it shows. *)
  mutable contents : contents;
  mutable src_chunks : int;
  mutable src_tiles : int;
  mutable src_trees : int;
  mutable kinds : WebGL.texture Js.t option;
      (** What the ground is made of, half as wide, for the steep sides. *)
  mutable slopes : WebGL.texture Js.t option;  (** {!draw_slopes} *)
  mutable interval : float;
      (** Between its contour lines, that are left for {!draw} on the steep
          sides. *)
}

type locs = {
  persp : Perspective.locs;
  u_far : [ `vec4 ] WebGL.uniformLocation Js.t;
  u_count : int WebGL.uniformLocation Js.t;
  u_views : [ `vec3 ] WebGL.uniformLocation Js.t array;
  u_lines : [ `vec4 ] WebGL.uniformLocation Js.t array;
  u_shade : [ `vec2 ] WebGL.uniformLocation Js.t;
  u_turn : [ `vec2 ] WebGL.uniformLocation Js.t;
  u_haze : [ `vec4 ] WebGL.uniformLocation Js.t;
  u_ground : [ `vec3 ] WebGL.uniformLocation Js.t;
  u_textures : [ `vec4 ] WebGL.uniformLocation Js.t;
  u_paper : [ `vec4 ] WebGL.uniformLocation Js.t;
  u_paper_at : [ `vec4 ] WebGL.uniformLocation Js.t;
  u_line : [ `vec4 ] WebGL.uniformLocation Js.t;
  u_rot : [ `vec2 ] WebGL.uniformLocation Js.t;
  u_square : [ `vec4 ] WebGL.uniformLocation Js.t;
  u_cell : Js.number_t WebGL.uniformLocation Js.t;
  u_cells : int WebGL.uniformLocation Js.t;
  u_cast_shadow : Js.number_t WebGL.uniformLocation Js.t;
  u_v_haze : [ `vec4 ] WebGL.uniformLocation Js.t;
  u_v_eye : [ `vec3 ] WebGL.uniformLocation Js.t;
  u_tilt_w : Js.number_t WebGL.uniformLocation Js.t;
}

type block = { bx : int; by : int; byte_offset : int; count : int }

type split_job = {
  idx : int;
  cam : Camera.t;
  version : int;
  src_chunks : int;
  src_tiles : int;
  src_trees : int;
  contents : contents;
  fbo : WebGL.framebuffer Js.t;
  tex : WebGL.texture Js.t;
  mutable interval : float;
  step : unit -> bool option;
  mutable ready_to_commit : bool;
}

type prog = { program : WebGL.program Js.t; locs : locs }

type t = {
  gl : Gl.ctx;
  prog_4_cast : prog Lazy.t;
  prog_4_plain : prog Lazy.t;
  prog_5_cast : prog Lazy.t;
  prog_5_plain : prog Lazy.t;
  prog_flat : prog Lazy.t;
  prog_5_flat : prog Lazy.t;
  vao : WebGL2.vertexArrayObject Js.t;
  meshes_flat : (WebGL.buffer Js.t * block array) array;
  meshes_coarse : (WebGL.buffer Js.t * block array) array;
  meshes_fine : (WebGL.buffer Js.t * block array) array;
      (** Whole, then with the hole of the square inside, at its four places;
          each partitioned into 4x4 sub-blocks for frustum culling. *)
  heights : WebGL.texture Js.t;
  heights_fbo : WebGL.framebuffer Js.t;
  slopes_fbo : WebGL.framebuffer Js.t;
  near_fbo : WebGL.framebuffer Js.t;
  near_ds : Js.Unsafe.any;
  full_fbo : WebGL.framebuffer Js.t;
  full_ds : Js.Unsafe.any;
  half_fbo : WebGL.framebuffer Js.t;
  half_ds : Js.Unsafe.any;
  no_slopes : WebGL.texture Js.t;
  no_kinds : WebGL.texture Js.t;
  mutable buf_w : int;
  mutable buf_h : int;
  mutable near_w : int;
  mutable near_h : int;
  mutable pictures : target array;
  mutable stage_near : WebGL.texture Js.t option;
  mutable stage_full : WebGL.texture Js.t option;
  mutable stage_half : WebGL.texture Js.t option;
  mutable stage_slopes_near : WebGL.texture Js.t option;
  mutable stage_slopes_full : WebGL.texture Js.t option;
  mutable stage_slopes_half : WebGL.texture Js.t option;
  mutable stage_kinds : WebGL.texture Js.t option;
  mutable job : split_job option;
  mutable turn : int;
  mutable prev_cam : (float * float * float * float) option;
      (** [(cx, cy, zoom, time)] of the previous [update] call. *)
  mutable vel_x : float;
  mutable vel_y : float;
      (** Smoothed world-space pan velocity (frame units per ms). *)
  mutable prev_speed : float;
      (** Previous frame's smoothed pan speed, to attenuate lead when slowing.
      *)
  height_views : Camera.t option array;
      (** North up; of the layers, of the pictures from the third. *)
  waiting : float array;
      (** Since when each waits for its heights, or [nan]. *)
  mutable cell : float;
  stamps : int array;  (** Of what each layer of the heights shows. *)
  drawn_h0 : float array;  (** Of the heights, drawn with their picture. *)
  anisotropy : (int * float) option;
}

(* The mesh is fixed to the ground, as the points where the heights are: moving with the
   view, it would meet other points of the ridges at every frame, that would tremble. It
   is made of squares of [cells] cells a side around each other, each of cells twice as
   large; near its edge, a square takes the shape of the next one. *)
let cells_flat = 32
let cells_coarse = 96
let cells_fine = 128
let squares = 7 (* Two more for each picture further. *)
let heights_size = 1024

(* The units before are those of the map, some of them bound once. *)
let first_unit = Perspective.unit_ + 1
let slopes_unit = first_unit + 7

let vertex ~cast_shadow =
  "#version 300 es\n" ^ Perspective.glsl
  ^ {|
uniform vec4 u_square; // its centre from that of the view, its middle; east, north, CSS pixels
uniform float u_cell;
uniform int u_cells;
uniform vec2 u_rot;    // cosine and sine of the bearing
uniform vec4 u_far;    // of the view from above: half sizes, ordinate
uniform highp vec4 u_v_haze; // h0, haze distance, eye distance, px per metre
uniform highp vec3 u_v_eye;  // -d*sin, d*cos, px_per_metre * rise
|}
  ^ (if cast_shadow then
       "uniform mediump float u_cast_shadow;\n\
        out mediump float v_cast_shadow;\n"
     else "")
  ^ {|out vec2 v_at;         // CSS pixels from the centre of the view
out float v_away;
out highp float v_height;
out mediump float v_haze;
out mediump vec3 v_view_dir;
|}
  ^ (if cast_shadow then
       {|// Single-layer elevation sample for soft cast mountain shadows.
highp float fast_ground(highp vec2 p, out float ok) {
  highp vec3 q = vec3(p, 1.0);
  for (int i = 0; i < u_layers; i++) {
    highp vec2 uv = vec2(dot(q, u_hx[i].xyz), dot(q, u_hy[i].xyz));
    if (uv.x > 0.03 && uv.x < 0.97 && uv.y > 0.03 && uv.y < 0.97) {
      highp vec2 h = textureLod(u_heights, vec3(uv, float(i)), 0.0).rg;
      if (h.g > 0.5) {
        ok = 1.0;
        return h.r / h.g + u_bx[i].w;
      }
    }
  }
  ok = 0.0;
  return 0.0;
}
|}
     else "")
  ^ {|void main() {
  int stride = u_cells + 1;
  int half_c = u_cells >> 1;
  ivec2 i = ivec2(gl_VertexID % stride, gl_VertexID / stride);
  vec2 g = u_square.xy + vec2(i - half_c) * u_cell;
  vec2 r = abs(g - u_square.zw) / (float(half_c) * u_cell);
  float m = smoothstep(0.70, 0.92, max(r.x, r.y));
  v_at = vec2(g.x * u_rot.x - g.y * u_rot.y, g.x * u_rot.y + g.y * u_rot.x);
  vec2 p = vec2(v_at.x, v_at.y - u_far.z) / u_far.xy;
  highp float h = ground(p);
  ivec2 odd = i & 1;
  if (m > 0.0 && (odd.x != 0 || odd.y != 0)) {
    vec2 d = (odd.x != 0 && odd.y != 0) ? vec2(1.0, -1.0) : vec2(odd);
    vec2 da = vec2(d.x * u_rot.x - d.y * u_rot.y, d.x * u_rot.y + d.y * u_rot.x) * u_cell / u_far.xy;
    h = mix(h, 0.5 * (ground(p - da) + ground(p + da)), m);
  }
  v_height = h;
  gl_Position = u_tilt * vec4(p, v_height, 1.0);
  v_away = gl_Position.w;
  v_view_dir = normalize(vec3(-v_at.x, u_v_eye.x - v_at.y, u_v_eye.y - h * u_v_eye.z));
  // Altitude-aware valley haze: slightly denser mist in deep valleys, clearer air on high peaks.
  float elev = u_v_haze.x + h;
  float valley_mist = 1.0
    + 0.38 * (1.0 - smoothstep(-700.0, 0.0, h))
    - 0.30 * smoothstep(100.0, 1200.0, h) * smoothstep(1200.0, 3200.0, elev);
  v_haze = 1.0 - exp(-pow(max(0.0, v_away - u_v_haze.z) / u_v_haze.y * valley_mist, 1.3));
|}
  ^ (if cast_shadow then
       {|  // Soft cast mountain shadows marched along the sun vector in u_heights.
  // Skip beyond the haze horizon (shadow contribution < 0.25% of a pixel).
  // Keep the 6-step loop break-free so Mali pipelines the textureLod fetches.
  float cs = 0.0;
  if (u_cast_shadow > 0.01 && v_haze < 0.99) {
    highp vec2 sun_p = vec2(-0.65, 0.76) / u_far.xy;
    const float tan_alt = 0.58;
    const float steps[6] = float[6](22.0, 52.0, 110.0, 220.0, 440.0, 860.0);
    for (int k = 0; k < 6; k++) {
      float d_px = steps[k];
      float ok;
      highp float h_occ = fast_ground(p + sun_p * d_px, ok);
      if (ok > 0.5) {
        highp float d_m = d_px / max(u_v_haze.w, 1e-4);
        highp float excess = h_occ - h - d_m * tan_alt;
        cs = max(cs, clamp(excess / (d_m * 0.20 + 14.0), 0.0, 1.0));
      }
    }
    cs *= u_cast_shadow;
  }
  v_cast_shadow = cs;
|}
     else "")
  ^ "}\n"

(* Specialized noise helpers for terrain_view: avoids pulling Chunk_renderer's
   full water-ripples/Voronoi-stones/ridgy-branch uber-helper into the fragment shader. *)
let terrain_noise_glsl ~steep =
  {|uniform mediump sampler2D u_noise;
float noiseGrid1(highp vec2 p) {
  highp vec2 i = floor(p);
  vec2 f = vec2(p - i);
  vec4 h = texelFetch(u_noise, ivec2(i) & 127, 1);
  f = f * f * (3.0 - 2.0 * f);
  return mix(mix(h.r, h.g, f.x), mix(h.b, h.a, f.x), f.y);
}
|}
  ^
  if steep then
    {|float noiseAt(highp vec2 p) {
  return texelFetch(u_noise, ivec2(p) & 255, 0).r;
}
float noiseGrid0(highp vec2 p) {
  highp vec2 i = floor(p);
  vec2 f = vec2(p - i);
  vec4 h = texelFetch(u_noise, ivec2(i) & 255, 0);
  f = f * f * (3.0 - 2.0 * f);
  return mix(mix(h.r, h.g, f.x), mix(h.b, h.a, f.x), f.y);
}
float noiseGrid2Ridgy(highp vec2 p) {
  highp vec2 i = floor(p);
  vec2 f = vec2(p - i);
  vec4 h = texelFetch(u_noise, ivec2(i) & 63, 2);
  h = 1.0 - abs(2.0 * h - 1.0);
  f = f * f * (3.0 - 2.0 * f);
  return mix(mix(h.r, h.g, f.x), mix(h.b, h.a, f.x), f.y);
}
float sides(float slope) { return smoothstep(0.8, 1.4, slope); }
|}
  else ""

(* A contour line of the pictures would go up and down with the triangles of a steep side,
   where the least error of place is a large one of height. There, the lines are those of
   the heights of the mesh itself. Not where the ground is less steep: the heights are
   too coarse for it. *)
let fragment ~cast_shadow ~far_count ~steep =
  {|#version 300 es
precision mediump float;
uniform sampler2D u_near;
uniform sampler2D u_middle;
uniform sampler2D u_afar;
uniform sampler2D u_far1;
|}
  ^ (if far_count >= 5 then "uniform sampler2D u_far2;\n" else "")
  ^ {|uniform int u_count;
uniform highp vec3 u_views[10];  // to the clip space of each picture
uniform highp sampler2D u_slopes[5]; // the way down, east and north, in each picture
uniform highp vec2 u_shade;     // height of the centre, contrast
uniform vec2 u_turn;      // cosine and sine of the bearing
uniform highp vec4 u_haze;      // colour, distance it takes
uniform vec3 u_ground;    // the colour of what is not drawn yet
|}
  ^ (if steep then
       "uniform highp vec4 u_lines[3];   // of the first pictures: interval, \
        phases, pixels of the view for one\n"
     else "")
  ^ {|uniform highp vec4 u_line;       // CSS pixels for a metre, their device pixels, distance of the eye, dark
uniform mediump float u_tilt_w;  // smoothstep(0.15, 0.70, sin(pitch))
in highp vec2 v_at;
in highp float v_away;
in highp float v_height;
in mediump float v_haze;
|}
  ^ (if cast_shadow then "in mediump float v_cast_shadow;\n" else "")
  ^ {|in mediump vec3 v_view_dir;
out vec4 o_colour;
uniform sampler2D u_kinds1;       // what the ground is made of (rgb) + water mask (a)
uniform sampler2D u_kinds2;
uniform vec4 u_textures;          // of the woods and the rock, of the scree; whether there
uniform highp vec4 u_paper;       // its place at the centre, east, north and up; units for a pixel
uniform highp vec4 u_paper_at;    // units for a metre up; levels above the coarsest; rotation
|}
  ^ Relief.light_glsl ^ Relief.shade_glsl
  ^ (if steep then Relief.cliffs_glsl else "")
  ^ terrain_noise_glsl ~steep
  ^ (if steep then
       {|// The grain of the paper laid on a steep side: along the dominant horizontal axis, and up.
float side(highp vec2 xy, bool use_y, vec3 kinds, float level, float w_max) {
  float vis = 1.0 - smoothstep(1.0, 2.0, w_max * exp2(level));
  if (vis <= 0.0) return 0.0;
  highp float z = v_height * u_paper_at.x + u_paper.z;
  highp vec2 q = vec2(use_y ? xy.y : xy.x, z);
  float n = floor(level), t = level - n;
  q *= exp2(n);
  float mid = noiseGrid0(q * 2.0) - 0.5;
  float a = 0.70 * (noiseGrid0(q) - 0.5) + 0.30 * mid;
  float b = 0.70 * mid + 0.30 * (noiseGrid0(q * 4.0) - 0.5);
  float g = 0.068 * mix(a, b, t);
  // Dominant landcover texture on the steep face (rock, woods, or scree).
  vec3 much = kinds * u_textures.xxy;
  float w = max(much.r, max(much.g, much.b));
  if (w > 0.01) {
    highp vec2 ql = t > 0.5 ? q * 2.0 : q;
    float gl = t > 0.5 ? b : a;
    float over;
    if (much.r >= much.g && much.r >= much.b) {
      highp vec2 p = vec2(ql.x + ql.y, 2.0 * ql.y - ql.x);
      float rn = noiseGrid2Ridgy(p * 0.25) - 0.5;
      float crack = (1.0 - smoothstep(0.01, 0.14, abs(rn)))
                  * (1.0 - smoothstep(-0.15, 0.20, gl));
      over = 0.085 * rn - 0.095 * (crack - 0.13);
    } else if (much.g >= much.b) {
      highp vec2 p = vec2(ql.x + ql.y, ql.y - ql.x);
      float wn = noiseGrid1(p * 0.5) - 0.5;
      over = 0.05 * (smoothstep(-0.15, 0.15, wn + 0.32 * gl) - 0.5);
    } else {
      highp vec2 p = vec2(ql.x + ql.y, ql.y - ql.x) * 0.45;
      highp vec2 cell = floor(p);
      vec2 f = vec2(p - cell);
      vec2 j = vec2(noiseAt(cell), noiseAt(cell + vec2(37.0, 91.0)));
      vec2 d = 0.12 + 0.76 * j - f;
      over = 0.08 * (2.0 * j.x - 1.0) * (1.0 - smoothstep(0.11, 0.25, dot(d, d)));
    }
    g += w * over * (u_line.w > 0.0 ? 0.6 : 1.0);
  }
  return g * vis;
}
float line(highp float interval, highp float phase, highp float grad, float width, vec2 crowded) {
  float density = float(grad * u_line.y / interval);
  float fade = 1.0 - smoothstep(crowded.x, crowded.y, density);
  highp float from = abs(fract(phase + v_height / interval + 0.5) - 0.5) * interval;
  float radius = 0.5 * width * float(u_line.y);
  return fade * (1.0 - smoothstep(radius - 0.5, radius + 0.5, float(from / max(grad, 1e-7))));
}
// As in the relief
float lines(highp vec4 l, highp float grad, float inv_away) {
  if (l.x <= 0.0) return 0.0;
  float wide = float(l.w) * min(1.5, inv_away);
  float major = line(5.0 * l.x, l.z, grad, 1.25 * wide, vec2(1.0 / 6.0, 1.0 / 3.0));
  float minor = line(l.x, l.y, grad, 0.80 * wide, vec2(1.0 / 8.0, 1.0 / 4.0));
  return major * 0.44 + (1.0 - major) * minor * 0.28;
}
|}
     else "")
  ^ {|highp vec2 ax, ay;     // from this pixel to the next ones
vec2 down;
vec4 sum;        // what is seen (rgb and ground-shading mask in a), and what is left for the next pictures
float left;
float look(sampler2D s, highp sampler2D slopes, highp vec3 vx, highp vec3 vy) {
  if (left <= 0.0) return 0.0;
  highp vec3 at = vec3(v_at, 1.0);
  highp vec2 q = vec2(dot(at, vx), dot(at, vy));
  highp vec2 e = abs(q);
  float inside = 1.0 - smoothstep(0.90, 0.98, float(max(e.x, e.y)));
  if (inside > 0.0) {
    highp vec2 dx = 0.5 * vec2(dot(ax, vx.xy), dot(ax, vy.xy));
    highp vec2 dy = 0.5 * vec2(dot(ay, vx.xy), dot(ay, vy.xy));
    float w = left * inside;
    vec4 t = textureGrad(s, 0.5 + 0.5 * q, dx, dy);
    sum += w * t;
    if (t.a > 0.004)
      down += (w * t.a) * textureGrad(slopes, 0.5 + 0.5 * q, dx, dy).rg;
    left *= 1.0 - inside;
  }
  return inside;
}
void main() {
  ax = dFdx(v_at);
  ay = dFdy(v_at);
|}
  ^ (if steep then "  highp vec2 dh = vec2(dFdx(v_height), dFdy(v_height));\n"
     else "")
  ^ {|  sum = vec4(0.0);
  down = vec2(0.0);
  left = 1.0;
  float a = look(u_near, u_slopes[0], u_views[0], u_views[1]);
  float b = look(u_middle, u_slopes[1], u_views[2], u_views[3]);
  float c = look(u_afar, u_slopes[2], u_views[4], u_views[5]);
  if (u_count >= 4) look(u_far1, u_slopes[3], u_views[6], u_views[7]);
|}
  ^ (if far_count >= 5 then
       "  if (u_count >= 5) look(u_far2, u_slopes[4], u_views[8], u_views[9]);\n"
     else "")
  ^ {|  float seen = 1.0 - left;
  if (seen <= 0.0) {
    o_colour = vec4(mix(u_ground, u_haze.rgb, v_haze), 1.0);
    return;
  }
  vec3 colour = sum.rgb / seen;
  // Alpha holds the landcover mask (1 on ground, 0 on roads, water, flat buildings).
  float shade_mask = sum.a / seen;
  vec4 lit = vec4(0.0);
  float light = 0.0;
  if (shade_mask > 0.01) {
    // The light stays at the top left of the screen, however old the pictures.
    down /= sum.a;
    down = vec2(down.x * u_turn.x - down.y * u_turn.y, down.x * u_turn.y + down.y * u_turn.x);
    lit = shade(normalize(vec3(down, 1.0)), float(u_shade.x + v_height), float(u_shade.y), light);
|}
  ^ (if cast_shadow then
       {|    float cs = v_cast_shadow;
    if (cs > 0.0 && light > 0.0) {
      lit *= 1.0 - 0.65 * cs;
    }
|}
     else "")
  ^ {|    lit *= shade_mask;
    colour = lit.rgb + (1.0 - lit.a) * colour;
|}
  ^ (if cast_shadow then
       {|    if (cs > 0.0) {
      vec3 cast_tint = u_line.w > 0.0 ? vec3(0.06, 0.08, 0.14) : vec3(0.14, 0.21, 0.36);
      float sun_fac = clamp(0.65 + 0.55 * light, 0.35, 1.0);
      colour = mix(colour, cast_tint, cs * shade_mask * 0.25 * sun_fac);
    }
|}
     else "")
  ^ "  }\n"
  ^ (if steep then
       {|  // Steep cliff contours & side textures vs water Fresnel/ripples are mutually
  // exclusive in scope so Mali keeps the full shader within 32 work registers (100% occ).
  if (shade_mask > 0.5) {
    highp float det = ax.x * ay.y - ax.y * ay.x;
    highp vec2 slope = abs(det) < 1e-9 ? vec2(0.0)
      : vec2(dh.x * ay.y - dh.y * ax.y, dh.y * ax.x - dh.x * ay.x)
        * (u_line.x / det);
    float slope_len = float(length(slope));
    float w_max = float(max(max(abs(ax.x) + abs(ay.x), abs(ax.y) + abs(ay.y)) * u_paper.w,
                            (abs(dh.x) + abs(dh.y)) * u_paper_at.x));
    highp float grad = length(dh);
    vec2 r_rot = u_paper_at.zw;
    mat2 back = mat2(r_rot.x, -r_rot.y, r_rot.y, r_rot.x);
    highp vec2 bs = back * slope;
    bool use_y = abs(bs.x) >= abs(bs.y);
    float inv_away = float(u_line.z / max(v_away, 1.0));
    float steep = cliffs(slope_len);
    if (steep > 0.0) {
      vec4 ink = line_ink(lit, light, u_line.w > 0.0);
      highp vec4 lp = a >= 0.5 ? u_lines[0] : (b >= 0.5 ? u_lines[1] : u_lines[2]);
      float l = lines(lp, grad, inv_away) * steep * shade_mask;
      colour = mix(colour, ink.rgb, l * ink.a);
    }
    float upright = sides(slope_len) * max(max(a, b), c);
    if (upright > 0.0) {
      highp vec3 at = vec3(v_at, 1.0);
      float w1 = clamp(a + b, 0.0, 1.0);
      vec3 kinds = vec3(0.0);
      if (u_textures.w > 0.0 && (w1 < 1.0 || u_textures.z <= 0.0))
        kinds = textureLod(u_kinds2,
          0.5 + 0.5 * vec2(dot(at, u_views[4]), dot(at, u_views[5])), 0.0).rgb;
      if (u_textures.z > 0.0 && w1 > 0.0)
        kinds = mix(kinds, textureLod(u_kinds1,
          0.5 + 0.5 * vec2(dot(at, u_views[2]), dot(at, u_views[3])), 0.0).rgb, w1);
      highp vec2 back_at = back * v_at * u_paper.w + u_paper.xy;
      float level = clamp(float(u_paper_at.y) + log2(inv_away), 0.0, 7.0);
      colour += upright * shade_mask * side(back_at, use_y, kinds, level, w_max);
    }
  } else if (colour.b - colour.r > 0.02) {
|}
     else "  if (shade_mask < 0.99 && colour.b - colour.r > 0.02) {\n")
  ^ {|    // Soft grazing-angle Fresnel sky sheen with continuous, Nyquist-filtered ripples on water.
    highp vec3 at = vec3(v_at, 1.0);
    float w1 = clamp(a + b, 0.0, 1.0);
    float water = 0.0;
    if (u_textures.w > 0.0 && (w1 < 1.0 || u_textures.z <= 0.0))
      water = max(w1, c) * textureLod(u_kinds2,
        0.5 + 0.5 * vec2(dot(at, u_views[4]), dot(at, u_views[5])), 0.0).a;
    if (u_textures.z > 0.0 && w1 > 0.0)
      water = mix(water, textureLod(u_kinds1,
        0.5 + 0.5 * vec2(dot(at, u_views[2]), dot(at, u_views[3])), 0.0).a, w1);
    water *= (1.0 - shade_mask) * smoothstep(0.02, 0.08, colour.b - colour.r);
    if (water > 0.01) {
      vec2 r_rot = u_paper_at.zw;
      mat2 back = mat2(r_rot.x, -r_rot.y, r_rot.y, r_rot.x);
      highp vec2 back_at = back * v_at * u_paper.w + u_paper.xy;
      float w_pix = float(0.5 * max(length(ax), length(ay)) * u_paper.w);
      // Crossfade two world-locked octaves across zoom and distance to avoid shimmer/pops.
      float wlvl = clamp(float(u_paper_at.y) + log2(float(u_line.z / max(v_away, 1.0))) - 0.6, 0.0, 6.0);
      float wn = floor(wlvl), wt = wlvl - wn;
      highp float wscale = exp2(wn);
      highp vec2 wq0 = (0.5 * back_at) * wscale;
      float w_base = w_pix * float(wscale);
      float aa0 = 1.0 - smoothstep(0.25, 0.65, w_base);
      vec2 r0 = vec2(noiseGrid1(wq0) - 0.5,
                     noiseGrid1(wq0 + vec2(37.0, 91.0)) - 0.5) * aa0;
      float aa1 = 1.0 - smoothstep(0.25, 0.65, w_base * 2.0);
      vec2 r1 = vec2(noiseGrid1(wq0 * 2.0) - 0.5,
                     noiseGrid1(wq0 * 2.0 + vec2(37.0, 91.0)) - 0.5) * aa1;
      vec2 rip = mix(r0, r1, wt) * 0.13;
      vec3 nw = normalize(vec3(rip, 1.0));
      vec3 view_dir = normalize(v_view_dir);
      float ndv = clamp(dot(nw, view_dir), 0.0, 1.0);
      float fx = 1.0 - ndv;
      float fresnel = mix(fx, fx * fx, 0.85);
      bool is_dark = u_line.w > 0.0;
      vec3 base_w = is_dark
        ? colour * vec3(0.95, 0.97, 1.00)
        : colour * vec3(0.91, 0.95, 1.00);
      vec3 sky_refl = is_dark
        ? mix(u_haze.rgb, vec3(0.19, 0.28, 0.40), 0.70)
        : mix(u_haze.rgb, vec3(0.96, 0.98, 1.0), 0.55);
      float fresnel_w = is_dark
        ? clamp(0.02 + 0.30 * fresnel, 0.0, 0.32)
        : clamp(0.05 + 0.52 * fresnel, 0.0, 0.54);
      vec3 wcol = mix(base_w, sky_refl, fresnel_w);
      // Layered top-left sunlight sheen blended toward sun_col to preserve ripple contrast without clipping.
      const vec3 sun_v = vec3(-0.4628, 0.5634, 0.6841);
      vec3 half_v = normalize(sun_v + view_dir);
      float ndh = max(dot(nw, half_v), 0.0);
      float n2 = ndh * ndh;
      float n4 = n2 * n2;
      float n8 = n4 * n4;
      float n13 = n8 * n4 * ndh;
      float n16 = n8 * n8;
      float n36 = n16 * n16 * n4;
      float spec = clamp(0.24 * n13 + 0.34 * n36, 0.0, 0.52);
      if (is_dark) spec *= 0.38;
      vec3 sun_col = is_dark ? vec3(0.30, 0.40, 0.54) : vec3(1.0, 0.99, 0.95);
      wcol = mix(wcol, sun_col, spec);
      colour = mix(colour, wcol, water * u_tilt_w);
    }
  }
  o_colour = vec4(mix(mix(u_ground, colour, seen), u_haze.rgb, v_haze), 1.0);
}
|}

let create (gl : Gl.ctx) =
  match
    Js.Opt.to_option (gl##getExtension (Js.string "EXT_color_buffer_float"))
  with
  | None -> None
  | Some _ -> (
      try
        let make_prog ~name ~cast_shadow ~far_count ~steep =
          let program =
            Gl.program gl ~name ~vertex:(vertex ~cast_shadow)
              ~fragment:(fragment ~cast_shadow ~far_count ~steep)
          in
          let persp = Perspective.locs gl program in
          gl##useProgram program;
          let u name = Gl.uniform_if_used gl program name in
          List.iteri
            (fun i name -> gl##uniform1i (u name) (first_unit + i))
            [ "u_near"; "u_middle"; "u_afar"; "u_far1"; "u_far2" ];
          gl##uniform1i (u "u_kinds1") (first_unit + 5);
          gl##uniform1i (u "u_kinds2") (first_unit + 6);
          (* Units above 16: a shader may read 16 textures, of at least 32 units. *)
          gl##uniform1iv (u "u_slopes")
            (Js.array (Array.init 5 (fun i -> slopes_unit + i)));
          gl##uniform1i (u "u_noise") 2;
          let locs =
            {
              persp;
              u_far = u "u_far";
              u_count = u "u_count";
              u_views =
                Array.init 10 (fun i -> u (Printf.sprintf "u_views[%d]" i));
              u_lines =
                Array.init 3 (fun i -> u (Printf.sprintf "u_lines[%d]" i));
              u_shade = u "u_shade";
              u_turn = u "u_turn";
              u_haze = u "u_haze";
              u_ground = u "u_ground";
              u_textures = u "u_textures";
              u_paper = u "u_paper";
              u_paper_at = u "u_paper_at";
              u_line = u "u_line";
              u_rot = u "u_rot";
              u_square = u "u_square";
              u_cell = u "u_cell";
              u_cells = u "u_cells";
              u_cast_shadow = u "u_cast_shadow";
              u_v_haze = u "u_v_haze";
              u_v_eye = u "u_v_eye";
              u_tilt_w = u "u_tilt_w";
            }
          in
          { program; locs }
        in
        let prog_4_cast =
          lazy
            (make_prog ~name:"terrain view 4" ~cast_shadow:true ~far_count:4
               ~steep:true)
        and prog_4_plain =
          lazy
            (make_prog ~name:"terrain view 4 plain" ~cast_shadow:false
               ~far_count:4 ~steep:true)
        and prog_5_cast =
          lazy
            (make_prog ~name:"terrain view 5" ~cast_shadow:true ~far_count:5
               ~steep:true)
        and prog_5_plain =
          lazy
            (make_prog ~name:"terrain view 5 plain" ~cast_shadow:false
               ~far_count:5 ~steep:true)
        and prog_flat =
          lazy
            (make_prog ~name:"terrain view flat" ~cast_shadow:false ~far_count:4
               ~steep:false)
        and prog_5_flat =
          lazy
            (make_prog ~name:"terrain view 5 flat" ~cast_shadow:false
               ~far_count:5 ~steep:false)
        in
        let vao = gl##createVertexArray in
        gl##bindVertexArray vao;
        let make_meshes cells =
          let mesh hole =
            let q = cells / 4 in
            let chunks = ref [] and blocks = ref [] and total = ref 0 in
            for by = 0 to 3 do
              for bx = 0 to 3 do
                let l = ref [] and n = ref 0 in
                for j = ((by + 1) * q) - 1 downto by * q do
                  for i = ((bx + 1) * q) - 1 downto bx * q do
                    let inside =
                      match hole with
                      | None -> false
                      | Some (x, y) ->
                          i >= q + x
                          && i < (3 * q) + x
                          && j >= q + y
                          && j < (3 * q) + y
                    in
                    if not inside then begin
                      let a = (j * (cells + 1)) + i in
                      let b = a + cells + 1 in
                      l := a :: (a + 1) :: b :: b :: (a + 1) :: (b + 1) :: !l;
                      n := !n + 6
                    end
                  done
                done;
                if !n > 0 then begin
                  blocks :=
                    { bx; by; byte_offset = 2 * !total; count = !n } :: !blocks;
                  chunks := !l :: !chunks;
                  total := !total + !n
                end
              done
            done;
            let index = new%js Typed_array.uint16Array !total in
            let pos = ref 0 in
            List.iter
              (fun l ->
                List.iter
                  (fun v ->
                    Typed_array.set index !pos v;
                    incr pos)
                  l)
              (List.rev !chunks);
            let buf = gl##createBuffer in
            gl##bindBuffer gl##._ELEMENT_ARRAY_BUFFER_ buf;
            gl##bufferData gl##._ELEMENT_ARRAY_BUFFER_ index gl##._STATIC_DRAW_;
            (buf, Array.of_list (List.rev !blocks))
          in
          Array.map mesh
            [| None; Some (0, 0); Some (1, 0); Some (0, 1); Some (1, 1) |]
        in
        let meshes_flat = make_meshes cells_flat
        and meshes_coarse = make_meshes cells_coarse
        and meshes_fine = make_meshes cells_fine in
        gl##bindVertexArray_ Js.null;
        let heights = gl##createTexture in
        gl##activeTexture gl##._TEXTURE0;
        let target = gl##._TEXTURE_2D_ARRAY_ in
        gl##bindTexture target heights;
        let set k v = gl##texParameteri target k v in
        set gl##._TEXTURE_MIN_FILTER_ gl##._LINEAR;
        set gl##._TEXTURE_MAG_FILTER_ gl##._LINEAR;
        set gl##._TEXTURE_WRAP_S_ gl##._CLAMP_TO_EDGE_;
        set gl##._TEXTURE_WRAP_T_ gl##._CLAMP_TO_EDGE_;
        let rg16f = Js.Unsafe.get gl (Js.string "RG16F") in
        gl##texStorage3D target 1 rg16f heights_size heights_size 4;
        let heights_fbo = gl##createFramebuffer in
        gl##bindFramebuffer gl##._FRAMEBUFFER heights_fbo;
        gl##framebufferTextureLayer
          gl##._FRAMEBUFFER gl##._COLOR_ATTACHMENT0_ heights 0 0;
        let ok =
          gl##checkFramebufferStatus gl##._FRAMEBUFFER
          == gl##._FRAMEBUFFER_COMPLETE_
        in
        gl##bindFramebuffer_ gl##._FRAMEBUFFER Js.null;
        if not ok then failwith "no target for the heights";
        let slopes_fbo = gl##createFramebuffer in
        let near_fbo = gl##createFramebuffer in
        let near_ds = Js.Unsafe.meth_call gl "createRenderbuffer" [||] in
        let full_fbo = gl##createFramebuffer in
        let full_ds = Js.Unsafe.meth_call gl "createRenderbuffer" [||] in
        let half_fbo = gl##createFramebuffer in
        let half_ds = Js.Unsafe.meth_call gl "createRenderbuffer" [||] in
        let blank fmt =
          let tex = gl##createTexture in
          gl##bindTexture gl##._TEXTURE_2D_ tex;
          let set k v = gl##texParameteri gl##._TEXTURE_2D_ k v in
          set gl##._TEXTURE_MIN_FILTER_ gl##._NEAREST;
          set gl##._TEXTURE_MAG_FILTER_ gl##._NEAREST;
          set gl##._TEXTURE_WRAP_S_ gl##._CLAMP_TO_EDGE_;
          set gl##._TEXTURE_WRAP_T_ gl##._CLAMP_TO_EDGE_;
          gl##texStorage2D gl##._TEXTURE_2D_ 1 fmt 1 1;
          gl##bindFramebuffer gl##._FRAMEBUFFER slopes_fbo;
          gl##framebufferTexture2D gl##._FRAMEBUFFER gl##._COLOR_ATTACHMENT0_
            gl##._TEXTURE_2D_ tex 0;
          gl##viewport 0 0 1 1;
          gl##clearColor (Js.float 0.) (Js.float 0.) (Js.float 0.) (Js.float 1.);
          gl##clear gl##._COLOR_BUFFER_BIT_;
          gl##bindFramebuffer_ gl##._FRAMEBUFFER Js.null;
          tex
        in
        let no_slopes = blank rg16f in
        let no_kinds = blank gl##._RGBA8_ in
        let anisotropy =
          Js.Opt.to_option
            (gl##getExtension (Js.string "EXT_texture_filter_anisotropic"))
          |> Option.map (fun e ->
              let param : int =
                Js.Unsafe.get e (Js.string "TEXTURE_MAX_ANISOTROPY_EXT")
              and max_param : int =
                Js.Unsafe.get e (Js.string "MAX_TEXTURE_MAX_ANISOTROPY_EXT")
              in
              let max_v : Js.number_t Js.opt =
                Js.Unsafe.meth_call gl "getParameter"
                  [| Js.Unsafe.inject max_param |]
              in
              let limit =
                Js.Opt.case max_v
                  (fun () -> 4.)
                  (fun n -> Float.max 1. (Js.float_of_number n))
              in
              (param, limit))
        in
        Some
          {
            gl;
            prog_4_cast;
            prog_4_plain;
            prog_5_cast;
            prog_5_plain;
            prog_flat;
            prog_5_flat;
            vao;
            meshes_flat;
            meshes_coarse;
            meshes_fine;
            heights;
            heights_fbo;
            slopes_fbo;
            near_fbo;
            near_ds;
            full_fbo;
            full_ds;
            half_fbo;
            half_ds;
            no_slopes;
            no_kinds;
            buf_w = 0;
            buf_h = 0;
            near_w = 0;
            near_h = 0;
            pictures = [||];
            stage_near = None;
            stage_full = None;
            stage_half = None;
            stage_slopes_near = None;
            stage_slopes_full = None;
            stage_slopes_half = None;
            stage_kinds = None;
            job = None;
            turn = 0;
            prev_cam = None;
            vel_x = 0.;
            vel_y = 0.;
            prev_speed = 0.;
            height_views = Array.make 4 None;
            cell = 0.;
            drawn_h0 = Array.make 4 0.;
            stamps = Array.make 4 (-1);
            waiting = Array.make 5 Float.nan;
            anisotropy;
          }
      with Failure e | Gl.Error e ->
        Gl.report e;
        None)

(* ---- The three views ---- *)

type views = {
  pictures : Camera.t array;
  (* Half sizes and ordinate of the centre, CSS pixels at the zoom of the view. *)
  middle_box : float * float * float;
  afar_box : float * float * float;
}

(* How many are needed, the lowest ground being perhaps so many pixels below the
   centre. *)
let count (cam : Camera.t) ~below =
  let s = Camera.pixels_per_unit cam in
  let most =
    List.fold_left
      (fun m p ->
        let x, y = Camera.on_plane cam (-.below) p in
        let x, y = Camera.turn cam ((x -. cam.cx) *. s) ((y -. cam.cy) *. s) in
        Float.max m
          (Float.max
             (y /. (2.6 *. cam.height))
             (Float.abs x /. (1.8 *. cam.width))))
      0.
      [ (0., 0.); (cam.width, 0.) ]
  in
  (* One more than needed, there already when the map is zoomed out. *)
  if cam.zoom <. 7. then 3 else if most <=. 4. || cam.zoom <. 9. then 4 else 5

let near_height_ratio = 1.25

let views (cam : Camera.t) ~below =
  let w = cam.width and h = cam.height in
  let s = Camera.pixels_per_unit cam in
  let flat ?height_scale ~up ~size dzoom =
    let hs = Option.value ~default:size height_scale in
    let ex, ny = Camera.unturn cam 0. (up /. s) in
    let c =
      {
        cam with
        cx = cam.cx +. ex;
        cy = cam.cy +. ny;
        zoom = cam.zoom -. dzoom;
        width = w *. size;
        height = h *. hs;
        dpr = cam.dpr /. size;
      }
    in
    Camera.set_pitch c 0.;
    c
  in
  let k = Float.min 1. (cam.pitch /. 45.) in
  (* Find how close tall foreground mountains come along the bottom of the screen so
     the near picture (and middle picture underneath it) always cover the closest slopes. *)
  let y_bot =
    if cam.pitch <=. 0. || cam.flat_ground then -0.59 *. h *. k
    else
      List.fold_left
        (fun best frac ->
          let x, y = Camera.of_screen cam (frac *. w, h) in
          let _, py =
            Camera.turn cam ((x -. cam.cx) *. s) ((y -. cam.cy) *. s)
          in
          Float.min best py)
        (-0.59 *. h *. k)
        [ 0.08; 0.22; 0.36; 0.50; 0.64; 0.78; 0.92 ]
  in
  let extra =
    Float.max 0. (Float.min (0.38 *. h) ((-0.72 *. h *. k) -. y_bot))
  in
  let up0 = (-0.18 *. h *. k) -. extra in
  let y1 = (0.15 *. h *. k) -. extra
  and y2 = (1. *. h *. k) -. (0.8 *. extra) in
  let all =
    [|
      flat ~height_scale:near_height_ratio ~up:up0 ~size:1. 0.;
      flat ~up:y1 ~size:2. 0.;
      flat ~up:y2 ~size:2. 1.;
      flat ~up:(5.5 *. h) ~size:2. 2.8;
      flat ~up:(22. *. h) ~size:2. 4.6;
    |]
  in
  {
    pictures = Array.sub all 0 (count cam ~below);
    middle_box = (w, h, y1);
    afar_box = (2. *. w, 2. *. h, y2);
  }

(* From (x, y, 1), CSS pixels from the centre of the view, to the clip space of a view
   from above, that may be of a moment before. *)
let affine (cam : Camera.t) (c : Camera.t) =
  let s = Camera.pixels_per_unit cam and s' = Camera.pixels_per_unit c in
  let at x y =
    let e, n = Camera.unturn cam (x /. s) (y /. s) in
    let x, y =
      Camera.turn c ((cam.cx +. e -. c.cx) *. s') ((cam.cy +. n -. c.cy) *. s')
    in
    (2. *. x /. c.width, 2. *. y /. c.height)
  in
  let x0, y0 = at 0. 0. and x1, y1 = at 1000. 0. and x2, y2 = at 0. 1000. in
  ( ((x1 -. x0) /. 1000., (x2 -. x0) /. 1000., x0),
    ((y1 -. y0) /. 1000., (y2 -. y0) /. 1000., y0) )

let drawn_or (t : t) (v : views) i =
  match t.pictures.(i).drawn with Some (c, _) -> c | None -> v.pictures.(i)

let cover (t : t) (v : views) =
  let cam = v.pictures.(1) in
  let row (a, b, c) = (0.5 *. a *. cam.width, 0.5 *. b *. cam.height, c) in
  Array.concat
    (List.map
       (fun i ->
         let x, y = affine cam (drawn_or t v i) in
         [| row x; row y |])
       [ 0; 1 ])

let covers cover (v : views) x y =
  let cam = v.pictures.(1) in
  let s = Camera.pixels_per_unit cam in
  let px, py = Camera.turn cam ((x -. cam.cx) *. s) ((y -. cam.cy) *. s) in
  let px = 2. *. px /. cam.width and py = 2. *. py /. cam.height in
  let at (a, b, c) = Float.abs ((a *. px) +. (b *. py) +. c) in
  let inside i = Float.max (at cover.(i)) (at cover.(i + 1)) <. 0.94 in
  inside 0 || inside 2

let ahead (cam : Camera.t) up =
  let e, n = Camera.unturn cam 0. (up /. Camera.pixels_per_unit cam) in
  (cam.cx +. e, cam.cy +. n)

(* The first layer is of the near picture, from the same relief: its contour lines would
   zigzag on a steep side of other heights. The next are of the pictures from the third. *)
let picture_of layer = if layer = 0 then 0 else layer + 1

(* Where the middle of each layer of the heights is, screens before the centre. *)
let heights_ahead = [| 0.25; 0.9; 2.5; 10. |]

(* The pictures that are there: the further ones wait for their heights. *)
let shown (t : t) (v : views) =
  let n = min (Array.length v.pictures) (Array.length t.pictures) in
  let rec go i =
    if i < n && Option.is_some t.pictures.(i).drawn then go (i + 1) else i
  in
  max 3 (go 0)

let perspective (t : t) (cam : Camera.t) (v : views) ~h0 ~px_per_metre
    (half_width, half_height, y) =
  let of_box (a, b, c) =
    ( 0.5 *. a *. half_width,
      0.5 *. b *. half_height,
      0.5 +. (0.5 *. (c +. (b *. y))) )
  in
  let layers =
    List.init
      (shown t v - 1)
      (fun i ->
        let c =
          match t.height_views.(i) with
          | Some c -> c
          | None -> v.pictures.(picture_of i)
        in
        let mx, my = affine cam c in
        let bx, by =
          affine cam v.pictures.(if i = 0 then 1 else picture_of i)
        in
        let middle =
          let x, y =
            Camera.offset c (ahead cam (heights_ahead.(i) *. cam.height))
          in
          let at v =
            0.5 +. Float.max (-0.05) (Float.min 0.05 (v /. float heights_size))
          in
          (at x, at y)
        in
        {
          Perspective.map = (of_box mx, of_box my);
          above = t.drawn_h0.(i) -. h0;
          box = (of_box bx, of_box by);
          middle;
        })
  in
  Perspective.make cam ~half_width ~half_height ~y ~px_per_metre
    ~flat:(Extrude.flat_rate ~zoom:cam.zoom)
    ~heights:t.heights ~layers

(* Where there is no height, the level of the sea, that counts very little against the
   heights of another layer. *)
let draw_heights t layer ~h0 f =
  let gl = t.gl in
  gl##bindFramebuffer gl##._FRAMEBUFFER t.heights_fbo;
  gl##framebufferTextureLayer
    gl##._FRAMEBUFFER gl##._COLOR_ATTACHMENT0_ t.heights 0 layer;
  gl##viewport 0 0 heights_size heights_size;
  gl##disable gl##._BLEND;
  gl##disable gl##._DEPTH_TEST_;
  gl##clearColor
    (Js.float (-0.001 *. h0))
    (Js.float 0.001) (Js.float 0.) (Js.float 1.);
  gl##clear gl##._COLOR_BUFFER_BIT_;
  f ();
  gl##bindFramebuffer_ gl##._FRAMEBUFFER Js.null;
  gl##enable gl##._BLEND

let mip_levels cap w h =
  let m = max 1 (max w h) in
  min cap (1 + int_of_float (Float.floor (Float.log2 (float m))))

let make_picture_tex t ~pw ~ph ~aniso =
  let gl = t.gl in
  let levels = mip_levels 5 pw ph in
  let tex = gl##createTexture in
  gl##activeTexture gl##._TEXTURE0;
  gl##bindTexture gl##._TEXTURE_2D_ tex;
  let set k v = gl##texParameteri gl##._TEXTURE_2D_ k v in
  set gl##._TEXTURE_MIN_FILTER_ gl##._LINEAR_MIPMAP_LINEAR_;
  set gl##._TEXTURE_MAG_FILTER_ gl##._LINEAR;
  set gl##._TEXTURE_WRAP_S_ gl##._CLAMP_TO_EDGE_;
  set gl##._TEXTURE_WRAP_T_ gl##._CLAMP_TO_EDGE_;
  Option.iter
    (fun (name, limit) ->
      ignore
        (Js.Unsafe.meth_call gl "texParameterf"
           [|
             Js.Unsafe.inject gl##._TEXTURE_2D_;
             Js.Unsafe.inject name;
             Js.Unsafe.inject (Js.float (Float.min limit aniso));
           |]
          : Js.Unsafe.any))
    t.anisotropy;
  gl##texStorage2D gl##._TEXTURE_2D_ levels gl##._RGBA8_ pw ph;
  tex

let make_pictures t n =
  let gl = t.gl in
  let w = max 1 gl##.drawingBufferWidth
  and h = max 1 gl##.drawingBufferHeight in
  let hw = max 1 (w / 2) and hh = max 1 (h / 2) in
  let max_tex = gl##getParameter gl##._MAX_TEXTURE_SIZE_ in
  (* Sharper than the screen up to some size, and never less, but for a texture too large
     for the GPU. *)
  let within dim =
    Float.min
      (float dim /. float w)
      (float dim /. (float h *. near_height_ratio))
  in
  let boost =
    Float.min
      (Float.max 1. (Float.min 1.4 (within 2560)))
      (within (max 512 max_tex))
  in
  let nw = max 1 (int_of_float (Float.round (float w *. boost)))
  and nh =
    max 1 (int_of_float (Float.round (float h *. boost *. near_height_ratio)))
  in
  gl##activeTexture gl##._TEXTURE0;
  if t.buf_w <> w || t.buf_h <> h then begin
    t.job <- None;
    Array.iter
      (fun (p : target) ->
        gl##deleteTexture p.tex;
        Option.iter (fun k -> gl##deleteTexture k) p.kinds;
        Option.iter (fun k -> gl##deleteTexture k) p.slopes)
      t.pictures;
    let drop_opt r = Option.iter (fun tex -> gl##deleteTexture tex) r in
    drop_opt t.stage_near;
    drop_opt t.stage_full;
    drop_opt t.stage_half;
    drop_opt t.stage_slopes_near;
    drop_opt t.stage_slopes_full;
    drop_opt t.stage_slopes_half;
    drop_opt t.stage_kinds;
    t.stage_near <- None;
    t.stage_full <- None;
    t.stage_half <- None;
    t.stage_slopes_near <- None;
    t.stage_slopes_full <- None;
    t.stage_slopes_half <- None;
    t.stage_kinds <- None;
    t.pictures <- [||];
    t.buf_w <- w;
    t.buf_h <- h;
    t.near_w <- nw;
    t.near_h <- nh;
    let rbt = Js.Unsafe.get gl (Js.string "RENDERBUFFER") in
    let ds_fmt = Js.Unsafe.get gl (Js.string "DEPTH24_STENCIL8") in
    let ds_att = Js.Unsafe.get gl (Js.string "DEPTH_STENCIL_ATTACHMENT") in
    let attach_ds fbo ds dw dh =
      ignore
        (Js.Unsafe.meth_call gl "bindRenderbuffer" [| rbt; ds |]
          : Js.Unsafe.any);
      ignore
        (Js.Unsafe.meth_call gl "renderbufferStorage"
           [| rbt; ds_fmt; Js.Unsafe.inject dw; Js.Unsafe.inject dh |]
          : Js.Unsafe.any);
      gl##bindFramebuffer gl##._FRAMEBUFFER fbo;
      ignore
        (Js.Unsafe.meth_call gl "framebufferRenderbuffer"
           [| Js.Unsafe.inject gl##._FRAMEBUFFER; ds_att; rbt; ds |]
          : Js.Unsafe.any);
      gl##bindFramebuffer_ gl##._FRAMEBUFFER Js.null
    in
    attach_ds t.near_fbo t.near_ds nw nh;
    attach_ds t.full_fbo t.full_ds w h;
    attach_ds t.half_fbo t.half_ds hw hh;
    ignore
      (Js.Unsafe.meth_call gl "bindRenderbuffer"
         [| rbt; Js.Unsafe.inject Js.null |]
        : Js.Unsafe.any)
  end;
  let had = Array.length t.pictures in
  if had < n then begin
    t.pictures <-
      Array.append t.pictures
      @@ Array.init (n - had) (fun j ->
          let idx = had + j in
          let pw, ph, aniso =
            if idx = 0 then (t.near_w, t.near_h, 8.)
            else if idx < 3 then (w, h, 8.)
            else (hw, hh, 4.)
          in
          let tex = make_picture_tex t ~pw ~ph ~aniso in
          {
            tex;
            tw = pw;
            th = ph;
            drawn = None;
            contents = { chunks = []; tiles = [] };
            src_chunks = -1;
            src_tiles = -1;
            src_trees = -1;
            kinds = None;
            slopes = None;
            interval = 0.;
          })
  end

(* The slopes of the ground of a picture: supersampled for near, full resolution
   for middle (sharp Alpine ridges at zero per-frame cost), half for distant. *)
let draw_slopes_tex t ~size:(w, h) ~reuse f =
  let gl = t.gl in
  gl##activeTexture gl##._TEXTURE0;
  let tex =
    match reuse with
    | Some s -> s
    | None ->
        let s = gl##createTexture in
        gl##bindTexture gl##._TEXTURE_2D_ s;
        let set k v = gl##texParameteri gl##._TEXTURE_2D_ k v in
        set gl##._TEXTURE_MIN_FILTER_ gl##._LINEAR_MIPMAP_LINEAR_;
        set gl##._TEXTURE_MAG_FILTER_ gl##._LINEAR;
        set gl##._TEXTURE_WRAP_S_ gl##._CLAMP_TO_EDGE_;
        set gl##._TEXTURE_WRAP_T_ gl##._CLAMP_TO_EDGE_;
        gl##texStorage2D gl##._TEXTURE_2D_ (mip_levels 4 w h)
          (Js.Unsafe.get gl (Js.string "RG16F"))
          w h;
        s
  in
  gl##bindFramebuffer gl##._FRAMEBUFFER t.slopes_fbo;
  gl##framebufferTexture2D gl##._FRAMEBUFFER gl##._COLOR_ATTACHMENT0_
    gl##._TEXTURE_2D_ tex 0;
  gl##viewport 0 0 w h;
  gl##disable gl##._BLEND;
  gl##disable gl##._DEPTH_TEST_;
  gl##clearColor (Js.float 0.) (Js.float 0.) (Js.float 0.) (Js.float 1.);
  gl##clear gl##._COLOR_BUFFER_BIT_;
  let some = f () in
  gl##bindFramebuffer_ gl##._FRAMEBUFFER Js.null;
  gl##enable gl##._BLEND;
  gl##activeTexture gl##._TEXTURE0;
  if some then begin
    gl##bindTexture gl##._TEXTURE_2D_ tex;
    gl##generateMipmap gl##._TEXTURE_2D_;
    Some tex
  end
  else begin
    gl##deleteTexture tex;
    None
  end

let detach_colour (gl : Gl.ctx) fbo =
  gl##bindFramebuffer gl##._FRAMEBUFFER fbo;
  ignore
    (Js.Unsafe.meth_call gl "framebufferTexture2D"
       [|
         Js.Unsafe.inject gl##._FRAMEBUFFER;
         Js.Unsafe.inject gl##._COLOR_ATTACHMENT0_;
         Js.Unsafe.inject gl##._TEXTURE_2D_;
         Js.Unsafe.inject Js.null;
         Js.Unsafe.inject 0;
       |]
      : Js.Unsafe.any);
  gl##bindFramebuffer_ gl##._FRAMEBUFFER Js.null

(* Renders the kinds of ground directly into the half-resolution non-MSAA FBO. *)
let draw_kinds_tex t ~reuse f =
  let gl = t.gl in
  let w = max 1 (t.buf_w / 2) and h = max 1 (t.buf_h / 2) in
  gl##activeTexture gl##._TEXTURE0;
  let tex =
    match reuse with
    | Some k -> k
    | None ->
        let k = gl##createTexture in
        gl##bindTexture gl##._TEXTURE_2D_ k;
        let set k v = gl##texParameteri gl##._TEXTURE_2D_ k v in
        set gl##._TEXTURE_MIN_FILTER_ gl##._LINEAR;
        set gl##._TEXTURE_MAG_FILTER_ gl##._LINEAR;
        set gl##._TEXTURE_WRAP_S_ gl##._CLAMP_TO_EDGE_;
        set gl##._TEXTURE_WRAP_T_ gl##._CLAMP_TO_EDGE_;
        gl##texStorage2D gl##._TEXTURE_2D_ 1 gl##._RGBA8_ w h;
        k
  in
  gl##bindFramebuffer gl##._FRAMEBUFFER t.half_fbo;
  gl##framebufferTexture2D gl##._FRAMEBUFFER gl##._COLOR_ATTACHMENT0_
    gl##._TEXTURE_2D_ tex 0;
  let some = f ~fbo:t.half_fbo ~size:(w, h) () in
  detach_colour gl t.half_fbo;
  if some then Some tex
  else begin
    gl##deleteTexture tex;
    None
  end

(* The size of the cells of the first square and of the heights, Mercator metres: a power of
   2, so the same places as the view moves. The heights reach from under the eye to
   almost three screens away. *)
let cell (t : t) (cam : Camera.t) =
  let px = Float.hypot (1.4 *. cam.width) (1.9 *. cam.height) in
  let least =
    2. *. px /. float (heights_size - 32) /. Camera.pixels_per_unit cam
  in
  (* The same for some zoom around: over a relief the zoom changes a little as the view
     moves, and the ridges would go up and down with the size. *)
  if not (t.cell >=. least && t.cell <=. 2.7 *. least) then
    t.cell <- Float.pow 2. (Float.ceil (Float.log2 (1.15 *. least)));
  t.cell

let snap x step = step *. Float.round (x /. step)

let heights_from_above t (cam : Camera.t) layer =
  let size = cell t cam *. Float.pow 4. (float (layer - 1)) in
  let x, y = ahead cam (heights_ahead.(layer) *. cam.height) in
  let c =
    {
      cam with
      (* The middles of the texels are at the corners of the cells. *)
      cx = snap x (16. *. size) +. (size /. 2.);
      cy = snap y (16. *. size) +. (size /. 2.);
      zoom = Map_format.Mercator.zoom_of_pixels_per_unit (1. /. size);
      width = float heights_size;
      height = float heights_size;
      dpr = 1.;
    }
  in
  Camera.set_pitch c 0.;
  Camera.set_bearing c 0.;
  c

(* The pictures lie on the ground: they stay right as the view moves, as far as they
   reach. So at most one is drawn a frame, the near one every other time, but for those
   that would be missed. *)
let update (t : t) (cam : Camera.t) (v : views) ~moving ~version ~chunk_stamp
    ~tree_stamp ~contents ~h0 ~exaggeration ~ready ~stamp ~heights ~slopes
    ~kinds ~picture ~start_picture =
  let wanted = v.pictures in
  let n = Array.length wanted in
  make_pictures t n;
  (* After a jump or a large zoom change, a picture from elsewhere cannot stand in: drop
     it so near ones redraw at once and far ones wait for their heights instead of showing
     stale terrain. *)
  let overlaps (c : Camera.t) (w : Camera.t) =
    Float.abs (c.zoom -. w.zoom) <=. 2.5
    &&
    let min_x, min_y, max_x, max_y = Camera.view_box c ~margin:0. in
    Camera.meets w ~margin:0. ~min_x ~min_y ~max_x ~max_y
  in
  for i = 0 to n - 1 do
    match t.pictures.(i).drawn with
    | Some (c, _) when not (overlaps c wanted.(i)) ->
        t.pictures.(i).drawn <- None;
        if i <> 1 then t.height_views.(max 0 (i - 1)) <- None
    | _ -> ()
  done;
  (* Pictures are sampled in world-locked coordinates via [affine], so small
     world-space shifts stay well inside the 0.90 blend region at full
     sharpness and do not need a redundant re-bake once motion stops. *)
  let close i (c : Camera.t) (w : Camera.t) =
    let x, y = Camera.offset w (c.cx, c.cy) in
    let reach, zoom, turn =
      if i = 0 then (0.035, 0.015, 2.)
      else if i = 1 then (0.06, 0.03, 5.)
      else if i = 2 then (0.10, 0.05, 8.)
      else (0.12, 0.06, 10.)
    in
    Float.abs x <=. reach *. w.width
    && Float.abs y <=. reach *. w.height
    && Float.abs (c.zoom -. w.zoom) <=. zoom
    && Float.abs (Camera.difference c.bearing w.bearing) <=. turn
  in
  let time = Js.to_float Performance.performance##now in
  let prev_speed = t.prev_speed in
  (match t.prev_cam with
  | Some (cx0, cy0, z0, t0) when moving ->
      let dt = time -. t0 in
      if dt >. 2. && dt <. 100. && Float.abs (cam.zoom -. z0) <. 0.05 then begin
        let vx = (cam.cx -. cx0) /. dt and vy = (cam.cy -. cy0) /. dt in
        t.vel_x <- (0.4 *. t.vel_x) +. (0.6 *. vx);
        t.vel_y <- (0.4 *. t.vel_y) +. (0.6 *. vy)
      end
      else begin
        t.vel_x <- 0.;
        t.vel_y <- 0.
      end
  | _ ->
      t.vel_x <- 0.;
      t.vel_y <- 0.);
  let speed = Float.hypot t.vel_x t.vel_y in
  t.prev_speed <- speed;
  (* Only attenuate lead on sharp braking (e.g. stopping a drag), not on gentle
     fling friction (~0.94/frame), so fast mobile flings still pan cleanly into
     freshly baked pictures without under-leading. *)
  let lead_scale =
    if prev_speed >. 0. && speed <. 0.80 *. prev_speed then
      let r = speed /. (0.80 *. prev_speed) in
      r *. r
    else 1.
  in
  t.prev_cam <- Some (cam.cx, cam.cy, cam.zoom, time);
  (* During active panning, bias newly started pictures slightly ahead along the
     smoothed pan direction so the camera pans into the freshly baked picture.
     Keep distant clamps strictly inside [close] so motion end does not force a
     redundant post-motion re-bake of distant pictures. *)
  let lead_cam i (c : Camera.t) =
    if (not moving) || (t.vel_x =. 0. && t.vel_y =. 0.) then c
    else
      let base_ms =
        if i = 0 then 38. else if i = 1 then 48. else if i = 2 then 55. else 60.
      in
      let lead_ms = base_ms *. lead_scale in
      let s = Camera.pixels_per_unit c in
      let px, py =
        Camera.turn c (t.vel_x *. lead_ms *. s) (t.vel_y *. lead_ms *. s)
      in
      let max_x, max_y =
        if i = 0 then (0.065 *. c.width, 0.075 *. c.height)
        else if i = 1 then (0.058 *. c.width, 0.058 *. c.height)
        else if i = 2 then (0.095 *. c.width, 0.095 *. c.height)
        else (0.115 *. c.width, 0.115 *. c.height)
      in
      let clamp v lim = Float.max (-.lim) (Float.min lim v) in
      let px = clamp px max_x and py = clamp py max_y in
      let ex, ny = Camera.unturn c (px /. s) (py /. s) in
      { c with cx = c.cx +. ex; cy = c.cy +. ny }
  in
  (* When the map turns, a wider picture under it fills the corners, a little less sharp.
     Nothing is under the last one. *)
  let slack i =
    if i = 0 then (0.14, 35.)
    else if i = n - 1 then (0.18, 18.)
    else if i = 1 then (0.15, 25.)
    else (0.24, 24.)
  in
  let near_enough i (c : Camera.t) (w : Camera.t) =
    let x, y = Camera.offset w (c.cx, c.cy) in
    let reach, turn = slack i in
    Float.abs x <=. reach *. w.width
    && Float.abs y <=. reach *. w.height
    && (Float.abs (c.zoom -. w.zoom) <=. if i = 0 then 0.06 else 0.1)
    && Float.abs (Camera.difference c.bearing w.bearing) <=. turn
  in
  let same i c n =
    let ver = version i and ts = tree_stamp i in
    if n <> ver then false
    else
      let p = t.pictures.(i) in
      let sc = chunk_stamp i and st = stamp i in
      if sc = p.src_chunks && st = p.src_tiles && ts = p.src_trees then true
      else if news (contents i c) p.contents then false
      else begin
        p.src_chunks <- sc;
        p.src_tiles <- st;
        p.src_trees <- ts;
        true
      end
  in
  let exact i =
    match t.pictures.(i).drawn with
    | Some (c, n) -> close i c wanted.(i) && same i c n
    | None -> false
  in
  let fresh i =
    exact i
    || moving
       &&
       match t.pictures.(i).drawn with
       | Some (c, n) -> near_enough i c wanted.(i) && same i c n
       | None -> false
  and missed i =
    match t.pictures.(i).drawn with
    | None -> true
    | Some (c, _) ->
        let w = wanted.(i) in
        let x, y = Camera.offset w (c.cx, c.cy) in
        let reach =
          if i = 0 then 0.28 else if i = 1 || i = n - 1 then 0.20 else 0.26
        in
        Float.abs (c.zoom -. w.zoom) >. 0.5
        || Float.abs x >. reach *. w.width
        || Float.abs y >. reach *. w.height
        || Float.abs (Camera.difference c.bearing w.bearing)
           >. if i = 0 then 60. else if i = n - 1 then 22. else 35.
  in
  (* Drawn without its relief, the ground would be flat for a moment: rather what was drawn
     before, or what is under it. When a near picture has scrolled off-edge ([missed]),
     allow an interim draw after 250 ms using resident chunks/fallback so the screen does
     not stay stale for 4 seconds waiting on a slow chunk. *)
  let can i =
    if ready i then begin
      t.waiting.(i) <- Float.nan;
      true
    end
    else begin
      if Float.is_nan t.waiting.(i) then t.waiting.(i) <- time;
      (i < 3 && Option.is_none t.pictures.(i).drawn)
      || (i < 3 && missed i && time -. t.waiting.(i) >. 250.)
      || time -. t.waiting.(i) >. 4000.
    end
  in
  let heights_drawn = ref false in
  let ensure_heights i =
    if i <> 1 then begin
      let layer = max 0 (i - 1) in
      let above = heights_from_above t cam layer in
      let kept =
        (* They are of a wider place, fixed to the ground. *)
        t.stamps.(layer) = stamp i
        &&
        match t.height_views.(layer) with
        | Some c ->
            let x, y = Camera.offset c (above.cx, above.cy) in
            c.zoom =. above.zoom && Float.abs x <=. 40. && Float.abs y <=. 40.
        | None -> false
      in
      if not kept then begin
        heights_drawn := true;
        draw_heights t layer ~h0 (fun () -> heights i above);
        t.height_views.(layer) <- Some above;
        t.drawn_h0.(layer) <- h0;
        t.stamps.(layer) <- stamp i
      end
    end
  in
  let sides_of i slopes_opt =
    if i < 3 then
      Option.map
        (fun slopes ->
          let ex = exaggeration i in
          {
            Chunk_renderer.slopes;
            inv_ex = (if ex >. 0. then 1. /. ex else 1.);
          })
        slopes_opt
    else None
  in
  let slope_size i =
    if i = 0 then (t.near_w, t.near_h)
    else if i = 1 then (t.buf_w, t.buf_h)
    else (max 1 (t.buf_w / 2), max 1 (t.buf_h / 2))
  in
  let picture_fbo i =
    if i = 0 then t.near_fbo else if i < 3 then t.full_fbo else t.half_fbo
  in
  let picture_cam i (p : target) (c : Camera.t) =
    if i = 0 then { c with cx = c.cx; dpr = float p.tw /. c.width }
    else if i < 3 then c
    else { c with cx = c.cx; dpr = c.dpr /. 2. }
  in
  (* Synchronous full draw into [p.tex] (used for blank pictures on initial
     load or teleport so no holes appear). *)
  let draw_sync i =
    ensure_heights i;
    let c = wanted.(i) in
    let p = t.pictures.(i) in
    let draw_cam = picture_cam i p c in
    p.slopes <-
      draw_slopes_tex t ~size:(slope_size i) ~reuse:p.slopes (fun () ->
          slopes i
            (if i = 0 then draw_cam
             else if i = 1 then { c with cx = c.cx }
             else { c with cx = c.cx; dpr = c.dpr /. 2. }));
    let sides = sides_of i p.slopes in
    if i = 1 || i = 2 then begin
      p.kinds <-
        draw_kinds_tex t ~reuse:p.kinds (fun ~fbo ~size () ->
            kinds i ~fbo ~size { c with cx = c.cx; dpr = c.dpr /. 2. })
    end;
    let gl = t.gl in
    let fbo = picture_fbo i in
    gl##bindFramebuffer gl##._FRAMEBUFFER fbo;
    gl##framebufferTexture2D gl##._FRAMEBUFFER gl##._COLOR_ATTACHMENT0_
      gl##._TEXTURE_2D_ p.tex 0;
    p.interval <-
      picture i ?sides ?fbo:(Some fbo) ?size:(Some (p.tw, p.th)) draw_cam;
    detach_colour gl fbo;
    gl##activeTexture gl##._TEXTURE0;
    gl##bindTexture gl##._TEXTURE_2D_ p.tex;
    gl##generateMipmap gl##._TEXTURE_2D_;
    p.contents <- contents i c;
    p.src_chunks <- chunk_stamp i;
    p.src_tiles <- stamp i;
    p.src_trees <- tree_stamp i;
    p.drawn <- Some ({ c with cx = c.cx }, version i)
  in
  let commit_stage ~idx ~cam ~version ~src_chunks ~src_tiles ~src_trees
      ~contents ~tex ~interval =
    let gl = t.gl in
    let p = t.pictures.(idx) in
    gl##activeTexture gl##._TEXTURE0;
    gl##bindTexture gl##._TEXTURE_2D_ tex;
    gl##generateMipmap gl##._TEXTURE_2D_;
    let old_tex = p.tex in
    p.tex <- tex;
    if idx = 0 then t.stage_near <- Some old_tex
    else if idx < 3 then t.stage_full <- Some old_tex
    else t.stage_half <- Some old_tex;
    let old_slopes = p.slopes in
    if idx = 0 then begin
      p.slopes <- t.stage_slopes_near;
      t.stage_slopes_near <- old_slopes
    end
    else if idx = 1 then begin
      p.slopes <- t.stage_slopes_full;
      t.stage_slopes_full <- old_slopes
    end
    else begin
      p.slopes <- t.stage_slopes_half;
      t.stage_slopes_half <- old_slopes
    end;
    if idx = 1 || idx = 2 then begin
      let old_kinds = p.kinds in
      p.kinds <- t.stage_kinds;
      t.stage_kinds <- old_kinds
    end;
    p.interval <- interval;
    p.contents <- contents;
    p.src_chunks <- src_chunks;
    p.src_tiles <- src_tiles;
    p.src_trees <- src_trees;
    p.drawn <- Some (cam, version)
  in
  (* Incremental split draw into staging textures/FBO while [p.tex] stays
     untouched on screen, then atomically swapped on completion. *)
  let start_split i =
    ensure_heights i;
    let c = lead_cam i wanted.(i) in
    let p = t.pictures.(i) in
    let draw_cam = picture_cam i p c in
    let reuse_slopes =
      if i = 0 then t.stage_slopes_near
      else if i = 1 then t.stage_slopes_full
      else t.stage_slopes_half
    in
    let staged_slopes =
      draw_slopes_tex t ~size:(slope_size i) ~reuse:reuse_slopes (fun () ->
          slopes i
            (if i = 0 then draw_cam
             else if i = 1 then { c with cx = c.cx }
             else { c with cx = c.cx; dpr = c.dpr /. 2. }))
    in
    if i = 0 then t.stage_slopes_near <- staged_slopes
    else if i = 1 then t.stage_slopes_full <- staged_slopes
    else t.stage_slopes_half <- staged_slopes;
    let sides = sides_of i staged_slopes in
    if i = 1 || i = 2 then begin
      t.stage_kinds <-
        draw_kinds_tex t ~reuse:t.stage_kinds (fun ~fbo ~size () ->
            kinds i ~fbo ~size { c with cx = c.cx; dpr = c.dpr /. 2. })
    end;
    let fbo = picture_fbo i in
    let stex =
      if i = 0 then (
        match t.stage_near with
        | Some s -> s
        | None ->
            let s = make_picture_tex t ~pw:p.tw ~ph:p.th ~aniso:8. in
            t.stage_near <- Some s;
            s)
      else if i < 3 then (
        match t.stage_full with
        | Some s -> s
        | None ->
            let s = make_picture_tex t ~pw:p.tw ~ph:p.th ~aniso:8. in
            t.stage_full <- Some s;
            s)
      else
        match t.stage_half with
        | Some s -> s
        | None ->
            let s = make_picture_tex t ~pw:p.tw ~ph:p.th ~aniso:4. in
            t.stage_half <- Some s;
            s
    in
    let snap_cam = { c with cx = c.cx } in
    let snap_contents = contents i c in
    let sc = chunk_stamp i
    and st = stamp i
    and ver = version i
    and ts = tree_stamp i in
    if moving then begin
      (* While moving, Frame 0 already rendered slopes (and for i=1,2, kinds);
         defer starting Chunk_renderer until the next frame so multiple FBO
         passes do not stack on one mobile GPU frame. *)
      let inner : (unit -> bool option) option ref = ref None in
      let rec job =
        {
          idx = i;
          cam = snap_cam;
          version = ver;
          src_chunks = sc;
          src_tiles = st;
          src_trees = ts;
          contents = snap_contents;
          fbo;
          tex = stex;
          interval = 0.;
          step =
            (fun () ->
              match !inner with
              | Some s -> s ()
              | None -> (
                  let iv, step_opt =
                    start_picture i ?sides ~fbo ~size:(p.tw, p.th) draw_cam
                  in
                  job.interval <- iv;
                  match step_opt with
                  | None -> Some true
                  | Some s ->
                      inner := Some s;
                      Some false));
          ready_to_commit = false;
        }
      in
      t.job <- Some job
    end
    else begin
      (* When idle, start immediately so pictures settle without multi-frame lag. *)
      let gl = t.gl in
      gl##bindFramebuffer gl##._FRAMEBUFFER fbo;
      gl##framebufferTexture2D gl##._FRAMEBUFFER gl##._COLOR_ATTACHMENT0_
        gl##._TEXTURE_2D_ stex 0;
      let interval, step_opt =
        start_picture i ?sides ~fbo ~size:(p.tw, p.th) draw_cam
      in
      detach_colour gl fbo;
      match step_opt with
      | None ->
          commit_stage ~idx:i ~cam:snap_cam ~version:ver ~src_chunks:sc
            ~src_tiles:st ~src_trees:ts ~contents:snap_contents ~tex:stex
            ~interval
      | Some step ->
          t.job <-
            Some
              {
                idx = i;
                cam = snap_cam;
                version = ver;
                src_chunks = sc;
                src_tiles = st;
                src_trees = ts;
                contents = snap_contents;
                fbo;
                tex = stex;
                interval;
                step;
                ready_to_commit = false;
              }
    end
  in
  let all = List.filter can (List.init n (fun i -> n - 1 - i)) in
  (* Keep height layers synced with the camera independently of picture redraw
     slack/splitting, so [u_middle_at] never hits its ±0.05 clamp and snaps. *)
  List.iter ensure_heights all;
  let missed_all = List.filter missed all in
  let missing, stale =
    List.partition (fun i -> Option.is_none t.pictures.(i).drawn) missed_all
  in
  (* Refresh stale pictures nearest-first so the foreground sharpens immediately. *)
  let stale = List.rev stale in
  let stepped = ref false in
  (match (missing, t.job) with
  | _ :: _, _ ->
      (* Fill blank pictures at once (initial load or large jump). *)
      t.job <- None;
      List.iter draw_sync missing;
      stepped := true
  | [], _ when moving && !heights_drawn ->
      (* During motion, DEM height layers already consumed this frame's offscreen
         GPU budget; avoid stacking slopes or ground-picture draws on the same frame. *)
      stepped := true
  | [], Some job ->
      if
        job.idx >= n
        || job.version <> version job.idx
        || (not (overlaps job.cam wanted.(job.idx)))
        || (not (List.memq job.idx all))
        || (moving && job.idx >= 2 && List.exists (fun j -> j < 2) stale)
      then t.job <- None
      else if job.ready_to_commit then begin
        commit_stage ~idx:job.idx ~cam:job.cam ~version:job.version
          ~src_chunks:job.src_chunks ~src_tiles:job.src_tiles
          ~src_trees:job.src_trees ~contents:job.contents ~tex:job.tex
          ~interval:job.interval;
        t.job <- None;
        stepped := true
      end
      else begin
        let gl = t.gl in
        gl##bindFramebuffer gl##._FRAMEBUFFER job.fbo;
        gl##framebufferTexture2D gl##._FRAMEBUFFER gl##._COLOR_ATTACHMENT0_
          gl##._TEXTURE_2D_ job.tex 0;
        let res = job.step () in
        detach_colour gl job.fbo;
        stepped := true;
        match res with
        | None -> t.job <- None
        | Some false -> ()
        | Some true ->
            if not moving then begin
              commit_stage ~idx:job.idx ~cam:job.cam ~version:job.version
                ~src_chunks:job.src_chunks ~src_tiles:job.src_tiles
                ~src_trees:job.src_trees ~contents:job.contents ~tex:job.tex
                ~interval:job.interval;
              t.job <- None
            end
            else job.ready_to_commit <- true
      end
  | [], None -> ());
  let idle_pack ~limit () =
    (* When idle, pack up to [limit] consecutive quick pictures into one frame
       within 8 ms so foreground pictures settle immediately without dumping
       thousands of distant draws into a single GPU frame. *)
    let rec go i left =
      if
        i < n && left > 0 && Option.is_none t.job
        && Js.to_float Performance.performance##now -. time <. 8.
      then
        if fresh i || not (List.memq i all) then go (i + 1) left
        else begin
          start_split i;
          go (i + 1) (left - 1)
        end
    in
    go 0 limit
  in
  if not !stepped then
    begin match stale with
    | i :: _ ->
        (* Start an incremental split redraw for one stale picture. *)
        start_split i;
        if not moving then idle_pack ~limit:1 ()
    | [] ->
        if not moving then idle_pack ~limit:2 ()
        else if (not (fresh 0)) && List.memq 0 all then start_split 0
        else if n > 1 && (not (fresh 1)) && List.memq 1 all then start_split 1
        else begin
          let order = [| 2; 3; 2; 4 |] in
          let len = Array.length order in
          let rec next k =
            if k < len then
              let i = order.((t.turn + k) mod len) in
              if i >= n || fresh i || not (List.memq i all) then next (k + 1)
              else begin
                t.turn <- (t.turn + k + 1) mod len;
                start_split i
              end
          in
          next 0
        end
    end
  else if (not moving) && Option.is_none t.job then idle_pack ~limit:1 ();
  Option.is_some t.job || not (List.for_all exact all)

(* The textures a picture is drawn with are shared with the flat view. *)
let abandon (t : t) = t.job <- None

let draw ?(fine = true) ?(steep = true) ?elev_range (t : t) (cam : Camera.t)
    (v : views) tilt ~h0 ~px_per_metre ~contrast ~dark
    ~(background : Map_format.Map_pack.colour) ~haze:(r, g, b) =
  let gl = t.gl in
  let rise = Camera.rise cam in
  let cast_shadow =
    if fine && steep && contrast >. 0. then rise *. contrast else 0.
  in
  let n = shown t v in
  let flat = cam.flat_ground || contrast <=. 0. || not steep in
  let pr =
    Lazy.force
      (if n <= 4 then
         if flat then t.prog_flat
         else if cast_shadow >. 0.01 then t.prog_4_cast
         else t.prog_4_plain
       else if flat then t.prog_5_flat
       else if cast_shadow >. 0.01 then t.prog_5_cast
       else t.prog_5_plain)
  in
  let locs = pr.locs in
  gl##viewport 0 0 gl##.drawingBufferWidth gl##.drawingBufferHeight;
  gl##disable gl##._BLEND;
  gl##enable gl##._DEPTH_TEST_;
  gl##enable gl##._CULL_FACE_;
  gl##cullFace gl##._BACK;
  gl##depthMask Js._true;
  gl##depthFunc gl##._LESS;
  gl##clearColor (Js.float background.r) (Js.float background.g)
    (Js.float background.b) (Js.float 1.);
  gl##clearDepth (Js.float 1.);
  gl##clear (gl##._COLOR_BUFFER_BIT_ lor gl##._DEPTH_BUFFER_BIT_);
  gl##useProgram pr.program;
  Perspective.set gl locs.persp (Some tilt);
  let four loc x y z w =
    gl##uniform4f loc (Js.float x) (Js.float y) (Js.float z) (Js.float w)
  in
  let three loc (x, y, z) =
    gl##uniform3f loc (Js.float x) (Js.float y) (Js.float z)
  in
  let d = Camera.eye_distance cam in
  let hw, hh, y = v.afar_box in
  four locs.u_far hw hh y 0.;
  gl##uniform1i locs.u_count n;
  for i = 0 to 4 do
    gl##activeTexture (gl##._TEXTURE0 + first_unit + i);
    let p = t.pictures.(min i (n - 1)) in
    gl##bindTexture gl##._TEXTURE_2D_ p.tex;
    let c =
      match p.drawn with Some (c, _) -> c | None -> v.pictures.(min i (n - 1))
    in
    let mx, my = affine cam c in
    three locs.u_views.(2 * i) mx;
    three locs.u_views.((2 * i) + 1) my;
    if i < 3 then
      let interval = p.interval in
      let phase every =
        if interval <=. 0. then 0.
        else
          let x = h0 /. (every *. interval) in
          x -. Float.floor x
      in
      four locs.u_lines.(i) interval (phase 1.) (phase 5.)
        (Camera.pixels_per_unit cam /. Camera.pixels_per_unit c)
  done;
  for i = 0 to 4 do
    gl##activeTexture (gl##._TEXTURE0 + slopes_unit + i);
    match t.pictures.(min i (n - 1)).slopes with
    | Some s -> gl##bindTexture gl##._TEXTURE_2D_ s
    | None -> gl##bindTexture gl##._TEXTURE_2D_ t.no_slopes
  done;
  gl##uniform2f locs.u_shade (Js.float h0) (Js.float contrast);
  gl##uniform2f locs.u_turn (Js.float cam.cos) (Js.float cam.sin);
  (* In the mountains, one sees tens of kilometres away. *)
  let haze_dist = Float.max (14_000. *. px_per_metre) (2.4 *. d) in
  three locs.u_ground (background.r, background.g, background.b);
  four locs.u_haze r g b haze_dist;
  four locs.u_v_haze h0 haze_dist d px_per_metre;
  three locs.u_v_eye (-.d *. cam.tsin, d *. cam.tcos, px_per_metre *. rise);
  let tilt_t = Float.max 0. (Float.min 1. ((cam.tsin -. 0.15) /. 0.55)) in
  gl##uniform1f locs.u_tilt_w
    (Js.float (tilt_t *. tilt_t *. (3. -. (2. *. tilt_t))));
  (let from = Float.floor cam.zoom -. 4. in
   let units = 0.32 *. Map_format.Mercator.pixels_per_unit ~zoom:from in
   let up = units *. px_per_metre /. Camera.pixels_per_unit cam in
   let place x =
     let r = Float.rem x 256. in
     if r <. 0. then r +. 256. else r
   in
   let kinds i =
     let unit_ = first_unit + 4 + i in
     gl##activeTexture (gl##._TEXTURE0 + unit_);
     match t.pictures.(i).kinds with
     | Some k ->
         gl##bindTexture gl##._TEXTURE_2D_ k;
         1.
     | None ->
         gl##bindTexture gl##._TEXTURE_2D_ t.no_kinds;
         0.
   in
   let one = kinds 1 in
   let two = kinds 2 in
   let cover, stones = Chunk_renderer.texture_strength ~zoom:cam.zoom in
   four locs.u_textures cover stones one two;
   four locs.u_paper
     (place (cam.cx *. units))
     (place (cam.cy *. units))
     (place (h0 *. up))
     (units /. Camera.pixels_per_unit cam);
   four locs.u_paper_at up (cam.zoom -. from) cam.cos cam.sin);
  four locs.u_line px_per_metre cam.dpr d (if dark then 1. else 0.);
  if cast_shadow >. 0.01 then
    gl##uniform1f locs.u_cast_shadow (Js.float cast_shadow);
  gl##bindVertexArray t.vao;
  gl##uniform2f locs.u_rot (Js.float cam.cos) (Js.float cam.sin);
  let scale = Camera.pixels_per_unit cam in
  let mx, my = ahead cam (0.3 *. cam.height) in
  let first = cell t cam /. 2. in
  let centre k =
    let step = 2. *. first *. Float.pow 2. (float k) in
    (step *. Float.floor (mx /. step), step *. Float.floor (my /. step))
  in
  let min_elev, max_elev =
    match elev_range with Some r -> r | None -> (-500., 9000.)
  in
  let truly_flat = min_elev =. 0. && max_elev =. 0. && h0 =. 0. in
  let max_up = Float.max 0. ((max_elev -. h0) *. px_per_metre *. rise) in
  let max_down = Float.max 0. ((h0 -. min_elev) *. px_per_metre *. rise) in
  let sx = d /. (cam.width /. 2.) and sy = d /. (cam.height /. 2.) in
  let near = 0.05 *. d in
  let ccos = cam.cos
  and csin = cam.sin
  and tcos = cam.tcos
  and tsin = cam.tsin in
  let block_visible x0 y0 x1 y1 =
    let mask = ref 31 in
    let test gx gy z =
      let vx = (gx *. ccos) -. (gy *. csin)
      and vy = (gx *. csin) +. (gy *. ccos) in
      let w = d +. (vy *. tsin) -. (z *. tcos) in
      let xc = vx *. sx and yc = ((vy *. tcos) +. (z *. tsin)) *. sy in
      let m =
        (if w <=. near then 1 else 0)
        lor (if xc <. -.w then 2 else 0)
        lor (if xc >. w then 4 else 0)
        lor (if yc <. -.w then 8 else 0)
        lor if yc >. w then 16 else 0
      in
      mask := !mask land m
    in
    test x0 y0 (-.max_down);
    test x1 y0 (-.max_down);
    test x0 y1 (-.max_down);
    test x1 y1 (-.max_down);
    if !mask <> 0 && (max_up >. 0. || max_down >. 0.) then begin
      test x0 y0 max_up;
      test x1 y0 max_up;
      test x0 y1 max_up;
      test x1 y1 max_up
    end;
    !mask = 0
  in
  let cells, meshes =
    if truly_flat then (cells_flat, t.meshes_flat)
    else if fine then (cells_fine, t.meshes_fine)
    else (cells_coarse, t.meshes_coarse)
  in
  gl##uniform1i locs.u_cells cells;
  let q_f = float (cells / 4) and half_f = float (cells / 2) in
  for k = 0 to squares + (2 * (n - 3)) - 1 do
    let size = first *. Float.pow 2. (float k) in
    let x, y = centre k in
    let mesh =
      if k = 0 then 0
      else
        (* The square inside may be a cell further on. *)
        let x', y' = centre (k - 1) in
        let off a a' = int_of_float (Float.round ((a' -. a) /. size)) in
        let ox = off x x' and oy = off y y' in
        1 + ox + (2 * oy)
    in
    let sqx = (x -. cam.cx) *. scale and sqy = (y -. cam.cy) *. scale in
    let cell_px = size *. scale in
    four locs.u_square sqx sqy
      ((mx -. cam.cx) *. scale)
      ((my -. cam.cy) *. scale);
    gl##uniform1f locs.u_cell (Js.float cell_px);
    let buf, blocks = meshes.(mesh) in
    gl##bindBuffer gl##._ELEMENT_ARRAY_BUFFER_ buf;
    let span = q_f *. cell_px in
    for b = 0 to Array.length blocks - 1 do
      let blk = Array.unsafe_get blocks b in
      let x0 = sqx +. (((float blk.bx *. q_f) -. half_f -. 1.) *. cell_px)
      and y0 = sqy +. (((float blk.by *. q_f) -. half_f -. 1.) *. cell_px) in
      if block_visible x0 y0 (x0 +. span +. cell_px) (y0 +. span +. cell_px)
      then
        gl##drawElements gl##._TRIANGLES blk.count gl##._UNSIGNED_SHORT_
          blk.byte_offset
    done
  done;
  gl##bindVertexArray_ Js.null;
  List.iter
    (fun i ->
      gl##activeTexture (gl##._TEXTURE0 + first_unit + i);
      gl##bindTexture_ gl##._TEXTURE_2D_ Js.null)
    [ 11; 10; 9; 8; 7; 6; 5; 4; 3; 2; 1; 0 ];
  gl##activeTexture gl##._TEXTURE0;
  gl##disable gl##._CULL_FACE_;
  gl##disable gl##._DEPTH_TEST_;
  gl##enable gl##._BLEND
