open Js_of_ocaml
open Map_format

let width_shift = 10
let width = 1 lsl width_shift

let fill_vertex =
  Printf.sprintf
    {|#version 300 es
uniform highp sampler2D u_points;
uniform vec2 u_centre;  // view centre, Mercator metres from the chunk's origin
uniform mat2 u_scale;   // clip units per Mercator metre, turned by the bearing
uniform float u_depth;  // NDC z (0.0 when depth buffer is off)
void main() {
  vec2 p = texelFetch(u_points, ivec2(gl_VertexID & %d, gl_VertexID >> %d), 0).xy;
  gl_Position = vec4(u_scale * (p - u_centre), u_depth, 1.0);
}
|}
    (width - 1) width_shift

let fill_fragment =
  {|#version 300 es
precision mediump float;
uniform vec4 u_colour;  // premultiplied
out vec4 o_colour;
void main() { o_colour = u_colour; }
|}

(* The noise of the paper and of the land cover, a hash of the points of a lattice that
   repeats every 256 units, computed once: hashing in the fragment shader took 3 ms a
   frame on a Pixel 8a. In a texel (x, y) of level l, the hashes at 2^l (x, y) and at the
   points 2^l further along x, along y and along both: a cell of the lattice in one
   fetch. *)
let noise_size = 256
let noise_levels = 3

let noise_texture (gl : Gl.ctx) =
  let f32 x = Int32.float_of_bits (Int32.bits_of_float x) in
  let fract x = x -. Float.floor x in
  let hash =
    Array.init (noise_size * noise_size) (fun i ->
        let x = float (i mod noise_size) and y = float (i / noise_size) in
        let a = fract (f32 (x *. f32 0.1031))
        and b = fract (f32 (y *. f32 0.1031)) in
        (* (a, b, a) + dot((a, b, a), (b, a, a) + 33.33) *)
        let d =
          f32
            ((a *. f32 (b +. 33.33))
            +. (b *. f32 (a +. 33.33))
            +. (a *. f32 (a +. 33.33)))
        in
        let a = f32 (a +. d) and b = f32 (b +. d) in
        let h = fract (f32 (f32 (a +. b) *. a)) in
        int_of_float ((h *. 255.) +. 0.5))
  in
  let tex = gl##createTexture in
  gl##activeTexture gl##._TEXTURE2;
  gl##bindTexture gl##._TEXTURE_2D_ tex;
  gl##texParameteri gl##._TEXTURE_2D_ gl##._TEXTURE_MIN_FILTER_
    gl##._NEAREST_MIPMAP_NEAREST_;
  gl##texParameteri gl##._TEXTURE_2D_ gl##._TEXTURE_MAG_FILTER_ gl##._NEAREST;
  gl##texStorage2D gl##._TEXTURE_2D_ noise_levels gl##._RGBA8_ noise_size
    noise_size;
  for level = 0 to noise_levels - 1 do
    let n = noise_size lsr level in
    let data = new%js Typed_array.uint8Array (4 * n * n) in
    let at x y =
      hash.(((y land (n - 1) * noise_size) + (x land (n - 1))) lsl level)
    in
    for y = 0 to n - 1 do
      for x = 0 to n - 1 do
        let o = 4 * ((y * n) + x) in
        Typed_array.set data o (at x y);
        Typed_array.set data (o + 1) (at (x + 1) y);
        Typed_array.set data (o + 2) (at x (y + 1));
        Typed_array.set data (o + 3) (at (x + 1) (y + 1))
      done
    done;
    let inj = Js.Unsafe.inject in
    ignore
      (Js.Unsafe.meth_call gl "texSubImage2D"
         [|
           inj gl##._TEXTURE_2D_;
           inj level;
           inj 0;
           inj 0;
           inj n;
           inj n;
           inj gl##._RGBA;
           inj gl##._UNSIGNED_BYTE_;
           inj data;
         |]
        : Js.Unsafe.any)
  done;
  (* It stays bound to its unit, that nothing else uses. *)
  gl##activeTexture gl##._TEXTURE0

let noise_glsl =
  {|uniform mediump sampler2D u_noise;
// At a point of the lattice (whole coordinates).
float hash21(highp vec2 p) {
  return texelFetch(u_noise, ivec2(p) & 255, 0).r;
}
// Lattice steps of 2 and 4 (levels 1 and 2) keep the coarser landcover noise periodic in the
// same 256 units as the paper, even when the camera phase wraps.
float noiseGrid(highp vec2 p, int level, bool facets) {
  highp vec2 i = floor(p);
  vec2 f = vec2(p - i);
  vec4 h = texelFetch(u_noise, ivec2(i) & (255 >> level), level);
  float a = h.r, b = h.g, c = h.b, d = h.a;
  if (facets) {
    // Linear interpolation on the two triangles gives straight fracture edges.
    return a + (b-a)*f.x + (c-a)*f.y + (a-b-c+d)*max(f.x+f.y-1.0, 0.0);
  }
  f = f * f * (3.0 - 2.0 * f);
  return mix(mix(a, b, f.x), mix(c, d, f.x), f.y);
}
float stones(highp vec2 q, bool shingle) {
  // One jittered stone per cell. Hash in paper coordinates so the lattice
  // repeats at the camera's phase wrap even for double-sized scree cells.
  highp float size = shingle ? 1.0 : 2.0;
  highp vec2 cell = floor(q / size) * size;
  float seed = hash21(cell + vec2(17., 59.));
  vec2 jitter = vec2(hash21(cell + vec2(73., 9.)), hash21(cell + vec2(7., 35.)));
  // Small stones have more room to move. Keep the edges inside their cells.
  float radius = shingle ? 0.09 + 0.15 * seed : 0.055 + 0.20 * seed;
  vec2 p = vec2((q - cell) / size) - 0.5 - (jitter - 0.5) * (0.90 - 2.0 * radius);
  if (shingle) {
    float pebble = 1.0 - smoothstep(radius - 0.10, radius + 0.10, length(p));
    return -0.12 * (pebble - 0.10);
  }
  // Rotate each shard independently, keeping the light on the upper left.
  vec2 axis = normalize(jitter - 0.5 + vec2(0.001, 0.0));
  vec2 v = vec2(dot(p, axis), dot(p, vec2(-axis.y, axis.x)));
  float edge = max(1.45 * abs(v.y) + 0.55 * v.x, max(v.x, -1.35 * v.x));
  float chip = 1.0 - smoothstep(radius - 0.075, radius + 0.075, edge);
  return chip * mix(0.045, -0.17, smoothstep(-0.15, 0.02, p.x - p.y)) + 0.006;
}
float ripples(highp vec2 q, float grain) {
  // Stagger the rows and keep each tapered stroke inside its cell. Both
  // cell dimensions divide the paper's 256-unit period.
  highp vec2 size = vec2(8., 2.);
  q.x += 4. * mod(floor(q.y / size.y), 2.);
  highp vec2 cell = floor(q / size) * size;
  float seed = hash21(cell + vec2(13., 41.));
  float jitter = hash21(cell + vec2(71., 23.));
  float halfWidth = 1. + 2.25 * fract(17. * jitter);
  vec2 p = vec2(q - cell - 0.5 * size);
  p.x -= (7.5 - 2. * halfWidth) * (fract(11. * seed) - 0.5);
  p.y -= 1.1 * (jitter - 0.5) + 0.18 * grain;
  float x = p.x / halfWidth;
  float stroke = 1. - smoothstep(0., 0.34, abs(p.y) + 0.34 * x*x);
  // Alternate glints and darker ink without shifting the water's mean tint.
  return 0.075 * (2. * seed - 1.) * stroke;
}
float landcover(highp vec2 q, float grain, float surface) {
  if (surface == 6.0) return ripples(q, grain);
  if (surface >= 4.0) return stones(q, surface == 5.0);
  bool rock = surface == 3.0;
  // Integer transforms preserve the wrapping period. Tilt the canopies
  // away from the paper grid and stretch the fractures along the strata.
  highp vec2 p = vec2(q.x + q.y, (rock ? 2.0 : 1.0) * q.y - q.x);
  // Keep the crowns smaller than the hills, or they hide the relief shading.
  float n = noiseGrid(p * (rock ? 0.25 : 0.5), rock ? 2 : 1, rock) - 0.5;
  if (rock) {
    // Break the seams into short marks so they don't read as contours.
    float crack = (1.0 - smoothstep(0.01, 0.14, abs(n)))
                * (1.0 - smoothstep(-0.15, 0.20, grain));
    return 0.085 * n - 0.095 * (crack - 0.13);
  }
  // Small variations in the paper break up the edges of the crowns.
  return 0.05 * (smoothstep(-0.15, 0.15, n + 0.32 * grain) - 0.5);
}
// On a steep side, the paper seen from above would be drawn out: it is laid on the side
// itself ({!Terrain_view}), and left out of the pictures from above.
float sides(float slope) { return smoothstep(0.8, 1.4, slope); }
|}

let paper_grain_glsl =
  {|uniform highp vec2 u_grain_vp;
uniform highp vec2 u_grain_rot;  // cosine and sine of the bearing
uniform highp vec4 u_grain0;
uniform highp vec4 u_grain1;
uniform mediump vec2 u_terrain; // woodland, rock and water; scree and shingle
uniform highp sampler2D u_sides; // slopes from Relief.draw ~slopes:true
uniform highp vec4 u_sides_at;   // >= 0: slopes, -1: none; inv_ex; 1/w, 1/h
|}
  ^ noise_glsl
  ^ {|vec4 paper_fill(vec4 colour) {
  float out_a = 1.0;
  if (colour.a >= 10.0) {
    colour.a -= 10.0;
    out_a = 0.0;
  }
  if (u_grain0.w <= 0.0 && u_grain1.w <= 0.0) return vec4(colour.rgb, out_a);
  float lying = 1.0;
  if (u_sides_at.x >= 0.0) {
    highp vec2 slope = textureLod(u_sides, gl_FragCoord.xy * u_sides_at.zw, 0.0).rg * u_sides_at.y;
    lying = 1.0 - sides(length(slope));
    if (lying == 0.0) return vec4(colour.rgb, out_a);
  }
  // The paper turns with the map.
  highp vec2 d = gl_FragCoord.xy - u_grain_vp;
  d = vec2(d.x * u_grain_rot.x + d.y * u_grain_rot.y, d.y * u_grain_rot.x - d.x * u_grain_rot.y);
  highp vec2 q0 = d * u_grain0.z + u_grain0.xy;
  highp vec2 q1 = d * u_grain1.z + u_grain1.xy;
  // q1 is twice q0 modulo 256. Both steps share the middle octave.
  float mid = noiseGrid(q1, 0, false) - 0.5;
  float g0 = 0.70 * (noiseGrid(q0, 0, false) - 0.5) + 0.30 * mid;
  float g1 = 0.0;
  if (u_grain1.w > 0.0) {
    g1 = 0.70 * mid + 0.30 * (noiseGrid(q1 * 2.0, 0, false) - 0.5);
  }
  float g = 0.068 * (u_grain0.w * g0 + u_grain1.w * g1);
  if (colour.a > 1.0) {
    float fade = (colour.a == 4.0 || colour.a == 5.0) ? u_terrain.y : u_terrain.x;
    float textureStrength = mix(0.6, 1.0, smoothstep(0.20, 0.65, colour.g));
    vec2 w = vec2(u_grain0.w, u_grain1.w);
    if (colour.a == 6.0) {
      // The ripples are sparse: half of each scale would look like none between
      // two zooms. Cross over faster, at a constant overall contrast.
      float t = smoothstep(0.25, 0.75, w.y);
      w = normalize(vec2(1.0 - t, t));
    }
    float lc = w.x > 0.0 ? w.x * landcover(q0, g0, colour.a) : 0.0;
    if (w.y > 0.0) lc += w.y * landcover(q1, g1, colour.a);
    g += fade * textureStrength * lc;
  }
  return vec4(clamp(colour.rgb + lying * g, 0.0, 1.0), out_a);
}
|}

(* Paper-only grain without landcover or kinds classification: used by 2D building
   extrusions (no [u_sides]), plain opaque fills, and the background grain pass. *)
let paper_only_glsl ~sides =
  {|uniform highp vec2 u_grain_vp;
uniform highp vec2 u_grain_rot;  // cosine and sine of the bearing
uniform highp vec4 u_grain0;
uniform highp vec4 u_grain1;
uniform mediump sampler2D u_noise;
|}
  ^ (if sides then
       {|uniform highp sampler2D u_sides; // slopes from Relief.draw ~slopes:true
uniform highp vec4 u_sides_at;   // >= 0: slopes, -1: none; inv_ex; 1/w, 1/h
float sides(float slope) { return smoothstep(0.8, 1.4, slope); }
|}
     else "")
  ^ {|float noiseGrid0(highp vec2 p) {
  highp vec2 i = floor(p);
  vec2 f = vec2(p - i);
  vec4 h = texelFetch(u_noise, ivec2(i) & 255, 0);
  f = f * f * (3.0 - 2.0 * f);
  return mix(mix(h.r, h.g, f.x), mix(h.b, h.a, f.x), f.y);
}
vec4 paper_fill(vec4 colour) {
|}
  ^ (if sides then
       {|  float out_a = colour.a >= 10.0 ? 0.0 : colour.a;
  if (u_grain0.w <= 0.0 && u_grain1.w <= 0.0) return vec4(colour.rgb, out_a);
  float lying = 1.0;
  if (u_sides_at.x >= 0.0) {
    highp vec2 slope = textureLod(u_sides, gl_FragCoord.xy * u_sides_at.zw, 0.0).rg * u_sides_at.y;
    lying = 1.0 - sides(length(slope));
    if (lying == 0.0) return vec4(colour.rgb, out_a);
  }
|}
     else {|  if (u_grain0.w <= 0.0 && u_grain1.w <= 0.0) return colour;
|})
  ^ {|  highp vec2 d = gl_FragCoord.xy - u_grain_vp;
  d = vec2(d.x * u_grain_rot.x + d.y * u_grain_rot.y, d.y * u_grain_rot.x - d.x * u_grain_rot.y);
  highp vec2 q0 = d * u_grain0.z + u_grain0.xy;
  highp vec2 q1 = d * u_grain1.z + u_grain1.xy;
  float mid = noiseGrid0(q1) - 0.5;
  float g0 = 0.70 * (noiseGrid0(q0) - 0.5) + 0.30 * mid;
  float g1 = 0.0;
  if (u_grain1.w > 0.0) {
    g1 = 0.70 * mid + 0.30 * (noiseGrid0(q1 * 2.0) - 0.5);
  }
  float g = 0.068 * (u_grain0.w * g0 + u_grain1.w * g1);
  return vec4(clamp(colour.rgb + |}
  ^ (if sides then "lying * g, 0.0, 1.0), out_a);"
     else "g, 0.0, 1.0), colour.a);")
  ^ "\n}\n"

let fill_fragment_grain =
  {|#version 300 es
precision mediump float;
uniform mediump vec4 u_colour;  // premultiplied
out vec4 o_colour;
|}
  ^ paper_grain_glsl ^ {|void main() { o_colour = paper_fill(u_colour); }
|}

let fill_fragment_bg_grain =
  {|#version 300 es
precision mediump float;
uniform mediump vec4 u_colour;  // premultiplied
out vec4 o_colour;
|}
  ^ paper_only_glsl ~sides:true
  ^ {|void main() { o_colour = paper_fill(u_colour); }
|}

let max_multi_batch = 64

let multi_fill_vertex =
  Printf.sprintf
    {|#version 300 es
#extension GL_ANGLE_multi_draw : require
uniform highp sampler2D u_points;
uniform vec2 u_centre;
uniform mat2 u_scale;
uniform vec4 u_colours[%d];
uniform float u_depths[%d];
flat out mediump vec4 v_colour;
void main() {
  vec2 p = texelFetch(u_points, ivec2(gl_VertexID & %d, gl_VertexID >> %d), 0).xy;
  gl_Position = vec4(u_scale * (p - u_centre), u_depths[gl_DrawID], 1.0);
  v_colour = u_colours[gl_DrawID];
}
|}
    max_multi_batch max_multi_batch (width - 1) width_shift

let multi_fill_fragment =
  {|#version 300 es
precision mediump float;
flat in mediump vec4 v_colour;
out vec4 o_colour;
void main() { o_colour = v_colour; }
|}

let multi_fill_fragment_plain_grain =
  {|#version 300 es
precision mediump float;
flat in mediump vec4 v_colour;
out vec4 o_colour;
|}
  ^ paper_only_glsl ~sides:true
  ^ {|void main() { o_colour = paper_fill(v_colour); }
|}

let multi_fill_fragment_grain =
  {|#version 300 es
precision mediump float;
flat in mediump vec4 v_colour;
out vec4 o_colour;
|}
  ^ paper_grain_glsl ^ {|void main() { o_colour = paper_fill(v_colour); }
|}

(* Area patterns (Map_format.Pattern, its reference): the fill's triangles again, each
   pixel covered by the marks of the pattern at its position on the Mercator plane: the
   device pixel's offset from the viewport's centre over k (device pixels per pattern
   pixel, CSS pixels at the zoom step), plus the view centre's position in the pattern
   (computed in float64, reduced by a period). Within the crossfade band of a half
   level, a second step mixed in (weight u_step1.w > 0). A program of its own: plain
   fills keep their one-line shader. *)
let pattern_fragment =
  {|#version 300 es
precision mediump float;
uniform vec4 u_colour;               // premultiplied
uniform highp vec2 u_half_viewport;  // device pixels
uniform highp vec2 u_rot;            // cosine and sine of the bearing
uniform highp int u_kind;            // 1 hatch, 2 dots, 3 bars, 4 crosses
uniform highp vec4 u_pat;            // spacing, row, size, thickness (CSS pixels at the step)
uniform highp vec4 u_inv;            // 1/spacing, 1/row, 1/k0, 1/k1
uniform vec3 u_dir;                  // cos angle, sin angle, stagger
uniform highp vec4 u_step0;          // phase x, y (pattern pixels); k; weight
uniform highp vec4 u_step1;          // the other step of a crossfade (weight 0: none)
out vec4 o_colour;
float band(float h, float d) {
  return clamp(h + 0.5 - d, 0.0, 1.0) - clamp(0.5 - h - d, 0.0, 1.0);
}
float box(float hu, float hv, float u, float v, float k) {
  return band(hu * k, abs(u) * k) * band(hv * k, abs(v) * k);
}
float cover(highp vec2 f, highp vec4 st, highp float inv_k) {
  float k = float(st.z);
  highp vec2 q = f * inv_k + st.xy;
  highp float s = u_pat.x;
  if (u_kind == 1) {
    highp float v = dot(vec2(-u_dir.y, u_dir.x), q);
    float lv = float(v - s * floor(v * u_inv.x + 0.5));
    return band(0.5 * float(u_pat.z) * k, abs(lv) * k);
  }
  highp float r = u_pat.y;
  highp float j = floor(q.y * u_inv.y + 0.5);
  highp float x = q.x - ((u_dir.z > 0.5 && fract(j * 0.5) > 0.25) ? 0.5 * s : 0.0);
  float lx = float(x - s * floor(x * u_inv.x + 0.5));
  float ly = float(q.y - j * r);
  if (u_kind == 2) return band(0.5 * float(u_pat.z) * k, length(vec2(lx, ly)) * k);
  if (u_kind == 3)
    return box(0.5 * float(u_pat.z), 0.5 * float(u_pat.w), u_dir.x * lx + u_dir.y * ly,
               u_dir.x * ly - u_dir.y * lx, k);
  float l = float(u_pat.z), t = 0.5 * float(u_pat.w);
  return max(box(t, 0.5 * l, lx, ly, k), box(l * 0.33333334, t, lx, ly - l * 0.16666667, k));
}
void main() {
  highp vec2 f = gl_FragCoord.xy - u_half_viewport;
  f = vec2(f.x * u_rot.x + f.y * u_rot.y, f.y * u_rot.x - f.x * u_rot.y);
  float c = float(u_step0.w) * cover(f, u_step0, u_inv.z);
  if (u_step1.w > 0.0) c += float(u_step1.w) * cover(f, u_step1, u_inv.w);
  if (c <= 0.0) discard;
  o_colour = u_colour * c;
}
|}

type decoder = Direct | Via_bytes | Wasm of Tri_wasm.t

type grain_locs = {
  g_vp : [ `vec2 ] WebGL.uniformLocation Js.t;
  g_rot : [ `vec2 ] WebGL.uniformLocation Js.t;
  g_terrain : [ `vec2 ] WebGL.uniformLocation Js.t;
  g_step0 : [ `vec4 ] WebGL.uniformLocation Js.t;
  g_step1 : [ `vec4 ] WebGL.uniformLocation Js.t;
  g_sides : [ `vec4 ] WebGL.uniformLocation Js.t;
}

type sides = { slopes : WebGL.texture Js.t; inv_ex : float }

type fill_program = {
  fp : WebGL.program Js.t;
  f_centre : [ `vec2 ] WebGL.uniformLocation Js.t;
  f_scale : [ `mat2 ] WebGL.uniformLocation Js.t;
  f_colour : [ `vec4 ] WebGL.uniformLocation Js.t;
  f_depth : Js.number_t WebGL.uniformLocation Js.t;
  f_grain : grain_locs option;
}

let cov_vertex =
  {|#version 300 es
uniform float u_depth;
void main() {
  vec2 p = vec2(gl_VertexID == 1 ? 3.0 : -1.0, gl_VertexID == 2 ? 3.0 : -1.0);
  gl_Position = vec4(p, u_depth, 1.0);
}
|}

let cov_fragment =
  {|#version 300 es
precision mediump float;
uniform sampler2D u_cov;
uniform vec4 u_channel;  // the one of the layer
uniform vec4 u_colour;  // premultiplied
out vec4 o_colour;
void main() {
  float c = dot(texelFetch(u_cov, ivec2(gl_FragCoord.xy), 0), u_channel);
  if (c <= 0.0) discard;
  o_colour = u_colour * c;
}
|}

type cov_program = {
  cp : WebGL.program Js.t;
  c_depth : WebGL.clampf WebGL.uniformLocation Js.t;
  c_colour : [ `vec4 ] WebGL.uniformLocation Js.t;
  c_channel : [ `vec4 ] WebGL.uniformLocation Js.t;
}

type bg_program = {
  bp : WebGL.program Js.t;
  b_colour : [ `vec4 ] WebGL.uniformLocation Js.t;
  b_grain : grain_locs;
}

(* The shade along the shores ({!Shore}): the programs that draw the water in its mask
   and on the screen. *)
type shore = {
  sh : Shore.t;
  mask : fill_program;
  tint : fill_program;
  tint_map : [ `vec4 ] WebGL.uniformLocation Js.t;
}

(* The textures of the translucent strokes prepared before the frame. *)
let cov_ahead = 4

type cov_target = {
  fbo : WebGL.framebuffer Js.t;
  tex : WebGL.texture Js.t;
  w : int;
  h : int;
}

type multi_prog = {
  mp : WebGL.program Js.t;
  m_centre : [ `vec2 ] WebGL.uniformLocation Js.t;
  m_scale : [ `mat2 ] WebGL.uniformLocation Js.t;
  m_colours : [ `vec4 ] WebGL.uniformLocation Js.t;
  m_depths : Js.number_t WebGL.uniformLocation Js.t;
  m_grain : grain_locs option;
}

type multi_draw = {
  ext : Js.Unsafe.any;
  md_flat : multi_prog;
  md_plain : multi_prog;
  md_lc : multi_prog;
  colours : Typed_array.float32Array Js.t;
  depths : Typed_array.float32Array Js.t;
  counts : Typed_array.int32Array Js.t;
  offsets : Typed_array.int32Array Js.t;
  counts_shadow : int array;
}

type pattern_program = {
  pp : fill_program;
  p_half_viewport : [ `vec2 ] WebGL.uniformLocation Js.t;
  p_rot : [ `vec2 ] WebGL.uniformLocation Js.t;
  p_kind : int WebGL.uniformLocation Js.t;
  p_pat : [ `vec4 ] WebGL.uniformLocation Js.t;
  p_inv : [ `vec4 ] WebGL.uniformLocation Js.t;
  p_dir : [ `vec3 ] WebGL.uniformLocation Js.t;
  p_step0 : [ `vec4 ] WebGL.uniformLocation Js.t;
  p_step1 : [ `vec4 ] WebGL.uniformLocation Js.t;
}

type offset_slice = {
  s_wrapped : bool;
  s_first : int;
  s_count : int;
  s_orig_first : int;
}

type route_range = {
  source_key : int;
  start : int;
  count : int;
  bounds : Map_chunk.box;
}

type deck_piece = {
  dp_first : int;
  dp_count : int;
  dp_min_x : float;
  dp_min_y : float;
  dp_max_x : float;
  dp_max_y : float;
}

type group = {
  point_first : int;
  point_count : int;
  index_first : int;
  index_count : int;
  min_x : float;
  min_y : float;
  max_x : float;
  max_y : float;
  offset_slices : offset_slice list option;
  route_ranges : route_range list;
  deck_tris : deck_piece array option;
  deck_lines : deck_piece array option;
}

(* Buildings drawn together with their height ({!Extrude}): groups one after the other. *)
type tall_run = {
  sloping : bool;
  walls : bool;  (** Not {!Building_height.is_open}. *)
  first : int;  (** Points. *)
  mutable count : int;
  index : int;
  mutable indices : int;
  row_shift : int;  (** From a point to its texel. *)
  corner_shift : int;
  mutable parts : group list;  (** In order. *)
}

(* The part of a run near the view. *)
type tall_span = {
  run : tall_run;
  p0 : int;  (** Points. *)
  mutable p1 : int;
  i0 : int;  (** Indices. *)
  mutable i1 : int;
}

(* The groups [seen], with those between them when they are small: to draw them costs less
   than another call. *)
let spans ~seen runs =
  let bridged = 256 in
  List.concat_map
    (fun run ->
      List.fold_left
        (fun l (g : group) ->
          if not (seen g) then l
          else
            let p1 = g.point_first + g.point_count
            and i1 = g.index_first + g.index_count in
            match l with
            | s :: _ when g.point_first - s.p1 <= bridged ->
                s.p1 <- p1;
                s.i1 <- i1;
                l
            | _ -> { run; p0 = g.point_first; p1; i0 = g.index_first; i1 } :: l)
        [] run.parts
      |> List.rev)
    runs

type tall_runs = {
  runs : tall_run list;
  rows : WebGL.texture Js.t;
  corners : WebGL.texture Js.t option;
  bases : WebGL.texture Js.t;
  x0 : float;
  y0 : float;
  x1 : float;
  y1 : float;
  max_height : float;  (** Tallest building in this chunk, true metres. *)
  size : int;  (** Of the textures, bytes. *)
  mutable ground_stamp : int;
  mutable ground_low : float;
  mutable ground_high : float;
}

type chunk = {
  index : int;
  tier : int;
  origin_x : float;
  origin_y : float;
  texture : WebGL.texture Js.t;
  width : int;
  elements : (WebGL.buffer Js.t * WebGL.dataType * int) option;
      (** Buffer, type, bytes per index. *)
  groups : group option array;  (** By [cls * buckets + bucket]. *)
  layered_mask : int array;
      (** Bit [r] set iff [layered_runs.(r)] has non-empty geometry here. *)
  flat_mask : int array;
      (** Bit [r] set iff [flat_runs.(r)] has non-empty geometry here. *)
  distances : (WebGL.texture Js.t * int) option;
      (** The distances along the lines of the groups with a dashed layer
          (Dash.arc_lengths), packed group after group, and the texture's width
          (Line_program.distances_width). *)
  dist_shift : int array;
      (** By key, for those groups: the texel of point [i] is [i + shift]. *)
  offset_tex : (WebGL.texture Js.t * int) option;
      (** Compact RG32F texture holding closed offset rings wrapped with ghost
          neighbour vertices [P_prev, P_0 .. P_0, P_next], plus its width.
          [None] on chunks with no closed offset rings. *)
  tall_runs : tall_runs option;
  roads : Route_alignment.roads list;
  row_trees : float array;
      (** The trees along its lines of trees, frame coordinates ({!Trees}). *)
  hedges : Tree_layer.hedge list;  (** The lines of its hedges. *)
  mutable freed : bool;
  bridges : Bridge_layer.span list;
      (** Whole bridge polylines (level > 0) for 3D viaduct/bridge rendering. *)
  cables : Cable_layer.polyline list;
      (** Whole aerialway and power=line polylines for 3D cable rendering. *)
  tunnels : Tunnel_layer.polyline list;
      (** Whole underground tunnel polylines for 3D X-ray rendering. *)
  road_ends : float array;
      (** Interleaved frame coordinates of non-tunnel surface road endpoints for
          portal detection (empty on tiers below {!Tunnel_layer.from_zoom}). *)
  rail_ends : float array;
      (** Interleaved frame coordinates of non-tunnel surface rail endpoints for
          rail tunnel portal detection. *)
  water_ends : float array;
      (** Interleaved frame coordinates of non-tunnel surface waterway endpoints
          for waterway tunnel portal detection. *)
  path_ends : float array;
      (** Interleaved frame coordinates of non-tunnel surface footway/cycleway/
          path endpoints for path tunnel portal detection. *)
  bytes : int;
}

(* Of a building, by its class, from the lowest. *)
(* The height of a building, from the level its map gives (Building_height), else from
   its class. *)
type height = Known of int | Light | Ordinary | Major

let same_height a b =
  match (a, b) with
  | Known a, Known b -> a = b
  | Light, Light | Ordinary, Ordinary | Major, Major -> true
  | _ -> false

let is_part_class c = List.exists (String.equal c) Building_height.part_classes

(* Drawn flat: not the parts. *)
let is_building_class c =
  match Building_height.flat_class c with
  | "building" | "building_major" | "building_light" -> not (is_part_class c)
  | _ -> false

let building_height (m : Map_manifest.t) (l : Map_manifest.layer) =
  let level = Building_height.level_of_bucket l.bucket in
  if level > 0 then Known level
  else
    match Building_height.flat_class m.classes.(l.cls) with
    | "building_major" -> Major
    | "building_light" -> Light
    | _ -> Ordinary

(* The length of its shadow on the ground. *)
let shadow_length = function
  | Known l when l < Building_height.levels -> Building_height.shadow l
  | Known _ | Ordinary -> 1.
  | Light -> 0.4
  | Major -> 2.2

(* From the lowest. *)
let building_heights =
  [ Light; Ordinary; Major ]
  @ List.init (Building_height.levels - 1) (fun l -> Known (l + 1))
  |> List.sort (fun a b -> Float.compare (shadow_length a) (shadow_length b))

(* The length of the shadow of a building on the roof of another, [below]: their
   difference when it is known, or likely from the classes. Most often nothing is known
   of the neighbour of a building of known height, in a street where all are as high. *)
let shadow_on_roof h ~below =
  let likely =
    match (h, below) with
    | Known _, Known _
    | (Light | Ordinary | Major), (Light | Ordinary | Major)
    | Known _, Light ->
        true
    | Major, Known _ -> shadow_length below <=. 1.
    | _ -> false
  in
  if likely then Float.max 0. (shadow_length h -. shadow_length below) else 0.

(* The level of a bridge: of the roads, paths and railways only. *)
let level (m : Map_manifest.t) (l : Map_manifest.layer) =
  match l.pass with
  | (Casing | Inline | Arrows)
    when not (String.equal m.classes.(l.cls) "crossing") ->
      Map_manifest.level l.bucket
  | _ -> 0

(* Not those that are dry at times, dashed. *)
let is_river = function
  | "river" | "river_200km" | "river_100km" | "river_50km" -> true
  | _ -> false

type t = {
  id : int;
  gl : Gl.ctx;
  base_manifest : Map_manifest.t;
  mutable manifest : Map_manifest.t;
  has_grain : bool;
  fp : fill_program Lazy.t;
  plain_fp : fill_program Lazy.t;
  flat_fp : fill_program;
  pat : pattern_program Lazy.t;
  cov : cov_program;
  bg_grain : bg_program option;
  river : (Line_program.solid_prog * grain_locs) Lazy.t option;
  blend_max : WebGL.blendMode;
  cov_targets : cov_target option array;
      (** Made when needed: [cov_ahead] for the strokes prepared, four in each,
          and one for those that it cannot hold. *)
  mutable cov_idle : int;  (** Frames since the last use. *)
  mutable cov_checked : bool;
      (** Completeness of an RGBA8 coverage FBO checked once: avoids a
          synchronous GPU round-trip on subsequent reallocations. *)
  mutable free_gen : int;
      (** Incremented on chunk free or style change to abort in-flight split
          ground jobs safely. *)
  shore : shore Lazy.t option;
  depth : bool;
  multi_draw : multi_draw option;
  patterns : bool;  (** Pattern layers drawn (else left out). *)
  offsets : bool;  (** Strokes beside their line drawn (else left out). *)
  tall :
    (Extrude.t
    * (grain_locs * grain_locs) Lazy.t option
    * (grain_locs * grain_locs) Lazy.t option)
    option;
  tall_parts : string;
  mutable tall_shown : bool;
  part_class : bool array; (* By class: a part, only drawn with its height. *)
  by_parts : bool array; (* By class: {!Building_height.has_parts}. *)
  flat_building : bool array; (* By class: a building drawn flat too. *)
  tunnel_class : bool array;
  rail_class : bool array;
  water_class : bool array;
  sea_class : bool array;
  pool_class : bool array;
  coastline_class : bool array;
  river_class : bool array;
  admin_local_class : bool array;
  style_rows : int array;
      (* By class and bucket: the row of its style ({!Extrude.set_styles}), else -1. *)
  mutable styled : Map_manifest.layer array option;
      (* Those the styles are of. *)
  extents : (float * float) option array;
      (* By class and bucket: {!Extrude.extent}. *)
  slopes : int option array; (* By class: {!Building_height.slope_piece}. *)
  open_slopes : bool array; (* By class: {!Building_height.is_open}. *)
  slope_extents : (float * float) option array;
      (** By class and bucket: {!Building_height.part_extent} of the sloping
          parts, too slow to find again for each chunk. *)
  shadows : bool;  (** Subtle 2.5D building drop-shadows at high zoom. *)
  mutable theme : Map_theme.t;
  mutable routes : Map_theme.routes;
  mutable appear : Appear.t;
  pattern_band : float;  (** {!Map_format.Pattern.steps}'s crossfade band. *)
  line : Line_program.t;
  vao : WebGL2.vertexArrayObject Js.t;
  overlays : Overlay.t;
  trees : Tree_layer.t;
  bridges : Bridge_layer.t;
  cables : Cable_layer.t;
  tunnels : Tunnel_layer.t;
  tunnel_kind : Tunnel_layer.kind option array;
  portal_road_class : bool array;
      (** By class: non-tunnel surface road classes that define road tunnel
          portals. *)
  portal_rail_class : bool array;
      (** By class: non-tunnel surface rail classes that define rail tunnel
          portals. *)
  portal_water_class : bool array;
      (** By class: non-tunnel surface waterway classes that define waterway
          tunnel portals. *)
  portal_path_class : bool array;
      (** By class: non-tunnel surface path/cycleway/footway classes that define
          path tunnel portals. *)
  row_codes : int array;
      (** By class: that of the trees along it ({!Trees.code}), or -1. *)
  hedge_class : bool array;
      (** By class: true for ["hedge"], sampled into 3D bushes. *)
  bridge_deck_class : bool array;
      (** By class: true for ["bridge_deck"] ([man_made=bridge]). *)
  bridge_class : bool array;
      (** By class: vehicular road and rail classes eligible for 3D viaducts
          (excludes footways, sidewalks, steps, cycleways, crossings, etc.). *)
  aerialway_class : bool array;
      (** By class: true for ["aerialway"] ([aerialway=*]). *)
  power_line_class : bool array;
      (** By class: true for ["power_line"] ([power=line]). *)
  decoder : decoder;
  mutable kinds : Map_pack.kind list;
  mutable layering : bool;
  mutable casing : bool;
  mutable last_decode_ms : float;
  mutable check_uploads : bool;
  mutable last_check_ms : float;
  base_flat_layers : Map_manifest.layer array;
  mutable flat_layers : Map_manifest.layer array;
      (** Sorted by style z: layering off. *)
  layered_runs : (int * int) array;
      (** Merged [(first, last)] runs of [manifest.layers] (layering on). *)
  flat_runs : (int * int) array;
      (** Single-layer runs of [flat_layers] (layering off). *)
  pass_mask : int array;
      (** Reusable bitset of runs present in at least one visible chunk. *)
  dashed : bool array;
      (** By key: the group has a dashed layer (none with dashes off). *)
  has_offset : bool array;
      (** By key: the group has an offset stroke layer (none with offsets off).
      *)
  smoothing : Tri_wasm.smoothing option;
  road_classes : bool array;
  bike_key : int option;
  hike_key : int option;
  mutable route_layers :
    (Map_manifest.layer array
    * Map_manifest.layer option
    * Map_manifest.layer option)
    option;
      (** Of these layers, those of the two. *)
  contraflow : bool array;
      (** By key: the group is a one-way road allowing two-way cycling (bucket
          bit 8, confirmed by a matching non-contraflow arrows layer for
          backward compatibility with older manifests). *)
  dash_fit : bool;
  mutable dash_ms : float;
  mutable dash_points : int;
  mutable dash_bytes : int;
  mutable dash_scratch : Map_pack.float32s;
}

let now () = Js.to_float Performance.performance##now

let paint_equal (a : Map_pack.paint) (b : Map_pack.paint) =
  Float.equal a.colour.r b.colour.r
  && Float.equal a.colour.g b.colour.g
  && Float.equal a.colour.b b.colour.b
  && Float.equal a.colour.a b.colour.a
  && Float.equal a.width.metres b.width.metres
  && Float.equal a.width.min_px b.width.min_px
  && Float.equal a.width.max_px b.width.max_px
  && Float.equal a.extra_px b.extra_px
  && Float.equal a.min_zoom b.min_zoom
  && Float.equal a.fade_zoom b.fade_zoom
  && Option.equal
       (fun (x : Map_pack.pattern) (y : Map_pack.pattern) ->
         x.kind == y.kind
         && Float.equal x.spacing_px y.spacing_px
         && Float.equal x.row_px y.row_px
         && Float.equal x.size_px y.size_px
         && Float.equal x.thickness_px y.thickness_px
         && Float.equal x.angle y.angle
         && Bool.equal x.stagger y.stagger)
       a.pattern b.pattern
  && Option.equal
       (fun (x : Map_pack.offset) (y : Map_pack.offset) ->
         Float.equal x.ref_k y.ref_k
         && Float.equal x.px y.px
         && Float.equal x.ref_width.metres y.ref_width.metres
         && Float.equal x.ref_width.min_px y.ref_width.min_px
         && Float.equal x.ref_width.max_px y.ref_width.max_px)
       a.offset b.offset
  &&
  match (a.dash, b.dash) with
  | None, None -> true
  | Some x, Some y ->
      Float.equal x.dash_px y.dash_px
      && Float.equal x.gap_px y.gap_px
      && Float.equal x.dash_w y.dash_w
      && Float.equal x.gap_w y.gap_w
      && Bool.equal x.round y.round
      && Bool.equal x.ornament y.ornament
  | _ -> false

(* Distinct from Perspective.unit_ (sampler2DArray) so Extrude never shares a unit
   between sampler2D and sampler2DArray in the same program. *)
let sides_unit = Perspective.unit_ + 1

let grain_locs (gl : Gl.ctx) p =
  gl##useProgram p;
  gl##uniform1i (Gl.uniform gl p "u_noise") 2;
  gl##uniform1i (Gl.uniform_if_used gl p "u_sides") sides_unit;
  {
    g_vp = Gl.uniform gl p "u_grain_vp";
    g_rot = Gl.uniform gl p "u_grain_rot";
    (* Not used by the buildings, nor the steps by their roofs ({!Extrude}). *)
    g_terrain = Gl.uniform_if_used gl p "u_terrain";
    g_step0 = Gl.uniform_if_used gl p "u_grain0";
    g_step1 = Gl.uniform_if_used gl p "u_grain1";
    g_sides = Gl.uniform_if_used gl p "u_sides_at";
  }

let finish_fill_program gl pend ~has_grain =
  let p = Gl.finish_program gl pend in
  gl##useProgram p;
  gl##uniform1i (Gl.uniform gl p "u_points") 0;
  {
    fp = p;
    f_centre = Gl.uniform gl p "u_centre";
    f_scale = Gl.uniform gl p "u_scale";
    f_colour = Gl.uniform gl p "u_colour";
    f_depth = Gl.uniform gl p "u_depth";
    f_grain = (if has_grain then Some (grain_locs gl p) else None);
  }

let start_fill_program gl ~name ~fragment =
  Gl.start_program gl ~name ~vertex:fill_vertex ~fragment

let next_renderer_id = ref 0

let restyle t =
  let classes = t.base_manifest.classes in
  let routes = Map_theme.apply_routes t.theme t.routes classes in
  let m = Map_theme.apply_manifest t.theme t.base_manifest in
  let layers = routes m.layers in
  t.appear <- Appear.create t.base_manifest layers;
  t.manifest <- { m with layers = Appear.layers t.appear layers };
  t.flat_layers <-
    Appear.layers t.appear
      (routes (Map_theme.apply_layers t.theme classes t.base_flat_layers))

let create ?(decoder = Direct) ?(dashes = true) ?(dash_fit = true)
    ?(patterns = true) ?(pattern_band = Pattern.default_band) ?(offsets = true)
    ?(smooth = false) ?(shadows = true) ?(tall = "acre") ?(grain = true)
    ?(depth = true) ?(multidraw = true) ?(shore = true) (gl : Gl.ctx)
    (m : Map_manifest.t) =
  incr next_renderer_id;
  let id = !next_renderer_id in
  (* Always populate TEXTURE2 noise LUT: also used by Tree_layer and hedges. *)
  noise_texture gl;
  (* Submit all eager fill/multi-fill/pattern/cov/bg programs before querying
     LINK_STATUS so ANGLE compiles them in parallel across worker threads.
     When WEBGL_multi_draw is available, defer single-draw grained fill
     programs (fp, plain_fp) until a non-multi-draw path actually needs them. *)
  let md_ext =
    if not (depth && multidraw) then None
    else Js.Opt.to_option (gl##getExtension (Js.string "WEBGL_multi_draw"))
  in
  let eager_single = Option.is_none md_ext in
  let p_fp =
    if eager_single then
      Some
        (start_fill_program gl ~name:"chunk fill"
           ~fragment:(if grain then fill_fragment_grain else fill_fragment))
    else None
  in
  let p_plain =
    if eager_single && grain then
      Some
        (start_fill_program gl ~name:"chunk plain fill"
           ~fragment:fill_fragment_bg_grain)
    else None
  in
  let p_flat =
    if grain || not eager_single then
      Some
        (start_fill_program gl ~name:"chunk flat fill" ~fragment:fill_fragment)
    else None
  in
  let p_md =
    Option.map
      (fun ext ->
        let p_flat =
          Gl.start_program gl ~name:"chunk multi flat" ~vertex:multi_fill_vertex
            ~fragment:multi_fill_fragment
        in
        let p_plain =
          if grain then
            Some
              (Gl.start_program gl ~name:"chunk multi plain"
                 ~vertex:multi_fill_vertex
                 ~fragment:multi_fill_fragment_plain_grain)
          else None
        and p_lc =
          if grain then
            Some
              (Gl.start_program gl ~name:"chunk multi fill"
                 ~vertex:multi_fill_vertex ~fragment:multi_fill_fragment_grain)
          else None
        in
        (ext, p_flat, p_plain, p_lc))
      md_ext
  in
  let p_cov =
    Gl.start_program gl ~name:"chunk cov" ~vertex:cov_vertex
      ~fragment:cov_fragment
  in
  let p_bg =
    if not grain then None
    else
      Some
        (Gl.start_program gl ~name:"chunk bg grain" ~vertex:cov_vertex
           ~fragment:fill_fragment_bg_grain)
  in
  let p_line = Line_program.start gl in
  let fp_eager =
    Option.map (fun p -> finish_fill_program gl p ~has_grain:grain) p_fp
  in
  let flat_fp =
    match (p_flat, fp_eager) with
    | Some p, _ -> finish_fill_program gl p ~has_grain:false
    | None, Some f -> f
    | None, None -> assert false
  in
  let fp =
    match fp_eager with
    | Some f -> Lazy.from_val f
    | None when not grain -> Lazy.from_val flat_fp
    | None ->
        lazy
          (finish_fill_program gl
             (start_fill_program gl ~name:"chunk fill"
                ~fragment:fill_fragment_grain)
             ~has_grain:true)
  in
  let plain_fp =
    match p_plain with
    | Some p -> Lazy.from_val (finish_fill_program gl p ~has_grain:true)
    | None when not grain -> fp
    | None ->
        lazy
          (finish_fill_program gl
             (start_fill_program gl ~name:"chunk plain fill"
                ~fragment:fill_fragment_bg_grain)
             ~has_grain:true)
  in
  let multi_draw =
    match p_md with
    | None -> None
    | Some (ext, p_md_flat, p_md_plain, p_md_lc) -> (
        try
          let finish_mp pend ~has_grain =
            let mp = Gl.finish_program gl pend in
            gl##useProgram mp;
            gl##uniform1i (Gl.uniform gl mp "u_points") 0;
            {
              mp;
              m_centre = Gl.uniform gl mp "u_centre";
              m_scale = Gl.uniform gl mp "u_scale";
              m_colours = Gl.uniform gl mp "u_colours";
              m_depths = Gl.uniform gl mp "u_depths";
              m_grain = (if has_grain then Some (grain_locs gl mp) else None);
            }
          in
          let md_flat = finish_mp p_md_flat ~has_grain:false in
          let md_plain =
            match p_md_plain with
            | Some p -> finish_mp p ~has_grain:true
            | None -> md_flat
          and md_lc =
            match p_md_lc with
            | Some p -> finish_mp p ~has_grain:true
            | None -> md_flat
          in
          Some
            {
              ext = Js.Unsafe.inject ext;
              md_flat;
              md_plain;
              md_lc;
              colours = new%js Typed_array.float32Array (4 * max_multi_batch);
              depths = new%js Typed_array.float32Array max_multi_batch;
              counts = new%js Typed_array.int32Array max_multi_batch;
              offsets = new%js Typed_array.int32Array max_multi_batch;
              counts_shadow = Array.make max_multi_batch 0;
            }
        with Gl.Error _ -> None)
  in
  let pat =
    lazy
      (let pp =
         finish_fill_program gl
           (start_fill_program gl ~name:"chunk pattern"
              ~fragment:pattern_fragment)
           ~has_grain:false
       in
       {
         pp;
         p_half_viewport = Gl.uniform gl pp.fp "u_half_viewport";
         p_rot = Gl.uniform gl pp.fp "u_rot";
         p_kind = Gl.uniform gl pp.fp "u_kind";
         p_pat = Gl.uniform gl pp.fp "u_pat";
         p_inv = Gl.uniform gl pp.fp "u_inv";
         p_dir = Gl.uniform gl pp.fp "u_dir";
         p_step0 = Gl.uniform gl pp.fp "u_step0";
         p_step1 = Gl.uniform gl pp.fp "u_step1";
       })
  in
  let cov =
    let cp = Gl.finish_program gl p_cov in
    gl##useProgram cp;
    gl##uniform1i (Gl.uniform gl cp "u_cov") 0;
    {
      cp;
      c_depth = Gl.uniform gl cp "u_depth";
      c_colour = Gl.uniform gl cp "u_colour";
      c_channel = Gl.uniform gl cp "u_channel";
    }
  in
  let bg_grain =
    Option.map
      (fun p ->
        let bp = Gl.finish_program gl p in
        gl##useProgram bp;
        (* Strictly behind every opaque fill (ndc_z < 0.999) and inside the far plane,
           so GL_LEQUAL Early-Z rejects all opaque-covered pixels. *)
        gl##uniform1f (Gl.uniform gl bp "u_depth") (Js.float 0.99999);
        {
          bp;
          b_colour = Gl.uniform gl bp "u_colour";
          b_grain = grain_locs gl bp;
        })
      p_bg
  in
  (* A river centreline often runs over a water polygon. Use the same
     paper coordinates on both, without adding noise to the road shader. *)
  let river =
    if not grain then None
    else
      Some
        (lazy
          (let shade =
             paper_grain_glsl
             ^ "vec4 stroke_colour(vec4 c) { return paper_fill(vec4(c.rgb, \
                6.0)); }"
           in
           let solid, p = Line_program.create_solid gl ~name:"river" ~shade in
           (solid, grain_locs gl p)))
  in
  let shore =
    if not (shore && depth) then None
    else
      Some
        (lazy
          (let p_mask =
             start_fill_program gl ~name:"shore mask" ~fragment:fill_fragment
           and p_tint =
             start_fill_program gl ~name:"shore tint" ~fragment:Shore.tint
           and p_sh = Shore.start gl in
           let sh = Shore.finish gl p_sh in
           let mask = finish_fill_program gl p_mask ~has_grain:false in
           let tint = finish_fill_program gl p_tint ~has_grain:false in
           gl##uniform1i (Gl.uniform gl tint.fp "u_shore") 3;
           { sh; mask; tint; tint_map = Gl.uniform gl tint.fp "u_map" }))
  in
  let blend_max : WebGL.blendMode = Js.Unsafe.get gl "MAX" in
  (* Layering off is M6a's drawing: no bridge levels, and no arrows (a pack has none). *)
  let flat_layers =
    Array.to_list m.layers
    |> List.filter (fun (l : Map_manifest.layer) -> l.pass != Arrows)
    |> List.stable_sort (fun (a : Map_manifest.layer) b ->
        let flat (l : Map_manifest.layer) = l.z - (level m l * m.layer_step) in
        let c = compare (flat a) (flat b) in
        if c <> 0 then c
        else
          let c = compare a.cls b.cls in
          if c <> 0 then c else compare a.bucket b.bucket)
    |> Array.of_list
  in
  (* Consecutive line layers of one class and pass with the same paint (a road's one-way
     and two-way buckets of a level): drawn as one, chunk by chunk, and as one call
     where the chunk's groups are adjacent (the groups are sorted by bucket, so they are
     when no bridge group of the class lies between). Their order does not matter:
     blending a colour over itself commutes, up to the rounding of the 8-bit target
     (measured against drawing them apart: 0 to 313 pixels of a 1280 x 813 view differ,
     by 1 or 2 of 255, where two antialiased edges overlap). *)
  let layered_runs =
    let layers = m.layers in
    let n = Array.length layers in
    let is_tunnel_cls cls =
      cls >= 0
      && cls < Array.length m.classes
      &&
      match m.classes.(cls) with
      | "tunnel_major" | "tunnel_minor" | "tunnel_rail" | "tunnel_water"
      | "tunnel_cycleway" | "tunnel_track" | "tunnel_footway" ->
          true
      | _ -> false
    in
    let is_butt (l : Map_manifest.layer) =
      (l.pass == Casing || l.pass == Inline)
      && (level m l > 0 || is_tunnel_cls l.cls)
    in
    let same (a : Map_manifest.layer) (b : Map_manifest.layer) =
      a.kind == Segments && b.kind == Segments && a.cls = b.cls
      && a.pass == b.pass && a.pass != Arrows
      && paint_equal a.paint b.paint
      && Bool.equal (is_butt a) (is_butt b)
    in
    let rec run_end i =
      if i + 1 < n && same layers.(i) layers.(i + 1) then run_end (i + 1) else i
    in
    let rec build i acc =
      if i >= n then Array.of_list (List.rev acc)
      else
        let last = run_end i in
        build (last + 1) ((i, last) :: acc)
    in
    build 0 []
  in
  let flat_runs = Array.init (Array.length flat_layers) (fun i -> (i, i)) in
  let mask_words n = (n + 29) / 30 in
  let pass_mask =
    Array.make
      (max
         (mask_words (Array.length layered_runs))
         (mask_words (Array.length flat_runs)))
      0
  in
  let road_class = function
    | "motorway" | "motorway_link" | "trunk" | "trunk_link" | "primary"
    | "primary_link" | "secondary" | "secondary_link" | "tertiary"
    | "tertiary_link" | "minor" | "minor_private" | "minor_unpaved"
    | "cyclestreet" | "living_street" | "pedestrian" | "service"
    | "service_private" | "service_minor" | "tunnel_major" | "tunnel_minor"
    | "footway" | "sidewalk" | "alpine_path" | "cycle_path" | "tunnel_footway"
    | "cycleway" | "tunnel_cycleway" | "track" | "track_paved" | "tunnel_track"
    | "path_private" | "track_private" ->
        true
    | name ->
        String.ends_with ~suffix:"_lanes" name
        || String.ends_with ~suffix:"_lane_right" name
        || String.ends_with ~suffix:"_lane_left" name
  in
  let road_classes = Array.map road_class m.classes in
  let smoothing =
    if smooth && m.chunk_format = 3 then begin
      let smooth_class name =
        road_class name
        || Route_sign.is_line ~cycle:true name
        || Route_sign.is_line ~cycle:false name
        ||
        match name with
        | "rail" | "rail_service" | "tram" | "subway" | "tunnel_rail" | "river"
        | "river_intermittent" | "stream" | "stream_intermittent"
        | "tunnel_water" | "running_track_line" | "raceway" ->
            true
        | _ -> false
      in
      let smooth_classes =
        Array.to_seqi m.classes
        |> Seq.filter_map (fun (i, name) ->
            if smooth_class name then Some i else None)
        |> Array.of_seq
      in
      Some { Tri_wasm.smooth_tier = Array.length m.tiers - 1; smooth_classes }
    end
    else None
  in
  let dashed =
    let d = Array.make (Array.length m.classes * m.buckets) false in
    if dashes then
      Array.iter
        (fun (l : Map_manifest.layer) ->
          if Option.is_some l.paint.dash then
            d.((l.cls * m.buckets) + l.bucket) <- true)
        m.layers;
    d
  and has_offset =
    let o = Array.make (Array.length m.classes * m.buckets) false in
    if offsets then
      Array.iter
        (fun (l : Map_manifest.layer) ->
          if Option.is_some l.paint.offset then
            o.((l.cls * m.buckets) + l.bucket) <- true)
        m.layers;
    o
  and contraflow =
    let n = Array.length m.classes * m.buckets in
    let has_arrow = Array.make n false in
    Array.iter
      (fun (l : Map_manifest.layer) ->
        if l.pass == Arrows then
          has_arrow.((l.cls * m.buckets) + l.bucket) <- true)
      m.layers;
    let cf = Array.make n false in
    Array.iter
      (fun (l : Map_manifest.layer) ->
        if
          l.pass == Arrows
          && l.bucket land 8 <> 0
          && l.bucket lxor 8 < m.buckets
          && has_arrow.((l.cls * m.buckets) + (l.bucket lxor 8))
        then cf.((l.cls * m.buckets) + l.bucket) <- true)
      m.layers;
    cf
  in
  (match decoder with
  | Wasm w ->
      Tri_wasm.set_masks w ~owner:id ~buckets:m.buckets ~dashed ~has_offset
        ~smoothing
  | Direct | Via_bytes -> ());
  let extents =
    Array.init
      (Array.length m.classes * m.buckets)
      (fun key ->
        let cls = m.classes.(key / m.buckets) in
        if is_part_class cls || is_building_class cls then
          Extrude.extent ~cls ~bucket:(key mod m.buckets)
        else None)
  in
  let line = Line_program.finish gl p_line in
  let t =
    {
      id;
      gl;
      base_manifest = m;
      manifest = m;
      has_grain = grain;
      fp;
      plain_fp;
      flat_fp;
      pat;
      cov;
      bg_grain;
      river;
      blend_max;
      cov_targets = Array.make (cov_ahead + 1) None;
      cov_idle = 0;
      cov_checked = false;
      free_gen = 0;
      shore;
      depth;
      multi_draw;
      patterns;
      offsets;
      tall_parts = (if String.equal tall "0" then "acre" else tall);
      tall_shown = not (String.equal tall "0");
      part_class = Array.map is_part_class m.classes;
      by_parts = Array.map Building_height.has_parts m.classes;
      flat_building = Array.map is_building_class m.classes;
      tunnel_class =
        Array.map
          (function
            | "tunnel_major" | "tunnel_minor" | "tunnel_rail" | "tunnel_water"
            | "tunnel_cycleway" | "tunnel_track" | "tunnel_footway" ->
                true
            | _ -> false)
          m.classes;
      rail_class =
        Array.map
          (function
            | "rail" | "rail_service" | "tram" | "subway" -> true | _ -> false)
          m.classes;
      water_class =
        Array.map
          (function "water" | "sea" | "swimming_pool" -> true | _ -> false)
          m.classes;
      sea_class = Array.map (String.equal "sea") m.classes;
      pool_class = Array.map (String.equal "swimming_pool") m.classes;
      coastline_class = Array.map (String.equal "coastline") m.classes;
      river_class = Array.map is_river m.classes;
      admin_local_class =
        Array.map
          (function "admin_local" | "admin_boundary" -> true | _ -> false)
          m.classes;
      extents;
      style_rows =
        (let n = ref (-1) in
         Array.map
           (function
             | None -> -1
             | Some _ ->
                 incr n;
                 !n)
           extents);
      styled = None;
      slopes = Array.map Building_height.slope_piece m.classes;
      open_slopes = Array.map Building_height.is_open m.classes;
      slope_extents =
        Array.init
          (Array.length m.classes * m.buckets)
          (fun key ->
            let cls = m.classes.(key / m.buckets) in
            match Building_height.slope_piece cls with
            | None -> None
            | Some _ ->
                Building_height.part_extent ~cls ~bucket:(key mod m.buckets));
      tall =
        (if depth then begin
           let ex =
             Extrude.create gl ~quads:(Line_program.quads line) ~width
               ~grain:
                 (if grain then Some (paper_only_glsl ~sides:false) else None)
           in
           let locs part =
             let p = Extrude.program ex part in
             gl##useProgram p;
             grain_locs gl p
           in
           let pair a b =
             if grain then Some (lazy (locs a, locs b)) else None
           in
           Some (ex, pair Extrude.Roofs Walls, pair Extrude.Slopes Slope_walls)
         end
         else None);
      shadows;
      theme = Map_theme.General;
      appear = Appear.create m m.layers;
      routes = Map_theme.theme_routes;
      pattern_band;
      line;
      vao = gl##createVertexArray;
      trees = Tree_layer.create gl m.frame;
      bridges = Bridge_layer.create gl m.frame;
      cables = Cable_layer.create gl m.frame;
      tunnels = Tunnel_layer.create gl m.frame;
      tunnel_kind =
        Array.map
          (function
            | "tunnel_major" -> Some Tunnel_layer.Major
            | "tunnel_minor" -> Some Tunnel_layer.Minor
            | "tunnel_rail" -> Some Tunnel_layer.Rail
            | "tunnel_water" -> Some Tunnel_layer.Water
            | "tunnel_cycleway" -> Some Tunnel_layer.Cycleway
            | "tunnel_track" -> Some Tunnel_layer.Track
            | "tunnel_footway" -> Some Tunnel_layer.Footway
            | _ -> None)
          m.classes;
      portal_road_class =
        Array.map
          (function
            | "motorway" | "motorway_link" | "trunk" | "trunk_link" | "primary"
            | "primary_link" | "secondary" | "secondary_link" | "tertiary"
            | "tertiary_link" | "minor" | "minor_private" | "minor_unpaved"
            | "living_street" | "service" | "service_private" | "service_minor"
            | "pedestrian" | "cyclestreet" | "track" | "track_paved" ->
                true
            | _ -> false)
          m.classes;
      portal_rail_class =
        Array.map
          (function
            | "rail" | "rail_service" | "tram" | "subway" -> true | _ -> false)
          m.classes;
      portal_water_class =
        Array.map
          (function
            | "river" | "river_intermittent" | "stream" | "stream_intermittent"
              ->
                true
            | _ -> false)
          m.classes;
      portal_path_class =
        Array.map
          (function
            | "footway" | "sidewalk" | "alpine_path" | "cycle_path" | "cycleway"
            | "steps" | "path_private" | "steps_private" | "track_private" ->
                true
            | _ -> false)
          m.classes;
      row_codes =
        Array.map
          (fun c ->
            if String.equal c Trees.row_class then Trees.code Unknown None
            else if String.equal c Trees.conifer_row_class then
              Trees.code Conifer None
            else -1)
          m.classes;
      hedge_class = Array.map (String.equal "hedge") m.classes;
      bridge_deck_class = Array.map (String.equal "bridge_deck") m.classes;
      bridge_class =
        Array.map
          (function
            | "motorway" | "motorway_link" | "trunk" | "trunk_link" | "primary"
            | "primary_link" | "secondary" | "secondary_link" | "tertiary"
            | "tertiary_link" | "minor" | "minor_private" | "minor_unpaved"
            | "living_street" | "service" | "service_private" | "service_minor"
            | "rail" | "rail_service" | "tram" | "subway" ->
                true
            | _ -> false)
          m.classes;
      aerialway_class = Array.map (String.equal "aerialway") m.classes;
      power_line_class = Array.map (String.equal "power_line") m.classes;
      overlays =
        Overlay.create gl
          ?smoother:
            (match (smoothing, decoder) with
            | Some _, Wasm w -> Some w
            | _ -> None);
      decoder;
      kinds = [ Triangles; Segments ];
      layering = true;
      casing = true;
      last_decode_ms = 0.;
      check_uploads = false;
      last_check_ms = 0.;
      base_flat_layers = flat_layers;
      flat_layers;
      layered_runs;
      flat_runs;
      pass_mask;
      dashed;
      has_offset;
      smoothing;
      road_classes;
      bike_key =
        Option.map
          (fun cls -> cls * m.buckets)
          (Array.find_index (String.equal "bicycle_route") m.classes);
      route_layers = None;
      hike_key =
        Option.map
          (fun cls -> cls * m.buckets)
          (Array.find_index (String.equal "hiking_route") m.classes);
      contraflow;
      dash_fit;
      dash_ms = 0.;
      dash_points = 0;
      dash_bytes = 0;
      dash_scratch = Bigarray.Array1.create Bigarray.float32 Bigarray.c_layout 0;
    }
  in
  restyle t;
  t

let last_decode_ms t = t.last_decode_ms
let dash_stats t = (t.dash_ms, t.dash_points, t.dash_bytes)
let last_check_ms t = t.last_check_ms
let set_check_uploads t b = t.check_uploads <- b

let decoder_name t =
  match t.decoder with
  | Direct -> "ocaml"
  | Via_bytes -> "bytes"
  | Wasm _ -> "wasm"

let line t = t.line
let overlays t = t.overlays
let trees t = t.trees
let bridges t = t.bridges
let tunnels t = t.tunnels
let cables t = t.cables

let set_kinds t k =
  t.kinds <- k;
  t.free_gen <- t.free_gen + 1

let set_layering t b =
  t.layering <- b;
  t.free_gen <- t.free_gen + 1

let set_theme t theme =
  t.theme <- theme;
  t.free_gen <- t.free_gen + 1;
  restyle t

let set_routes t routes =
  t.routes <- routes;
  t.free_gen <- t.free_gen + 1;
  restyle t

let background t = t.manifest.background

let set_casing t b =
  t.casing <- b;
  t.free_gen <- t.free_gen + 1

let can_tall t = Option.is_some t.tall
let tall t = t.tall_shown && can_tall t

let set_tall t b =
  t.tall_shown <- b;
  t.free_gen <- t.free_gen + 1

let bytes c = c.bytes
let index c = c.index
let tier c = c.tier

(* Scan groups that have an offset stroke layer for closed rings (P_0 .. P_0).
   Each closed ring is packed with its ghost neighbour vertices [P_prev, P_0 .. P_0,
   P_next] into a single compact RG32F texture per chunk so Line_program can form
   a seamless miter join and bisector clip at P_0. Open polylines in the same group
   stay in the chunk's main points texture (coalesced into contiguous slices). *)
let offset_rings t (xy : Map_pack.float32s) (gs : Map_chunk.group array) =
  let m = t.manifest in
  let limit = Bigarray.Array1.dim xy / 2 in
  let total_pts = ref 0 in
  let rings = ref [] in
  let slices_by_key = ref None in
  let get_slices_arr () =
    match !slices_by_key with
    | Some a -> a
    | None ->
        let a = Array.make (Array.length t.has_offset) None in
        slices_by_key := Some a;
        a
  in
  Array.iter
    (fun (g : Map_chunk.group) ->
      let key = (g.cls * m.buckets) + g.bucket in
      if g.point_count > 3 && t.has_offset.(key) then begin
        let lo = max 0 g.point_first
        and hi = min (g.point_first + g.point_count - 1) (limit - 1) in
        let parts = ref [] in
        let has_closed = ref false in
        let i = ref lo in
        while !i <= hi do
          while
            !i <= hi
            && Map_pack.is_break (Bigarray.Array1.unsafe_get xy (2 * !i))
          do
            incr i
          done;
          if !i <= hi then begin
            let s0 = !i in
            while
              !i <= hi
              && not
                   (Map_pack.is_break (Bigarray.Array1.unsafe_get xy (2 * !i)))
            do
              incr i
            done;
            let s1 = !i - 1 in
            if s1 > s0 then begin
              let x0 = Bigarray.Array1.unsafe_get xy (2 * s0)
              and y0 = Bigarray.Array1.unsafe_get xy ((2 * s0) + 1)
              and x1 = Bigarray.Array1.unsafe_get xy (2 * s1)
              and y1 = Bigarray.Array1.unsafe_get xy ((2 * s1) + 1) in
              let closed =
                if s1 - s0 >= 3 && x0 =. x1 && y0 =. y1 then begin
                  let rec find_prev j =
                    if j <= s0 then -1
                    else if
                      Bigarray.Array1.unsafe_get xy (2 * j) <>. x0
                      || Bigarray.Array1.unsafe_get xy ((2 * j) + 1) <>. y0
                    then j
                    else find_prev (j - 1)
                  and find_next j =
                    if j >= s1 then -1
                    else if
                      Bigarray.Array1.unsafe_get xy (2 * j) <>. x0
                      || Bigarray.Array1.unsafe_get xy ((2 * j) + 1) <>. y0
                    then j
                    else find_next (j + 1)
                  in
                  let prev = find_prev (s1 - 1) and next = find_next (s0 + 1) in
                  if prev >= 0 && next >= 0 then Some (prev, next) else None
                end
                else None
              in
              match closed with
              | Some (prev, next) ->
                  has_closed := true;
                  parts := `Closed (s0, s1, prev, next) :: !parts
              | None -> parts := `Open (s0, s1) :: !parts
            end
          end
        done;
        if !has_closed then begin
          let slices = ref [] in
          let open_run = ref None in
          let flush_open () =
            match !open_run with
            | None -> ()
            | Some (a0, a1) ->
                slices :=
                  {
                    s_wrapped = false;
                    s_first = a0;
                    s_count = a1 - a0 + 1;
                    s_orig_first = a0;
                  }
                  :: !slices;
                open_run := None
          in
          List.iter
            (function
              | `Open (s0, s1) -> (
                  match !open_run with
                  | None -> open_run := Some (s0, s1)
                  | Some (a0, _) -> open_run := Some (a0, s1))
              | `Closed (s0, s1, prev, next) ->
                  flush_open ();
                  let pos = !total_pts in
                  let len = s1 - s0 + 1 in
                  total_pts := pos + len + 2;
                  rings := (pos, s0, s1, prev, next) :: !rings;
                  slices :=
                    {
                      s_wrapped = true;
                      s_first = pos + 1;
                      s_count = len;
                      s_orig_first = s0;
                    }
                    :: !slices)
            (List.rev !parts);
          flush_open ();
          (get_slices_arr ()).(key) <- Some (List.rev !slices)
        end
      end)
    gs;
  let n = !total_pts in
  if n = 0 then (None, 0, None)
  else begin
    if Bigarray.Array1.dim t.dash_scratch < 2 * n then
      t.dash_scratch <-
        Bigarray.Array1.create Bigarray.float32 Bigarray.c_layout
          (max (2 * n) (2 * Bigarray.Array1.dim t.dash_scratch));
    let out = t.dash_scratch in
    let copy_pt dst src =
      Bigarray.Array1.unsafe_set out (2 * dst)
        (Bigarray.Array1.unsafe_get xy (2 * src));
      Bigarray.Array1.unsafe_set out
        ((2 * dst) + 1)
        (Bigarray.Array1.unsafe_get xy ((2 * src) + 1))
    in
    List.iter
      (fun (pos, s0, s1, prev, next) ->
        copy_pt pos prev;
        let len = s1 - s0 + 1 in
        for k = 0 to len - 1 do
          copy_pt (pos + 1 + k) (s0 + k)
        done;
        copy_pt (pos + 1 + len) next)
      !rings;
    let owidth = min width (Line_program.distances_width n) in
    t.gl##activeTexture t.gl##._TEXTURE0;
    let otex =
      Line_program.texture_of_view t.gl ~width:owidth
        (Gl.typed_array Typed_array.Float32 out)
        n
    in
    (Some (otex, owidth), n, !slices_by_key)
  end

let idx_reader (view : Typed_array.arrayBufferView Js.t) ~wide =
  if wide then
    let a : Typed_array.uint32Array Js.t = Js.Unsafe.coerce view in
    fun i -> int_of_float (Js.float_of_number (Typed_array.unsafe_get a i))
  else
    let a : Typed_array.uint16Array Js.t = Js.Unsafe.coerce view in
    fun i -> Typed_array.unsafe_get a i

let split_deck_lines ~read ~first ~count =
  if count < 2 then None
  else
    let pieces = ref [] in
    let i = ref first in
    let stop = first + count in
    while !i < stop do
      while
        !i < stop
        &&
        let x = read (2 * !i) in
        Map_pack.is_break x || not (Float.is_finite x)
      do
        incr i
      done;
      let start = !i in
      let min_x = ref infinity
      and min_y = ref infinity
      and max_x = ref neg_infinity
      and max_y = ref neg_infinity in
      while
        !i < stop
        &&
        let x = read (2 * !i) in
        (not (Map_pack.is_break x)) && Float.is_finite x
      do
        let x = read (2 * !i) and y = read ((2 * !i) + 1) in
        if x <. !min_x then min_x := x;
        if x >. !max_x then max_x := x;
        if y <. !min_y then min_y := y;
        if y >. !max_y then max_y := y;
        incr i
      done;
      let n = !i - start in
      if n > 1 && !min_x <=. !max_x then
        pieces :=
          {
            dp_first = start;
            dp_count = n;
            dp_min_x = !min_x;
            dp_min_y = !min_y;
            dp_max_x = !max_x;
            dp_max_y = !max_y;
          }
          :: !pieces
    done;
    match !pieces with [] -> None | ps -> Some (Array.of_list (List.rev ps))

module Int_tbl = Hashtbl.Make (Int)

let split_deck_tris ~read_xy ~read_idx ~first ~count =
  let n_tris = count / 3 in
  if n_tris <= 0 then None
  else
    let pieces = ref [] in
    let seen = Int_tbl.create 32 in
    let cur_first = ref first in
    let cur_count = ref 0 in
    let min_x = ref infinity
    and min_y = ref infinity
    and max_x = ref neg_infinity
    and max_y = ref neg_infinity in
    let flush () =
      if !cur_count > 0 && !min_x <=. !max_x then
        pieces :=
          {
            dp_first = !cur_first;
            dp_count = !cur_count;
            dp_min_x = !min_x;
            dp_min_y = !min_y;
            dp_max_x = !max_x;
            dp_max_y = !max_y;
          }
          :: !pieces
    in
    for k = 0 to n_tris - 1 do
      let o = first + (3 * k) in
      let i0 = read_idx o and i1 = read_idx (o + 1) and i2 = read_idx (o + 2) in
      let x0 = read_xy (2 * i0) and y0 = read_xy ((2 * i0) + 1) in
      let x1 = read_xy (2 * i1) and y1 = read_xy ((2 * i1) + 1) in
      let x2 = read_xy (2 * i2) and y2 = read_xy ((2 * i2) + 1) in
      let tx0 = Float.min x0 (Float.min x1 x2)
      and tx1 = Float.max x0 (Float.max x1 x2)
      and ty0 = Float.min y0 (Float.min y1 y2)
      and ty1 = Float.max y0 (Float.max y1 y2) in
      let same =
        !cur_count = 0 || Int_tbl.mem seen i0 || Int_tbl.mem seen i1
        || Int_tbl.mem seen i2
        || tx1 >=. !min_x -. 2.
           && tx0 <=. !max_x +. 2.
           && ty1 >=. !min_y -. 2.
           && ty0 <=. !max_y +. 2.
      in
      if not same then begin
        flush ();
        Int_tbl.clear seen;
        cur_first := o;
        cur_count := 0;
        min_x := infinity;
        min_y := infinity;
        max_x := neg_infinity;
        max_y := neg_infinity
      end;
      Int_tbl.replace seen i0 ();
      Int_tbl.replace seen i1 ();
      Int_tbl.replace seen i2 ();
      if tx0 <. !min_x then min_x := tx0;
      if tx1 >. !max_x then max_x := tx1;
      if ty0 <. !min_y then min_y := ty0;
      if ty1 >. !max_y then max_y := ty1;
      cur_count := !cur_count + 3
    done;
    flush ();
    match !pieces with [] -> None | ps -> Some (Array.of_list (List.rev ps))

let subtract_ranges ~first ~count skips =
  if List.is_empty skips then [ (first, count) ]
  else
    let stop = first + count in
    let rec go cur acc = function
      | [] ->
          if stop - cur > 1 then List.rev ((cur, stop - cur) :: acc)
          else List.rev acc
      | (sf, sc) :: rest ->
          let s0 = max cur sf and s1 = min stop (sf + sc) in
          if s1 <= s0 then go cur acc rest
          else
            let acc = if s0 - cur > 1 then (cur, s0 - cur) :: acc else acc in
            go s1 acc rest
    in
    go first [] skips

let groups_by_key ?read_idx t (xy : Map_pack.float32s)
    (slices_by_key : offset_slice list option array option)
    (gs : Map_chunk.group array) =
  let m = t.manifest in
  let limit = Bigarray.Array1.dim xy / 2 in
  let groups = Array.make (Array.length m.classes * m.buckets) None in
  Array.iter
    (fun (g : Map_chunk.group) ->
      let min_x = ref infinity
      and min_y = ref infinity
      and max_x = ref neg_infinity
      and max_y = ref neg_infinity in
      if g.point_count > 1 then begin
        let lo = max 0 g.point_first
        and hi = min (g.point_first + g.point_count - 1) (limit - 1) in
        for i = lo to hi do
          let x = Bigarray.Array1.unsafe_get xy (2 * i) in
          if (not (Map_pack.is_break x)) && not (Float.is_nan x) then begin
            let y = Bigarray.Array1.unsafe_get xy ((2 * i) + 1) in
            if not (Float.is_nan y) then begin
              if x <. !min_x then min_x := x;
              if x >. !max_x then max_x := x;
              if y <. !min_y then min_y := y;
              if y >. !max_y then max_y := y
            end
          end
        done
      end;
      let key = (g.cls * m.buckets) + g.bucket in
      let offset_slices =
        match slices_by_key with Some a -> a.(key) | None -> None
      in
      let is_deck = g.cls >= 0 && t.bridge_deck_class.(g.cls) in
      let deck_tris =
        match (is_deck, read_idx) with
        | true, Some read_idx when g.index_count > 0 ->
            split_deck_tris ~read_xy:(Bigarray.Array1.get xy) ~read_idx
              ~first:g.index_first ~count:g.index_count
        | _ -> None
      in
      let deck_lines =
        if is_deck && g.point_count > 1 then
          split_deck_lines ~read:(Bigarray.Array1.get xy) ~first:g.point_first
            ~count:g.point_count
        else None
      in
      groups.(key) <-
        Some
          {
            point_first = g.point_first;
            point_count = g.point_count;
            index_first = g.index_first;
            index_count = g.index_count;
            min_x = !min_x;
            min_y = !min_y;
            max_x = !max_x;
            max_y = !max_y;
            route_ranges = [];
            offset_slices;
            deck_tris;
            deck_lines;
          })
    gs;
  groups

(* A marked route reuses the actual point ranges of its ways. Keep the
   route layer's own paint, visibility and z order. Adjacent ranges in one
   group share a distance shift and can be drawn in a single call. *)
let add_route t groups get flags key first count =
  (* A road group can cover much more of the chunk than its marked
     sections. Cull those sections using the actual drawn points. *)
  let min_x = ref infinity and min_y = ref infinity in
  let max_x = ref neg_infinity and max_y = ref neg_infinity in
  for i = first to first + count - 1 do
    let x = get (2 * i) in
    if not (Map_pack.is_break x) then begin
      let y = get ((2 * i) + 1) in
      if x <. !min_x then min_x := x;
      if x >. !max_x then max_x := x;
      if y <. !min_y then min_y := y;
      if y >. !max_y then max_y := y
    end
  done;
  let bounds =
    { Map_chunk.min_x = !min_x; min_y = !min_y; max_x = !max_x; max_y = !max_y }
  in
  let add dest =
    match dest with
    | None -> ()
    | Some dst ->
        let g =
          match groups.(dst) with
          | None ->
              {
                point_first = first;
                point_count = 0;
                index_first = 0;
                index_count = 0;
                min_x = infinity;
                min_y = infinity;
                max_x = neg_infinity;
                max_y = neg_infinity;
                offset_slices = None;
                route_ranges = [];
                deck_tris = None;
                deck_lines = None;
              }
          | Some g -> g
        in
        let route_ranges =
          match g.route_ranges with
          | r :: rest when r.source_key = key && r.start + r.count = first ->
              {
                r with
                count = r.count + count;
                bounds = Map_chunk.union r.bounds bounds;
              }
              :: rest
          | ranges ->
              { source_key = key; start = first; count; bounds } :: ranges
        in
        groups.(dst) <-
          Some
            {
              g with
              route_ranges;
              point_count = g.point_count + count;
              min_x = Float.min g.min_x bounds.min_x;
              min_y = Float.min g.min_y bounds.min_y;
              max_x = Float.max g.max_x bounds.max_x;
              max_y = Float.max g.max_y bounds.max_y;
            }
  in
  if flags land 1 <> 0 then add t.bike_key;
  if flags land 2 <> 0 then add t.hike_key

let run_mask (m : Map_manifest.t) (layers : Map_manifest.layer array)
    (runs : (int * int) array) has_elements (groups : group option array) =
  let n = Array.length runs in
  let mask = Array.make ((n + 29) / 30) 0 in
  for r = 0 to n - 1 do
    let first_layer, last = runs.(r) in
    let l = layers.(first_layer) in
    let present =
      match l.kind with
      | Triangles -> (
          if not has_elements then false
          else
            match groups.((l.cls * m.buckets) + l.bucket) with
            | Some gr -> gr.index_count > 0 && gr.min_x <=. gr.max_x
            | None -> false)
      | Segments ->
          let rec any j =
            if j > last then false
            else
              let lj = layers.(j) in
              match groups.((lj.cls * m.buckets) + lj.bucket) with
              | Some gr when gr.point_count > 1 && gr.min_x <=. gr.max_x -> true
              | _ -> any (j + 1)
          in
          any first_layer
    in
    if present then
      let w = r / 30 in
      mask.(w) <- mask.(w) lor (1 lsl (r mod 30))
  done;
  mask

let element_buffer t (a, wide) =
  let gl = t.gl in
  gl##bindVertexArray t.vao;
  let b = Gl.static_buffer gl gl##._ELEMENT_ARRAY_BUFFER_ a in
  gl##bindVertexArray_ Js.null;
  if wide then (b, gl##._UNSIGNED_INT_, 4) else (b, gl##._UNSIGNED_SHORT_, 2)

let no_shift = [||]

(* The distances along the lines of the groups with a dashed layer, from the chunk's
   points: a texture (as wide as the points'), the shift of each group, the points. *)
let distances t ~routes (xy : Map_pack.float32s)
    (groups : Map_chunk.group array) =
  let m = t.manifest in
  let dashed (g : Map_chunk.group) =
    let rec hiking i =
      i < g.feature_first + g.feature_count
      && (Map_chunk_v3.route_flags routes i land 2 <> 0 || hiking (i + 1))
    in
    g.point_count > 0
    && (t.dashed.((g.cls * m.buckets) + g.bucket)
       || (String.length routes > 0 && hiking g.feature_first))
  in
  let n =
    Array.fold_left
      (fun n g -> if dashed g then n + g.point_count else n)
      0 groups
  in
  if n = 0 then (None, no_shift, 0)
  else begin
    let t0 = now () in
    if Bigarray.Array1.dim t.dash_scratch < 2 * n then
      t.dash_scratch <-
        Bigarray.Array1.create Bigarray.float32 Bigarray.c_layout
          (max (2 * n) (2 * Bigarray.Array1.dim t.dash_scratch));
    let out = t.dash_scratch in
    let shift = Array.make (Array.length t.dashed) 0 and pos = ref 0 in
    Array.iter
      (fun (g : Map_chunk.group) ->
        if dashed g then begin
          Dash.arc_lengths xy ~first:g.point_first ~count:g.point_count out
            ~pos:!pos;
          shift.((g.cls * m.buckets) + g.bucket) <- !pos - g.point_first;
          pos := !pos + g.point_count
        end)
      groups;
    let width = Line_program.distances_width n in
    t.gl##activeTexture t.gl##._TEXTURE0;
    let tex =
      Line_program.texture_of_view t.gl ~width
        (Gl.typed_array Typed_array.Float32 out)
        n
    in
    t.dash_ms <- t.dash_ms +. (now () -. t0);
    t.dash_points <- t.dash_points + n;
    t.dash_bytes <- t.dash_bytes + Line_program.texture_bytes ~width ~points:n;
    (Some (tex, width), shift, n)
  end

(* The trees along the lines of trees of a chunk, in the frame. *)
let row_trees t ~cls ~origin_x ~origin_y xy ~first ~count =
  let code = t.row_codes.(cls) in
  if code >= 0 && count > 1 then begin
    let spacing =
      Tree_layer.spacing *. Tree_layer.ground t.manifest.frame origin_y
    in
    let a = Trees.along xy ~first ~count ~spacing in
    Array.init
      (Array.length a / 2 * 3)
      (fun i ->
        match i mod 3 with
        | 0 -> origin_x +. a.(i / 3 * 2)
        | 1 -> origin_y +. a.((i / 3 * 2) + 1)
        | _ -> float code)
  end
  else [||]

(* The lines of the hedges, copied: the points are only lent. *)
let hedge_lines t ~cls ~origin_x ~origin_y (xy : Map_pack.float32s) ~first
    ~count =
  if t.hedge_class.(cls) && count > 1 then begin
    let points =
      Bigarray.Array1.create Bigarray.float32 Bigarray.c_layout (2 * count)
    in
    for i = 0 to (2 * count) - 1 do
      points.{i} <- xy.{(2 * first) + i}
    done;
    [ { Tree_layer.origin_x; origin_y; points } ]
  end
  else []

let hedge_size l =
  List.fold_left
    (fun n (h : Tree_layer.hedge) -> n + (4 * Bigarray.Array1.dim h.points))
    0 l

(* The styles of the buildings: again after a change of theme, that makes new layers. *)
let restyle_tall t ex =
  let layers = t.manifest.layers in
  if not (match t.styled with Some l -> l == layers | None -> false) then begin
    t.styled <- Some layers;
    let m = t.manifest in
    let colours = Array.make (Array.length t.extents) None in
    let rank = ref 0 and last = ref (-1) in
    Array.iter
      (fun (l : Map_manifest.layer) ->
        let key = (l.cls * m.buckets) + l.bucket in
        if
          l.kind == Triangles && l.pass == Fill
          && Option.is_none l.paint.pattern
          && Option.is_some t.extents.(key)
        then begin
          if l.cls <> !last then incr rank;
          last := l.cls;
          colours.(key) <- Some (l.paint.colour, !rank)
        end)
      layers;
    let grey : Map_pack.colour = { r = 0.85; g = 0.82; b = 0.8; a = 1. } in
    let rows = ref [] in
    Array.iteri
      (fun key extent ->
        Option.iter
          (fun (foot, roof) ->
            let colour, rank = Option.value colours.(key) ~default:(grey, 0) in
            rows := (foot, roof, colour, rank) :: !rows)
          extent)
      t.extents;
    Extrude.set_styles ex (Array.of_list (List.rev !rows))
  end

(* What stands on what, for {!Bases}. *)
let part_kind t key =
  let cls = key / t.manifest.buckets in
  if not t.part_class.(cls) then Bases.Whole
  else
    match (t.slopes.(cls), t.extents.(key)) with
    | Some piece, _ ->
        if piece = Building_height.filling then Bases.Raised else Face
    | None, Some (base, _) when base >. 0. -> Raised
    | None, _ -> Standing

(* The runs of the buildings of a chunk: of flat roofs, and of the others. *)
(* [read ~first ~count]: the coordinates of these points of the chunk, by their place in
   it. *)
let tall_runs ?pre_rows ?pre_corners ?pre_bases t ~origin_y read
    (groups : group option array) =
  let m = t.manifest in
  let found = ref [] and points = ref 0 in
  if Option.is_some t.tall then
    Array.iteri
      (fun key g ->
        match g with
        | Some (g : group)
          when t.style_rows.(key) >= 0 && g.index_count > 0 && g.point_count > 0
          ->
            found := (key, g) :: !found;
            points := !points + g.point_count
        | _ -> ())
      groups;
  match List.rev !found with
  | [] -> None
  | found ->
      let rows =
        match pre_rows with
        | Some _ -> Bytes.empty
        | None -> Bytes.create (2 * !points)
      in
      let runs = ref [] and slopes = ref [] in
      let at = ref 0 and at_corner = ref 0 in
      List.iter
        (fun (key, (g : group)) ->
          if Option.is_none pre_rows then begin
            let row = t.style_rows.(key) in
            for i = !at to !at + g.point_count - 1 do
              Bytes.set_uint16_le rows (2 * i) row
            done
          end;
          let piece = t.slopes.(key / m.buckets) in
          let sloping = Option.is_some piece in
          let walls = not t.open_slopes.(key / m.buckets) in
          (match !runs with
          | run :: _
            when Bool.equal run.sloping sloping
                 && Bool.equal run.walls walls
                 && run.first + run.count = g.point_first
                 && run.index + run.indices = g.index_first ->
              run.count <- run.count + g.point_count;
              run.indices <- run.indices + g.index_count;
              run.parts <- g :: run.parts
          | _ ->
              runs :=
                {
                  sloping;
                  walls;
                  first = g.point_first;
                  count = g.point_count;
                  index = g.index_first;
                  indices = g.index_count;
                  row_shift = !at - g.point_first;
                  corner_shift = !at_corner - g.point_first;
                  parts = [ g ];
                }
                :: !runs);
          at := !at + g.point_count;
          match piece with
          | None -> ()
          | Some piece ->
              at_corner := !at_corner + g.point_count;
              if Option.is_none pre_corners then
                let base, top =
                  Option.value ~default:(0., 0.) t.slope_extents.(key)
                in
                slopes :=
                  {
                    Slopes.first = g.point_first;
                    count = g.point_count;
                    base;
                    top;
                    flat = piece = Building_height.filling;
                  }
                  :: !slopes)
        found;
      let corners =
        if !at_corner = 0 then None
        else
          match pre_corners with
          | Some (view, padded) ->
              Some (Extrude.corners_texture_of_view t.gl ~width view padded)
          | None -> (
              match List.rev !slopes with
              | [] -> None
              | l ->
                  let ground = 1. /. Tree_layer.ground m.frame origin_y in
                  Some
                    (Extrude.corners_texture t.gl ~width
                       (let first =
                          List.fold_left
                            (fun i (g : Slopes.group) -> min i g.first)
                            max_int l
                        and last =
                          List.fold_left
                            (fun i (g : Slopes.group) ->
                              max i (g.first + g.count))
                            0 l
                        in
                        let get = read ~first ~count:(last - first) in
                        Slopes.corners ~get ~ground l)))
      in
      let rows_tex =
        match pre_rows with
        | Some (view, padded) ->
            Extrude.rows_texture_of_view t.gl ~width view padded
        | None -> Extrude.rows_texture t.gl ~width rows
      in
      let bases =
        match pre_bases with
        | Some (view, padded) ->
            Extrude.bases_texture_of_view t.gl ~width view padded
        | None ->
            let first =
              List.fold_left
                (fun i (_, (g : group)) -> min i g.point_first)
                max_int found
            and last =
              List.fold_left
                (fun i (_, (g : group)) ->
                  max i (g.point_first + g.point_count))
                0 found
            in
            Extrude.bases_texture t.gl ~width
              (Bases.places
                 ~get:(read ~first ~count:(last - first))
                 (List.map
                    (fun (key, (g : group)) ->
                      {
                        Bases.first = g.point_first;
                        count = g.point_count;
                        kind = part_kind t key;
                      })
                    found))
      in
      let edge f pick =
        List.fold_left
          (fun v (_, g) -> f v (pick g))
          (pick (snd (List.hd found)))
          found
      in
      let max_height =
        List.fold_left
          (fun h (key, _) ->
            match t.extents.(key) with
            | Some (_, roof) ->
                let top =
                  if roof >. 60. then 60. +. ((roof -. 60.) /. 0.4) else roof
                in
                Float.max h top
            | None -> h)
          0. found
      in
      Some
        {
          runs =
            List.rev_map
              (fun run ->
                run.parts <- List.rev run.parts;
                run)
              !runs;
          rows = rows_tex;
          corners;
          bases;
          x0 = edge Float.min (fun (g : group) -> g.min_x);
          y0 = edge Float.min (fun (g : group) -> g.min_y);
          x1 = edge Float.max (fun (g : group) -> g.max_x);
          y1 = edge Float.max (fun (g : group) -> g.max_y);
          max_height;
          size = (6 * !points) + (4 * !at_corner);
          ground_stamp = -1;
          ground_low = 0.;
          ground_high = 0.;
        }

let make ?read_idx t ~index ~tier ~origin_x ~origin_y ~texture ~points ~elements
    ~indices ~xy ~routes ~feat_point groups =
  let distances, dist_shift, dist_points = distances t ~routes xy groups in
  let offset_tex, offset_points, slices_by_key = offset_rings t xy groups in
  if t.check_uploads then begin
    let t0 = now () in
    Gl.check t.gl "uploading a chunk";
    t.last_check_ms <- now () -. t0
  end
  else t.last_check_ms <- 0.;
  let groups_arr = groups_by_key ?read_idx t xy slices_by_key groups in
  if String.length routes > 0 then
    Array.iter
      (fun (g : Map_chunk.group) ->
        let key = (g.cls * t.manifest.buckets) + g.bucket in
        let last = g.feature_first + g.feature_count - 1 in
        for i = g.feature_first to last do
          let flags = Map_chunk_v3.route_flags routes i in
          if flags <> 0 then begin
            let first = Int32.to_int feat_point.{i} in
            let stop =
              if i = last then g.point_first + g.point_count
              else Int32.to_int feat_point.{i + 1}
            in
            add_route t groups_arr (Bigarray.Array1.get xy) flags key first
              (stop - first)
          end
        done)
      groups;
  let tall_runs =
    tall_runs t ~origin_y
      (fun ~first:_ ~count:_ -> Bigarray.Array1.get xy)
      groups_arr
  in
  let has_elements = Option.is_some elements in
  let layered_mask =
    run_mask t.manifest t.manifest.layers t.layered_runs has_elements groups_arr
  and flat_mask =
    run_mask t.manifest t.flat_layers t.flat_runs has_elements groups_arr
  in
  {
    index;
    tier;
    origin_x;
    origin_y;
    texture;
    width;
    elements;
    groups = groups_arr;
    roads = [];
    row_trees =
      Array.concat
        (List.map
           (fun (g : Map_chunk.group) ->
             row_trees t ~cls:g.cls ~origin_x ~origin_y xy ~first:g.point_first
               ~count:g.point_count)
           (Array.to_list groups));
    freed = false;
    hedges =
      List.concat_map
        (fun (g : Map_chunk.group) ->
          hedge_lines t ~cls:g.cls ~origin_x ~origin_y xy ~first:g.point_first
            ~count:g.point_count)
        (Array.to_list groups);
    bridges =
      List.concat_map
        (fun (g : Map_chunk.group) ->
          let lvl = Map_manifest.level g.bucket in
          if
            lvl > 0 && g.index_count = 0 && g.cls >= 0 && t.bridge_class.(g.cls)
          then
            Bridge_layer.extract ~cls:g.cls ~bucket:g.bucket ~level:lvl
              ~origin_x ~origin_y ~read:(Bigarray.Array1.get xy)
              ~first:g.point_first ~count:g.point_count
          else [])
        (Array.to_list groups);
    cables =
      List.concat_map
        (fun (g : Map_chunk.group) ->
          if g.index_count = 0 && g.cls >= 0 then
            if t.aerialway_class.(g.cls) then
              Cable_layer.extract ~kind:Aerialway ~origin_x ~origin_y
                ~read:(Bigarray.Array1.get xy) ~first:g.point_first
                ~count:g.point_count
            else if t.power_line_class.(g.cls) then
              Cable_layer.extract ~kind:Power_line ~origin_x ~origin_y
                ~read:(Bigarray.Array1.get xy) ~first:g.point_first
                ~count:g.point_count
            else []
          else [])
        (Array.to_list groups);
    tunnels =
      List.concat_map
        (fun (g : Map_chunk.group) ->
          if g.index_count = 0 && g.cls >= 0 then
            match t.tunnel_kind.(g.cls) with
            | Some kind ->
                Tunnel_layer.extract ~kind ~origin_x ~origin_y
                  ~read:(Bigarray.Array1.get xy) ~first:g.point_first
                  ~count:g.point_count
            | None -> []
          else [])
        (Array.to_list groups);
    road_ends =
      (if t.manifest.tiers.(tier).max_zoom >. Tunnel_layer.from_zoom then begin
         let b = Tunnel_layer.make_end_buf () in
         Array.iter
           (fun (g : Map_chunk.group) ->
             if g.index_count = 0 && g.cls >= 0 && t.portal_road_class.(g.cls)
             then
               Tunnel_layer.add_ends b ~origin_x ~origin_y
                 ~read:(Bigarray.Array1.get xy) ~first:g.point_first
                 ~count:g.point_count)
           groups;
         Tunnel_layer.finish_ends b
       end
       else [||]);
    rail_ends =
      (if t.manifest.tiers.(tier).max_zoom >. Tunnel_layer.from_zoom then begin
         let b = Tunnel_layer.make_end_buf () in
         Array.iter
           (fun (g : Map_chunk.group) ->
             if g.index_count = 0 && g.cls >= 0 && t.portal_rail_class.(g.cls)
             then
               Tunnel_layer.add_ends b ~origin_x ~origin_y
                 ~read:(Bigarray.Array1.get xy) ~first:g.point_first
                 ~count:g.point_count)
           groups;
         Tunnel_layer.finish_ends b
       end
       else [||]);
    water_ends =
      (if t.manifest.tiers.(tier).max_zoom >. Tunnel_layer.from_zoom then begin
         let b = Tunnel_layer.make_end_buf () in
         Array.iter
           (fun (g : Map_chunk.group) ->
             if g.index_count = 0 && g.cls >= 0 && t.portal_water_class.(g.cls)
             then
               Tunnel_layer.add_ends b ~origin_x ~origin_y
                 ~read:(Bigarray.Array1.get xy) ~first:g.point_first
                 ~count:g.point_count)
           groups;
         Tunnel_layer.finish_ends b
       end
       else [||]);
    path_ends =
      (if t.manifest.tiers.(tier).max_zoom >. Tunnel_layer.from_zoom then begin
         let b = Tunnel_layer.make_end_buf () in
         Array.iter
           (fun (g : Map_chunk.group) ->
             if g.index_count = 0 && g.cls >= 0 && t.portal_path_class.(g.cls)
             then
               Tunnel_layer.add_ends b ~origin_x ~origin_y
                 ~read:(Bigarray.Array1.get xy) ~first:g.point_first
                 ~count:g.point_count)
           groups;
         Tunnel_layer.finish_ends b
       end
       else [||]);
    layered_mask;
    flat_mask;
    distances;
    dist_shift;
    offset_tex;
    tall_runs;
    bytes =
      ((match tall_runs with Some r -> r.size | None -> 0)
      + Line_program.texture_bytes ~width ~points
      + (match distances with
        | Some (_, width) ->
            Line_program.texture_bytes ~width ~points:dist_points
        | None -> 0)
      + (match offset_tex with
        | Some (_, owidth) ->
            Line_program.texture_bytes ~width:owidth ~points:offset_points
        | None -> 0)
      + match elements with Some (_, _, s) -> s * indices | None -> 0);
  }

let upload ?(routes = "") ?raw t ~index (c : Map_chunk.t) =
  let gl = t.gl in
  let n = Map_chunk.points c in
  let texture = Line_program.texture gl ~width c.points in
  (* The coded triangles: decoded to an index buffer here, straight into a typed array
     (or into bytes, then copied: [decoder=bytes], to compare), or by the Rust decoder
     from the chunk's bytes as fetched. *)
  t.last_decode_ms <- 0.;
  let elements, read_idx =
    if Map_chunk.triangle_count c = 0 then (None, None)
    else begin
      let t0 = now () in
      let ((view, wide) as a) =
        match (t.decoder, raw) with
        | Direct, _ | Wasm _, None -> (
            match Tri_codec.decode c with
            | U16 a ->
                ( (Gl.typed_array Typed_array.Int16_unsigned a
                    :> Typed_array.arrayBufferView Js.t),
                  false )
            | U32 a ->
                ( (Gl.typed_array Typed_array.Int32_signed a
                    :> Typed_array.arrayBufferView Js.t),
                  true ))
        | Via_bytes, _ ->
            let b = Tri_codec.decode_bytes c in
            ( (Typed_array.Bytes.to_uint8Array b
                :> Typed_array.arrayBufferView Js.t),
              n > Map_chunk.max_u16_points )
        | Wasm w, Some (buf, pos, len) ->
            let features =
              Array.fold_left
                (fun n (g : Map_chunk.group) -> n + g.feature_count)
                0 c.groups
            in
            Tri_wasm.decode w buf ~pos ~len ~points:n ~features
              ~indices:(3 * Map_chunk.triangle_count c)
      in
      t.last_decode_ms <- now () -. t0;
      let read_idx =
        match t.decoder with
        | Via_bytes -> None
        | Direct | Wasm _ -> Some (idx_reader view ~wide)
      in
      (Some (element_buffer t a), read_idx)
    end
  in
  make ?read_idx t ~index ~tier:c.tier ~origin_x:c.origin_x ~origin_y:c.origin_y
    ~texture ~points:n ~elements
    ~indices:(3 * Map_chunk.triangle_count c)
    ~xy:c.points ~routes ~feat_point:c.feat_point c.groups

let wasm t =
  match t.decoder with Wasm w -> Some w | Direct | Via_bytes -> None

let smooth_tier t =
  match (t.smoothing, t.decoder) with
  | Some s, Wasm _ -> Some s.smooth_tier
  | _ -> None

let masks t = (t.manifest.buckets, t.dashed, t.has_offset, t.smoothing)

let tall_config t =
  match t.tall with
  | None -> None
  | Some _ ->
      let slope_kind =
        Array.map
          (function
            | None -> 0
            | Some piece -> if piece = Building_height.filling then 2 else 1)
          t.slopes
      in
      let n = Array.length t.slope_extents in
      let slope_base = Array.make n 0. and slope_top = Array.make n 0. in
      for i = 0 to n - 1 do
        match t.slope_extents.(i) with
        | Some (b, top) ->
            slope_base.(i) <- b;
            slope_top.(i) <- top
        | None -> ()
      done;
      let part_kind =
        Array.init n (fun key ->
            match part_kind t key with
            | Whole -> 0
            | Standing -> 1
            | Raised -> 2
            | Face -> 3)
      in
      Some
        ( t.manifest.frame.origin_y,
          t.style_rows,
          slope_kind,
          slope_base,
          slope_top,
          part_kind )

let upload_v3_decoded t ~index (d : Tri_wasm.decoded) =
  let m = t.manifest in
  (* Validate and unpack group metadata first so a malformed group never leaks GL objects. *)
  let nclasses = Array.length m.classes and nbuckets = m.buckets in
  let nkeys = nclasses * nbuckets in
  let groups_arr = Array.make nkeys None in
  let has_dist = Option.is_some d.distances in
  let dist_shift = if has_dist then Array.make nkeys min_int else no_shift in
  let get_i32 a i =
    int_of_float (Js.float_of_number (Typed_array.unsafe_get a i))
  in
  let get_f32 a i = Js.float_of_number (Typed_array.unsafe_get a i) in
  let roads = ref []
  and road_bytes = ref 0
  and rows = ref []
  and hedges = ref []
  and bridges = ref []
  and cables = ref []
  and tunnels = ref [] in
  let track_portals = m.tiers.(d.tier).max_zoom >. Tunnel_layer.from_zoom in
  let road_end_buf = Tunnel_layer.make_end_buf () in
  let rail_end_buf = Tunnel_layer.make_end_buf () in
  let water_end_buf = Tunnel_layer.make_end_buf () in
  let path_end_buf = Tunnel_layer.make_end_buf () in
  let xy = Bigarray.array1_of_genarray (Typed_array.to_genarray d.points) in
  let read_idx =
    if d.index_count > 0 then Some (idx_reader d.indices ~wide:d.wide) else None
  in
  for k = 0 to d.group_count - 1 do
    let o = 9 * k in
    let cls = get_i32 d.groups o
    and bucket = get_i32 d.groups (o + 1)
    and point_first = get_i32 d.groups (o + 3)
    and point_count = get_i32 d.groups (o + 4)
    and index_first = get_i32 d.groups (o + 5)
    and index_count = get_i32 d.groups (o + 6) in
    if cls < 0 || cls >= nclasses || bucket < 0 || bucket >= nbuckets then
      raise
        (Container.Format_error
           (Printf.sprintf "chunk group (%d, %d) out of manifest range" cls
              bucket));
    (* The decoder memory/worker buffer is reused after upload. Retain
       only routable groups, and charge them against the chunk cache. *)
    let source_first = get_i32 d.source_ranges (2 * k) in
    if t.road_classes.(cls) && point_first <> source_first then begin
      let source_count = get_i32 d.source_ranges ((2 * k) + 1) in
      match
        Route_alignment.roads xy ~source_first ~source_count ~first:point_first
          ~count:point_count
      with
      | None -> ()
      | Some r ->
          roads := r :: !roads;
          road_bytes := !road_bytes + Route_alignment.bytes r
    end;
    if t.row_codes.(cls) >= 0 then
      rows :=
        row_trees t ~cls ~origin_x:d.origin_x ~origin_y:d.origin_y xy
          ~first:point_first ~count:point_count
        :: !rows;
    if t.hedge_class.(cls) then
      hedges :=
        hedge_lines t ~cls ~origin_x:d.origin_x ~origin_y:d.origin_y xy
          ~first:point_first ~count:point_count
        @ !hedges;
    let br_lvl = Map_manifest.level bucket in
    if br_lvl > 0 && index_count = 0 && t.bridge_class.(cls) then
      bridges :=
        Bridge_layer.extract ~cls ~bucket ~level:br_lvl ~origin_x:d.origin_x
          ~origin_y:d.origin_y ~read:(Bigarray.Array1.get xy) ~first:point_first
          ~count:point_count
        @ !bridges;
    if index_count = 0 then
      begin if t.aerialway_class.(cls) then
        cables :=
          Cable_layer.extract ~kind:Aerialway ~origin_x:d.origin_x
            ~origin_y:d.origin_y ~read:(Bigarray.Array1.get xy)
            ~first:point_first ~count:point_count
          @ !cables
      else if t.power_line_class.(cls) then
        cables :=
          Cable_layer.extract ~kind:Power_line ~origin_x:d.origin_x
            ~origin_y:d.origin_y ~read:(Bigarray.Array1.get xy)
            ~first:point_first ~count:point_count
          @ !cables
      else
        match t.tunnel_kind.(cls) with
        | Some kind ->
            tunnels :=
              Tunnel_layer.extract ~kind ~origin_x:d.origin_x
                ~origin_y:d.origin_y ~read:(Bigarray.Array1.get xy)
                ~first:point_first ~count:point_count
              @ !tunnels
        | None ->
            if track_portals then
              begin if t.portal_road_class.(cls) then
                Tunnel_layer.add_ends road_end_buf ~origin_x:d.origin_x
                  ~origin_y:d.origin_y ~read:(Bigarray.Array1.get xy)
                  ~first:point_first ~count:point_count
              else if t.portal_rail_class.(cls) then
                Tunnel_layer.add_ends rail_end_buf ~origin_x:d.origin_x
                  ~origin_y:d.origin_y ~read:(Bigarray.Array1.get xy)
                  ~first:point_first ~count:point_count
              else if t.portal_water_class.(cls) then
                Tunnel_layer.add_ends water_end_buf ~origin_x:d.origin_x
                  ~origin_y:d.origin_y ~read:(Bigarray.Array1.get xy)
                  ~first:point_first ~count:point_count
              else if t.portal_path_class.(cls) then
                Tunnel_layer.add_ends path_end_buf ~origin_x:d.origin_x
                  ~origin_y:d.origin_y ~read:(Bigarray.Array1.get xy)
                  ~first:point_first ~count:point_count
              end
      end;
    let key = (cls * nbuckets) + bucket in
    if has_dist then begin
      let sf =
        Js.float_of_number (Typed_array.unsafe_get d.group_dist_shifts k)
      in
      if sf >. -2147483647. then dist_shift.(key) <- int_of_float sf
    end;
    let offset_slices =
      let sc = get_i32 d.group_offset_ranges ((2 * k) + 1) in
      if sc = 0 then None
      else
        match d.offset_slices with
        | None -> None
        | Some sa ->
            let s0 = get_i32 d.group_offset_ranges (2 * k) in
            Some
              (List.init sc (fun j ->
                   let p = 4 * (s0 + j) in
                   {
                     s_wrapped = get_i32 sa p <> 0;
                     s_first = get_i32 sa (p + 1);
                     s_count = get_i32 sa (p + 2);
                     s_orig_first = get_i32 sa (p + 3);
                   }))
    in
    let bo = 4 * k in
    let is_deck = t.bridge_deck_class.(cls) in
    let deck_tris =
      match (is_deck, read_idx) with
      | true, Some read_idx when index_count > 0 ->
          split_deck_tris ~read_xy:(Bigarray.Array1.get xy) ~read_idx
            ~first:index_first ~count:index_count
      | _ -> None
    in
    let deck_lines =
      if is_deck && point_count > 1 then
        split_deck_lines ~read:(Bigarray.Array1.get xy) ~first:point_first
          ~count:point_count
      else None
    in
    groups_arr.(key) <-
      Some
        {
          point_first;
          point_count;
          index_first;
          index_count;
          min_x = get_f32 d.group_boxes bo;
          min_y = get_f32 d.group_boxes (bo + 1);
          max_x = get_f32 d.group_boxes (bo + 2);
          max_y = get_f32 d.group_boxes (bo + 3);
          route_ranges = [];
          offset_slices;
          deck_tris;
          deck_lines;
        }
  done;
  for i = 0 to (d.route_ranges##.length / 4) - 1 do
    let at = i * 4 in
    let g = 9 * get_i32 d.route_ranges (at + 1) in
    let key = (get_i32 d.groups g * nbuckets) + get_i32 d.groups (g + 1) in
    add_route t groups_arr
      (fun j -> xy.{j})
      (get_i32 d.route_ranges at)
      key
      (get_i32 d.route_ranges (at + 2))
      (get_i32 d.route_ranges (at + 3))
  done;
  (* Upload all textures and index buffer straight from Wasm memory (row-padded
     for a single texSubImage2D call per texture). *)
  t.gl##activeTexture t.gl##._TEXTURE0;
  let texture =
    Line_program.texture_of_view t.gl ~width d.points d.padded_points
  in
  let elements =
    if d.index_count = 0 then None
    else Some (element_buffer t (d.indices, d.wide))
  in
  let distances, dist_points =
    match d.distances with
    | None -> (None, 0)
    | Some (view, dist_count, padded) ->
        let dwidth = min width (Line_program.distances_width dist_count) in
        t.gl##activeTexture t.gl##._TEXTURE0;
        let tex = Line_program.texture_of_view t.gl ~width:dwidth view padded in
        t.dash_points <- t.dash_points + dist_count;
        t.dash_bytes <-
          t.dash_bytes
          + Line_program.texture_bytes ~width:dwidth ~points:dist_count;
        (Some (tex, dwidth), dist_count)
  in
  let offset_tex, offset_points =
    match d.offset_points with
    | None -> (None, 0)
    | Some (view, off_count, padded) ->
        let owidth = min width (Line_program.distances_width off_count) in
        t.gl##activeTexture t.gl##._TEXTURE0;
        let tex = Line_program.texture_of_view t.gl ~width:owidth view padded in
        (Some (tex, owidth), off_count)
  in
  if t.check_uploads then begin
    let t0 = now () in
    Gl.check t.gl "uploading a chunk";
    t.last_check_ms <- now () -. t0
  end
  else t.last_check_ms <- 0.;
  let tall_runs =
    (* Copied at once: reading each number from the typed array is slow. *)
    let read ~first ~count =
      let bytes =
        Typed_array.Bytes.of_uint8Array
          (new%js Typed_array.uint8Array_inBuffer
             d.points##.buffer
             (d.points##.byteOffset + (8 * first))
             (8 * count))
      in
      fun i ->
        Int32.float_of_bits (Bytes.get_int32_le bytes (4 * (i - (2 * first))))
    in
    tall_runs ?pre_rows:d.tall_rows ?pre_corners:d.slope_corners
      ?pre_bases:d.building_bases t ~origin_y:d.origin_y read groups_arr
  in
  let has_elements = Option.is_some elements in
  let layered_mask = run_mask m m.layers t.layered_runs has_elements groups_arr
  and flat_mask =
    run_mask m t.flat_layers t.flat_runs has_elements groups_arr
  in
  let chunk =
    {
      index;
      tier = d.tier;
      origin_x = d.origin_x;
      origin_y = d.origin_y;
      texture;
      width;
      elements;
      groups = groups_arr;
      layered_mask;
      flat_mask;
      distances;
      dist_shift;
      offset_tex;
      tall_runs;
      roads = !roads;
      row_trees = Array.concat !rows;
      hedges = !hedges;
      freed = false;
      bridges = !bridges;
      cables = !cables;
      tunnels = !tunnels;
      road_ends = Tunnel_layer.finish_ends road_end_buf;
      rail_ends = Tunnel_layer.finish_ends rail_end_buf;
      water_ends = Tunnel_layer.finish_ends water_end_buf;
      path_ends = Tunnel_layer.finish_ends path_end_buf;
      bytes =
        (!road_bytes + hedge_size !hedges
        + (match tall_runs with Some r -> r.size | None -> 0)
        + Line_program.texture_bytes ~width ~points:d.point_count
        + (match distances with
          | Some (_, dw) ->
              Line_program.texture_bytes ~width:dw ~points:dist_points
          | None -> 0)
        + (match offset_tex with
          | Some (_, ow) ->
              Line_program.texture_bytes ~width:ow ~points:offset_points
          | None -> 0)
        + match elements with Some (_, _, s) -> s * d.index_count | None -> 0);
    }
  in
  (chunk, d.index_count / 3)

let upload_v3 t w ~index ~expected_points ~expected_features buf ~pos ~len =
  let m = t.manifest in
  Tri_wasm.set_masks w ~owner:t.id ~buckets:m.buckets ~dashed:t.dashed
    ~has_offset:t.has_offset ~smoothing:t.smoothing;
  let t0 = now () in
  let d =
    Tri_wasm.decode_v3 w buf ~pos ~len ~points:expected_points
      ~features:expected_features
  in
  t.last_decode_ms <- now () -. t0;
  upload_v3_decoded t ~index d

let free t c =
  c.freed <- true;
  let gl = t.gl in
  gl##deleteTexture c.texture;
  Option.iter (fun (d, _) -> gl##deleteTexture d) c.distances;
  Option.iter (fun (o, _) -> gl##deleteTexture o) c.offset_tex;
  Option.iter
    (fun r ->
      gl##deleteTexture r.rows;
      gl##deleteTexture r.bases;
      Option.iter (fun x -> gl##deleteTexture x) r.corners)
    c.tall_runs;
  Option.iter (fun (b, _, _) -> gl##deleteBuffer b) c.elements

(* ---- Drawing ---- *)

(* The least width of a road (CSS pixels) whose one-way arrows are drawn: the head, 1
   narrower than the road, is then at least 4 wide at device pixel ratios under 2,
   twice and a half the shaft's 1.6 (on a road of 4.1 pixels, minor roads at zoom 16, a
   head of 3.1 read as a dash at dpr 1); at least 3 wide from 2 (8 device pixels at
   2.625: an arrow). 3.5 until December 17, 2026, when the head was 1.5 wider than the
   road. *)
let arrow_min_px ~dpr = if dpr >=. 2. then 4. else 5.
let cov_white : Map_pack.colour = { r = 1.; g = 1.; b = 1.; a = 1. }

let ensure_cov t i bw bh =
  match t.cov_targets.(i) with
  (* A larger one does: the pictures of the tilted view are of two sizes. *)
  | Some ct when ct.w >= bw && ct.h >= bh -> Some ct
  | prev ->
      let gl = t.gl in
      let fbo =
        match prev with
        | Some ct ->
            gl##deleteTexture ct.tex;
            ct.fbo
        | None -> gl##createFramebuffer
      in
      let tex = gl##createTexture in
      gl##activeTexture gl##._TEXTURE0;
      gl##bindTexture gl##._TEXTURE_2D_ tex;
      gl##texParameteri gl##._TEXTURE_2D_ gl##._TEXTURE_MIN_FILTER_
        gl##._NEAREST;
      gl##texParameteri gl##._TEXTURE_2D_ gl##._TEXTURE_MAG_FILTER_
        gl##._NEAREST;
      gl##texParameteri gl##._TEXTURE_2D_ gl##._TEXTURE_WRAP_S_
        gl##._CLAMP_TO_EDGE_;
      gl##texParameteri gl##._TEXTURE_2D_ gl##._TEXTURE_WRAP_T_
        gl##._CLAMP_TO_EDGE_;
      gl##texStorage2D gl##._TEXTURE_2D_ 1 gl##._RGBA8_ bw bh;
      gl##bindFramebuffer gl##._FRAMEBUFFER fbo;
      gl##framebufferTexture2D gl##._FRAMEBUFFER gl##._COLOR_ATTACHMENT0_
        gl##._TEXTURE_2D_ tex 0;
      let ok =
        if t.cov_checked then true
        else
          let complete =
            gl##checkFramebufferStatus gl##._FRAMEBUFFER
            == gl##._FRAMEBUFFER_COMPLETE_
          in
          if complete then t.cov_checked <- true;
          complete
      in
      gl##bindTexture_ gl##._TEXTURE_2D_ Js.null;
      gl##bindFramebuffer_ gl##._FRAMEBUFFER Js.null;
      if ok then begin
        let ct = { fbo; tex; w = bw; h = bh } in
        t.cov_targets.(i) <- Some ct;
        Some ct
      end
      else begin
        gl##deleteTexture tex;
        gl##deleteFramebuffer fbo;
        t.cov_targets.(i) <- None;
        None
      end

(* They are as large as the screen: not kept when no layer has faded for a while. *)
let rest_cov t ~used =
  if used then t.cov_idle <- 0
  else begin
    t.cov_idle <- t.cov_idle + 1;
    if t.cov_idle = 600 then
      Array.iteri
        (fun i ct ->
          Option.iter
            (fun ct ->
              t.gl##deleteTexture ct.tex;
              t.gl##deleteFramebuffer ct.fbo;
              t.cov_targets.(i) <- None)
            ct)
        t.cov_targets
  end

(* Strength at z10 through z15. Ease between stops independently of the
   crossfade between world-anchored paper grain scales. *)
let woodland_rock_water = [| 0.; 0.1; 0.3; 0.6; 0.85; 1. |]
let scree_shingle = [| 0.; 0.; 0.1; 0.3; 0.65; 1. |]

let terrain_strength stops zoom =
  let z = Float.max 0. (Float.min 5. (zoom -. 10.)) in
  let i = min 4 (int_of_float z) in
  let t = z -. float i in
  stops.(i) +. ((stops.(i + 1) -. stops.(i)) *. t *. t *. (3. -. (2. *. t)))

let texture_strength ~zoom =
  ( terrain_strength woodland_rock_water zoom,
    terrain_strength scree_shingle zoom )

type stage = All | Ground | Kinds | Kinds_water | Raised of Perspective.t

type ground_job = {
  step : budget_calls:int -> budget_ms:float -> (Renderer.stats * bool) option;
}

let step_ground job ~budget_calls ~budget_ms = job.step ~budget_calls ~budget_ms

let bridge_style_table t (cam : Camera.t) =
  let m = t.manifest in
  let is_rail_cls cls =
    cls >= 0 && cls < Array.length t.rail_class && t.rail_class.(cls)
  in
  let table =
    lazy
      (let nkeys = Array.length m.classes * m.buckets in
       let inline_col = Array.make nkeys None
       and casing_col = Array.make nkeys None
       and max_w = Array.make nkeys 0. in
       let layers = m.layers in
       for i = 0 to Array.length layers - 1 do
         let l = layers.(i) in
         if
           l.kind == Segments
           && level m l > 0
           && Option.is_none l.paint.offset
           && l.pass != Arrows
           && cam.zoom >=. l.paint.min_zoom
           && l.paint.colour.a >. 0.
         then begin
           let key = (l.cls * m.buckets) + l.bucket in
           let w_px = Appear.width_px t.appear m.frame l ~zoom:cam.zoom in
           if w_px >. max_w.(key) then max_w.(key) <- w_px;
           if l.pass == Inline then inline_col.(key) <- Some l.paint.colour
           else if l.pass == Casing then casing_col.(key) <- Some l.paint.colour
         end
       done;
       let inv_ppu = 1. /. Camera.pixels_per_unit cam in
       fun ~cls ~bucket ->
         let key = (cls * m.buckets) + bucket in
         let w_px = max_w.(key) in
         if w_px <=. 0. then None
         else
           match (inline_col.(key), casing_col.(key)) with
           | Some inline, casing_opt ->
               let casing =
                 match casing_opt with
                 | Some c -> c
                 | None ->
                     {
                       inline with
                       r = inline.r *. 0.72;
                       g = inline.g *. 0.72;
                       b = inline.b *. 0.72;
                     }
               in
               Some
                 {
                   Bridge_layer.width_merc = w_px *. inv_ppu;
                   inline;
                   casing;
                   is_rail = is_rail_cls cls;
                 }
           | None, _ -> None)
  in
  fun ~cls ~bucket -> (Lazy.force table) ~cls ~bucket

let bridge_chunks passes =
  List.concat_map
    (List.filter_map (fun (c : chunk) ->
         if List.is_empty c.bridges then None else Some (c.index, c.bridges)))
    passes

(* The key of a group's ranges for Bridge_layer. *)
let bridge_key (m : Map_manifest.t) key =
  ((key / m.buckets) lsl 16) lor (key mod m.buckets)

(* The marked routes shown, for the decks of the bridges lifted, and which they are. *)
let bridge_routes t (cam : Camera.t) passes =
  let m = t.manifest in
  let find key =
    Option.bind key (fun key ->
        Array.find_opt
          (fun (l : Map_manifest.layer) ->
            l.kind == Segments && (l.cls * m.buckets) + l.bucket = key)
          m.layers)
  in
  (* Asked for at every frame: found once for each style. *)
  let bike, hike =
    match t.route_layers with
    | Some (layers, bike, hike) when layers == m.layers -> (bike, hike)
    | _ ->
        let bike = find t.bike_key and hike = find t.hike_key in
        t.route_layers <- Some (m.layers, bike, hike);
        (bike, hike)
  in
  let shown layer =
    Option.bind layer (fun (l : Map_manifest.layer) ->
        if cam.zoom >=. l.paint.min_zoom && l.paint.colour.a >. 0. then
          let w = Appear.width_px t.appear m.frame l ~zoom:cam.zoom in
          Some
            ( (l.cls * m.buckets) + l.bucket,
              (l.paint.colour, w /. Camera.pixels_per_unit cam) )
        else None)
  in
  let bike = shown bike and hike = shown hike in
  let which =
    (if Option.is_some bike then 1 else 0)
    + if Option.is_some hike then 2 else 0
  in
  let routes ~chunk (sp : Bridge_layer.span) =
    if which = 0 then []
    else
      let key = (sp.cls * m.buckets) + sp.bucket in
      match
        List.find_map
          (List.find_opt (fun (c : chunk) -> c.index = chunk))
          passes
      with
      | None -> []
      | Some c ->
          List.filter_map
            (fun r ->
              Option.bind r (fun (route, style) ->
                  Option.bind c.groups.(route) (fun gr ->
                      if
                        List.exists
                          (fun r ->
                            r.source_key = key && sp.pt_first >= r.start
                            && sp.pt_first < r.start + r.count)
                          gr.route_ranges
                      then Some style
                      else None)))
            [ bike; hike ]
  in
  (routes, which)

let prepare_bridges ?(fast = false) t (cam : Camera.t) ~h0 ~ground ~ground_stamp
    passes =
  if t.layering && cam.zoom >=. Bridge_layer.from_zoom then
    let routes, routes_shown = bridge_routes t cam passes in
    Bridge_layer.prepare ~fast t.bridges cam ~theme:t.theme ~h0 ~ground
      ~ground_stamp ~style:(bridge_style_table t cam) ~routes ~routes_shown
      ~chunks:(bridge_chunks passes)
  else
    Bridge_layer.prepare ~fast t.bridges cam ~theme:t.theme ~h0 ~ground
      ~ground_stamp
      ~style:(fun ~cls:_ ~bucket:_ -> None)
      ~routes:(fun ~chunk:_ _ -> [])
      ~routes_shown:0 ~chunks:[]

let draw_core ?labels ?relief ?sides ?fbo ?size ?(stage = All) ?ground
    ?ground_nan ?(ground_stamp = -1) ?tunnel_context
    ?cover:(cables_cover = [||]) ?(h0 = 0.) ?view_zoom ?(lod_bias = 0.)
    ?(distant = false) ?(fast = false)
    ?(on_job : (int * float * (ground_job -> unit)) option) t (cam : Camera.t)
    passes =
  let raised_only = match stage with Raised _ -> true | _ -> false in
  let kinds = stage == Kinds || stage == Kinds_water in
  let kinds_water = stage == Kinds_water in
  let gl = t.gl and m = t.manifest in
  let bw, bh =
    match size with
    | Some (w, h) -> (max 1 w, max 1 h)
    | None ->
        let bw = gl##.drawingBufferWidth and bh = gl##.drawingBufferHeight in
        if kinds then (max 1 (bw / 2), max 1 (bh / 2)) else (bw, bh)
  in
  let w = float bw and h = float bh in
  let bind_target () =
    match fbo with
    | Some f -> gl##bindFramebuffer gl##._FRAMEBUFFER f
    | None -> gl##bindFramebuffer_ gl##._FRAMEBUFFER Js.null
  in
  let bind_sides () =
    Option.iter
      (fun (s : sides) ->
        gl##activeTexture (gl##._TEXTURE0 + sides_unit);
        gl##bindTexture gl##._TEXTURE_2D_ s.slopes;
        gl##activeTexture gl##._TEXTURE0)
      sides
  in
  let unbind_sides () =
    Option.iter
      (fun _ ->
        gl##activeTexture (gl##._TEXTURE0 + sides_unit);
        gl##bindTexture_ gl##._TEXTURE_2D_ Js.null;
        gl##activeTexture gl##._TEXTURE0)
      sides
  in
  bind_target ();
  gl##viewport 0 0 bw bh;
  bind_sides ();
  let ppu = Camera.pixels_per_unit cam *. cam.dpr in
  let set_scale loc =
    Gl.turned_scale gl loc ~cos:cam.cos ~sin:cam.sin
      ~sx:(2. *. ppu /. w)
      ~sy:(2. *. ppu /. h)
  in
  (* Style: landcover at 10..18. Keep the sea (5) with water (20) above terrain. *)
  let landcover (l : Map_manifest.layer) = l.z >= 10 && l.z < 20 in
  (* In [Ground] stage, store a terrain-shading mask in the destination alpha
     channel: 1.0 on landcover/background, 0.0 on water, roads, flat buildings
     and overlays, with smooth coverage attenuation on anti-aliased edges. *)
  let ground_mask = stage == Ground in
  let blend_state = ref 0 in
  let set_ground_blend ~shaded =
    if ground_mask then begin
      let want = if shaded then 1 else 2 in
      if !blend_state <> want then begin
        blend_state := want;
        if shaded then
          gl##blendFuncSeparate gl##._ONE gl##._ONE_MINUS_SRC_ALPHA_ gl##._ZERO
            gl##._ONE
        else
          gl##blendFuncSeparate gl##._ONE gl##._ONE_MINUS_SRC_ALPHA_ gl##._ZERO
            gl##._ONE_MINUS_SRC_ALPHA_
      end
    end
  in
  let cover = terrain_strength woodland_rock_water cam.zoom
  and stones = terrain_strength scree_shingle cam.zoom in
  let surface_tag key =
    match m.classes.(key / m.buckets) with
    | ("wood" | "wood_mixed" | "wood_conifer") when cover >. 0. -> 2.
    | "rock" when cover >. 0. -> 3.
    | "scree" when stones >. 0. -> 4.
    | "shingle" when stones >. 0. -> 5.
    | ("water" | "sea" | "swimming_pool") when kinds || cover >. 0. -> 6.
    | _ -> 1.
  in
  let is_landcover_key key = surface_tag key >. 1. in
  let kinds_rgba key colour =
    let _, _, _, a = Line_program.premultiplied colour in
    if a <. 0.99 then (0., 0., 0., 0.)
    else
      match m.classes.(key / m.buckets) with
      | "rock" when cover >. 0. -> (1., 0., 0., 0.)
      | ("wood" | "wood_mixed" | "wood_conifer") when cover >. 0. ->
          (0., 1., 0., 0.)
      | ("scree" | "shingle") when stones >. 0. -> (0., 0., 1., 0.)
      | "water" | "sea" | "swimming_pool" -> (0., 0., 0., 1.)
      | _ -> (0., 0., 0., 0.)
  in
  (* For opaque fills the fourth component is free to identify the surface
     after premultiplication. Both grain shaders restore alpha to 1 (or 0 for
     unshaded above-landcover fills in [Ground] stage, signalled by +10). *)
  let fill_rgba ?(unshaded = false) key colour =
    let r, g, b, a = Line_program.premultiplied colour in
    let tag =
      if a <. 1. then a
      else if not t.has_grain then if unshaded then 0. else a
      else
        let base = surface_tag key in
        if unshaded then base +. 10. else base
    in
    (r, g, b, tag)
  in
  let set_fill_on (fp : fill_program) (r, g, b, a) =
    gl##uniform4f fp.f_colour (Js.float r) (Js.float g) (Js.float b)
      (Js.float a)
  in
  let set_grain =
    let reduce x =
      let r = Float.rem x 256. in
      if r <. 0. then r +. 256. else r
    in
    fun (locs : grain_locs) ->
      let z0 = Float.floor cam.zoom in
      let blend = cam.zoom -. z0 in
      let shown = if raised_only then 0. else 1. in
      let ppu0 = Mercator.pixels_per_unit ~zoom:z0 *. 0.32 in
      let ppu1 = ppu0 *. 2. in
      let gx0 = reduce (cam.cx *. ppu0)
      and gy0 = reduce (cam.cy *. ppu0)
      and ik0 = ppu0 /. ppu
      and w0 = shown *. (1. -. blend)
      and gx1 = reduce (cam.cx *. ppu1)
      and gy1 = reduce (cam.cy *. ppu1)
      and ik1 = ppu1 /. ppu
      and w1 = shown *. blend in
      gl##uniform2f locs.g_terrain (Js.float cover) (Js.float stones);
      (match sides with
      | None ->
          gl##uniform4f locs.g_sides (Js.float (-1.)) (Js.float 1.)
            (Js.float 0.) (Js.float 0.)
      | Some s ->
          gl##uniform4f locs.g_sides (Js.float 1.) (Js.float s.inv_ex)
            (Js.float (1. /. w))
            (Js.float (1. /. h)));
      gl##uniform2f locs.g_vp (Js.float (w /. 2.)) (Js.float (h /. 2.));
      gl##uniform2f locs.g_rot (Js.float cam.cos) (Js.float cam.sin);
      gl##uniform4f locs.g_step0 (Js.float gx0) (Js.float gy0) (Js.float ik0)
        (Js.float w0);
      gl##uniform4f locs.g_step1 (Js.float gx1) (Js.float gy1) (Js.float ik1)
        (Js.float w1)
  in
  (* After what is drawn apart (the shade of the shores and of the buildings): a phone
     draws by tiles, and would have to save the screen and to read it again. *)
  let begin_frame () =
    bind_target ();
    gl##viewport 0 0 bw bh;
    let r, g, b, a =
      (* Only used where it is steep (rgb) and for water sheen (a): unknown land is rock. *)
      if kinds then (1., 0., 0., 0.)
      else Line_program.premultiplied m.background
    in
    gl##clearColor (Js.float r) (Js.float g) (Js.float b) (Js.float a);
    if t.depth then gl##clearDepth (Js.float 1.);
    if not raised_only then gl##clear gl##._COLOR_BUFFER_BIT_;
    if kinds then gl##disable gl##._BLEND
    else begin
      gl##enable gl##._BLEND;
      blend_state := 0;
      if ground_mask then set_ground_blend ~shaded:true
      else gl##blendFunc gl##._ONE gl##._ONE_MINUS_SRC_ALPHA_
    end
  in
  gl##enable gl##._BLEND;
  gl##blendFunc gl##._ONE gl##._ONE_MINUS_SRC_ALPHA_;
  let calls = ref 0 and triangles = ref 0 and segments = ref 0 in
  let rotation = (cam.cos, cam.sin) in
  let current = ref `None
  and bg_drawn = ref (raised_only || kinds)
  and fill_scale_set = ref false
  and plain_scale_set = ref false
  and flat_scale_set = ref false
  and multi_flat_scale_set = ref false
  and multi_plain_scale_set = ref false
  and multi_lc_scale_set = ref false
  and pattern_scale_set = ref false in
  let draw_bg_grain ~use_depth =
    if not !bg_drawn then begin
      bg_drawn := true;
      match t.bg_grain with
      | None -> ()
      | Some bg ->
          current := `None;
          gl##disable gl##._BLEND;
          if use_depth then begin
            gl##enable gl##._DEPTH_TEST_;
            gl##depthMask Js._false;
            gl##depthFunc gl##._LEQUAL
          end
          else gl##disable gl##._DEPTH_TEST_;
          gl##useProgram bg.bp;
          gl##bindVertexArray t.vao;
          set_grain bg.b_grain;
          Line_program.set_colour gl bg.b_colour m.background;
          gl##drawArrays gl##._TRIANGLES 0 3;
          incr calls;
          triangles := !triangles + 1;
          if use_depth then gl##depthFunc gl##._LESS;
          gl##enable gl##._BLEND
    end
  in
  let use p =
    if !current != p then begin
      current := p;
      match p with
      | `Fill ->
          let fp = Lazy.force t.fp in
          gl##useProgram fp.fp;
          gl##bindVertexArray t.vao;
          gl##activeTexture gl##._TEXTURE0;
          if not !fill_scale_set then begin
            set_scale fp.f_scale;
            Option.iter set_grain fp.f_grain;
            fill_scale_set := true
          end
      | `Plain_fill ->
          let plain_fp = Lazy.force t.plain_fp in
          gl##useProgram plain_fp.fp;
          gl##bindVertexArray t.vao;
          gl##activeTexture gl##._TEXTURE0;
          if not !plain_scale_set then begin
            set_scale plain_fp.f_scale;
            Option.iter set_grain plain_fp.f_grain;
            plain_scale_set := true
          end
      | `Flat_fill ->
          gl##useProgram t.flat_fp.fp;
          gl##bindVertexArray t.vao;
          gl##activeTexture gl##._TEXTURE0;
          if not !flat_scale_set then begin
            set_scale t.flat_fp.f_scale;
            flat_scale_set := true
          end
      | `Multi_flat -> (
          match t.multi_draw with
          | Some md ->
              gl##useProgram md.md_flat.mp;
              gl##bindVertexArray t.vao;
              gl##activeTexture gl##._TEXTURE0;
              if not !multi_flat_scale_set then begin
                set_scale md.md_flat.m_scale;
                multi_flat_scale_set := true
              end
          | None -> ())
      | `Multi_plain -> (
          match t.multi_draw with
          | Some md ->
              gl##useProgram md.md_plain.mp;
              gl##bindVertexArray t.vao;
              gl##activeTexture gl##._TEXTURE0;
              if not !multi_plain_scale_set then begin
                set_scale md.md_plain.m_scale;
                Option.iter set_grain md.md_plain.m_grain;
                multi_plain_scale_set := true
              end
          | None -> ())
      | `Multi_lc -> (
          match t.multi_draw with
          | Some md ->
              gl##useProgram md.md_lc.mp;
              gl##bindVertexArray t.vao;
              gl##activeTexture gl##._TEXTURE0;
              if not !multi_lc_scale_set then begin
                set_scale md.md_lc.m_scale;
                Option.iter set_grain md.md_lc.m_grain;
                multi_lc_scale_set := true
              end
          | None -> ())
      | `Pattern ->
          let pat = Lazy.force t.pat in
          gl##useProgram pat.pp.fp;
          gl##bindVertexArray t.vao;
          gl##activeTexture gl##._TEXTURE0;
          if not !pattern_scale_set then begin
            set_scale pat.pp.f_scale;
            gl##uniform2f pat.p_rot (Js.float cam.cos) (Js.float cam.sin);
            gl##uniform2f pat.p_half_viewport
              (Js.float (w /. 2.))
              (Js.float (h /. 2.));
            pattern_scale_set := true
          end
      | `Line -> Line_program.use t.line ~ppu ~rotation ~w ~h
      | `River ->
          let solid, locs = Lazy.force (Option.get t.river) in
          Line_program.use ~solid t.line ~ppu ~rotation ~w ~h;
          set_grain locs
      | `None -> ()
    end
  in
  (* A pattern layer's uniforms at this view (Pattern.steps, Pattern.phase): the view
     centre on the Mercator plane in float64. *)
  let set_pattern (q : Map_pack.pattern) colour =
    let pp = Lazy.force t.pat in
    Line_program.set_colour gl pp.pp.f_colour colour;
    gl##uniform1i pp.p_kind
      (match q.kind with
      | Map_pack.Hatch -> 1
      | Dots -> 2
      | Bars -> 3
      | Crosses -> 4);
    gl##uniform4f pp.p_pat (Js.float q.spacing_px) (Js.float q.row_px)
      (Js.float q.size_px) (Js.float q.thickness_px);
    let a = q.angle *. Float.pi /. 180. in
    gl##uniform3f pp.p_dir
      (Js.float (Float.cos a))
      (Js.float (Float.sin a))
      (Js.float (if q.stagger then 1. else 0.));
    let x = m.frame.origin_x +. cam.cx and y = m.frame.origin_y +. cam.cy in
    let step (step, weight) =
      let k = cam.dpr *. Float.pow 2. (cam.zoom -. step) in
      let ax, ay =
        Pattern.phase q
          ~ppu:(Map_format.Mercator.pixels_per_unit ~zoom:step)
          ~x ~y
      in
      (ax, ay, k, weight)
    in
    let set loc (ax, ay, k, weight) =
      gl##uniform4f loc (Js.float ax) (Js.float ay) (Js.float k)
        (Js.float weight)
    in
    let inv x = if x >. 0. then 1. /. x else 0. in
    let inv_s = inv q.spacing_px and inv_r = inv q.row_px in
    let k0, k1 =
      match Pattern.steps ~band:t.pattern_band cam.zoom with
      | [ s0; s1 ] ->
          let ((_, _, k0, _) as t0) = step s0
          and ((_, _, k1, _) as t1) = step s1 in
          set pp.p_step0 t0;
          set pp.p_step1 t1;
          (k0, k1)
      | s0 :: _ ->
          let ((_, _, k0, _) as t0) = step s0 in
          set pp.p_step0 t0;
          set pp.p_step1 (0., 0., 1., 0.);
          (k0, 1.)
      | [] ->
          set pp.p_step0 (0., 0., 1., 0.);
          set pp.p_step1 (0., 0., 1., 0.);
          (1., 1.)
    in
    gl##uniform4f pp.p_inv (Js.float inv_s) (Js.float inv_r)
      (Js.float (inv k0))
      (Js.float (inv k1))
  in
  let centre c = (cam.cx -. c.origin_x, cam.cy -. c.origin_y) in
  let layers, runs =
    if t.layering then (m.layers, t.layered_runs)
    else (t.flat_layers, t.flat_runs)
  in
  let is_tunnel_cls cls =
    cls >= 0 && cls < Array.length t.tunnel_class && t.tunnel_class.(cls)
  in
  let is_rail_cls cls =
    cls >= 0 && cls < Array.length t.rail_class && t.rail_class.(cls)
  in
  let butt (l : Map_manifest.layer) =
    (l.pass == Casing || l.pass == Inline)
    && ((t.layering && level m l > 0) || is_tunnel_cls l.cls)
  in
  (* One-way arrows every 60 to 120 CSS pixels (more for the longer arrows of wide
     roads), fixed on the ground when zooming (Line_program), none on roads narrower than
     [arrow_min_px]. *)
  let arrows (l : Map_manifest.layer) =
    if l.pass == Arrows then Some (100. *. cam.dpr, cam.dpr) else None
  in
  let double_arrows (l : Map_manifest.layer) =
    l.pass == Arrows
    && t.theme == Map_theme.Cycling
    && t.contraflow.((l.cls * m.buckets) + l.bucket)
  in
  let line_zoom = cam.zoom -. lod_bias in
  let arrows_drawn (l : Map_manifest.layer) =
    l.pass != Arrows
    || lod_bias <=. 0.
       && Map_pack.width_px m.frame l.paint ~zoom:cam.zoom
          >=. arrow_min_px ~dpr:cam.dpr
  in
  let n_runs = Array.length runs in
  let n_words = (n_runs + 29) / 30 in
  let pass_mask =
    if Option.is_some on_job then Array.make n_words 0 else t.pass_mask
  in
  let chunk_mask c = if t.layering then c.layered_mask else c.flat_mask in
  let ndc_z_f x = 1. -. (2. *. (x +. 1.) /. float (n_runs + 2)) in
  let ndc_z r = ndc_z_f (float r) in
  let relief_inline =
    if raised_only || kinds then None
    else
      match relief with
      | Some dem when Relief.ready dem && t.depth && List.length passes = 1 ->
          Some dem
      | _ -> None
  in
  let can_split =
    Option.is_some on_job && stage == Ground
    && List.length passes = 1
    &&
    match (relief_inline, relief) with
    | Some _, _ -> true
    | None, Some dem when Relief.ready dem -> false
    | _ -> true
  in
  let last_landcover_r =
    let r1 = ref (-1) in
    for r = 0 to n_runs - 1 do
      let l = layers.(fst runs.(r)) in
      if l.z >= 10 && l.z < 20 then r1 := r
    done;
    !r1
  in
  let is_sea_fill (l : Map_manifest.layer) =
    l.kind == Triangles && l.pass == Fill
    && Option.is_none l.paint.pattern
    && l.cls >= 0
    && l.cls < Array.length t.sea_class
    && t.sea_class.(l.cls)
  in
  (* When Relief is composited inline in a single depth-buffered pass, lift [sea]
     (style z=5) just ahead of Relief so Early-Z rejects the 16-32 tap Relief
     shader on all sea, water, and building pixels while keeping water (z=20)
     and buildings (z=40) in front of sea. *)
  let eff_r r l =
    if Option.is_some relief_inline && last_landcover_r >= 0 && is_sea_fill l
    then float last_landcover_r +. 0.6
    else float r
  in
  (* Of the box around the view: what is outside it is not drawn. *)
  let half_w_m, half_h_m =
    Camera.extent cam (w /. 2. /. ppu) (h /. 2. /. ppu)
  in
  let fill_hw = half_w_m +. (2. /. ppu) and fill_hh = half_h_m +. (2. /. ppu) in
  let is_building_fill (l : Map_manifest.layer) =
    l.kind == Triangles && l.pass == Fill
    && Option.is_none l.paint.pattern
    && l.cls >= 0
    && l.cls < Array.length m.classes
    && t.flat_building.(l.cls)
  in
  let is_part (l : Map_manifest.layer) =
    l.cls >= 0 && l.cls < Array.length t.part_class && t.part_class.(l.cls)
  in
  let last_bldg_r =
    let r1 = ref (-1) in
    Array.iteri
      (fun r (fl, _) -> if is_building_fill layers.(fl) then r1 := r)
      runs;
    !r1
  in
  let first_bldg_r =
    let r0 = ref (-1) in
    for r = 0 to n_runs - 1 do
      if !r0 < 0 then
        let fl, _ = runs.(r) in
        if is_building_fill layers.(fl) then r0 := r
    done;
    !r0
  in
  (* The light comes from the top left of the screen however the map is turned, as for
     the relief: a shift of [x] to the right and [y] down on the screen, to the east and
     the south. *)
  let on_ground x y =
    let e, n = Camera.unturn cam x (-.y) in
    (e, -.n)
  in
  let is_water_fill (l : Map_manifest.layer) =
    l.kind == Triangles && l.pass == Fill
    && Option.is_none l.paint.pattern
    && l.cls >= 0
    && l.cls < Array.length t.water_class
    && t.water_class.(l.cls)
  in
  (* The fills of the water of [chunks] in view, but for the pools. *)
  let each_water ?(accept = fun _ -> true) chunks f =
    if List.memq Map_pack.Triangles t.kinds then
      for r = 0 to n_runs - 1 do
        let l = layers.(fst runs.(r)) in
        if
          is_water_fill l && accept l
          && cam.zoom >=. l.paint.min_zoom
          && not t.pool_class.(l.cls)
        then
          let w_idx = r / 30 and bit = 1 lsl (r mod 30) in
          let key = (l.cls * m.buckets) + l.bucket in
          List.iter
            (fun c ->
              if (chunk_mask c).(w_idx) land bit <> 0 then
                match (c.groups.(key), c.elements) with
                | Some gr, Some (buf, ty, size) when gr.index_count > 0 ->
                    let cx, cy = centre c in
                    if
                      gr.max_x >=. cx -. fill_hw
                      && gr.min_x <=. cx +. fill_hw
                      && gr.max_y >=. cy -. fill_hh
                      && gr.min_y <=. cy +. fill_hh
                    then begin
                      f r l cx cy c.texture buf;
                      gl##drawElements gl##._TRIANGLES gr.index_count ty
                        (size * gr.index_first);
                      incr calls;
                      triangles := !triangles + (gr.index_count / 3)
                    end
                | _ -> ())
            chunks
      done
  in
  let water_fill fp r l cx cy texture buf =
    gl##bindTexture gl##._TEXTURE_2D_ texture;
    gl##bindBuffer gl##._ELEMENT_ARRAY_BUFFER_ buf;
    gl##uniform1f fp.f_depth (Js.float (ndc_z_f (eff_r r l +. 0.15)));
    gl##uniform2f fp.f_centre (Js.float cx) (Js.float cy)
  in
  (* One mask for all the passes: the chunks of a tier not there yet are no land,
     the tier standing in for them has their water. Without water in view, nothing
     is drawn, not even the empty mask. *)
  let shore = ref None in
  let run_shore () =
    match t.shore with
    | Some sh_lazy
      when cam.zoom >. 7. && (not raised_only) && (not kinds) && not distant ->
        let seen = ref None in
        List.iter
          (fun chunks ->
            each_water chunks (fun r l cx cy texture buf ->
                let sh =
                  match !seen with
                  | Some sh -> sh
                  | None ->
                      let sh = Lazy.force sh_lazy in
                      seen := Some sh;
                      current := `None;
                      let sw, shh = Shore.extent ~w ~h ~dpr:cam.dpr in
                      Shore.begin_mask sh.sh ~w ~h ~dpr:cam.dpr;
                      gl##disable gl##._BLEND;
                      gl##useProgram sh.mask.fp;
                      gl##bindVertexArray t.vao;
                      Gl.turned_scale gl sh.mask.f_scale ~cos:cam.cos
                        ~sin:cam.sin
                        ~sx:(2. *. ppu /. sw)
                        ~sy:(2. *. ppu /. shh);
                      let one = Js.float 1. in
                      gl##uniform4f sh.mask.f_colour one one one one;
                      sh
                in
                water_fill sh.mask r l cx cy texture buf))
          passes;
        Option.iter
          (fun sh ->
            let sigma = 6. +. Float.max 0. (Float.min 4. (cam.zoom -. 12.)) in
            Shore.end_mask sh.sh ~w ~h ~sigma ~dpr:cam.dpr ~bw ~bh;
            shore := Some sh)
          !seen
    | _ -> ()
  in
  if not can_split then run_shore ();
  (* Over the map and the trees, under the names and the routes. *)
  let prepare_tall (ex, grain, slope_grain) =
    if
      first_bldg_r >= 0 && (not distant)
      && cam.zoom >. Extrude.from_zoom
      && List.memq Map_pack.Triangles t.kinds
    then begin
      let dark = t.theme == Map_theme.Dark in
      let px_per_metre = Tree_layer.ground m.frame cam.cy *. ppu in
      (* [colour]: instead of that of the roof; [dx], [dy]: moved, Mercator metres. *)
      let part c = String.contains t.tall_parts c in
      restyle_tall t ex;
      (* The chunks that have some near the view. *)
      let near =
        Extrude.shadow_px ~metres:1000. ~px_per_metre ~dpr:cam.dpr /. ppu
      in
      let raised =
        List.concat_map
          (List.filter_map (fun c ->
               match c.tall_runs with
               | None -> None
               | Some r -> (
                   let cx, cy = centre c in
                   let near_view x0 y0 x1 y1 =
                     x1 >=. cx -. fill_hw -. near
                     && x0 <=. cx +. fill_hw +. near
                     && y1 >=. cy -. fill_hh -. near
                     && y0 <=. cy +. fill_hh +. near
                   in
                   let range = ref (1., 0.) and min_w = ref 0. in
                   let at x y =
                     let x, y =
                       Camera.turn cam ((x -. cx) *. ppu) ((y -. cy) *. ppu)
                     in
                     (2. *. x /. w, 2. *. y /. h)
                   in
                   let on_screen () =
                     match (stage, ground) with
                     | Raised p, Some ground -> (
                         (* The ground at a few places, and what it may do between
                            them, plus the tallest building of the chunk. Cached in
                            absolute metres per [ground_stamp]. *)
                         let low_v, high_v =
                           if ground_stamp >= 0 && r.ground_stamp = ground_stamp
                           then (r.ground_low -. h0, r.ground_high -. h0)
                           else begin
                             let low = ref Float.infinity
                             and high = ref Float.neg_infinity in
                             for i = 0 to 4 do
                               for j = 0 to 4 do
                                 let part a b k =
                                   a +. (float k /. 4. *. (b -. a))
                                 in
                                 let h =
                                   ground
                                     (c.origin_x +. part r.x0 r.x1 i)
                                     (c.origin_y +. part r.y0 r.y1 j)
                                 in
                                 low := Float.min !low h;
                                 high := Float.max !high h
                               done
                             done;
                             if ground_stamp >= 0 then begin
                               r.ground_stamp <- ground_stamp;
                               r.ground_low <- !low +. h0;
                               r.ground_high <- !high +. h0
                             end;
                             (!low, !high)
                           end
                         in
                         let more = 30. +. (0.5 *. (high_v -. low_v)) in
                         let low = low_v -. more
                         and high =
                           high_v +. more +. (r.max_height *. fst p.raise_)
                         in
                         range := (low, high);
                         match
                           Perspective.sees_min_w p ~low ~high
                             [
                               at r.x0 r.y0;
                               at r.x1 r.y0;
                               at r.x0 r.y1;
                               at r.x1 r.y1;
                             ]
                         with
                         | Some mw ->
                             min_w := mw;
                             true
                         | None -> false)
                     | _ -> true
                   in
                   if not (near_view r.x0 r.y0 r.x1 r.y1 && on_screen ()) then
                     None
                   else
                     let seen (g : group) =
                       near_view g.min_x g.min_y g.max_x g.max_y
                       &&
                       match stage with
                       | Raised p ->
                           let low, high = !range in
                           Perspective.sees p ~low ~high
                             [
                               at g.min_x g.min_y;
                               at g.max_x g.min_y;
                               at g.min_x g.max_y;
                               at g.max_x g.max_y;
                             ]
                       | _ -> true
                     in
                     match spans ~seen r.runs with
                     | [] -> None
                     | sp -> Some (c, r, sp, cx, cy, !range, !min_w))))
          passes
      in
      if List.is_empty raised then None
      else begin
        let grain_scale z = Mercator.pixels_per_unit ~zoom:z *. 0.32 in
        let view : Extrude.view =
          {
            cam;
            ppu;
            w;
            h;
            px_per_metre;
            tilt = (match stage with Raised p -> Some p | _ -> None);
            dark;
            towards =
              (* Away from the light, that comes from the top left. *)
              (let dx, dy = on_ground (0.65 /. ppu) (0.76 /. ppu) in
               (dx, -.dy));
            phase =
              (fun z ->
                let at x =
                  let v = Float.rem (x *. grain_scale z) 256. in
                  if v <. 0. then v +. 256. else v
                in
                (at cam.cx, at cam.cy));
            grain_px = (fun z -> grain_scale z /. ppu);
          }
        in
        let edge_max_w = 2.8 *. Camera.eye_distance cam in
        let draw_raised ?(bind_elements = false) part f =
          let concerned run =
            match part with
            | Extrude.Contact | Shadow | Shadow_ends -> true
            | Roofs | Bevel | Walls | Edges -> not run.sloping
            | Slopes -> run.sloping
            | Slope_walls -> run.sloping && run.walls
          in
          List.iter
            (fun (c, r, spans, cx, cy, range, min_w) ->
              if
                (not
                   (raised_only && part == Extrude.Edges && min_w >=. edge_max_w))
                && List.exists (fun s -> concerned s.run) spans
              then begin
                Extrude.set_chunk ex part ~points:c.texture ~rows:r.rows
                  ~corners:r.corners ~bases:r.bases cx cy;
                if raised_only then Extrude.set_range ex part range;
                if bind_elements then
                  Option.iter
                    (fun (buf, _, _) ->
                      gl##bindBuffer gl##._ELEMENT_ARRAY_BUFFER_ buf)
                    c.elements;
                List.iter
                  (fun s ->
                    if concerned s.run then begin
                      Extrude.set_run ex part ~rows:s.run.row_shift
                        ~corners:s.run.corner_shift;
                      f c s;
                      incr calls
                    end)
                  spans
              end)
            raised
        in
        let each ?(view = view) ?bind_elements part f =
          Extrude.use ex part view;
          (if not raised_only then
             match (part, grain, slope_grain) with
             | Extrude.Roofs, Some g, _ -> set_grain (fst (Lazy.force g))
             | Walls, Some g, _ -> set_grain (snd (Lazy.force g))
             | Slopes, _, Some g -> set_grain (fst (Lazy.force g))
             | Slope_walls, _, Some g -> set_grain (snd (Lazy.force g))
             | _ -> ());
          draw_raised ?bind_elements part f
        in
        let draw_roof_tris c s =
          Option.iter
            (fun (_, ty, size) ->
              gl##drawElements gl##._TRIANGLES (s.i1 - s.i0) ty (size * s.i0);
              triangles := !triangles + ((s.i1 - s.i0) / 3))
            c.elements
        in
        let roofs ?view ?(part = Extrude.Roofs) () =
          each ?view ~bind_elements:true part draw_roof_tris
        and outlines part =
          each part (fun _ s ->
              let count = s.p1 - s.p0 in
              if count > 1 then begin
                Extrude.draw_outlines ex part ~first:s.p0 ~count;
                triangles := !triangles + (2 * (count - 1))
              end)
        in
        let shaded = (not raised_only) && t.shadows && (part 'a' || part 'c') in
        let shade () =
          if shaded then begin
            gl##bindVertexArray t.vao;
            gl##activeTexture gl##._TEXTURE0;
            gl##disable gl##._DEPTH_TEST_;
            if part 'a' then
              Extrude.make_contact ex view ~blend_max:t.blend_max (fun view ->
                  roofs ~view ~part:Contact ());
            Extrude.make_shade ex ~w:bw ~h:bh ~blend_max:t.blend_max (fun () ->
                if part 'c' then begin
                  outlines Shadow;
                  roofs ~part:Shadow_ends ()
                end);
            current := `None
          end
        in
        let draw () =
          gl##bindVertexArray t.vao;
          gl##activeTexture gl##._TEXTURE0;
          gl##disable gl##._DEPTH_TEST_;
          if shaded then begin
            Extrude.draw_shade ~preserve_alpha:ground_mask ex view
              ~contact:(part 'a') ~w:bw ~h:bh;
            blend_state := 0;
            incr calls
          end;
          gl##enable gl##._DEPTH_TEST_;
          gl##depthMask Js._true;
          gl##depthFunc gl##._LESS;
          if stage == All then gl##clear gl##._DEPTH_BUFFER_BIT_;
          if stage != Ground then begin
            roofs ();
            outlines Walls;
            roofs ~part:Slopes ();
            outlines Slope_walls;
            gl##depthMask Js._false;
            (* The sunlit edge of the roofs, as that of the flat ones: what the same roofs
         moved away from the light (in screen pixels, tested against the roof depths)
         do not cover. Uses ungrained [Bevel] once for both stencil and highlight. *)
            if stage == All && (not fast) && part 'r' && cam.zoom >=. 16.2 then begin
              let bf = Float.min 1. ((cam.zoom -. 16.2) /. 0.8) in
              let b = 1.6 *. cam.dpr in
              let bx = 2. *. 0.85 *. b /. w and by = -2. *. b /. h in
              gl##clearStencil 0;
              gl##stencilMask 0xff;
              gl##clear gl##._STENCIL_BUFFER_BIT_;
              gl##enable gl##._STENCIL_TEST_;
              gl##stencilFunc gl##._ALWAYS 1 0xff;
              gl##stencilOp gl##._KEEP gl##._KEEP gl##._REPLACE;
              gl##colorMask Js._false Js._false Js._false Js._false;
              gl##depthFunc gl##._LEQUAL;
              Extrude.use ex Extrude.Bevel view;
              Extrude.set_bevel ex bx by;
              draw_raised ~bind_elements:true Extrude.Bevel draw_roof_tris;
              gl##colorMask Js._true Js._true Js._true Js._true;
              gl##stencilFunc gl##._NOTEQUAL 1 0xff;
              Extrude.set_bevel ex 0. 0.;
              Extrude.set_over ex
                (Some
                   (if dark then
                      { r = 0.76; g = 0.84; b = 0.98; a = 0.24 *. bf }
                    else { r = 1.0; g = 0.99; b = 0.95; a = 0.58 *. bf }));
              draw_raised ~bind_elements:true Extrude.Bevel draw_roof_tris;
              gl##disable gl##._STENCIL_TEST_;
              gl##depthFunc gl##._LESS
            end;
            if part 'e' then outlines Edges
          end;
          gl##depthMask Js._true;
          gl##disable gl##._DEPTH_TEST_;
          current := `None
        in
        Some ((if shaded then Some shade else None), draw)
      end
    end
    else None
  in
  let raised_buildings =
    if t.tall_shown && not kinds then Option.bind t.tall prepare_tall else None
  in
  if not can_split then
    Option.iter
      (fun (shade, _) -> Option.iter (fun s -> s ()) shade)
      raised_buildings;
  (* On the ground, the outline of a building drawn by its parts would be seen under
     those that are open below. The others hide theirs, that is needed when they are not
     raised: this picture may be shown a little after zooming out. *)
  let parts_only =
    ground_mask
    && Option.is_some raised_buildings
    && Extrude.grown ~zoom:cam.zoom >=. 0.5
  in
  let is_by_parts (l : Map_manifest.layer) =
    l.cls >= 0 && l.cls < Array.length t.by_parts && t.by_parts.(l.cls)
  in
  (* The line of the coast gives way to the shade of the water, that marks the shore of
     the lakes as well. Afar, it shows the small islands and the spits. In the dark
     theme, where the land is hardly lighter than the sea, some of it stays. *)
  let coastline =
    if Option.is_none t.shore then 1.
    else
      let least = match t.theme with Map_theme.Dark -> 0.4 | _ -> 0. in
      Float.max least (Float.min 1. ((13. -. cam.zoom) /. 3.))
  in
  (* What stays of it in the dark theme is mixed with the colour of the sea rather than
     translucent: a translucent stroke takes a pass over the whole screen. *)
  let sea_colour =
    match t.theme with
    | Map_theme.Dark when coastline <. 1. ->
        Array.find_opt
          (fun (l : Map_manifest.layer) ->
            l.kind == Triangles && l.cls >= 0
            && l.cls < Array.length m.classes
            && String.equal m.classes.(l.cls) "sea")
          layers
        |> Option.map (fun l ->
            Map_theme.layer_colour t.theme "sea" l ~zoom:cam.zoom)
    | _ -> None
  in
  let is_coastline (l : Map_manifest.layer) =
    l.kind == Segments && l.cls >= 0
    && l.cls < Array.length t.coastline_class
    && t.coastline_class.(l.cls)
  in
  (* The translucent strokes, by pass and run: the texture and the channel where they were
     prepared, or [None] without room for them. A run that is not there has nothing in
     view. *)
  let prepared = Poly.Hashtbl.create 16 and n_prepared = ref 0 in
  let deferred_prep : (int -> unit) option ref = ref None in
  let deferred_runs : (int * (int -> unit) * (unit -> unit)) option ref =
    ref None
  in
  let check_viaducts =
    stage == Ground && (not distant) && t.layering
    && cam.zoom >=. Bridge_layer.from_zoom
  in
  let viaduct_key_skips (c : chunk) key =
    if check_viaducts then
      Bridge_layer.skip_ground_ranges t.bridges ~chunk:c.index
        ~key:(bridge_key m key)
    else []
  in
  let viaduct_seg_skips (c : chunk) (l : Map_manifest.layer) =
    if check_viaducts && level m l > 0 then
      Bridge_layer.skip_ground_ranges t.bridges ~chunk:c.index
        ~key:((l.cls lsl 16) lor l.bucket)
    else []
  in
  let skip_viaduct_deck (c : chunk) (is_deck : bool) (gr : group) =
    check_viaducts && is_deck
    && Bridge_layer.skip_ground_deck t.bridges ~min_x:(gr.min_x +. c.origin_x)
         ~min_y:(gr.min_y +. c.origin_y) ~max_x:(gr.max_x +. c.origin_x)
         ~max_y:(gr.max_y +. c.origin_y)
  in
  let skip_3d_cable (l : Map_manifest.layer) =
    (* Further than the first pictures, they are on the ground: Cable_layer draws them
       within those only. *)
    stage == Ground && (not distant) && l.cls >= 0
    && (t.aerialway_class.(l.cls) || t.power_line_class.(l.cls))
  in
  let skip_3d_tunnel (l : Map_manifest.layer) =
    (* Those that Tunnel_layer draws: the others stay on the ground. *)
    stage == Ground && l.cls >= 0 && Option.is_some t.tunnel_kind.(l.cls)
  in
  let kept_seg_ranges (c : chunk) (lj : Map_manifest.layer) (gr : group) =
    if skip_3d_cable lj || skip_3d_tunnel lj then []
    else
      let is_deck = lj.cls >= 0 && t.bridge_deck_class.(lj.cls) in
      if is_deck && skip_viaduct_deck c true gr then (
        match gr.deck_lines with
        | None -> []
        | Some pieces ->
            let ox = c.origin_x and oy = c.origin_y in
            let acc = ref [] in
            for k = Array.length pieces - 1 downto 0 do
              let dp = pieces.(k) in
              if
                not
                  (Bridge_layer.skip_ground_deck t.bridges
                     ~min_x:(dp.dp_min_x +. ox) ~min_y:(dp.dp_min_y +. oy)
                     ~max_x:(dp.dp_max_x +. ox) ~max_y:(dp.dp_max_y +. oy))
              then acc := (dp.dp_first, dp.dp_count) :: !acc
            done;
            !acc)
      else
        subtract_ranges ~first:gr.point_first ~count:gr.point_count
          (viaduct_seg_skips c lj)
  in
  (* The strokes beside a road, but along the bridges lifted. *)
  let kept_slices c lj slices =
    match viaduct_seg_skips c lj with
    | [] -> slices
    | skips ->
        List.concat_map
          (fun s ->
            if s.s_wrapped then
              if
                List.exists
                  (fun (f, n) -> s.s_orig_first >= f && s.s_orig_first < f + n)
                  skips
              then []
              else [ s ]
            else
              List.map
                (fun (f, n) -> { s with s_first = f; s_count = n })
                (subtract_ranges ~first:s.s_first ~count:s.s_count skips))
          slices
  in
  let draw_layers ?(prepare = false) ?(defer = false) accept =
    (* The parts of the buildings are only drawn with their height. *)
    let accept l =
      (not (is_part l)) && (not (parts_only && is_by_parts l)) && accept l
    in
    let draw_chunks pass chunks =
      if not (List.is_empty chunks) then begin
        for wi = 0 to n_words - 1 do
          pass_mask.(wi) <- 0
        done;
        List.iter
          (fun c ->
            let cm = chunk_mask c in
            for wi = 0 to n_words - 1 do
              pass_mask.(wi) <- pass_mask.(wi) lor cm.(wi)
            done)
          chunks;
        (* Opaque fills present in at least one visible chunk, in front-to-back order
           (highest run index first = smallest NDC z) for the depth-buffered pass. *)
        let opaque_runs =
          if (not t.depth) || not (List.memq Map_pack.Triangles t.kinds) then
            [||]
          else
            let acc = ref [] in
            for r = 0 to n_runs - 1 do
              if pass_mask.(r / 30) land (1 lsl (r mod 30)) <> 0 then begin
                let first_layer, _ = runs.(r) in
                let l = layers.(first_layer) in
                if
                  l.kind == Triangles
                  && Option.is_none l.paint.pattern
                  && accept l
                  && cam.zoom >=. l.paint.min_zoom
                  && l.paint.colour.a >=. 1.
                  && Map_pack.opacity l.paint ~zoom:cam.zoom >=. 1.
                then begin
                  let key = (l.cls * m.buckets) + l.bucket in
                  let unshaded = ground_mask && not (landcover l) in
                  let is_deck = l.cls >= 0 && t.bridge_deck_class.(l.cls) in
                  acc :=
                    (key, l.paint.colour, ndc_z_f (eff_r r l), unshaded, is_deck)
                    :: !acc
                end
              end
            done;
            Array.of_list !acc
        in
        let n_opaque = Array.length opaque_runs in
        let draw_opaque () =
          if n_opaque > 0 then begin
            gl##depthMask Js._true;
            gl##clear gl##._DEPTH_BUFFER_BIT_;
            gl##disable gl##._BLEND;
            gl##enable gl##._DEPTH_TEST_;
            gl##depthFunc gl##._LESS;
            let has_grain = t.has_grain in
            let split_runs () =
              let plain = ref [] and lc = ref [] in
              for j = n_opaque - 1 downto 0 do
                let ((key, _, _, _, _) as item) = opaque_runs.(j) in
                if is_landcover_key key then lc := item :: !lc
                else plain := item :: !plain
              done;
              (Array.of_list !plain, Array.of_list !lc)
            in
            (match t.multi_draw with
            | Some md ->
                let partial_decks = ref [] in
                let run_multi tag (mp : multi_prog) runs rgba_of =
                  let n = Array.length runs in
                  if n > 0 then begin
                    use tag;
                    let rec batch base =
                      if base < n then begin
                        let len = min max_multi_batch (n - base) in
                        for j = 0 to len - 1 do
                          let key, colour, z, unshaded, _ = runs.(base + j) in
                          let cr, cg, cb, ca = rgba_of ~unshaded key colour in
                          let o = 4 * j in
                          Typed_array.set md.colours o (Js.float cr);
                          Typed_array.set md.colours (o + 1) (Js.float cg);
                          Typed_array.set md.colours (o + 2) (Js.float cb);
                          Typed_array.set md.colours (o + 3) (Js.float ca);
                          Typed_array.set md.depths j (Js.float z)
                        done;
                        let inj = Js.Unsafe.inject in
                        ignore
                          (Js.Unsafe.meth_call gl "uniform4fv"
                             [|
                               inj mp.m_colours;
                               inj md.colours;
                               inj 0;
                               inj (4 * len);
                             |]
                            : Js.Unsafe.any);
                        ignore
                          (Js.Unsafe.meth_call gl "uniform1fv"
                             [|
                               inj mp.m_depths; inj md.depths; inj 0; inj len;
                             |]
                            : Js.Unsafe.any);
                        List.iter
                          (fun c ->
                            match c.elements with
                            | None -> ()
                            | Some (buf, ty, size) ->
                                let cx, cy = centre c in
                                let vx0 = cx -. fill_hw
                                and vx1 = cx +. fill_hw
                                and vy0 = cy -. fill_hh
                                and vy1 = cy +. fill_hh in
                                let last_nz = ref (-1) in
                                for j = 0 to len - 1 do
                                  let key, colour, z, unshaded, is_deck =
                                    runs.(base + j)
                                  in
                                  match c.groups.(key) with
                                  | Some gr
                                    when gr.index_count > 0 && gr.max_x >=. vx0
                                         && gr.min_x <=. vx1 && gr.max_y >=. vy0
                                         && gr.min_y <=. vy1 ->
                                      if skip_viaduct_deck c is_deck gr then begin
                                        if md.counts_shadow.(j) <> 0 then begin
                                          md.counts_shadow.(j) <- 0;
                                          Typed_array.set md.counts j
                                            (Js.number_of_float 0.)
                                        end;
                                        (* As below. *)
                                        Typed_array.set md.offsets j
                                          (Js.number_of_float 0.);
                                        Option.iter
                                          (fun pieces ->
                                            partial_decks :=
                                              ( c,
                                                buf,
                                                ty,
                                                size,
                                                cx,
                                                cy,
                                                key,
                                                colour,
                                                z,
                                                unshaded,
                                                pieces )
                                              :: !partial_decks)
                                          gr.deck_tris
                                      end
                                      else begin
                                        let cnt = gr.index_count in
                                        if md.counts_shadow.(j) <> cnt then begin
                                          md.counts_shadow.(j) <- cnt;
                                          Typed_array.set md.counts j
                                            (Js.number_of_float (float cnt))
                                        end;
                                        Typed_array.set md.offsets j
                                          (Js.number_of_float
                                             (float (size * gr.index_first)));
                                        last_nz := j;
                                        triangles := !triangles + (cnt / 3)
                                      end
                                  | _ ->
                                      if md.counts_shadow.(j) <> 0 then begin
                                        md.counts_shadow.(j) <- 0;
                                        Typed_array.set md.counts j
                                          (Js.number_of_float 0.)
                                      end;
                                      (* Checked even so: that of a chunk before may not
                                         be aligned for the indices of this one. *)
                                      Typed_array.set md.offsets j
                                        (Js.number_of_float 0.)
                                done;
                                if !last_nz >= 0 then begin
                                  gl##bindTexture gl##._TEXTURE_2D_ c.texture;
                                  gl##bindBuffer gl##._ELEMENT_ARRAY_BUFFER_ buf;
                                  gl##uniform2f mp.m_centre (Js.float cx)
                                    (Js.float cy);
                                  ignore
                                    (Js.Unsafe.meth_call md.ext
                                       "multiDrawElementsWEBGL"
                                       [|
                                         inj gl##._TRIANGLES;
                                         inj md.counts;
                                         inj 0;
                                         inj ty;
                                         inj md.offsets;
                                         inj 0;
                                         inj (!last_nz + 1);
                                       |]
                                      : Js.Unsafe.any);
                                  incr calls
                                end)
                          chunks;
                        batch (base + len)
                      end
                    in
                    batch 0
                  end
                in
                let opaque_rgba ~unshaded key colour =
                  fill_rgba ~unshaded key colour
                in
                if kinds then
                  run_multi `Multi_flat md.md_flat opaque_runs
                    (fun ~unshaded:_ key colour -> kinds_rgba key colour)
                else if not has_grain then
                  run_multi `Multi_flat md.md_flat opaque_runs opaque_rgba
                else begin
                  let plain_runs, lc_runs = split_runs () in
                  run_multi `Multi_plain md.md_plain plain_runs opaque_rgba;
                  run_multi `Multi_lc md.md_lc lc_runs opaque_rgba
                end;
                if not (List.is_empty !partial_decks) then begin
                  let deck_tag, deck_fp =
                    if kinds || not has_grain then (`Flat_fill, t.flat_fp)
                    else (`Plain_fill, Lazy.force t.plain_fp)
                  in
                  use deck_tag;
                  List.iter
                    (fun ( c,
                           buf,
                           ty,
                           size,
                           cx,
                           cy,
                           key,
                           colour,
                           z,
                           unshaded,
                           pieces ) ->
                      let ox = c.origin_x and oy = c.origin_y in
                      let bound = ref false in
                      Array.iter
                        (fun dp ->
                          if
                            not
                              (Bridge_layer.skip_ground_deck t.bridges
                                 ~min_x:(dp.dp_min_x +. ox)
                                 ~min_y:(dp.dp_min_y +. oy)
                                 ~max_x:(dp.dp_max_x +. ox)
                                 ~max_y:(dp.dp_max_y +. oy))
                          then begin
                            if not !bound then begin
                              gl##bindTexture gl##._TEXTURE_2D_ c.texture;
                              gl##bindBuffer gl##._ELEMENT_ARRAY_BUFFER_ buf;
                              gl##uniform2f deck_fp.f_centre (Js.float cx)
                                (Js.float cy);
                              set_fill_on deck_fp
                                (if kinds then kinds_rgba key colour
                                 else fill_rgba ~unshaded key colour);
                              gl##uniform1f deck_fp.f_depth (Js.float z);
                              bound := true
                            end;
                            gl##drawElements gl##._TRIANGLES dp.dp_count ty
                              (size * dp.dp_first);
                            incr calls;
                            triangles := !triangles + (dp.dp_count / 3)
                          end)
                        pieces)
                    !partial_decks
                end
            | None ->
                let run_single tag (fp : fill_program) runs rgba_of =
                  let n = Array.length runs in
                  if n > 0 then begin
                    use tag;
                    List.iter
                      (fun c ->
                        match c.elements with
                        | None -> ()
                        | Some (buf, ty, size) ->
                            let cx, cy = centre c in
                            let vx0 = cx -. fill_hw
                            and vx1 = cx +. fill_hw
                            and vy0 = cy -. fill_hh
                            and vy1 = cy +. fill_hh in
                            let bound = ref false in
                            let ensure_bound () =
                              if not !bound then begin
                                gl##bindTexture gl##._TEXTURE_2D_ c.texture;
                                gl##bindBuffer gl##._ELEMENT_ARRAY_BUFFER_ buf;
                                gl##uniform2f fp.f_centre (Js.float cx)
                                  (Js.float cy);
                                bound := true
                              end
                            in
                            for j = 0 to n - 1 do
                              let key, colour, z, unshaded, is_deck =
                                runs.(j)
                              in
                              match c.groups.(key) with
                              | Some gr
                                when gr.index_count > 0 && gr.max_x >=. vx0
                                     && gr.min_x <=. vx1 && gr.max_y >=. vy0
                                     && gr.min_y <=. vy1 ->
                                  if skip_viaduct_deck c is_deck gr then
                                    Option.iter
                                      (fun pieces ->
                                        let ox = c.origin_x
                                        and oy = c.origin_y in
                                        let styled = ref false in
                                        Array.iter
                                          (fun dp ->
                                            if
                                              not
                                                (Bridge_layer.skip_ground_deck
                                                   t.bridges
                                                   ~min_x:(dp.dp_min_x +. ox)
                                                   ~min_y:(dp.dp_min_y +. oy)
                                                   ~max_x:(dp.dp_max_x +. ox)
                                                   ~max_y:(dp.dp_max_y +. oy))
                                            then begin
                                              ensure_bound ();
                                              if not !styled then begin
                                                set_fill_on fp
                                                  (rgba_of ~unshaded key colour);
                                                gl##uniform1f fp.f_depth
                                                  (Js.float z);
                                                styled := true
                                              end;
                                              gl##drawElements gl##._TRIANGLES
                                                dp.dp_count ty
                                                (size * dp.dp_first);
                                              incr calls;
                                              triangles :=
                                                !triangles + (dp.dp_count / 3)
                                            end)
                                          pieces)
                                      gr.deck_tris
                                  else begin
                                    ensure_bound ();
                                    set_fill_on fp
                                      (rgba_of ~unshaded key colour);
                                    gl##uniform1f fp.f_depth (Js.float z);
                                    gl##drawElements gl##._TRIANGLES
                                      gr.index_count ty (size * gr.index_first);
                                    incr calls;
                                    triangles :=
                                      !triangles + (gr.index_count / 3)
                                  end
                              | _ -> ()
                            done)
                      chunks
                  end
                in
                let opaque_rgba ~unshaded key colour =
                  fill_rgba ~unshaded key colour
                in
                if kinds then
                  run_single `Flat_fill t.flat_fp opaque_runs
                    (fun ~unshaded:_ key colour -> kinds_rgba key colour)
                else if not has_grain then
                  run_single `Flat_fill t.flat_fp opaque_runs opaque_rgba
                else begin
                  let plain_runs, lc_runs = split_runs () in
                  run_single `Plain_fill (Lazy.force t.plain_fp) plain_runs
                    opaque_rgba;
                  run_single `Fill (Lazy.force t.fp) lc_runs opaque_rgba
                end);
            gl##enable gl##._BLEND;
            gl##depthMask Js._false
          end
        in
        let first_water_r =
          let r0 = ref (-1) in
          for r = 0 to n_runs - 1 do
            if !r0 < 0 then
              let fl, _ = runs.(r) in
              if is_water_fill layers.(fl) && accept layers.(fl) then r0 := r
          done;
          !r0
        in
        let draw_shore () =
          match !shore with
          | Some { sh; tint = fp; tint_map; _ }
            when n_opaque > 0 && first_water_r >= 0 && not kinds ->
              current := `None;
              set_ground_blend ~shaded:false;
              Shore.bind sh;
              gl##useProgram fp.fp;
              gl##bindVertexArray t.vao;
              gl##activeTexture gl##._TEXTURE0;
              set_scale fp.f_scale;
              let sx, sy, ox, oy = Shore.mapping ~w ~h ~dpr:cam.dpr in
              gl##uniform4f tint_map (Js.float sx) (Js.float sy) (Js.float ox)
                (Js.float oy);
              let k = Float.min 1. ((cam.zoom -. 7.) /. 1.5) in
              Line_program.set_colour gl fp.f_colour
                (match t.theme with
                | Map_theme.Dark ->
                    { r = 0.; g = 0.02; b = 0.05; a = 0.45 *. k }
                | _ -> { r = 0.20; g = 0.47; b = 0.62; a = 0.38 *. k });
              (* Each pixel once, where polygons overlap. *)
              gl##clearStencil 0;
              gl##stencilMask 0xff;
              gl##clear gl##._STENCIL_BUFFER_BIT_;
              gl##enable gl##._STENCIL_TEST_;
              gl##stencilFunc gl##._NOTEQUAL 1 0xff;
              gl##stencilOp gl##._KEEP gl##._KEEP gl##._REPLACE;
              each_water ~accept chunks (water_fill fp);
              gl##disable gl##._STENCIL_TEST_
          | _ -> ()
        in
        (* After the centrelines of the rivers, which run over their polygons. *)
        let shore_r =
          let r1 = ref first_water_r in
          Array.iteri
            (fun r (fl, _) ->
              let l = layers.(fl) in
              if
                l.kind == Segments && l.cls >= 0 && accept l
                && t.river_class.(l.cls)
              then r1 := max !r1 r)
            runs;
          !r1
        in
        if not prepare then draw_opaque ();
        if not (prepare || !bg_drawn) then
          draw_bg_grain ~use_depth:(n_opaque > 0);
        let relief_drawn = ref false in
        let draw_inline_relief () =
          if not !relief_drawn then
            match relief_inline with
            | Some dem ->
                relief_drawn := true;
                let depth =
                  if n_opaque > 0 && last_landcover_r >= 0 then
                    ndc_z_f (float last_landcover_r +. 0.3)
                  else 0.
                in
                set_ground_blend ~shaded:false;
                let n =
                  Relief.draw ~cliffs:(Option.is_none sides)
                    ~shade:(stage != Ground) dem m.frame
                    ~dark:(t.theme == Map_theme.Dark)
                    ~depth cam
                in
                Line_program.invalidate_tex1 t.line;
                current := `None;
                calls := !calls + n;
                triangles := !triangles + (2 * n)
            | None -> ()
        in
        if last_landcover_r < 0 && not prepare then draw_inline_relief ();
        (* A municipality often ends at the shore: its boundary, along the coast, was
           hidden by the line there. Where that line fades, it still hides the boundary,
           in the depth buffer only. *)
        let first_local_r, last_local_r =
          let r0 = ref (-1) and r1 = ref (-1) in
          Array.iteri
            (fun r (fl, _) ->
              let l = layers.(fl) in
              if
                l.kind == Segments && l.cls >= 0 && accept l
                && t.admin_local_class.(l.cls)
              then begin
                if !r0 < 0 then r0 := r;
                r1 := r
              end)
            runs;
          (!r0, !r1)
        in
        let hide_shore_boundaries () =
          if coastline <. 1. && n_opaque > 0 then begin
            let half_width = 3. *. cam.dpr in
            let depth =
              1. -. (2. *. (float last_local_r +. 1.5) /. float (n_runs + 2))
            in
            let pad = (half_width +. 4.) /. ppu in
            let hw = half_w_m +. pad and hh = half_h_m +. pad in
            gl##colorMask Js._false Js._false Js._false Js._false;
            gl##depthMask Js._true;
            use `Line;
            Array.iter
              (fun (fl, _) ->
                let l = layers.(fl) in
                if is_coastline l then
                  List.iter
                    (fun c ->
                      match c.groups.((l.cls * m.buckets) + l.bucket) with
                      | Some gr when gr.point_count > 1 ->
                          let cx, cy = centre c in
                          if
                            gr.max_x >=. cx -. hw
                            && gr.min_x <=. cx +. hw
                            && gr.max_y >=. cy -. hh
                            && gr.min_y <=. cy +. hh
                          then begin
                            Line_program.bind_points t.line ~texture:c.texture
                              ~width:c.width;
                            Line_program.set_centre t.line cx cy;
                            Line_program.draw t.line ~depth
                              ~first:gr.point_first ~count:gr.point_count
                              ~colour:cov_white ~half_width;
                            incr calls;
                            segments := !segments + gr.point_count - 1
                          end
                      | _ -> ())
                    chunks)
              runs;
            gl##depthMask Js._false;
            gl##colorMask Js._true Js._true Js._true Js._true
          end
        in
        let draw_water_depth () =
          if
            t.shadows && t.depth && first_water_r >= 0 && cam.zoom >=. 13.5
            && n_opaque > 0
            && List.memq Map_pack.Triangles t.kinds
          then begin
            let draw_rim ?(pool_scale = 1.) ~dx ~dy (col : Map_pack.colour) =
              let dx, dy = on_ground dx dy in
              let used = ref false and ink_scale = ref 1. in
              let draw_water_fills ~shifted =
                for r = first_water_r to n_runs - 1 do
                  let w_idx = r / 30 and bit = 1 lsl (r mod 30) in
                  if pass_mask.(w_idx) land bit <> 0 then begin
                    let fl, _ = runs.(r) in
                    let l = layers.(fl) in
                    if
                      is_water_fill l && accept l
                      && cam.zoom >=. l.paint.min_zoom
                    then begin
                      (* Pools have their own outline and little room for a
                         shadow. Scale the stencil shift and ink together. *)
                      let scale =
                        if t.pool_class.(l.cls) then pool_scale else 1.
                      in
                      let dx = dx *. scale and dy = dy *. scale in
                      if (not shifted) && scale <>. !ink_scale then begin
                        Line_program.set_colour gl t.flat_fp.f_colour
                          { col with a = col.a *. scale };
                        ink_scale := scale
                      end;
                      let key = (l.cls * m.buckets) + l.bucket in
                      let z_rim = ndc_z_f (eff_r r l +. 0.15) in
                      List.iter
                        (fun c ->
                          if (chunk_mask c).(w_idx) land bit <> 0 then
                            match (c.groups.(key), c.elements) with
                            | Some gr, Some (buf, ty, size)
                              when gr.index_count > 0 ->
                                let cx, cy = centre c in
                                let wx = if shifted then cx -. dx else cx
                                and wy = if shifted then cy +. dy else cy in
                                if
                                  gr.max_x >=. wx -. fill_hw
                                  && gr.min_x <=. wx +. fill_hw
                                  && gr.max_y >=. wy -. fill_hh
                                  && gr.min_y <=. wy +. fill_hh
                                then begin
                                  if not !used then begin
                                    gl##clearStencil 0;
                                    gl##clear gl##._STENCIL_BUFFER_BIT_;
                                    gl##enable gl##._STENCIL_TEST_;
                                    gl##stencilMask 0xff;
                                    gl##stencilFunc gl##._ALWAYS 1 0xff;
                                    gl##stencilOp gl##._KEEP gl##._KEEP
                                      gl##._REPLACE;
                                    gl##colorMask Js._false Js._false Js._false
                                      Js._false;
                                    gl##disable gl##._DEPTH_TEST_;
                                    use `Flat_fill;
                                    Line_program.set_colour gl
                                      t.flat_fp.f_colour col;
                                    used := true
                                  end;
                                  gl##bindTexture gl##._TEXTURE_2D_ c.texture;
                                  gl##bindBuffer gl##._ELEMENT_ARRAY_BUFFER_ buf;
                                  gl##uniform1f t.flat_fp.f_depth
                                    (Js.float (if shifted then 0. else z_rim));
                                  gl##uniform2f t.flat_fp.f_centre (Js.float wx)
                                    (Js.float wy);
                                  gl##drawElements gl##._TRIANGLES
                                    gr.index_count ty (size * gr.index_first);
                                  incr calls;
                                  triangles := !triangles + (gr.index_count / 3)
                                end
                            | _ -> ())
                        chunks
                    end
                  end
                done
              in
              draw_water_fills ~shifted:true;
              if !used then begin
                gl##colorMask Js._true Js._true Js._true Js._true;
                gl##enable gl##._DEPTH_TEST_;
                gl##stencilFunc gl##._NOTEQUAL 1 0xff;
                gl##stencilOp gl##._KEEP gl##._KEEP gl##._REPLACE;
                draw_water_fills ~shifted:false;
                gl##disable gl##._STENCIL_TEST_
              end
            in
            set_ground_blend ~shaded:false;
            (* Recessed top-left embankment shadow inside water: W \ W_down_right. *)
            let wfade = Float.min 1. ((cam.zoom -. 13.5) /. 1.5) in
            let wshift =
              Float.min 3.4 (1.6 +. ((cam.zoom -. 13.5) *. 0.45)) *. cam.dpr
            in
            let wcol : Map_pack.colour =
              match t.theme with
              | Map_theme.Dark ->
                  { r = 0.01; g = 0.03; b = 0.07; a = 0.48 *. wfade }
              | _ -> { r = 0.08; g = 0.28; b = 0.40; a = 0.22 *. wfade }
            in
            draw_rim ~pool_scale:0.5
              ~dx:(wshift *. 0.85 /. ppu)
              ~dy:(wshift /. ppu) wcol;
            (* Subtle sunlit bottom-right waterline highlight: W \ W_up_left. *)
            if cam.zoom >=. 14.5 then begin
              let gfade = Float.min 1. ((cam.zoom -. 14.5) /. 1.0) in
              let gshift =
                Float.min 1.35 (0.85 +. ((cam.zoom -. 14.5) *. 0.2)) *. cam.dpr
              in
              let gcol : Map_pack.colour =
                match t.theme with
                | Map_theme.Dark ->
                    { r = 0.42; g = 0.66; b = 0.86; a = 0.16 *. gfade }
                | _ -> { r = 0.96; g = 0.99; b = 1.0; a = 0.36 *. gfade }
              in
              draw_rim ~dx:(-.gshift *. 0.85 /. ppu) ~dy:(-.gshift /. ppu) gcol
            end
          end
        in
        let draw_building_shadows () =
          if
            t.shadows
            && (not (tall t))
            && first_bldg_r >= 0 && cam.zoom >=. 15.5
            && List.memq Map_pack.Triangles t.kinds
          then begin
            let fade = Float.min 1. ((cam.zoom -. 15.5) /. 0.7) in
            let shift_px =
              Float.min 3.2 (1.6 +. ((cam.zoom -. 15.5) *. 0.65)) *. cam.dpr
            in
            let shadow_alpha =
              (match t.theme with Map_theme.Dark -> 0.30 | _ -> 0.16) *. fade
            in
            let shadow_col : Map_pack.colour =
              { r = 0.06; g = 0.05; b = 0.04; a = shadow_alpha }
            in
            (* In front of [k] runs. *)
            let z_after k =
              if n_opaque > 0 then
                1. -. (2. *. (float k +. 0.5) /. float (n_runs + 2))
              else 0.
            in
            (* The heights of the buildings in view, from the lowest. *)
            let heights =
              List.filter
                (fun h ->
                  let rec any r =
                    r <= last_bldg_r
                    && ((pass_mask.(r / 30) land (1 lsl (r mod 30)) <> 0
                        &&
                        let l = layers.(fst runs.(r)) in
                        is_building_fill l && accept l
                        && same_height (building_height m l) h)
                       || any (r + 1))
                  in
                  any first_bldg_r)
                building_heights
            in
            (* The buildings of a height, moved by [shift] pixels away from the light. *)
            let draw_height h ~shift ~start =
              let dy = shift /. ppu in
              let dx, dy = on_ground (0.85 *. dy) dy in
              for r = first_bldg_r to last_bldg_r do
                let w_idx = r / 30 and bit = 1 lsl (r mod 30) in
                if pass_mask.(w_idx) land bit <> 0 then begin
                  let fl, _ = runs.(r) in
                  let l = layers.(fl) in
                  if
                    is_building_fill l && accept l
                    && same_height (building_height m l) h
                    && cam.zoom >=. l.paint.min_zoom
                  then
                    let key = (l.cls * m.buckets) + l.bucket in
                    List.iter
                      (fun c ->
                        if (chunk_mask c).(w_idx) land bit <> 0 then
                          match (c.groups.(key), c.elements) with
                          | Some gr, Some (buf, ty, size)
                            when gr.index_count > 0 ->
                              let cx, cy = centre c in
                              let sx = cx -. dx and sy = cy +. dy in
                              if
                                gr.max_x >=. sx -. fill_hw
                                && gr.min_x <=. sx +. fill_hw
                                && gr.max_y >=. sy -. fill_hh
                                && gr.min_y <=. sy +. fill_hh
                              then begin
                                start ();
                                gl##bindTexture gl##._TEXTURE_2D_ c.texture;
                                gl##bindBuffer gl##._ELEMENT_ARRAY_BUFFER_ buf;
                                gl##uniform2f t.flat_fp.f_centre (Js.float sx)
                                  (Js.float sy);
                                gl##drawElements gl##._TRIANGLES gr.index_count
                                  ty (size * gr.index_first);
                                incr calls;
                                triangles := !triangles + (gr.index_count / 3)
                              end
                          | _ -> ())
                      chunks
                end
              done
            in
            let ink depth =
              set_ground_blend ~shaded:true;
              use `Flat_fill;
              Line_program.set_colour gl t.flat_fp.f_colour shadow_col;
              gl##uniform1f t.flat_fp.f_depth (Js.float depth)
            in
            let ground = z_after first_bldg_r in
            if not t.depth then begin
              ink ground;
              List.iter
                (fun h ->
                  draw_height h
                    ~shift:(shift_px *. shadow_length h)
                    ~start:ignore)
                heights
            end
            else begin
              (* What is seen at each pixel, in the stencil: 0 the ground, else the
                 rank of a building's height, the highest where they overlap. A
                 shadow falls on what is lower, as long as the difference of height;
                 the top bit marks a pixel in the shade: it gets no darker. *)
              let used = ref false in
              gl##colorMask Js._false Js._false Js._false Js._false;
              List.iteri
                (fun i h ->
                  draw_height h ~shift:0. ~start:(fun () ->
                      if not !used then begin
                        used := true;
                        gl##clearStencil 0;
                        gl##stencilMask 0xff;
                        gl##clear gl##._STENCIL_BUFFER_BIT_;
                        gl##enable gl##._STENCIL_TEST_;
                        gl##stencilOp gl##._KEEP gl##._KEEP gl##._REPLACE;
                        gl##disable gl##._DEPTH_TEST_;
                        use `Flat_fill
                      end;
                      gl##stencilFunc gl##._ALWAYS (i + 1) 0xff))
                heights;
              gl##colorMask Js._true Js._true Js._true Js._true;
              (* A building out of the view may have its shadow in it. *)
              if not !used then begin
                gl##clearStencil 0;
                gl##stencilMask 0xff;
                gl##clear gl##._STENCIL_BUFFER_BIT_;
                gl##enable gl##._STENCIL_TEST_
              end;
              if n_opaque > 0 then gl##enable gl##._DEPTH_TEST_;
              gl##stencilMask 0x80;
              gl##stencilOp gl##._KEEP gl##._KEEP gl##._INVERT;
              (* The shadows on what has this rank; [length]: how far that of each
                 building goes there. A long one is drawn in several steps, or it
                 would leave its building when this is narrow. *)
              let cast ~rank ~depth length =
                let started = ref false in
                List.iter
                  (fun h ->
                    let len = length h in
                    if len >. 0. then begin
                      if not !started then begin
                        started := true;
                        gl##stencilFunc gl##._EQUAL rank 0xff;
                        ink depth
                      end;
                      let steps = Float.to_int (Float.ceil (len /. 2.5)) in
                      for i = 1 to steps do
                        draw_height h
                          ~shift:(shift_px *. len *. float i /. float steps)
                          ~start:ignore
                      done
                    end)
                  heights
              in
              cast ~rank:0 ~depth:ground shadow_length;
              if n_opaque > 0 then begin
                let roofs = z_after (last_bldg_r + 1) in
                List.iteri
                  (fun i below ->
                    cast ~rank:(i + 1) ~depth:roofs (fun h ->
                        shadow_on_roof h ~below))
                  heights
              end;
              gl##stencilMask 0xff;
              gl##disable gl##._STENCIL_TEST_
            end;
            (* Sunlit ~1 px inner top-left roof bevel on high-zoom buildings:
               stencil out buildings shifted down-right by (bdx, bdy), then draw
               the unshifted building fills where stencil != 1, strictly in front
               of each building fill and behind its outline. Shared party walls
               between adjacent buildings are masked automatically, while outer
               top-left edges and sunlit courtyard rims catch the highlight. *)
            if t.depth && cam.zoom >=. 16.2 && n_opaque > 0 then begin
              let bf = Float.min 1. ((cam.zoom -. 16.2) /. 0.8) in
              let bshift = 1.6 *. cam.dpr in
              let bdx, bdy =
                on_ground (bshift *. 0.85 /. ppu) (bshift /. ppu)
              in
              let bcol : Map_pack.colour =
                match t.theme with
                | Map_theme.Dark ->
                    { r = 0.76; g = 0.84; b = 0.98; a = 0.24 *. bf }
                | _ -> { r = 1.0; g = 0.99; b = 0.95; a = 0.58 *. bf }
              in
              let used_bevel = ref false in
              let draw_bldg_fills ~shifted =
                for r = first_bldg_r to last_bldg_r do
                  let w_idx = r / 30 and bit = 1 lsl (r mod 30) in
                  if pass_mask.(w_idx) land bit <> 0 then begin
                    let fl, _ = runs.(r) in
                    let l = layers.(fl) in
                    if
                      is_building_fill l && accept l
                      && cam.zoom >=. l.paint.min_zoom
                    then begin
                      let key = (l.cls * m.buckets) + l.bucket in
                      let z_bevel =
                        1. -. (2. *. (float r +. 1.5) /. float (n_runs + 2))
                      in
                      List.iter
                        (fun c ->
                          if (chunk_mask c).(w_idx) land bit <> 0 then
                            match (c.groups.(key), c.elements) with
                            | Some gr, Some (buf, ty, size)
                              when gr.index_count > 0 ->
                                let cx, cy = centre c in
                                let bx = if shifted then cx -. bdx else cx
                                and by = if shifted then cy +. bdy else cy in
                                if
                                  gr.max_x >=. bx -. fill_hw
                                  && gr.min_x <=. bx +. fill_hw
                                  && gr.max_y >=. by -. fill_hh
                                  && gr.min_y <=. by +. fill_hh
                                then begin
                                  if not !used_bevel then begin
                                    gl##clearStencil 0;
                                    gl##clear gl##._STENCIL_BUFFER_BIT_;
                                    gl##enable gl##._STENCIL_TEST_;
                                    gl##stencilMask 0xff;
                                    gl##stencilFunc gl##._ALWAYS 1 0xff;
                                    gl##stencilOp gl##._KEEP gl##._KEEP
                                      gl##._REPLACE;
                                    gl##colorMask Js._false Js._false Js._false
                                      Js._false;
                                    gl##disable gl##._DEPTH_TEST_;
                                    use `Flat_fill;
                                    Line_program.set_colour gl
                                      t.flat_fp.f_colour bcol;
                                    used_bevel := true
                                  end;
                                  gl##bindTexture gl##._TEXTURE_2D_ c.texture;
                                  gl##bindBuffer gl##._ELEMENT_ARRAY_BUFFER_ buf;
                                  gl##uniform1f t.flat_fp.f_depth
                                    (Js.float (if shifted then 0. else z_bevel));
                                  gl##uniform2f t.flat_fp.f_centre (Js.float bx)
                                    (Js.float by);
                                  gl##drawElements gl##._TRIANGLES
                                    gr.index_count ty (size * gr.index_first);
                                  incr calls;
                                  triangles := !triangles + (gr.index_count / 3)
                                end
                            | _ -> ())
                        chunks
                    end
                  end
                done
              in
              draw_bldg_fills ~shifted:true;
              if !used_bevel then begin
                gl##colorMask Js._true Js._true Js._true Js._true;
                gl##enable gl##._DEPTH_TEST_;
                gl##stencilFunc gl##._NOTEQUAL 1 0xff;
                gl##stencilOp gl##._KEEP gl##._KEEP gl##._REPLACE;
                draw_bldg_fills ~shifted:false;
                gl##disable gl##._STENCIL_TEST_
              end
            end
          end
        in
        let run_one r =
          if not prepare then begin
            if r = last_landcover_r + 1 then draw_inline_relief ();
            if r = first_water_r then draw_water_depth ();
            if r = first_bldg_r then draw_building_shadows ();
            if r = shore_r + 1 then draw_shore ();
            if r = first_local_r then hide_shore_boundaries ()
          end;
          let w_idx = r / 30 and bit = 1 lsl (r mod 30) in
          if pass_mask.(w_idx) land bit <> 0 then begin
            let first_layer, last = runs.(r) in
            let l = layers.(first_layer) in
            let zoom_ok =
              if l.kind == Segments then line_zoom >=. l.paint.min_zoom
              else cam.zoom >=. l.paint.min_zoom
            in
            let casing_ok =
              l.pass != Casing
              || t.casing
                 && (lod_bias <=. 0.
                    || Appear.width_px t.appear m.frame l ~zoom:cam.zoom
                       *. cam.dpr
                       >=. 2.5)
            in
            if
              accept l && zoom_ok && l.paint.colour.a >. 0.
              && List.memq l.kind t.kinds && casing_ok && arrows_drawn l
              && (coastline >. 0. || not (is_coastline l))
              && (l.kind == Triangles
                 || Appear.width_px t.appear m.frame l ~zoom:cam.zoom >. 0.)
              (* An ornament is drawn dashed or not at all (dash=0); a pattern layer
                 not at all with pattern=0. *)
              && (t.patterns || Option.is_none l.paint.pattern)
              && (t.offsets || Option.is_none l.paint.offset)
              &&
              match l.paint.dash with
              | Some { ornament = true; _ } ->
                  t.dashed.((l.cls * m.buckets) + l.bucket)
              | _ -> true
            then begin
              let run_shaded = landcover l in
              if not prepare then set_ground_blend ~shaded:run_shaded;
              let key = (l.cls * m.buckets) + l.bucket in
              (* A fade from min_zoom (buildings): the colour's alpha. *)
              let colour =
                let base =
                  let cls =
                    if l.cls >= 0 && l.cls < Array.length m.classes then
                      m.classes.(l.cls)
                    else ""
                  in
                  Map_theme.layer_colour t.theme cls l ~zoom:cam.zoom
                in
                let o = Map_pack.opacity l.paint ~zoom:cam.zoom in
                let o =
                  (* The dots of a line of trees give way to the trees. *)
                  if t.row_codes.(l.cls) >= 0 then
                    o *. (1. -. Tree_layer.opacity ~zoom:cam.zoom)
                  else if is_coastline l && Option.is_none sea_colour then
                    o *. coastline
                  else o
                in
                let base =
                  match sea_colour with
                  | Some sea when is_coastline l ->
                      let mix a b = b +. (coastline *. (a -. b)) in
                      {
                        base with
                        r = mix base.r sea.r;
                        g = mix base.g sea.g;
                        b = mix base.b sea.b;
                      }
                  | _ -> base
                in
                if o >=. 1. then base else { base with a = base.a *. o }
              in
              let z = if n_opaque > 0 then ndc_z r else 0. in
              match l.kind with
              (* At the start of a fade, nothing to see on a screen of 8 bits a
                 channel: a stroke would still take a pass over the whole screen. *)
              | _ when colour.a <. 1. /. 512. -> ()
              | _ when prepare && not (l.kind == Segments && colour.a <. 0.999)
                ->
                  ()
              | Triangles ->
                  if
                    not
                      (n_opaque > 0
                      && Option.is_none l.paint.pattern
                      && colour.a >=. 1.)
                  then begin
                    let first = ref true in
                    List.iter
                      (fun c ->
                        if (chunk_mask c).(w_idx) land bit <> 0 then
                          match (c.groups.(key), c.elements) with
                          | Some gr, Some (buf, ty, size)
                            when gr.index_count > 0 ->
                              let cx, cy = centre c in
                              if
                                gr.max_x >=. cx -. fill_hw
                                && gr.min_x <=. cx +. fill_hw
                                && gr.max_y >=. cy -. fill_hh
                                && gr.min_y <=. cy +. fill_hh
                              then begin
                                let fp =
                                  match l.paint.pattern with
                                  | None ->
                                      let tag, fp, rgba =
                                        if kinds then
                                          ( `Flat_fill,
                                            t.flat_fp,
                                            kinds_rgba key colour )
                                        else if
                                          colour.a <. 1. || not t.has_grain
                                        then
                                          ( `Flat_fill,
                                            t.flat_fp,
                                            Line_program.premultiplied colour )
                                        else if is_landcover_key key then
                                          ( `Fill,
                                            Lazy.force t.fp,
                                            fill_rgba key colour )
                                        else
                                          ( `Plain_fill,
                                            Lazy.force t.plain_fp,
                                            fill_rgba key colour )
                                      in
                                      use tag;
                                      if !first then begin
                                        set_fill_on fp rgba;
                                        gl##uniform1f fp.f_depth (Js.float z)
                                      end;
                                      fp
                                  | Some q ->
                                      let pat = Lazy.force t.pat in
                                      use `Pattern;
                                      if !first then begin
                                        set_pattern q colour;
                                        gl##uniform1f pat.pp.f_depth
                                          (Js.float z)
                                      end;
                                      pat.pp
                                in
                                first := false;
                                gl##bindTexture gl##._TEXTURE_2D_ c.texture;
                                gl##bindBuffer gl##._ELEMENT_ARRAY_BUFFER_ buf;
                                gl##uniform2f fp.f_centre (Js.float cx)
                                  (Js.float cy);
                                gl##drawElements gl##._TRIANGLES gr.index_count
                                  ty (size * gr.index_first);
                                incr calls;
                                triangles := !triangles + (gr.index_count / 3)
                              end
                          | _ -> ())
                      chunks
                  end
              | Segments ->
                  let crossing =
                    if l.cls >= 0 && String.equal m.classes.(l.cls) "crossing"
                    then Some cam.dpr
                    else None
                  in
                  let half =
                    match crossing with
                    | Some dpr ->
                        (* Short of the edges of the road: its curve is not
                           exactly through the crossing's place. *)
                        let half =
                          Map_pack.width_px m.frame l.paint ~zoom:cam.zoom
                          *. dpr /. 2.
                        in
                        half -. Float.max dpr (0.14 *. half)
                    | None ->
                        Appear.width_px t.appear m.frame l ~zoom:cam.zoom
                        *. cam.dpr /. 2.
                  in
                  (* Hedges turn leafy as the trees appear, at their size on the
                     ground. *)
                  let leafy =
                    if
                      l.cls >= 0 && l.pass == Inline
                      && String.equal m.classes.(l.cls) "hedge"
                      && colour.a >=. 1.
                    then Tree_layer.opacity ~zoom:cam.zoom
                    else 0.
                  in
                  let hedge = leafy >. 0. in
                  let hedge_flat = hedge && stage != Ground in
                  let half =
                    if hedge then
                      half
                      +. leafy
                         *. Float.max 0.
                              ((0.6 *. Tree_layer.ground m.frame cam.cy *. ppu)
                              -. half)
                    else half
                  in
                  let stroke_half =
                    if hedge && stage == Ground then
                      Float.min half
                        (0.42 *. Tree_layer.ground m.frame cam.cy *. ppu)
                    else half
                  in
                  let colour =
                    if hedge then
                      let g = Tree_layer.leaves t.theme in
                      let mix a b = a +. (leafy *. (b -. a)) in
                      let shade = if stage == Ground then 0.82 else 1. in
                      {
                        colour with
                        r = mix colour.r (g.r *. shade);
                        g = mix colour.g (g.g *. shade);
                        b = mix colour.b (g.b *. shade);
                      }
                    else colour
                  in
                  (* Translucent strokes (e.g. protected_area, fading strokes): accumulate
                     union SDF coverage in a channel of an FBO with gl.MAX so overlapping segments
                     and vertex joins never stack alpha, then composite once at [z]. They
                     are prepared before the frame, but for those without room. *)
                  let translucent =
                    colour.a <. 0.999
                    && (not (double_arrows l))
                    && Option.is_none crossing
                  in
                  let stroke =
                    if
                      cover >. 0. && Option.is_some t.river && colour.a >=. 1.
                      && is_river m.classes.(l.cls)
                    then `River
                    else `Line
                  in
                  let ready =
                    if prepare || not translucent then `No
                    else
                      match Hashtbl.find_opt prepared (pass, r) with
                      | Some (Some (i, channel, box)) -> `At (i, channel, box)
                      | Some None -> `No
                      | None -> `Nothing
                  in
                  let stroked = match ready with `No -> chunks | _ -> [] in
                  (* Without room: only noted. *)
                  let full = prepare && !n_prepared >= 4 * cov_ahead in
                  let stroked =
                    if not (prepare && ((not translucent) || full)) then stroked
                    else begin
                      if translucent then
                        Hashtbl.replace prepared (pass, r) None;
                      []
                    end
                  in
                  let cov_ct = ref None and cov_box = [| bw; bh; 0; 0 |] in
                  let begin_ahead () =
                    let i = !n_prepared / 4 and channel = !n_prepared land 3 in
                    match ensure_cov t i bw bh with
                    | None -> Hashtbl.replace prepared (pass, r) None
                    | Some ct ->
                        cov_ct := Some ct;
                        incr n_prepared;
                        Hashtbl.replace prepared (pass, r)
                          (Some (i, channel, cov_box));
                        current := `None;
                        let on c = Js.bool (c = channel) in
                        gl##bindFramebuffer gl##._FRAMEBUFFER ct.fbo;
                        gl##viewport 0 0 bw bh;
                        gl##disable gl##._DEPTH_TEST_;
                        gl##enable gl##._BLEND;
                        gl##blendFunc gl##._ONE gl##._ONE_MINUS_SRC_ALPHA_;
                        blend_state := 0;
                        gl##blendEquation t.blend_max;
                        if channel = 0 then begin
                          gl##colorMask Js._true Js._true Js._true Js._true;
                          gl##clearColor (Js.float 0.) (Js.float 0.)
                            (Js.float 0.) (Js.float 0.);
                          gl##clear gl##._COLOR_BUFFER_BIT_
                        end;
                        gl##colorMask (on 0) (on 1) (on 2) (on 3)
                  in
                  let begin_cov () =
                    if translucent && Option.is_none !cov_ct then
                      if prepare then begin_ahead ()
                      else
                        match ensure_cov t cov_ahead bw bh with
                        | None -> ()
                        | Some ct ->
                            cov_ct := Some ct;
                            current := `None;
                            if n_opaque > 0 then gl##disable gl##._DEPTH_TEST_;
                            gl##bindFramebuffer gl##._FRAMEBUFFER ct.fbo;
                            gl##clearColor (Js.float 0.) (Js.float 0.)
                              (Js.float 0.) (Js.float 0.);
                            gl##clear gl##._COLOR_BUFFER_BIT_;
                            gl##blendEquation t.blend_max
                  in
                  let seg_colour () =
                    if Option.is_some !cov_ct then cov_white else colour
                  and seg_depth () = if Option.is_some !cov_ct then 0. else z in
                  (* Beside the line (a cycle lane at a road's edge): device pixels to
                     its left. *)
                  let offset =
                    Option.map
                      (fun o ->
                        Map_pack.offset_px m.frame o ~zoom:cam.zoom *. cam.dpr)
                      l.paint.offset
                  in
                  let off_abs =
                    match offset with Some o -> Float.abs o | None -> 0.
                  in
                  (* Conservative margin in Mercator metres for stroke width, outer
                     miter limit (2 * |offset|), and AA halo. *)
                  let pad_px = half +. (2. *. off_abs) +. 6. in
                  let pad_m = pad_px /. ppu in
                  let grow_cov_box cx cy x0 y0 x1 y1 =
                    if translucent then begin
                      let mx = (0.5 *. (x0 +. x1)) -. cx
                      and my = (0.5 *. (y0 +. y1)) -. cy
                      and ex = 0.5 *. (x1 -. x0)
                      and ey = 0.5 *. (y1 -. y0) in
                      let tx, ty = Camera.turn cam (mx *. ppu) (my *. ppu) in
                      let ac = Float.abs cam.cos and as_ = Float.abs cam.sin in
                      let rx = (((ac *. ex) +. (as_ *. ey)) *. ppu) +. pad_px
                      and ry = (((as_ *. ex) +. (ac *. ey)) *. ppu) +. pad_px in
                      let px0 =
                        max 0
                          (int_of_float (Float.floor ((0.5 *. w) +. tx -. rx)))
                      and px1 =
                        min bw
                          (int_of_float (Float.ceil ((0.5 *. w) +. tx +. rx)))
                      and py0 =
                        max 0
                          (int_of_float (Float.floor ((0.5 *. h) +. ty -. ry)))
                      and py1 =
                        min bh
                          (int_of_float (Float.ceil ((0.5 *. h) +. ty +. ry)))
                      in
                      if px0 < cov_box.(0) then cov_box.(0) <- px0;
                      if py0 < cov_box.(1) then cov_box.(1) <- py0;
                      if px1 > cov_box.(2) then cov_box.(2) <- px1;
                      if py1 > cov_box.(3) then cov_box.(3) <- py1
                    end
                  in
                  let hw_pad = half_w_m +. pad_m
                  and hh_pad = half_h_m +. pad_m in
                  (* A dashed layer (Dash): its pattern at this zoom, from the
                     stroke's width at the zoom step's integer zoom. *)
                  let dash =
                    match l.paint.dash with
                    | Some d
                      when l.pass != Arrows
                           && t.dashed.((l.cls * m.buckets) + l.bucket) ->
                        (* Round-capped dashes (dots) add one full stroke width to
                           each dash via their two semicircular caps; ensure the gap
                           scales with stroke width so dots never crowd or merge as
                           metre-scaled lines widen on zoom-in. *)
                        let d =
                          if d.round && d.gap_w =. 0. then
                            { d with gap_w = 2.2 }
                          else d
                        in
                        let period, fraction =
                          Dash.pattern d
                            ~width:(fun zoom ->
                              Map_pack.width_px m.frame l.paint ~zoom)
                            ~dpr:cam.dpr ~zoom:cam.zoom
                        in
                        Some
                          {
                            Line_program.period;
                            fraction;
                            round = d.round;
                            fit = t.dash_fit;
                          }
                    | _ -> None
                  in
                  let draw_offset_slices c cx cy key lj slices =
                    let slices = kept_slices c lj slices in
                    match c.offset_tex with
                    | None -> ()
                    | Some (otex, owidth) ->
                        begin_cov ();
                        use `Line;
                        Line_program.set_centre t.line cx cy;
                        (match (dash, c.distances) with
                        | Some _, Some (texture, width) ->
                            Line_program.bind_distances t.line ~texture ~width
                        | _ -> ());
                        let sc = seg_colour () and sd = seg_depth () in
                        List.iter
                          (fun s ->
                            if s.s_wrapped then
                              Line_program.bind_points t.line ~texture:otex
                                ~width:owidth
                            else
                              Line_program.bind_points t.line ~texture:c.texture
                                ~width:c.width;
                            let dash =
                              match (dash, c.distances) with
                              | Some d, Some _ ->
                                  let sh =
                                    if s.s_wrapped then
                                      c.dist_shift.(key) + s.s_orig_first
                                      - s.s_first
                                    else c.dist_shift.(key)
                                  in
                                  Some (d, sh)
                              | _ -> None
                            in
                            Line_program.draw t.line ~butt:(butt l)
                              ~wrapped:s.s_wrapped ?arrows:(arrows l)
                              ~double_arrows:(double_arrows l) ?dash ?offset
                              ~depth:sd ~first:s.s_first ~count:s.s_count
                              ~colour:sc ~half_width:half;
                            incr calls;
                            segments := !segments + s.s_count - 1)
                          slices
                  in
                  let is_bridge_shadow =
                    t.shadows && t.layering && cam.zoom >=. 14.5
                    && Option.is_none offset && (not translucent)
                    && (not prepare)
                    && level m l > 0
                    && (l.pass == Casing
                       || (l.pass == Inline && is_rail_cls l.cls))
                  in
                  if is_bridge_shadow then begin
                    let fade = Float.min 1. ((cam.zoom -. 14.5) /. 0.7) in
                    let spread =
                      Float.min 4.8 (2.2 +. ((cam.zoom -. 14.5) *. 0.8))
                      *. cam.dpr
                    in
                    let shadow_col : Map_pack.colour =
                      {
                        r = 0.05;
                        g = 0.05;
                        b = 0.07;
                        a =
                          (match t.theme with
                            | Map_theme.Dark -> 0.44
                            | _ -> 0.24)
                          *. fade;
                      }
                    in
                    let pad_s = (half +. (1.5 *. spread) +. 4.) /. ppu in
                    let hws = half_w_m +. pad_s and hhs = half_h_m +. pad_s in
                    let used_bs = ref false in
                    let begin_bs () =
                      if not !used_bs then begin
                        set_ground_blend ~shaded:true;
                        if t.depth then begin
                          gl##clearStencil 0;
                          gl##clear gl##._STENCIL_BUFFER_BIT_;
                          gl##enable gl##._STENCIL_TEST_;
                          gl##stencilMask 0xff;
                          gl##stencilFunc gl##._NOTEQUAL 1 0xff;
                          gl##stencilOp gl##._KEEP gl##._KEEP gl##._REPLACE
                        end;
                        use `Line;
                        used_bs := true
                      end
                    in
                    List.iter
                      (fun c ->
                        if (chunk_mask c).(w_idx) land bit <> 0 then begin
                          let cx, cy = centre c in
                          let vx0 = cx -. hws
                          and vx1 = cx +. hws
                          and vy0 = cy -. hhs
                          and vy1 = cy +. hhs in
                          let draw_range first count =
                            begin_bs ();
                            Line_program.bind_points t.line ~texture:c.texture
                              ~width:c.width;
                            Line_program.set_centre t.line cx cy;
                            Line_program.draw t.line ~butt:true
                              ~bridge_shadow:spread ~depth:z ~first ~count
                              ~colour:shadow_col ~half_width:half;
                            incr calls;
                            segments := !segments + count - 1
                          in
                          if first_layer = last then
                            match c.groups.(key) with
                            | Some gr
                              when gr.point_count > 1 && gr.max_x >=. vx0
                                   && gr.min_x <=. vx1 && gr.max_y >=. vy0
                                   && gr.min_y <=. vy1 ->
                                List.iter
                                  (fun (f, n) -> draw_range f n)
                                  (kept_seg_ranges c l gr)
                            | _ -> ()
                          else
                            let ranges = ref [] in
                            for j = first_layer to last do
                              let lj = layers.(j) in
                              let k = (lj.cls * m.buckets) + lj.bucket in
                              match c.groups.(k) with
                              | Some gr
                                when gr.point_count > 1 && gr.max_x >=. vx0
                                     && gr.min_x <=. vx1 && gr.max_y >=. vy0
                                     && gr.min_y <=. vy1 ->
                                  List.iter
                                    (fun (pf, pc) ->
                                      match !ranges with
                                      | (f, n) :: rest when f + n = pf ->
                                          ranges := (f, n + pc) :: rest
                                      | rs -> ranges := (pf, pc) :: rs)
                                    (kept_seg_ranges c lj gr)
                              | _ -> ()
                            done;
                            List.iter
                              (fun (f, n) -> draw_range f n)
                              (List.rev !ranges)
                        end)
                      chunks;
                    if !used_bs && t.depth then gl##disable gl##._STENCIL_TEST_;
                    if !used_bs then set_ground_blend ~shaded:run_shaded
                  end;
                  if hedge && t.shadows && t.depth && first_bldg_r >= 0 then begin
                    set_ground_blend ~shaded:true;
                    (* On the ground: behind the buildings. *)
                    let shift = 0.7 *. half /. ppu in
                    let dx, dy = on_ground (0.85 *. shift) shift in
                    let col : Map_pack.colour =
                      {
                        r = 0.;
                        g = 0.;
                        b = 0.;
                        a = Tree_layer.shadow t.theme *. leafy;
                      }
                    in
                    let depth =
                      if n_opaque > 0 then
                        1.
                        -. 2.
                           *. (float first_bldg_r +. 0.5)
                           /. float (n_runs + 2)
                      else 0.
                    in
                    gl##clearStencil 0;
                    gl##stencilMask 0xff;
                    gl##clear gl##._STENCIL_BUFFER_BIT_;
                    gl##enable gl##._STENCIL_TEST_;
                    gl##stencilFunc gl##._NOTEQUAL 1 0xff;
                    gl##stencilOp gl##._KEEP gl##._KEEP gl##._REPLACE;
                    use `Line;
                    List.iter
                      (fun c ->
                        if (chunk_mask c).(w_idx) land bit <> 0 then
                          let cx, cy = centre c in
                          for j = first_layer to last do
                            let lj = layers.(j) in
                            match
                              c.groups.((lj.cls * m.buckets) + lj.bucket)
                            with
                            | Some gr
                              when gr.point_count > 1
                                   && gr.max_x >=. cx -. hw_pad -. shift
                                   && gr.min_x <=. cx +. hw_pad +. shift
                                   && gr.max_y >=. cy -. hh_pad -. shift
                                   && gr.min_y <=. cy +. hh_pad +. shift ->
                                Line_program.bind_points t.line
                                  ~texture:c.texture ~width:c.width;
                                Line_program.set_centre t.line (cx -. dx)
                                  (cy +. dy);
                                Line_program.draw t.line ~depth
                                  ~first:gr.point_first ~count:gr.point_count
                                  ~colour:col ~half_width:half;
                                incr calls;
                                segments := !segments + gr.point_count - 1
                            | _ -> ()
                          done)
                      chunks;
                    gl##disable gl##._STENCIL_TEST_;
                    set_ground_blend ~shaded:run_shaded
                  end;
                  let is_tunnel_portal =
                    t.shadows && cam.zoom >=. 15.0 && Option.is_none offset
                    && l.pass == Casing && l.cls >= 0
                    && l.cls < Array.length m.classes
                    &&
                    match m.classes.(l.cls) with
                    | "tunnel_major" | "tunnel_minor" | "footway" | "sidewalk"
                    | "alpine_path" | "cycle_path" | "tunnel_footway" ->
                        true
                    | _ -> false
                  in
                  List.iter
                    (fun c ->
                      if (chunk_mask c).(w_idx) land bit <> 0 then begin
                        let cx, cy = centre c in
                        let vx0 = cx -. hw_pad
                        and vx1 = cx +. hw_pad
                        and vy0 = cy -. hh_pad
                        and vy1 = cy +. hh_pad in
                        if first_layer = last then
                          match c.groups.(key) with
                          | Some gr
                            when gr.point_count > 1 && gr.max_x >=. vx0
                                 && gr.min_x <=. vx1 && gr.max_y >=. vy0
                                 && gr.min_y <=. vy1 -> (
                              match (offset, gr.offset_slices) with
                              | Some _, Some slices ->
                                  if
                                    not (List.is_empty (kept_seg_ranges c l gr))
                                  then begin
                                    grow_cov_box cx cy gr.min_x gr.min_y
                                      gr.max_x gr.max_y;
                                    draw_offset_slices c cx cy key l slices
                                  end
                              | _ ->
                                  let seg_ranges =
                                    match gr.route_ranges with
                                    | [] ->
                                        List.map
                                          (fun (f, n) -> (key, f, n))
                                          (kept_seg_ranges c l gr)
                                    | ranges ->
                                        List.concat_map
                                          (fun r ->
                                            let b = r.bounds in
                                            (* Drawn on the deck of a bridge lifted. *)
                                            let skips =
                                              viaduct_key_skips c r.source_key
                                            in
                                            if
                                              b.max_x >=. vx0 && b.min_x <=. vx1
                                              && b.max_y >=. vy0
                                              && b.min_y <=. vy1
                                            then
                                              List.map
                                                (fun (f, n) ->
                                                  (r.source_key, f, n))
                                                (subtract_ranges ~first:r.start
                                                   ~count:r.count skips)
                                            else [])
                                          ranges
                                  in
                                  if not (List.is_empty seg_ranges) then begin
                                    grow_cov_box cx cy gr.min_x gr.min_y
                                      gr.max_x gr.max_y;
                                    begin_cov ();
                                    use stroke;
                                    Line_program.bind_points t.line
                                      ~texture:c.texture ~width:c.width;
                                    Line_program.set_centre t.line cx cy;
                                    (* Arrows are never coalesced with another layer.
                                       Let the segment containing each centre draw it. *)
                                    let arrow_shift =
                                      match
                                        (l.pass, t.smoothing, c.distances)
                                      with
                                      | Arrows, Some s, Some (texture, width)
                                        when c.tier = s.smooth_tier
                                             && c.dist_shift.(key) <> min_int ->
                                          Line_program.bind_distances t.line
                                            ~texture ~width;
                                          Some c.dist_shift.(key)
                                      | _ -> None
                                    in
                                    (match (dash, c.distances) with
                                    | Some _, Some (texture, width) ->
                                        Line_program.bind_distances t.line
                                          ~texture ~width
                                    | _ -> ());
                                    let draw key first count =
                                      let dash =
                                        match (dash, c.distances) with
                                        | Some d, Some _ ->
                                            Some (d, c.dist_shift.(key))
                                        | _ -> None
                                      in
                                      Line_program.draw t.line ~butt:(butt l)
                                        ?arrows:(arrows l) ?arrow_shift
                                        ~double_arrows:(double_arrows l) ?dash
                                        ?offset ~depth:(seg_depth ()) ~first
                                        ~count ~colour:(seg_colour ())
                                        ~hedge:hedge_flat ?crossing
                                        ~half_width:stroke_half;
                                      incr calls;
                                      segments := !segments + count - 1
                                    in
                                    List.iter
                                      (fun (k, f, n) -> draw k f n)
                                      seg_ranges
                                  end)
                          | _ -> ()
                        else begin
                          (* The ranges of points to draw: the run's visible groups,
                             adjacent ones coalesced. *)
                          let ranges = ref [] in
                          for j = first_layer to last do
                            let lj = layers.(j) in
                            let key = (lj.cls * m.buckets) + lj.bucket in
                            match c.groups.(key) with
                            | Some gr
                              when gr.point_count > 1 && gr.max_x >=. vx0
                                   && gr.min_x <=. vx1 && gr.max_y >=. vy0
                                   && gr.min_y <=. vy1 ->
                                let kept = kept_seg_ranges c lj gr in
                                if not (List.is_empty kept) then begin
                                  grow_cov_box cx cy gr.min_x gr.min_y gr.max_x
                                    gr.max_y;
                                  match (offset, gr.offset_slices) with
                                  | Some _, Some slices ->
                                      draw_offset_slices c cx cy key lj slices
                                  | _ ->
                                      List.iter
                                        (fun (pf, pc) ->
                                          match !ranges with
                                          | (f, n, k) :: rest when f + n = pf ->
                                              ranges := (f, n + pc, k) :: rest
                                          | rs -> ranges := (pf, pc, key) :: rs)
                                        kept
                                end
                            | _ -> ()
                          done;
                          if not (List.is_empty !ranges) then begin
                            begin_cov ();
                            use stroke;
                            Line_program.bind_points t.line ~texture:c.texture
                              ~width:c.width;
                            Line_program.set_centre t.line cx cy;
                            (match (dash, c.distances) with
                            | Some _, Some (texture, width) ->
                                Line_program.bind_distances t.line ~texture
                                  ~width
                            | _ -> ());
                            let sc = seg_colour () and sd = seg_depth () in
                            List.iter
                              (fun (first, count, key) ->
                                let dash =
                                  match (dash, c.distances) with
                                  | Some d, Some _ ->
                                      Some (d, c.dist_shift.(key))
                                  | _ -> None
                                in
                                (* Bridges end square, so that their casing does not cut
                                   across the road they continue. *)
                                Line_program.draw t.line ~butt:(butt l)
                                  ?arrows:(arrows l)
                                  ~double_arrows:(double_arrows l) ?dash ?offset
                                  ~depth:sd ~first ~count ~colour:sc
                                  ~hedge:hedge_flat ?crossing
                                  ~half_width:stroke_half;
                                incr calls;
                                segments := !segments + count - 1)
                              (List.rev !ranges)
                          end
                        end
                      end)
                    stroked;
                  let composite ct channel box =
                    let x0 = box.(0)
                    and y0 = box.(1)
                    and x1 = box.(2)
                    and y1 = box.(3) in
                    if x1 > x0 && y1 > y0 then begin
                      let on c = Js.float (if c = channel then 1. else 0.) in
                      let partial =
                        not (x0 = 0 && y0 = 0 && x1 = bw && y1 = bh)
                      in
                      if partial then begin
                        gl##enable gl##._SCISSOR_TEST_;
                        gl##scissor x0 y0 (x1 - x0) (y1 - y0)
                      end;
                      gl##useProgram t.cov.cp;
                      gl##bindVertexArray t.vao;
                      gl##activeTexture gl##._TEXTURE0;
                      gl##bindTexture gl##._TEXTURE_2D_ ct.tex;
                      gl##uniform1f t.cov.c_depth (Js.float z);
                      Line_program.set_colour gl t.cov.c_colour colour;
                      gl##uniform4f t.cov.c_channel (on 0) (on 1) (on 2) (on 3);
                      gl##drawArrays gl##._TRIANGLES 0 3;
                      if partial then gl##disable gl##._SCISSOR_TEST_;
                      gl##bindTexture_ gl##._TEXTURE_2D_ Js.null;
                      current := `None;
                      incr calls
                    end
                  in
                  (match (ready, !cov_ct) with
                  | `At (i, channel, box), _ ->
                      Option.iter
                        (fun ct -> composite ct channel box)
                        t.cov_targets.(i)
                  | _, Some ct when not prepare ->
                      bind_target ();
                      gl##blendEquation gl##._FUNC_ADD_;
                      if n_opaque > 0 then gl##enable gl##._DEPTH_TEST_;
                      composite ct 0 cov_box
                  | _ -> ());
                  if is_tunnel_portal && not prepare then begin
                    let fade = Float.min 1. ((cam.zoom -. 15.0) /. 0.6) in
                    let portal_col : Map_pack.colour =
                      match t.theme with
                      | Map_theme.Dark ->
                          { r = 0.72; g = 0.75; b = 0.80; a = 0.60 *. fade }
                      | _ -> { r = 0.34; g = 0.32; b = 0.30; a = 0.58 *. fade }
                    in
                    let pad_p = (half +. (5. *. cam.dpr)) /. ppu in
                    let hwp = half_w_m +. pad_p and hhp = half_h_m +. pad_p in
                    List.iter
                      (fun c ->
                        if (chunk_mask c).(w_idx) land bit <> 0 then begin
                          let cx, cy = centre c in
                          let vx0 = cx -. hwp
                          and vx1 = cx +. hwp
                          and vy0 = cy -. hhp
                          and vy1 = cy +. hhp in
                          let draw_p first count =
                            use `Line;
                            Line_program.bind_points t.line ~texture:c.texture
                              ~width:c.width;
                            Line_program.set_centre t.line cx cy;
                            Line_program.draw t.line ~portals:cam.dpr ~depth:z
                              ~first ~count ~colour:portal_col ~half_width:half;
                            incr calls
                          in
                          if first_layer = last then
                            match c.groups.(key) with
                            | Some gr
                              when gr.point_count > 1 && gr.max_x >=. vx0
                                   && gr.min_x <=. vx1 && gr.max_y >=. vy0
                                   && gr.min_y <=. vy1 ->
                                draw_p gr.point_first gr.point_count
                            | _ -> ()
                          else
                            for j = first_layer to last do
                              let lj = layers.(j) in
                              let k = (lj.cls * m.buckets) + lj.bucket in
                              match c.groups.(k) with
                              | Some gr
                                when gr.point_count > 1 && gr.max_x >=. vx0
                                     && gr.min_x <=. vx1 && gr.max_y >=. vy0
                                     && gr.min_y <=. vy1 ->
                                  draw_p gr.point_first gr.point_count
                              | _ -> ()
                            done
                        end)
                      chunks
                  end
            end
          end
        in
        let finish_chunks () =
          if last_landcover_r + 1 >= n_runs && not prepare then
            draw_inline_relief ();
          if shore_r + 1 >= n_runs && not prepare then draw_shore ();
          if n_opaque > 0 && not prepare then begin
            gl##disable gl##._DEPTH_TEST_;
            gl##depthMask Js._true
          end
        in
        if defer && prepare && n_runs > 0 then deferred_prep := Some run_one
        else if defer && (not prepare) && n_runs > 0 then begin
          if n_opaque > 0 then begin
            gl##disable gl##._DEPTH_TEST_;
            gl##depthMask Js._true
          end;
          deferred_runs := Some (n_opaque, run_one, finish_chunks)
        end
        else begin
          for r = 0 to n_runs - 1 do
            run_one r
          done;
          finish_chunks ()
        end
      end
    in
    List.iteri draw_chunks passes
  in
  let finish_prep () =
    if !n_prepared > 0 then begin
      bind_target ();
      gl##blendEquation gl##._FUNC_ADD_;
      gl##colorMask Js._true Js._true Js._true Js._true;
      current := `None
    end;
    rest_cov t ~used:(Hashtbl.length prepared > 0)
  in
  (* Each apart from the screen, that a phone would have to save and to read again for
     each of them ([begin_frame]). *)
  if not (kinds || raised_only) then begin
    draw_layers ~prepare:true ~defer:can_split (fun _ -> true);
    if not can_split then finish_prep ()
  end;
  if not can_split then begin_frame ();
  if kinds then begin
    if t.has_grain then
      draw_layers (fun l ->
          (if kinds_water then is_water_fill l
           else landcover l || is_water_fill l)
          && l.kind == Triangles
          && Option.is_none l.paint.pattern
          && l.paint.colour.a >=. 0.99);
    gl##enable gl##._BLEND;
    gl##bindVertexArray_ Js.null;
    Renderer.
      { draw_calls = !calls; triangles = !triangles; segments = !segments }
  end
  else begin
    (if not can_split then
       match (relief_inline, relief) with
       | _ when raised_only -> ()
       | Some _, _ -> draw_layers (fun _ -> true)
       | None, Some dem when Relief.ready dem ->
           (* Fallback when multiple passes or no depth buffer: composite once
           between landcover (10..18) and the rest (sea 5, water 20, buildings). *)
           draw_layers landcover;
           set_ground_blend ~shaded:false;
           let n =
             Relief.draw ~cliffs:(Option.is_none sides) ~shade:(stage != Ground)
               dem m.frame
               ~dark:(t.theme == Map_theme.Dark)
               cam
           in
           Line_program.invalidate_tex1 t.line;
           current := `None;
           calls := !calls + n;
           triangles := !triangles + (2 * n);
           draw_layers (fun l -> not (landcover l))
       | _ -> draw_layers (fun _ -> true));
    let finish_tail () =
      if not !bg_drawn then draw_bg_grain ~use_depth:false;
      (* The stencil at 1 where there is a building, for the shadows of the trees. Not by the
         order of the layers: the roads, that have them too, are over the buildings.
         When opaque full-grown 2.5D [raised_buildings] will draw right after the trees,
         their walls and roofs already cover every building footprint so the stencil pass
         can be skipped. *)
      let mask_buildings () =
        (not
           (stage == All
           && Option.is_some raised_buildings
           && Extrude.grown ~zoom:cam.zoom >=. 0.999))
        && t.depth && first_bldg_r >= 0
        && List.memq Map_pack.Triangles t.kinds
        && begin
          gl##clearStencil 0;
          gl##stencilMask 0xff;
          gl##clear gl##._STENCIL_BUFFER_BIT_;
          gl##enable gl##._STENCIL_TEST_;
          gl##stencilFunc gl##._ALWAYS 1 0xff;
          gl##stencilOp gl##._KEEP gl##._KEEP gl##._REPLACE;
          gl##colorMask Js._false Js._false Js._false Js._false;
          current := `None;
          use `Flat_fill;
          gl##uniform1f t.flat_fp.f_depth (Js.float 0.);
          List.iter
            (List.iter (fun c ->
                 match c.elements with
                 | None -> ()
                 | Some (buf, ty, size) -> (
                     let cx, cy = centre c in
                     let in_view x0 y0 x1 y1 =
                       x1 >=. cx -. fill_hw
                       && x0 <=. cx +. fill_hw
                       && y1 >=. cy -. fill_hh
                       && y0 <=. cy +. fill_hh
                     in
                     match c.tall_runs with
                     | Some tr when in_view tr.x0 tr.y0 tr.x1 tr.y1 ->
                         let seen (g : group) =
                           in_view g.min_x g.min_y g.max_x g.max_y
                         in
                         let sp = spans ~seen tr.runs in
                         if not (List.is_empty sp) then begin
                           gl##bindTexture gl##._TEXTURE_2D_ c.texture;
                           gl##bindBuffer gl##._ELEMENT_ARRAY_BUFFER_ buf;
                           gl##uniform2f t.flat_fp.f_centre (Js.float cx)
                             (Js.float cy);
                           List.iter
                             (fun s ->
                               gl##drawElements gl##._TRIANGLES (s.i1 - s.i0) ty
                                 (size * s.i0);
                               incr calls;
                               triangles := !triangles + ((s.i1 - s.i0) / 3))
                             sp
                         end
                     | Some _ -> ()
                     | None ->
                         let cm = chunk_mask c in
                         let bound = ref false in
                         for r = first_bldg_r to last_bldg_r do
                           let w_idx = r / 30 and bit = 1 lsl (r mod 30) in
                           if cm.(w_idx) land bit <> 0 then
                             let l = layers.(fst runs.(r)) in
                             if
                               is_building_fill l
                               && cam.zoom >=. l.paint.min_zoom
                             then
                               match
                                 c.groups.((l.cls * m.buckets) + l.bucket)
                               with
                               | Some gr
                                 when gr.index_count > 0
                                      && in_view gr.min_x gr.min_y gr.max_x
                                           gr.max_y ->
                                   if not !bound then begin
                                     bound := true;
                                     gl##bindTexture gl##._TEXTURE_2D_ c.texture;
                                     gl##bindBuffer
                                       gl##._ELEMENT_ARRAY_BUFFER_
                                       buf;
                                     gl##uniform2f t.flat_fp.f_centre
                                       (Js.float cx) (Js.float cy)
                                   end;
                                   gl##drawElements gl##._TRIANGLES
                                     gr.index_count ty (size * gr.index_first);
                                   incr calls;
                                   triangles := !triangles + (gr.index_count / 3)
                               | _ -> ()
                         done)))
            passes;
          gl##colorMask Js._true Js._true Js._true Js._true;
          gl##disable gl##._STENCIL_TEST_;
          true
        end
      in
      let tree_rows () =
        List.concat_map
          (List.filter_map (fun c ->
               if Array.length c.row_trees = 0 then None
               else Some (c.index, c.row_trees)))
          passes
      in
      let tc =
        if raised_only || distant then 0
        else begin
          set_ground_blend ~shaded:ground_mask;
          Tree_layer.draw ~shadows_only:ground_mask t.trees cam ~size:(bw, bh)
            ~theme:t.theme ~rows:(tree_rows ()) ~mask:mask_buildings
        end
      in
      let oc, os =
        match stage with
        | Raised p ->
            Overlay.align t.overlays (fun add ->
                List.iter
                  (List.iter (fun c ->
                       if not (List.is_empty c.roads) then
                         add ~index:c.index ~origin_x:c.origin_x
                           ~origin_y:c.origin_y c.roads))
                  passes);
            let c, s = Overlay.draw_3d t.overlays cam ~tilt:p ~ppu ~w ~h in
            if c > 0 then Line_program.invalidate_tex1 t.line;
            (c, s)
        | _ -> (0, 0)
      in
      let bc, bt =
        match (stage, ground) with
        | Raised p, Some ground
          when t.layering && cam.zoom >=. Bridge_layer.from_zoom ->
            let chunks = bridge_chunks passes in
            if List.is_empty chunks then (0, 0)
            else
              let routes, routes_shown = bridge_routes t cam passes in
              Bridge_layer.draw_3d ~fast t.bridges cam ~tilt:p ~theme:t.theme
                ~h0 ~ground ~ground_stamp ~style:(bridge_style_table t cam)
                ~routes ~routes_shown ~chunks
        | _ -> (0, 0)
      in
      Option.iter (fun (_, draw) -> draw ()) raised_buildings;
      let tc3 =
        match stage with
        | Raised p ->
            let z_range =
              match ground with
              | None -> (-400., 600.)
              | Some g ->
                  let low = ref Float.infinity
                  and high = ref Float.neg_infinity in
                  let min_x, min_y, max_x, max_y =
                    Camera.view_box cam ~margin:0.1
                  in
                  for i = 0 to 4 do
                    let fx = min_x +. (float i *. 0.25 *. (max_x -. min_x)) in
                    for j = 0 to 4 do
                      let fy = min_y +. (float j *. 0.25 *. (max_y -. min_y)) in
                      let h = g fx fy in
                      if Float.is_finite h then begin
                        if h <. !low then low := h;
                        if h >. !high then high := h
                      end
                    done
                  done;
                  if !low <=. !high then
                    let pad = 40. +. (0.5 *. (!high -. !low)) in
                    (!low -. pad, !high +. pad)
                  else (-400., 600.)
            in
            Tree_layer.draw_3d ~z_range t.trees cam ~tilt:p ~theme:t.theme
              ~rows:(tree_rows ())
              ~hedges:
                (List.concat_map
                   (List.filter_map (fun c ->
                        if List.is_empty c.hedges then None
                        else Some (c.index, c.hedges)))
                   passes)
        | _ -> 0
      in
      let rec finest_pass = function
        | [] -> []
        | [ last ] -> last
        | hd :: tl ->
            let rest = finest_pass tl in
            if List.is_empty rest then hd else rest
      in
      let vis_chunks = finest_pass passes in
      let cc, ct =
        let vz = Option.value ~default:cam.zoom view_zoom in
        match (stage, ground) with
        | Raised p, Some ground when vz >=. Cable_layer.aerialway_from_zoom ->
            (* While some chunks of the tier are missing, the other tier is complete
               and has them all: not both, nor what is there of the first only. A
               coarse tier may be without one kind. *)
            let of_kind kind =
              List.find_map
                (fun pass ->
                  match
                    List.filter_map
                      (fun (c : chunk) ->
                        match
                          List.filter
                            (fun (p : Cable_layer.polyline) -> p.kind == kind)
                            c.cables
                        with
                        | [] -> None
                        | l -> Some (c.index, l))
                      pass
                  with
                  | [] -> None
                  | l -> Some l)
                passes
              |> Option.value ~default:[]
            in
            let chunks =
              of_kind Cable_layer.Aerialway @ of_kind Cable_layer.Power_line
            in
            if List.is_empty chunks then begin
              Cable_layer.hide t.cables;
              (0, 0)
            end
            else
              Cable_layer.draw_3d ~fast t.cables cam ~view_zoom:vz ~tilt:p
                ~cover:cables_cover ~theme:t.theme ~h0 ~ground ~ground_stamp
                ~chunks
        | Raised _, _ ->
            Cable_layer.hide t.cables;
            (0, 0)
        | _ -> (0, 0)
      in
      let tc_t, tt_t =
        let vz = Option.value ~default:cam.zoom view_zoom in
        match (stage, ground) with
        | Raised p, Some ground when vz >=. Tunnel_layer.from_zoom ->
            let has_tunnels =
              List.exists
                (fun (c : chunk) -> not (List.is_empty c.tunnels))
                vis_chunks
            in
            if not has_tunnels then begin
              Tunnel_layer.hide t.tunnels;
              (0, 0)
            end
            else
              let to_data (c : chunk) : Tunnel_layer.chunk_data =
                {
                  c_id = c.index;
                  c_tier = c.tier;
                  c_box = m.chunks.(c.index).box;
                  c_tunnels = c.tunnels;
                  c_road_ends = c.road_ends;
                  c_rail_ends = c.rail_ends;
                  c_water_ends = c.water_ends;
                  c_path_ends = c.path_ends;
                }
              in
              let visible = List.map to_data vis_chunks in
              let context_stamp, ground_stamp, distant_ground_stamp, context =
                match tunnel_context with
                | Some (cs, near, ds, get_ctx) ->
                    ( cs,
                      near,
                      ds,
                      fun () ->
                        List.filter_map
                          (fun (c : chunk) ->
                            if
                              (not (List.is_empty c.tunnels))
                              || Array.length c.road_ends > 0
                              || Array.length c.rail_ends > 0
                              || Array.length c.water_ends > 0
                              || Array.length c.path_ends > 0
                            then Some (to_data c)
                            else None)
                          (get_ctx ()) )
                | None -> (0, ground_stamp, 0, fun () -> visible)
              in
              let ground_nan =
                match ground_nan with
                | Some f -> f
                | None -> fun x y -> h0 +. ground x y
              in
              Tunnel_layer.draw_3d ~fast t.tunnels cam ~view_zoom:vz ~tilt:p
                ~theme:t.theme ~h0 ~ground_nan ~ground_stamp
                ~distant_ground_stamp ~context_stamp ~visible ~context
        | Raised _, _ ->
            Tunnel_layer.hide t.tunnels;
            (0, 0)
        | _ -> (0, 0)
      in
      let lc = match labels with Some f -> f () | None -> 0 in
      let oc, os =
        if stage == All then begin
          Overlay.align t.overlays (fun add ->
              List.iter
                (List.iter (fun c ->
                     if not (List.is_empty c.roads) then
                       add ~index:c.index ~origin_x:c.origin_x
                         ~origin_y:c.origin_y c.roads))
                passes);
          Overlay.draw t.overlays t.line cam ~ppu ~w ~h
        end
        else (oc, os)
      in
      if ground_mask then begin
        gl##blendFunc gl##._ONE gl##._ONE_MINUS_SRC_ALPHA_;
        blend_state := 0
      end;
      unbind_sides ();
      gl##bindVertexArray_ Js.null;
      (* No getError here: it waits for the GPU process, 1 to 5 ms on a computer and up to 90
       on a phone. The errors are kept by WebGL until they are read (__map.errors). *)
      {
        Renderer.draw_calls = !calls + tc + tc3 + bc + cc + tc_t + lc + oc;
        triangles = !triangles + bt + ct + tt_t;
        segments = !segments + os;
      }
    in
    match (can_split, on_job) with
    | true, Some (init_calls, init_ms, set_job) ->
        let saved_gen = t.free_gen in
        let after_shade () =
          match !deferred_prep with
          | Some prep_one -> `Prep (0, prep_one)
          | None ->
              finish_prep ();
              `Base
        in
        let phase = ref `Shore in
        let run_slice ~is_first ~budget_calls ~budget_ms =
          if not is_first then begin
            calls := 0;
            triangles := 0;
            segments := 0
          end;
          let t0 = now () in
          let tight = budget_calls < 1000 in
          let done_ = ref false and yield = ref false in
          let reset_target () =
            bind_target ();
            gl##viewport 0 0 bw bh;
            gl##enable gl##._BLEND;
            gl##blendFunc gl##._ONE gl##._ONE_MINUS_SRC_ALPHA_;
            blend_state := 0;
            gl##blendEquation gl##._FUNC_ADD_;
            gl##colorMask Js._true Js._true Js._true Js._true;
            gl##disable gl##._CULL_FACE_;
            gl##disable gl##._STENCIL_TEST_;
            bind_sides ();
            Line_program.invalidate_tex1 t.line;
            current := `None;
            fill_scale_set := false;
            plain_scale_set := false;
            flat_scale_set := false;
            multi_flat_scale_set := false;
            multi_plain_scale_set := false;
            multi_lc_scale_set := false;
            pattern_scale_set := false
          in
          (match !phase with
          | `Shore ->
              run_shore ();
              phase := `Tall_shade;
              if Option.is_some !shore && (tight || now () -. t0 >=. budget_ms)
              then yield := true
          | _ -> ());
          (match !phase with
          | `Tall_shade when not !yield ->
              let did_shade = ref false in
              Option.iter
                (fun (shade, _) ->
                  Option.iter
                    (fun s ->
                      s ();
                      did_shade := true)
                    shade)
                raised_buildings;
              phase := after_shade ();
              if !did_shade && (tight || now () -. t0 >=. budget_ms) then
                yield := true
          | _ -> ());
          if not !yield then begin
            reset_target ();
            (match !phase with
            | `Prep (r0, prep_one) ->
                gl##disable gl##._DEPTH_TEST_;
                let r = ref r0 in
                let prep0 = !n_prepared in
                let calls0 = !calls in
                while
                  !r < n_runs
                  && (!calls = calls0
                     || !calls - calls0 < budget_calls
                        && ((not tight) || !n_prepared - prep0 < 4)
                        && now () -. t0 <. budget_ms)
                do
                  prep_one !r;
                  incr r
                done;
                gl##colorMask Js._true Js._true Js._true Js._true;
                gl##blendEquation gl##._FUNC_ADD_;
                bind_target ();
                current := `None;
                if !r < n_runs then phase := `Prep (!r, prep_one)
                else begin
                  finish_prep ();
                  phase := `Base
                end
            | _ -> ());
            (* Run Base in the same slice when Prep drew nothing, or while idle
               with budget remaining. *)
            let ran_base = ref false in
            (match !phase with
            | `Base
              when !calls = 0
                   || (not tight) && !calls < budget_calls
                      && now () -. t0 <. budget_ms -> (
                ran_base := true;
                begin_frame ();
                draw_layers ~defer:true (fun _ -> true);
                match !deferred_runs with
                | Some (n_opaque, run_one, finish_chunks) ->
                    phase := `Runs (0, n_opaque, run_one, finish_chunks)
                | None -> done_ := true)
            | _ -> ());
            (* When idle with budget remaining, continue directly from Base into
               Runs so settled pictures complete in 1 frame instead of 2+. *)
            match !phase with
            | `Runs (r0, n_opaque, run_one, finish_chunks)
              when (not !ran_base)
                   || (not tight) && !calls < budget_calls
                      && now () -. t0 <. budget_ms ->
                if n_opaque > 0 then begin
                  gl##enable gl##._DEPTH_TEST_;
                  gl##depthMask Js._false;
                  gl##depthFunc gl##._LESS
                end
                else begin
                  gl##disable gl##._DEPTH_TEST_;
                  gl##depthMask Js._true
                end;
                let r = ref r0 and ran = ref 0 in
                while
                  !r < n_runs
                  && (!ran = 0
                     || (!calls < budget_calls && now () -. t0 <. budget_ms))
                do
                  run_one !r;
                  incr r;
                  incr ran
                done;
                if !r < n_runs then begin
                  if n_opaque > 0 then begin
                    gl##disable gl##._DEPTH_TEST_;
                    gl##depthMask Js._true
                  end;
                  phase := `Runs (!r, n_opaque, run_one, finish_chunks)
                end
                else if tight && !calls > 80 then begin
                  if n_opaque > 0 then begin
                    gl##disable gl##._DEPTH_TEST_;
                    gl##depthMask Js._true
                  end;
                  phase := `Finish (n_opaque, finish_chunks)
                end
                else begin
                  finish_chunks ();
                  done_ := true
                end
            | `Finish (n_opaque, finish_chunks) ->
                if n_opaque > 0 then begin
                  gl##enable gl##._DEPTH_TEST_;
                  gl##depthMask Js._false;
                  gl##depthFunc gl##._LESS
                end
                else begin
                  gl##disable gl##._DEPTH_TEST_;
                  gl##depthMask Js._true
                end;
                finish_chunks ();
                done_ := true
            | `Shore | `Tall_shade | `Prep _ | `Base | `Runs _ -> ()
          end;
          if !done_ then (finish_tail (), true)
          else begin
            if ground_mask then begin
              gl##blendFunc gl##._ONE gl##._ONE_MINUS_SRC_ALPHA_;
              blend_state := 0
            end;
            unbind_sides ();
            gl##bindVertexArray_ Js.null;
            ( {
                Renderer.draw_calls = !calls;
                triangles = !triangles;
                segments = !segments;
              },
              false )
          end
        in
        let slice0, finished =
          run_slice ~is_first:true ~budget_calls:init_calls ~budget_ms:init_ms
        in
        if not finished then
          set_job
            {
              step =
                (fun ~budget_calls ~budget_ms ->
                  if
                    t.free_gen <> saved_gen
                    || List.exists (List.exists (fun c -> c.freed)) passes
                  then None
                  else Some (run_slice ~is_first:false ~budget_calls ~budget_ms));
            };
        slice0
    | _ -> finish_tail ()
  end

let draw ?labels ?relief ?sides ?fbo ?size ?stage ?ground ?ground_nan
    ?ground_stamp ?tunnel_context ?cover ?h0 ?view_zoom ?lod_bias ?distant ?fast
    t cam passes =
  draw_core ?labels ?relief ?sides ?fbo ?size ?stage ?ground ?ground_nan
    ?ground_stamp ?tunnel_context ?cover ?h0 ?view_zoom ?lod_bias ?distant ?fast
    t cam passes

let start_ground ?relief ?sides ~fbo ~size ?lod_bias ?distant ~budget_calls
    ~budget_ms t cam passes =
  let job = ref None in
  let stats =
    draw_core ?relief ?sides ~fbo ~size ~stage:Ground ?lod_bias ?distant
      ~on_job:(budget_calls, budget_ms, fun j -> job := Some j)
      t cam passes
  in
  (stats, !job)
