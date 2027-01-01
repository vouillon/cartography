open Js_of_ocaml
open Map_format

(* The eye is above the centre of the view, at [eye] CSS pixels: a point at the part
   [u_lift] of the way up is drawn 1 / (1 - lift) times as far from the centre. That is
   the division by w, which also interpolates the depth right along the walls. *)
let eye = 1500.
let from_zoom = 15.5

(* All the buildings of a chunk are drawn at once: each point has the row of its group in
   a table (u_rows), that gives the metres of the foot and of the roof and the colour. The
   rest follows from the metres. Before, each group, of a height and a kind, was drawn
   apart, with its uniforms: half more draw calls with the parts of the buildings. *)
let styles_width = 64

let common ~persp ~mask ~shift =
  "#version 300 es\n"
  ^ (match persp with
    | `None -> ""
    | `Unroll -> Perspective.glsl
    | `Loop -> Perspective.glsl_loop)
  ^ Printf.sprintf
      {|
uniform highp sampler2D u_points;
uniform mediump sampler2D u_rows;
uniform highp sampler2D u_styles;
uniform int u_row_shift;
uniform vec2 u_centre;  // view centre, Mercator metres from the chunk's origin
uniform mat2 u_scale;   // clip units per Mercator metre, turned by the bearing
uniform float u_rate;   // lift per metre
vec2 point(int i) { return texelFetch(u_points, ivec2(i & %d, i >> %d), 0).xy; }
// Metres of the foot, of the roof; the colour; the rank
vec4 style_of(int i) {
  i += u_row_shift;
  ivec2 b = ivec2(texelFetch(u_rows, ivec2(i & %d, i >> %d), 0).xy * 255.0 + 0.5);
  int row = b.x + (b.y << 8);
  return texelFetch(u_styles, ivec2(row & %d, row / %d), 0);
}
vec4 colour_of(vec4 style) {
  int c = int(style.z);
  return vec4(vec3(c & 255, (c >> 8) & 255, c >> 16) / 255.0, 1.0);
}
// Of a roof: the part of the distance from the ground to the eye
float lift_of(float metres) { return min(0.6, u_rate * metres); }
// Of two roofs, or walls, at the same place the one of the first layer is seen, in
// whatever order they are drawn.
float behind(vec4 style) { return 4e-7 * style.w; }
const vec4 nowhere = vec4(2.0, 2.0, 2.0, 1.0);
|}
      mask shift mask shift (styles_width - 1) styles_width
  ^
  match persp with
  | `None ->
      {|// NDC z from 0.99 on the ground to -0.99 at 0.6 of the way to the eye
vec4 placed(vec2 p, float lift) {
  float w = 1.0 - lift;
  return vec4(p, -1.32 + 2.31 * w, w);
}
|}
  | `Unroll | `Loop ->
      (* In the view tilted, a building stands on the ground at one place ({!Bases}):
         its roof is level on a slope. The foot of its walls follows the ground. *)
      Printf.sprintf
        {|uniform highp isampler2D u_bases;
vec2 base_of(int i) {
  i += u_row_shift;
  return u_scale * (%g * vec2(texelFetch(u_bases, ivec2(i & %d, i >> %d), 0).xy) - u_centre);
}
vec4 placed_on(vec2 base, vec2 p, float lift) {
  // The true height: undoes [drawn].
  float metres = 1000.0 * lift;
  float high = metres > 60.0 ? 60.0 + (metres - 60.0) / 0.4 : metres;
  return u_tilt * vec4(p, ground(base) + u_raise.x * mix(metres, high, u_raise.y), 1.0);
}
|}
        Bases.unit_ mask shift

(* The grain of a roof stays on it as it leans, that of the zoom it is seen at: as
   [Chunk_renderer]'s for the map, but from the lift. *)
let roof_grain_2d has =
  if has then
    {|
uniform vec4 u_seen;  // the zoom, its whole part, grain units per pixel there
uniform vec2 u_phases[5];
flat out highp vec4 v_grain0;
flat out highp vec4 v_grain1;
void grain(float lift) {
  float zoom = u_seen.x - log2(1.0 - lift), z = floor(zoom);
  int k = clamp(int(z - u_seen.y), 0, 3);
  float unit = u_seen.z * exp2(z - u_seen.y) * (1.0 - lift);
  v_grain0 = vec4(u_phases[k], unit, 1.0 - (zoom - z));
  v_grain1 = vec4(u_phases[k + 1], 2.0 * unit, zoom - z);
}
|}
  else "\nvoid grain(float lift) {}\n"

let roof_vertex ~tilted ~has_grain ~mask ~shift =
  if tilted then
    common ~persp:`Unroll ~mask ~shift
    ^ (if has_grain then
         {|
uniform highp vec4 u_paper3d;  // phase x, phase y, units/Mercator m, units/vertical m
out highp vec2 v_paper_uv;
|}
       else "")
    ^ {|
flat out mediump vec4 v_colour;
void main() {
  vec4 style = style_of(gl_VertexID);
  float lift = lift_of(style.y);
  v_colour = colour_of(style);
  vec2 pt = point(gl_VertexID);
  gl_Position = placed_on(base_of(gl_VertexID), u_scale * (pt - u_centre), lift);
|}
    ^ (if has_grain then
         "  v_paper_uv = (pt - u_centre) * u_paper3d.z + u_paper3d.xy;\n"
       else "")
    ^ {|  gl_Position.z += behind(style) * gl_Position.w;
}
|}
  else
    common ~persp:`None ~mask ~shift
    ^ roof_grain_2d has_grain
    ^ {|
uniform vec4 u_over;  // instead of its colour, but for a negative alpha
uniform vec2 u_bevel; // clip-space shift for the sunlit roof edge
flat out mediump vec4 v_colour;
void main() {
  vec4 style = style_of(gl_VertexID);
  float lift = lift_of(style.y);
  v_colour = u_over.a < 0.0 ? colour_of(style) : u_over;
  grain(lift);
  gl_Position = placed(u_scale * (point(gl_VertexID) - u_centre), lift);
  gl_Position.xy += u_bevel * gl_Position.w;
  gl_Position.z += behind(style) * gl_Position.w;
}
|}

(* How far the shadow of a roof goes, Mercator metres. *)
let shadow_shift =
  {|
uniform vec4 u_shadow;  // its direction, pixels per metre, the most pixels
vec2 shift_of(float metres) { return u_shadow.xy * min(u_shadow.w, u_shadow.z * metres); }
|}

(* The fills, moved there, as the ends of the shadows. *)
let shadow_end_vertex ~mask ~shift =
  common ~persp:`None ~mask ~shift
  ^ shadow_shift
  ^ {|
void main() {
  vec2 p = point(gl_VertexID) + shift_of(style_of(gl_VertexID).y);
  gl_Position = placed(u_scale * (p - u_centre), 0.0);
}
|}

let plain_fragment =
  {|#version 300 es
precision mediump float;
uniform vec4 u_colour;
out vec4 o_colour;
void main() { o_colour = u_colour; }
|}

(* The roofs that are not flat ({!Slopes}): of each corner, the part of the way from
   the foot to the roof and the normal. *)
let corners ~mask ~shift =
  Printf.sprintf
    {|
uniform mediump sampler2D u_corners;
uniform int u_shift;
vec4 corner_of(int i) { i += u_shift; return texelFetch(u_corners, ivec2(i & %d, i >> %d), 0); }
// Down instead of up: of a face completed by the wall under it.
vec3 normal_of(vec4 c) {
  vec3 n = 2.0 * c.yzw - 1.0;
  return normalize(vec3(n.xy, abs(n.z)));
}
|}
    mask shift

let slope_vertex ~tilted ~has_grain ~mask ~shift =
  if tilted then
    common ~persp:`Unroll ~mask ~shift
    ^ corners ~mask ~shift
    ^ (if has_grain then
         {|
uniform highp vec4 u_paper3d;
out highp vec2 v_paper_uv;
|}
       else "")
    ^ {|
uniform vec3 u_light;  // east, north, up
uniform float u_diffuse;
flat out mediump vec4 v_colour;
out mediump float v_shade;
void main() {
  vec4 c = corner_of(gl_VertexID);
  vec4 style = style_of(gl_VertexID);
  float foot = lift_of(style.x), lift = lift_of(style.y);
  v_colour = colour_of(style);
  vec2 pt = point(gl_VertexID);
  vec3 n = normal_of(c);
  v_shade = max(0.66, 1.0 + u_diffuse * (dot(n, u_light) - u_light.z));
  gl_Position = placed_on(base_of(gl_VertexID), u_scale * (pt - u_centre), mix(foot, lift, c.x));
|}
    ^ (if has_grain then
         "  v_paper_uv = (pt - u_centre) * u_paper3d.z + u_paper3d.xy;\n"
       else "")
    ^ {|  gl_Position.z += behind(style) * gl_Position.w;
}
|}
  else
    common ~persp:`None ~mask ~shift
    ^ corners ~mask ~shift ^ roof_grain_2d has_grain
    ^ {|
uniform vec3 u_light;  // east, north, up
uniform float u_diffuse;
flat out mediump vec4 v_colour;
out mediump float v_shade;
void main() {
  vec4 c = corner_of(gl_VertexID);
  vec4 style = style_of(gl_VertexID);
  float foot = lift_of(style.x), lift = lift_of(style.y);
  v_colour = colour_of(style);
  grain(0.5 * (foot + lift));
  vec3 n = normal_of(c);
  v_shade = max(0.66, 1.0 + u_diffuse * (dot(n, u_light) - u_light.z));
  gl_Position = placed(u_scale * (point(gl_VertexID) - u_centre), mix(foot, lift, c.x));
  gl_Position.z += behind(style) * gl_Position.w;
}
|}

(* Pure 3D world-locked paper grain for tilted buildings (u_noise on unit 2).
   Two-octave crossfade keeps continuous grain across zoom/distance while
   cutting texture fetches from 3 to 2 and avoiding dynamic branching. *)
let paper_3d_glsl =
  {|uniform mediump sampler2D u_noise;
in highp vec2 v_paper_uv;
uniform highp float u_paper_k;
float noiseGrid0(highp vec2 p) {
  highp vec2 i = floor(p);
  vec2 f = vec2(p - i);
  vec4 h = texelFetch(u_noise, ivec2(i) & 255, 0);
  f = f * f * (3.0 - 2.0 * f);
  return mix(mix(h.r, h.g, f.x), mix(h.b, h.a, f.x), f.y);
}
vec4 paper_fill(vec4 colour) {
  float zoom_scale = clamp(float(u_paper_k * gl_FragCoord.w), 1.0, 128.0);
  vec2 wide = vec2(fwidth(v_paper_uv)) * zoom_scale;
  float vis = 1.0 - smoothstep(1.0, 2.0, max(wide.x, wide.y));
  if (vis <= 0.0) return colour;
  float level = log2(zoom_scale);
  float n = floor(level);
  float t = level - n;
  highp vec2 q0 = v_paper_uv * exp2(n);
  float g = mix(noiseGrid0(q0), noiseGrid0(q0 * 2.0), t) - 0.5;
  return vec4(clamp(colour.rgb + (0.068 * vis) * g, 0.0, 1.0), colour.a);
}
|}

let paper = function
  | Some glsl -> glsl
  | None -> "vec4 paper_fill(vec4 colour) { return colour; }\n"

let paper_3d = function
  | Some _ -> paper_3d_glsl
  | None -> "vec4 paper_fill(vec4 colour) { return colour; }\n"

(* With the steps of the grain from the vertices ({!roof_grain_2d}). *)
let leaning_paper grain =
  let match_prefix line =
    if String.starts_with ~prefix:"uniform highp vec4 u_grain" line then
      Some line.[String.length "uniform highp vec4 u_grain"]
    else if String.starts_with ~prefix:"uniform vec4 u_grain" line then
      Some line.[String.length "uniform vec4 u_grain"]
    else None
  in
  paper grain |> String.split_on_char '\n'
  |> List.map (fun line ->
      match match_prefix line with
      | Some i ->
          Printf.sprintf
            "flat in highp vec4 v_grain%c;\n#define u_grain%c v_grain%c" i i i
      | None -> line)
  |> String.concat "\n"

let roof_fragment ~tilted grain =
  {|#version 300 es
precision mediump float;
flat in mediump vec4 v_colour;
out vec4 o_colour;
|}
  ^ (if tilted then paper_3d grain else leaning_paper grain)
  ^ {|uniform mediump float u_opacity;
void main() { o_colour = paper_fill(v_colour) * u_opacity; }
|}

let bevel_fragment =
  {|#version 300 es
precision mediump float;
flat in mediump vec4 v_colour;
uniform mediump float u_opacity;
out vec4 o_colour;
void main() { o_colour = v_colour * u_opacity; }
|}

let segment ~tilted =
  {|
uniform vec2 u_half_viewport;  // device pixels
uniform int u_first;
const int corners[6] = int[6](0, 1, 2, 2, 1, 3);
|}
  ^
  if tilted then
    {|uniform highp vec2 u_range;  // tilted: the lowest and highest heights around, metres
// In the view tilted, off the screen whatever the ground and the height there: known
// before reading them.
bool off_screen(vec2 a, vec2 b) {
  if (u_range.x > u_range.y) return false;
  vec4 up = u_tilt[2] * (u_range.y - u_range.x), low = u_tilt[2] * u_range.x + u_tilt[3];
  vec4 p = u_tilt[0] * a.x + u_tilt[1] * a.y + low, q = u_tilt[0] * b.x + u_tilt[1] * b.y + low;
  // Of each side of the screen, how far inside, at the best height
  vec2 u1 = max(vec2(0.0), up.ww - up.xy), u2 = max(vec2(0.0), up.ww + up.xy);
  vec2 l = max(p.ww - p.xy, q.ww - q.xy) + u1, r = max(p.ww + p.xy, q.ww + q.xy) + u2;
  return min(min(l.x, l.y), min(r.x, r.y)) < 0.0;
}
|}
  else ""

let slope_fragment ~tilted grain =
  {|#version 300 es
precision mediump float;
flat in mediump vec4 v_colour;
in mediump float v_shade;
out vec4 o_colour;
|}
  ^ (if tilted then paper_3d grain else leaning_paper grain)
  ^ {|uniform mediump float u_opacity;
void main() { o_colour = paper_fill(vec4(min(vec3(1.0), v_colour.rgb * v_shade), v_colour.a)) * u_opacity; }
|}

(* Only the walls facing the centre are seen: the others are under their roof. So a
   wall is lit as if it faced the centre, whatever the direction of its ring. *)
let wall_vertex ~tilted ~has_grain ~slopes ~mask ~shift =
  common ~persp:(if tilted then `Loop else `None) ~mask ~shift
  ^ segment ~tilted
  ^ (if slopes then
       corners ~mask ~shift
       ^ {|
float top(int i, float foot, float roof) { return mix(foot, roof, corner_of(i).x); }
// Cut by level: the length of a piece means nothing, nor does its height.
const vec2 small = vec2(0.3, 1.0);
float darker(float metres) { return 0.6; }
const float at_foot = 0.0;
uniform vec3 u_light;  // as of the slopes
uniform float u_diffuse;
// At the foot of a dome, some stand for a part of it ({!Slopes}): of its light.
bool of_dome(int seg) { return corner_of(seg).w < 0.499; }
float shade_at(int i) {
  vec3 n = normal_of(corner_of(i));
  return max(0.66, 1.0 + u_diffuse * (dot(n, u_light) - u_light.z));
}
|}
     else
       {|
float top(int i, float foot, float roof) { return roof; }
const vec2 small = vec2(3.0, 9.0);
float darker(float metres) { return clamp((metres - 10.0) / 35.0, 0.0, 1.0); }
const float at_foot = 1.0;
bool of_dome(int seg) { return false; }
float shade_at(int i) { return 1.0; }
|})
  ^ (if tilted && has_grain then
       {|
uniform highp vec4 u_paper3d;
out highp vec2 v_paper_uv;
|}
     else "")
  ^ {|
// Of the walls in the shade and in the light, more at the foot: of a low one, a high one.
uniform vec3 u_low;
uniform vec3 u_high;
uniform float u_bias;
flat out mediump vec4 v_colour;
flat out mediump vec3 v_shades;
out mediump vec2 v_light;  // of the wall, height on it
void main() {
  int seg = u_first + gl_VertexID / 6, corner = corners[gl_VertexID % 6];
  vec2 a = point(seg), b = point(seg + 1);
  v_light = vec2(0.0);
|}
  ^ (if tilted && has_grain then "  v_paper_uv = vec2(0.0);\n" else "")
  ^ {|  if (abs(a.x) > 1e29 || abs(b.x) > 1e29) { gl_Position = nowhere; return; }
  vec2 ca = u_scale * (a - u_centre);
  vec2 cb = u_scale * (b - u_centre);
  vec2 dc = cb - ca;
|}
  ^ (if tilted then
       "  if (off_screen(ca, cb)) { gl_Position = nowhere; return; }\n"
     else
       {|  // Lift only moves points further from the origin, so segments outside a side stay outside.
  if ((ca.x > 1.0 && cb.x > 1.0) || (ca.x < -1.0 && cb.x < -1.0)
      || (ca.y > 1.0 && cb.y > 1.0) || (ca.y < -1.0 && cb.y < -1.0)) {
    gl_Position = nowhere;
    return;
  }
|})
  ^ {|  vec4 style = style_of(seg);
|}
  ^ (if not slopes then
       (* Area outlines are CCW outside and CW around holes, so (dc.y, -dc.x) always points
          outward. Cull back-facing ground-standing walls before DEM height lookups and
          rasterization; keep elevated parts (style.x > 0, e.g. open arches/overhangs)
          double-sided so their underside interior remains closed. *)
       (if tilted then
          "  bool back = dc.y * (u_eye.x - ca.x) - dc.x * (u_eye.y - ca.y) <= \
           0.0;\n"
        else "  bool back = dc.x * ca.y - dc.y * ca.x <= 0.0;\n")
       ^ "  if (back && style.x <= 0.0) { gl_Position = nowhere; return; }\n"
     else "")
  ^ (if tilted && has_grain then
       {|  vec2 dm = b - a;
  vec2 pt_m = (corner & 1) == 1 ? b : a;
  float u_w = abs(dm.x) >= abs(dm.y)
    ? (pt_m.x - u_centre.x) * u_paper3d.z + u_paper3d.x
    : (pt_m.y - u_centre.y) * u_paper3d.z + u_paper3d.y;
|}
     else "")
  ^ {|  a = ca;
  b = cb;
  v_colour = colour_of(style);
  v_shades = mix(u_low, u_high, darker(style.y)) * vec3(1.0, 1.0, at_foot);
  float foot = lift_of(style.x), roof = lift_of(style.y);
  vec2 d = dc * u_half_viewport;
  float dlen = length(d);
|}
  ^ (if not slopes then
       "  vec2 n = (back ? vec2(-d.y, d.x) : vec2(d.y, -d.x)) / max(dlen, 1e-6);\n"
     else
       "  vec2 n = vec2(-d.y, d.x) / max(dlen, 1e-6);\n"
       ^
       if tilted then
         "  if (dot(n, (a - u_eye.xy) * u_half_viewport) > 0.0) n = -n;\n"
       else "  if (dot(n, a * u_half_viewport) > 0.0) n = -n;\n")
  ^ {|  bool up = (corner & 2) == 2;
  // The small recesses of a front, of one shade: they would shimmer as the map moves.
  float seen = smoothstep(small.x, small.y, dlen);
|}
  ^ (if tilted then
       "  v_light = vec2(0.5 + 0.5 * seen * dot(n, vec2(-0.93, -0.1)), up ? \
        1.0 : 0.0);\n"
     else
       "  v_light = vec2(0.5 + 0.5 * seen * dot(n, vec2(-0.65, 0.76)), up ? \
        1.0 : 0.0);\n")
  ^ {|  if (of_dome(seg)) {
    v_shades = vec3(0.0, 1.0, 0.0);
    v_light.x = shade_at((corner & 1) == 1 ? seg + 1 : seg);
  }
  vec2 p = (corner & 1) == 1 ? b : a;
  float lift = up ? top((corner & 1) == 1 ? seg + 1 : seg, foot, roof) : foot;
|}
  ^ (if tilted && has_grain then
       {|  float metres = 1000.0 * lift;
  float high = metres > 60.0 ? 60.0 + (metres - 60.0) / 0.4 : metres;
  v_paper_uv = vec2(u_w, mix(metres, high, u_raise.y) * u_paper3d.w);
|}
     else "")
  ^ (if tilted then
       "  gl_Position = placed_on(up || style.x > 0.0 ? base_of(seg) : p, p, \
        lift);\n"
     else "  gl_Position = placed(p, lift);\n")
  ^ {|  // Behind the roofs they carry; of two walls at the same place, a tower on the front of
  // its building, the higher one is seen.
  gl_Position.z += u_bias * (1.5 - style.y / 330.0) * gl_Position.w + behind(style) * gl_Position.w;
}
|}

(* Less of the sky is seen from the foot of a wall. *)
let wall_fragment ~tilted grain =
  {|#version 300 es
precision mediump float;
flat in mediump vec4 v_colour;
flat in mediump vec3 v_shades;
in mediump vec2 v_light;
out vec4 o_colour;
|}
  ^ (if tilted then paper_3d grain else paper grain)
  ^ {|void main() {
  float low = 1.0 - v_light.y;
  float shade = mix(v_shades.x, v_shades.y, v_light.x) * (1.0 - v_shades.z * low * low);
  o_colour = paper_fill(vec4(min(vec3(1.0), v_colour.rgb * shade), v_colour.a));
}
|}

(* The ground sees less of the sky near a building: a soft shade around it. The fills of the
   buildings are drawn at a fraction of the resolution and blurred ({!Blur}); each with the
   strength of its height, the darkest where they overlap. A band around each segment gives
   nearly the same, but its many overlaps took a phone 2 ms a frame in the centre of
   Paris. *)
let contact_vertex ~mask ~shift =
  common ~persp:`None ~mask ~shift
  ^ {|
uniform float u_strength;
flat out mediump float v_strength;
void main() {
  vec4 style = style_of(gl_VertexID);
  v_strength = u_strength * min(1.0, 0.45 + style.y / 35.0);
  // The parts above the ground have none.
  gl_Position = style.x > 0.0 ? nowhere : placed(u_scale * (point(gl_VertexID) - u_centre), 0.0);
}
|}

let contact_fragment =
  {|#version 300 es
precision mediump float;
flat in mediump float v_strength;
out vec4 o_colour;
void main() { o_colour = vec4(v_strength); }
|}

(* Around the roofs: also their antialiasing. *)
let edge_vertex ~tilted ~mask ~shift =
  common ~persp:(if tilted then `Unroll else `None) ~mask ~shift
  ^ segment ~tilted
  ^ {|
uniform mediump float u_half_width;
uniform float u_bias;
|}
  ^ (if tilted then
       "uniform highp vec2 u_edge_fade;  // start and end clip w for distant \
        fade\n"
     else "")
  ^ {|flat out mediump vec4 v_colour;
out mediump float v_across;
void main() {
  int seg = u_first + gl_VertexID / 6, corner = corners[gl_VertexID % 6];
  vec2 a = point(seg), b = point(seg + 1);
  v_across = 0.0;
  if (abs(a.x) > 1e29 || abs(b.x) > 1e29) { gl_Position = nowhere; return; }
|}
  ^ (if tilted then
       {|  vec2 ca = u_scale * (a - u_centre), cb = u_scale * (b - u_centre);
  if (off_screen(ca, cb)) { gl_Position = nowhere; return; }
  // Early-cull far horizon roof outlines before fetching styles, bases, or DEM heights.
  if (u_range.x <= u_range.y) {
    float wa = dot(vec4(ca, u_range.x, 1.0), vec4(u_tilt[0].w, u_tilt[1].w, u_tilt[2].w, u_tilt[3].w));
    float wb = dot(vec4(cb, u_range.x, 1.0), vec4(u_tilt[0].w, u_tilt[1].w, u_tilt[2].w, u_tilt[3].w));
    float dw = min(0.0, u_tilt[2].w * (u_range.y - u_range.x));
    if (min(wa, wb) + dw >= u_edge_fade.y) { gl_Position = nowhere; return; }
  }
  vec4 style = style_of(seg);
  float lift = lift_of(style.y);
  float k = 1.0 / (1.0 - lift);
  vec2 pa = ca * u_half_viewport * k;
  vec2 pb = cb * u_half_viewport * k;
  float r = u_half_width + 1.0;
|}
     else
       {|  vec4 style = style_of(seg);
  float lift = lift_of(style.y);
  float k = 1.0 / (1.0 - lift);
  vec2 pa = u_scale * (a - u_centre) * u_half_viewport * k;
  vec2 pb = u_scale * (b - u_centre) * u_half_viewport * k;
  float r = u_half_width + 1.0;
  vec2 lim = u_half_viewport + r;
  if ((pa.x > lim.x && pb.x > lim.x) || (pa.x < -lim.x && pb.x < -lim.x)
      || (pa.y > lim.y && pb.y > lim.y) || (pa.y < -lim.y && pb.y < -lim.y)) {
    gl_Position = nowhere;
    return;
  }
|})
  ^ {|  vec4 col = colour_of(style);
  vec2 t = (pb - pa) / max(length(pb - pa), 1e-6);
  v_across = (corner & 2) == 2 ? r : -r;
  vec2 p = ((corner & 1) == 1 ? pb + t * u_half_width : pa - t * u_half_width)
         + vec2(-t.y, t.x) * v_across;
|}
  ^ (if tilted then
       {|  gl_Position = placed_on(base_of(seg), p / (u_half_viewport * k), lift);
  col.a *= 1.0 - smoothstep(u_edge_fade.x, u_edge_fade.y, gl_Position.w);
  v_colour = col;
|}
     else
       {|  v_colour = col;
  gl_Position = placed(p / (u_half_viewport * k), lift);
|})
  ^ {|  gl_Position.z += (behind(style) - u_bias) * gl_Position.w;
}
|}

let edge_fragment =
  {|#version 300 es
precision mediump float;
flat in mediump vec4 v_colour;
uniform mediump float u_half_width;
uniform mediump float u_opacity;
in mediump float v_across;
out vec4 o_colour;
void main() {
  float alpha = clamp(u_half_width + 0.5 - abs(v_across), 0.0, 1.0);
  o_colour = vec4(v_colour.rgb * 0.82, 1.0) * (0.7 * alpha * u_opacity * v_colour.a);
}
|}

(* The shadow of a wall on the ground: what it sweeps when moved by [shift_of], paler
   further from the building. *)
let shadow_vertex ~mask ~shift =
  common ~persp:`None ~mask ~shift
  ^ segment ~tilted:false ^ shadow_shift
  ^ {|
out mediump float v_strength;
void main() {
  int seg = u_first + gl_VertexID / 6, corner = corners[gl_VertexID % 6];
  vec2 a = point(seg), b = point(seg + 1);
  v_strength = 0.0;
  if (abs(a.x) > 1e29 || abs(b.x) > 1e29) { gl_Position = nowhere; return; }
  vec4 style = style_of(seg);
  vec2 dm = b - a;
  // Ground-standing footprints are covered by the building & contact AO; keep elevated
  // parts (style.x > 0, e.g. bridges/arches) double-sided so ground beneath stays shaded.
  if (style.x <= 0.0 && dm.y * u_shadow.x - dm.x * u_shadow.y <= 0.0) {
    gl_Position = nowhere;
    return;
  }
  vec2 pa = u_scale * (a - u_centre), pb = u_scale * (b - u_centre);
  vec2 sh = u_scale * shift_of(style.y);
  vec2 lo = min(pa, pb) + min(vec2(0.0), sh);
  vec2 hi = max(pa, pb) + max(vec2(0.0), sh);
  if (lo.x > 1.0 || hi.x < -1.0 || lo.y > 1.0 || hi.y < -1.0) {
    gl_Position = nowhere;
    return;
  }
  bool far = (corner & 2) == 2;
  v_strength = far ? 0.5 : 1.0;  // [tip]
  gl_Position = placed(((corner & 1) == 1 ? pb : pa) + (far ? sh : vec2(0.0)), 0.0);
}
|}

let shadow_fragment =
  {|#version 300 es
precision mediump float;
uniform vec4 u_colour;
in float v_strength;
out vec4 o_colour;
void main() { o_colour = u_colour * v_strength; }
|}

(* At the far end of a shadow, of its strength at the wall. *)
let tip = 0.5

(* All the shade on the ground, from its coverage at half the resolution: four
   interpolated texels soften it, which also antialiases the shadows. *)
let shade_vertex =
  {|#version 300 es
out vec2 v_at;
void main() {
  vec2 p = vec2(gl_VertexID == 1 ? 3.0 : -1.0, gl_VertexID == 2 ? 3.0 : -1.0);
  v_at = 0.5 * p + 0.5;
  gl_Position = vec4(p, 0.0, 1.0);
}
|}

let shade_fragment =
  {|#version 300 es
precision highp float;
uniform mediump sampler2D u_cov;
uniform mediump sampler2D u_contact;  // at half on a straight wall
uniform vec4 u_map;  // from the screen to it: scale, offset
uniform mediump vec4 u_colour;
uniform vec2 u_step;
in vec2 v_at;
out mediump vec4 o_colour;
void main() {
  mediump float c = 0.25 * (texture(u_cov, v_at + u_step).r + texture(u_cov, v_at - u_step).r
    + texture(u_cov, v_at + vec2(u_step.x, -u_step.y)).r
    + texture(u_cov, v_at + vec2(-u_step.x, u_step.y)).r);
  c = max(c, min(1.0, 2.0 * texture(u_contact, v_at * u_map.xy + u_map.zw).r));
  if (c <= 0.0) discard;
  o_colour = u_colour * c;
}
|}

type part =
  | Contact
  | Shadow
  | Shadow_ends
  | Roofs
  | Bevel
  | Walls
  | Edges
  | Slopes
  | Slope_walls

module Names = Hashtbl.Make (String)

type prog = {
  p : WebGL.program Js.t;
  persp : Perspective.locs option;
  uniforms : Js.Unsafe.any Names.t;
  centre : [ `vec2 ] WebGL.uniformLocation Js.t;
  scale : [ `mat2 ] WebGL.uniformLocation Js.t;
  row_shift : int WebGL.uniformLocation Js.t;
  first : int WebGL.uniformLocation Js.t option;  (** Of the walls and lines. *)
  range : [ `vec2 ] WebGL.uniformLocation Js.t option;
  half_viewport : [ `vec2 ] WebGL.uniformLocation Js.t option;
  corner_shift : int WebGL.uniformLocation Js.t option;  (** Of the slopes. *)
}

type target = {
  fbo : WebGL.framebuffer Js.t;
  tex : WebGL.texture Js.t;
  tw : int;
  th : int;
}

type shade_prog = {
  shade : WebGL.program Js.t;
  shade_colour : [ `vec4 ] WebGL.uniformLocation Js.t;
  shade_step : [ `vec2 ] WebGL.uniformLocation Js.t;
  shade_map : [ `vec4 ] WebGL.uniformLocation Js.t;
}

type t = {
  gl : Gl.ctx;
  progs_2d_shadow : (part * prog) list Lazy.t;
  progs_2d_flat : (part * prog) list Lazy.t;
  progs_2d_slopes : (part * prog) list Lazy.t;
  progs_3d_flat : (part * prog) list Lazy.t;
  progs_3d_slopes : (part * prog) list Lazy.t;
  mutable tilted : bool;
  has_grain : bool;
  shade_prog : shade_prog Lazy.t;
  contact : Blur.t Lazy.t;
  quads : Quads.t;
  mutable targets : target list;  (** As those of {!Blur}. *)
  mutable styles : WebGL.texture Js.t option;
  none : WebGL.texture Js.t;  (** Without shade. *)
  mutable contact_tex : WebGL.texture Js.t option;
  phases : Typed_array.float32Array Js.t;
}

(* The units before are those of the map and of the routes. *)
let corners_unit = 5
let rows_unit = 6
let styles_unit = 7

(* After that of the heights and [Chunk_renderer.sides_unit], of the grain. *)
let bases_unit = Perspective.unit_ + 2

let has_bases = function
  | Contact | Shadow | Shadow_ends -> false
  | Roofs | Bevel | Walls | Edges | Slopes | Slope_walls -> true

(* When the shade is drawn, none of them. *)
let contact_unit = rows_unit

let create gl ~quads ~width ~grain =
  let mask = width - 1 and shift = Line_program.width_shift width in
  let has_grain = Option.is_some grain in
  let make_batch ~tilted specs =
    let pending =
      List.map
        (fun (part, name, vertex, fragment) ->
          ( part,
            Gl.start_program gl ~name ~vertex:(vertex ~mask ~shift) ~fragment ))
        specs
    in
    List.map
      (fun (part, pend) ->
        let p = Gl.finish_program gl pend in
        gl##useProgram p;
        let unit name u = gl##uniform1i (Gl.uniform gl p name) u in
        unit "u_points" 0;
        unit "u_rows" rows_unit;
        unit "u_styles" styles_unit;
        let lines, slopes =
          match part with
          | Walls | Edges -> (true, false)
          | Contact | Shadow | Shadow_ends | Roofs | Bevel -> (false, false)
          | Slopes -> (false, true)
          | Slope_walls -> (true, true)
        in
        if slopes then unit "u_corners" corners_unit;
        if tilted && has_bases part then unit "u_bases" bases_unit;
        if tilted && has_grain && part != Edges then unit "u_noise" 2;
        let given b name = if b then Some (Gl.uniform gl p name) else None in
        ( part,
          {
            p;
            persp = (if tilted then Some (Perspective.locs gl p) else None);
            uniforms = Names.create 8;
            centre = Gl.uniform gl p "u_centre";
            scale = Gl.uniform gl p "u_scale";
            row_shift = Gl.uniform gl p "u_row_shift";
            first = given (lines || part == Shadow) "u_first";
            range = given (tilted && lines) "u_range";
            half_viewport = given lines "u_half_viewport";
            corner_shift = given slopes "u_shift";
          } ))
      pending
  in
  let shadow_and_shade =
    lazy
      (let p_shade =
         Gl.start_program gl ~name:"shade of buildings" ~vertex:shade_vertex
           ~fragment:shade_fragment
       in
       let progs =
         make_batch ~tilted:false
           [
             (Contact, "foot of buildings", contact_vertex, contact_fragment);
             (Shadow, "shadows of buildings", shadow_vertex, shadow_fragment);
             (Shadow_ends, "shadows of roofs", shadow_end_vertex, plain_fragment);
           ]
       in
       let shade = Gl.finish_program gl p_shade in
       gl##useProgram shade;
       gl##uniform1i (Gl.uniform gl shade "u_cov") 0;
       gl##uniform1i (Gl.uniform gl shade "u_contact") contact_unit;
       let sp =
         {
           shade;
           shade_colour = Gl.uniform gl shade "u_colour";
           shade_step = Gl.uniform gl shade "u_step";
           shade_map = Gl.uniform gl shade "u_map";
         }
       in
       (progs, sp))
  in
  let progs_2d_shadow = lazy (fst (Lazy.force shadow_and_shade)) in
  let shade_prog = lazy (snd (Lazy.force shadow_and_shade)) in
  {
    gl;
    has_grain;
    tilted = false;
    progs_2d_shadow;
    progs_2d_flat =
      lazy
        (make_batch ~tilted:false
           [
             ( Roofs,
               "roofs",
               roof_vertex ~tilted:false ~has_grain,
               roof_fragment ~tilted:false grain );
             ( Bevel,
               "roof bevel",
               roof_vertex ~tilted:false ~has_grain:false,
               bevel_fragment );
             ( Walls,
               "walls",
               wall_vertex ~tilted:false ~has_grain ~slopes:false,
               wall_fragment ~tilted:false grain );
             (Edges, "roof edges", edge_vertex ~tilted:false, edge_fragment);
           ]);
    progs_2d_slopes =
      lazy
        (make_batch ~tilted:false
           [
             ( Slopes,
               "slopes",
               slope_vertex ~tilted:false ~has_grain,
               slope_fragment ~tilted:false grain );
             ( Slope_walls,
               "walls of slopes",
               wall_vertex ~tilted:false ~has_grain ~slopes:true,
               wall_fragment ~tilted:false grain );
           ]);
    progs_3d_flat =
      lazy
        (make_batch ~tilted:true
           [
             ( Roofs,
               "roofs 3d",
               roof_vertex ~tilted:true ~has_grain,
               roof_fragment ~tilted:true grain );
             ( Walls,
               "walls 3d",
               wall_vertex ~tilted:true ~has_grain ~slopes:false,
               wall_fragment ~tilted:true grain );
             (Edges, "roof edges 3d", edge_vertex ~tilted:true, edge_fragment);
           ]);
    progs_3d_slopes =
      lazy
        (make_batch ~tilted:true
           [
             ( Slopes,
               "slopes 3d",
               slope_vertex ~tilted:true ~has_grain,
               slope_fragment ~tilted:true grain );
             ( Slope_walls,
               "walls of slopes 3d",
               wall_vertex ~tilted:true ~has_grain ~slopes:true,
               wall_fragment ~tilted:true grain );
           ]);
    shade_prog;
    contact = lazy (Blur.create gl ~name:"blur of buildings");
    quads;
    targets = [];
    styles = None;
    none =
      (let tex = gl##createTexture in
       gl##activeTexture gl##._TEXTURE0;
       gl##bindTexture gl##._TEXTURE_2D_ tex;
       gl##texStorage2D gl##._TEXTURE_2D_ 1 gl##._R8_ 1 1;
       tex);
    contact_tex = None;
    phases = new%js Typed_array.float32Array 10;
  }

let metres ~cls ~level =
  if level > 0 then Building_height.metres level
  else
    match cls with "building_light" -> 3. | "building_major" -> 12. | _ -> 7.

(* From 60 m, where the levels of the whole buildings stop, a tower grows more slowly:
   one of 200 m must not hide the streets around it. *)
let drawn h = if h <=. 60. then h else 60. +. (0.4 *. (h -. 60.))

let extent ~cls ~bucket =
  if
    Building_height.has_parts cls
    || String.equal cls Building_height.hidden_part
  then None
  else
    match Building_height.part_extent ~cls ~bucket with
    | Some (base, top) -> Some (drawn base, drawn top)
    | None ->
        Some (0., metres ~cls ~level:(Building_height.level_of_bucket bucket))

let grown ~zoom = Float.max 0. (Float.min 1. ((zoom -. from_zoom) /. 0.7))

(* From this zoom on, they lean no more: a roof would hide what is around it. *)
let still_zoom = 18.
let flat_rate ~zoom = Float.pow 2. (Float.min 0. (still_zoom -. zoom)) /. eye

let batch_2d t = function
  | Contact | Shadow | Shadow_ends -> t.progs_2d_shadow
  | Roofs | Bevel | Walls | Edges -> t.progs_2d_flat
  | Slopes | Slope_walls -> t.progs_2d_slopes

let batch_3d t = function
  | Roofs | Walls | Edges -> t.progs_3d_flat
  | Slopes | Slope_walls -> t.progs_3d_slopes
  | Contact | Shadow | Shadow_ends -> t.progs_2d_shadow
  | Bevel -> t.progs_2d_flat

let prog t part =
  List.assq part
    (Lazy.force (if t.tilted then batch_3d t part else batch_2d t part))

let program t part = (List.assq part (Lazy.force (batch_2d t part))).p

(* Asked once. *)
let uniform t p name =
  match Names.find_opt p.uniforms name with
  | Some l -> Js.Unsafe.coerce l
  | None ->
      let l = Gl.uniform t.gl p.p name in
      Names.add p.uniforms name (Js.Unsafe.inject l);
      l

(* Of a texture read by texel. *)
let nearest (gl : Gl.ctx) =
  let set k v = gl##texParameteri gl##._TEXTURE_2D_ k v in
  set gl##._TEXTURE_MIN_FILTER_ gl##._NEAREST;
  set gl##._TEXTURE_MAG_FILTER_ gl##._NEAREST

let set_styles t rows =
  let gl = t.gl in
  Option.iter (fun tex -> gl##deleteTexture tex) t.styles;
  let height = max 1 ((Array.length rows + styles_width - 1) / styles_width) in
  let a = new%js Typed_array.float32Array (4 * styles_width * height) in
  Array.iteri
    (fun i (foot, roof, (c : Map_pack.colour), rank) ->
      let byte v = Float.round (255. *. Float.max 0. (Float.min 1. v)) in
      let set k v = Typed_array.set a ((4 * i) + k) (Js.float v) in
      set 0 foot;
      set 1 roof;
      set 2 (byte c.r +. (256. *. byte c.g) +. (65536. *. byte c.b));
      set 3 (float rank))
    rows;
  let tex = gl##createTexture in
  gl##activeTexture gl##._TEXTURE0;
  gl##bindTexture gl##._TEXTURE_2D_ tex;
  nearest gl;
  let float_texels : WebGL.pixelType = Js.Unsafe.get gl (Js.string "FLOAT") in
  gl##texImage2D_fromView gl##._TEXTURE_2D_ 0 gl##._RGBA32F_ styles_width height
    0 gl##._RGBA float_texels a;
  t.styles <- Some tex

type view = {
  cam : Camera.t;
  ppu : float;
  w : float;
  h : float;
  px_per_metre : float;
  tilt : Perspective.t option;
  dark : bool;
  towards : float * float;
      (** Where a shadow goes on the ground, Mercator metres a pixel. *)
  phase : float -> float * float;
      (** Of the grain on the ground at a whole zoom. *)
  grain_px : float -> float;  (** The units of the grain a pixel, there. *)
}

(* Paler than the shade at the foot of the walls. *)
let shadow_strength ~zoom = 0.85 *. grown ~zoom

let shadow_px ~metres ~px_per_metre ~dpr =
  Float.min (36. *. dpr) (0.6 *. metres *. px_per_metre)

(* The higher they are, the more the walls differ from the roof, that a tower keeps its
   shape; low ones stay light. *)
let walls_shades ~dark =
  if dark then ((0.8, 1.5, 0.2), (0.62, 1.8, 0.35))
  else ((0.8, 0.98, 0.2), (0.56, 0.88, 0.3))

let use t part v =
  let gl = t.gl in
  let is_tilted =
    Option.is_some v.tilt
    &&
    match part with
    | Roofs | Walls | Edges | Slopes | Slope_walls -> true
    | Contact | Shadow | Shadow_ends | Bevel -> false
  in
  t.tilted <- is_tilted;
  let p = prog t part in
  let zoom = v.cam.zoom and dpr = v.cam.dpr in
  gl##useProgram p.p;
  let loc name = uniform t p name in
  let one name x = gl##uniform1f (loc name) (Js.float x) in
  let three name (x, y, z) =
    gl##uniform3f (loc name) (Js.float x) (Js.float y) (Js.float z)
  and four name (x, y, z, w) =
    gl##uniform4f (loc name) (Js.float x) (Js.float y) (Js.float z) (Js.float w)
  in
  Option.iter
    (fun tex ->
      gl##activeTexture (gl##._TEXTURE0 + styles_unit);
      gl##bindTexture gl##._TEXTURE_2D_ tex;
      gl##activeTexture gl##._TEXTURE0)
    t.styles;
  Gl.turned_scale gl p.scale ~cos:v.cam.cos ~sin:v.cam.sin
    ~sx:(2. *. v.ppu /. v.w)
    ~sy:(2. *. v.ppu /. v.h);
  Option.iter
    (fun l -> gl##uniform2f l (Js.float (v.w /. 2.)) (Js.float (v.h /. 2.)))
    p.half_viewport;
  let grown = grown ~zoom in
  Option.iter (fun persp -> Perspective.set gl persp v.tilt) p.persp;
  let paper3d () =
    if t.has_grain && is_tilted then begin
      let from = Float.floor zoom -. 4. in
      let units = 0.32 *. Mercator.pixels_per_unit ~zoom:from in
      let place x =
        let r = Float.rem x 256. in
        if r <. 0. then r +. 256. else r
      in
      let up = units *. (v.px_per_metre /. v.ppu) in
      four "u_paper3d"
        (place (v.cam.cx *. units), place (v.cam.cy *. units), units, up);
      one "u_paper_k" (Float.pow 2. (zoom -. from) *. Camera.eye_distance v.cam)
    end
  in
  let rate () =
    if is_tilted then one "u_rate" (0.001 *. grown)
    else one "u_rate" (grown *. v.px_per_metre *. flat_rate ~zoom /. dpr)
  and shadow () =
    let x, y = v.towards in
    four "u_shadow" (x, y, 0.6 *. v.px_per_metre, 36. *. dpr)
  and roof () =
    one "u_opacity" grown;
    paper3d ();
    if t.has_grain && not is_tilted then begin
      let z0 = Float.floor zoom in
      four "u_seen" (zoom, z0, v.grain_px z0, 0.);
      for i = 0 to 4 do
        let x, y = v.phase (z0 +. float i) in
        Typed_array.set t.phases (2 * i) (Js.float x);
        Typed_array.set t.phases ((2 * i) + 1) (Js.float y)
      done;
      ignore
        (Js.Unsafe.meth_call gl "uniform2fv"
           [| Js.Unsafe.inject (loc "u_phases"); Js.Unsafe.inject t.phases |]
          : Js.Unsafe.any)
    end
  and walls () =
    paper3d ();
    let low, high = walls_shades ~dark:v.dark in
    three "u_low" low;
    three "u_high" high;
    one "u_bias" (Float.max 5e-6 (1e-4 *. grown))
  (* From the top left of the screen, 40 degrees over the horizon. *)
  and light () =
    let e, n = Camera.unturn v.cam (-0.5) 0.58 in
    three "u_light" (e, n, 0.643);
    one "u_diffuse" (if v.dark then 0.5 else 0.3)
  in
  match part with
  | Contact -> one "u_strength" grown
  | Shadow ->
      Quads.bind t.quads;
      shadow ();
      let c = shadow_strength ~zoom in
      four "u_colour" (c, c, c, c)
  | Shadow_ends ->
      shadow ();
      let c = tip *. shadow_strength ~zoom in
      four "u_colour" (c, c, c, 1.)
  | Roofs ->
      rate ();
      roof ();
      if not is_tilted then begin
        four "u_over" (0., 0., 0., -1.);
        gl##uniform2f (loc "u_bevel") (Js.float 0.) (Js.float 0.)
      end
  | Bevel ->
      rate ();
      one "u_opacity" grown;
      four "u_over" (0., 0., 0., -1.);
      gl##uniform2f (loc "u_bevel") (Js.float 0.) (Js.float 0.)
  | Walls ->
      Quads.bind t.quads;
      rate ();
      walls ()
  | Slope_walls ->
      Quads.bind t.quads;
      rate ();
      walls ();
      light ()
  | Edges ->
      Quads.bind t.quads;
      rate ();
      one "u_half_width" (0.5 *. dpr);
      one "u_opacity" grown;
      one "u_bias" (Float.max 5e-6 (1e-4 *. grown));
      if is_tilted then begin
        let d = Camera.eye_distance v.cam in
        gl##uniform2f (loc "u_edge_fade")
          (Js.float (1.8 *. d))
          (Js.float (2.8 *. d))
      end
  | Slopes ->
      rate ();
      roof ();
      light ()

let set_over t colour =
  let c : Map_pack.colour =
    match colour with
    | Some (c : Map_pack.colour) ->
        (* Written as it is: premultiplied, unlike a fill. *)
        { c with r = c.r *. c.a; g = c.g *. c.a; b = c.b *. c.a }
    | None -> { r = 0.; g = 0.; b = 0.; a = -1. }
  in
  t.gl##uniform4f
    (uniform t (List.assq Bevel (Lazy.force t.progs_2d_flat)) "u_over")
    (Js.float c.r) (Js.float c.g) (Js.float c.b) (Js.float c.a)

let set_bevel t dx dy =
  t.gl##uniform2f
    (uniform t (List.assq Bevel (Lazy.force t.progs_2d_flat)) "u_bevel")
    (Js.float dx) (Js.float dy)

(* [data]: [size] bytes a point. *)
let bytes_texture_view (gl : Gl.ctx) ~width ~size ~internal ~format padded view
    =
  let height = max 1 ((padded + width - 1) / width) in
  let tex = gl##createTexture in
  gl##activeTexture gl##._TEXTURE0;
  gl##bindTexture gl##._TEXTURE_2D_ tex;
  nearest gl;
  gl##texStorage2D gl##._TEXTURE_2D_ 1 internal width height;
  if size = 2 then gl##pixelStorei gl##._UNPACK_ALIGNMENT_ 2;
  gl##texSubImage2D_fromView gl##._TEXTURE_2D_ 0 0 0 width height format
    gl##._UNSIGNED_BYTE_ view;
  if size = 2 then gl##pixelStorei gl##._UNPACK_ALIGNMENT_ 4;
  tex

let bytes_texture (gl : Gl.ctx) ~width ~size ~internal ~format data =
  let n = Bytes.length data / size in
  let height = max 1 ((n + width - 1) / width) in
  let padded = Bytes.make (size * width * height) (Char.chr 0) in
  Bytes.blit data 0 padded 0 (Bytes.length data);
  bytes_texture_view gl ~width ~size ~internal ~format (width * height)
    (Typed_array.Bytes.to_uint8Array padded)

let corners_texture (gl : Gl.ctx) ~width data =
  bytes_texture gl ~width ~size:4 ~internal:gl##._RGBA8_ ~format:gl##._RGBA data

let corners_texture_of_view (gl : Gl.ctx) ~width view padded =
  bytes_texture_view gl ~width ~size:4 ~internal:gl##._RGBA8_ ~format:gl##._RGBA
    padded view

let rows_texture (gl : Gl.ctx) ~width data =
  bytes_texture gl ~width ~size:2 ~internal:gl##._RG8_
    ~format:(Js.Unsafe.get gl (Js.string "RG"))
    data

let rows_texture_of_view (gl : Gl.ctx) ~width view padded =
  bytes_texture_view gl ~width ~size:2 ~internal:gl##._RG8_
    ~format:(Js.Unsafe.get gl (Js.string "RG"))
    padded view

let bases_texture_of_view (gl : Gl.ctx) ~width view padded =
  let height = max 1 ((padded + width - 1) / width) in
  let const name = Js.Unsafe.get gl (Js.string name) in
  let tex = gl##createTexture in
  gl##activeTexture gl##._TEXTURE0;
  gl##bindTexture gl##._TEXTURE_2D_ tex;
  nearest gl;
  gl##texStorage2D gl##._TEXTURE_2D_ 1 (const "RG16I") width height;
  gl##texSubImage2D_fromView gl##._TEXTURE_2D_ 0 0 0 width height
    (const "RG_INTEGER") (const "SHORT") view;
  tex

let bases_texture gl ~width data =
  let n = Bytes.length data / 4 in
  let height = max 1 ((n + width - 1) / width) in
  let padded = Bytes.make (4 * width * height) '\000' in
  Bytes.blit data 0 padded 0 (Bytes.length data);
  let a = Typed_array.Bytes.to_uint8Array padded in
  bases_texture_of_view gl ~width
    (new%js Typed_array.int16Array_inBuffer
       (a##.buffer##slice a##.byteOffset (a##.byteOffset + a##.byteLength))
       0
       (2 * width * height))
    (width * height)

let set_chunk t part ~points ~rows ~corners ~bases x y =
  let gl = t.gl in
  let bind unit tex =
    gl##activeTexture (gl##._TEXTURE0 + unit);
    gl##bindTexture gl##._TEXTURE_2D_ tex
  in
  bind rows_unit rows;
  if t.tilted && has_bases part then bind bases_unit bases;
  (match part with
  | Slopes | Slope_walls -> Option.iter (bind corners_unit) corners
  | _ -> ());
  gl##activeTexture gl##._TEXTURE0;
  gl##bindTexture gl##._TEXTURE_2D_ points;
  gl##uniform2f (prog t part).centre (Js.float x) (Js.float y)

let set_range t part (low, high) =
  Option.iter
    (fun l -> t.gl##uniform2f l (Js.float low) (Js.float high))
    (prog t part).range

let set_run t part ~rows ~corners =
  let p = prog t part in
  t.gl##uniform1i p.row_shift rows;
  Option.iter (fun l -> t.gl##uniform1i l corners) p.corner_shift

let target t ~w ~h =
  let tw = max 1 ((w + 1) / 2) and th = max 1 ((h + 1) / 2) in
  match List.partition (fun g -> g.tw = tw && g.th = th) t.targets with
  | g :: _, others ->
      t.targets <- g :: others;
      g
  | [], others ->
      let gl = t.gl in
      let kept = List.filteri (fun i _ -> i < 2) others in
      List.iteri
        (fun i g ->
          if i >= 2 then begin
            gl##deleteTexture g.tex;
            gl##deleteFramebuffer g.fbo
          end)
        others;
      let fbo = gl##createFramebuffer in
      let tex = gl##createTexture in
      gl##bindTexture gl##._TEXTURE_2D_ tex;
      let set k v = gl##texParameteri gl##._TEXTURE_2D_ k v in
      set gl##._TEXTURE_MIN_FILTER_ gl##._LINEAR;
      set gl##._TEXTURE_MAG_FILTER_ gl##._LINEAR;
      set gl##._TEXTURE_WRAP_S_ gl##._CLAMP_TO_EDGE_;
      set gl##._TEXTURE_WRAP_T_ gl##._CLAMP_TO_EDGE_;
      gl##texStorage2D gl##._TEXTURE_2D_ 1 gl##._R8_ tw th;
      gl##bindFramebuffer gl##._FRAMEBUFFER fbo;
      gl##framebufferTexture2D gl##._FRAMEBUFFER gl##._COLOR_ATTACHMENT0_
        gl##._TEXTURE_2D_ tex 0;
      let g = { fbo; tex; tw; th } in
      t.targets <- g :: kept;
      g

let make_shade t ~w ~h ~blend_max f =
  let gl = t.gl in
  let g = target t ~w ~h in
  gl##bindFramebuffer gl##._FRAMEBUFFER g.fbo;
  gl##viewport 0 0 g.tw g.th;
  gl##clearColor (Js.float 0.) (Js.float 0.) (Js.float 0.) (Js.float 0.);
  gl##clear gl##._COLOR_BUFFER_BIT_;
  gl##enable gl##._BLEND;
  gl##blendEquation blend_max;
  f ();
  gl##bindFramebuffer_ gl##._FRAMEBUFFER Js.null;
  gl##viewport 0 0 w h;
  gl##blendEquation gl##._FUNC_ADD_

(* A texel for so many device pixels. *)
let contact_factor ~dpr = Float.max 2. (Float.round (1.5 *. dpr))

(* The standard deviation of the blur, in texels: the shade reaches about 5 m, at most 18
   CSS pixels, and falls as the square of the distance to there. *)
let contact_sigma v =
  let dpr = v.cam.dpr in
  let reach = Float.min (18. *. dpr) (5. *. v.px_per_metre) in
  Float.max 0.8 (0.42 *. reach /. contact_factor ~dpr)

(* The buildings just out of the view darken it too: its size, with a margin of three
   standard deviations at most. *)
let contact_size v =
  let f = contact_factor ~dpr:v.cam.dpr in
  let size x = int_of_float (Float.ceil (x /. f)) + 30 in
  (size v.w, size v.h, f)

let make_contact t v ~blend_max f =
  let gl = t.gl in
  let w, h, k = contact_size v in
  let contact = Lazy.force t.contact in
  Blur.start contact ~w ~h;
  gl##enable gl##._BLEND;
  gl##blendEquation blend_max;
  f { v with w = float w *. k; h = float h *. k };
  gl##blendEquation gl##._FUNC_ADD_;
  let tex = Blur.finish contact ~sigma:(contact_sigma v) in
  gl##activeTexture (gl##._TEXTURE0 + contact_unit);
  gl##bindTexture gl##._TEXTURE_2D_ tex;
  gl##activeTexture gl##._TEXTURE0;
  t.contact_tex <- Some tex;
  gl##enable gl##._BLEND

let draw_shade ?(preserve_alpha = false) t v ~contact ~w ~h =
  let gl = t.gl in
  let sp = Lazy.force t.shade_prog in
  let g = target t ~w ~h in
  gl##useProgram sp.shade;
  gl##activeTexture (gl##._TEXTURE0 + contact_unit);
  gl##bindTexture gl##._TEXTURE_2D_
    (match t.contact_tex with Some tex when contact -> tex | _ -> t.none);
  gl##activeTexture gl##._TEXTURE0;
  let cw, ch, k = contact_size v in
  let sx = v.w /. (float cw *. k) and sy = v.h /. (float ch *. k) in
  gl##uniform4f sp.shade_map (Js.float sx) (Js.float sy)
    (Js.float (0.5 -. (0.5 *. sx)))
    (Js.float (0.5 -. (0.5 *. sy)));
  gl##bindTexture gl##._TEXTURE_2D_ g.tex;
  gl##uniform2f sp.shade_step
    (Js.float (0.75 /. float g.tw))
    (Js.float (0.75 /. float g.th));
  Line_program.set_colour gl sp.shade_colour
    (if v.dark then { r = 0.; g = 0.; b = 0.02; a = 0.55 }
     else { r = 0.20; g = 0.15; b = 0.12; a = 0.34 });
  gl##enable gl##._BLEND;
  if preserve_alpha then
    gl##blendFuncSeparate gl##._ONE gl##._ONE_MINUS_SRC_ALPHA_ gl##._ZERO
      gl##._ONE
  else gl##blendFunc gl##._ONE gl##._ONE_MINUS_SRC_ALPHA_;
  gl##drawArrays gl##._TRIANGLES 0 3

let draw_outlines t part ~first ~count =
  Option.iter
    (fun l ->
      t.gl##uniform1i l first;
      Quads.draw t.quads (count - 1))
    (prog t part).first
