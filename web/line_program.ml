open Js_of_ocaml

(* Vertex pulling: no vertex attribute. Vertex k of a batch belongs to segment
   u_first + k / 6, whose endpoints are points read from a texture (u_points, RG32F,
   power-of-two texels per row: mask + shift); k % 6 is one of the 6 corners of the two
   triangles of its quad, of which the indices ([Quads]) use four. Not an instance for
   each quad: [drawElementsInstanced] was measured slower than dense [drawArrays] on both
   Intel Xe and Pixel 8a Mali G715, where these indices take as long on the GPU and less
   on the CPU.

   The stroke programs share the same VAO:
   - [solid_vertex]/[solid_fragment]: plain solid round-cap strokes (mode 0, butt 0,
     offset 0 — ~80-85% of strokes). Minimal VS (2 texelFetches, no u_last), 3 varying
     floats, mediump FP16 distance/alpha, and NO discard (keeps Mali Early-Z / FPK
     enabled).
   - [dashed_vertex]/[dashed_fragment]: butt-ended, offset, wrapped, and dashed strokes
     (modes 0 and 2). No arrow/crossing/portal/shadow/hedge/ramp branches, mediump FS.
   - [deco_vertex]/[deco_fragment]: decorative strokes (arrows, chevrons, tunnel portals,
     bridge drop shadows, hedges, pedestrian crossings, gradient ramps). No offset_join
     or dash branches, mediump FS. *)
let solid_vertex =
  {|#version 300 es
uniform highp sampler2D u_points;
uniform int u_width_mask;
uniform int u_width_shift;
uniform int u_first;
uniform vec2 u_centre;         // view centre, in the coordinates of the points
uniform float u_ppu;           // device pixels per Mercator metre
uniform vec2 u_rot;             // cosine and sine of the bearing
vec2 turned(vec2 v) { return vec2(v.x * u_rot.x - v.y * u_rot.y, v.x * u_rot.y + v.y * u_rot.x); }
uniform vec2 u_half_viewport;  // half the drawing buffer, device pixels
uniform mediump float u_half_width;  // device pixels
uniform float u_depth;         // NDC z for depth testing against opaque fills
out highp vec2 v_pos;          // position in the segment frame: along, across (pixels)
flat out highp float v_len;    // segment length (pixels)
const int corners[6] = int[6](0, 1, 2, 2, 1, 3);
vec2 point(int i) { return texelFetch(u_points, ivec2(i & u_width_mask, i >> u_width_shift), 0).xy; }
void main() {
  int seg = u_first + gl_VertexID / 6;
  int corner = corners[gl_VertexID % 6];
  vec2 a = point(seg);
  vec2 b = point(seg + 1);
  if (abs(a.x) > 1e29 || abs(b.x) > 1e29) {  // a break point: no segment
    gl_Position = vec4(2.0, 2.0, 2.0, 1.0);
    v_pos = vec2(0.0);
    v_len = 0.0;
    return;
  }
  vec2 pa = turned(a - u_centre) * u_ppu;
  vec2 pb = turned(b - u_centre) * u_ppu;
  float r = max(u_half_width, 0.5) + 1.5;
  if (max(pa.x, pb.x) < -u_half_viewport.x - r || min(pa.x, pb.x) > u_half_viewport.x + r ||
      max(pa.y, pb.y) < -u_half_viewport.y - r || min(pa.y, pb.y) > u_half_viewport.y + r) {
    gl_Position = vec4(2.0, 2.0, 2.0, 1.0);
    v_pos = vec2(0.0);
    v_len = 0.0;
    return;
  }
  vec2 d = pb - pa;
  float len = length(d);
  vec2 t = len > 1e-6 ? d / len : vec2(1.0, 0.0);
  vec2 n = vec2(-t.y, t.x);
  bool at_b = (corner & 1) == 1;
  float side = (corner & 2) == 2 ? 1.0 : -1.0;
  vec2 p = (at_b ? pb + t * r : pa - t * r) + n * (side * r);
  v_pos = vec2(at_b ? len + r : -r, side * r);
  v_len = len;
  gl_Position = vec4(p / u_half_viewport, u_depth, 1.0);
}
|}

let solid_fragment shade =
  {|#version 300 es
precision mediump float;
in highp vec2 v_pos;
flat in highp float v_len;
uniform mediump vec4 u_colour;  // premultiplied
uniform mediump float u_half_width;
out mediump vec4 o_colour;
|}
  ^ shade
  ^ {|
void main() {
  highp float ax = v_pos.x < 0.0 ? v_pos.x : (v_pos.x > v_len ? v_pos.x - v_len : 0.0);
  mediump vec2 q = vec2(ax, v_pos.y);
  mediump float d = length(q);
  mediump float alpha = clamp(u_half_width + 0.5 - d, 0.0, 1.0)
                      - clamp(0.5 - u_half_width - d, 0.0, 1.0);
  o_colour = stroke_colour(u_colour) * alpha;
}
|}

let dashed_vertex =
  {|#version 300 es
uniform highp sampler2D u_points;
uniform int u_width_mask;
uniform int u_width_shift;
uniform int u_first;
uniform int u_last;
uniform vec2 u_centre;         // view centre, in the coordinates of the points
uniform float u_ppu;           // device pixels per Mercator metre
uniform vec2 u_rot;            // cosine and sine of the bearing
vec2 turned(vec2 v) { return vec2(v.x * u_rot.x - v.y * u_rot.y, v.x * u_rot.y + v.y * u_rot.x); }
uniform vec2 u_half_viewport;  // half the drawing buffer, device pixels
uniform mediump float u_half_width;  // device pixels
uniform int u_butt;            // 1: butt caps at polyline ends; 2: wrapped closed ring (ghosts at u_first-1, u_last+1)
uniform mediump int u_dashed;  // 0: butt/offset capsule, 1: dashed capsule
uniform highp sampler2D u_dist; // (distance along the polyline, its length) per point
uniform int u_dist_shift;      // the texel of point i is i + u_dist_shift
uniform int u_dist_mask;       // the distances texture's width - 1
uniform int u_dist_wshift;     // and its log2
uniform highp vec4 u_dash;     // (period in device pixels, dash fraction, round, fit)
uniform highp float u_offset;  // device pixels to the left of the line (0: on it)
uniform float u_depth;         // NDC z for depth testing against opaque fills (0.0 when depth off)
out highp vec2 v_pos;          // position in the segment frame: along, across (pixels)
flat out highp float v_len;    // segment length (pixels)
flat out mediump vec2 v_butt;  // butt flags
flat out mediump vec4 v_clip;  // join bisectors (clip_a, clip_b)
flat out highp vec2 v_dash;    // (pattern phase at the segment's start, period), pixels
flat out highp float v_scale;  // the segment's length on the line over its drawn length
const int corners[6] = int[6](0, 1, 2, 2, 1, 3);
vec2 point(int i) { return texelFetch(u_points, ivec2(i & u_width_mask, i >> u_width_shift), 0).xy; }
// The point at distance o to the left of the polyline at q (pixels), between the
// directions tin (from the point before) and tout (to the point after), of lengths lin
// and lout: on the bisector of the two normals (a miter), moved along each segment by
// at most tan 60 o (so at most 2 o away) and half the shorter one (an inner corner of
// short segments: no spike). Both segments at q compute it from the same three points, so the
// offset polyline stays joined.
vec2 offset_join(vec2 q, vec2 tin, float lin, vec2 tout, float lout, float o) {
  vec2 nin = vec2(-tin.y, tin.x), nout = vec2(-tout.y, tout.x);
  float c = 1.0 + dot(nin, nout);
  if (c < 1e-6) return q;  // a U-turn: no side, the vertex itself
  vec2 m = (nin + nout) / c;          // length 1 / cos(half the turn)
  float lm = length(m);
  if ((tin.x * tout.y - tin.y * tout.x) * o > 0.0) {
    // Inner corner: clamp along-segment shift to half the shorter neighbour and tan 60.
    float tn = sqrt(max(lm * lm - 1.0, 0.0));  // tan(half the turn)
    float tmax = 0.5 * min(lin, lout) / max(abs(o), 1e-6);
    float tc = min(tn, min(tmax, sqrt(3.0)));
    if (tc < tn) m *= tc / tn;
  } else if (lm > 2.0) {
    // Outer corner: cannot fold over; apply only the 60 deg miter limit (sec 60 = 2).
    m *= 2.0 / lm;
  }
  return q + o * m;
}
void main() {
  int seg = u_first + gl_VertexID / 6;
  int corner = corners[gl_VertexID % 6];  // bit 0: end (a or b), bit 1: side
  vec2 a = point(seg);
  vec2 b = point(seg + 1);
  if (abs(a.x) > 1e29 || abs(b.x) > 1e29) {  // a break point: no segment
    gl_Position = vec4(2.0, 2.0, 2.0, 1.0);
    v_pos = vec2(0.0);
    v_len = 0.0;
    v_butt = vec2(0.0);
    v_clip = vec4(0.0);
    v_dash = vec2(0.0, 1.0);
    v_scale = 1.0;
    return;
  }
  vec2 pa = turned(a - u_centre) * u_ppu;
  vec2 pb = turned(b - u_centre) * u_ppu;
  float hw = float(u_half_width);
  float rc = max(hw, 0.5) + 2.0 * abs(u_offset) + 2.5;
  if (max(pa.x, pb.x) < -u_half_viewport.x - rc || min(pa.x, pb.x) > u_half_viewport.x + rc ||
      max(pa.y, pb.y) < -u_half_viewport.y - rc || min(pa.y, pb.y) > u_half_viewport.y + rc) {
    gl_Position = vec4(2.0, 2.0, 2.0, 1.0);
    v_pos = vec2(0.0);
    v_len = 0.0;
    v_butt = vec2(0.0);
    v_clip = vec4(0.0);
    v_dash = vec2(0.0, 1.0);
    v_scale = 1.0;
    return;
  }
  vec2 d = pb - pa;
  float len = length(d);
  vec2 t = len > 1e-6 ? d / len : vec2(1.0, 0.0);
  vec2 n = vec2(-t.y, t.x);
  vec2 t0 = t;  // the segment's direction on the line (the joins' bisectors)
  bool at_b = (corner & 1) == 1;
  float side = (corner & 2) == 2 ? 1.0 : -1.0;
  bool beside = u_offset != 0.0 && len > 1e-6;
  bool wrapped = u_butt == 2;
  bool clip = u_butt == 1 || beside;
  // Fetch neighbour points once and reuse for both offset_join and join bisectors.
  vec2 prev_pt = (clip && (wrapped || seg > u_first)) ? point(seg - 1) : vec2(1e30);
  vec2 next_pt = (clip && (wrapped || seg + 1 < u_last)) ? point(seg + 2) : vec2(1e30);
  bool has_prev = abs(prev_pt.x) < 1e29;
  bool has_next = abs(next_pt.x) < 1e29;
  bool butt_a = u_butt == 1 && !has_prev;
  bool butt_b = u_butt == 1 && !has_next;
  float lp = 0.0, ln = 0.0;
  vec2 tin = vec2(0.0), tout = vec2(0.0);
  if (has_prev) {
    vec2 dp = pa - turned(prev_pt - u_centre) * u_ppu;
    lp = length(dp);
    if (lp > 1e-6) tin = dp / lp;
  }
  if (has_next) {
    vec2 dn = turned(next_pt - u_centre) * u_ppu - pb;
    ln = length(dn);
    if (ln > 1e-6) tout = dn / ln;
  }
  float scale = 1.0;
  if (beside) {
    // Beside the line: the segment moved to the left by u_offset, its ends on the
    // joins with its neighbours in the same polyline (none at a break point).
    vec2 qa = lp > 1e-6 ? offset_join(pa, tin, lp, t0, len, u_offset) : pa + u_offset * n;
    vec2 qb = ln > 1e-6 ? offset_join(pb, t0, len, tout, ln, u_offset) : pb + u_offset * n;
    float l2 = length(qb - qa);
    if (l2 <= 1e-6) {
      gl_Position = vec4(2.0, 2.0, 2.0, 1.0);
      v_pos = vec2(0.0);
      v_len = 0.0;
      v_butt = vec2(0.0);
      v_clip = vec4(0.0);
      v_dash = vec2(0.0, 1.0);
      v_scale = 1.0;
      return;
    }
    scale = len / l2;
    pa = qa;
    pb = qb;
    d = pb - pa;
    len = l2;
    t = d / len;
    n = vec2(-t.y, t.x);
  }
  // At interior joins of butt-ended polylines (bridges) and offset strokes, clip at the
  // miter bisector so joins never protrude past a square bridge end or double-blend on
  // translucent offset bands.
  vec2 clip_a = vec2(0.0);
  if (lp > 1e-6 && len > 1e-6) {
    vec2 bi = tin + t0;
    float lb = length(bi);
    if (lb > 1e-3) {
      bi /= lb;
      clip_a = vec2(dot(bi, t), dot(bi, n));
    }
  }
  vec2 clip_b = vec2(0.0);
  if (ln > 1e-6 && len > 1e-6) {
    vec2 bi = t0 + tout;
    float lb = length(bi);
    if (lb > 1e-3) {
      bi /= lb;
      clip_b = vec2(dot(bi, t), dot(bi, n));
    }
  }
  float r = max(hw, 0.5) + 1.0;
  float ea = butt_a ? 0.0 : r, eb = butt_b ? 0.0 : r;
  vec2 p = (at_b ? pb + t * eb : pa - t * ea) + n * (side * r);
  v_pos = vec2(at_b ? len + eb : -ea, side * r);
  v_len = len;
  v_butt = vec2(butt_a ? 1.0 : 0.0, butt_b ? 1.0 : 0.0);
  v_clip = vec4(clip_a, clip_b);
  v_scale = scale;
  v_dash = vec2(0.0, 1.0);
  if (u_dashed != 0) {
    // The pattern's phase at a, reduced modulo the period here (small numbers for the
    // fragments); with fitting, a whole number of periods along the polyline.
    int j = seg + u_dist_shift;
    vec2 sl = texelFetch(u_dist, ivec2(j & u_dist_mask, j >> u_dist_wshift), 0).xy;
    float period = u_dash.x;
    float lpx = sl.y * u_ppu;
    if (u_dash.w > 0.5 && lpx > 1e-3) period = lpx / max(1.0, floor(lpx / period + 0.5));
    float ph = sl.x * u_ppu / period;
    v_dash = vec2((ph - floor(ph)) * period, period);
  }
  gl_Position = vec4(p / u_half_viewport, u_depth, 1.0);
}
|}

let dashed_fragment =
  {|#version 300 es
precision mediump float;
in highp vec2 v_pos;
flat in highp float v_len;
flat in mediump vec2 v_butt;
flat in mediump vec4 v_clip;
flat in highp vec2 v_dash;
flat in highp float v_scale;
uniform mediump vec4 u_colour;  // premultiplied
uniform mediump float u_half_width;
uniform mediump int u_dashed;
uniform highp vec4 u_dash;
uniform highp float u_offset;
out mediump vec4 o_colour;
void main() {
  bool full_clip = u_offset != 0.0;
  if ((full_clip || v_pos.x < 0.0) && dot(vec2(v_pos), v_clip.xy) < -1e-3) discard;
  if ((full_clip || v_pos.x > v_len) && dot(vec2(v_pos.x - v_len, v_pos.y), v_clip.zw) > 1e-3) discard;
  highp float ax = 0.0;
  if (v_butt.x < 0.5 && v_pos.x < 0.0) ax = v_pos.x;
  else if (v_butt.y < 0.5 && v_pos.x > v_len) ax = v_pos.x - v_len;
  float d = length(vec2(ax, v_pos.y));
  float cover = 1.0;
  if (u_dashed != 0) {
    // The pattern at the along coordinate clamped to the segment: in the caps (joins)
    // that of the end point, so both capsules at a vertex agree.
    highp float u = v_dash.x + clamp(v_pos.x, 0.0, v_len) * v_scale;
    highp float k = abs(u - v_dash.y * floor(u / v_dash.y + 0.5));
    highp float hd = 0.5 * u_dash.y * v_dash.y;
    highp float inv_s = 1.0 / v_scale;
    if (u_dash.z > 0.5) d = length(vec2(float(max(k - hd, 0.0) * inv_s), d));
    else {
      float h = float(hd * inv_s), dk = float(k * inv_s);
      cover = clamp(h + 0.5 - dk, 0.0, 1.0) - clamp(0.5 - h - dk, 0.0, 1.0);
    }
  }
  float alpha = (clamp(u_half_width + 0.5 - d, 0.0, 1.0)
              - clamp(0.5 - u_half_width - d, 0.0, 1.0)) * cover;
  if (alpha <= 0.0) discard;
  o_colour = u_colour * alpha;
}
|}

let deco_vertex =
  {|#version 300 es
uniform highp sampler2D u_points;
uniform int u_width_mask;
uniform int u_width_shift;
uniform int u_first;
uniform int u_last;
uniform vec2 u_centre;         // view centre, in the coordinates of the points
uniform float u_ppu;           // device pixels per Mercator metre
uniform vec2 u_rot;            // cosine and sine of the bearing
vec2 turned(vec2 v) { return vec2(v.x * u_rot.x - v.y * u_rot.y, v.x * u_rot.y + v.y * u_rot.x); }
uniform vec2 u_half_viewport;  // half the drawing buffer, device pixels
uniform mediump float u_half_width;  // device pixels
uniform int u_butt;            // 1: butt caps at polyline ends (bridge drop shadows)
uniform mediump int u_mode;    // 1: one-way arrows, 3: double-headed arrows, 4: tunnel portals, 5: soft bridge shadow, 6: hedge, 7/8: single/double arrows by arc length, 9: route chevrons, -2: pedestrian crossing, -3: ramp
uniform vec2 u_arrow;          // (spacing, device pixels per CSS pixel); mode 9: the spacing in Mercator metres
uniform highp sampler2D u_dist; // (distance along the polyline, its length) per point
uniform int u_dist_shift;      // the texel of point i is i + u_dist_shift
uniform int u_dist_mask;       // the distances texture's width - 1
uniform int u_dist_wshift;     // and its log2
uniform vec4 u_dash;           // mode 9: (opacity of the odd chevrons, -, -, -)
uniform float u_depth;         // NDC z for depth testing against opaque fills (0.0 when depth off)
out highp vec2 v_pos;          // position in the segment frame: along, across (pixels)
flat out highp float v_len;    // segment length or arrow period
flat out mediump vec2 v_butt;  // butt flags or (tip, shaft half-width)
flat out mediump vec4 v_arrow; // join bisectors or (u0, hh, hl, 1 / hypot(hh, hl))
flat out mediump vec2 v_dash;  // modes 1, 3, 7 to 9: (rank of first arrow mod 2, odd opacity); mode 5: (spread, dir_bias); mode 6: (light, 0)
out highp vec2 v_ground;       // mode 6: metres; mode -3: (start, end) ramp fraction
const int corners[6] = int[6](0, 1, 2, 2, 1, 3);
vec2 point(int i) { return texelFetch(u_points, ivec2(i & u_width_mask, i >> u_width_shift), 0).xy; }
void main() {
  int seg = u_first + gl_VertexID / 6;
  int corner = corners[gl_VertexID % 6];  // bit 0: end (a or b), bit 1: side
  vec2 a = point(seg);
  vec2 b = point(seg + 1);
  if (abs(a.x) > 1e29 || abs(b.x) > 1e29) {  // a break point: no segment
    gl_Position = vec4(2.0, 2.0, 2.0, 1.0);
    v_pos = vec2(0.0);
    v_len = 0.0;
    v_butt = vec2(0.0);
    v_arrow = vec4(0.0);
    v_dash = vec2(0.0, 1.0);
    v_ground = vec2(0.0);
    return;
  }
  v_dash = vec2(0.0, 1.0);
  v_ground = vec2(0.0);
  vec2 pa = turned(a - u_centre) * u_ppu;
  vec2 pb = turned(b - u_centre) * u_ppu;
  float hw_f = float(u_half_width);
  float rc = max(hw_f, 0.5) + (u_mode == 4 ? 6.0 * u_arrow.y : (u_mode == 5 ? 1.5 * u_arrow.y + 2.5 : 2.5));
  if (u_mode >= 7) rc += 12.0 * u_arrow.y;
  if (max(pa.x, pb.x) < -u_half_viewport.x - rc || min(pa.x, pb.x) > u_half_viewport.x + rc ||
      max(pa.y, pb.y) < -u_half_viewport.y - rc || min(pa.y, pb.y) > u_half_viewport.y + rc) {
    gl_Position = vec4(2.0, 2.0, 2.0, 1.0);
    v_pos = vec2(0.0);
    v_len = 0.0;
    v_butt = vec2(0.0);
    v_arrow = vec4(0.0);
    return;
  }
  vec2 d = pb - pa;
  float len = length(d);
  vec2 t = len > 1e-6 ? d / len : vec2(1.0, 0.0);
  vec2 n = vec2(-t.y, t.x);
  if (u_mode == -2) {
    // A crossing: a rectangle over the width of the road, no longer along it than
    // it is wide.
    float hl = min(0.5 * len, 0.8 * hw_f);
    float s = (corner & 1) == 1 ? 1.0 : -1.0;
    float side = (corner & 2) == 2 ? 1.0 : -1.0;
    v_pos = vec2(s * (hl + 1.0), side * (hw_f + 1.0));
    v_len = hl;
    v_butt = vec2(u_arrow.y, 0.0);
    v_arrow = vec4(0.0);
    gl_Position = vec4((0.5 * (pa + pb) + t * v_pos.x + n * v_pos.y) / u_half_viewport, u_depth, 1.0);
    return;
  }
  bool at_b = (corner & 1) == 1;
  float side = (corner & 2) == 2 ? 1.0 : -1.0;
  if (u_mode == 1 || u_mode == 3 || u_mode >= 7) {
    bool chevron = u_mode == 9;
    bool dbl = u_mode == 3 || u_mode == 8;
    float hw = hw_f;
    float k = u_arrow.y;
    float baseL = clamp(10.0 + 0.25 * (2.0 * hw / k - 4.0), 10.0, 15.0) * k;
    float L = dbl ? 1.35 * baseL : baseL;
    float spacing = max(u_arrow.x, 8.0 * baseL);
    float hh = min((dbl ? 0.27 : 0.32) * L, hw - 0.5 * k);
    float cl = 3.8 * k;
    float cw = min(2.4 * k, max(0.0, hw - 0.5 * k));
    float ct = 0.80 * k;
    float extent = len;
    float start = 0.0, end = len;
    float period, first, after, origin;  // origin: of the first period, along the segment
    if (u_mode >= 7) {
      // The segment containing the centre owns the entire arrow, even if
      // both ends of the arrow lie on neighbouring subdivisions.
      int j = seg + u_dist_shift;
      vec2 sl = texelFetch(u_dist, ivec2(j & u_dist_mask, j >> u_dist_wshift), 0).xy;
      start = sl.x;
      end = texelFetch(u_dist, ivec2((j+1) & u_dist_mask, (j+1) >> u_dist_wshift), 0).x;
      extent = sl.y;
    }
    if (chevron) {
      // Pinned to the ground: chevron i is i periods from the start, but at
      // the very ends. The distances may be those of another shape of the
      // line (Route_alignment): scale them to this segment.
      float scale = len / max(end - start, 1e-6);
      first = max(1.0, ceil(start / u_arrow.x));
      after = min(ceil(end / u_arrow.x), ceil((extent - 6.0 * k / u_ppu) / u_arrow.x));
      period = u_arrow.x * scale;
      origin = (first * u_arrow.x - start) * scale - 0.5 * period;
      v_dash = vec2(mod(first, 2.0), u_dash.x);
    } else {
      // Pinned to the ground: one arrow in the middle of the line, then at its
      // quarters, its eighths... Zooming never moves them, it only fades in those
      // halfway between the others (of odd rank) once these are 1.2 spacings apart.
      float scale = u_mode >= 7 ? u_ppu : 1.0;
      float px = max(extent * scale, 1e-6);
      float least = max(L + 4.0 * k, 0.4 * spacing);
      float level = log2(px / (0.6 * spacing));
      float halvings = max(1.0, floor(level));
      float parts = round(exp2(halvings));  // exp2 may be inexact
      // Ranks from the lengths on the ground: at any zoom, the same segment owns
      // an arrow next to a vertex.
      first = max(1.0, ceil(start / max(extent, 1e-6) * parts));
      after = min(parts, ceil(end / max(extent, 1e-6) * parts));
      period = px / parts;
      origin = (first - 0.5) * period - start * scale;
      v_dash = vec2(mod(first, 2.0),
                    smoothstep(0.0, 0.2, halvings > 1.0 ? level - halvings : log2(px / least)));
      extent = px;
    }
    bool hidden = chevron
      ? cw <= 0.5 * k
      : hh <= 0.0 || extent < max(L + 4.0 * k, 0.4 * spacing);
    if (hidden || after <= first || len < 1e-6) {
      gl_Position = vec4(2.0, 2.0, 2.0, 1.0);
      v_pos = vec2(0.0);
      v_len = 0.0;
      v_butt = vec2(0.0);
      v_arrow = vec4(0.0);
      v_dash = vec2(0.0, 1.0);
      return;
    }
    float hl = (dbl ? 0.29 : 0.42) * L;
    float sh = clamp(0.08 * baseL, 0.8 * k, 1.1 * k);
    float ry = (chevron ? cw + ct : hh) + 1.5;
    float margin = (chevron ? cl + ct : 0.5 * L) + 1.0;
    float x = at_b ? (after - first - 0.5) * period + margin : 0.5 * period - margin;
    vec2 p = pa + t * (origin + x) + n * (side * ry);
    v_pos = vec2(x, side * ry);
    v_len = period;
    v_butt = vec2(0.5 * L, sh);
    v_arrow = chevron ? vec4(cl, cw, ct, 0.0) : vec4(0.5 * L - hl, hh, hl, 1.0 / length(vec2(hh, hl)));
    gl_Position = vec4(p / u_half_viewport, u_depth, 1.0);
    return;
  }
  if (u_mode == 4) {
    // Tunnel portal wings (>====<) at polyline start/end points; cull all interior segments.
    vec2 prev_pt = seg > u_first ? point(seg - 1) : vec2(1e30);
    vec2 next_pt = seg + 1 < u_last ? point(seg + 2) : vec2(1e30);
    bool end_a = abs(prev_pt.x) > 1e29;
    bool end_b = abs(next_pt.x) > 1e29;
    if ((!end_a && !end_b) || len <= 1e-3) {
      gl_Position = vec4(2.0, 2.0, 2.0, 1.0);
      v_pos = vec2(0.0);
      v_len = 0.0;
      v_butt = vec2(0.0);
      v_arrow = vec4(0.0);
      return;
    }
    float k = u_arrow.y;
    float wing = 2.1 * k;
    float thick = 0.65 * k;
    float ry = hw_f + wing + thick + 1.5;
    float ea = end_a ? (wing + thick + 1.5) : 0.0;
    float eb = end_b ? (wing + thick + 1.5) : 0.0;
    vec2 p = (at_b ? pb + t * eb : pa - t * ea) + n * (side * ry);
    v_pos = vec2(at_b ? len + eb : -ea, side * ry);
    v_len = len;
    v_butt = vec2(end_a ? 1.0 : 0.0, end_b ? 1.0 : 0.0);
    v_arrow = vec4(wing, thick, 0.0, 0.0);
    gl_Position = vec4(p / u_half_viewport, u_depth, 1.0);
    return;
  }
  bool clip = u_butt == 1;
  vec2 prev_pt = (clip && seg > u_first) ? point(seg - 1) : vec2(1e30);
  vec2 next_pt = (clip && seg + 1 < u_last) ? point(seg + 2) : vec2(1e30);
  bool has_prev = abs(prev_pt.x) < 1e29;
  bool has_next = abs(next_pt.x) < 1e29;
  bool butt_a = clip && !has_prev;
  bool butt_b = clip && !has_next;
  vec2 clip_a = vec2(0.0);
  if (has_prev && len > 1e-6) {
    vec2 dp = pa - turned(prev_pt - u_centre) * u_ppu;
    float lp = length(dp);
    if (lp > 1e-6) {
      vec2 bi = dp / lp + t;
      float lb = length(bi);
      if (lb > 1e-3) {
        bi /= lb;
        clip_a = vec2(dot(bi, t), dot(bi, n));
      }
    }
  }
  vec2 clip_b = vec2(0.0);
  if (has_next && len > 1e-6) {
    vec2 dn = turned(next_pt - u_centre) * u_ppu - pb;
    float ln = length(dn);
    if (ln > 1e-6) {
      vec2 bi = t + dn / ln;
      float lb = length(bi);
      if (lb > 1e-3) {
        bi /= lb;
        clip_b = vec2(dot(bi, t), dot(bi, n));
      }
    }
  }
  if (u_mode == 5) {
    // Soft directional drop shadow perpendicular to the bridge only (never spills past butt ends).
    float spread = u_arrow.y;
    float dir_bias = dot(n, normalize(vec2(0.85, -1.0)));
    v_dash = vec2(spread, dir_bias);
  }
  if (u_mode == 6) {
    // The side of the hedge in the light, from the top left of the screen.
    v_dash = vec2(dot(n, vec2(-0.64, 0.77)), 0.0);
  }
  float r = (u_mode == 6) ? 1.25 * hw_f + 1.0 : (u_mode == 5) ? (hw_f + 1.35 * u_arrow.y + 1.0) : (max(hw_f, 0.5) + 1.0);
  float ea = butt_a ? 0.0 : r, eb = butt_b ? 0.0 : r;
  vec2 p = (at_b ? pb + t * eb : pa - t * ea) + n * (side * r);
  v_pos = vec2(at_b ? len + eb : -ea, side * r);
  v_len = len;
  v_butt = vec2(butt_a ? 1.0 : 0.0, butt_b ? 1.0 : 0.0);
  v_arrow = vec4(clip_a, clip_b);
  if (u_mode == -3) {
    // The place of both ends along the line, from 0 to 1.
    int j = seg + u_dist_shift;
    vec2 sl = texelFetch(u_dist, ivec2(j & u_dist_mask, j >> u_dist_wshift), 0).xy;
    float e = texelFetch(u_dist, ivec2((j+1) & u_dist_mask, (j+1) >> u_dist_wshift), 0).x;
    v_ground = vec2(sl.x, e) / max(sl.y, 1e-6);
  }
  if (u_mode == 6)
    v_ground = u_centre + vec2(p.x * u_rot.x + p.y * u_rot.y, p.y * u_rot.x - p.x * u_rot.y) / u_ppu;
  gl_Position = vec4(p / u_half_viewport, u_depth, 1.0);
}
|}

(* Decorative modes: arrows (1, 3, 7, 8), chevrons (9), tunnel portals (4), bridge drop
   shadows (5), hedges (6), pedestrian crossings (-2), and gradient ramps (-3). *)
let deco_fragment =
  {|#version 300 es
precision mediump float;
in highp vec2 v_pos;
flat in highp float v_len;
flat in mediump vec2 v_butt;
flat in mediump vec4 v_arrow;
flat in mediump vec2 v_dash;
in highp vec2 v_ground;
uniform mediump vec4 u_colour;  // premultiplied
uniform mediump float u_half_width;
uniform mediump int u_mode;
uniform mediump sampler2D u_ramp;  // mode -3: colours along the line
uniform mediump sampler2D u_noise; // mode 6: 256x256 lattice noise LUT on unit 2
out mediump vec4 o_colour;
float noise(highp vec2 p) {
  highp vec2 i = floor(p);
  vec2 f = vec2(p - i);
  f = f * f * (3.0 - 2.0 * f);
  vec4 h = texelFetch(u_noise, ivec2(i) & 255, 0);
  return mix(mix(h.r, h.g, f.x), mix(h.b, h.a, f.x), f.y);
}
void main() {
  if (u_mode == -2) {
    // White stripes along the road, the ground between them darker: they show on a
    // white road too.
    float w = 2.0 * u_half_width;
    float n = max(2.0, round(w / (4.4 * v_butt.x) - 0.5)) + 0.5;  // a stripe at each edge
    float period = w / n;
    float x = mod(float(v_pos.y) + u_half_width + 0.25 * period, period) - 0.5 * period;
    float stripe = clamp(0.5 + 0.25 * period - abs(x), 0.0, 1.0);
    float inside = clamp(float(v_len) + 0.5 - abs(float(v_pos.x)), 0.0, 1.0)
                 * clamp(u_half_width + 0.5 - abs(float(v_pos.y)), 0.0, 1.0);
    if (inside <= 0.0) discard;
    o_colour = mix(vec4(0.0, 0.0, 0.0, 0.30 * u_colour.a), u_colour, stripe) * inside;
    return;
  }
  if (u_mode == 1 || u_mode == 3 || u_mode == 7 || u_mode == 8) {
    highp float period = v_len;
    highp float i = floor(v_pos.x / period);
    float u = float(v_pos.x - (i + 0.5) * period);
    float v = abs(float(v_pos.y));
    float tip = v_butt.x, sh = v_butt.y;
    float u0 = v_arrow.x, hh = v_arrow.y, hl = v_arrow.z, inv_hyp = v_arrow.w;
    bool dbl = u_mode == 3 || u_mode == 8;
    float ua = dbl ? abs(u) : u;
    float d_tri = max(u0 - ua, (v * hl - (tip - ua) * hh) * inv_hyp);
    float d_shaft = dbl
      ? max(v - sh, ua - u0 - 0.5)
      : max(v - sh, max(-tip - u, u - u0 - 0.5));
    float alpha = clamp(0.5 - min(d_tri, d_shaft), 0.0, 1.0);
    highp float parity = mod(float(v_dash.x) + i, 2.0);
    if (parity > 0.5) alpha *= v_dash.y;
    if (alpha <= 0.0) discard;
    vec4 col = u_colour;
    if (dbl) {
      // +u points in motor-vehicle one-way direction (u_colour, black);
      // -u points in the bicycle-only contraflow direction (cycling blue).
      vec4 bike = vec4(0.071, 0.251, 0.902, 1.0);
      col = mix(bike, u_colour, smoothstep(-0.5, 0.5, u));
    }
    o_colour = col * alpha;
    return;
  }
  if (u_mode == 9) {
    highp float i = floor(v_pos.x / v_len);
    float u = float(v_pos.x - (i + 0.5) * v_len);
    float v = abs(float(v_pos.y));
    float cl = v_arrow.x, cw = v_arrow.y, ct = v_arrow.z;
    vec2 a_pt = vec2(-0.30 * cl, cw);
    vec2 b_pt = vec2(0.70 * cl, 0.0);
    vec2 pa = vec2(u, v) - a_pt;
    vec2 ba = b_pt - a_pt;
    float h = clamp(dot(pa, ba) / dot(ba, ba), 0.0, 1.0);
    float d = length(pa - ba * h);
    float alpha = clamp(ct + 0.5 - d, 0.0, 1.0);
    highp float parity = mod(float(v_dash.x) + i, 2.0);
    if (parity > 0.5) alpha *= v_dash.y;
    if (alpha <= 0.0) discard;
    o_colour = u_colour * alpha;
    return;
  }
  if (u_mode == 4) {
    float wing = v_arrow.x, thick = v_arrow.y;
    float v = abs(float(v_pos.y)) - u_half_width;
    float d = 1e6;
    if (v_butt.x > 0.5) {
      float u = float(-v_pos.x);
      float p1 = clamp(0.5 * (u + v), 0.0, wing);
      float d1 = length(vec2(u - p1, v - p1));
      float p2 = clamp(float(v_pos.x), 0.0, wing * 0.65);
      float d2 = length(vec2(float(v_pos.x) - p2, v));
      d = min(d, min(d1, d2));
    }
    if (v_butt.y > 0.5) {
      float u = float(v_pos.x - v_len);
      float p1 = clamp(0.5 * (u + v), 0.0, wing);
      float d1 = length(vec2(u - p1, v - p1));
      float x_in = float(v_len - v_pos.x);
      float p2 = clamp(x_in, 0.0, wing * 0.65);
      float d2 = length(vec2(x_in - p2, v));
      d = min(d, min(d1, d2));
    }
    float alpha = clamp(thick + 0.5 - d, 0.0, 1.0);
    if (alpha <= 0.0) discard;
    o_colour = u_colour * alpha;
    return;
  }
  if (v_pos.x < 0.0 && dot(vec2(v_pos), v_arrow.xy) < -1e-3) discard;
  if (v_pos.x > v_len && dot(vec2(v_pos.x - v_len, v_pos.y), v_arrow.zw) > 1e-3) discard;
  highp float ax = 0.0;
  if (v_butt.x < 0.5 && v_pos.x < 0.0) ax = v_pos.x;
  else if (v_butt.y < 0.5 && v_pos.x > v_len) ax = v_pos.x - v_len;
  float d = length(vec2(ax, v_pos.y));
  if (u_mode == 5) {
    float spread = v_dash.x;
    float side_sign = v_pos.y >= 0.0 ? 1.0 : -1.0;
    float s_eff = spread * (0.60 + 0.65 * clamp(side_sign * v_dash.y, -1.0, 1.0));
    float edge = max(d - u_half_width, 0.0);
    float t = clamp(1.0 - edge / max(s_eff, 0.5), 0.0, 1.0);
    float alpha = t * t;
    if (alpha <= 0.0) discard;
    o_colour = u_colour * alpha;
    return;
  }
  if (u_mode == 6) {
    // Leaves: an uneven edge and shades that stay in place on the ground.
    float detail = smoothstep(1.2, 4.0, u_half_width);
    float w = u_half_width * (1.0 + detail * 0.45 * (noise(v_ground * 0.9) - 0.5));
    float alpha = clamp(w + 0.5 - d, 0.0, 1.0);
    if (alpha <= 0.0) discard;
    float light = float(v_pos.y) / w * v_dash.x;
    float leaves = 0.6 * noise(v_ground * 1.3 + 17.0) + 0.4 * noise(v_ground * 3.1) - 0.5;
    o_colour = vec4(min(u_colour.rgb * (1.0 + detail * (0.18 * light + 0.30 * leaves)), 1.0), 1.0) * alpha;
    return;
  }
  float alpha = clamp(u_half_width + 0.5 - d, 0.0, 1.0)
              - clamp(0.5 - u_half_width - d, 0.0, 1.0);
  if (alpha <= 0.0) discard;
  float n = float(textureSize(u_ramp, 0).x);
  float s = float(mix(v_ground.x, v_ground.y, clamp(v_pos.x / max(v_len, 1e-3), 0.0, 1.0)));
  o_colour = textureLod(u_ramp, vec2((s * (n - 1.0) + 0.5) / n, 0.5), 0.0) * alpha;
}
|}

type solid_prog = {
  s_program : WebGL.program Js.t;
  s_width_mask : int WebGL.uniformLocation Js.t;
  s_width_shift : int WebGL.uniformLocation Js.t;
  s_first : int WebGL.uniformLocation Js.t;
  s_centre : [ `vec2 ] WebGL.uniformLocation Js.t;
  s_ppu : Js.number_t WebGL.uniformLocation Js.t;
  s_half_viewport : [ `vec2 ] WebGL.uniformLocation Js.t;
  s_half_width : Js.number_t WebGL.uniformLocation Js.t;
  s_colour : [ `vec4 ] WebGL.uniformLocation Js.t;
  s_depth : Js.number_t WebGL.uniformLocation Js.t;
  mutable s_last_width : int;
  s_rot : [ `vec2 ] WebGL.uniformLocation Js.t;
  mutable s_last_ppu : float;
  mutable s_last_cos : float;
  mutable s_last_sin : float;
  mutable s_last_w : float;
  mutable s_last_h : float;
  mutable s_last_cx : float;
  mutable s_last_cy : float;
  mutable s_last_depth : float;
  mutable s_last_r : float;
  mutable s_last_g : float;
  mutable s_last_b : float;
  mutable s_last_a : float;
  mutable s_last_half_width : float;
}

type dashed_prog = {
  d_program : WebGL.program Js.t;
  d_width_mask : int WebGL.uniformLocation Js.t;
  d_width_shift : int WebGL.uniformLocation Js.t;
  d_first : int WebGL.uniformLocation Js.t;
  d_last : int WebGL.uniformLocation Js.t;
  d_centre : [ `vec2 ] WebGL.uniformLocation Js.t;
  d_ppu : Js.number_t WebGL.uniformLocation Js.t;
  d_rot : [ `vec2 ] WebGL.uniformLocation Js.t;
  d_half_viewport : [ `vec2 ] WebGL.uniformLocation Js.t;
  d_half_width : Js.number_t WebGL.uniformLocation Js.t;
  d_butt : int WebGL.uniformLocation Js.t;
  d_dashed : int WebGL.uniformLocation Js.t;
  d_colour : [ `vec4 ] WebGL.uniformLocation Js.t;
  d_dist_shift : int WebGL.uniformLocation Js.t;
  d_dist_mask : int WebGL.uniformLocation Js.t;
  d_dist_wshift : int WebGL.uniformLocation Js.t;
  d_dash : [ `vec4 ] WebGL.uniformLocation Js.t;
  d_offset : Js.number_t WebGL.uniformLocation Js.t;
  d_depth : Js.number_t WebGL.uniformLocation Js.t;
  mutable d_last_width : int;
  mutable d_last_dist_width : int;
  mutable d_last_ppu : float;
  mutable d_last_cos : float;
  mutable d_last_sin : float;
  mutable d_last_w : float;
  mutable d_last_h : float;
  mutable d_last_cx : float;
  mutable d_last_cy : float;
  mutable d_last_depth : float;
  mutable d_last_r : float;
  mutable d_last_g : float;
  mutable d_last_b : float;
  mutable d_last_a : float;
  mutable d_last_offset : float;
  mutable d_last_butt : int;
  mutable d_last_dashed : int;
  mutable d_last_half_width : float;
  mutable d_last_dist_shift : int;
  mutable d_last_dash_p : float;
  mutable d_last_dash_f : float;
  mutable d_last_dash_r : float;
  mutable d_last_dash_fit : float;
}

type t = {
  gl : Gl.ctx;
  default_solid : solid_prog;
  mutable solid : solid_prog;
  dashed : dashed_prog;
  program : WebGL.program Js.t;
  width_mask : int WebGL.uniformLocation Js.t;
  width_shift : int WebGL.uniformLocation Js.t;
  first : int WebGL.uniformLocation Js.t;
  last : int WebGL.uniformLocation Js.t;
  centre : [ `vec2 ] WebGL.uniformLocation Js.t;
  ppu : Js.number_t WebGL.uniformLocation Js.t;
  half_viewport : [ `vec2 ] WebGL.uniformLocation Js.t;
  half_width : Js.number_t WebGL.uniformLocation Js.t;
  butt : int WebGL.uniformLocation Js.t;
  mode : int WebGL.uniformLocation Js.t;
  arrow : [ `vec2 ] WebGL.uniformLocation Js.t;
  colour : [ `vec4 ] WebGL.uniformLocation Js.t;
  dist_shift : int WebGL.uniformLocation Js.t;
  dist_mask : int WebGL.uniformLocation Js.t;
  dist_wshift : int WebGL.uniformLocation Js.t;
  dash : [ `vec4 ] WebGL.uniformLocation Js.t;
  depth : Js.number_t WebGL.uniformLocation Js.t;
  mutable last_depth : float;
  empty : WebGL.texture Js.t;
      (** RG32F, 1 x 1: on texture unit 1 when no distances are bound. *)
  mutable tex1_dirty : bool;
  mutable bound_points : WebGL.texture Js.t option;
  mutable bound_dist : WebGL.texture Js.t option;
  vao : WebGL2.vertexArrayObject Js.t;
  quads : Quads.t;
  mutable active_prog : [ `None | `Solid | `Dashed | `Deco ];
  mutable cur_ppu : float;
  mutable cur_w : float;
  mutable cur_h : float;
  mutable cur_width : int;
  mutable cur_dist_width : int;
  mutable cur_cx : float;
  mutable cur_cy : float;
  mutable last_width : int;
  mutable last_dist_width : int;
  mutable last_ppu : float;
  rot : [ `vec2 ] WebGL.uniformLocation Js.t;
  mutable cur_cos : float;
  mutable cur_sin : float;
  mutable last_cos : float;
  mutable last_sin : float;
  mutable last_w : float;
  mutable last_h : float;
  mutable last_cx : float;
  mutable last_cy : float;
  mutable last_r : float;
  mutable last_g : float;
  mutable last_b : float;
  mutable last_a : float;
  mutable last_butt : int;
  mutable last_mode : int;
  mutable last_half_width : float;
  mutable last_arrow_s : float;
  mutable last_arrow_d : float;
  mutable last_dist_shift : int;
  mutable last_dash_p : float;
}

let storage (gl : Gl.ctx) ~width ~capacity =
  let rows = max 1 ((capacity + width - 1) / width) in
  let tex = gl##createTexture in
  gl##bindTexture gl##._TEXTURE_2D_ tex;
  gl##texStorage2D gl##._TEXTURE_2D_ 1 gl##._RG32F_ width rows;
  List.iter
    (fun (p, v) -> gl##texParameteri gl##._TEXTURE_2D_ p v)
    [
      (gl##._TEXTURE_MIN_FILTER_, gl##._NEAREST);
      (gl##._TEXTURE_MAG_FILTER_, gl##._NEAREST);
    ];
  tex

let finish_solid (gl : Gl.ctx) pend =
  let sp = Gl.finish_program gl pend in
  gl##useProgram sp;
  gl##uniform1i (Gl.uniform gl sp "u_points") 0;
  let solid =
    {
      s_program = sp;
      s_width_mask = Gl.uniform gl sp "u_width_mask";
      s_width_shift = Gl.uniform gl sp "u_width_shift";
      s_first = Gl.uniform gl sp "u_first";
      s_centre = Gl.uniform gl sp "u_centre";
      s_ppu = Gl.uniform gl sp "u_ppu";
      s_half_viewport = Gl.uniform gl sp "u_half_viewport";
      s_half_width = Gl.uniform gl sp "u_half_width";
      s_colour = Gl.uniform gl sp "u_colour";
      s_depth = Gl.uniform gl sp "u_depth";
      s_last_width = 0;
      s_rot = Gl.uniform gl sp "u_rot";
      s_last_ppu = nan;
      s_last_cos = nan;
      s_last_sin = nan;
      s_last_w = nan;
      s_last_h = nan;
      s_last_cx = nan;
      s_last_cy = nan;
      s_last_depth = 0.;
      s_last_r = nan;
      s_last_g = nan;
      s_last_b = nan;
      s_last_a = nan;
      s_last_half_width = nan;
    }
  in
  (solid, sp)

let create_solid (gl : Gl.ctx) ~name ~shade =
  Gl.start_program gl ~name ~vertex:solid_vertex
    ~fragment:(solid_fragment shade)
  |> finish_solid gl

type pending = {
  p_solid : Gl.pending_program;
  p_dashed : Gl.pending_program;
  p_deco : Gl.pending_program;
}

let start (gl : Gl.ctx) =
  (* Submit all 3 line programs before querying LINK_STATUS so ANGLE compiles
     them in parallel (and callers can overlap them with other shader batches). *)
  {
    p_solid =
      Gl.start_program gl ~name:"line solid" ~vertex:solid_vertex
        ~fragment:(solid_fragment "vec4 stroke_colour(vec4 c) { return c; }");
    p_dashed =
      Gl.start_program gl ~name:"line dashed" ~vertex:dashed_vertex
        ~fragment:dashed_fragment;
    p_deco =
      Gl.start_program gl ~name:"line deco" ~vertex:deco_vertex
        ~fragment:deco_fragment;
  }

let finish (gl : Gl.ctx) { p_solid; p_dashed; p_deco } =
  let solid, _ = finish_solid gl p_solid in
  let dp = Gl.finish_program gl p_dashed in
  gl##useProgram dp;
  gl##uniform1i (Gl.uniform gl dp "u_points") 0;
  gl##uniform1i (Gl.uniform gl dp "u_dist") 1;
  let dashed =
    {
      d_program = dp;
      d_width_mask = Gl.uniform gl dp "u_width_mask";
      d_width_shift = Gl.uniform gl dp "u_width_shift";
      d_first = Gl.uniform gl dp "u_first";
      d_last = Gl.uniform gl dp "u_last";
      d_centre = Gl.uniform gl dp "u_centre";
      d_ppu = Gl.uniform gl dp "u_ppu";
      d_rot = Gl.uniform gl dp "u_rot";
      d_half_viewport = Gl.uniform gl dp "u_half_viewport";
      d_half_width = Gl.uniform gl dp "u_half_width";
      d_butt = Gl.uniform gl dp "u_butt";
      d_dashed = Gl.uniform gl dp "u_dashed";
      d_colour = Gl.uniform gl dp "u_colour";
      d_dist_shift = Gl.uniform gl dp "u_dist_shift";
      d_dist_mask = Gl.uniform gl dp "u_dist_mask";
      d_dist_wshift = Gl.uniform gl dp "u_dist_wshift";
      d_dash = Gl.uniform gl dp "u_dash";
      d_offset = Gl.uniform gl dp "u_offset";
      d_depth = Gl.uniform gl dp "u_depth";
      d_last_width = 0;
      d_last_dist_width = 0;
      d_last_ppu = nan;
      d_last_cos = nan;
      d_last_sin = nan;
      d_last_w = nan;
      d_last_h = nan;
      d_last_cx = nan;
      d_last_cy = nan;
      d_last_depth = 0.;
      d_last_r = nan;
      d_last_g = nan;
      d_last_b = nan;
      d_last_a = nan;
      d_last_offset = 0.;
      d_last_butt = -1;
      d_last_dashed = -1;
      d_last_half_width = nan;
      d_last_dist_shift = min_int;
      d_last_dash_p = nan;
      d_last_dash_f = nan;
      d_last_dash_r = nan;
      d_last_dash_fit = nan;
    }
  in
  let p = Gl.finish_program gl p_deco in
  let points = Gl.uniform gl p "u_points" in
  gl##useProgram p;
  gl##uniform1i points 0;
  gl##uniform1i (Gl.uniform gl p "u_dist") 1;
  gl##uniform1i (Gl.uniform gl p "u_noise") 2;
  gl##uniform1i (Gl.uniform gl p "u_ramp") 4;
  gl##activeTexture gl##._TEXTURE1;
  let empty = storage gl ~width:1 ~capacity:1 in
  let float_texels : WebGL.pixelType = Js.Unsafe.get gl (Js.string "FLOAT") in
  gl##texSubImage2D_withOffset
    gl##._TEXTURE_2D_ 0 0 0 1 1 gl##._RG_ float_texels
    (new%js Typed_array.float32Array 2)
    0;
  gl##activeTexture gl##._TEXTURE0;
  let vao = gl##createVertexArray in
  {
    gl;
    default_solid = solid;
    solid;
    dashed;
    program = p;
    width_mask = Gl.uniform gl p "u_width_mask";
    width_shift = Gl.uniform gl p "u_width_shift";
    first = Gl.uniform gl p "u_first";
    last = Gl.uniform gl p "u_last";
    centre = Gl.uniform gl p "u_centre";
    ppu = Gl.uniform gl p "u_ppu";
    half_viewport = Gl.uniform gl p "u_half_viewport";
    half_width = Gl.uniform gl p "u_half_width";
    butt = Gl.uniform gl p "u_butt";
    mode = Gl.uniform gl p "u_mode";
    arrow = Gl.uniform gl p "u_arrow";
    colour = Gl.uniform gl p "u_colour";
    dist_shift = Gl.uniform gl p "u_dist_shift";
    dist_mask = Gl.uniform gl p "u_dist_mask";
    dist_wshift = Gl.uniform gl p "u_dist_wshift";
    dash = Gl.uniform gl p "u_dash";
    depth = Gl.uniform gl p "u_depth";
    last_depth = 0.;
    empty;
    tex1_dirty = false;
    bound_points = None;
    bound_dist = Some empty;
    vao;
    quads = Quads.create gl;
    active_prog = `None;
    cur_ppu = nan;
    cur_w = nan;
    cur_h = nan;
    cur_width = 0;
    cur_dist_width = 0;
    cur_cx = nan;
    cur_cy = nan;
    last_width = 0;
    last_dist_width = 0;
    last_ppu = nan;
    rot = Gl.uniform gl p "u_rot";
    cur_cos = 1.;
    cur_sin = 0.;
    last_cos = nan;
    last_sin = nan;
    last_w = nan;
    last_h = nan;
    last_cx = nan;
    last_cy = nan;
    last_r = nan;
    last_g = nan;
    last_b = nan;
    last_a = nan;
    last_butt = -1;
    last_mode = -1;
    last_half_width = nan;
    last_arrow_s = nan;
    last_arrow_d = nan;
    last_dist_shift = min_int;
    last_dash_p = nan;
  }

let create gl = finish gl (start gl)

let premultiplied (c : Map_format.Map_pack.colour) =
  (c.r *. c.a, c.g *. c.a, c.b *. c.a, c.a)

let set_colour (gl : Gl.ctx) loc c =
  let r, g, b, a = premultiplied c in
  gl##uniform4f loc (Js.float r) (Js.float g) (Js.float b) (Js.float a)

let width_shift width =
  if width <= 0 || width land (width - 1) <> 0 then
    invalid_arg
      (Printf.sprintf "Line_program: texture width %d must be a power of 2"
         width);
  let rec go s w = if w = 1 then s else go (s + 1) (w lsr 1) in
  go 0 width

let invalidate_tex1 t =
  t.tex1_dirty <- true;
  t.bound_dist <- None

let quads t = t.quads

let use ?solid t ~ppu ~rotation:(cos, sin) ~w ~h =
  let gl = t.gl in
  gl##bindVertexArray t.vao;
  Quads.bind t.quads;
  (* A texture on unit 1 whatever is drawn (the sampler is part of the full program). *)
  if t.tex1_dirty then begin
    gl##activeTexture gl##._TEXTURE1;
    gl##bindTexture gl##._TEXTURE_2D_ t.empty;
    t.bound_dist <- Some t.empty;
    t.tex1_dirty <- false
  end;
  gl##activeTexture gl##._TEXTURE0;
  t.bound_points <- None;
  t.cur_ppu <- ppu;
  t.cur_cos <- cos;
  t.cur_sin <- sin;
  t.cur_w <- w;
  t.cur_h <- h;
  match solid with
  | None ->
      t.solid <- t.default_solid;
      t.active_prog <- `None
  | Some s ->
      t.solid <- s;
      gl##useProgram s.s_program;
      t.active_prog <- `Solid

let bind_points t ~texture ~width =
  (match t.bound_points with
  | Some cur when cur == texture -> ()
  | _ ->
      t.gl##bindTexture t.gl##._TEXTURE_2D_ texture;
      t.bound_points <- Some texture);
  t.cur_width <- width

let bind_distances t ~texture ~width =
  (match t.bound_dist with
  | Some cur when cur == texture -> ()
  | _ ->
      let gl = t.gl in
      gl##activeTexture gl##._TEXTURE1;
      gl##bindTexture gl##._TEXTURE_2D_ texture;
      t.bound_dist <- Some texture;
      t.tex1_dirty <- true;
      gl##activeTexture gl##._TEXTURE0);
  t.cur_dist_width <- width

(* The least power of 2 whose square holds [n] texels: a texture of [n] texels wastes
   less than a row of that width. *)
let distances_width n =
  let rec go w = if w * w >= n then w else go (2 * w) in
  go 1

let set_centre t x y =
  t.cur_cx <- x;
  t.cur_cy <- y

type dash = { period : float; fraction : float; round : bool; fit : bool }

(* The distance on the ground between two chevrons, a power of two so that those of a
   level are the even ones of the level below: zooming never moves them, the odd ones
   fade in or out when half as many (or twice as many) are closer to [spacing]. *)
let chevron_step ~spacing ~ppu =
  let l = Float.log2 (spacing /. ppu) in
  let level = Float.floor l in
  let f = Float.max 0. (Float.min 1. ((l -. level -. 0.4) /. 0.2)) in
  (Float.pow 2. level, 1. -. (f *. f *. (3. -. (2. *. f))))

let draw ?(butt = false) ?(wrapped = false) ?arrows ?(double_arrows = false)
    ?arrow_shift ?chevrons ?portals ?bridge_shadow ?(hedge = false) ?crossing
    ?dash ?(ramp = false) ?(offset = 0.) ?(depth = 0.) t ~first ~count ~colour
    ~half_width =
  if count >= 2 && half_width >. 0.01 && colour.Map_format.Map_pack.a >. 0.001
  then begin
    let gl = t.gl in
    if
      (not butt) && (not wrapped) && Option.is_none arrows
      && Option.is_none chevrons && Option.is_none portals
      && Option.is_none bridge_shadow
      && (not hedge) && (not ramp) && Option.is_none crossing
      && Option.is_none dash && offset =. 0.
    then begin
      let s = t.solid in
      if t.active_prog != `Solid then begin
        gl##useProgram s.s_program;
        t.active_prog <- `Solid
      end;
      if t.cur_ppu <>. s.s_last_ppu then begin
        gl##uniform1f s.s_ppu (Js.float t.cur_ppu);
        s.s_last_ppu <- t.cur_ppu
      end;
      if t.cur_cos <>. s.s_last_cos || t.cur_sin <>. s.s_last_sin then begin
        gl##uniform2f s.s_rot (Js.float t.cur_cos) (Js.float t.cur_sin);
        s.s_last_cos <- t.cur_cos;
        s.s_last_sin <- t.cur_sin
      end;
      if t.cur_w <>. s.s_last_w || t.cur_h <>. s.s_last_h then begin
        gl##uniform2f s.s_half_viewport
          (Js.float (t.cur_w /. 2.))
          (Js.float (t.cur_h /. 2.));
        s.s_last_w <- t.cur_w;
        s.s_last_h <- t.cur_h
      end;
      if t.cur_width <> s.s_last_width then begin
        gl##uniform1i s.s_width_mask (t.cur_width - 1);
        gl##uniform1i s.s_width_shift (width_shift t.cur_width);
        s.s_last_width <- t.cur_width
      end;
      if t.cur_cx <>. s.s_last_cx || t.cur_cy <>. s.s_last_cy then begin
        gl##uniform2f s.s_centre (Js.float t.cur_cx) (Js.float t.cur_cy);
        s.s_last_cx <- t.cur_cx;
        s.s_last_cy <- t.cur_cy
      end;
      if depth <>. s.s_last_depth then begin
        gl##uniform1f s.s_depth (Js.float depth);
        s.s_last_depth <- depth
      end;
      if
        colour.Map_format.Map_pack.r <>. s.s_last_r
        || colour.g <>. s.s_last_g || colour.b <>. s.s_last_b
        || colour.a <>. s.s_last_a
      then begin
        set_colour gl s.s_colour colour;
        s.s_last_r <- colour.r;
        s.s_last_g <- colour.g;
        s.s_last_b <- colour.b;
        s.s_last_a <- colour.a
      end;
      if half_width <>. s.s_last_half_width then begin
        gl##uniform1f s.s_half_width (Js.float half_width);
        s.s_last_half_width <- half_width
      end;
      gl##uniform1i s.s_first first;
      Quads.draw t.quads (count - 1)
    end
    else if
      (* The decorations are only drawn on the line itself: beside it, or on a ring
         wrapped, a plain stroke at the right place. *)
      wrapped || offset <>. 0.
      || Option.is_none arrows && Option.is_none chevrons
         && Option.is_none portals
         && Option.is_none bridge_shadow
         && (not hedge) && (not ramp) && Option.is_none crossing
    then begin
      let dp = t.dashed in
      if t.active_prog != `Dashed then begin
        gl##useProgram dp.d_program;
        t.active_prog <- `Dashed
      end;
      if t.cur_ppu <>. dp.d_last_ppu then begin
        gl##uniform1f dp.d_ppu (Js.float t.cur_ppu);
        dp.d_last_ppu <- t.cur_ppu
      end;
      if t.cur_cos <>. dp.d_last_cos || t.cur_sin <>. dp.d_last_sin then begin
        gl##uniform2f dp.d_rot (Js.float t.cur_cos) (Js.float t.cur_sin);
        dp.d_last_cos <- t.cur_cos;
        dp.d_last_sin <- t.cur_sin
      end;
      if t.cur_w <>. dp.d_last_w || t.cur_h <>. dp.d_last_h then begin
        gl##uniform2f dp.d_half_viewport
          (Js.float (t.cur_w /. 2.))
          (Js.float (t.cur_h /. 2.));
        dp.d_last_w <- t.cur_w;
        dp.d_last_h <- t.cur_h
      end;
      if t.cur_width <> dp.d_last_width then begin
        gl##uniform1i dp.d_width_mask (t.cur_width - 1);
        gl##uniform1i dp.d_width_shift (width_shift t.cur_width);
        dp.d_last_width <- t.cur_width
      end;
      if t.cur_cx <>. dp.d_last_cx || t.cur_cy <>. dp.d_last_cy then begin
        gl##uniform2f dp.d_centre (Js.float t.cur_cx) (Js.float t.cur_cy);
        dp.d_last_cx <- t.cur_cx;
        dp.d_last_cy <- t.cur_cy
      end;
      if depth <>. dp.d_last_depth then begin
        gl##uniform1f dp.d_depth (Js.float depth);
        dp.d_last_depth <- depth
      end;
      if
        colour.Map_format.Map_pack.r <>. dp.d_last_r
        || colour.g <>. dp.d_last_g || colour.b <>. dp.d_last_b
        || colour.a <>. dp.d_last_a
      then begin
        set_colour gl dp.d_colour colour;
        dp.d_last_r <- colour.r;
        dp.d_last_g <- colour.g;
        dp.d_last_b <- colour.b;
        dp.d_last_a <- colour.a
      end;
      if offset <>. dp.d_last_offset then begin
        gl##uniform1f dp.d_offset (Js.float offset);
        dp.d_last_offset <- offset
      end;
      let butt_i = if wrapped then 2 else if butt then 1 else 0 in
      if butt_i <> dp.d_last_butt then begin
        gl##uniform1i dp.d_butt butt_i;
        dp.d_last_butt <- butt_i
      end;
      (match dash with
      | None ->
          if dp.d_last_dashed <> 0 then begin
            gl##uniform1i dp.d_dashed 0;
            dp.d_last_dashed <- 0
          end
      | Some (d, shift) ->
          if t.cur_dist_width <> dp.d_last_dist_width then begin
            gl##uniform1i dp.d_dist_mask (t.cur_dist_width - 1);
            gl##uniform1i dp.d_dist_wshift (width_shift t.cur_dist_width);
            dp.d_last_dist_width <- t.cur_dist_width
          end;
          if shift <> dp.d_last_dist_shift then begin
            gl##uniform1i dp.d_dist_shift shift;
            dp.d_last_dist_shift <- shift
          end;
          if dp.d_last_dashed <> 1 then begin
            gl##uniform1i dp.d_dashed 1;
            dp.d_last_dashed <- 1
          end;
          let dr = if d.round then 1. else 0.
          and df = if d.fit then 1. else 0. in
          if
            d.period <>. dp.d_last_dash_p
            || d.fraction <>. dp.d_last_dash_f
            || dr <>. dp.d_last_dash_r || df <>. dp.d_last_dash_fit
          then begin
            gl##uniform4f dp.d_dash (Js.float d.period) (Js.float d.fraction)
              (Js.float dr) (Js.float df);
            dp.d_last_dash_p <- d.period;
            dp.d_last_dash_f <- d.fraction;
            dp.d_last_dash_r <- dr;
            dp.d_last_dash_fit <- df
          end);
      if half_width <>. dp.d_last_half_width then begin
        gl##uniform1f dp.d_half_width (Js.float half_width);
        dp.d_last_half_width <- half_width
      end;
      gl##uniform1i dp.d_first first;
      gl##uniform1i dp.d_last (first + count - 1);
      Quads.draw t.quads (count - 1)
    end
    else begin
      if t.active_prog != `Deco then begin
        gl##useProgram t.program;
        t.active_prog <- `Deco
      end;
      if t.cur_ppu <>. t.last_ppu then begin
        gl##uniform1f t.ppu (Js.float t.cur_ppu);
        t.last_ppu <- t.cur_ppu
      end;
      if t.cur_cos <>. t.last_cos || t.cur_sin <>. t.last_sin then begin
        gl##uniform2f t.rot (Js.float t.cur_cos) (Js.float t.cur_sin);
        t.last_cos <- t.cur_cos;
        t.last_sin <- t.cur_sin
      end;
      if t.cur_w <>. t.last_w || t.cur_h <>. t.last_h then begin
        gl##uniform2f t.half_viewport
          (Js.float (t.cur_w /. 2.))
          (Js.float (t.cur_h /. 2.));
        t.last_w <- t.cur_w;
        t.last_h <- t.cur_h
      end;
      if t.cur_width <> t.last_width then begin
        gl##uniform1i t.width_mask (t.cur_width - 1);
        gl##uniform1i t.width_shift (width_shift t.cur_width);
        t.last_width <- t.cur_width
      end;
      if t.cur_cx <>. t.last_cx || t.cur_cy <>. t.last_cy then begin
        gl##uniform2f t.centre (Js.float t.cur_cx) (Js.float t.cur_cy);
        t.last_cx <- t.cur_cx;
        t.last_cy <- t.cur_cy
      end;
      if depth <>. t.last_depth then begin
        gl##uniform1f t.depth (Js.float depth);
        t.last_depth <- depth
      end;
      if
        colour.Map_format.Map_pack.r <>. t.last_r
        || colour.g <>. t.last_g || colour.b <>. t.last_b
        || colour.a <>. t.last_a
      then begin
        set_colour gl t.colour colour;
        t.last_r <- colour.r;
        t.last_g <- colour.g;
        t.last_b <- colour.b;
        t.last_a <- colour.a
      end;
      let butt_i = if butt then 1 else 0 in
      if butt_i <> t.last_butt then begin
        gl##uniform1i t.butt butt_i;
        t.last_butt <- butt_i
      end;
      let set_distances shift =
        if t.cur_dist_width <> t.last_dist_width then begin
          gl##uniform1i t.dist_mask (t.cur_dist_width - 1);
          gl##uniform1i t.dist_wshift (width_shift t.cur_dist_width);
          t.last_dist_width <- t.cur_dist_width
        end;
        if shift <> t.last_dist_shift then begin
          gl##uniform1i t.dist_shift shift;
          t.last_dist_shift <- shift
        end
      in
      (match (chevrons, bridge_shadow, portals, arrows) with
      | Some (spacing, dpr), _, _, _ ->
          set_distances (Option.value ~default:0 arrow_shift);
          if t.last_mode <> 9 then begin
            gl##uniform1i t.mode 9;
            t.last_mode <- 9
          end;
          let spacing, odd = chevron_step ~spacing ~ppu:t.cur_ppu in
          if odd <>. t.last_dash_p then begin
            gl##uniform4f t.dash (Js.float odd) (Js.float 0.) (Js.float 0.)
              (Js.float 0.);
            t.last_dash_p <- odd
          end;
          if spacing <>. t.last_arrow_s || dpr <>. t.last_arrow_d then begin
            gl##uniform2f t.arrow (Js.float spacing) (Js.float dpr);
            t.last_arrow_s <- spacing;
            t.last_arrow_d <- dpr
          end
      | None, Some spread, _, _ ->
          if t.last_mode <> 5 then begin
            gl##uniform1i t.mode 5;
            t.last_mode <- 5
          end;
          if 0. <>. t.last_arrow_s || spread <>. t.last_arrow_d then begin
            gl##uniform2f t.arrow (Js.float 0.) (Js.float spread);
            t.last_arrow_s <- 0.;
            t.last_arrow_d <- spread
          end
      | None, None, Some dpr, _ ->
          if t.last_mode <> 4 then begin
            gl##uniform1i t.mode 4;
            t.last_mode <- 4
          end;
          if 0. <>. t.last_arrow_s || dpr <>. t.last_arrow_d then begin
            gl##uniform2f t.arrow (Js.float 0.) (Js.float dpr);
            t.last_arrow_s <- 0.;
            t.last_arrow_d <- dpr
          end
      | None, None, None, Some (spacing, dpr) ->
          let mode =
            match arrow_shift with
            | None -> if double_arrows then 3 else 1
            | Some shift ->
                set_distances shift;
                if double_arrows then 8 else 7
          in
          if t.last_mode <> mode then begin
            gl##uniform1i t.mode mode;
            t.last_mode <- mode
          end;
          if spacing <>. t.last_arrow_s || dpr <>. t.last_arrow_d then begin
            gl##uniform2f t.arrow (Js.float spacing) (Js.float dpr);
            t.last_arrow_s <- spacing;
            t.last_arrow_d <- dpr
          end
      | None, None, None, None ->
          let mode =
            match crossing with
            | Some dpr ->
                gl##uniform2f t.arrow (Js.float 0.) (Js.float dpr);
                t.last_arrow_s <- nan;
                -2
            | None ->
                if ramp then begin
                  set_distances 0;
                  -3
                end
                else 6
          in
          if t.last_mode <> mode then begin
            gl##uniform1i t.mode mode;
            t.last_mode <- mode
          end);
      if half_width <>. t.last_half_width then begin
        gl##uniform1f t.half_width (Js.float half_width);
        t.last_half_width <- half_width
      end;
      gl##uniform1i t.first first;
      gl##uniform1i t.last (first + count - 1);
      Quads.draw t.quads (count - 1)
    end
  end

(* ---- Points textures ---- *)

let max_width (gl : Gl.ctx) =
  let limit = min 4096 (gl##getParameter gl##._MAX_TEXTURE_SIZE_) in
  let rec pow2 p = if p * 2 <= limit then pow2 (p * 2) else p in
  pow2 1

let upload (gl : Gl.ctx) ~width view n =
  (* FLOAT as a texel type: missing from the binding's pixelType constants. *)
  let float_texels : WebGL.pixelType = Js.Unsafe.get gl (Js.string "FLOAT") in
  let full = n / width in
  if full > 0 then
    gl##texSubImage2D_withOffset
      gl##._TEXTURE_2D_ 0 0 0 width full gl##._RG_ float_texels view 0;
  if n mod width > 0 then
    gl##texSubImage2D_withOffset
      gl##._TEXTURE_2D_ 0 0 full (n mod width) 1 gl##._RG_ float_texels view
      (2 * full * width)

let texture_of_view (gl : Gl.ctx) ~width view n =
  let tex = storage gl ~width ~capacity:n in
  upload gl ~width view n;
  tex

let texture (gl : Gl.ctx) ~width (xy : Map_format.Map_pack.float32s) =
  texture_of_view gl ~width
    (Gl.typed_array Typed_array.Float32 xy)
    (Bigarray.Array1.dim xy / 2)

let texture_bytes ~width ~points =
  8 * width * max 1 ((points + width - 1) / width)
