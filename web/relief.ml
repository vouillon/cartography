open Js_of_ocaml
open Map_format

(* Draw the native tile directly, including when overzoomed. Adjacent quads
   share endpoints computed in double precision. *)
let vertex =
  {|#version 300 es
uniform vec4 u_bounds; // device pixels from the centre of the view, north up
uniform mat2 u_view;   // to clip space, turned by the bearing
uniform float u_depth; // NDC z for Early-Z rejection under water/sea/buildings
uniform vec3 u_uv;    // offset and scale within the resident ancestor
uniform vec3 u_scale; // top Mercator ordinate (radians), span, texels/equatorial metre
out vec2 uv;
out float v_invMetres;
void main() {
  vec2 corner = vec2(gl_VertexID & 1, gl_VertexID >> 1);
  uv = u_uv.xy + u_uv.z * corner;
  v_invMetres = u_scale.z * cosh(u_scale.x - u_scale.y * uv.y);
  gl_Position = vec4(u_view * mix(u_bounds.xy, u_bounds.zw, corner), u_depth, 1.);
}
|}

(* Twelve base texels cover the same ground as detail levels change.
   The shader uses the nearest side on each axis, so ramps must not overlap. *)
let blend_width (b : Dem_stack.blend) = Float.min 128. (12. /. b.scale)

(* How much more light than on flat ground, for a normal turned to the screen. *)
let light_glsl =
  {|float light_delta(vec3 n) {
  // SW, W, NW and N, weighted by the squared slope in each direction.
  vec4 d = vec4(-0.707107*(n.x+n.y), -n.x, 0.707107*(n.y-n.x), n.y);
  vec4 w = d*d * vec4(0.85, 1., 1.15, 1.) + 1e-4;
  const float alt = 0.65;
  vec4 light = clamp(d*cos(alt) + n.z*sin(alt), 0., 1.);
  return dot(light, w)/dot(w, vec4(1.)) - sin(alt);
}

|}

(* The light and the shade over the ground, premultiplied. Without [contrast], the original
   one. *)
let shade_glsl =
  {|vec4 shade(vec3 n, highp float elevation, float contrast, out float lightDelta) {
  const float alt = 0.65;
  lightDelta = light_delta(n);
  float lit = 0.34 * max(0., lightDelta/(1.-sin(alt)));
  float dark = 0.45 * max(0., -lightDelta/sin(alt));
  vec3 shadow = vec3(0.16, 0.20, 0.29);
  vec3 sun = vec3(1., 0.98, 0.89);
  if (contrast > 0.) {
    // Absolute heights keep the same tint across tiles and DEM levels.
    // Modulate only the existing slope lighting, leaving flats transparent.
    float high = float(smoothstep(300., 2600., elevation));
    shadow = mix(vec3(0.16, 0.24, 0.40), vec3(0.14, 0.18, 0.27), high);
    sun = mix(sun, vec3(1., 0.96, 0.82), high);
    lit *= 1. + 0.20 * high;
  } else {
    contrast = 1.;
    lightDelta = 0.; // Original lighting uses flat contour ink.
  }
  vec4 relief = vec4(lit*sun + dark*shadow, lit+dark);
  float cliff = 0.22 * smoothstep(0.08, 0.72, 1.-n.z);
  return contrast * (cliff*vec4(shadow*0.55, 1.) + (1.-cliff)*relief);
}

|}

(* The lines over the ground seen tilted take over from those of the pictures between
   these two slopes. *)
let cliffs_glsl =
  {|float cliffs(float slope) { return smoothstep(0.6, 1.0, slope); }
// The ink of the contour lines (rgb), and how much of it (a), over a [relief].
vec4 line_ink(vec4 relief, float light, bool dark) {
  const vec3 brown = vec3(0.54, 0.34, 0.18);
  if (!dark) return vec4(brown * (1. + 0.7 * light), 1.);
  // Always lighter than the ground: the light on a slope makes the ground of the dark
  // map as bright as the brown.
  float lit = smoothstep(0., 0.32, relief.r);
  return vec4(mix(brown, vec3(0.95, 0.83, 0.66), lit), mix(0.65, 0.95, lit));
}
|}

let surface_glsl =
  {|void weights(float t, out vec4 w, out vec4 dw) {
  float s = 1. - t, t2 = t*t, t3 = t2*t;
  w = vec4(s*s*s, 3.*t3 - 6.*t2 + 4., -3.*t3 + 3.*t2 + 3.*t + 1., t3) / 6.;
  dw = 0.5 * vec4(-s*s, 3.*t2 - 4.*t, -3.*t2 + 2.*t + 1., t2);
}

// Evaluate the cubic B-spline relative to the center anchor h0 (subtracted in
// highp int before float conversion) to prevent catastrophic cancellation and
// keep deltas compact for mediump arithmetic.
// At p=258 the last cell has t=1, so even the zero-weight tap stays in bounds.
highp vec3 surface(highp vec2 p, int slot, highp float stepM, out highp float h0) {
  ivec2 i = clamp(ivec2(floor(p)), ivec2(2), ivec2(257));
  vec2 f = vec2(p - vec2(i));
  vec4 wx, dx, wy, dy, rows, slopes;
  weights(f.x, wx, dx);
  weights(f.y, wy, dy);
  highp int h0i = int(texelFetch(u_grid, ivec3(i, slot), 0).r);
  h0 = float(h0i);
  for (int j = 0; j < 4; j++) {
    vec4 h;
    for (int k = 0; k < 4; k++) {
      h[k] = (j == 1 && k == 1)
        ? 0.
        : float(int(texelFetch(u_grid, ivec3(i + ivec2(k-1, j-1), slot), 0).r) - h0i);
    }
    rows[j] = dot(h, wx);
    slopes[j] = dot(h, dx);
  }
  return stepM * vec3(dot(rows, wy), dot(slopes, wy), dot(rows, dy));
}

|}

let fragment ~blended =
  {|#version 300 es
precision mediump float;
precision highp int;
uniform highp usampler2DArray u_grid;
uniform highp sampler2D u_gaps; // one label per 32 CSS pixel cell
uniform int u_slot;
|}
  ^ (if blended then
       {|uniform int u_edges;            // W E N S NW NE SW SE
uniform highp float u_blendWidth; // native detail texels
uniform int u_parentSlot;
uniform highp vec3 u_parentUV;
uniform highp vec2 u_parentHeight; // base relative to detail base, step
|}
     else "")
  ^ {|uniform highp vec2 u_height;    // tile base and height step, metres
uniform highp vec4 u_style;     // exaggeration, minor interval, DPR, contrast (0: original shading)
uniform highp float u_texelsPerPx; // texels per device pixel
uniform int u_dark;             // dark map
uniform highp vec2 u_phase;     // CPU float64: fract(base / vec2(minor, major))
uniform highp vec4 u_stepSplit; // CPU float64: (minorHi, minorLo, majorHi, majorLo)
uniform int u_hasGaps;
uniform int u_cliffs;           // 1: without lines on the steep sides; 2: without shade; 4: the slopes
uniform vec2 u_rot;             // cosine and sine of the bearing
in highp vec2 uv;
in highp float v_invMetres;
out vec4 colour;

|}
  ^ surface_glsl ^ light_glsl ^ shade_glsl ^ cliffs_glsl
  ^ (if blended then
       {|// Detail weight and its derivatives in native texels. Only the nearest
// corner can contribute. Two exposed sides multiply their smoothsteps,
// while a diagonal-only contact must match each adjoining side's ramp.
vec3 edgeWeight(highp vec2 pos, int mask, highp float width) {
  int east = int(pos.x > 128.), south = int(pos.y > 128.);
  vec2 t = clamp(vec2(min(pos, 256.-pos) / width), 0., 1.);
  vec2 s = t*t*(3.-2.*t);
  vec2 ds = 6.*t*(1.-t)*vec2(sign(128.-pos) / width);
  bool x = (mask & (1 << east)) != 0;
  bool y = (mask & (4 << south)) != 0;
  if (x && y) return vec3(s.x*s.y, ds*s.yx);
  if (x) return vec3(s.x, ds.x, 0.);
  if (y) return vec3(s.y, 0., ds.y);
  if ((mask & (16 << (east + 2*south))) != 0)
    return vec3(1.-(1.-s.x)*(1.-s.y), ds*(1.-s.yx));
  return vec3(1., 0., 0.);
}

vec3 detailWeight(highp vec2 pos) {
  vec3 outer = edgeWeight(pos, u_edges & 255, u_blendWidth);
  if (u_edges < 256) return outer;
  vec3 gap = edgeWeight(pos, u_edges >> 8, 2.);
  return vec3(outer.x*gap.x, outer.yz*gap.x + gap.yz*outer.x);
}

|}
     else "")
  ^ {|float line(highp float h0, highp float relH, highp float grad, float worldSlope,
           highp float interval, highp float phaseBase, highp vec2 stepSplit,
           float width, vec2 cliff) {
  // Reciprocal line spacing in CSS pixels. Keep antialiasing in device pixels.
  float density = float(grad * u_style.z / interval);
  // Fade out on truly flat terrain (0.5% to 2% grade) regardless of zoom,
  // and fade out when lines crowd together on steep cliffs.
  float flatFade = smoothstep(0.005, 0.02, worldSlope);
  float fade = flatFade * (1.-smoothstep(cliff.x, cliff.y, density));
  if (fade <= 0.) return 0.;
  // Phase-reduced contour distance to avoid float32 mantissa loss at high elevation.
  highp float h0Phase = fract(fract(h0 * stepSplit.x) + fract(h0 * stepSplit.y));
  highp float phase = fract(phaseBase + h0Phase + (relH / interval) + 0.5) - 0.5;
  float dist = float(abs(phase) * interval / max(grad, 1e-7));
  float radius = 0.5 * width * float(u_style.z);
  return fade * (1.-smoothstep(radius-0.5, radius+0.5, dist));
}

// Soft ends on a capsule aligned with the actual text quad. The mask
// only affects ink, leaving relief, landcover and vector overlays intact.
float inkMask() {
  highp vec2 p = gl_FragCoord.xy / u_style.z;
  ivec2 cell = clamp(ivec2(p / 32.), ivec2(0), textureSize(u_gaps, 0) - 1);
  highp vec4 gap = texelFetch(u_gaps, cell, 0);
  highp float len2 = dot(gap.zw, gap.zw);
  if (len2 == 0.) return 1.;
  highp vec2 d = p - gap.xy;
  d -= gap.zw * clamp(dot(d, gap.zw)/len2, -1., 1.);
  return smoothstep(5.5, 7., float(length(d)));
}

void main() {
  highp vec2 p = 2. + 256.*uv;
  highp float h0;
  highp vec3 h = surface(p, u_slot, u_height.y, h0);
|}
  ^ (if blended then
       {|  if (u_edges != 0) {
    vec3 w = detailWeight(256.*uv);
    if (w.x < 1.) {
      highp float anchor;
      highp vec2 parent = u_parentUV.xy + u_parentUV.z * uv;
      highp vec3 coarse = surface(2. + 256.*parent, u_parentSlot, u_parentHeight.y, anchor);
      highp float delta = u_parentHeight.x + (anchor*u_parentHeight.y - h0*u_height.y)
                        + (coarse.x - h.x);
      // Differentiate the blended elevation, including the changing weight.
      // Retain the fine anchor for phase-reduced contour calculations.
      h.x += (1.-w.x)*delta;
      h.yz = mix(coarse.yz*u_parentUV.z, h.yz, w.x) - delta*w.yz;
    }
  }
|}
     else "")
  ^ {|  vec2 rawSlope = vec2(h.yz * v_invMetres);
  vec2 slope = rawSlope * float(u_style.x);
  // Only shading needs absolute elevation. Keep the relative height for contours.
  if (u_cliffs == 4) { colour = vec4(-slope.x, slope.y, 0., 1.); return; }
  highp float elevation = u_height.x + h0*u_height.y + h.x;
  float lightDelta;
  // The light stays at the top left of the screen: from below, hills look hollow.
  vec2 facing = vec2(-slope.x, slope.y);
  facing = vec2(facing.x*u_rot.x - facing.y*u_rot.y, facing.x*u_rot.y + facing.y*u_rot.x);
  vec4 relief = shade(normalize(vec3(facing, 1.)), elevation, float(u_style.w), lightDelta);
  if ((u_cliffs & 2) != 0) {
    colour = vec4(0.);
    lightDelta = 0.;
  } else colour = relief;
  if (u_style.y > 0.) {
    float worldSlope = length(rawSlope);
    if (worldSlope > 0.005) {
      highp float grad = length(h.yz) * u_texelsPerPx;
      // Thin out minor strokes as spacing falls from 8 to 4 CSS px.
      // The heavier fifth line survives until it too is crowded (6 to 3 px).
      float major = line(h0, h.x, grad, worldSlope, 5.*u_style.y, u_phase.y, u_stepSplit.zw, 1.25, vec2(1./6., 1./3.));
      float minor = line(h0, h.x, grad, worldSlope,    u_style.y, u_phase.x, u_stepSplit.xy, 0.80, vec2(1./8., 1./4.));
      float a = major*0.44 + (1.-major)*minor*0.28;
      if ((u_cliffs & 1) != 0) a *= 1. - cliffs(worldSlope);
      if (u_hasGaps != 0 && a > 0.) a *= inkMask();
      // Follow the hillshade's light without changing line coverage or gaps.
      vec4 ink = line_ink(relief, lightDelta, u_dark != 0);
      a *= ink.a;
      colour = vec4(ink.rgb*a, a) + (1.-a)*colour;
    }
  }
}
|}

module Lru = Chunk_policy.Lru
module Int_tbl = Hashtbl.Make (Int)

type resident = {
  slot : int;
  z : int;
  base : float;
  step : float;
  max_h : float;
  steep : bool;
  samples : bytes;
  anchors : Typed_array.float32Array Js.t;
  payload : Typed_array.arrayBuffer Js.t option;
}

(* The heights of the tiles alone, above that of the centre of the view. *)
let height_vertex =
  {|#version 300 es
uniform vec4 u_bounds; // device pixels from the centre of the view, north up
uniform mat2 u_view;   // to clip space, turned by the bearing
uniform vec3 u_uv;     // offset and scale within the resident ancestor
out vec2 uv;
void main() {
  vec2 corner = vec2(gl_VertexID & 1, gl_VertexID >> 1);
  uv = u_uv.xy + u_uv.z * corner;
  gl_Position = vec4(u_view * mix(u_bounds.xy, u_bounds.zw, corner), 0., 1.);
}
|}

let height_fragment =
  {|#version 300 es
precision mediump float;
precision highp int;
uniform highp usampler2DArray u_grid;
uniform int u_slot;
uniform highp vec2 u_height;
in highp vec2 uv;
out highp vec4 o_height;
vec4 bspline_w(float t) {
  float s = 1. - t, t2 = t * t, t3 = t2 * t;
  return vec4(s * s * s, 3. * t3 - 6. * t2 + 4., -3. * t3 + 3. * t2 + 3. * t + 1., t3) * 0.16666667;
}
void main() {
  if (u_slot < 0) { o_height = vec4(0., 0.002, 0., 1.); return; }
  highp vec2 p = uv * 256. + 2.;
  ivec2 i = clamp(ivec2(floor(p)), ivec2(2), ivec2(257));
  vec2 f = vec2(p - vec2(i));
  vec4 wx = bspline_w(f.x);
  vec4 wy = bspline_w(f.y);
  highp int h0i = int(texelFetch(u_grid, ivec3(i, u_slot), 0).r);
  highp vec4 rows;
  for (int j = 0; j < 4; j++) {
    highp vec4 h;
    for (int k = 0; k < 4; k++) {
      h[k] = (j == 1 && k == 1)
        ? 0.
        : float(int(texelFetch(u_grid, ivec3(i + ivec2(k - 1, j - 1), u_slot), 0).r) - h0i);
    }
    rows[j] = dot(h, wx);
  }
  highp float s = dot(rows, wy);
  o_height = vec4(u_height.x + (float(h0i) + s) * u_height.y, 1., 0., 1.);
}
|}

type status =
  | Missing
  | Pending of int
  | Queued of Dem_source.decoded
  | Resident of resident
  | Failed of { until : float; attempt : int }

(* Shared payloads can appear in several quadrants with different masks.
   Include the parent transform and mask in the key, independent of GPU slots. *)
module Blend_tbl = Hashtbl.Make (struct
  type t = int * Dem_stack.blend

  let equal a b = Poly.(a = b)
  let hash = Poly.Hashtbl.hash
end)

type result =
  | Computing
  | Unavailable
  | Computed of Typed_array.float32Array Js.t

type job = { mutable seen : int; mutable result : result }

type contour = {
  x : float;
  y : float;
  tx : float;
  ty : float;
  metres : int;
  span : float;  (** Straight half-span in CSS pixels. *)
  priority : int;
  blended : bool;
  major : bool;
}

(* Of the square of cells of [places]. *)
let places_side = 32

(* The tile that gives the heights of a cell of the finest level. *)
type place = Unknown | Nowhere | At of resident * int

type prog = {
  p : WebGL.program Js.t;
  bounds : [ `vec4 ] WebGL.uniformLocation Js.t;
  view : [ `mat2 ] WebGL.uniformLocation Js.t;
  depth : Js.number_t WebGL.uniformLocation Js.t;
  rot : [ `vec2 ] WebGL.uniformLocation Js.t;
  uv : [ `vec3 ] WebGL.uniformLocation Js.t;
  height : [ `vec2 ] WebGL.uniformLocation Js.t;
  scale : [ `vec3 ] WebGL.uniformLocation Js.t;
  style : [ `vec4 ] WebGL.uniformLocation Js.t;
  texels_per_px : Js.number_t WebGL.uniformLocation Js.t;
  dark : int WebGL.uniformLocation Js.t;
  phase : [ `vec2 ] WebGL.uniformLocation Js.t;
  step_split : [ `vec4 ] WebGL.uniformLocation Js.t;
  slot : int WebGL.uniformLocation Js.t;
  edges : int WebGL.uniformLocation Js.t;
  parent_slot : int WebGL.uniformLocation Js.t;
  parent_uv : [ `vec3 ] WebGL.uniformLocation Js.t;
  width : Js.number_t WebGL.uniformLocation Js.t;
  parent_height : [ `vec2 ] WebGL.uniformLocation Js.t;
  has_gaps : int WebGL.uniformLocation Js.t;
  cliffs : int WebGL.uniformLocation Js.t;
}

type layer = {
  source : Dem_stack.t;
  place_keys : int array;
  places : place array;
      (** Those looked up last ({!elevation_level_at}), forgotten when a tile
          comes or goes: the names of a tilted view ask for thousands of heights
          a frame. *)
  mutable places_at : int;  (** [Dem_stack.changes] then. *)
  mutable max_h : float;
  mutable min_h : float;
  mutable max_z : int;
  mutable max_h_dirty : bool;
  interior : prog;
  blended_prog : prog;
  texture : WebGL.texture Js.t;
  mask : WebGL.texture Js.t;
  mutable gaps : (contour * float) list;
  mutable mask_view : (Camera.t * float * float) option;
  mutable last_view : (Camera.t * bool * int) option;
  mutable retry_timer : bool;
  mutable blended : int;
  variants : job Blend_tbl.t;
  mutable generation : int;
  mutable computing : int;
  mutable computations : int;
  capacity : int;
  lru : int Lru.t;
  states : status Int_tbl.t;
  wanted : unit Int_tbl.t;
  mutable pending : int;
  mutable level : int;  (** Of the last view, before any limit. *)
  mutable used : int;
  mutable shade : int;  (** The zoom of the shading and of the contour lines. *)
  mutable reserve : Dem_stack.tile list;  (** Coarser ones, kept too. *)
  mutable visible : Dem_stack.tile list;
  mutable evictions : int;
  mutable fallbacks : int;
  mutable cached : (Camera.t * contour list) option;
  mutable tile_cached : (float * Dem_stack.tile list * contour list) option;
  mutable mask_cols : int;
  mutable mask_rows : int;
  mutable mask_buf : Typed_array.float32Array Js.t;
}

type state = Loading | Loaded of layer | Empty

type t = {
  gl : Gl.ctx;
  atmosphere : bool;
  mutable state : state;
  directory : Dem_stack.t option Promise.t;
  on_change : unit -> unit;
  mutable settled : bool;
  mutable stamp : int;
}

let directory t = t.directory
let settled t = t.settled
let stamp t = t.stamp

let ready t =
  match t.state with Loaded l -> not (List.is_empty l.visible) | _ -> false

let now () = Js.to_float Performance.performance##now
let fract x = x -. Float.floor x

let split_step step interval =
  let s = fract (step /. interval) in
  let hi = Float.floor (s *. 256.) /. 256. in
  (hi, s -. hi)

let finish_prog (gl : Gl.ctx) pend =
  let p = Gl.finish_program gl pend in
  let uniform name = Gl.uniform gl p name in
  let opt name = Gl.uniform_if_used gl p name in
  gl##useProgram p;
  gl##uniform1i (uniform "u_grid") 0;
  gl##uniform1i (uniform "u_gaps") 1;
  {
    p;
    bounds = uniform "u_bounds";
    view = uniform "u_view";
    depth = uniform "u_depth";
    rot = uniform "u_rot";
    uv = uniform "u_uv";
    height = uniform "u_height";
    scale = uniform "u_scale";
    style = uniform "u_style";
    texels_per_px = uniform "u_texelsPerPx";
    dark = uniform "u_dark";
    phase = uniform "u_phase";
    step_split = uniform "u_stepSplit";
    slot = uniform "u_slot";
    edges = opt "u_edges";
    parent_slot = opt "u_parentSlot";
    parent_uv = opt "u_parentUV";
    width = opt "u_blendWidth";
    parent_height = opt "u_parentHeight";
    has_gaps = uniform "u_hasGaps";
    cliffs = uniform "u_cliffs";
  }

(* Share compiled relief programs across multiple Relief.t instances on the same
   WebGL context (3D creates 4 instances: near, middle, and distant levels). *)
let cached_progs : (Gl.ctx * prog * prog) option ref = ref None

let shared_progs (gl : Gl.ctx) =
  match !cached_progs with
  | Some (g, interior, blended_prog)
    when g == gl
         && Js.to_bool (gl##isProgram interior.p)
         && Js.to_bool (gl##isProgram blended_prog.p) ->
      (interior, blended_prog)
  | _ ->
      let p0 =
        Gl.start_program gl ~name:"relief interior" ~vertex
          ~fragment:(fragment ~blended:false)
      and p1 =
        Gl.start_program gl ~name:"relief" ~vertex
          ~fragment:(fragment ~blended:true)
      in
      let interior = finish_prog gl p0 and blended_prog = finish_prog gl p1 in
      cached_progs := Some (gl, interior, blended_prog);
      (interior, blended_prog)

let make_layer (gl : Gl.ctx) source capacity =
  let count = Dem_stack.count source in
  let max_layers = gl##getParameter gl##._MAX_ARRAY_TEXTURE_LAYERS_ in
  let capacity = min count (min capacity max_layers) in
  if capacity <= 0 then failwith "insufficient array texture layers";
  let interior, blended_prog = shared_progs gl in
  let mask = gl##createTexture in
  gl##activeTexture gl##._TEXTURE1;
  gl##bindTexture gl##._TEXTURE_2D_ mask;
  List.iter
    (fun p -> gl##texParameteri gl##._TEXTURE_2D_ p gl##._NEAREST)
    [ gl##._TEXTURE_MIN_FILTER_; gl##._TEXTURE_MAG_FILTER_ ];
  let float_texels : WebGL.pixelType = Js.Unsafe.get gl (Js.string "FLOAT") in
  let mask_buf = new%js Typed_array.float32Array 4 in
  gl##texImage2D_fromView gl##._TEXTURE_2D_ 0 gl##._RGBA32F_ 1 1 0 gl##._RGBA
    float_texels mask_buf;
  let texture = gl##createTexture in
  let target = gl##._TEXTURE_2D_ARRAY_ in
  gl##activeTexture gl##._TEXTURE0;
  gl##bindTexture target texture;
  gl##texStorage3D target 1 gl##._R16UI_ 260 260 capacity;
  List.iter
    (fun (p, v) -> gl##texParameteri target p v)
    [
      (gl##._TEXTURE_MIN_FILTER_, gl##._NEAREST);
      (gl##._TEXTURE_MAG_FILTER_, gl##._NEAREST);
    ];
  List.iter
    (fun p -> gl##texParameteri target p gl##._CLAMP_TO_EDGE_)
    [ gl##._TEXTURE_WRAP_S_; gl##._TEXTURE_WRAP_T_ ];
  {
    interior;
    blended_prog;
    mask;
    gaps = [];
    mask_view = None;
    last_view = None;
    retry_timer = false;
    texture;
    source;
    blended = 0;
    variants = Blend_tbl.create 16;
    generation = 0;
    computing = 0;
    computations = 0;
    capacity;
    states = Int_tbl.create capacity;
    wanted = Int_tbl.create capacity;
    lru = Lru.create ();
    pending = 0;
    visible = [];
    place_keys = Array.make (places_side * places_side) 0;
    places = Array.make (places_side * places_side) Unknown;
    places_at = Dem_stack.changes source;
    max_h = Float.neg_infinity;
    min_h = Float.infinity;
    max_z = 0;
    max_h_dirty = true;
    reserve = [];
    level = 0;
    used = 0;
    shade = 0;
    evictions = 0;
    fallbacks = 0;
    cached = None;
    tile_cached = None;
    mask_cols = 1;
    mask_rows = 1;
    mask_buf;
  }

let forget_places l =
  Array.fill l.places 0 (Array.length l.places) Unknown;
  l.places_at <- Dem_stack.changes l.source;
  l.max_h_dirty <- true

let status l i =
  match Int_tbl.find_opt l.states i with None -> Missing | Some s -> s

let wanted l i = Int_tbl.mem l.wanted i

let create ?(atmosphere = true) gl ~labels ~store ~urls ~capacity ~on_change =
  let directory, resolve, _ = Promise.with_resolvers () in
  let t =
    {
      gl;
      atmosphere;
      state = Loading;
      on_change;
      settled = false;
      stamp = 0;
      directory;
    }
  in
  let empty () =
    t.state <- Empty;
    t.settled <- true;
    on_change ()
  in
  let on_error reason =
    resolve None;
    Gl.report ("relief: " ^ reason);
    empty ()
  in
  let on_ready source =
    resolve (Some source);
    if Dem_stack.count source = 0 then empty ()
    else
      try
        t.state <- Loaded (make_layer gl source capacity);
        on_change ()
      with Failure s | Gl.Error s -> on_error s
  in
  let finish index result =
    match t.state with
    | Loaded l -> (
        match status l index with
        | Pending attempt ->
            let was_full = l.pending >= 12 in
            l.pending <- max 0 (l.pending - 1);
            let needed = wanted l index in
            if needed then
              let next =
                match result with
                | Some d -> Queued d
                | None ->
                    let next_attempt = min 5 (attempt + 1) in
                    let delay =
                      Float.min 30000.
                        (1000. *. Float.ldexp 1. (next_attempt - 1))
                    in
                    Failed { until = now () +. delay; attempt = next_attempt }
              in
              Int_tbl.replace l.states index next
            else Int_tbl.remove l.states index;
            if needed || was_full then (
              l.last_view <- None;
              on_change ())
        | _ -> ())
    | _ -> ()
  in
  Dem_stack.open_packs ~labels ~store ~urls ~on_ready ~on_error
    ~on_tile:(fun d -> finish d.index (Some d))
    ~on_failure:(fun i -> finish i None);
  t

let geometry (frame : Map_pack.frame) (cam : Camera.t) z =
  let n = float (1 lsl z) in
  let size = Mercator.radius *. 2. *. Float.pi /. n in
  let cx = ((cam.cx +. frame.origin_x) /. size) +. (n /. 2.)
  and cy = (n /. 2.) -. ((cam.cy +. frame.origin_y) /. size) in
  let px = size *. Camera.pixels_per_unit cam *. cam.dpr in
  let half v = Float.round (v *. cam.dpr) /. (2. *. px) in
  let hx, hy = Camera.extent cam (half cam.width) (half cam.height) in
  let bounds c h =
    ( max 0 (int_of_float (floor (c -. h))),
      min (1 lsl z) (int_of_float (ceil (c +. h))) )
  in
  ( (fun i -> (float i -. cx) *. px),
    (fun j -> (cy -. float j) *. px),
    bounds cx hx,
    bounds cy hy )

(* Choose a uniform zoom that fits the cache, even on a large display.
   A pack with no sufficiently coarse overview stays hidden at that scale. *)
let visible l frame (cam : Camera.t) ~steady ~shift ~on_change =
  if cam.width <=. 0. || cam.height <=. 0. || cam.dpr <=. 0. then ([], true)
  else
    let lo, hi = Dem_stack.levels l.source in
    let rec select z =
      if z < lo then ([], true)
      else
        let _, _, (left, right), (top, bottom) = geometry frame cam z in
        if left >= right || top >= bottom then ([], true)
        else
          match
            Dem_stack.window l.source z left top right bottom
              ~capacity:
                (* A finer level only with room to spare: at the limit, it would change
                   back and forth, and what has just left the view be loaded again. *)
                (if steady && z <> l.used then 6 * l.capacity / 10
                 else if steady then 8 * l.capacity / 10
                 else l.capacity)
              ~on_change
          with
          | Too_many -> select (z - 1)
          | Ready hits ->
              l.used <- z;
              (hits, true)
          | Pending ->
              let pending = ref [] in
              for y = top to bottom - 1 do
                for x = left to right - 1 do
                  let index =
                    Option.value ~default:(-1) (Dem_stack.find l.source z x y)
                  in
                  pending :=
                    { Dem_stack.z; x; y; level = z; index; blend = None }
                    :: !pending
                done
              done;
              (!pending, false)
    in
    (* In a tilted view, the level stays for a zoom a little out of it: the zoom changes as
       the view moves over the relief, that would change each time. *)
    let level last zoom =
      if
        steady && last > 0
        && zoom >. float last -. 0.3
        && zoom <. float last +. 1.3
      then last
      else int_of_float zoom
    in
    let z = level l.level (cam.zoom -. float shift) in
    l.level <- z;
    l.shade <- level l.shade cam.zoom;
    select (max lo (min hi z))

(* False when every slot holds a tile wanted. *)
let upload (gl : Gl.ctx) l ~z (d : Dem_source.decoded) =
  let slot =
    if Lru.length l.lru < l.capacity then Some (Lru.length l.lru)
    else
      match Lru.victims l.lru ~limit:(l.capacity - 1) ~keep:(wanted l) with
      | i :: _ -> (
          match status l i with
          | Resident r ->
              Lru.remove l.lru i;
              Int_tbl.remove l.states i;
              l.evictions <- l.evictions + 1;
              Some r.slot
          | _ -> None)
      | [] -> None
  in
  match slot with
  | None -> false
  | Some slot ->
      let target = gl##._TEXTURE_2D_ARRAY_ in
      gl##activeTexture gl##._TEXTURE0;
      gl##bindTexture target l.texture;
      let ushort : WebGL.pixelType =
        Js.Unsafe.get gl (Js.string "UNSIGNED_SHORT")
      in
      gl##texSubImage3D_fromView target 0 0 0 slot 260 260 1 gl##._RED_INTEGER_
        ushort d.samples;
      l.cached <- None;
      l.tile_cached <- None;
      forget_places l;
      (* Copy samples once into Wasm bytes so elevation_level_at reads without
         crossing the Wasm->JS boundary on every sample. *)
      let samples =
        Typed_array.Bytes.of_uint8Array
          (new%js Typed_array.uint8Array_inBuffer
             d.samples##.buffer d.samples##.byteOffset d.samples##.byteLength)
      in
      let max_raw = ref 0 and steep_cells = ref 0 in
      let n_bytes = Bytes.length samples in
      (* Count cells on a step-2 grid whose ~25 m baseline gradient exceeds 0.42
         in Mercator units (~0.60 true slope at mid-latitudes). Requiring >= 32
         steep cells (~5,000 m^2) prevents isolated LiDAR quay/quarry walls in
         flat cities like Paris from forcing the mountain cliff shader, while
         always enabling it on real coastal cliffs and alpine slopes. *)
      let stride = 1 lsl max 0 (z - 12) in
      let span_merc =
        float stride *. Mercator.radius *. 2. *. Float.pi /. float (256 lsl z)
      in
      let steep_thresh =
        if d.step >. 0. then int_of_float (0.42 *. span_merc /. d.step)
        else max_int
      in
      if n_bytes >= 260 * 260 * 2 then begin
        let k = ref 0 in
        while !k + 1 < n_bytes do
          let v = Bytes.get_uint16_le samples !k in
          if v > !max_raw then max_raw := v;
          k := !k + 2
        done;
        let up_delta = stride * 520 and left_delta = stride lsl 1 in
        let row = ref stride in
        while !row < 258 do
          let base_off = !row * 520 in
          let col = ref stride in
          while !col < 258 do
            let off = base_off + (!col lsl 1) in
            let v = Bytes.get_uint16_le samples off in
            if
              abs (v - Bytes.get_uint16_le samples (off - left_delta))
              >= steep_thresh
              || abs (v - Bytes.get_uint16_le samples (off - up_delta))
                 >= steep_thresh
            then incr steep_cells;
            col := !col + 2
          done;
          row := !row + 2
        done
      end
      else begin
        let k = ref 0 in
        while !k + 1 < n_bytes do
          let v = Bytes.get_uint16_le samples !k in
          if v > !max_raw then max_raw := v;
          k := !k + 2
        done
      end;
      let max_h = d.base +. (float !max_raw *. d.step) in
      let steep = !steep_cells >= 32 in
      Lru.add l.lru d.index ~bytes:1;
      Int_tbl.replace l.states d.index
        (Resident
           {
             slot;
             z;
             base = d.base;
             step = d.step;
             max_h;
             steep;
             samples;
             anchors = d.labels;
             payload = d.payload;
           });
      true

let iter_indices f tiles =
  List.iter
    (fun (v : Dem_stack.tile) ->
      Option.iter (fun (b : Dem_stack.blend) -> f b.parent) v.blend;
      if v.index >= 0 then f v.index)
    tiles

let iter_indices_z f tiles =
  List.iter
    (fun (v : Dem_stack.tile) ->
      Option.iter (fun (b : Dem_stack.blend) -> f b.parent v.level) v.blend;
      if v.index >= 0 then f v.index v.level)
    tiles

(* Reuse the compressed inputs held by resident tiles. Limit outstanding
   worker jobs during fast pans and never block rendering the surface. *)
let prepare_labels t l =
  l.generation <- l.generation + 1;
  let schedule index b detail parent =
    let key = (index, b) in
    match Blend_tbl.find_opt l.variants key with
    | Some job -> (
        job.seen <- l.generation;
        match job.result with Computing -> t.settled <- false | _ -> ())
    | None ->
        t.settled <- false;
        if l.computing < 4 then (
          let job = { seen = l.generation; result = Computing } in
          Blend_tbl.add l.variants key job;
          l.computing <- l.computing + 1;
          l.computations <- l.computations + 1;
          let finish result =
            job.result <- result;
            l.computing <- l.computing - 1;
            l.cached <- None;
            l.tile_cached <- None;
            l.last_view <- None;
            t.on_change ()
          in
          ignore
            (Dem_stack.blended_labels l.source index b ~detail ~parent
               ~width:(blend_width b)
            |> Promise.map (fun anchors -> finish (Computed anchors))
            |> Promise.catch (fun _ ->
                Gl.report "DEM transition labels unavailable";
                finish Unavailable;
                Promise.resolve ())))
  in
  List.iter
    (fun (v : Dem_stack.tile) ->
      match (v.blend, status l v.index) with
      | Some b, Resident { payload = Some detail; _ } -> (
          match status l b.parent with
          | Resident { payload = Some parent; _ } ->
              schedule v.index b detail parent
          | _ -> ())
      | _ -> ())
    l.visible;
  if Blend_tbl.length l.variants > l.capacity then
    Blend_tbl.filter_map_inplace
      (fun _ job -> if job.seen = l.generation then Some job else None)
      l.variants

let same_view (a : Camera.t) (b : Camera.t) =
  a.cx =. b.cx && a.cy =. b.cy && a.zoom =. b.zoom && a.dpr =. b.dpr
  && a.width =. b.width && a.height =. b.height && a.bearing =. b.bearing

(* A frame first protects its entire target set, then uploads, then resolves
   fallbacks. No asynchronous callback changes texture contents during drawing. *)
(* Coarser tiles of the view and around it, a few: there when the map is zoomed out, before
   those of the new level. *)
let coarser l frame (cam : Camera.t) ~shift ~on_change =
  let lo, hi = Dem_stack.levels l.source in
  let base =
    min hi (if l.used > 0 then l.used else int_of_float cam.zoom - shift)
  in
  let level ~aside z =
    let _, _, (left, right), (top, bottom) = geometry frame cam z in
    let last = (1 lsl z) - 1 in
    match
      Dem_stack.window ~aside l.source z
        (max 0 (left - 1))
        (max 0 (top - 1))
        (min last right + 1)
        (min last bottom + 1)
        ~capacity:30 ~on_change
    with
    | Ready hits -> hits
    | Too_many | Pending -> []
  in
  if base <= lo then []
  else
    let z1 = max lo (base - 4) and z2 = max lo (base - 2) in
    let a = if z1 < base then level ~aside:1 z1 else [] in
    let b = if z2 < base && z2 <> z1 then level ~aside:2 z2 else [] in
    a @ b

let same_blend (a : Dem_stack.blend) (b : Dem_stack.blend) =
  a.parent = b.parent && a.mask = b.mask && a.u =. b.u && a.v =. b.v
  && a.scale =. b.scale

let same_tile (a : Dem_stack.tile) (b : Dem_stack.tile) =
  a.z = b.z && a.x = b.x && a.y = b.y && a.level = b.level && a.index = b.index
  && Option.equal same_blend a.blend b.blend

let same_tiles a b = List.equal same_tile a b

let update ?(reserve = false) ?(shift = 0) t frame cam =
  match t.state with
  | Loading | Empty -> ()
  | Loaded l ->
      if
        t.settled
        && Option.fold ~none:false
             ~some:(fun (v, r, sh) ->
               Bool.equal r reserve && sh = shift && same_view cam v)
             l.last_view
      then ()
      else begin
        let on_window () =
          l.last_view <- None;
          t.on_change ()
        in
        let previous = l.visible in
        let tiles, ready =
          visible l frame cam ~steady:reserve ~shift ~on_change:on_window
        in
        if not (same_tiles tiles previous) then t.stamp <- t.stamp + 1;
        l.visible <- tiles;
        Int_tbl.clear l.wanted;
        iter_indices (fun i -> Int_tbl.replace l.wanted i ()) tiles;
        let kept = l.reserve in
        l.reserve <-
          (if reserve then coarser l frame cam ~shift ~on_change:on_window
           else []);
        iter_indices (fun i -> Int_tbl.replace l.wanted i ()) l.reserve;
        iter_indices
          (fun i ->
            if not (wanted l i) then
              match status l i with
              | Queued _ | Failed _ -> Int_tbl.remove l.states i
              | _ -> ())
          (kept @ previous);
        let budget = ref 4
        and uploaded = ref false
        and missing = ref []
        and next_retry = ref Float.infinity
        and time = now () in
        t.settled <- ready;
        let get i z =
          match status l i with
          | Queued d when !budget > 0 ->
              (* No slot free: it stays there, no frame asked for it. *)
              if upload t.gl l ~z d then begin
                decr budget;
                uploaded := true
              end
          | Queued _ ->
              t.settled <- false;
              t.on_change ()
          | Pending _ -> t.settled <- false
          | Missing ->
              t.settled <- false;
              if l.pending < 12 then (
                Int_tbl.replace l.states i (Pending 0);
                l.pending <- l.pending + 1;
                missing := i :: !missing)
          | Failed { until; attempt } ->
              if time >=. until then (
                t.settled <- false;
                if l.pending < 12 then (
                  Int_tbl.replace l.states i (Pending attempt);
                  l.pending <- l.pending + 1;
                  missing := i :: !missing))
              else next_retry := Float.min !next_retry until
          | Resident _ -> ()
        in
        iter_indices_z get l.reserve;
        if ready then iter_indices_z get l.visible;
        if !uploaded then t.stamp <- t.stamp + 1;
        (* Their heights can be read now ({!elevation_at}), not when they arrived. *)
        if !uploaded then t.on_change ();
        if not (List.is_empty !missing) then
          Dem_stack.request l.source ~wanted:(wanted l) !missing;
        if !next_retry <. Float.infinity && not l.retry_timer then (
          l.retry_timer <- true;
          let delay = Float.max 10. (!next_retry -. time +. 5.) in
          ignore
            (Dom_html.window##setTimeout
               (Js.wrap_callback (fun () ->
                    l.retry_timer <- false;
                    l.last_view <- None;
                    t.on_change ()))
               (Js.float delay)));
        if ready && cam.zoom >=. 9. then prepare_labels t l;
        l.last_view <-
          (if t.settled then Some ({ cam with cx = cam.cx }, reserve, shift)
           else None)
      end

let resolve l (tile : Dem_stack.tile) =
  let lo, _ = Dem_stack.levels l.source in
  let rec find z x y i =
    match status l i with
    | Resident r ->
        Lru.touch l.lru i;
        Some (r, z, x, y)
    | _ when z <= lo -> None
    | _ -> (
        let x = x lsr 1 and y = y lsr 1 in
        match Dem_stack.find l.source (z - 1) x y with
        | Some -1 -> None
        | index -> find (z - 1) x y (Option.value ~default:(-1) index))
  in
  let dz = tile.z - tile.level in
  find tile.level (tile.x lsr dz) (tile.y lsr dz) tile.index

let style zoom =
  match zoom with
  | n when n < 9 -> (1.5, 0.)
  | 9 | 10 -> (1.5, 100.)
  | 11 | 12 -> (1.3, 50.)
  | 13 | 14 -> (1.15, 20.)
  | _ -> (1., 10.)

(* Match the support of detailWeight, also used to suppress stale anchors
   if the worker cannot produce a corrected set. *)
let in_transition (b : Dem_stack.blend) x y =
  let east = if x >. 128. then 1 else 0
  and south = if y >. 128. then 1 else 0 in
  let inside mask width =
    let near a = Float.min a (256. -. a) <. width in
    let has bit = mask land bit <> 0 in
    (near x && has (1 lsl east))
    || (near y && has (4 lsl south))
    || (near x && near y && has (16 lsl (east + (2 * south))))
  in
  inside b.mask (blend_width b) || inside (b.mask lsr 8) 2.

let contour_step (cam : Camera.t) =
  int_of_float (snd (style (int_of_float cam.zoom)))

(* A coarse base tile can fill several cells beside an overlay. Assign
   anchors to their owning cell and omit temporary fallback labels. *)
let contours t (frame : Map_pack.frame) (cam : Camera.t) =
  let minor = contour_step cam in
  let interval = 5 * minor in
  match t.state with
  | Loaded { cached = Some (c, items); _ } when same_view c cam -> items
  | Loaded ({ visible = _ :: _; _ } as l) when interval > 0 ->
      let all =
        match l.tile_cached with
        | Some (z, tiles, items)
          when z =. cam.zoom && same_tiles tiles l.visible ->
            items
        | _ ->
            let world = Mercator.radius *. 2. *. Float.pi in
            let ppu = Camera.pixels_per_unit cam in
            let labels = ref [] in
            List.iter
              (fun (v : Dem_stack.tile) ->
                match status l v.index with
                | Resident r ->
                    let size = world /. float (1 lsl v.level) in
                    let cell = size /. 256. in
                    let dz = v.z - v.level in
                    let ax = v.x lsr dz and ay = v.y lsr dz in
                    let x0 =
                      (float ax *. size) -. (world /. 2.) -. frame.origin_x
                    and y0 =
                      (world /. 2.) -. (float ay *. size) -. frame.origin_y
                    in
                    let owns a i p =
                      dz = 0
                      || (a lsl dz)
                         + int_of_float (p *. float (1 lsl dz) /. 256.)
                         = i
                    in
                    let anchors, corrected =
                      match v.blend with
                      | Some b -> (
                          match
                            ( status l b.parent,
                              Blend_tbl.find_opt l.variants (v.index, b) )
                          with
                          | Resident _, Some { result = Computed a; _ } ->
                              (a, true)
                          | _ -> (r.anchors, false))
                      | None -> (r.anchors, false)
                    in
                    let get i =
                      Js.float_of_number (Typed_array.unsafe_get anchors i)
                    in
                    for k = 0 to (anchors##.length / 7) - 1 do
                      let i = k * 7 in
                      let metres = int_of_float (get (i + 4)) in
                      let grad_per_texel = get (i + 5) in
                      let major = metres mod interval = 0 in
                      let keep =
                        if major then
                          grad_per_texel /. (cell *. ppu *. float interval)
                          <. 0.075
                        else
                          minor <= 50
                          && metres mod minor = 0
                          && grad_per_texel /. (cell *. ppu *. float minor)
                             <. 0.07
                      in
                      let blended =
                        match v.blend with
                        | None -> false
                        | Some b -> in_transition b (get i) (get (i + 1))
                      in
                      if
                        metres <> 0 && keep
                        && owns ax v.x (get i)
                        && owns ay v.y (get (i + 1))
                        && (corrected || not blended)
                      then
                        let y = y0 -. (cell *. get (i + 1)) in
                        let merc_y = (y +. frame.origin_y) /. Mercator.radius in
                        let world_slope =
                          grad_per_texel /. cell *. Float.cosh merc_y
                        in
                        if world_slope >. 0.02 then
                          let x = x0 +. (cell *. get i) in
                          (* A stable order independent of the worker and the pan direction. *)
                          let priority =
                            ax * 73856093 lxor (ay * 19349663)
                            lxor (k * 83492791) land 0xffffff
                          in
                          labels :=
                            {
                              x;
                              y;
                              tx = get (i + 2);
                              ty = get (i + 3);
                              metres;
                              span = get (i + 6) *. cell *. ppu;
                              priority;
                              blended;
                              major;
                            }
                            :: !labels
                    done
                | _ -> ())
              l.visible;
            let sorted =
              (* Index contours always take priority over minor fallbacks;
                 within each tier, give longer straight sections first choice. *)
              List.sort
                (fun a b ->
                  let tier = Bool.compare b.major a.major in
                  if tier <> 0 then tier
                  else
                    let rank c = Float.min 30. c.span in
                    let order = Float.compare (rank b) (rank a) in
                    if order = 0 then compare a.priority b.priority else order)
                !labels
            in
            l.tile_cached <- Some (cam.zoom, l.visible, sorted);
            sorted
      in
      let items =
        List.filter
          (fun (c : contour) ->
            let px, py = Camera.to_screen cam (c.x, c.y) in
            px >. 24.
            && px <. cam.width -. 24.
            && py >. 24.
            && py <. cam.height -. 24.)
          all
      in
      l.cached <- Some ({ cam with cx = cam.cx }, items);
      items
  | _ -> []

let set_gaps t gaps =
  match t.state with
  | Loaded l when gaps != l.gaps ->
      l.gaps <- gaps;
      l.mask_view <- None
  | _ -> ()

(* One texel per 32 CSS pixels. Every cell intersecting the bounding square
   stores the centre and half-axis of the same capsule. The 110 px minimum
   centre spacing exceeds the diagonal of (32 + 2*22) px, so two squares
   cannot occupy the same cell. Use bottom-up screen coordinates like GL. *)
let bind_mask (gl : Gl.ctx) l (cam : Camera.t) =
  gl##activeTexture gl##._TEXTURE1;
  gl##bindTexture gl##._TEXTURE_2D_ l.mask;
  let dpr = cam.dpr in
  let bw = float gl##.drawingBufferWidth
  and bh = float gl##.drawingBufferHeight in
  let w = (if bw >. 0. then bw else Float.round (cam.width *. dpr)) /. dpr
  and h = (if bh >. 0. then bh else Float.round (cam.height *. dpr)) /. dpr in
  let unchanged =
    match l.mask_view with
    | Some (c, w0, h0) -> same_view cam c && w0 =. w && h0 =. h
    | None -> false
  in
  if not unchanged then begin
    let cells n = max 1 (int_of_float (ceil (n /. 32.))) in
    let cols = cells w and rows = cells h in
    let resized = cols <> l.mask_cols || rows <> l.mask_rows in
    let data =
      if resized then (
        let buf = new%js Typed_array.float32Array (4 * cols * rows) in
        l.mask_cols <- cols;
        l.mask_rows <- rows;
        l.mask_buf <- buf;
        buf)
      else
        let buf = l.mask_buf in
        ignore
          (Js.Unsafe.meth_call buf "fill" [| Js.Unsafe.inject (Js.float 0.) |]
            : Js.Unsafe.any);
        buf
    in
    let cell x = int_of_float (floor (x /. 32.)) in
    List.iter
      (fun ((a : contour), half) ->
        let x, y = Camera.offset cam (a.x, a.y) in
        let x = (w /. 2.) +. x and y = (h /. 2.) +. y in
        let tx, ty = Camera.turn cam a.tx (-.a.ty) in
        let length = Float.min 15. (Float.max 1. (half -. 4.)) in
        let r = length +. 7. in
        for j = max 0 (cell (y -. r)) to min (rows - 1) (cell (y +. r)) do
          for i = max 0 (cell (x -. r)) to min (cols - 1) (cell (x +. r)) do
            let k = 4 * ((j * cols) + i) in
            Typed_array.set data k (Js.float x);
            Typed_array.set data (k + 1) (Js.float y);
            Typed_array.set data (k + 2) (Js.float (length *. tx));
            Typed_array.set data (k + 3) (Js.float (length *. ty))
          done
        done)
      l.gaps;
    let float_texels : WebGL.pixelType = Js.Unsafe.get gl (Js.string "FLOAT") in
    if resized then
      gl##texImage2D_fromView gl##._TEXTURE_2D_ 0 gl##._RGBA32F_ cols rows 0
        gl##._RGBA float_texels data
    else
      gl##texSubImage2D_fromView gl##._TEXTURE_2D_ 0 0 0 cols rows gl##._RGBA
        float_texels data;
    l.mask_view <- Some ({ cam with cx = cam.cx }, w, h)
  end

let interval t (cam : Camera.t) =
  match t.state with
  | Loaded l when not (List.is_empty l.visible) ->
      snd (style (if l.shade > 0 then l.shade else int_of_float cam.zoom))
  | _ -> 0.

(* Fade from regional to local contrast independently of the contour
   interval. Ease the slope exaggeration down continuously as well. *)
let strength t ~zoom =
  if t.atmosphere then
    let z = Float.max 0. (Float.min 1. ((zoom -. 9.) /. 6.)) in
    (1.5 -. (0.5 *. z), 0.75 +. (0.25 *. z *. z *. (3. -. (2. *. z))))
  else (fst (style (int_of_float zoom)), 0.)

let contrast t ~zoom = snd (strength t ~zoom)
let exaggeration t ~zoom = fst (strength t ~zoom)

let draw ?(cliffs = true) ?(shade = true) ?(slopes = false) t frame ~dark
    ?(depth = 0.) (cam : Camera.t) =
  if cam.width <=. 0. || cam.height <=. 0. || cam.dpr <=. 0. then 0
  else
    match t.state with
    | Loaded ({ visible = first :: _; _ } as l) ->
        let gl = t.gl in
        let x, y, _, _ = geometry frame cam first.z in
        let ex, interval =
          style (if l.shade > 0 then l.shade else int_of_float cam.zoom)
        in
        let ex, contrast =
          if t.atmosphere then strength t ~zoom:cam.zoom else (ex, 0.)
        in
        let dev_ppu = Camera.pixels_per_unit cam *. cam.dpr in
        let has_gaps = not (List.is_empty l.gaps) in
        let cliffs_mode =
          if slopes then 4
          else (if cliffs then 0 else 1) + if shade then 0 else 2
        in
        let sx = 2. /. Float.round (cam.width *. cam.dpr)
        and sy = 2. /. Float.round (cam.height *. cam.dpr) in
        gl##bindVertexArray_ Js.null;
        if has_gaps then bind_mask gl l cam
        else begin
          gl##activeTexture gl##._TEXTURE1;
          gl##bindTexture gl##._TEXTURE_2D_ l.mask
        end;
        gl##activeTexture gl##._TEXTURE0;
        gl##bindTexture gl##._TEXTURE_2D_ARRAY_ l.texture;
        let active = ref None
        and int_ready = ref false
        and bld_ready = ref false
        and int_tpp_z = ref (-1)
        and bld_tpp_z = ref (-1) in
        let use_prog is_blended =
          let pr = if is_blended then l.blended_prog else l.interior
          and ready = if is_blended then bld_ready else int_ready in
          let switch = match !active with Some a -> a != pr | None -> true in
          if switch then begin
            gl##useProgram pr.p;
            active := Some pr;
            if not !ready then begin
              ready := true;
              gl##uniform1f pr.depth (Js.float depth);
              gl##uniform1i pr.has_gaps (if has_gaps then 1 else 0);
              gl##uniform1i pr.cliffs cliffs_mode;
              gl##uniform4f pr.style (Js.float ex) (Js.float interval)
                (Js.float cam.dpr) (Js.float contrast);
              gl##uniform1i pr.dark (if dark then 1 else 0);
              gl##uniform2f pr.rot (Js.float cam.cos) (Js.float cam.sin);
              Gl.turned_scale gl pr.view ~cos:cam.cos ~sin:cam.sin ~sx ~sy
            end
          end;
          (pr, if is_blended then bld_tpp_z else int_tpp_z)
        in
        l.fallbacks <- 0;
        l.blended <- 0;
        let calls = ref 0 in
        List.iter
          (fun (tile : Dem_stack.tile) ->
            match resolve l tile with
            | None -> ()
            | Some (r, z, ax, ay) ->
                let blend_info =
                  match tile.blend with
                  | Some b when z = tile.level && b.mask <> 0 -> (
                      match status l b.parent with
                      | Resident parent -> Some (b, parent)
                      | _ -> None)
                  | _ -> None
                in
                let pr, last_tpp_z = use_prog (Option.is_some blend_info) in
                let span = 2. *. Float.pi /. float (1 lsl z) in
                let dz = tile.z - z in
                if z < tile.level then l.fallbacks <- l.fallbacks + 1;
                let scale = 1. /. float (1 lsl dz) in
                let offset v a = Js.float (float (v - (a lsl dz)) *. scale) in
                let texels_per_m = 256. /. (Mercator.radius *. span) in
                gl##uniform3f pr.uv (offset tile.x ax) (offset tile.y ay)
                  (Js.float scale);
                gl##uniform4f pr.bounds
                  (Js.float (x tile.x))
                  (Js.float (y tile.y))
                  (Js.float (x (tile.x + 1)))
                  (Js.float (y (tile.y + 1)));
                gl##uniform2f pr.height (Js.float r.base) (Js.float r.step);
                gl##uniform3f pr.scale
                  (Js.float (Float.pi -. (float ay *. span)))
                  (Js.float span) (Js.float texels_per_m);
                if z <> !last_tpp_z then (
                  last_tpp_z := z;
                  gl##uniform1f pr.texels_per_px
                    (Js.float (texels_per_m /. dev_ppu)));
                if interval >. 0. then (
                  let major = 5. *. interval in
                  let min_hi, min_lo = split_step r.step interval in
                  let maj_hi, maj_lo = split_step r.step major in
                  gl##uniform2f pr.phase
                    (Js.float (fract (r.base /. interval)))
                    (Js.float (fract (r.base /. major)));
                  gl##uniform4f pr.step_split (Js.float min_hi)
                    (Js.float min_lo) (Js.float maj_hi) (Js.float maj_lo));
                gl##uniform1i pr.slot r.slot;
                (match blend_info with
                | Some (b, parent) ->
                    gl##uniform1f pr.width (Js.float (blend_width b));
                    gl##uniform3f pr.parent_uv (Js.float b.u) (Js.float b.v)
                      (Js.float b.scale);
                    gl##uniform1i pr.parent_slot parent.slot;
                    gl##uniform2f pr.parent_height
                      (Js.float (parent.base -. r.base))
                      (Js.float parent.step);
                    Lru.touch l.lru b.parent;
                    l.blended <- l.blended + 1;
                    gl##uniform1i pr.edges b.mask
                | None -> ());
                gl##drawArrays gl##._TRIANGLE_STRIP_ 0 4;
                incr calls)
          l.visible;
        !calls
    | _ -> 0

type heights_prog = {
  hp : WebGL.program Js.t;
  h_view : [ `mat2 ] WebGL.uniformLocation Js.t;
  h_uv : [ `vec3 ] WebGL.uniformLocation Js.t;
  h_bounds : [ `vec4 ] WebGL.uniformLocation Js.t;
  h_height : [ `vec2 ] WebGL.uniformLocation Js.t;
  h_slot : int WebGL.uniformLocation Js.t;
}

let heights_program : (Gl.ctx * heights_prog) option ref = ref None

let draw_heights t frame (cam : Camera.t) ~h0 =
  match t.state with
  | Loaded ({ visible = first :: _; _ } as l) ->
      let gl = t.gl in
      let p =
        match !heights_program with
        | Some (g, p) when g == gl && Js.to_bool (gl##isProgram p.hp) -> p
        | _ ->
            let hp =
              Gl.program gl ~name:"heights" ~vertex:height_vertex
                ~fragment:height_fragment
            in
            gl##useProgram hp;
            let u name = Gl.uniform_if_used gl hp name in
            gl##uniform1i (u "u_grid") 0;
            let p =
              {
                hp;
                h_view = u "u_view";
                h_uv = u "u_uv";
                h_bounds = u "u_bounds";
                h_height = u "u_height";
                h_slot = u "u_slot";
              }
            in
            heights_program := Some (gl, p);
            p
      in
      let x, y, _, _ = geometry frame cam first.z in
      gl##useProgram p.hp;
      gl##bindVertexArray_ Js.null;
      gl##activeTexture gl##._TEXTURE0;
      gl##bindTexture gl##._TEXTURE_2D_ARRAY_ l.texture;
      Gl.turned_scale gl p.h_view ~cos:cam.cos ~sin:cam.sin
        ~sx:(2. /. Float.round (cam.width *. cam.dpr))
        ~sy:(2. /. Float.round (cam.height *. cam.dpr));
      List.iter
        (fun (tile : Dem_stack.tile) ->
          match resolve l tile with
          | None ->
              (* Unloaded/pending land tile: fall back near h0 with tiny weight
                 so any coarser layer with real heights overrides it, avoiding
                 0 m sea-level cliffs if all layers are missing offline. *)
              gl##uniform3f p.h_uv (Js.float 0.) (Js.float 0.) (Js.float 0.);
              gl##uniform4f p.h_bounds
                (Js.float (x tile.x))
                (Js.float (y tile.y))
                (Js.float (x (tile.x + 1)))
                (Js.float (y (tile.y + 1)));
              gl##uniform2f p.h_height (Js.float 0.) (Js.float 0.);
              gl##uniform1i p.h_slot (-1);
              gl##drawArrays gl##._TRIANGLE_STRIP_ 0 4
          | Some (r, z, ax, ay) ->
              let dz = tile.z - z in
              let scale = 1. /. float (1 lsl dz) in
              let offset v a = Js.float (float (v - (a lsl dz)) *. scale) in
              gl##uniform3f p.h_uv (offset tile.x ax) (offset tile.y ay)
                (Js.float scale);
              gl##uniform4f p.h_bounds
                (Js.float (x tile.x))
                (Js.float (y tile.y))
                (Js.float (x (tile.x + 1)))
                (Js.float (y (tile.y + 1)));
              gl##uniform2f p.h_height
                (Js.float (r.base -. h0))
                (Js.float r.step);
              gl##uniform1i p.h_slot r.slot;
              gl##drawArrays gl##._TRIANGLE_STRIP_ 0 4)
        l.visible
  | _ -> ()

let stats t ~labels =
  let resident, evictions, visible, fallbacks =
    match t.state with
    | Loaded l ->
        ( Lru.length l.lru,
          l.evictions,
          List.length l.visible,
          if List.is_empty l.visible then 0 else l.fallbacks )
    | _ -> (0, 0, 0, 0)
  in
  let pages, requests =
    match t.state with Loaded l -> Dem_stack.stats l.source | _ -> (0, 0)
  in
  let n i = Js.Unsafe.inject (Js.number_of_float (float i)) in
  Js.Unsafe.obj
    [|
      ("resident", n resident);
      ("directoryPages", n pages);
      ("pageRequests", n requests);
      ("labels", n labels);
      ( "blendedLabels",
        n
          (match t.state with
          | Loaded l ->
              List.fold_left
                (fun count ((a : contour), _) ->
                  if a.blended then count + 1 else count)
                0 l.gaps
          | _ -> 0) );
      ("blendJobs", n (match t.state with Loaded l -> l.computations | _ -> 0));
      ("gaps", n (match t.state with Loaded l -> List.length l.gaps | _ -> 0));
      ("evictions", n evictions);
      ("visible", n visible);
      ("fallbacks", n fallbacks);
      ( "blended",
        n (match t.state with Loaded l when visible > 0 -> l.blended | _ -> 0)
      );
    |]

type shown = int * int * int * int

let same_shown (a, b, c, d) (a', b', c', d') =
  a = a' && b = b' && c = c' && d = d'

let tile_meets (frame : Map_pack.frame) (cam : Camera.t) (tile : Dem_stack.tile)
    =
  let n = float (1 lsl tile.z) in
  let size = Mercator.radius *. 2. *. Float.pi /. n in
  let min_x = ((float tile.x -. (n /. 2.)) *. size) -. frame.origin_x
  and max_y = (((n /. 2.) -. float tile.y) *. size) -. frame.origin_y in
  Camera.meets cam ~margin:0. ~min_x ~min_y:(max_y -. size)
    ~max_x:(min_x +. size) ~max_y

let shown_in t (frame : Map_pack.frame) (cam : Camera.t) =
  match t.state with
  | Loading | Empty -> []
  | Loaded l ->
      List.filter_map
        (fun (tile : Dem_stack.tile) ->
          if tile_meets frame cam tile then
            Option.map
              (fun (_, z, _, _) -> (tile.x, tile.y, tile.z, z))
              (resolve l tile)
          else None)
        l.visible

let tile_covered l (tile : Dem_stack.tile) =
  Option.is_some (resolve l tile)
  ||
  match status l tile.index with
  | Failed _ -> true
  | Missing | Pending _ | Queued _ | Resident _ -> false

let covered t =
  match t.state with
  | Loading | Empty -> true
  | Loaded l -> List.for_all (tile_covered l) l.visible

let covered_in t (frame : Map_pack.frame) (cam : Camera.t) =
  match t.state with
  | Loading | Empty -> true
  | Loaded l ->
      List.for_all
        (fun tile -> (not (tile_meets frame cam tile)) || tile_covered l tile)
        l.visible

let ensure_stats l =
  if l.max_h_dirty then begin
    let m = ref Float.neg_infinity and lo = ref Float.infinity and mz = ref 0 in
    Int_tbl.iter
      (fun _ st ->
        match st with
        | Resident r ->
            if r.max_h >. !m then m := r.max_h;
            if r.base <. !lo then lo := r.base;
            if r.z > !mz then mz := r.z
        | _ -> ())
      l.states;
    l.max_h <- !m;
    l.min_h <- !lo;
    l.max_z <- !mz;
    l.max_h_dirty <- false
  end

let lookup_place l ~nx ~ny =
  let lo, hi = Dem_stack.levels l.source in
  ensure_stats l;
  let top = if l.max_z >= lo && l.max_z < hi then l.max_z else hi in
  let n = float (1 lsl top) in
  let cx = int_of_float (nx *. n) and cy = int_of_float (ny *. n) in
  if l.places_at <> Dem_stack.changes l.source then forget_places l;
  let slot =
    (cy land (places_side - 1) * places_side) + (cx land (places_side - 1))
  and key = (cy lsl 15) lor cx in
  match Array.unsafe_get l.places slot with
  | (Nowhere | At _) as p when Array.unsafe_get l.place_keys slot = key -> p
  | _ ->
      let rec find_z z =
        if z < lo then Nowhere
        else
          match
            Dem_stack.find l.source z (cx lsr (top - z)) (cy lsr (top - z))
          with
          | Some idx -> (
              match status l idx with
              | Resident r -> At (r, z)
              | _ -> find_z (z - 1))
          | None -> find_z (z - 1)
      in
      let p = find_z top in
      Array.unsafe_set l.place_keys slot key;
      Array.unsafe_set l.places slot p;
      p

let sample_resident (r : resident) z ~nx ~ny =
  let n = float (1 lsl z) in
  let gx = nx *. n and gy = ny *. n in
  let u = gx -. Float.floor gx and v = gy -. Float.floor gy in
  let px = Float.max 2. (Float.min 257.999 (2. +. (256. *. u)))
  and py = Float.max 2. (Float.min 257.999 (2. +. (256. *. v))) in
  let ix = int_of_float px and iy = int_of_float py in
  let fx_t = px -. float ix and fy_t = py -. float iy in
  let samples = r.samples in
  let row0 = (iy * 260) + ix in
  let row1 = row0 + 260 in
  let s00 = float (Bytes.get_uint16_le samples (row0 lsl 1))
  and s10 = float (Bytes.get_uint16_le samples ((row0 + 1) lsl 1))
  and s01 = float (Bytes.get_uint16_le samples (row1 lsl 1))
  and s11 = float (Bytes.get_uint16_le samples ((row1 + 1) lsl 1)) in
  let s0 = s00 +. ((s10 -. s00) *. fx_t)
  and s1 = s01 +. ((s11 -. s01) *. fx_t) in
  let s = s0 +. ((s1 -. s0) *. fy_t) in
  r.base +. (s *. r.step)

let elevation_level_at t (frame : Map_pack.frame) ~fx ~fy =
  match t.state with
  | Loaded l -> (
      let world = Mercator.radius *. 2. *. Float.pi in
      let nx = ((fx +. frame.origin_x) /. world) +. 0.5
      and ny = 0.5 -. ((fy +. frame.origin_y) /. world) in
      if nx <. 0. || nx >=. 1. || ny <. 0. || ny >=. 1. then None
      else
        match lookup_place l ~nx ~ny with
        | Unknown | Nowhere -> None
        | At (r, z) -> Some (sample_resident r z ~nx ~ny, z))
  | _ -> None

let elevation_nan t (frame : Map_pack.frame) ~fx ~fy =
  match t.state with
  | Loaded l -> (
      let world = Mercator.radius *. 2. *. Float.pi in
      let nx = ((fx +. frame.origin_x) /. world) +. 0.5
      and ny = 0.5 -. ((fy +. frame.origin_y) /. world) in
      if nx <. 0. || nx >=. 1. || ny <. 0. || ny >=. 1. then Float.nan
      else
        match lookup_place l ~nx ~ny with
        | Unknown | Nowhere -> Float.nan
        | At (r, z) -> sample_resident r z ~nx ~ny)
  | _ -> Float.nan

let elevation_above_nan ~floor t (frame : Map_pack.frame) ~fx ~fy =
  match t.state with
  | Loaded l -> (
      let world = Mercator.radius *. 2. *. Float.pi in
      let nx = ((fx +. frame.origin_x) /. world) +. 0.5
      and ny = 0.5 -. ((fy +. frame.origin_y) /. world) in
      if nx <. 0. || nx >=. 1. || ny <. 0. || ny >=. 1. then Float.nan
      else
        match lookup_place l ~nx ~ny with
        | Unknown | Nowhere -> Float.nan
        | At (r, z) ->
            if r.max_h <=. floor then r.max_h else sample_resident r z ~nx ~ny)
  | _ -> Float.nan

let elevation_at t frame ~fx ~fy =
  let h = elevation_nan t frame ~fx ~fy in
  if Float.is_nan h then None else Some h

let max_elevation t =
  match t.state with
  | Loaded l ->
      ensure_stats l;
      l.max_h
  | _ -> Float.neg_infinity

let min_elevation t =
  match t.state with
  | Loaded l ->
      ensure_stats l;
      l.min_h
  | _ -> Float.infinity

let has_steep t (_frame : Map_pack.frame) (_cam : Camera.t) =
  match t.state with
  | Loaded l ->
      List.exists
        (fun tile ->
          match resolve l tile with
          | Some (r, _, _, _) -> r.steep
          | None -> false)
        l.visible
  | _ -> false
