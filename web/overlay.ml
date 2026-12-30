open Js_of_ocaml
open Map_format

type style = Stroke | Shadow of float | Chevrons of float | Ramp

type layer = {
  mutable texture : WebGL.texture Js.t;
  width : int;
  mutable capacity : int;
  mutable distances : WebGL.texture Js.t option;
  mutable ramp : WebGL.texture Js.t option;
  mutable batches : batch list;
  mutable select : (view -> batch list) option;
  mutable lod : Polyline_lod.t option;  (** Of a route. *)
  mutable alignment : Route_alignment.t option;
  mutable on_align : unit -> unit;
}

and view = {
  min_x : float;
  min_y : float;
  max_x : float;
  max_y : float;
  px_per_unit : float;
}

and batch = {
  first : int;
  count : int;
  colour : Map_format.Map_pack.colour;
  width_px : float;
  style : style;
}

type prog3d_base = {
  prog : WebGL.program Js.t;
  persp : Perspective.locs;
  u_width_mask : int WebGL.uniformLocation Js.t;
  u_width_shift : int WebGL.uniformLocation Js.t;
  u_first : int WebGL.uniformLocation Js.t;
  u_centre : [ `vec2 ] WebGL.uniformLocation Js.t;
  u_scale : [ `mat2 ] WebGL.uniformLocation Js.t;
  u_half_vp : [ `vec2 ] WebGL.uniformLocation Js.t;
  u_half_width : Js.number_t WebGL.uniformLocation Js.t;
  u_colour : [ `vec4 ] WebGL.uniformLocation Js.t;
}

type prog3d = {
  vao : WebGL2.vertexArrayObject Js.t;
  stroke : prog3d_base;
  u_last : int WebGL.uniformLocation Js.t;
  u_spread : Js.number_t WebGL.uniformLocation Js.t;
  u_has_dist : int WebGL.uniformLocation Js.t;
  u_mode : int WebGL.uniformLocation Js.t;
  chevron : prog3d_base;
  u_chevron : [ `vec2 ] WebGL.uniformLocation Js.t;
  u_dpr : Js.number_t WebGL.uniformLocation Js.t;
}

type t = {
  gl : Gl.ctx;
  smoother : Tri_wasm.t option;
  mutable layers : layer list;
  mutable p3d : prog3d option;
}

let create ?smoother gl = { gl; smoother; layers = []; p3d = None }

let layer t ~capacity =
  let gl = t.gl in
  let capacity = max 1 capacity in
  let width = Line_program.max_width gl in
  gl##activeTexture gl##._TEXTURE0;
  let l =
    {
      texture = Line_program.storage gl ~width ~capacity;
      width;
      capacity;
      distances = None;
      ramp = None;
      batches = [];
      select = None;
      lod = None;
      alignment = None;
      on_align = ignore;
    }
  in
  Gl.check gl "creating an overlay";
  t.layers <- t.layers @ [ l ];
  l

(* A layer's texture grows when more points come (doubling): sized for the largest
   possible route from the start, France's (126 million shape points) asked for a texture
   larger than WebGL allows, and no route was drawn. *)
let set_points t l view ~points =
  if points > 0 then begin
    let gl = t.gl in
    gl##activeTexture gl##._TEXTURE0;
    if points > l.capacity then begin
      let capacity = max points (2 * l.capacity) in
      Option.iter (fun tex -> gl##deleteTexture tex) l.distances;
      l.distances <- None;
      gl##deleteTexture l.texture;
      l.texture <- Line_program.storage gl ~width:l.width ~capacity;
      l.capacity <- capacity
    end;
    gl##bindTexture gl##._TEXTURE_2D_ l.texture;
    Line_program.upload gl ~width:l.width view points
  end

(* [xy] may be a larger buffer than the [n] points in use. *)
let upload_route t l xy distances ~points:n =
  set_points t l xy ~points:n;
  (match l.distances with
  | Some tex -> t.gl##bindTexture t.gl##._TEXTURE_2D_ tex
  | None ->
      l.distances <-
        Some (Line_program.storage t.gl ~width:l.width ~capacity:l.capacity));
  Line_program.upload t.gl ~width:l.width distances n

(* Far enough from a line not to be seen on it, in CSS pixels. *)
let max_error = 0.3

(* What a line shows around its points: half its width, a shadow, a chevron. *)
let line_margin = 12.

let line_batches lod ~first v styles =
  let m = line_margin /. v.px_per_unit in
  let runs =
    Polyline_lod.runs lod ~min_x:(v.min_x -. m) ~min_y:(v.min_y -. m)
      ~max_x:(v.max_x +. m) ~max_y:(v.max_y +. m)
      ~tolerance:(max_error /. v.px_per_unit)
  in
  List.concat_map
    (fun (colour, width_px, style) ->
      List.map
        (fun (i, count) ->
          { first = first + i; count; colour; width_px; style })
        runs)
    styles

(* The simplified versions of a route are those of the line before it is aligned with the
   roads of the map: chunks bring these at the last tier only, from zoom 14 on, and the
   line moves by 2 metres at most, the curves being within 1.1 metres of the same points.
   With this least tolerance they are drawn below zoom 13.5 (0.3 pixels are 4 metres),
   where that is a sixth of a pixel; above, the whole line is. *)
let route_finest = 4.

let show_route t l lod =
  let points = Polyline_lod.size lod in
  let xy = new%js Typed_array.float32Array (2 * points)
  and distances = new%js Typed_array.float32Array (2 * points) in
  let ba a = Bigarray.array1_of_genarray (Typed_array.to_genarray a) in
  Polyline_lod.write lod ~xy:(ba xy) ~distances:(ba distances) ~first:0;
  upload_route t l xy distances ~points;
  l.lod <- Some lod

let clear_route l =
  l.lod <- None;
  l.alignment <- None;
  l.select <- None

let set_route t l view ~points ~smooth ~on_align styles =
  l.on_align <- on_align;
  l.alignment <- None;
  let ba a = Bigarray.array1_of_genarray (Typed_array.to_genarray a) in
  let smoothed =
    if smooth then
      Option.bind t.smoother (fun w -> Tri_wasm.smooth_line w view ~points)
    else None
  in
  let xy, arcs, points =
    match smoothed with
    | None -> (view, None, points)
    | Some (xy, arcs) ->
        l.alignment <- Route_alignment.create (ba view) ~points (ba xy);
        (xy, Some arcs, xy##.length / 2)
  in
  (* Copies: these may be in the decoder's memory, or used again for the next route. *)
  let copy (a : Typed_array.float32Array Js.t) =
    ba
      (new%js Typed_array.float32Array_fromTypedArray
         (a##subarray 0 (2 * points)))
  in
  show_route t l
    (Polyline_lod.create ~finest:route_finest ?arcs:(Option.map copy arcs)
       (copy xy) ~points);
  l.select <-
    Some
      (fun v ->
        match l.lod with
        | None -> []
        | Some lod -> line_batches lod ~first:0 v styles)

let set_ramp t l colours =
  let gl = t.gl in
  Option.iter (fun tex -> gl##deleteTexture tex) l.ramp;
  l.ramp <- None;
  Option.iter
    (fun (a : Typed_array.uint8Array Js.t) ->
      let n = a##.length / 4 in
      let max_tex = max 2 (gl##getParameter gl##._MAX_TEXTURE_SIZE_) in
      let a, w =
        if n <= max_tex then (a, n)
        else begin
          let b = new%js Typed_array.uint8Array (4 * max_tex) in
          for j = 0 to max_tex - 1 do
            let src =
              int_of_float (float j *. float (n - 1) /. float (max_tex - 1))
            in
            for k = 0 to 3 do
              Typed_array.set b
                ((4 * j) + k)
                (Typed_array.unsafe_get a ((4 * src) + k))
            done
          done;
          (b, max_tex)
        end
      in
      let tex = gl##createTexture in
      gl##activeTexture gl##._TEXTURE4;
      gl##bindTexture gl##._TEXTURE_2D_ tex;
      let i = Js.Unsafe.inject in
      ignore
        (Js.Unsafe.meth_call gl "texImage2D"
           [|
             i gl##._TEXTURE_2D_;
             i 0;
             i gl##._RGBA;
             i w;
             i 1;
             i 0;
             i gl##._RGBA;
             i gl##._UNSIGNED_BYTE_;
             i a;
           |]);
      let p k v = gl##texParameteri gl##._TEXTURE_2D_ k v in
      p gl##._TEXTURE_MIN_FILTER_ gl##._LINEAR;
      p gl##._TEXTURE_MAG_FILTER_ gl##._LINEAR;
      p gl##._TEXTURE_WRAP_S_ gl##._CLAMP_TO_EDGE_;
      p gl##._TEXTURE_WRAP_T_ gl##._CLAMP_TO_EDGE_;
      gl##activeTexture gl##._TEXTURE0;
      l.ramp <- Some tex)
    colours

let set_batches l b = l.batches <- b
let set_lines = upload_route
let set_select l f = l.select <- Some f

let matched l =
  match l.alignment with None -> 0 | Some a -> Route_alignment.matched a

let endpoint l slot =
  Option.bind l.alignment (fun a -> Route_alignment.endpoint a slot)

let align t iter_chunks =
  List.iter
    (fun l ->
      Option.iter
        (fun a ->
          let changed = ref false in
          iter_chunks (fun ~index ~origin_x ~origin_y roads ->
              if Route_alignment.add_chunk a ~index ~origin_x ~origin_y roads
              then changed := true);
          if !changed then begin
            let xy, arcs = Route_alignment.polyline a in
            let points = Bigarray.Array1.dim xy / 2 in
            Option.iter
              (fun lod ->
                show_route t l (Polyline_lod.with_whole lod xy ~arcs ~points))
              l.lod;
            l.on_align ()
          end)
        l.alignment)
    t.layers

let draw t lp (cam : Camera.t) ~ppu ~w ~h =
  let cx = cam.cx and cy = cam.cy and dpr = cam.dpr in
  let view =
    let x, y = Camera.extent cam (w /. (2. *. ppu)) (h /. (2. *. ppu)) in
    {
      min_x = cx -. x;
      min_y = cy -. y;
      max_x = cx +. x;
      max_y = cy +. y;
      px_per_unit = ppu /. dpr;
    }
  in
  let calls = ref 0 and segments = ref 0 and used = ref false in
  List.iter
    (fun l ->
      List.iter
        (fun b ->
          if b.count > 1 then begin
            if not !used then begin
              Line_program.use lp ~ppu ~rotation:(cam.cos, cam.sin) ~w ~h;
              Line_program.set_centre lp cx cy;
              used := true
            end;
            Line_program.bind_points lp ~texture:l.texture ~width:l.width;
            let hw = b.width_px *. dpr /. 2. in
            (match b.style with
            | Ramp when Option.is_some l.ramp && Option.is_some l.distances ->
                let gl = t.gl in
                gl##activeTexture gl##._TEXTURE4;
                gl##bindTexture gl##._TEXTURE_2D_ (Option.get l.ramp);
                gl##activeTexture gl##._TEXTURE0;
                Line_program.bind_distances lp ~texture:(Option.get l.distances)
                  ~width:l.width;
                Line_program.draw lp ~ramp:true ~first:b.first ~count:b.count
                  ~colour:b.colour ~half_width:hw
            | Stroke | Ramp ->
                Line_program.draw lp ~first:b.first ~count:b.count
                  ~colour:b.colour ~half_width:hw
            | Shadow spread ->
                Line_program.draw lp ~bridge_shadow:(spread *. dpr)
                  ~first:b.first ~count:b.count ~colour:b.colour ~half_width:hw
            | Chevrons spacing ->
                Option.iter
                  (fun texture ->
                    Line_program.bind_distances lp ~texture ~width:l.width;
                    Line_program.draw lp
                      ~chevrons:(spacing *. dpr, dpr)
                      ~first:b.first ~count:b.count ~colour:b.colour
                      ~half_width:hw)
                  l.distances);
            incr calls;
            segments := !segments + b.count - 1
          end)
        (match l.select with None -> l.batches | Some f -> f view))
    t.layers;
  (!calls, !segments)

let vertex_3d_stroke =
  "#version 300 es\nprecision highp float;\n" ^ Perspective.glsl
  ^ {|
uniform highp sampler2D u_points;
uniform highp sampler2D u_dist;
uniform int u_width_mask;
uniform int u_width_shift;
uniform int u_first;
uniform int u_last;             // the last segment
uniform int u_has_dist;
uniform vec2 u_centre;
uniform mat2 u_scale;
uniform vec2 u_half_vp;
uniform highp float u_half_width;
uniform highp float u_spread;
out highp vec2 v_pos;
flat out highp float v_len;
out highp vec2 v_d;
// Across the joins, along and beside the segment: what is beyond belongs to the next one.
flat out highp vec2 v_cut_a;
flat out highp vec2 v_cut_b;
const int corners[6] = int[6](0, 1, 2, 2, 1, 3);
vec2 point(int i) {
  return texelFetch(u_points, ivec2(i & u_width_mask, i >> u_width_shift), 0).xy;
}
vec2 dist_of(int i) {
  return u_has_dist != 0
    ? texelFetch(u_dist, ivec2(i & u_width_mask, i >> u_width_shift), 0).xy
    : vec2(0.0, 1.0);
}
// The bisector of the join of a segment (its direction and its normal) with that from p to
// q, in pixels; 0 without one, or when the line turns back.
vec2 cut(vec2 t_dir, vec2 n_dir, vec2 p, vec2 q) {
  vec2 d = q - p;
  float len = length(d);
  if (len < 1e-3) return vec2(0.0);
  vec2 n = t_dir + d / len;
  if (dot(n, n) < 0.1) return vec2(0.0);
  n = normalize(n);
  return vec2(dot(n, t_dir), dot(n, n_dir));
}
bool on_screen(int i, out vec2 s) {
  vec2 a = point(i);
  if (abs(a.x) > 1e29) return false;
  vec2 g = u_scale * (a - u_centre);
  highp vec4 c = u_tilt * vec4(g, ground(g), 1.0);
  if (c.w <= 0.05) return false;
  s = (c.xy / c.w) * u_half_vp;
  return true;
}
void cull() {
  v_cut_a = v_cut_b = vec2(0.0);
  gl_Position = vec4(2.0, 2.0, 2.0, 1.0);
  v_pos = vec2(0.0);
  v_len = 0.0;
  v_d = vec2(0.0, 1.0);
}
void main() {
  int seg = u_first + gl_VertexID / 6;
  int corner = corners[gl_VertexID % 6];
  vec2 a = point(seg);
  vec2 b = point(seg + 1);
  if (abs(a.x) > 1e29 || abs(b.x) > 1e29) { cull(); return; }
  vec2 pa_g = u_scale * (a - u_centre);
  vec2 pb_g = u_scale * (b - u_centre);
  highp float ha = ground(pa_g);
  highp float hb = ground(pb_g);
  highp vec4 ca = u_tilt * vec4(pa_g, ha, 1.0);
  highp vec4 cb = u_tilt * vec4(pb_g, hb, 1.0);
  vec2 da = dist_of(seg);
  vec2 db = dist_of(seg + 1);
  const float near_w = 0.05;
  if (ca.w <= near_w && cb.w <= near_w) { cull(); return; }
  bool a_whole = ca.w >= near_w, b_whole = cb.w >= near_w;
  if (ca.w < near_w) {
    float t = (near_w - ca.w) / (cb.w - ca.w);
    ca = mix(ca, cb, t);
    da = mix(da, db, t);
  } else if (cb.w < near_w) {
    float t = (near_w - cb.w) / (ca.w - cb.w);
    cb = mix(cb, ca, t);
    db = mix(db, da, t);
  }
  vec2 sa = (ca.xy / ca.w) * u_half_vp;
  vec2 sb = (cb.xy / cb.w) * u_half_vp;
  float za = ca.z / ca.w;
  float zb = cb.z / cb.w;
  float r = max(u_half_width, 0.5) + u_spread + 1.5;
  if (max(sa.x, sb.x) < -u_half_vp.x - r || min(sa.x, sb.x) > u_half_vp.x + r
      || max(sa.y, sb.y) < -u_half_vp.y - r || min(sa.y, sb.y) > u_half_vp.y + r) {
    cull();
    return;
  }
  vec2 d = sb - sa;
  float len = length(d);
  vec2 t_dir = len > 1e-4 ? d / len : vec2(1.0, 0.0);
  vec2 n_dir = vec2(-t_dir.y, t_dir.x);
  v_cut_a = v_cut_b = vec2(0.0);
  if (len > 1e-3) {
    vec2 s;
    if (seg > u_first && a_whole && on_screen(seg - 1, s)) v_cut_a = cut(t_dir, n_dir, s, sa);
    if (seg < u_last && b_whole && on_screen(seg + 2, s)) v_cut_b = cut(t_dir, n_dir, sb, s);
  }
  bool at_b = (corner & 1) == 1;
  float side = (corner & 2) == 2 ? 1.0 : -1.0;
  vec2 sp = (at_b ? sb + t_dir * r : sa - t_dir * r) + n_dir * (side * r);
  float z_ndc = (at_b ? zb : za) - 0.0008;
  gl_Position = vec4(sp / u_half_vp, max(-0.999, z_ndc), 1.0);
  v_pos = vec2(at_b ? len + r : -r, side * r);
  v_len = len;
  v_d = at_b ? db : da;
}
|}

let fragment_3d_stroke =
  {|#version 300 es
precision mediump float;
in highp vec2 v_pos;
flat in highp float v_len;
in highp vec2 v_d;
flat in highp vec2 v_cut_a;
flat in highp vec2 v_cut_b;
uniform mediump int u_mode;    // 0: stroke, 1: shadow, 2: ramp
uniform mediump vec4 u_colour; // premultiplied
uniform highp float u_half_width;
uniform highp float u_spread;
uniform mediump sampler2D u_ramp;
out mediump vec4 o_colour;
void main() {
  // Translucent, a pixel is only drawn once around a join.
  if (u_mode == 1 || u_colour.a < 0.999) {
    if (dot(v_pos, v_cut_a) < 0.0) discard;
    if (v_cut_b != vec2(0.0) && dot(v_pos - vec2(v_len, 0.0), v_cut_b) >= 0.0) discard;
  }
  highp float ax = v_pos.x < 0.0 ? v_pos.x : (v_pos.x > v_len ? v_pos.x - v_len : 0.0);
  mediump float dist = length(vec2(ax, v_pos.y));
  if (u_mode == 1) {
    mediump float a = 1.0 - smoothstep(max(0.0, float(u_half_width) - 0.5), float(u_half_width + u_spread), dist);
    if (a <= 0.0) discard;
    o_colour = u_colour * a;
    return;
  }
  mediump float alpha = clamp(float(u_half_width) + 0.5 - dist, 0.0, 1.0)
                      - clamp(0.5 - float(u_half_width) - dist, 0.0, 1.0);
  if (alpha <= 0.0) discard;
  mediump vec4 col = u_colour;
  if (u_mode == 2) {
    highp float t = clamp(v_d.x / max(v_d.y, 1e-6), 0.0, 1.0);
    vec4 rc = texture(u_ramp, vec2(t, 0.5));
    col = vec4(rc.rgb * rc.a, rc.a) * u_colour.a;
  }
  o_colour = col * alpha;
}
|}

let vertex_3d_chevron =
  "#version 300 es\nprecision highp float;\n" ^ Perspective.glsl
  ^ {|
uniform highp sampler2D u_points;
uniform highp sampler2D u_dist;
uniform int u_width_mask;
uniform int u_width_shift;
uniform int u_first;
uniform vec2 u_centre;
uniform mat2 u_scale;
uniform vec2 u_half_vp;
uniform highp float u_half_width;
uniform highp vec2 u_chevron;   // (power-of-2 spacing in Mercator metres, odd-chevron opacity)
uniform highp float u_dpr;
out highp vec2 v_pos;
flat out highp float v_len;
flat out mediump vec4 v_arrow;  // (cl, cw, ct, 0)
flat out mediump vec2 v_dash;   // (mod(first, 2.0), odd opacity)
const int corners[6] = int[6](0, 1, 2, 2, 1, 3);
vec2 point(int i) {
  return texelFetch(u_points, ivec2(i & u_width_mask, i >> u_width_shift), 0).xy;
}
vec2 dist_of(int i) {
  return texelFetch(u_dist, ivec2(i & u_width_mask, i >> u_width_shift), 0).xy;
}
void cull() {
  gl_Position = vec4(2.0, 2.0, 2.0, 1.0);
  v_pos = vec2(0.0);
  v_len = 0.0;
  v_arrow = vec4(0.0);
  v_dash = vec2(0.0, 1.0);
}
void main() {
  int seg = u_first + gl_VertexID / 6;
  int corner = corners[gl_VertexID % 6];
  vec2 a = point(seg);
  vec2 b = point(seg + 1);
  if (abs(a.x) > 1e29 || abs(b.x) > 1e29) { cull(); return; }
  vec2 pa_g = u_scale * (a - u_centre);
  vec2 pb_g = u_scale * (b - u_centre);
  highp float ha = ground(pa_g);
  highp float hb = ground(pb_g);
  highp vec4 ca = u_tilt * vec4(pa_g, ha, 1.0);
  highp vec4 cb = u_tilt * vec4(pb_g, hb, 1.0);
  vec2 da = dist_of(seg);
  vec2 db = dist_of(seg + 1);
  const float near_w = 0.05;
  if (ca.w <= near_w && cb.w <= near_w) { cull(); return; }
  if (ca.w < near_w) {
    float t = (near_w - ca.w) / (cb.w - ca.w);
    ca = mix(ca, cb, t);
    da = mix(da, db, t);
  } else if (cb.w < near_w) {
    float t = (near_w - cb.w) / (ca.w - cb.w);
    cb = mix(cb, ca, t);
    db = mix(db, da, t);
  }
  vec2 sa = (ca.xy / ca.w) * u_half_vp;
  vec2 sb = (cb.xy / cb.w) * u_half_vp;
  float za = ca.z / ca.w;
  float zb = cb.z / cb.w;
  float r = max(u_half_width, 0.5) + 1.5;
  if (max(sa.x, sb.x) < -u_half_vp.x - r || min(sa.x, sb.x) > u_half_vp.x + r
      || max(sa.y, sb.y) < -u_half_vp.y - r || min(sa.y, sb.y) > u_half_vp.y + r) {
    cull();
    return;
  }
  vec2 d = sb - sa;
  float len = length(d);
  vec2 t_dir = len > 1e-4 ? d / len : vec2(1.0, 0.0);
  vec2 n_dir = vec2(-t_dir.y, t_dir.x);
  bool at_b = (corner & 1) == 1;
  float side = (corner & 2) == 2 ? 1.0 : -1.0;
  // Ground-pinned power-of-2 chevrons (matches 2D Line_program mode 9).
  float k = u_dpr;
  float cl = 3.8 * k;
  float cw = min(2.4 * k, max(0.0, u_half_width - 0.5 * k));
  float ct = 0.80 * k;
  float step_m = u_chevron.x;
  float start = da.x;
  float end_d = db.x;
  float extent = da.y;
  float scale = len / max(end_d - start, 1e-6);
  float first_i = max(1.0, ceil(start / step_m));
  float after_i = min(ceil(end_d / step_m), ceil((extent - 6.0 * k / max(scale, 1e-6)) / step_m));
  if (cw <= 0.5 * k || after_i <= first_i || len < 1e-4 || end_d <= start) {
    cull();
    return;
  }
  float period = step_m * scale;
  float origin = (first_i * step_m - start) * scale - 0.5 * period;
  float margin = cl + ct + 1.0;
  float x = at_b ? (after_i - first_i - 0.5) * period + margin : 0.5 * period - margin;
  float ry = cw + ct + 1.5;
  float along = origin + x;
  vec2 sp = sa + t_dir * along + n_dir * (side * ry);
  float u_frac = clamp(along / len, 0.0, 1.0);
  float z_ndc = mix(za, zb, u_frac) - 0.0008;
  gl_Position = vec4(sp / u_half_vp, max(-0.999, z_ndc), 1.0);
  v_pos = vec2(x, side * ry);
  v_len = period;
  v_arrow = vec4(cl, cw, ct, 0.0);
  v_dash = vec2(mod(first_i, 2.0), u_chevron.y);
}
|}

let fragment_3d_chevron =
  {|#version 300 es
precision mediump float;
in highp vec2 v_pos;
flat in highp float v_len;
flat in mediump vec4 v_arrow;
flat in mediump vec2 v_dash;
uniform mediump vec4 u_colour; // premultiplied
out mediump vec4 o_colour;
void main() {
  float i = floor(v_pos.x / v_len);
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
  if (fract((v_dash.x + i) * 0.5) > 0.25) alpha *= v_dash.y;
  if (alpha <= 0.0) discard;
  o_colour = u_colour * alpha;
}
|}

let get_prog3d t =
  match t.p3d with
  | Some p -> p
  | None ->
      let gl = t.gl in
      let finish_base pend =
        let prog = Gl.finish_program gl pend in
        let persp = Perspective.locs gl prog in
        gl##useProgram prog;
        gl##uniform1i (Gl.uniform gl prog "u_points") 0;
        gl##uniform1i (Gl.uniform gl prog "u_dist") 1;
        {
          prog;
          persp;
          u_width_mask = Gl.uniform gl prog "u_width_mask";
          u_width_shift = Gl.uniform gl prog "u_width_shift";
          u_first = Gl.uniform gl prog "u_first";
          u_centre = Gl.uniform gl prog "u_centre";
          u_scale = Gl.uniform gl prog "u_scale";
          u_half_vp = Gl.uniform gl prog "u_half_vp";
          u_half_width = Gl.uniform gl prog "u_half_width";
          u_colour = Gl.uniform gl prog "u_colour";
        }
      in
      let p0 =
        Gl.start_program gl ~name:"overlay_3d" ~vertex:vertex_3d_stroke
          ~fragment:fragment_3d_stroke
      and p1 =
        Gl.start_program gl ~name:"overlay_3d_chevron" ~vertex:vertex_3d_chevron
          ~fragment:fragment_3d_chevron
      in
      let stroke = finish_base p0 in
      gl##uniform1i (Gl.uniform gl stroke.prog "u_ramp") 4;
      let chevron = finish_base p1 in
      let p =
        {
          vao = gl##createVertexArray;
          stroke;
          u_last = Gl.uniform gl stroke.prog "u_last";
          u_spread = Gl.uniform gl stroke.prog "u_spread";
          u_has_dist = Gl.uniform gl stroke.prog "u_has_dist";
          u_mode = Gl.uniform gl stroke.prog "u_mode";
          chevron;
          u_chevron = Gl.uniform gl chevron.prog "u_chevron";
          u_dpr = Gl.uniform gl chevron.prog "u_dpr";
        }
      in
      t.p3d <- Some p;
      p

let shift_of_pow2 n =
  let rec go k s = if k <= 1 then s else go (k lsr 1) (s + 1) in
  go n 0

(* Power-of-2 ground spacing with smooth odd-chevron crossfade (matches Line_program). *)
let chevron_step ~spacing ~ppu =
  let l = Float.log2 (spacing /. ppu) in
  let level = Float.floor l in
  let f = Float.max 0. (Float.min 1. ((l -. level -. 0.4) /. 0.2)) in
  (Float.pow 2. level, 1. -. (f *. f *. (3. -. (2. *. f))))

let has_content t =
  List.exists
    (fun l ->
      Option.is_some l.select || List.exists (fun b -> b.count > 1) l.batches)
    t.layers

let draw_3d t (cam : Camera.t) ~tilt ~ppu ~w ~h =
  if not (has_content t) then (0, 0)
  else begin
    let gl = t.gl in
    (* [cam] is [v.pictures.(1)] (2x width at dpr/2); recover native screen DPR. *)
    let dpr = 2. *. cam.dpr in
    let px_per_unit = Camera.pixels_per_unit cam in
    let view =
      let x, y = Camera.extent cam (4. *. w /. ppu) (4. *. h /. ppu) in
      {
        min_x = cam.cx -. x;
        min_y = cam.cy -. y;
        max_x = cam.cx +. x;
        max_y = cam.cy +. y;
        px_per_unit;
      }
    in
    let calls = ref 0 and segments = ref 0 and used = ref false in
    let p_ref = ref None in
    let stroke_init = ref false and chevron_init = ref false in
    let active_prog = ref None in
    let ensure_p () =
      match !p_ref with
      | Some p -> p
      | None ->
          let p = get_prog3d t in
          p_ref := Some p;
          used := true;
          gl##bindVertexArray p.vao;
          gl##enable gl##._DEPTH_TEST_;
          gl##depthMask Js._false;
          gl##depthFunc gl##._LEQUAL;
          gl##enable gl##._BLEND;
          gl##blendFunc gl##._ONE gl##._ONE_MINUS_SRC_ALPHA_;
          p
    in
    let use_base (b : prog3d_base) init =
      let need_use =
        match !active_prog with Some cur -> cur != b.prog | None -> true
      in
      if need_use then begin
        gl##useProgram b.prog;
        active_prog := Some b.prog
      end;
      if not !init then begin
        init := true;
        Perspective.set gl b.persp (Some tilt);
        Gl.turned_scale gl b.u_scale ~cos:cam.cos ~sin:cam.sin
          ~sx:(2. *. ppu /. w)
          ~sy:(2. *. ppu /. h);
        gl##uniform2f b.u_centre (Js.float cam.cx) (Js.float cam.cy);
        gl##uniform2f b.u_half_vp (Js.float (w /. 2.)) (Js.float (h /. 2.))
      end
    in
    List.iter
      (fun l ->
        List.iter
          (fun b ->
            if b.count > 1 then begin
              let p = ensure_p () in
              let hw = b.width_px *. dpr /. 2. in
              let r, g, bl, a = Line_program.premultiplied b.colour in
              let bind_common (base : prog3d_base) =
                gl##activeTexture gl##._TEXTURE0;
                gl##bindTexture gl##._TEXTURE_2D_ l.texture;
                gl##uniform1i base.u_width_mask (l.width - 1);
                gl##uniform1i base.u_width_shift (shift_of_pow2 l.width);
                gl##uniform1i base.u_first b.first;
                gl##uniform1f base.u_half_width (Js.float hw);
                gl##uniform4f base.u_colour (Js.float r) (Js.float g)
                  (Js.float bl) (Js.float a)
              in
              let draw_batch () =
                gl##drawArrays gl##._TRIANGLES 0 (6 * (b.count - 1));
                incr calls;
                segments := !segments + b.count - 1
              in
              match b.style with
              | Chevrons spacing ->
                  Option.iter
                    (fun dist_tex ->
                      let first_ch = not !chevron_init in
                      use_base p.chevron chevron_init;
                      if first_ch then gl##uniform1f p.u_dpr (Js.float dpr);
                      bind_common p.chevron;
                      gl##activeTexture gl##._TEXTURE1;
                      gl##bindTexture gl##._TEXTURE_2D_ dist_tex;
                      gl##activeTexture gl##._TEXTURE0;
                      let step_m, odd =
                        chevron_step ~spacing ~ppu:(Float.max px_per_unit 1e-6)
                      in
                      gl##uniform2f p.u_chevron (Js.float step_m) (Js.float odd);
                      draw_batch ())
                    l.distances
              | Ramp when Option.is_some l.ramp && Option.is_some l.distances ->
                  use_base p.stroke stroke_init;
                  bind_common p.stroke;
                  gl##uniform1i p.u_last (b.first + b.count - 2);
                  gl##activeTexture gl##._TEXTURE1;
                  gl##bindTexture gl##._TEXTURE_2D_ (Option.get l.distances);
                  gl##activeTexture gl##._TEXTURE4;
                  gl##bindTexture gl##._TEXTURE_2D_ (Option.get l.ramp);
                  gl##activeTexture gl##._TEXTURE0;
                  gl##uniform1i p.u_has_dist 1;
                  gl##uniform1i p.u_mode 2;
                  gl##uniform1f p.u_spread (Js.float 0.);
                  draw_batch ()
              | Stroke | Ramp ->
                  use_base p.stroke stroke_init;
                  bind_common p.stroke;
                  gl##uniform1i p.u_last (b.first + b.count - 2);
                  gl##uniform1i p.u_has_dist 0;
                  gl##uniform1i p.u_mode 0;
                  gl##uniform1f p.u_spread (Js.float 0.);
                  draw_batch ()
              | Shadow spread ->
                  use_base p.stroke stroke_init;
                  bind_common p.stroke;
                  gl##uniform1i p.u_last (b.first + b.count - 2);
                  gl##uniform1i p.u_has_dist 0;
                  gl##uniform1i p.u_mode 1;
                  gl##uniform1f p.u_spread (Js.float (spread *. dpr));
                  draw_batch ()
            end)
          (match l.select with None -> l.batches | Some f -> f view))
      t.layers;
    if !used then begin
      gl##bindVertexArray_ Js.null;
      gl##depthMask Js._true;
      gl##depthFunc gl##._LESS;
      gl##disable gl##._DEPTH_TEST_;
      gl##activeTexture gl##._TEXTURE0
    end;
    (!calls, !segments)
  end
