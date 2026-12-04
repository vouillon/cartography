open Js_of_ocaml

(* Vertex pulling: no vertex attribute. Vertex k of a batch belongs to segment
   u_first + k / 6, whose endpoints are points read from a texture (u_points, RG32F,
   u_width texels per row); k % 6 is one of the 6 corners of the two triangles of its
   quad. *)
let vertex =
  {|#version 300 es
uniform highp sampler2D u_points;
uniform int u_width;
uniform int u_first;
uniform vec2 u_centre;         // view centre, in the coordinates of the points
uniform float u_ppu;           // device pixels per Mercator metre
uniform vec2 u_half_viewport;  // half the drawing buffer, device pixels
uniform float u_half_width;    // device pixels
uniform int u_butt;            // 1: butt caps at the ends of polylines (not at joins)
out vec2 v_pos;                // position in the segment frame: along, across (pixels)
flat out float v_len;
flat out vec2 v_butt;          // the segment's start, end, is a butt end
const int corners[6] = int[6](0, 1, 2, 2, 1, 3);
vec2 point(int i) { return texelFetch(u_points, ivec2(i % u_width, i / u_width), 0).xy; }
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
    return;
  }
  bool butt_a = u_butt == 1 && (seg == 0 || abs(point(seg - 1).x) > 1e29);
  bool butt_b = u_butt == 1 && abs(point(seg + 2).x) > 1e29;
  vec2 pa = (a - u_centre) * u_ppu;
  vec2 pb = (b - u_centre) * u_ppu;
  vec2 d = pb - pa;
  float len = length(d);
  vec2 t = len > 1e-6 ? d / len : vec2(1.0, 0.0);
  vec2 n = vec2(-t.y, t.x);
  float r = u_half_width + 1.0;
  bool at_b = (corner & 1) == 1;
  float side = (corner & 2) == 2 ? 1.0 : -1.0;
  float ea = butt_a ? 0.0 : r, eb = butt_b ? 0.0 : r;
  vec2 p = (at_b ? pb + t * eb : pa - t * ea) + n * (side * r);
  v_pos = vec2(at_b ? len + eb : -ea, side * r);
  v_len = len;
  v_butt = vec2(butt_a ? 1.0 : 0.0, butt_b ? 1.0 : 0.0);
  gl_Position = vec4(p / u_half_viewport, 0.0, 1.0);
}
|}

(* Mode 0: the capsule. Mode 1: one-way arrows inside the segment's quad (the road's
   half width), pointing from its first point to its second: a shaft and a head,
   antialiased by their distance, 8 to 12 CSS pixels long whatever the road's width
   (wide roads with big arrows looked clumsy). [u_arrow] is (spacing, device pixels per
   CSS pixel). A segment gets one arrow per spacing, evenly spaced, and none when
   shorter than 0.4 spacing: a segment knows nothing of its neighbours, so a curve of
   short segments with an arrow each would bristle with them. *)
let fragment =
  {|#version 300 es
precision highp float;
in vec2 v_pos;
flat in float v_len;
flat in vec2 v_butt;
uniform vec4 u_colour;  // premultiplied
uniform float u_half_width;
uniform int u_mode;
uniform vec2 u_arrow;
out vec4 o_colour;
void main() {
  if (u_mode == 1) {
    float hw = u_half_width;
    float k = u_arrow.y;
    float L = clamp(1.6 * hw, 8.0 * k, 12.0 * k);
    if (v_len < max(L + 4.0 * k, 0.4 * u_arrow.x) || v_pos.x < 0.0 || v_pos.x > v_len) discard;
    float n = max(1.0, floor(v_len / u_arrow.x));
    float step = v_len / n;
    float u = v_pos.x - (floor(v_pos.x / step) + 0.5) * step;
    float v = abs(v_pos.y);
    float hl = 0.45 * L, hh = min(0.8 * hw, 0.38 * L), sh = max(0.6 * k, 0.13 * hw);
    float tip = 0.5 * L, u0 = tip - hl;
    float d_tri = max(u0 - u, (v * hl - (tip - u) * hh) / length(vec2(hh, hl)));
    float d_shaft = max(v - sh, max(-tip - u, u - u0 - 0.5));
    float alpha = clamp(0.5 - min(d_tri, d_shaft), 0.0, 1.0);
    if (alpha <= 0.0) discard;
    o_colour = u_colour * alpha;
    return;
  }
  if ((v_butt.x > 0.5 && v_pos.x < 0.0) || (v_butt.y > 0.5 && v_pos.x > v_len)) discard;
  float d = length(vec2(v_pos.x - clamp(v_pos.x, 0.0, v_len), v_pos.y));
  float alpha = clamp(u_half_width + 0.5 - d, 0.0, 1.0);
  if (alpha <= 0.0) discard;
  o_colour = u_colour * alpha;
}
|}

type t = {
  gl : Gl.ctx;
  program : WebGL.program Js.t;
  points : int WebGL.uniformLocation Js.t;
  width : int WebGL.uniformLocation Js.t;
  first : int WebGL.uniformLocation Js.t;
  centre : [ `vec2 ] WebGL.uniformLocation Js.t;
  ppu : Js.number_t WebGL.uniformLocation Js.t;
  half_viewport : [ `vec2 ] WebGL.uniformLocation Js.t;
  half_width : Js.number_t WebGL.uniformLocation Js.t;
  butt : int WebGL.uniformLocation Js.t;
  mode : int WebGL.uniformLocation Js.t;
  arrow : [ `vec2 ] WebGL.uniformLocation Js.t;
  colour : [ `vec4 ] WebGL.uniformLocation Js.t;
  vao : WebGL2.vertexArrayObject Js.t;
}

let create (gl : Gl.ctx) =
  let p = Gl.program gl ~name:"line" ~vertex ~fragment in
  {
    gl;
    program = p;
    points = Gl.uniform gl p "u_points";
    width = Gl.uniform gl p "u_width";
    first = Gl.uniform gl p "u_first";
    centre = Gl.uniform gl p "u_centre";
    ppu = Gl.uniform gl p "u_ppu";
    half_viewport = Gl.uniform gl p "u_half_viewport";
    half_width = Gl.uniform gl p "u_half_width";
    butt = Gl.uniform gl p "u_butt";
    mode = Gl.uniform gl p "u_mode";
    arrow = Gl.uniform gl p "u_arrow";
    colour = Gl.uniform gl p "u_colour";
    vao = gl##createVertexArray;
  }

let premultiplied (c : Map_format.Map_pack.colour) = (c.r *. c.a, c.g *. c.a, c.b *. c.a, c.a)

let set_colour (gl : Gl.ctx) loc c =
  let r, g, b, a = premultiplied c in
  gl##uniform4f loc (Js.float r) (Js.float g) (Js.float b) (Js.float a)

let use t ~ppu ~w ~h =
  let gl = t.gl in
  gl##useProgram t.program;
  gl##bindVertexArray t.vao;
  gl##activeTexture gl##._TEXTURE0;
  gl##uniform1i t.points 0;
  gl##uniform1f t.ppu (Js.float ppu);
  gl##uniform2f t.half_viewport (Js.float (w /. 2.)) (Js.float (h /. 2.))

let bind_points t ~texture ~width =
  let gl = t.gl in
  gl##bindTexture gl##._TEXTURE_2D_ texture;
  gl##uniform1i t.width width

let set_centre t x y = t.gl##uniform2f t.centre (Js.float x) (Js.float y)

let draw ?(butt = false) ?arrows t ~first ~count ~colour ~half_width =
  let gl = t.gl in
  set_colour gl t.colour colour;
  gl##uniform1i t.butt (if butt then 1 else 0);
  (match arrows with
  | Some (spacing, dpr) ->
      gl##uniform1i t.mode 1;
      gl##uniform2f t.arrow (Js.float spacing) (Js.float dpr)
  | None -> gl##uniform1i t.mode 0);
  gl##uniform1f t.half_width (Js.float half_width);
  gl##uniform1i t.first first;
  gl##drawArrays gl##._TRIANGLES 0 (6 * (count - 1))

(* ---- Points textures ---- *)

let max_width (gl : Gl.ctx) = min 4096 (gl##getParameter gl##._MAX_TEXTURE_SIZE_)

let storage (gl : Gl.ctx) ~width ~capacity =
  let rows = max 1 ((capacity + width - 1) / width) in
  let tex = gl##createTexture in
  gl##bindTexture gl##._TEXTURE_2D_ tex;
  gl##texStorage2D gl##._TEXTURE_2D_ 1 gl##._RG32F_ width rows;
  List.iter
    (fun (p, v) -> gl##texParameteri gl##._TEXTURE_2D_ p v)
    [ (gl##._TEXTURE_MIN_FILTER_, gl##._NEAREST); (gl##._TEXTURE_MAG_FILTER_, gl##._NEAREST) ];
  tex

let upload (gl : Gl.ctx) ~width view n =
  (* FLOAT as a texel type: missing from the binding's pixelType constants. *)
  let float_texels : WebGL.pixelType = Js.Unsafe.get gl (Js.string "FLOAT") in
  let full = n / width in
  if full > 0 then gl##texSubImage2D_withOffset gl##._TEXTURE_2D_ 0 0 0 width full gl##._RG_ float_texels view 0;
  if n mod width > 0 then
    gl##texSubImage2D_withOffset gl##._TEXTURE_2D_ 0 0 full (n mod width) 1 gl##._RG_ float_texels view (2 * full * width)

let texture (gl : Gl.ctx) ~width (xy : Map_format.Map_pack.float32s) =
  let n = Bigarray.Array1.dim xy / 2 in
  let tex = storage gl ~width ~capacity:n in
  upload gl ~width (Gl.typed_array Typed_array.Float32 xy) n;
  tex

let texture_bytes ~width ~points = 8 * width * max 1 ((points + width - 1) / width)
