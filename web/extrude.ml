open Js_of_ocaml

(* The eye is above the centre of the view, at [eye] CSS pixels: a point at the part
   [u_lift] of the way up is drawn 1 / (1 - lift) times as far from the centre. That is
   the division by w, which also interpolates the depth right along the walls. *)
let eye = 1500.
let from_zoom = 15.5

let common =
  Printf.sprintf
    {|#version 300 es
uniform highp sampler2D u_points;
uniform vec2 u_centre;  // view centre, Mercator metres from the chunk's origin
uniform mat2 u_scale;   // clip units per Mercator metre, turned by the bearing
uniform float u_lift;
vec2 point(int i) { return texelFetch(u_points, ivec2(i & %d, i >> %d), 0).xy; }
// NDC z from 0.99 on the ground to -0.99 at 0.6 of the way to the eye
vec4 placed(vec2 p, float lift) {
  float w = 1.0 - lift;
  return vec4(p, -1.32 + 2.31 * w, w);
}
|}

let roof_vertex ~mask ~shift =
  common mask shift
  ^ {|
void main() { gl_Position = placed(u_scale * (point(gl_VertexID) - u_centre), u_lift); }
|}

let paper = function
  | Some glsl -> glsl
  | None -> "vec4 paper_fill(vec4 colour) { return colour; }\n"

let roof_fragment grain =
  {|#version 300 es
precision highp float;
uniform vec4 u_colour;
out vec4 o_colour;
|}
  ^ paper grain
  ^ {|uniform float u_opacity;
void main() { o_colour = paper_fill(u_colour) * u_opacity; }
|}

let segment =
  {|
uniform vec2 u_half_viewport;  // device pixels
uniform int u_first;
const int corners[6] = int[6](0, 1, 2, 2, 1, 3);
|}

(* Only the walls facing the centre are seen: the others are under their roof. So a
   wall is lit as if it faced the centre, whatever the direction of its ring. *)
let wall_vertex ~mask ~shift =
  common mask shift ^ segment
  ^ {|
out mediump vec2 v_light;  // of the wall, height on it
void main() {
  int seg = u_first + gl_VertexID / 6, corner = corners[gl_VertexID % 6];
  vec2 a = point(seg), b = point(seg + 1);
  v_light = vec2(0.0);
  if (abs(a.x) > 1e29 || abs(b.x) > 1e29) { gl_Position = vec4(2.0, 2.0, 2.0, 1.0); return; }
  a = u_scale * (a - u_centre);
  b = u_scale * (b - u_centre);
  vec2 d = (b - a) * u_half_viewport;
  vec2 n = vec2(-d.y, d.x) / max(length(d), 1e-6);
  if (dot(n, a * u_half_viewport) > 0.0) n = -n;
  bool up = (corner & 2) == 2;
  v_light = vec2(0.5 + 0.5 * dot(n, vec2(-0.65, 0.76)), up ? 1.0 : 0.0);
  gl_Position = placed((corner & 1) == 1 ? b : a, up ? u_lift : 0.0);
  gl_Position.z += 1e-4 * gl_Position.w;  // behind the roofs they carry
}
|}

(* Less of the sky is seen from the foot of a wall. *)
let wall_fragment grain =
  {|#version 300 es
precision highp float;
uniform vec4 u_colour;
uniform vec3 u_shades;  // of the walls in the shade and in the light; more at the foot
in mediump vec2 v_light;
out vec4 o_colour;
|}
  ^ paper grain
  ^ {|void main() {
  float low = 1.0 - v_light.y;
  float shade = mix(u_shades.x, u_shades.y, v_light.x) * (1.0 - u_shades.z * low * low);
  o_colour = paper_fill(vec4(u_colour.rgb * shade, u_colour.a));
}
|}

(* The ground sees less of the sky near a building: a soft shade around its outline,
   whose segments are joined by keeping the darkest. *)
let contact_vertex ~mask ~shift =
  common mask shift ^ segment
  ^ {|
uniform mediump float u_half_width;
out vec2 v_pos;
flat out float v_len;
void main() {
  int seg = u_first + gl_VertexID / 6, corner = corners[gl_VertexID % 6];
  vec2 a = point(seg), b = point(seg + 1);
  v_pos = vec2(0.0);
  v_len = 0.0;
  if (abs(a.x) > 1e29 || abs(b.x) > 1e29) { gl_Position = vec4(2.0, 2.0, 2.0, 1.0); return; }
  vec2 pa = u_scale * (a - u_centre) * u_half_viewport;
  vec2 pb = u_scale * (b - u_centre) * u_half_viewport;
  v_len = length(pb - pa);
  vec2 t = v_len > 1e-6 ? (pb - pa) / v_len : vec2(1.0, 0.0);
  float r = u_half_width;
  v_pos = vec2((corner & 1) == 1 ? v_len + r : -r, (corner & 2) == 2 ? r : -r);
  gl_Position = placed((pa + t * v_pos.x + vec2(-t.y, t.x) * v_pos.y) / u_half_viewport, u_lift);
}
|}

let contact_fragment =
  {|#version 300 es
precision highp float;
uniform vec4 u_colour;
uniform mediump float u_half_width;
in vec2 v_pos;
flat in float v_len;
out vec4 o_colour;
void main() {
  float along = v_pos.x - clamp(v_pos.x, 0.0, v_len);
  float c = max(0.0, 1.0 - length(vec2(along, v_pos.y)) / u_half_width);
  o_colour = u_colour * c * c;
}
|}

(* Around the roofs: also their antialiasing. *)
let edge_vertex ~mask ~shift =
  common mask shift ^ segment
  ^ {|
uniform mediump float u_half_width;
out float v_across;
void main() {
  int seg = u_first + gl_VertexID / 6, corner = corners[gl_VertexID % 6];
  vec2 a = point(seg), b = point(seg + 1);
  v_across = 0.0;
  if (abs(a.x) > 1e29 || abs(b.x) > 1e29) { gl_Position = vec4(2.0, 2.0, 2.0, 1.0); return; }
  float k = 1.0 / (1.0 - u_lift);
  vec2 pa = u_scale * (a - u_centre) * u_half_viewport * k;
  vec2 pb = u_scale * (b - u_centre) * u_half_viewport * k;
  vec2 t = (pb - pa) / max(length(pb - pa), 1e-6);
  float r = u_half_width + 1.0;
  v_across = (corner & 2) == 2 ? r : -r;
  vec2 p = ((corner & 1) == 1 ? pb + t * u_half_width : pa - t * u_half_width)
         + vec2(-t.y, t.x) * v_across;
  gl_Position = placed(p / (u_half_viewport * k), u_lift);
  gl_Position.z -= 1e-4 * gl_Position.w;
}
|}

let edge_fragment =
  {|#version 300 es
precision mediump float;
uniform vec4 u_colour;
uniform mediump float u_half_width;
in highp float v_across;
out vec4 o_colour;
void main() {
  float alpha = clamp(u_half_width + 0.5 - abs(v_across), 0.0, 1.0);
  o_colour = vec4(u_colour.rgb * 0.82, u_colour.a) * (0.7 * alpha);
}
|}

(* The shadow of a wall on the ground: what it sweeps when moved by [u_shift], paler
   further from the building. *)
let shadow_vertex ~mask ~shift =
  common mask shift ^ segment
  ^ {|
uniform vec2 u_shift;  // Mercator metres
out mediump float v_strength;
void main() {
  int seg = u_first + gl_VertexID / 6, corner = corners[gl_VertexID % 6];
  vec2 a = point(seg), b = point(seg + 1);
  v_strength = 0.0;
  if (abs(a.x) > 1e29 || abs(b.x) > 1e29) { gl_Position = vec4(2.0, 2.0, 2.0, 1.0); return; }
  bool far = (corner & 2) == 2;
  v_strength = far ? 0.5 : 1.0;  // [tip]
  gl_Position = placed(u_scale * (((corner & 1) == 1 ? b : a) + (far ? u_shift : vec2(0.0)) - u_centre), u_lift);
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
uniform mediump vec4 u_colour;
uniform vec2 u_step;
in vec2 v_at;
out mediump vec4 o_colour;
void main() {
  mediump float c = 0.25 * (texture(u_cov, v_at + u_step).r + texture(u_cov, v_at - u_step).r
    + texture(u_cov, v_at + vec2(u_step.x, -u_step.y)).r
    + texture(u_cov, v_at + vec2(-u_step.x, u_step.y)).r);
  if (c <= 0.0) discard;
  o_colour = u_colour * c;
}
|}

type part = Contact | Shadow | Roofs | Walls | Edges

type prog = {
  p : WebGL.program Js.t;
  centre : [ `vec2 ] WebGL.uniformLocation Js.t;
  scale : [ `mat2 ] WebGL.uniformLocation Js.t;
  lift : Js.number_t WebGL.uniformLocation Js.t;
  colour : [ `vec4 ] WebGL.uniformLocation Js.t;
}

type outline = {
  prog : prog;
  first : int WebGL.uniformLocation Js.t;
  half_viewport : [ `vec2 ] WebGL.uniformLocation Js.t;
}

type target = {
  fbo : WebGL.framebuffer Js.t;
  tex : WebGL.texture Js.t;
  tw : int;
  th : int;
}

type t = {
  gl : Gl.ctx;
  mutable target : target option;
  roofs : prog;
  walls : outline;
  edges : outline;
  contact : outline;
  shadow : outline;
  shift : [ `vec2 ] WebGL.uniformLocation Js.t;
  opacity : Js.number_t WebGL.uniformLocation Js.t;
  shade : WebGL.program Js.t;
  shade_colour : [ `vec4 ] WebGL.uniformLocation Js.t;
  shade_step : [ `vec2 ] WebGL.uniformLocation Js.t;
  half_width : Js.number_t WebGL.uniformLocation Js.t;
  reach : Js.number_t WebGL.uniformLocation Js.t;
  shades : [ `vec3 ] WebGL.uniformLocation Js.t;
}

let create gl ~width ~grain =
  let mask = width - 1 and shift = Line_program.width_shift width in
  let prog name vertex fragment =
    let p = Gl.program gl ~name ~vertex:(vertex ~mask ~shift) ~fragment in
    gl##useProgram p;
    gl##uniform1i (Gl.uniform gl p "u_points") 0;
    {
      p;
      centre = Gl.uniform gl p "u_centre";
      scale = Gl.uniform gl p "u_scale";
      lift = Gl.uniform gl p "u_lift";
      colour = Gl.uniform gl p "u_colour";
    }
  in
  let outline prog =
    {
      prog;
      first = Gl.uniform gl prog.p "u_first";
      half_viewport = Gl.uniform gl prog.p "u_half_viewport";
    }
  in
  let edges = prog "roof edges" edge_vertex edge_fragment in
  let shadow = prog "shadows of buildings" shadow_vertex shadow_fragment in
  let shade =
    Gl.program gl ~name:"shade of buildings" ~vertex:shade_vertex
      ~fragment:shade_fragment
  in
  gl##useProgram shade;
  gl##uniform1i (Gl.uniform gl shade "u_cov") 0;
  let roofs = prog "roofs" roof_vertex (roof_fragment grain) in
  let contact = prog "foot of buildings" contact_vertex contact_fragment in
  let walls = prog "walls" wall_vertex (wall_fragment grain) in
  {
    gl;
    target = None;
    roofs;
    walls = outline walls;
    edges = outline edges;
    contact = outline contact;
    shadow =
      {
        prog = shadow;
        first = Gl.uniform gl shadow.p "u_first";
        half_viewport = Gl.uniform gl edges.p "u_half_viewport";
      };
    shift = Gl.uniform gl shadow.p "u_shift";
    opacity = Gl.uniform gl roofs.p "u_opacity";
    shade;
    shade_colour = Gl.uniform gl shade "u_colour";
    shade_step = Gl.uniform gl shade "u_step";
    reach = Gl.uniform gl contact.p "u_half_width";
    shades = Gl.uniform gl walls.p "u_shades";
    half_width = Gl.uniform gl edges.p "u_half_width";
  }

let metres ~cls ~level =
  if level > 0 then [| 0.; 3.; 7.; 13.; 19.; 27.; 38.; 60. |].(min level 7)
  else
    match cls with "building_light" -> 3. | "building_major" -> 12. | _ -> 7.

let grown ~zoom = Float.max 0. (Float.min 1. ((zoom -. from_zoom) /. 0.7))

(* From this zoom on, they lean no more: a roof would hide what is around it. *)
let still_zoom = 18.

let lift ~metres ~px_per_metre ~dpr ~zoom =
  let px_per_metre =
    px_per_metre *. Float.pow 2. (Float.min 0. (still_zoom -. zoom))
  in
  Float.min 0.6 (grown ~zoom *. metres *. px_per_metre /. (eye *. dpr))

let prog t = function
  | Contact -> t.contact.prog
  | Shadow -> t.shadow.prog
  | Roofs -> t.roofs
  | Walls -> t.walls.prog
  | Edges -> t.edges.prog

let program t part = (prog t part).p

let use t part ~(cam : Camera.t) ~ppu ~w ~h =
  let gl = t.gl and p = prog t part in
  gl##useProgram p.p;
  Gl.turned_scale gl p.scale ~cos:cam.cos ~sin:cam.sin
    ~sx:(2. *. ppu /. w)
    ~sy:(2. *. ppu /. h);
  let viewport o =
    gl##uniform2f o.half_viewport (Js.float (w /. 2.)) (Js.float (h /. 2.))
  in
  match part with
  | Roofs -> gl##uniform1f t.opacity (Js.float (grown ~zoom:cam.zoom))
  | Shadow -> ()
  | Contact -> viewport t.contact
  | Walls -> viewport t.walls
  | Edges ->
      viewport t.edges;
      gl##uniform1f t.half_width (Js.float (0.5 *. cam.dpr))

let set_colour t part colour ~lift =
  let p = prog t part in
  Line_program.set_colour t.gl p.colour colour;
  t.gl##uniform1f p.lift (Js.float lift)

(* The higher they are, the more the walls differ from the roof, that a tower keeps its
   shape; low ones stay light. *)
let set_walls t ~dark ~metres =
  let k = Float.max 0. (Float.min 1. ((metres -. 10.) /. 35.)) in
  let mix a b = Js.float (a +. (k *. (b -. a))) in
  if dark then
    t.gl##uniform3f t.shades (mix 0.8 0.62) (mix 1.5 1.8) (mix 0.2 0.35)
  else t.gl##uniform3f t.shades (mix 0.8 0.56) (mix 0.98 0.88) (mix 0.2 0.3)

(* Paler than the shade at the foot of the walls. *)
let shadow_strength ~zoom = 0.85 *. grown ~zoom

let shadow_px ~metres ~px_per_metre ~dpr =
  Float.min (36. *. dpr) (0.6 *. metres *. px_per_metre)

let set_shadow t ~zoom (x, y) =
  let c = shadow_strength ~zoom in
  Line_program.set_colour t.gl t.shadow.prog.colour
    { r = 1.; g = 1.; b = 1.; a = c };
  t.gl##uniform1f t.shadow.prog.lift (Js.float 0.);
  t.gl##uniform2f t.shift (Js.float x) (Js.float y)

let set_shadow_end t ~zoom =
  let c = tip *. shadow_strength ~zoom in
  Line_program.set_colour t.gl t.roofs.colour { r = c; g = c; b = c; a = 1. };
  t.gl##uniform1f t.opacity (Js.float 1.);
  t.gl##uniform1f t.roofs.lift (Js.float 0.)

let target t ~w ~h =
  let tw = max 1 ((w + 1) / 2) and th = max 1 ((h + 1) / 2) in
  match t.target with
  | Some g when g.tw = tw && g.th = th -> g
  | old ->
      let gl = t.gl in
      let fbo =
        match old with
        | Some g ->
            gl##deleteTexture g.tex;
            g.fbo
        | None -> gl##createFramebuffer
      in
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
      t.target <- Some g;
      g

let draw_shade t ~w ~h ~blend_max ~dark f =
  let gl = t.gl in
  let g = target t ~w ~h in
  gl##bindFramebuffer gl##._FRAMEBUFFER g.fbo;
  gl##viewport 0 0 g.tw g.th;
  gl##clearColor (Js.float 0.) (Js.float 0.) (Js.float 0.) (Js.float 0.);
  gl##clear gl##._COLOR_BUFFER_BIT_;
  gl##blendEquation blend_max;
  f ();
  gl##bindFramebuffer_ gl##._FRAMEBUFFER Js.null;
  gl##viewport 0 0 w h;
  gl##blendEquation gl##._FUNC_ADD_;
  gl##useProgram t.shade;
  gl##bindTexture gl##._TEXTURE_2D_ g.tex;
  gl##uniform2f t.shade_step
    (Js.float (0.75 /. float g.tw))
    (Js.float (0.75 /. float g.th));
  Line_program.set_colour gl t.shade_colour
    (if dark then { r = 0.; g = 0.; b = 0.02; a = 0.55 }
     else { r = 0.20; g = 0.15; b = 0.12; a = 0.34 });
  gl##drawArrays gl##._TRIANGLES 0 3

let set_contact t ~metres ~px_per_metre ~dpr ~zoom =
  let c = grown ~zoom *. Float.min 1. (0.45 +. (metres /. 35.)) in
  Line_program.set_colour t.gl t.contact.prog.colour
    { r = 1.; g = 1.; b = 1.; a = c };
  t.gl##uniform1f t.contact.prog.lift (Js.float 0.);
  let reach =
    Float.min (18. *. dpr)
      (px_per_metre *. (1.5 +. (0.25 *. Float.min metres 20.)))
  in
  t.gl##uniform1f t.reach (Js.float reach)

let set_chunk t part ~texture x y =
  t.gl##bindTexture t.gl##._TEXTURE_2D_ texture;
  t.gl##uniform2f (prog t part).centre (Js.float x) (Js.float y)

let draw_outlines t part ~first ~count =
  let draw o =
    t.gl##uniform1i o.first first;
    t.gl##drawArrays t.gl##._TRIANGLES 0 (6 * (count - 1))
  in
  match part with
  | Roofs -> ()
  | Contact -> draw t.contact
  | Shadow -> draw t.shadow
  | Walls -> draw t.walls
  | Edges -> draw t.edges
