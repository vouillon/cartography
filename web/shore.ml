open Js_of_ocaml

(* The water's edge: the water polygons drawn as a mask at a fraction of the resolution,
   then blurred. On a straight shore the mask is at a half, and tends to 1 away from it:
   a soft distance to the shore. *)

(* The strength of the shade: strongest at the shore, none far from it, and weak where
   there is no open water around: a river would be dark from bank to bank. *)
let shade =
  {|#version 300 es
precision mediump float;
uniform mediump sampler2D u_tex;
uniform highp vec2 u_reach;    // two standard deviations of the blur
uniform highp vec2 u_texel;
out vec4 o_colour;
float at(highp vec2 p) { return texture(u_tex, p).r; }
void main() {
  highp vec2 p = gl_FragCoord.xy * u_texel;
  float here = at(p);
  if (here >= 1.0) { o_colour = vec4(0.0); return; }
  float open = here;
  highp vec2 x = vec2(u_reach.x, 0.0), y = vec2(0.0, u_reach.y), d = 0.7071 * u_reach;
  open = max(open, max(max(at(p + x), at(p - x)), max(at(p + y), at(p - y))));
  open = max(open, max(max(at(p + d), at(p - d)),
                       max(at(p + vec2(d.x, -d.y)), at(p + vec2(-d.x, d.y)))));
  float s = 1.0 - clamp(2.0 * here - 1.0, 0.0, 1.0);
  o_colour = vec4(s * s * mix(0.25, 1.0, smoothstep(0.6, 0.95, open)));
}
|}

let tint =
  {|#version 300 es
precision mediump float;
uniform mediump sampler2D u_shore;
uniform highp vec4 u_map;       // device pixels to the texture: scale, offset
uniform mediump vec4 u_colour;  // premultiplied
out vec4 o_colour;
void main() {
  o_colour = u_colour * texture(u_shore, gl_FragCoord.xy * u_map.xy + u_map.zw).r;
}
|}

type t = {
  gl : Gl.ctx;
  blur : Blur.t;
  shade : WebGL.program Js.t;
  s_reach : [ `vec2 ] WebGL.uniformLocation Js.t;
  s_texel : [ `vec2 ] WebGL.uniformLocation Js.t;
}

type pending = Gl.pending_program

let start gl =
  Gl.start_program gl ~name:"shore shade" ~vertex:Blur.quad ~fragment:shade

let finish gl pend =
  let q = Gl.finish_program gl pend in
  gl##useProgram q;
  gl##uniform1i (Gl.uniform gl q "u_tex") 0;
  {
    gl;
    blur = Blur.create gl ~name:"shore blur";
    shade = q;
    s_reach = Gl.uniform gl q "u_reach";
    s_texel = Gl.uniform gl q "u_texel";
  }

let create gl = finish gl (start gl)

(* The size of the mask, a texel for [factor] device pixels, no larger than the view: what
   is beyond may not be loaded, and would look like land. The blur repeats its border
   instead. *)
let factor ~dpr = Float.max 2. (Float.round (1.5 *. dpr))

let size ~w ~h ~dpr =
  let f = factor ~dpr in
  let n x = max 1 (int_of_float (x /. f)) in
  (n w, n h)

let extent ~w ~h ~dpr =
  let mw, mh = size ~w ~h ~dpr in
  (float mw *. factor ~dpr, float mh *. factor ~dpr)

let begin_mask t ~w ~h ~dpr =
  let mw, mh = size ~w ~h ~dpr in
  Blur.start t.blur ~w:mw ~h:mh

let end_mask t ~w ~h ~sigma ~dpr ~bw ~bh =
  let gl = t.gl in
  let sigma = sigma *. dpr /. factor ~dpr in
  let mw, mh = size ~w ~h ~dpr in
  let blurred = Blur.finish t.blur ~sigma in
  let into, strength = Blur.spare t.blur in
  gl##useProgram t.shade;
  gl##uniform2f t.s_texel
    (Js.float (1. /. float mw))
    (Js.float (1. /. float mh));
  gl##uniform2f t.s_reach
    (Js.float (2. *. sigma /. float mw))
    (Js.float (2. *. sigma /. float mh));
  gl##bindFramebuffer gl##._FRAMEBUFFER into;
  gl##bindTexture gl##._TEXTURE_2D_ blurred;
  gl##drawArrays gl##._TRIANGLES 0 3;
  gl##enable gl##._BLEND;
  gl##bindFramebuffer_ gl##._FRAMEBUFFER Js.null;
  gl##activeTexture gl##._TEXTURE3;
  gl##bindTexture gl##._TEXTURE_2D_ strength;
  gl##activeTexture gl##._TEXTURE0;
  gl##viewport 0 0 bw bh

let bind t =
  let gl = t.gl in
  let _, strength = Blur.spare t.blur in
  gl##activeTexture gl##._TEXTURE3;
  gl##bindTexture gl##._TEXTURE_2D_ strength;
  gl##activeTexture gl##._TEXTURE0

(* From the device pixels of the view to the texture (scale, offset): both have the
   centre of the view in their middle. *)
let mapping ~w ~h ~dpr =
  let mw, mh = size ~w ~h ~dpr in
  let f = factor ~dpr in
  let sx = 1. /. (f *. float mw) and sy = 1. /. (f *. float mh) in
  (sx, sy, 0.5 -. (0.5 *. w *. sx), 0.5 -. (0.5 *. h *. sy))
