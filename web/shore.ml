open Js_of_ocaml

(* The water's edge: the water polygons drawn as a mask at a fraction of the resolution,
   then blurred. On a straight shore the mask is at a half, and tends to 1 away from it:
   a soft distance to the shore. *)

let quad =
  {|#version 300 es
void main() {
  gl_Position = vec4(gl_VertexID == 1 ? 3.0 : -1.0, gl_VertexID == 2 ? 3.0 : -1.0, 0.0, 1.0);
}
|}

let blur =
  {|#version 300 es
precision highp float;
uniform mediump sampler2D u_tex;
uniform vec2 u_step;     // a texel along the pass
uniform vec2 u_tap[6];   // offset (texels), weight; the first in the middle
uniform vec2 u_texel;
out vec4 o_colour;
void main() {
  vec2 p = gl_FragCoord.xy * u_texel;
  float s = texture(u_tex, p).r * u_tap[0].y;
  for (int i = 1; i < 6; i++) {
    vec2 d = u_step * u_tap[i].x;
    s += (texture(u_tex, p + d).r + texture(u_tex, p - d).r) * u_tap[i].y;
  }
  o_colour = vec4(s);
}
|}

(* The strength of the shade: strongest at the shore, none far from it, and weak where
   there is no open water around: a river would be dark from bank to bank. *)
let shade =
  {|#version 300 es
precision highp float;
uniform mediump sampler2D u_tex;
uniform vec2 u_reach;    // two standard deviations of the blur
uniform vec2 u_texel;
out vec4 o_colour;
float at(vec2 p) { return texture(u_tex, p).r; }
void main() {
  vec2 p = gl_FragCoord.xy * u_texel;
  float here = at(p), open = here;
  vec2 x = vec2(u_reach.x, 0.0), y = vec2(0.0, u_reach.y), d = 0.7071 * u_reach;
  open = max(open, max(max(at(p + x), at(p - x)), max(at(p + y), at(p - y))));
  open = max(open, max(max(at(p + d), at(p - d)),
                       max(at(p + vec2(d.x, -d.y)), at(p + vec2(-d.x, d.y)))));
  float s = 1.0 - clamp(2.0 * here - 1.0, 0.0, 1.0);
  o_colour = vec4(s * s * mix(0.25, 1.0, smoothstep(0.6, 0.95, open)));
}
|}

let tint =
  {|#version 300 es
precision highp float;
uniform mediump sampler2D u_shore;
uniform vec4 u_map;       // device pixels to the texture: scale, offset
uniform vec4 u_colour;    // premultiplied
out vec4 o_colour;
void main() {
  o_colour = u_colour * texture(u_shore, gl_FragCoord.xy * u_map.xy + u_map.zw).r;
}
|}

type target = {
  w : int;
  h : int;
  ms : WebGL.framebuffer Js.t;
  a : WebGL.framebuffer Js.t;
  ta : WebGL.texture Js.t;
  b : WebGL.framebuffer Js.t;
  tb : WebGL.texture Js.t;
}

type t = {
  gl : Gl.ctx;
  blur : WebGL.program Js.t;
  u_step : [ `vec2 ] WebGL.uniformLocation Js.t;
  u_texel : [ `vec2 ] WebGL.uniformLocation Js.t;
  u_tap : [ `vec2 ] WebGL.uniformLocation Js.t;
  shade : WebGL.program Js.t;
  s_reach : [ `vec2 ] WebGL.uniformLocation Js.t;
  s_texel : [ `vec2 ] WebGL.uniformLocation Js.t;
  mutable target : target option;
}

let create gl =
  let p = Gl.program gl ~name:"shore blur" ~vertex:quad ~fragment:blur in
  gl##useProgram p;
  gl##uniform1i (Gl.uniform gl p "u_tex") 0;
  let q = Gl.program gl ~name:"shore shade" ~vertex:quad ~fragment:shade in
  gl##useProgram q;
  gl##uniform1i (Gl.uniform gl q "u_tex") 0;
  {
    gl;
    blur = p;
    u_step = Gl.uniform gl p "u_step";
    u_texel = Gl.uniform gl p "u_texel";
    u_tap = Gl.uniform gl p "u_tap[0]";
    shade = q;
    s_reach = Gl.uniform gl q "u_reach";
    s_texel = Gl.uniform gl q "u_texel";
    target = None;
  }

let inj = Js.Unsafe.inject

let texture_target (gl : Gl.ctx) w h =
  let tex = gl##createTexture and fbo = gl##createFramebuffer in
  gl##activeTexture gl##._TEXTURE0;
  gl##bindTexture gl##._TEXTURE_2D_ tex;
  let p k v = gl##texParameteri gl##._TEXTURE_2D_ k v in
  p gl##._TEXTURE_MIN_FILTER_ gl##._LINEAR;
  p gl##._TEXTURE_MAG_FILTER_ gl##._LINEAR;
  p gl##._TEXTURE_WRAP_S_ gl##._CLAMP_TO_EDGE_;
  p gl##._TEXTURE_WRAP_T_ gl##._CLAMP_TO_EDGE_;
  gl##texStorage2D gl##._TEXTURE_2D_ 1 gl##._R8_ w h;
  gl##bindFramebuffer gl##._FRAMEBUFFER fbo;
  gl##framebufferTexture2D gl##._FRAMEBUFFER gl##._COLOR_ATTACHMENT0_
    gl##._TEXTURE_2D_ tex 0;
  (fbo, tex)

let target t w h =
  match t.target with
  | Some g when g.w = w && g.h = h -> g
  | prev ->
      let gl = t.gl in
      Option.iter
        (fun g ->
          List.iter (fun x -> gl##deleteTexture x) [ g.ta; g.tb ];
          List.iter (fun x -> gl##deleteFramebuffer x) [ g.ms; g.a; g.b ])
        prev;
      let a, ta = texture_target gl w h in
      let b, tb = texture_target gl w h in
      let ms = gl##createFramebuffer in
      let rb = Js.Unsafe.meth_call gl "createRenderbuffer" [||] in
      let rbt = inj (Js.Unsafe.get gl "RENDERBUFFER") in
      ignore (Js.Unsafe.meth_call gl "bindRenderbuffer" [| rbt; rb |]);
      ignore
        (Js.Unsafe.meth_call gl "renderbufferStorageMultisample"
           [| rbt; inj 4; inj gl##._R8_; inj w; inj h |]);
      gl##bindFramebuffer gl##._FRAMEBUFFER ms;
      ignore
        (Js.Unsafe.meth_call gl "framebufferRenderbuffer"
           [| inj gl##._FRAMEBUFFER; inj gl##._COLOR_ATTACHMENT0_; rbt; rb |]);
      (* Freed with the framebuffer it is attached to. *)
      let g = { w; h; ms; a; ta; b; tb } in
      t.target <- Some g;
      g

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
  let gl = t.gl in
  let mw, mh = size ~w ~h ~dpr in
  let g = target t mw mh in
  gl##bindFramebuffer gl##._FRAMEBUFFER g.ms;
  gl##viewport 0 0 mw mh;
  gl##clearColor (Js.float 0.) (Js.float 0.) (Js.float 0.) (Js.float 0.);
  gl##clear gl##._COLOR_BUFFER_BIT_

(* A Gaussian, its taps two by two between texels. *)
let taps sigma =
  let g i = Float.exp (-.float (i * i) /. (2. *. sigma *. sigma)) in
  let total = ref (g 0) in
  for i = 1 to 10 do
    total := !total +. (2. *. g i)
  done;
  let a = Array.make 12 0. in
  a.(1) <- g 0 /. !total;
  for k = 1 to 5 do
    let i = (2 * k) - 1 in
    let s = g i +. g (i + 1) in
    a.(2 * k) <- float i +. (g (i + 1) /. s);
    a.((2 * k) + 1) <- s /. !total
  done;
  a

let end_mask t ~sigma ~dpr ~bw ~bh =
  let gl = t.gl in
  let g = Option.get t.target in
  let rf = inj (Js.Unsafe.get gl "READ_FRAMEBUFFER")
  and df = inj (Js.Unsafe.get gl "DRAW_FRAMEBUFFER") in
  let bind k f = ignore (Js.Unsafe.meth_call gl "bindFramebuffer" [| k; f |]) in
  bind rf (inj g.ms);
  bind df (inj g.a);
  ignore
    (Js.Unsafe.meth_call gl "blitFramebuffer"
       [|
         inj 0;
         inj 0;
         inj g.w;
         inj g.h;
         inj 0;
         inj 0;
         inj g.w;
         inj g.h;
         inj gl##._COLOR_BUFFER_BIT_;
         inj gl##._NEAREST;
       |]);
  ignore
    (Js.Unsafe.meth_call gl "invalidateFramebuffer"
       [| rf; inj (Js.array [| gl##._COLOR_ATTACHMENT0_ |]) |]);
  gl##disable gl##._BLEND;
  gl##useProgram t.blur;
  gl##activeTexture gl##._TEXTURE0;
  gl##uniform2f t.u_texel
    (Js.float (1. /. float g.w))
    (Js.float (1. /. float g.h));
  let sigma = sigma *. dpr /. factor ~dpr in
  let a = taps sigma in
  ignore
    (Js.Unsafe.meth_call gl "uniform2fv"
       [| inj t.u_tap; inj (Js.array (Array.map Js.float a)) |]);
  let pass src dst x y =
    gl##bindFramebuffer gl##._FRAMEBUFFER dst;
    gl##bindTexture gl##._TEXTURE_2D_ src;
    gl##uniform2f t.u_step (Js.float x) (Js.float y);
    gl##drawArrays gl##._TRIANGLES 0 3
  in
  pass g.ta g.b (1. /. float g.w) 0.;
  pass g.tb g.a 0. (1. /. float g.h);
  (* Its strength, from [ta] to [tb]. *)
  gl##useProgram t.shade;
  gl##uniform2f t.s_texel
    (Js.float (1. /. float g.w))
    (Js.float (1. /. float g.h));
  gl##uniform2f t.s_reach
    (Js.float (2. *. sigma /. float g.w))
    (Js.float (2. *. sigma /. float g.h));
  gl##bindFramebuffer gl##._FRAMEBUFFER g.b;
  gl##bindTexture gl##._TEXTURE_2D_ g.ta;
  gl##drawArrays gl##._TRIANGLES 0 3;
  gl##enable gl##._BLEND;
  gl##bindFramebuffer_ gl##._FRAMEBUFFER Js.null;
  gl##activeTexture gl##._TEXTURE3;
  gl##bindTexture gl##._TEXTURE_2D_ g.tb;
  gl##activeTexture gl##._TEXTURE0;
  gl##viewport 0 0 bw bh

(* From the device pixels of the view to the texture (scale, offset): both have the
   centre of the view in their middle. *)
let mapping ~w ~h ~dpr =
  let mw, mh = size ~w ~h ~dpr in
  let f = factor ~dpr in
  let sx = 1. /. (f *. float mw) and sy = 1. /. (f *. float mh) in
  (sx, sy, 0.5 -. (0.5 *. w *. sx), 0.5 -. (0.5 *. h *. sy))
