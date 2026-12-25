open Js_of_ocaml

let quad =
  {|#version 300 es
void main() {
  gl_Position = vec4(gl_VertexID == 1 ? 3.0 : -1.0, gl_VertexID == 2 ? 3.0 : -1.0, 0.0, 1.0);
}
|}

let fragment =
  {|#version 300 es
precision highp float;
uniform mediump sampler2D u_tex;
uniform vec2 u_step;     // a texel along the pass
uniform vec2 u_tap[8];   // offset (texels), weight; the first in the middle
uniform vec2 u_texel;
out vec4 o_colour;
void main() {
  vec2 p = gl_FragCoord.xy * u_texel;
  float s = texture(u_tex, p).r * u_tap[0].y;
  for (int i = 1; i < 8; i++) {
    vec2 d = u_step * u_tap[i].x;
    s += (texture(u_tex, p + d).r + texture(u_tex, p - d).r) * u_tap[i].y;
  }
  o_colour = vec4(s);
}
|}

type target = {
  w : int;
  h : int;
  ms : WebGL.framebuffer Js.t;
  rb : Js.Unsafe.any;
  a : WebGL.framebuffer Js.t;
  ta : WebGL.texture Js.t;
  b : WebGL.framebuffer Js.t;
  tb : WebGL.texture Js.t;
}

type t = {
  gl : Gl.ctx;
  program : WebGL.program Js.t;
  u_step : [ `vec2 ] WebGL.uniformLocation Js.t;
  u_texel : [ `vec2 ] WebGL.uniformLocation Js.t;
  u_tap : [ `vec2 ] WebGL.uniformLocation Js.t;
  mutable target : target option;
}

let create gl ~name =
  let p = Gl.program gl ~name ~vertex:quad ~fragment in
  gl##useProgram p;
  gl##uniform1i (Gl.uniform gl p "u_tex") 0;
  {
    gl;
    program = p;
    u_step = Gl.uniform gl p "u_step";
    u_texel = Gl.uniform gl p "u_texel";
    u_tap = Gl.uniform gl p "u_tap[0]";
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
          List.iter (fun x -> gl##deleteFramebuffer x) [ g.ms; g.a; g.b ];
          ignore (Js.Unsafe.meth_call gl "deleteRenderbuffer" [| g.rb |]))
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
      ignore (Js.Unsafe.meth_call gl "bindRenderbuffer" [| rbt; inj Js.null |]);
      let g = { w; h; ms; rb; a; ta; b; tb } in
      t.target <- Some g;
      g

let start t ~w ~h =
  let gl = t.gl in
  let g = target t w h in
  gl##bindFramebuffer gl##._FRAMEBUFFER g.ms;
  gl##viewport 0 0 w h;
  gl##clearColor (Js.float 0.) (Js.float 0.) (Js.float 0.) (Js.float 0.);
  gl##clear gl##._COLOR_BUFFER_BIT_

(* A Gaussian, its taps two by two between texels (radius 14 texels). *)
let taps sigma =
  let g i = Float.exp (-.float (i * i) /. (2. *. sigma *. sigma)) in
  let total = ref (g 0) in
  for i = 1 to 14 do
    total := !total +. (2. *. g i)
  done;
  let a = Array.make 16 0. in
  a.(1) <- g 0 /. !total;
  for k = 1 to 7 do
    let i = (2 * k) - 1 in
    let s = g i +. g (i + 1) in
    a.(2 * k) <- (if s >. 0. then float i +. (g (i + 1) /. s) else float i);
    a.((2 * k) + 1) <- s /. !total
  done;
  a

let finish t ~sigma =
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
  gl##useProgram t.program;
  gl##activeTexture gl##._TEXTURE0;
  gl##uniform2f t.u_texel
    (Js.float (1. /. float g.w))
    (Js.float (1. /. float g.h));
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
  g.ta

let spare t =
  let g = Option.get t.target in
  (g.b, g.tb)
