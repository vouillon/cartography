open Js_of_ocaml

let quad =
  {|#version 300 es
void main() {
  gl_Position = vec4(gl_VertexID == 1 ? 3.0 : -1.0, gl_VertexID == 2 ? 3.0 : -1.0, 0.0, 1.0);
}
|}

(* Specialised per tap count (2..8): fixed loop bounds let Adreno batch
   texture fetches before syncing, and separate highp offsets / mediump
   weights keep the accumulation in FP16 on Mali and Adreno. *)
let fragment n_taps =
  let pairs = n_taps - 1 in
  let b = Buffer.create 512 in
  Printf.bprintf b
    {|#version 300 es
precision mediump float;
uniform mediump sampler2D u_tex;
uniform highp vec2 u_step;     // a texel along the pass
uniform highp vec2 u_texel;
uniform mediump float u_w[%d];
|}
    n_taps;
  if pairs > 0 then Printf.bprintf b "uniform highp float u_off[%d];\n" pairs;
  Buffer.add_string b
    {|out vec4 o_colour;
void main() {
  highp vec2 p = gl_FragCoord.xy * u_texel;
  float s = texture(u_tex, p).r * u_w[0];
|};
  for i = 0 to pairs - 1 do
    Printf.bprintf b
      "  highp vec2 d%d = u_step * u_off[%d];\n\
      \  s += (texture(u_tex, p + d%d).r + texture(u_tex, p - d%d).r) * u_w[%d];\n"
      i i i i (i + 1)
  done;
  Buffer.add_string b "  o_colour = vec4(s);\n}\n";
  Buffer.contents b

type blur_prog = {
  program : WebGL.program Js.t;
  u_step : [ `vec2 ] WebGL.uniformLocation Js.t;
  u_texel : [ `vec2 ] WebGL.uniformLocation Js.t;
  u_w : Js.number_t WebGL.uniformLocation Js.t;
  u_off : Js.number_t WebGL.uniformLocation Js.t option;
}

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
  name : string;
  progs : blur_prog option array;
  w_buf : Typed_array.float32Array Js.t;
  off_buf : Typed_array.float32Array Js.t;
  mutable targets : target list;
      (** One a size, the last used first: the pictures of a tilted view, drawn
          in turn, have three. *)
}

let make_prog gl ~name n_taps =
  let p =
    Gl.program gl
      ~name:(Printf.sprintf "%s (%d)" name n_taps)
      ~vertex:quad ~fragment:(fragment n_taps)
  in
  gl##useProgram p;
  gl##uniform1i (Gl.uniform gl p "u_tex") 0;
  {
    program = p;
    u_step = Gl.uniform gl p "u_step";
    u_texel = Gl.uniform gl p "u_texel";
    u_w = Gl.uniform gl p "u_w[0]";
    u_off = (if n_taps > 1 then Some (Gl.uniform gl p "u_off[0]") else None);
  }

let prog_for t n_taps =
  match t.progs.(n_taps) with
  | Some p -> p
  | None ->
      let p = make_prog t.gl ~name:t.name n_taps in
      t.progs.(n_taps) <- Some p;
      p

let create gl ~name =
  {
    gl;
    name;
    progs = Array.make 9 None;
    w_buf = new%js Typed_array.float32Array 8;
    off_buf = new%js Typed_array.float32Array 7;
    targets = [];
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

let kept_targets = 3

let target t w h =
  let same g = g.w = w && g.h = h in
  match List.partition same t.targets with
  | g :: _, others ->
      t.targets <- g :: others;
      g
  | [], others ->
      let gl = t.gl in
      let kept = List.filteri (fun i _ -> i < kept_targets - 1) others in
      List.iteri
        (fun i g ->
          if i >= kept_targets - 1 then begin
            List.iter (fun x -> gl##deleteTexture x) [ g.ta; g.tb ];
            List.iter (fun x -> gl##deleteFramebuffer x) [ g.ms; g.a; g.b ];
            ignore (Js.Unsafe.meth_call gl "deleteRenderbuffer" [| g.rb |])
          end)
        others;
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
      t.targets <- g :: kept;
      g

let start t ~w ~h =
  let gl = t.gl in
  let g = target t w h in
  gl##bindFramebuffer gl##._FRAMEBUFFER g.ms;
  gl##viewport 0 0 w h;
  gl##clearColor (Js.float 0.) (Js.float 0.) (Js.float 0.) (Js.float 0.);
  gl##clear gl##._COLOR_BUFFER_BIT_

(* A Gaussian, its taps two by two between texels (radius up to 14 texels). *)
let fill_taps (w_buf : Typed_array.float32Array Js.t)
    (off_buf : Typed_array.float32Array Js.t) sigma =
  let radius = min 14 (max 1 (int_of_float (Float.ceil (3. *. sigma)))) in
  let pairs = (radius + 1) / 2 in
  let g i =
    if i > radius then 0.
    else Float.exp (-.float (i * i) /. (2. *. sigma *. sigma))
  in
  let total = ref (g 0) in
  for i = 1 to radius do
    total := !total +. (2. *. g i)
  done;
  Typed_array.set w_buf 0 (Js.float (g 0 /. !total));
  for k = 1 to pairs do
    let i = (2 * k) - 1 in
    let s = g i +. g (i + 1) in
    let off = if s >. 0. then float i +. (g (i + 1) /. s) else float i in
    Typed_array.set off_buf (k - 1) (Js.float off);
    Typed_array.set w_buf k (Js.float (s /. !total))
  done;
  pairs + 1

let finish t ~sigma =
  let gl = t.gl in
  let g = List.hd t.targets in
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
  let n_taps = fill_taps t.w_buf t.off_buf sigma in
  let bp = prog_for t n_taps in
  gl##useProgram bp.program;
  gl##activeTexture gl##._TEXTURE0;
  gl##uniform2f bp.u_texel
    (Js.float (1. /. float g.w))
    (Js.float (1. /. float g.h));
  ignore
    (Js.Unsafe.meth_call gl "uniform1fv"
       [| inj bp.u_w; inj t.w_buf; inj 0; inj n_taps |]);
  Option.iter
    (fun u_off ->
      ignore
        (Js.Unsafe.meth_call gl "uniform1fv"
           [| inj u_off; inj t.off_buf; inj 0; inj (n_taps - 1) |]))
    bp.u_off;
  let pass src dst x y =
    gl##bindFramebuffer gl##._FRAMEBUFFER dst;
    gl##bindTexture gl##._TEXTURE_2D_ src;
    gl##uniform2f bp.u_step (Js.float x) (Js.float y);
    gl##drawArrays gl##._TRIANGLES 0 3
  in
  pass g.ta g.b (1. /. float g.w) 0.;
  pass g.tb g.a 0. (1. /. float g.h);
  g.ta

let spare t =
  let g = List.hd t.targets in
  (g.b, g.tb)
