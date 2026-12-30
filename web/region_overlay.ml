open Js_of_ocaml

type shape = (float * float) array list

(* The coverage: red, the regions; green, their outlines; alpha, whether a point is in the
   region being filled. Regions that overlap (a department and its region) are not tinted
   twice. *)
let fan =
  {|#version 300 es
in vec2 a_pos;
uniform mat2 u_scale;
uniform vec2 u_centre;
void main() { gl_Position = vec4(u_scale * (a_pos - u_centre), 0.0, 1.0); }
|}

let one =
  {|#version 300 es
precision mediump float;
out vec4 o_colour;
void main() { o_colour = vec4(1.0); }
|}

let tint =
  {|#version 300 es
precision mediump float;
uniform sampler2D u_tex;
uniform vec4 u_colour;  // and the opacity, not premultiplied
out vec4 o_colour;
void main() {
  vec4 c = texelFetch(u_tex, ivec2(gl_FragCoord.xy), 0);
  float a = u_colour.a * (1.0 - (1.0 - 0.16 * c.r) * (1.0 - 0.85 * c.g));
  o_colour = vec4(u_colour.rgb * a, a);
}
|}

type region = {
  first : int;
  count : int;
  min_x : float;
  min_y : float;
  max_x : float;
  max_y : float;
}

type target = {
  w : int;
  h : int;
  fbo : WebGL.framebuffer Js.t;
  tex : WebGL.texture Js.t;
}

type gpu = {
  fan : WebGL.program Js.t;
  scale : [ `mat2 ] WebGL.uniformLocation Js.t;
  centre : [ `vec2 ] WebGL.uniformLocation Js.t;
  one : WebGL.program Js.t;
  tint : WebGL.program Js.t;
  colour : [ `vec4 ] WebGL.uniformLocation Js.t;
  vao : WebGL2.vertexArrayObject Js.t;
}

type t = {
  gl : Gl.ctx;
  line : Line_program.t;
  request : unit -> unit;
  gpu : gpu Lazy.t;
  buffer : WebGL.buffer Js.t;
  outlines : Overlay.t;
  layer : Overlay.layer;
  mutable regions : region list;
  mutable target : target option;
  mutable ready : float option;  (** The opacity of what was prepared. *)
}

let fade_to = 9.5
let opacity zoom = Float.min 1. (Float.max 0. (fade_to -. zoom))

let create gl line ~request =
  let buffer = gl##createBuffer in
  let gpu =
    lazy
      (let p0 = Gl.start_program gl ~name:"regions" ~vertex:fan ~fragment:one
       and p1 =
         Gl.start_program gl ~name:"region" ~vertex:Blur.quad ~fragment:one
       and p2 =
         Gl.start_program gl ~name:"tint of regions" ~vertex:Blur.quad
           ~fragment:tint
       in
       let p = Gl.finish_program gl p0
       and q = Gl.finish_program gl p1
       and r = Gl.finish_program gl p2 in
       gl##useProgram r;
       gl##uniform1i (Gl.uniform gl r "u_tex") 0;
       let vao = gl##createVertexArray in
       gl##bindVertexArray vao;
       gl##bindBuffer gl##._ARRAY_BUFFER_ buffer;
       let a = Gl.attrib gl p "a_pos" in
       gl##enableVertexAttribArray a;
       gl##vertexAttribPointer a 2 gl##._FLOAT Js._false 8 0;
       gl##bindVertexArray_ Js.null;
       {
         fan = p;
         scale = Gl.uniform gl p "u_scale";
         centre = Gl.uniform gl p "u_centre";
         one = q;
         tint = r;
         colour = Gl.uniform gl r "u_colour";
         vao;
       })
  in
  let outlines = Overlay.create gl in
  {
    gl;
    line;
    request;
    gpu;
    buffer;
    outlines;
    layer = Overlay.layer outlines ~capacity:1024;
    regions = [];
    target = None;
    ready = None;
  }

let floats l =
  let a = new%js Typed_array.float32Array (max 1 (2 * List.length l)) in
  List.iteri
    (fun i (x, y) ->
      Typed_array.set a (2 * i) (Js.number_of_float x);
      Typed_array.set a ((2 * i) + 1) (Js.number_of_float y))
    l;
  a

let drop_target t =
  match t.target with
  | None -> ()
  | Some g ->
      let gl = t.gl in
      gl##deleteTexture g.tex;
      gl##deleteFramebuffer g.fbo;
      t.target <- None

let set_regions t shapes =
  let gl = t.gl in
  (* Each ring as triangles from its first point: a point is in the region when an odd
     number of them cover it. *)
  let points = ref [] and n = ref 0 in
  t.regions <-
    List.filter_map
      (fun shape ->
        let first = !n in
        let r =
          ref
            {
              first;
              count = 0;
              min_x = infinity;
              min_y = infinity;
              max_x = neg_infinity;
              max_y = neg_infinity;
            }
        in
        List.iter
          (fun ring ->
            Array.iter
              (fun (x, y) ->
                let b = !r in
                r :=
                  {
                    b with
                    min_x = Float.min b.min_x x;
                    min_y = Float.min b.min_y y;
                    max_x = Float.max b.max_x x;
                    max_y = Float.max b.max_y y;
                  })
              ring;
            for i = 1 to Array.length ring - 2 do
              points := ring.(i + 1) :: ring.(i) :: ring.(0) :: !points;
              n := !n + 3
            done)
          shape;
        if !n = first then None else Some { !r with count = !n - first })
      shapes;
  gl##bindBuffer gl##._ARRAY_BUFFER_ t.buffer;
  gl##bufferData gl##._ARRAY_BUFFER_
    (floats (List.rev !points))
    gl##._STATIC_DRAW_;
  let break = (Map_format.Map_pack.break, Map_format.Map_pack.break) in
  let lines =
    List.concat_map
      (List.concat_map (fun ring ->
           if Array.length ring < 2 then []
           else Array.to_list ring @ [ ring.(0); break ]))
      shapes
  in
  let count = List.length lines in
  Overlay.set_points t.outlines t.layer (floats lines) ~points:count;
  Overlay.set_batches t.layer
    [
      {
        first = 0;
        count;
        colour = { r = 1.; g = 1.; b = 1.; a = 1. };
        width_px = 1.5;
        style = Stroke;
      };
    ];
  if List.is_empty t.regions then drop_target t;
  t.request ()

let target t w h =
  match t.target with
  | Some g when g.w = w && g.h = h -> g
  | _ ->
      let gl = t.gl in
      drop_target t;
      let tex = gl##createTexture and fbo = gl##createFramebuffer in
      gl##activeTexture gl##._TEXTURE0;
      gl##bindTexture gl##._TEXTURE_2D_ tex;
      let p k v = gl##texParameteri gl##._TEXTURE_2D_ k v in
      p gl##._TEXTURE_MIN_FILTER_ gl##._NEAREST;
      p gl##._TEXTURE_MAG_FILTER_ gl##._NEAREST;
      gl##texStorage2D gl##._TEXTURE_2D_ 1 gl##._RGBA8_ w h;
      gl##bindFramebuffer gl##._FRAMEBUFFER fbo;
      gl##framebufferTexture2D gl##._FRAMEBUFFER gl##._COLOR_ATTACHMENT0_
        gl##._TEXTURE_2D_ tex 0;
      let g = { w; h; fbo; tex } in
      t.target <- Some g;
      g

let prepare t (cam : Camera.t) =
  t.ready <- None;
  if List.is_empty t.regions || cam.zoom >=. fade_to then drop_target t
  else begin
    let gl = t.gl in
    let w = gl##.drawingBufferWidth and h = gl##.drawingBufferHeight in
    let ppu = Camera.pixels_per_unit cam *. cam.dpr in
    let ex, ey =
      Camera.extent cam (float w /. (2. *. ppu)) (float h /. (2. *. ppu))
    in
    let regions =
      List.filter
        (fun r ->
          r.max_x >. cam.cx -. ex
          && r.min_x <. cam.cx +. ex
          && r.max_y >. cam.cy -. ey
          && r.min_y <. cam.cy +. ey)
        t.regions
    in
    if not (List.is_empty regions) then begin
      let gpu = Lazy.force t.gpu in
      let g = target t w h in
      let mask r g b a =
        gl##colorMask (Js.bool r) (Js.bool g) (Js.bool b) (Js.bool a)
      in
      gl##bindFramebuffer gl##._FRAMEBUFFER g.fbo;
      gl##viewport 0 0 w h;
      gl##clearColor (Js.float 0.) (Js.float 0.) (Js.float 0.) (Js.float 0.);
      gl##clear gl##._COLOR_BUFFER_BIT_;
      gl##enable gl##._BLEND;
      gl##useProgram gpu.fan;
      gl##uniform2f gpu.centre (Js.float cam.cx) (Js.float cam.cy);
      Gl.turned_scale gl gpu.scale ~cos:cam.cos ~sin:cam.sin
        ~sx:(2. *. ppu /. float w)
        ~sy:(2. *. ppu /. float h);
      List.iter
        (fun r ->
          gl##useProgram gpu.fan;
          gl##bindVertexArray gpu.vao;
          mask false false false true;
          gl##blendFunc gl##._ONE_MINUS_DST_ALPHA_ gl##._ZERO;
          gl##drawArrays gl##._TRIANGLES r.first r.count;
          (* Into the red, and the alpha cleared for the next. *)
          gl##useProgram gpu.one;
          gl##bindVertexArray_ Js.null;
          mask true false false true;
          gl##blendFuncSeparate gl##._DST_ALPHA_ gl##._ONE_MINUS_DST_ALPHA_
            gl##._ZERO gl##._ZERO;
          gl##drawArrays gl##._TRIANGLES 0 3)
        regions;
      mask false true false false;
      gl##blendFunc gl##._ONE gl##._ONE_MINUS_SRC_ALPHA_;
      ignore (Overlay.draw t.outlines t.line cam ~ppu ~w:(float w) ~h:(float h));
      gl##bindVertexArray_ Js.null;
      mask true true true true;
      gl##bindFramebuffer_ gl##._FRAMEBUFFER Js.null;
      t.ready <- Some (opacity cam.zoom)
    end
  end

let draw t ~dark =
  match (t.ready, t.target) with
  | Some opacity, Some g ->
      let gl = t.gl in
      let gpu = Lazy.force t.gpu in
      gl##useProgram gpu.tint;
      gl##activeTexture gl##._TEXTURE0;
      gl##bindTexture gl##._TEXTURE_2D_ g.tex;
      let c x = Js.float (float x /. 255.) in
      (* --ui-accent *)
      let r, gr, b = if dark then (76, 139, 245) else (26, 115, 232) in
      gl##uniform4f gpu.colour (c r) (c gr) (c b) (Js.float opacity);
      gl##bindVertexArray_ Js.null;
      gl##enable gl##._BLEND;
      gl##blendFunc gl##._ONE gl##._ONE_MINUS_SRC_ALPHA_;
      gl##drawArrays gl##._TRIANGLES 0 3
  | _ -> ()
