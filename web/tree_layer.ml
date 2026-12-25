open Js_of_ocaml
open Map_format

let spacing = 8.
let radius = 2.25

(* Metres on the ground: a tree of a line is left out this close to one mapped alone. *)
let near = 5.
let ground (f : Map_pack.frame) y = Float.cosh ((f.origin_y +. y) /. 6378137.)
let opacity ~zoom = Float.max 0. (Float.min 1. ((zoom -. 16.5) /. 0.5))

let vertex =
  {|#version 300 es
precision highp float;
layout(location = 0) in vec2 a_corner;
layout(location = 1) in vec4 a_tree;   // position, radius (metres), seed (+ 1: a conifer)
uniform vec2 u_centre;
uniform vec2 u_rot;          // cosine and sine of the bearing
uniform float u_ppu;         // device pixels per metre
uniform vec2 u_half;         // half the viewport, device pixels
uniform float u_min_radius;  // device pixels
uniform mediump float u_shadow;
out vec2 v_q;                // from the centre of the crown, on the screen: its radius is 1
out vec2 v_g;                // the same, on the ground
flat out float v_radius;     // device pixels
flat out float v_seed;
flat out float v_conifer;
void main() {
  vec2 d = (a_tree.xy - u_centre) * u_ppu;
  vec2 p = vec2(d.x * u_rot.x - d.y * u_rot.y, d.x * u_rot.y + d.y * u_rot.x);
  float r = max(a_tree.z * u_ppu, u_min_radius);
  float k = 1.12 + 1. / r;
  // The light comes from the top left of the screen, as the relief's.
  p += u_shadow * r * vec2(0.30, -0.36);
  float pad = k * r;
  if (abs(p.x) > u_half.x + pad || abs(p.y) > u_half.y + pad) {
    gl_Position = vec4(2., 2., 2., 1.);
    return;
  }
  v_q = a_corner * k;
  v_g = vec2(v_q.x * u_rot.x + v_q.y * u_rot.y, v_q.y * u_rot.x - v_q.x * u_rot.y);
  v_radius = r;
  v_seed = fract(a_tree.w);
  v_conifer = step(1., a_tree.w);
  gl_Position = vec4((p + v_q * r) / u_half, 0., 1.);
}
|}

let fragment =
  {|#version 300 es
precision mediump float;
in vec2 v_q;
in vec2 v_g;
flat in float v_radius;
flat in float v_seed;
flat in float v_conifer;
uniform mediump sampler2D u_noise;
uniform vec4 u_colour;       // not premultiplied
uniform vec4 u_conifer;
uniform vec4 u_shadow_colour;
uniform mediump float u_shadow;
out vec4 o;
float noise(highp vec2 p) {
  highp vec2 i = floor(p);
  vec2 f = vec2(p - i);
  f = f * f * (3. - 2. * f);
  vec4 h = texelFetch(u_noise, ivec2(i) & 255, 0);
  return mix(mix(h.r, h.g, f.x), mix(h.b, h.a, f.x), f.y);
}
void main() {
  float len = length(v_q);
  float pad = u_shadow > 0.5 ? max(1., 0.12 * v_radius) : 1.;
  float bound = (v_conifer > 0.5 ? 1.09 : 1.125) + 0.5 * pad / v_radius;
  if (len >= bound) discard;
  // Small crowns are plain discs; a conifer is told by its outline, sooner.
  float detail = v_conifer > 0.5 ? smoothstep(2.5, 6., v_radius) : smoothstep(4., 10., v_radius);
  float edge = v_conifer > 0.5 ? 1.04 : 1.;
  float ray = 0.;
  if (detail > 0.0) {
    float a = atan(v_g.y, v_g.x);
    if (v_conifer > 0.5) {
      float n = 9. + floor(v_seed * 3.99);
      ray = abs(fract(a * n / 6.2831853 + v_seed * 5.) - 0.5) * 2.;
      edge = 1.04 - detail * (0.30 * ray + 0.05 * sin(3. * a + v_seed * 40.));
    } else {
      edge = 1. + detail * (0.055 * sin(5. * a + v_seed * 40.)
                            + 0.045 * sin(8. * a + v_seed * 97.)
                            + 0.025 * sin(13. * a + v_seed * 61.));
    }
  }
  if (u_shadow > 0.5) {
    float c = clamp((edge - len) * v_radius / pad + 0.5, 0., 1.);
    if (c <= 0.0) discard;
    o = vec4(u_shadow_colour.rgb, 1.) * (u_shadow_colour.a * c);
    return;
  }
  float cover = clamp((edge - len) * v_radius + 0.5, 0., 1.);
  if (cover <= 0.0) discard;
  float leaves = 0.;
  if (detail > 0.0) {
    highp vec2 g = v_g;
    highp float s = v_seed;
    leaves = noise(g * 2.6 + s * 53.) * 0.65
           + noise(g * 5.5 + s * 19.) * 0.35 - 0.5;
  }
  float light = dot(v_q, vec2(-0.62, 0.78));
  float k = 1. + (v_seed - 0.5) * 0.14
          + detail * (0.17 * light + 0.38 * leaves - 0.12 * smoothstep(0.75, 1., len / edge));
  if (v_conifer > 0.5)
    k = 1. + (v_seed - 0.5) * 0.12
      + detail * (0.20 * light + 0.14 * leaves + 0.20 * (0.5 - ray) * smoothstep(0.1, 0.5, len)
                  + 0.22 * (1. - smoothstep(0., 0.35, len)));
  vec4 u = v_conifer > 0.5 ? u_conifer : u_colour;
  vec3 c = clamp(u.rgb * k, 0., 1.);
  // Some a little yellower.
  c.r *= 1. + 0.09 * (fract(v_seed * 7.3) - 0.5);
  o = vec4(c, 1.) * (u_colour.a * cover);
}
|}

type t = {
  gl : Gl.ctx;
  frame : Map_pack.frame;
  program : WebGL.program Js.t;
  vao : WebGL2.vertexArrayObject Js.t;
  buffer : WebGL.buffer Js.t;
  u_centre : [ `vec2 ] WebGL.uniformLocation Js.t;
  u_rot : [ `vec2 ] WebGL.uniformLocation Js.t;
  u_ppu : Js.number_t WebGL.uniformLocation Js.t;
  u_half : [ `vec2 ] WebGL.uniformLocation Js.t;
  u_min_radius : Js.number_t WebGL.uniformLocation Js.t;
  u_shadow : Js.number_t WebGL.uniformLocation Js.t;
  u_colour : [ `vec4 ] WebGL.uniformLocation Js.t;
  u_conifer : [ `vec4 ] WebGL.uniformLocation Js.t;
  u_shadow_colour : [ `vec4 ] WebGL.uniformLocation Js.t;
  mutable version : int;
  mutable trees : unit -> float array list;
  mutable built : (int * int list) option;  (** What the buffer holds. *)
  mutable ref_x : float;
  mutable ref_y : float;
  mutable count : int;
  mutable build_ms : float;
}

let now () = Js.to_float Performance.performance##now

let create (gl : Gl.ctx) frame =
  let p = Gl.program gl ~name:"trees" ~vertex ~fragment in
  gl##useProgram p;
  gl##uniform1i (Gl.uniform gl p "u_noise") 2;
  let vao = gl##createVertexArray in
  gl##bindVertexArray vao;
  let corners = new%js Typed_array.float32Array 8 in
  Array.iteri
    (fun i v -> Typed_array.set corners i (Js.float v))
    [| -1.; -1.; 1.; -1.; -1.; 1.; 1.; 1. |];
  ignore (Gl.static_buffer gl gl##._ARRAY_BUFFER_ corners : WebGL.buffer Js.t);
  gl##enableVertexAttribArray 0;
  gl##vertexAttribPointer 0 2 gl##._FLOAT Js._false 0 0;
  let buffer = gl##createBuffer in
  gl##bindBuffer gl##._ARRAY_BUFFER_ buffer;
  gl##enableVertexAttribArray 1;
  gl##vertexAttribPointer 1 4 gl##._FLOAT Js._false 0 0;
  gl##vertexAttribDivisor 1 1;
  gl##bindVertexArray_ Js.null;
  {
    gl;
    frame;
    program = p;
    vao;
    buffer;
    u_centre = Gl.uniform gl p "u_centre";
    u_rot = Gl.uniform gl p "u_rot";
    u_ppu = Gl.uniform gl p "u_ppu";
    u_half = Gl.uniform gl p "u_half";
    u_min_radius = Gl.uniform gl p "u_min_radius";
    u_shadow = Gl.uniform gl p "u_shadow";
    u_colour = Gl.uniform gl p "u_colour";
    u_conifer = Gl.uniform gl p "u_conifer";
    u_shadow_colour = Gl.uniform gl p "u_shadow_colour";
    version = 0;
    trees = (fun () -> []);
    built = None;
    ref_x = 0.;
    ref_y = 0.;
    count = 0;
    build_ms = 0.;
  }

let set_trees t ~version trees =
  t.version <- version;
  t.trees <- trees

(* In [0, 1), always the same for a tree. *)
let seed x y =
  let v =
    Float.sin
      ((Float.round (x *. 4.) *. 12.9898) +. (Float.round (y *. 4.) *. 78.233))
    *. 43758.5453
  in
  v -. Float.floor v

let build t (cam : Camera.t) rows =
  let t0 = now () in
  let g = ground t.frame cam.cy in
  let a =
    Trees.merge ~near:(near *. g) ~trees:(t.trees ()) ~rows:(List.map snd rows)
  in
  let n = Array.length a / 3 in
  let data = new%js Typed_array.float32Array (4 * n) in
  t.ref_x <- cam.cx;
  t.ref_y <- cam.cy;
  for i = 0 to n - 1 do
    let x = a.(3 * i) and y = a.((3 * i) + 1) in
    let kind, diameter = Trees.decode (int_of_float a.((3 * i) + 2)) in
    let s = seed x y in
    let put k v = Typed_array.set data ((4 * i) + k) (Js.float v) in
    put 0 (x -. t.ref_x);
    put 1 (y -. t.ref_y);
    let r =
      match diameter with
      | Some d -> d /. 2. *. (0.95 +. (0.1 *. seed y x))
      | None -> (
          (* Conifers are narrower. *)
          radius
          *. (0.85 +. (0.35 *. seed y x))
          *. match kind with Conifer -> 0.85 | Unknown | Broadleaved -> 1.)
    in
    put 2 (r *. g);
    put 3
      (match kind with
      | Conifer -> 1. +. Float.min 0.999 s
      | Unknown | Broadleaved -> Float.min 0.999 s)
  done;
  let gl = t.gl in
  gl##bindBuffer gl##._ARRAY_BUFFER_ t.buffer;
  gl##bufferData gl##._ARRAY_BUFFER_ data gl##._DYNAMIC_DRAW_;
  t.count <- n;
  t.build_ms <- Float.max t.build_ms (now () -. t0)

let leaves : Map_theme.t -> Map_pack.colour = function
  | Dark -> { r = 0.22; g = 0.32; b = 0.24; a = 1. }
  | _ -> { r = 0.52; g = 0.68; b = 0.46; a = 1. }

let shadow : Map_theme.t -> float = function Dark -> 0.35 | _ -> 0.2

let draw t (cam : Camera.t) ~(theme : Map_theme.t) ~rows ~mask =
  let o = opacity ~zoom:cam.zoom in
  if o <=. 0. then 0
  else begin
    let key = List.map fst rows in
    (match t.built with
    | Some (v, k) when v = t.version && List.equal Int.equal k key -> ()
    | _ ->
        build t cam rows;
        t.built <- Some (t.version, key));
    if t.count = 0 then 0
    else begin
      let gl = t.gl in
      (* Before this layer's own state: it draws. *)
      let masked = mask () in
      let w = float gl##.drawingBufferWidth
      and h = float gl##.drawingBufferHeight in
      gl##useProgram t.program;
      gl##bindVertexArray t.vao;
      gl##uniform2f t.u_centre
        (Js.float (cam.cx -. t.ref_x))
        (Js.float (cam.cy -. t.ref_y));
      gl##uniform2f t.u_rot (Js.float cam.cos) (Js.float cam.sin);
      gl##uniform1f t.u_ppu (Js.float (Camera.pixels_per_unit cam *. cam.dpr));
      gl##uniform2f t.u_half (Js.float (w /. 2.)) (Js.float (h /. 2.));
      gl##uniform1f t.u_min_radius (Js.float (2.2 *. cam.dpr));
      let { Map_pack.r; g; b; _ } = leaves theme and shadow = shadow theme in
      let (r', g', b'), alpha =
        match theme with
        | Dark -> ((0.17, 0.27, 0.25), 0.85)
        | _ -> ((0.40, 0.57, 0.46), 0.86)
      in
      gl##uniform4f t.u_colour (Js.float r) (Js.float g) (Js.float b)
        (Js.float (alpha *. o));
      gl##uniform4f t.u_conifer (Js.float r') (Js.float g') (Js.float b')
        (Js.float (alpha *. o));
      gl##uniform4f t.u_shadow_colour (Js.float 0.) (Js.float 0.) (Js.float 0.)
        (Js.float (shadow *. o));
      (* Every shadow under every crown, and none on the buildings. *)
      let draw ~shadow =
        gl##uniform1f t.u_shadow (Js.float (if shadow then 1. else 0.));
        gl##drawArraysInstanced gl##._TRIANGLE_STRIP_ 0 4 t.count
      in
      if masked then begin
        gl##enable gl##._STENCIL_TEST_;
        gl##stencilFunc gl##._NOTEQUAL 1 0xff;
        gl##stencilOp gl##._KEEP gl##._KEEP gl##._KEEP
      end;
      draw ~shadow:true;
      if masked then gl##disable gl##._STENCIL_TEST_;
      draw ~shadow:false;
      gl##bindVertexArray_ Js.null;
      2
    end
  end

let count t = t.count
let build_ms t = t.build_ms
