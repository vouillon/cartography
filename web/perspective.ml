open Js_of_ocaml

type layer = {
  map : (float * float * float) * (float * float * float);
  above : float;
  box : (float * float * float) * (float * float * float);
  middle : float * float;
}

type t = {
  matrix : float array;
  heights : WebGL.texture Js.t;
  layers : layer list;
  eye : float * float * float;
  raise_ : float * float;
}

let unit_ = 8

let glsl_header =
  {|uniform highp mat4 u_tilt;
uniform highp sampler2DArray u_heights;
uniform mediump int u_layers;
uniform highp vec4 u_hx[4];      // height_x.xyz, middle_at.x
uniform highp vec4 u_hy[4];      // height_y.xyz, middle_at.y
uniform highp vec4 u_bx[4];      // box_x.xyz, above
uniform highp vec3 u_by[4];      // box_y.xyz
uniform highp vec3 u_eye;
// Of what stands on the ground: by how much it is raised, and how much of the true
// height of what is very high.
uniform highp vec2 u_raise;
highp float ground(highp vec2 p) {
  highp vec3 q = vec3(p, 1.0);
  // The finest that has the place; each has 1 as its second value where it is known.
  highp vec2 sum = vec2(0.0);
  float left = 1.0;
|}

let glsl_footer =
  {|  return sum.y > 0.0 ? sum.x / sum.y : 0.0;
}
// From the clip space of the view from above, and metres over the ground
highp vec4 tilted(highp vec2 p, highp float metres) {
  return u_tilt * vec4(p, ground(p) + metres, 1.0);
}
|}

(* Unrolled 4-layer lookup: avoids dynamic indexing of uniform arrays, which
   spills to Load/Store cycles on Mali GPUs. *)
let glsl =
  let step i =
    Printf.sprintf
      {|  if (%d < u_layers && left > 0.0) {
    highp vec2 uv = vec2(dot(q, u_hx[%d].xyz), dot(q, u_hy[%d].xyz));
    vec2 e = abs(uv - vec2(u_hx[%d].w, u_hy[%d].w));
    vec2 b = abs(vec2(dot(q, u_bx[%d].xyz), dot(q, u_by[%d])) - 0.5);
    float inside = (%d == u_layers - 1)
      ? 1.0 - smoothstep(0.45, 0.5, max(abs(uv.x - 0.5), abs(uv.y - 0.5)))
      : (1.0 - smoothstep(0.32, 0.44, max(e.x, e.y)))
        * (1.0 - smoothstep(0.38, 0.49, max(b.x, b.y)));
    if (inside > 0.0) {
      highp vec2 h = textureLod(u_heights, vec3(uv, float(%d)), 0.0).rg;
      sum += left * inside * vec2(h.r + u_bx[%d].w * h.g, h.g);
      left -= left * inside * h.g;
    }
  }
|}
      i i i i i i i i i i
  in
  glsl_header ^ step 0 ^ step 1 ^ step 2 ^ step 3 ^ glsl_footer

let glsl_loop =
  glsl_header
  ^ {|  for (int i = 0; i < u_layers && left > 0.0; i++) {
    highp vec2 uv = vec2(dot(q, u_hx[i].xyz), dot(q, u_hy[i].xyz));
    // The next one takes over little by little, at places that follow the view: not the
    // texture nor its tiles, that move by steps, and the far ridges with them.
    vec2 e = abs(uv - vec2(u_hx[i].w, u_hy[i].w));
    vec2 b = abs(vec2(dot(q, u_bx[i].xyz), dot(q, u_by[i])) - 0.5);
    float inside = i == u_layers - 1
      ? 1.0 - smoothstep(0.45, 0.5, max(abs(uv.x - 0.5), abs(uv.y - 0.5)))
      : (1.0 - smoothstep(0.32, 0.44, max(e.x, e.y)))
        * (1.0 - smoothstep(0.38, 0.49, max(b.x, b.y)));
    if (inside > 0.0) {
      highp vec2 h = textureLod(u_heights, vec3(uv, float(i)), 0.0).rg;
      sum += left * inside * vec2(h.r + u_bx[i].w * h.g, h.g);
      left -= left * inside * h.g;
    }
  }
|}
  ^ glsl_footer

type from_above = {
  centre_x : float;
  centre_y : float;
  scale : float;
  cos : float;
  sin : float;
  width : float;
  height : float;
  mutable min_w : float;
}

(* Whether the eight corners are not all beyond one side of the screen. For each group of
   buildings of each frame: one loop and no list, tuple or closure, as each would be
   allocated, and their floats boxed. *)
let sees (t : t) v ~low ~high x0 y0 x1 y1 =
  let m = t.matrix in
  let out = ref 31 and min_w = ref Float.infinity in
  for i = 0 to 7 do
    let px = ((if i land 1 = 0 then x0 else x1) -. v.centre_x) *. v.scale
    and py = ((if i land 2 = 0 then y0 else y1) -. v.centre_y) *. v.scale
    and z = if i land 4 = 0 then low else high in
    (* {!Camera.turn}, then to clip space. *)
    let x = 2. *. ((px *. v.cos) -. (py *. v.sin)) /. v.width
    and y = 2. *. ((px *. v.sin) +. (py *. v.cos)) /. v.height in
    let cx = (m.(0) *. x) +. (m.(4) *. y) +. (m.(8) *. z) +. m.(12)
    and cy = (m.(1) *. x) +. (m.(5) *. y) +. (m.(9) *. z) +. m.(13)
    and w = (m.(3) *. x) +. (m.(7) *. y) +. (m.(11) *. z) +. m.(15) in
    if w >. 0. && w <. !min_w then min_w := w;
    out :=
      !out
      land ((if cx >. w then 1 else 0)
           lor (if cx <. -.w then 2 else 0)
           lor (if cy >. w then 4 else 0)
           lor (if cy <. -.w then 8 else 0)
           lor if w <. 0. then 16 else 0)
  done;
  v.min_w <- (if !min_w <. Float.infinity then !min_w else 0.);
  !out = 0

(* From the ground, as the screen when seen from above: CSS pixels to the right, up and
   above, from the centre. *)
let raised (cam : Camera.t) ~flat =
  let d = Camera.eye_distance cam in
  let t = Float.min 1. (cam.pitch /. 25.) in
  let t = t *. t *. (3. -. (2. *. t)) in
  (((flat *. d *. (1. -. t)) +. t) /. Camera.rise cam, t)

let make (cam : Camera.t) ~half_width ~half_height ~y ~px_per_metre ~flat
    ~heights ~layers =
  let d = Camera.eye_distance cam in
  let c = cam.tcos and s = cam.tsin in
  let near = 0.05 *. d and far = 80. *. d in
  let a = (far +. near) /. (far -. near)
  and b = -2. *. far *. near /. (far -. near) in
  let sx = d /. (cam.width /. 2.) and sy = d /. (cam.height /. 2.) in
  let k = px_per_metre in
  let dy = half_height *. s and dz = -.k *. c and d0 = d +. (y *. s) in
  {
    matrix =
      [|
        half_width *. sx; 0.; 0.; 0.;
        0.; half_height *. c *. sy; a *. dy; dy;
        0.; k *. s *. sy; a *. dz; dz;
        0.; y *. c *. sy; (a *. d0) +. b; d0;
      |] [@ocamlformat "disable"];
    heights;
    layers;
    raise_ = raised cam ~flat;
    eye = (0., ((-.d *. s) -. y) /. half_height, d *. c /. k);
  }

type locs = {
  tilt : [ `mat4 ] WebGL.uniformLocation Js.t;
  layers : int WebGL.uniformLocation Js.t;
  hx : [ `vec4 ] WebGL.uniformLocation Js.t array;
  hy : [ `vec4 ] WebGL.uniformLocation Js.t array;
  bx : [ `vec4 ] WebGL.uniformLocation Js.t array;
  by : [ `vec3 ] WebGL.uniformLocation Js.t array;
  raise_ : [ `vec2 ] WebGL.uniformLocation Js.t;
  eye : [ `vec3 ] WebGL.uniformLocation Js.t;
}

let locs (gl : Gl.ctx) p =
  gl##useProgram p;
  let u name = Gl.uniform_if_used gl p name in
  let arr prefix =
    Array.init 4 (fun i -> u (Printf.sprintf "%s[%d]" prefix i))
  in
  gl##uniform1i (u "u_heights") unit_;
  {
    tilt = u "u_tilt";
    layers = u "u_layers";
    hx = arr "u_hx";
    hy = arr "u_hy";
    bx = arr "u_bx";
    by = arr "u_by";
    raise_ = u "u_raise";
    eye = u "u_eye";
  }

let mat4_buf = new%js Typed_array.float32Array 16

let set (gl : Gl.ctx) l tilt =
  match tilt with
  | None -> ()
  | Some t ->
      for i = 0 to 15 do
        Typed_array.set mat4_buf i (Js.float (Array.unsafe_get t.matrix i))
      done;
      gl##uniformMatrix4fv_typed l.tilt Js._false mat4_buf;
      let four loc (x, y, z) w =
        gl##uniform4f loc (Js.float x) (Js.float y) (Js.float z) (Js.float w)
      and three loc (x, y, z) =
        gl##uniform3f loc (Js.float x) (Js.float y) (Js.float z)
      in
      gl##uniform1i l.layers (List.length t.layers);
      List.iteri
        (fun i { map = x, y; above; box = bx, by; middle = mx, my } ->
          four l.hx.(i) x mx;
          four l.hy.(i) y my;
          four l.bx.(i) bx above;
          three l.by.(i) by)
        t.layers;
      let up, truth = t.raise_ in
      gl##uniform2f l.raise_ (Js.float up) (Js.float truth);
      let x, y, z = t.eye in
      gl##uniform3f l.eye (Js.float x) (Js.float y) (Js.float z);
      gl##activeTexture (gl##._TEXTURE0 + unit_);
      gl##bindTexture gl##._TEXTURE_2D_ARRAY_ t.heights;
      gl##activeTexture gl##._TEXTURE0
