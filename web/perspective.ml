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
  {|uniform mediump int u_tilted;
uniform highp mat4 u_tilt;
uniform highp sampler2DArray u_heights;
uniform mediump int u_layers;
uniform highp vec3 u_height_x[4];
uniform highp vec3 u_height_y[4];
uniform highp float u_above[4];
uniform highp vec3 u_box_x[4];
uniform highp vec3 u_box_y[4];
uniform highp vec2 u_middle_at[4];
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
    highp vec2 uv = vec2(dot(q, u_height_x[%d]), dot(q, u_height_y[%d]));
    vec2 e = abs(uv - u_middle_at[%d]);
    vec2 b = abs(vec2(dot(q, u_box_x[%d]), dot(q, u_box_y[%d])) - 0.5);
    float inside = (%d == u_layers - 1)
      ? 1.0 - smoothstep(0.45, 0.5, max(abs(uv.x - 0.5), abs(uv.y - 0.5)))
      : (1.0 - smoothstep(0.32, 0.44, max(e.x, e.y)))
        * (1.0 - smoothstep(0.38, 0.49, max(b.x, b.y)));
    if (inside > 0.0) {
      highp vec2 h = textureLod(u_heights, vec3(uv, float(%d)), 0.0).rg;
      sum += left * inside * vec2(h.r + u_above[%d] * h.g, h.g);
      left -= left * inside * h.g;
    }
  }
|}
      i i i i i i i i i
  in
  glsl_header ^ step 0 ^ step 1 ^ step 2 ^ step 3 ^ glsl_footer

let glsl_loop =
  glsl_header
  ^ {|  for (int i = 0; i < u_layers && left > 0.0; i++) {
    highp vec2 uv = vec2(dot(q, u_height_x[i]), dot(q, u_height_y[i]));
    // The next one takes over little by little, at places that follow the view: not the
    // texture nor its tiles, that move by steps, and the far ridges with them.
    vec2 e = abs(uv - u_middle_at[i]);
    vec2 b = abs(vec2(dot(q, u_box_x[i]), dot(q, u_box_y[i])) - 0.5);
    float inside = i == u_layers - 1
      ? 1.0 - smoothstep(0.45, 0.5, max(abs(uv.x - 0.5), abs(uv.y - 0.5)))
      : (1.0 - smoothstep(0.32, 0.44, max(e.x, e.y)))
        * (1.0 - smoothstep(0.38, 0.49, max(b.x, b.y)));
    if (inside > 0.0) {
      highp vec2 h = textureLod(u_heights, vec3(uv, float(i)), 0.0).rg;
      sum += left * inside * vec2(h.r + u_above[i] * h.g, h.g);
      left -= left * inside * h.g;
    }
  }
|}
  ^ glsl_footer

(* Whether a box of the ground, by its corners in the clip space of the view from above and
   its lowest and highest heights, has a part on the screen: not all beyond one side. *)
let sees t ~low ~high corners =
  let m = t.matrix in
  let out = ref 31 in
  List.iter
    (fun (x, y) ->
      List.iter
        (fun z ->
          let at i =
            (m.(i) *. x) +. (m.(4 + i) *. y) +. (m.(8 + i) *. z) +. m.(12 + i)
          in
          let cx = at 0 and cy = at 1 and w = at 3 in
          let side b v = if b then v else 0 in
          out :=
            !out
            land (side (cx >. w) 1
                 lor side (cx <. -.w) 2
                 lor side (cy >. w) 4
                 lor side (cy <. -.w) 8
                 lor side (w <. 0.) 16))
        [ low; high ])
    corners;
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
  tilted : int WebGL.uniformLocation Js.t;
  tilt : [ `mat4 ] WebGL.uniformLocation Js.t;
  layers : int WebGL.uniformLocation Js.t;
  height_x : [ `vec3 ] WebGL.uniformLocation Js.t array;
  height_y : [ `vec3 ] WebGL.uniformLocation Js.t array;
  box_x : [ `vec3 ] WebGL.uniformLocation Js.t array;
  box_y : [ `vec3 ] WebGL.uniformLocation Js.t array;
  middle_at : [ `vec2 ] WebGL.uniformLocation Js.t array;
  above : Js.number_t WebGL.uniformLocation Js.t array;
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
    tilted = u "u_tilted";
    tilt = u "u_tilt";
    layers = u "u_layers";
    height_x = arr "u_height_x";
    height_y = arr "u_height_y";
    box_x = arr "u_box_x";
    box_y = arr "u_box_y";
    middle_at = arr "u_middle_at";
    above = arr "u_above";
    raise_ = u "u_raise";
    eye = u "u_eye";
  }

let mat4_buf = new%js Typed_array.float32Array 16

let set (gl : Gl.ctx) l tilt =
  match tilt with
  | None -> gl##uniform1i l.tilted 0
  | Some t ->
      gl##uniform1i l.tilted 1;
      for i = 0 to 15 do
        Typed_array.set mat4_buf i (Js.float (Array.unsafe_get t.matrix i))
      done;
      gl##uniformMatrix4fv_typed l.tilt Js._false mat4_buf;
      let three loc (x, y, z) =
        gl##uniform3f loc (Js.float x) (Js.float y) (Js.float z)
      in
      gl##uniform1i l.layers (List.length t.layers);
      List.iteri
        (fun i { map = x, y; above; box = bx, by; middle = mx, my } ->
          three l.height_x.(i) x;
          three l.height_y.(i) y;
          three l.box_x.(i) bx;
          three l.box_y.(i) by;
          gl##uniform2f l.middle_at.(i) (Js.float mx) (Js.float my);
          gl##uniform1f l.above.(i) (Js.float above))
        t.layers;
      let up, truth = t.raise_ in
      gl##uniform2f l.raise_ (Js.float up) (Js.float truth);
      let x, y, z = t.eye in
      gl##uniform3f l.eye (Js.float x) (Js.float y) (Js.float z);
      gl##activeTexture (gl##._TEXTURE0 + unit_);
      gl##bindTexture gl##._TEXTURE_2D_ARRAY_ t.heights;
      gl##activeTexture gl##._TEXTURE0
