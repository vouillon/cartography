open Js_of_ocaml

type t = {
  matrix : float array;
  heights : WebGL.texture Js.t;
  layers : (((float * float * float) * (float * float * float)) * float) list;
  eye : float * float * float;
}

let unit_ = 8

let glsl =
  {|uniform mediump int u_tilted;
uniform highp mat4 u_tilt;
uniform highp sampler2DArray u_heights;
uniform mediump int u_layers;
uniform highp vec3 u_height_x[3];
uniform highp vec3 u_height_y[3];
uniform highp float u_above[3];
uniform mediump float u_snap;
uniform highp vec3 u_eye;
highp float ground(highp vec2 p) {
  highp vec3 q = vec3(p, 1.0);
  // The finest that has the place; each has 1 as its second value where it is known.
  highp vec2 sum = vec2(0.0);
  float left = 1.0;
  for (int i = 0; i < u_layers && left > 0.0; i++) {
    highp vec2 uv = vec2(dot(q, u_height_x[i]), dot(q, u_height_y[i]));
    vec2 e = abs(uv - 0.5);
    float inside = i == u_layers - 1 ? 1.0 : 1.0 - smoothstep(0.45, 0.49, max(e.x, e.y));
    if (inside > 0.0) {
      highp vec2 h = textureLod(u_heights, vec3(uv, float(i)), 0.0).rg;
      sum += left * inside * vec2(h.r + u_above[i] * h.g, h.g);
      left -= left * inside * h.g;
    }
  }
  return sum.y > 0.0 ? sum.x / sum.y : 0.0;
}
// From the clip space of the view from above, and metres over the ground
highp vec4 tilted(highp vec2 p, highp float metres) {
  return u_tilt * vec4(p, ground(p) + metres, 1.0);
}
// Not behind a hill: 1, less when it is about to be
float in_sight(highp vec2 p) {
  highp vec3 a = vec3(p, ground(p));
  highp float unit = 0.02 * u_eye.z;
  a.z += unit;
  float most = 0.0;
  for (int i = 2; i <= 16; i++) {
    highp float t = 0.7 * float(i * i) / 256.0;
    highp vec3 q = mix(a, u_eye, t);
    most = max(most, (ground(q.xy) - q.z) / unit);
  }
  return 1.0 - smoothstep(0.0, 1.0, most);
}
|}

(* From the ground, as the screen when seen from above: CSS pixels to the right, up and
   above, from the centre. *)
let make (cam : Camera.t) ~half_width ~half_height ~y ~px_per_metre ~heights
    ~layers =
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
    eye = (0., ((-.d *. s) -. y) /. half_height, d *. c /. k);
  }

let set (gl : Gl.ctx) p tilt =
  let u name = Gl.uniform_if_used gl p name in
  gl##uniform1i (u "u_heights") unit_;
  match tilt with
  | None -> gl##uniform1i (u "u_tilted") 0
  | Some t ->
      gl##uniform1i (u "u_tilted") 1;
      gl##uniformMatrix4fv (u "u_tilt") Js._false
        (Js.array (Array.map Js.float t.matrix));
      let three name (x, y, z) =
        gl##uniform3f (u name) (Js.float x) (Js.float y) (Js.float z)
      in
      gl##uniform1i (u "u_layers") (List.length t.layers);
      List.iteri
        (fun i ((x, y), above) ->
          let name = Printf.sprintf "%s[%d]" in
          three (name "u_height_x" i) x;
          three (name "u_height_y" i) y;
          gl##uniform1f (u (name "u_above" i)) (Js.float above))
        t.layers;
      let x, y, z = t.eye in
      gl##uniform3f (u "u_eye") (Js.float x) (Js.float y) (Js.float z);
      gl##activeTexture (gl##._TEXTURE0 + unit_);
      gl##bindTexture gl##._TEXTURE_2D_ARRAY_ t.heights;
      gl##activeTexture gl##._TEXTURE0
