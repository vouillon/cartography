open Js_of_ocaml

type t = {
  matrix : float array;
  heights : WebGL.texture Js.t;
  map : float * float * float * float;
  eye : float * float * float;
}

let unit_ = 8

let glsl =
  {|uniform mediump int u_tilted;
uniform highp mat4 u_tilt;
uniform highp sampler2D u_heights;
uniform highp vec4 u_height_map;
uniform highp vec3 u_eye;
highp float ground(highp vec2 p) {
  return textureLod(u_heights, p * u_height_map.xy + u_height_map.zw, 0.0).r;
}
// From the clip space of the view from above, and metres over the ground
highp vec4 tilted(highp vec2 p, highp float metres) {
  return u_tilt * vec4(p, ground(p) + metres, 1.0);
}
// Behind a hill
bool hidden(highp vec2 p) {
  highp vec3 a = vec3(p, ground(p));
  a.z += 0.01 * u_eye.z;
  for (int i = 1; i <= 16; i++) {
    highp float t = 0.7 * float(i * i) / 256.0;
    highp vec3 q = mix(a, u_eye, t);
    if (ground(q.xy) > q.z) return true;
  }
  return false;
}
|}

(* From the ground, as the screen when seen from above: CSS pixels to the right, up and
   above, from the centre. *)
let make (cam : Camera.t) ~half_width ~half_height ~y ~px_per_metre ~heights
    ~height_view:(hw, hh, hy) =
  let d = Camera.eye_distance cam in
  let c = cam.tcos and s = cam.tsin in
  let near = 0.05 *. d and far = 12. *. d in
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
    map =
      ( half_width /. hw /. 2.,
        half_height /. hh /. 2.,
        0.5,
        0.5 +. ((y -. hy) /. hh /. 2.) );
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
      let x, y, z, w = t.map in
      gl##uniform4f (u "u_height_map") (Js.float x) (Js.float y) (Js.float z)
        (Js.float w);
      let x, y, z = t.eye in
      gl##uniform3f (u "u_eye") (Js.float x) (Js.float y) (Js.float z);
      gl##activeTexture (gl##._TEXTURE0 + unit_);
      gl##bindTexture gl##._TEXTURE_2D_ t.heights;
      gl##activeTexture gl##._TEXTURE0
