open Js_of_ocaml
open Map_format

(* Draw the native tile directly, including when overzoomed. Adjacent quads
   share endpoints computed in double precision before conversion to clip space. *)
let vertex =
  {|#version 300 es
uniform vec4 u_bounds;
out vec2 uv;
void main() {
  uv = vec2(gl_VertexID & 1, gl_VertexID >> 1);
  gl_Position = vec4(mix(u_bounds.xy, u_bounds.zw, uv), 0., 1.);
}
|}

let fragment =
  {|#version 300 es
precision highp float;
precision highp int;
uniform highp usampler2DArray u_grid;
uniform int u_slot;
uniform vec2 u_height; // base, step in metres
uniform vec3 u_scale;  // top Mercator ordinate (radians), span, texels/equatorial metre
uniform vec3 u_style;  // exaggeration, minor interval, device pixel ratio
in vec2 uv;
out vec4 colour;

void weights(float t, out vec4 w, out vec4 dw) {
  float s = 1. - t, t2 = t*t, t3 = t2*t;
  w = vec4(s*s*s, 3.*t3 - 6.*t2 + 4., -3.*t3 + 3.*t2 + 3.*t + 1., t3) / 6.;
  dw = 0.5 * vec4(-s*s, 3.*t2 - 4.*t, -3.*t2 + 2.*t + 1., t2);
}

// Evaluate the cubic B-spline and its two partials in metres per texel.
// At p=258 the last cell has t=1, so even the zero-weight tap stays in bounds.
vec3 surface(vec2 p) {
  ivec2 i = clamp(ivec2(floor(p)), ivec2(2), ivec2(257));
  vec2 f = p - vec2(i);
  vec4 wx, dx, wy, dy, rows, slopes;
  weights(f.x, wx, dx);
  weights(f.y, wy, dy);
  for (int j = 0; j < 4; j++) {
    vec4 h;
    for (int k = 0; k < 4; k++)
      h[k] = float(texelFetch(u_grid, ivec3(i + ivec2(k-1, j-1), u_slot), 0).r);
    rows[j] = dot(h, wx);
    slopes[j] = dot(h, dx);
  }
  return vec3(u_height.x, 0., 0.) +
    u_height.y * vec3(dot(rows, wy), dot(slopes, wy), dot(rows, dy));
}

vec4 shade(vec3 n) {
  // SW, W, NW and N, weighted by the squared slope in each direction.
  vec4 d = vec4(-0.707107*(n.x+n.y), -n.x, 0.707107*(n.y-n.x), n.y);
  vec4 w = d*d * vec4(0.85, 1., 1.15, 1.) + 1e-6;
  const float alt = 0.65;
  vec4 light = clamp(d*cos(alt) + n.z*sin(alt), 0., 1.);
  float delta = dot(light, w)/dot(w, vec4(1.)) - sin(alt);
  float lit = 0.34 * max(0., delta/(1.-sin(alt)));
  float dark = 0.45 * max(0., -delta/sin(alt));
  const vec3 shadow = vec3(0.16, 0.20, 0.29);
  vec4 relief = vec4(lit*vec3(1., 0.98, 0.89) + dark*shadow, lit+dark);
  float cliff = 0.22 * smoothstep(0.08, 0.72, 1.-n.z);
  return cliff*vec4(shadow*0.55, 1.) + (1.-cliff)*relief;
}

float line(float z, float grad, float interval, float width, vec2 cliff) {
  float slope = grad / interval;
  float fade = smoothstep(0.001, 0.004, slope) * (1.-smoothstep(cliff.x, cliff.y, slope));
  float dist = abs(fract(z/interval + 0.5)-0.5) * interval / max(grad, 1e-5);
  float radius = 0.5 * width * u_style.z;
  return fade * (1.-smoothstep(radius-0.5, radius+0.5, dist));
}

void main() {
  vec2 p = 2. + 256.*uv;
  vec3 h = surface(p);
  float invMetres = u_scale.z * cosh(u_scale.x - u_scale.y * uv.y);
  vec2 slope = h.yz * invMetres * u_style.x;
  colour = shade(normalize(vec3(-slope.x, slope.y, 1.)));
  if (u_style.y > 0.) {
    float grad = length(vec2(dot(h.yz, dFdx(p)), dot(h.yz, dFdy(p))));
    float major = line(h.x, grad, 5.*u_style.y, 1.45, vec2(0.25, 0.50));
    float minor = line(h.x, grad, u_style.y, 0.85, vec2(0.18, 0.35));
    float a = major*0.66 + (1.-major)*minor*0.40;
    colour = vec4(vec3(0.43, 0.26, 0.13)*a, a) + (1.-a)*colour;
  }
}
|}

type tile = {
  z : int;
  x : int;
  y : int;
  slot : int;
  base : float;
  step : float;
}

type layer = {
  program : WebGL.program Js.t;
  texture : WebGL.texture Js.t;
  bounds : [ `vec4 ] WebGL.uniformLocation Js.t;
  height : [ `vec2 ] WebGL.uniformLocation Js.t;
  scale : [ `vec3 ] WebGL.uniformLocation Js.t;
  style : [ `vec3 ] WebGL.uniformLocation Js.t;
  slot : int WebGL.uniformLocation Js.t;
  tiles : tile array;
  lo : int;
  hi : int;
}

type state = Loading | Loaded of layer | Empty
type t = { gl : Gl.ctx; mutable state : state; on_change : unit -> unit }

let settled t = t.state != Loading
let ready t = match t.state with Loaded _ -> true | _ -> false
let field o name = Js.Unsafe.get o (Js.string name)
let number o name = Js.float_of_number (field o name)
let int o name = int_of_float (number o name)

let upload t msg =
  let gl = t.gl in
  let slices : Typed_array.uint16Array Js.t array =
    Js.to_array (field msg "slices")
  in
  let count = Array.length slices in
  if count = 0 then (
    t.state <- Empty;
    t.on_change ())
  else begin
    let tiles =
      Array.map
        (fun v ->
          {
            z = int v "z";
            x = int v "x";
            y = int v "y";
            slot = int v "slot";
            base = number v "base";
            step = number v "step";
          })
        (Js.to_array (field msg "tiles"))
    in
    let program = Gl.program gl ~name:"relief" ~vertex ~fragment in
    let uniform name = Gl.uniform gl program name in
    gl##useProgram program;
    gl##uniform1i (uniform "u_grid") 0;
    let texture = gl##createTexture in
    let layer =
      {
        program;
        texture;
        tiles;
        lo = int msg "min";
        hi = int msg "max";
        bounds = uniform "u_bounds";
        height = uniform "u_height";
        scale = uniform "u_scale";
        style = uniform "u_style";
        slot = uniform "u_slot";
      }
    in
    let target = gl##._TEXTURE_2D_ARRAY_ in
    let bind () =
      gl##activeTexture gl##._TEXTURE0;
      gl##bindTexture target texture
    in
    bind ();
    gl##texStorage3D target 1 gl##._R16UI_ 260 260 count;
    List.iter
      (fun (p, v) -> gl##texParameteri target p v)
      [
        (gl##._TEXTURE_MIN_FILTER_, gl##._NEAREST);
        (gl##._TEXTURE_MAG_FILTER_, gl##._NEAREST);
      ];
    List.iter
      (fun p -> gl##texParameteri target p gl##._CLAMP_TO_EDGE_)
      [ gl##._TEXTURE_WRAP_S_; gl##._TEXTURE_WRAP_T_ ];
    let ushort : WebGL.pixelType = field gl "UNSIGNED_SHORT" in
    let rec batch first =
      bind ();
      let stop = min (first + 4) count in
      for i = first to stop - 1 do
        gl##texSubImage3D_fromView target 0 0 0 i 260 260 1 gl##._RED_INTEGER_
          ushort slices.(i)
      done;
      if stop = count then (
        Gl.check gl "DEM upload";
        t.state <- Loaded layer;
        t.on_change ())
      else
        ignore
          (Dom_html.window##requestAnimationFrame
             (Js.wrap_callback (fun _ -> batch stop)))
    in
    batch 0
  end

let create gl ~store ~url ~on_change =
  let t = { gl; state = Loading; on_change } in
  let fail reason =
    t.state <- Empty;
    Gl.report ("relief: " ^ reason);
    on_change ()
  in
  (* Small regional packs are stored atomically under their URL, like manifests. *)
  ignore
    (Store.fetch_manifest store url
    |> Promise.map (fun (m : Store.manifest) ->
        let inj = Js.Unsafe.inject in
        let worker =
          Js.Unsafe.new_obj
            (field Js.Unsafe.global "Worker")
            [| inj (Js.string "dem_worker.js") |]
        in
        let stop () = ignore (Js.Unsafe.meth_call worker "terminate" [||]) in
        let message ev =
          stop ();
          let msg = field ev "data" in
          let error = field msg "error" in
          if Js.Unsafe.equals error Js.null then
            try upload t msg with Failure s -> fail s
          else fail (Js.to_string error)
        in
        Js.Unsafe.set worker "onmessage" (Js.wrap_callback message);
        Js.Unsafe.set worker "onerror"
          (Js.wrap_callback (fun _ ->
               stop ();
               fail "worker failed"));
        ignore
          (Js.Unsafe.meth_call worker "postMessage"
             [| inj m.buf; inj (Js.array [| m.buf |]) |]))
    |> Promise.catch (fun _ ->
        fail ("could not load " ^ url);
        Promise.resolve ()));
  t

let draw t (frame : Map_pack.frame) (cam : Camera.t) =
  match t.state with
  | Loading | Empty -> 0
  | Loaded l ->
      let gl = t.gl in
      let z = max l.lo (min l.hi (int_of_float cam.zoom)) in
      let span = 2. *. Float.pi /. float (1 lsl z) in
      let size = Mercator.radius *. span in
      let cx = ((cam.cx +. frame.origin_x) /. size) +. (float (1 lsl z) /. 2.)
      and cy =
        (float (1 lsl z) /. 2.) -. ((cam.cy +. frame.origin_y) /. size)
      in
      let px = size *. Camera.pixels_per_unit cam *. cam.dpr in
      let sx = 2. *. px /. Float.round (cam.width *. cam.dpr)
      and sy = 2. *. px /. Float.round (cam.height *. cam.dpr) in
      let ex, interval =
        match int_of_float cam.zoom with
        | n when n < 9 -> (1.5, 0.)
        | 9 | 10 -> (1.5, 100.)
        | 11 | 12 -> (1.3, 50.)
        | 13 | 14 -> (1.15, 20.)
        | _ -> (1., 10.)
      in
      gl##useProgram l.program;
      gl##bindVertexArray_ Js.null;
      gl##activeTexture gl##._TEXTURE0;
      gl##bindTexture gl##._TEXTURE_2D_ARRAY_ l.texture;
      gl##uniform3f l.style (Js.float ex) (Js.float interval) (Js.float cam.dpr);
      let calls = ref 0 in
      Array.iter
        (fun (tile : tile) ->
          if tile.z = z then begin
            let x i = (float i -. cx) *. sx and y j = (cy -. float j) *. sy in
            let left = x tile.x
            and right = x (tile.x + 1)
            and top = y tile.y
            and bottom = y (tile.y + 1) in
            if left <. 1. && right >. -1. && bottom <. 1. && top >. -1. then begin
              gl##uniform4f l.bounds (Js.float left) (Js.float top)
                (Js.float right) (Js.float bottom);
              gl##uniform2f l.height (Js.float tile.base) (Js.float tile.step);
              gl##uniform3f l.scale
                (Js.float (Float.pi -. (float tile.y *. span)))
                (Js.float span)
                (Js.float (256. /. size));
              gl##uniform1i l.slot tile.slot;
              gl##drawArrays gl##._TRIANGLE_STRIP_ 0 4;
              incr calls
            end
          end)
        l.tiles;
      !calls
