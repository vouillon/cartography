open Js_of_ocaml
open Map_format

let fill_vertex =
  {|#version 300 es
in vec2 a_pos;
uniform vec2 u_centre;  // view centre, Mercator metres from the pack origin
uniform vec2 u_scale;   // clip units per Mercator metre
void main() {
  gl_Position = vec4((a_pos - u_centre) * u_scale, 0.0, 1.0);
}
|}

let fill_fragment =
  {|#version 300 es
precision mediump float;
uniform vec4 u_colour;  // premultiplied
out vec4 o_colour;
void main() { o_colour = u_colour; }
|}

(* Vertex pulling: no vertex attribute. Vertex k of a batch belongs to segment
   u_first + k / 6, whose endpoints are points of line_xy read from a texture
   (u_points, RG32F, u_width texels per row); k % 6 is one of the 6 corners of the two
   triangles of its quad. *)
let line_vertex =
  {|#version 300 es
uniform highp sampler2D u_points;
uniform int u_width;
uniform int u_first;
uniform vec2 u_centre;         // view centre, Mercator metres from the pack origin
uniform float u_ppu;           // device pixels per Mercator metre
uniform vec2 u_half_viewport;  // half the drawing buffer, device pixels
uniform float u_half_width;    // device pixels
out vec2 v_pos;                // position in the segment frame: along, across (pixels)
flat out float v_len;
const int corners[6] = int[6](0, 1, 2, 2, 1, 3);
vec2 point(int i) { return texelFetch(u_points, ivec2(i % u_width, i / u_width), 0).xy; }
void main() {
  int seg = u_first + gl_VertexID / 6;
  int corner = corners[gl_VertexID % 6];  // bit 0: end (a or b), bit 1: side
  vec2 a = point(seg);
  vec2 b = point(seg + 1);
  if (abs(a.x) > 1e29 || abs(b.x) > 1e29) {  // a break point: no segment
    gl_Position = vec4(2.0, 2.0, 2.0, 1.0);
    v_pos = vec2(0.0);
    v_len = 0.0;
    return;
  }
  vec2 pa = (a - u_centre) * u_ppu;
  vec2 pb = (b - u_centre) * u_ppu;
  vec2 d = pb - pa;
  float len = length(d);
  vec2 t = len > 1e-6 ? d / len : vec2(1.0, 0.0);
  vec2 n = vec2(-t.y, t.x);
  float r = u_half_width + 1.0;
  bool at_b = (corner & 1) == 1;
  float side = (corner & 2) == 2 ? 1.0 : -1.0;
  vec2 p = (at_b ? pb + t * r : pa - t * r) + n * (side * r);
  v_pos = vec2(at_b ? len + r : -r, side * r);
  v_len = len;
  gl_Position = vec4(p / u_half_viewport, 0.0, 1.0);
}
|}

let line_fragment =
  {|#version 300 es
precision highp float;
in vec2 v_pos;
flat in float v_len;
uniform vec4 u_colour;  // premultiplied
uniform float u_half_width;
out vec4 o_colour;
void main() {
  float d = length(vec2(v_pos.x - clamp(v_pos.x, 0.0, v_len), v_pos.y));
  float alpha = clamp(u_half_width + 0.5 - d, 0.0, 1.0);
  if (alpha <= 0.0) discard;
  o_colour = u_colour * alpha;
}
|}

type fill_program = {
  fp : WebGL.program Js.t;
  f_centre : [ `vec2 ] WebGL.uniformLocation Js.t;
  f_scale : [ `vec2 ] WebGL.uniformLocation Js.t;
  f_colour : [ `vec4 ] WebGL.uniformLocation Js.t;
}

type line_program = {
  lp : WebGL.program Js.t;
  l_points : int WebGL.uniformLocation Js.t;
  l_width : int WebGL.uniformLocation Js.t;
  l_first : int WebGL.uniformLocation Js.t;
  l_centre : [ `vec2 ] WebGL.uniformLocation Js.t;
  l_ppu : Js.number_t WebGL.uniformLocation Js.t;
  l_half_viewport : [ `vec2 ] WebGL.uniformLocation Js.t;
  l_half_width : Js.number_t WebGL.uniformLocation Js.t;
  l_colour : [ `vec4 ] WebGL.uniformLocation Js.t;
}

type overlay_batch = { first : int; count : int; colour : Map_pack.colour; width_px : float }

type overlay = {
  o_texture : WebGL.texture Js.t;
  o_width : int;
  o_capacity : int;
  mutable o_batches : overlay_batch list;
}

type t = {
  gl : Gl.ctx;
  pack : Map_pack.t;
  mutable overlays : overlay list;
  fill : fill_program;
  line : line_program;
  fill_vao : WebGL2.vertexArrayObject Js.t;
  line_vao : WebGL2.vertexArrayObject Js.t;
  points : WebGL.texture Js.t;
  points_width : int;
  mutable kinds : Map_pack.kind list;
}

type stats = { draw_calls : int; triangles : int; segments : int }

let gl t = t.gl
let set_kinds t k = t.kinds <- k

(* Points as an RG32F texture of [width] texels per row, [capacity] points. *)
let texture_width (gl : Gl.ctx) = min 4096 (gl##getParameter gl##._MAX_TEXTURE_SIZE_)

let points_storage (gl : Gl.ctx) ~width ~capacity =
  let rows = max 1 ((capacity + width - 1) / width) in
  let tex = gl##createTexture in
  gl##bindTexture gl##._TEXTURE_2D_ tex;
  gl##texStorage2D gl##._TEXTURE_2D_ 1 gl##._RG32F_ width rows;
  List.iter
    (fun (p, v) -> gl##texParameteri gl##._TEXTURE_2D_ p v)
    [ (gl##._TEXTURE_MIN_FILTER_, gl##._NEAREST); (gl##._TEXTURE_MAG_FILTER_, gl##._NEAREST) ];
  tex

(* Uploads the first [n] points of [view] (x, y interleaved) into the bound texture,
   row by row from the same typed array (srcOffset: no copy, no padding). *)
let upload_points (gl : Gl.ctx) ~width view n =
  (* FLOAT as a texel type: missing from the binding's pixelType constants. *)
  let float_texels : WebGL.pixelType = Js.Unsafe.get gl (Js.string "FLOAT") in
  let full = n / width in
  if full > 0 then
    gl##texSubImage2D_withOffset gl##._TEXTURE_2D_ 0 0 0 width full gl##._RG_ float_texels view 0;
  if n mod width > 0 then
    gl##texSubImage2D_withOffset gl##._TEXTURE_2D_ 0 0 full (n mod width) 1 gl##._RG_ float_texels view
      (2 * full * width)

(* line_xy as a texture, uploaded from the pack's typed array. *)
let points_texture (gl : Gl.ctx) (xy : Map_pack.float32s) =
  let n = Bigarray.Array1.dim xy / 2 in
  let width = texture_width gl in
  let tex = points_storage gl ~width ~capacity:n in
  upload_points gl ~width (Gl.typed_array Typed_array.Float32 xy) n;
  (width, tex)

let create (gl : Gl.ctx) (pack : Map_pack.t) =
  let fp = Gl.program gl ~name:"fill" ~vertex:fill_vertex ~fragment:fill_fragment in
  let fill =
    {
      fp;
      f_centre = Gl.uniform gl fp "u_centre";
      f_scale = Gl.uniform gl fp "u_scale";
      f_colour = Gl.uniform gl fp "u_colour";
    }
  in
  let lp = Gl.program gl ~name:"line" ~vertex:line_vertex ~fragment:line_fragment in
  let line =
    {
      lp;
      l_points = Gl.uniform gl lp "u_points";
      l_width = Gl.uniform gl lp "u_width";
      l_first = Gl.uniform gl lp "u_first";
      l_centre = Gl.uniform gl lp "u_centre";
      l_ppu = Gl.uniform gl lp "u_ppu";
      l_half_viewport = Gl.uniform gl lp "u_half_viewport";
      l_half_width = Gl.uniform gl lp "u_half_width";
      l_colour = Gl.uniform gl lp "u_colour";
    }
  in
  (* The buffers are uploaded from the typed arrays behind the pack's Bigarrays, which
     are views into the fetched file: no copy on our side. *)
  let fill_vao = gl##createVertexArray in
  gl##bindVertexArray fill_vao;
  ignore (Gl.static_buffer gl gl##._ARRAY_BUFFER_ (Gl.typed_array Typed_array.Float32 pack.fill_xy));
  let a_pos = Gl.attrib gl fp "a_pos" in
  gl##enableVertexAttribArray a_pos;
  gl##vertexAttribPointer a_pos 2 gl##._FLOAT Js._false 8 0;
  ignore
    (Gl.static_buffer gl gl##._ELEMENT_ARRAY_BUFFER_
       (Gl.typed_array Typed_array.Int32_signed pack.fill_idx));
  let line_vao = gl##createVertexArray in
  let points_width, points = points_texture gl pack.line_xy in
  gl##bindVertexArray_ Js.null;
  Gl.check gl "uploading the pack";
  {
    gl;
    pack;
    overlays = [];
    fill;
    line;
    fill_vao;
    line_vao;
    points;
    points_width;
    kinds = [ Triangles; Segments ];
  }

let overlay t ~capacity =
  let gl = t.gl in
  let width = texture_width gl in
  let o =
    { o_texture = points_storage gl ~width ~capacity; o_width = width; o_capacity = capacity; o_batches = [] }
  in
  Gl.check gl "creating an overlay";
  t.overlays <- t.overlays @ [ o ];
  o

let set_overlay_points t o view ~points =
  if points > o.o_capacity then invalid_arg "Renderer.set_overlay_points: over capacity";
  let gl = t.gl in
  gl##bindTexture gl##._TEXTURE_2D_ o.o_texture;
  upload_points gl ~width:o.o_width view points;
  Gl.check gl "uploading overlay points"

let set_overlay_batches o batches = o.o_batches <- batches

let premultiplied (c : Map_pack.colour) = (c.r *. c.a, c.g *. c.a, c.b *. c.a, c.a)

let draw t (cam : Camera.t) =
  let gl = t.gl in
  let w = Float.round (cam.width *. cam.dpr) and h = Float.round (cam.height *. cam.dpr) in
  gl##viewport 0 0 (int_of_float w) (int_of_float h);
  let r, g, b, a = premultiplied t.pack.background in
  gl##clearColor (Js.float r) (Js.float g) (Js.float b) (Js.float a);
  gl##clear gl##._COLOR_BUFFER_BIT_;
  gl##enable gl##._BLEND;
  gl##blendFunc gl##._ONE gl##._ONE_MINUS_SRC_ALPHA_;
  let ppu = Camera.pixels_per_unit cam *. cam.dpr in
  let cx = Js.float cam.cx and cy = Js.float cam.cy in
  let colour loc c =
    let r, g, b, a = premultiplied c in
    gl##uniform4f loc (Js.float r) (Js.float g) (Js.float b) (Js.float a)
  in
  let calls = ref 0 and triangles = ref 0 and segments = ref 0 in
  let current = ref `None in
  let use p =
    if !current <> p then begin
      current := p;
      match p with
      | `Fill ->
          gl##useProgram t.fill.fp;
          gl##bindVertexArray t.fill_vao;
          gl##uniform2f t.fill.f_centre cx cy;
          gl##uniform2f t.fill.f_scale (Js.float (2. *. ppu /. w)) (Js.float (2. *. ppu /. h))
      | `Line ->
          gl##useProgram t.line.lp;
          gl##bindVertexArray t.line_vao;
          gl##activeTexture gl##._TEXTURE0;
          gl##bindTexture gl##._TEXTURE_2D_ t.points;
          gl##uniform1i t.line.l_points 0;
          gl##uniform1i t.line.l_width t.points_width;
          gl##uniform2f t.line.l_centre cx cy;
          gl##uniform1f t.line.l_ppu (Js.float ppu);
          gl##uniform2f t.line.l_half_viewport (Js.float (w /. 2.)) (Js.float (h /. 2.))
      | `None -> ()
    end
  in
  Array.iter
    (fun (bt : Map_pack.batch) ->
      if cam.zoom >= bt.paint.min_zoom && List.mem bt.kind t.kinds then
        match bt.kind with
        | Triangles when bt.count > 0 ->
            use `Fill;
            colour t.fill.f_colour bt.paint.colour;
            gl##drawElements gl##._TRIANGLES bt.count gl##._UNSIGNED_INT_ (4 * bt.first);
            incr calls;
            triangles := !triangles + (bt.count / 3)
        | Segments when bt.count > 1 ->
            use `Line;
            colour t.line.l_colour bt.paint.colour;
            let px = Map_pack.width_px t.pack.frame bt.paint ~zoom:cam.zoom *. cam.dpr in
            gl##uniform1f t.line.l_half_width (Js.float (px /. 2.));
            gl##uniform1i t.line.l_first bt.first;
            gl##drawArrays gl##._TRIANGLES 0 (6 * (bt.count - 1));
            incr calls;
            segments := !segments + bt.count - 1
        | _ -> ())
    t.pack.batches;
  (* Overlays: dynamic polylines on top, each from its own points texture, with the
     line program. *)
  List.iter
    (fun o ->
      List.iter
        (fun b ->
          if b.count > 1 then begin
            use `Line;
            gl##bindTexture gl##._TEXTURE_2D_ o.o_texture;
            gl##uniform1i t.line.l_width o.o_width;
            colour t.line.l_colour b.colour;
            gl##uniform1f t.line.l_half_width (Js.float (b.width_px *. cam.dpr /. 2.));
            gl##uniform1i t.line.l_first b.first;
            gl##drawArrays gl##._TRIANGLES 0 (6 * (b.count - 1));
            incr calls;
            segments := !segments + b.count - 1;
            (* The next static batch must rebind the pack's texture. *)
            current := `None
          end)
        o.o_batches)
    t.overlays;
  gl##bindVertexArray_ Js.null;
  Gl.check gl "drawing";
  { draw_calls = !calls; triangles = !triangles; segments = !segments }
