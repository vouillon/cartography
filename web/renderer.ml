open Js_of_ocaml
open Map_format

let fill_vertex =
  {|#version 300 es
in vec2 a_pos;
uniform vec2 u_centre;  // view centre, Mercator metres from the pack origin
uniform mat2 u_scale;   // clip units per Mercator metre, turned by the bearing
void main() {
  gl_Position = vec4(u_scale * (a_pos - u_centre), 0.0, 1.0);
}
|}

let fill_fragment =
  {|#version 300 es
precision mediump float;
uniform vec4 u_colour;  // premultiplied
out vec4 o_colour;
void main() { o_colour = u_colour; }
|}

type fill_program = {
  fp : WebGL.program Js.t;
  f_centre : [ `vec2 ] WebGL.uniformLocation Js.t;
  f_scale : [ `mat2 ] WebGL.uniformLocation Js.t;
  f_colour : [ `vec4 ] WebGL.uniformLocation Js.t;
}

type t = {
  gl : Gl.ctx;
  pack : Map_pack.t;
  overlays : Overlay.t;
  fill : fill_program;
  line : Line_program.t;
  fill_vao : WebGL2.vertexArrayObject Js.t;
  points : WebGL.texture Js.t;
  points_width : int;
  mutable kinds : Map_pack.kind list;
}

type stats = { draw_calls : int; triangles : int; segments : int }

let gl t = t.gl
let set_kinds t k = t.kinds <- k
let overlays t = t.overlays

let create (gl : Gl.ctx) (pack : Map_pack.t) =
  let fp =
    Gl.program gl ~name:"fill" ~vertex:fill_vertex ~fragment:fill_fragment
  in
  let fill =
    {
      fp;
      f_centre = Gl.uniform gl fp "u_centre";
      f_scale = Gl.uniform gl fp "u_scale";
      f_colour = Gl.uniform gl fp "u_colour";
    }
  in
  let line = Line_program.create gl in
  (* The buffers are uploaded from the typed arrays behind the pack's Bigarrays, which
     are views into the fetched file: no copy on our side. *)
  let fill_vao = gl##createVertexArray in
  gl##bindVertexArray fill_vao;
  ignore
    (Gl.static_buffer gl gl##._ARRAY_BUFFER_
       (Gl.typed_array Typed_array.Float32 pack.fill_xy));
  let a_pos = Gl.attrib gl fp "a_pos" in
  gl##enableVertexAttribArray a_pos;
  gl##vertexAttribPointer a_pos 2 gl##._FLOAT Js._false 8 0;
  ignore
    (Gl.static_buffer gl
       gl##._ELEMENT_ARRAY_BUFFER_
       (Gl.typed_array Typed_array.Int32_signed pack.fill_idx));
  let points_width = Line_program.max_width gl in
  let points = Line_program.texture gl ~width:points_width pack.line_xy in
  gl##bindVertexArray_ Js.null;
  Gl.check gl "uploading the pack";
  {
    gl;
    pack;
    overlays = Overlay.create gl;
    fill;
    line;
    fill_vao;
    points;
    points_width;
    kinds = [ Triangles; Segments ];
  }

let premultiplied = Line_program.premultiplied

let draw t (cam : Camera.t) =
  let gl = t.gl in
  let bw = gl##.drawingBufferWidth and bh = gl##.drawingBufferHeight in
  let w = float bw and h = float bh in
  gl##viewport 0 0 bw bh;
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
  let current = ref `None and fill_set = ref false and line_set = ref false in
  let use p =
    if !current != p then begin
      current := p;
      match p with
      | `Fill ->
          gl##useProgram t.fill.fp;
          gl##bindVertexArray t.fill_vao;
          if not !fill_set then begin
            gl##uniform2f t.fill.f_centre cx cy;
            Gl.turned_scale gl t.fill.f_scale ~cos:cam.cos ~sin:cam.sin
              ~sx:(2. *. ppu /. w)
              ~sy:(2. *. ppu /. h);
            fill_set := true
          end
      | `Line ->
          Line_program.use t.line ~ppu ~rotation:(cam.cos, cam.sin) ~w ~h;
          Line_program.bind_points t.line ~texture:t.points
            ~width:t.points_width;
          if not !line_set then begin
            Line_program.set_centre t.line cam.cx cam.cy;
            line_set := true
          end
      | `None -> ()
    end
  in
  Array.iter
    (fun (bt : Map_pack.batch) ->
      if cam.zoom >=. bt.paint.min_zoom && List.memq bt.kind t.kinds then
        let o = Map_pack.opacity bt.paint ~zoom:cam.zoom in
        let c = bt.paint.colour in
        let c = if o >=. 1. then c else { c with a = c.a *. o } in
        match bt.kind with
        | Triangles when bt.count > 0 ->
            use `Fill;
            colour t.fill.f_colour c;
            gl##drawElements gl##._TRIANGLES bt.count gl##._UNSIGNED_INT_
              (4 * bt.first);
            incr calls;
            triangles := !triangles + (bt.count / 3)
        | Segments when bt.count > 1 ->
            use `Line;
            let px =
              Map_pack.width_px t.pack.frame bt.paint ~zoom:cam.zoom *. cam.dpr
            in
            Line_program.draw t.line ~first:bt.first ~count:bt.count ~colour:c
              ~half_width:(px /. 2.);
            incr calls;
            segments := !segments + bt.count - 1
        | _ -> ())
    t.pack.batches;
  let oc, os = Overlay.draw t.overlays t.line cam ~ppu ~w ~h in
  gl##bindVertexArray_ Js.null;
  Gl.check gl "drawing";
  {
    draw_calls = !calls + oc;
    triangles = !triangles;
    segments = !segments + os;
  }
