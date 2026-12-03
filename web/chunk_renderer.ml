open Js_of_ocaml
open Map_format

let fill_vertex =
  {|#version 300 es
uniform highp sampler2D u_points;
uniform int u_width;
uniform vec2 u_centre;  // view centre, Mercator metres from the chunk's origin
uniform vec2 u_scale;   // clip units per Mercator metre
void main() {
  vec2 p = texelFetch(u_points, ivec2(gl_VertexID % u_width, gl_VertexID / u_width), 0).xy;
  gl_Position = vec4((p - u_centre) * u_scale, 0.0, 1.0);
}
|}

let fill_fragment =
  {|#version 300 es
precision mediump float;
uniform vec4 u_colour;  // premultiplied
out vec4 o_colour;
void main() { o_colour = u_colour; }
|}

(* The cover quad of stencil-then-cover: a rectangle in clip coordinates. *)
let cover_vertex =
  {|#version 300 es
uniform vec4 u_rect;  // x0, y0, x1, y1
void main() {
  gl_Position = vec4((gl_VertexID & 1) == 1 ? u_rect.z : u_rect.x, (gl_VertexID & 2) == 2 ? u_rect.w : u_rect.y, 0.0, 1.0);
}
|}

type fill = Triangles | Triangles_coded | Stencil
type fans = Fan_indices | Multi_draw
type decoder = Direct | Via_bytes | Wasm of Tri_wasm.t

type fill_program = {
  fp : WebGL.program Js.t;
  f_points : int WebGL.uniformLocation Js.t;
  f_width : int WebGL.uniformLocation Js.t;
  f_centre : [ `vec2 ] WebGL.uniformLocation Js.t;
  f_scale : [ `vec2 ] WebGL.uniformLocation Js.t;
  f_colour : [ `vec4 ] WebGL.uniformLocation Js.t;
}

type cover_program = {
  cp : WebGL.program Js.t;
  c_rect : [ `vec4 ] WebGL.uniformLocation Js.t;
  c_colour : [ `vec4 ] WebGL.uniformLocation Js.t;
}

type chunk = {
  index : int;
  tier : int;
  origin_x : float;
  origin_y : float;
  box : Map_chunk.box;
  texture : WebGL.texture Js.t;
  width : int;
  elements : (WebGL.buffer Js.t * WebGL.dataType * int) option;  (** Buffer, type, bytes per index. *)
  ring_first : Typed_array.int32Array Js.t;
  ring_count : Typed_array.int32Array Js.t;
  fan_elements : (WebGL.buffer Js.t * WebGL.dataType * int) option;
  fan_ranges : (int * int) array;  (** By group key: first index and count in [fan_elements]. *)
  groups : Map_chunk.group option array;  (** By [cls * buckets + bucket]. *)
  bytes : int;
}

type t = {
  gl : Gl.ctx;
  manifest : Map_manifest.t;
  fill : fill;
  fans : fans;
  fp : fill_program;
  cover : cover_program;
  line : Line_program.t;
  vao : WebGL2.vertexArrayObject Js.t;
  overlays : Overlay.t;
  multi : Js.Unsafe.any option;  (** WEBGL_multi_draw *)
  decoder : decoder;
  mutable kinds : Map_pack.kind list;
  mutable layering : bool;
  mutable last_decode_ms : float;
  flat_layers : Map_manifest.layer array;  (** Sorted by style z: layering off. *)
}

let width = 1024

let now () = Js.to_float (Performance.performance##now)

let create ?(fans = Fan_indices) ?(decoder = Direct) (gl : Gl.ctx) (m : Map_manifest.t) ~fill =
  (match fill with
  | Triangles when not m.triangles -> failwith "this map has no triangle indices (see osmq render-chunks --fill)"
  | Triangles_coded when not m.coded -> failwith "this map has no coded triangles (built without --fill triangles-coded or all)"
  | Stencil when not m.rings -> failwith "this map has no rings (built with --fill triangles)"
  | _ -> ());
  let p = Gl.program gl ~name:"chunk fill" ~vertex:fill_vertex ~fragment:fill_fragment in
  let fp =
    {
      fp = p;
      f_points = Gl.uniform gl p "u_points";
      f_width = Gl.uniform gl p "u_width";
      f_centre = Gl.uniform gl p "u_centre";
      f_scale = Gl.uniform gl p "u_scale";
      f_colour = Gl.uniform gl p "u_colour";
    }
  in
  let c = Gl.program gl ~name:"cover" ~vertex:cover_vertex ~fragment:fill_fragment in
  let cover = { cp = c; c_rect = Gl.uniform gl c "u_rect"; c_colour = Gl.uniform gl c "u_colour" } in
  let multi = Js.Opt.to_option (gl##getExtension (Js.string "WEBGL_multi_draw")) |> Option.map Js.Unsafe.inject in
  let fans = if fans = Multi_draw && multi = None then Fan_indices else fans in
  let flat_layers =
    Array.to_list m.layers
    |> List.stable_sort (fun (a : Map_manifest.layer) b ->
        compare (a.z - (a.bucket * m.layer_step), a.cls, a.bucket) (b.z - (b.bucket * m.layer_step), b.cls, b.bucket))
    |> Array.of_list
  in
  {
    gl;
    manifest = m;
    fill;
    fans;
    fp;
    cover;
    line = Line_program.create gl;
    vao = gl##createVertexArray;
    overlays = Overlay.create gl;
    multi;
    decoder;
    kinds = [ Triangles; Segments ];
    layering = true;
    last_decode_ms = 0.;
    flat_layers;
  }

let fill t = t.fill
let last_decode_ms t = t.last_decode_ms
let overlays t = t.overlays
let set_kinds t k = t.kinds <- k
let set_layering t b = t.layering <- b
let multi_draw t = t.multi <> None
let fans t = t.fans
let bytes c = c.bytes
let index c = c.index
let tier c = c.tier

let upload ?raw t ~index (c : Map_chunk.t) =
  let gl = t.gl and m = t.manifest in
  let n = Map_chunk.points c in
  let texture = Line_program.texture gl ~width c.points in
  let tex_bytes = Line_program.texture_bytes ~width ~points:n in
  (* Coded triangles: decoded to an index buffer here, straight into a typed array (or
     into bytes, then copied: [decoder=bytes], to compare). *)
  t.last_decode_ms <- 0.;
  let indices : [ `Indices of Map_chunk.indices | `Bytes of Typed_array.arrayBufferView Js.t * bool ] =
    match t.fill with
    | Triangles_coded when Map_chunk.has_coded c ->
        let t0 = now () in
        let r =
          match (t.decoder, raw) with
          | Direct, _ | Wasm _, None -> `Indices (Tri_codec.decode c)
          | Via_bytes, _ ->
              let b = Tri_codec.decode_bytes c in
              `Bytes ((Typed_array.Bytes.to_uint8Array b :> Typed_array.arrayBufferView Js.t), n > Map_chunk.max_u16_points)
          | Wasm w, Some (buf, pos, len) ->
              `Bytes (Tri_wasm.decode w buf ~pos ~len ~indices:(3 * Map_chunk.triangle_count c))
        in
        t.last_decode_ms <- now () -. t0;
        r
    | _ -> `Indices c.indices
  in
  let elements =
    match (t.fill, indices) with
    | (Triangles | Triangles_coded), `Bytes (a, wide) ->
        gl##bindVertexArray t.vao;
        let b = Gl.static_buffer gl gl##._ELEMENT_ARRAY_BUFFER_ a in
        if wide then Some (b, gl##._UNSIGNED_INT_, 4) else Some (b, gl##._UNSIGNED_SHORT_, 2)
    | (Triangles | Triangles_coded), `Indices (Map_chunk.U16 a) ->
        gl##bindVertexArray t.vao;
        let b = Gl.static_buffer gl gl##._ELEMENT_ARRAY_BUFFER_ (Gl.typed_array Typed_array.Int16_unsigned a) in
        Some (b, gl##._UNSIGNED_SHORT_, 2)
    | (Triangles | Triangles_coded), `Indices (U32 a) ->
        gl##bindVertexArray t.vao;
        let b = Gl.static_buffer gl gl##._ELEMENT_ARRAY_BUFFER_ (Gl.typed_array Typed_array.Int32_signed a) in
        Some (b, gl##._UNSIGNED_INT_, 4)
    | _ -> None
  in
  gl##bindVertexArray_ Js.null;
  let copy a =
    if t.fill = Stencil && t.fans = Multi_draw then
      new%js Typed_array.int32Array_fromTypedArray (Gl.typed_array Typed_array.Int32_signed a)
    else new%js Typed_array.int32Array 0
  in
  let ring_first = copy c.ring_first and ring_count = copy c.ring_count in
  let keys = Array.length m.classes * m.buckets in
  let groups = Array.make keys None in
  Array.iter (fun (g : Map_chunk.group) -> groups.((g.cls * m.buckets) + g.bucket) <- Some g) c.groups;
  (* Stencil fans with an index buffer: each ring's points, then the primitive restart
     index (always on in WebGL2), one range per group. *)
  let fan_ranges = Array.make keys (0, 0) in
  let fan_elements =
    if t.fill <> Stencil || t.fans <> Fan_indices || not (Map_chunk.has_rings c) then None
    else begin
      let nr = Bigarray.Array1.dim c.ring_first in
      let total = ref 0 in
      for r = 0 to nr - 1 do
        total := !total + Int32.to_int c.ring_count.{r} + 1
      done;
      let small = n <= Map_chunk.max_u16_points in
      let a16 = Bigarray.Array1.create Bigarray.int16_unsigned Bigarray.c_layout (if small then !total else 0) in
      let a32 = Bigarray.Array1.create Bigarray.int32 Bigarray.c_layout (if small then 0 else !total) in
      let k = ref 0 in
      let put v =
        if small then Bigarray.Array1.unsafe_set a16 !k v else Bigarray.Array1.unsafe_set a32 !k (Int32.of_int v);
        incr k
      in
      Array.iter
        (fun (g : Map_chunk.group) ->
          let start = !k in
          for r = g.ring_first to g.ring_first + g.ring_count - 1 do
            let f = Int32.to_int c.ring_first.{r} in
            for v = f to f + Int32.to_int c.ring_count.{r} - 1 do
              put v
            done;
            put (if small then 0xffff else -1)
          done;
          fan_ranges.((g.cls * m.buckets) + g.bucket) <- (start, !k - start))
        c.groups;
      gl##bindVertexArray t.vao;
      let b =
        if small then Gl.static_buffer gl gl##._ELEMENT_ARRAY_BUFFER_ (Gl.typed_array Typed_array.Int16_unsigned a16)
        else Gl.static_buffer gl gl##._ELEMENT_ARRAY_BUFFER_ (Gl.typed_array Typed_array.Int32_signed a32)
      in
      gl##bindVertexArray_ Js.null;
      Some (b, (if small then gl##._UNSIGNED_SHORT_ else gl##._UNSIGNED_INT_), if small then 2 else 4)
    end
  in
  Gl.check gl "uploading a chunk";
  {
    index;
    tier = c.tier;
    origin_x = c.origin_x;
    origin_y = c.origin_y;
    box = c.box;
    texture;
    width;
    elements;
    ring_first;
    ring_count;
    fan_elements;
    fan_ranges;
    groups;
    bytes =
      tex_bytes
      + (match elements with Some (_, _, s) -> s * 3 * Map_chunk.triangle_count c | None -> 0)
      + (match fan_elements with
        | Some (_, _, s) -> s * Array.fold_left (fun a (_, n) -> a + n) 0 fan_ranges
        | None -> 0)
      + (8 * ring_first##.length);
  }

let free t c =
  let gl = t.gl in
  gl##deleteTexture c.texture;
  Option.iter (fun (b, _, _) -> gl##deleteBuffer b) c.elements;
  Option.iter (fun (b, _, _) -> gl##deleteBuffer b) c.fan_elements

(* ---- Drawing ---- *)

let int32_at a k = int_of_float (Js.float_of_number (Typed_array.unsafe_get a k))

let draw t (cam : Camera.t) passes =
  let gl = t.gl and m = t.manifest in
  let w = Float.round (cam.width *. cam.dpr) and h = Float.round (cam.height *. cam.dpr) in
  gl##viewport 0 0 (int_of_float w) (int_of_float h);
  let r, g, b, a = Line_program.premultiplied m.background in
  gl##clearColor (Js.float r) (Js.float g) (Js.float b) (Js.float a);
  if t.fill = Stencil then begin
    gl##clearStencil 0;
    gl##clear (gl##._COLOR_BUFFER_BIT_ lor gl##._STENCIL_BUFFER_BIT_)
  end
  else gl##clear gl##._COLOR_BUFFER_BIT_;
  gl##enable gl##._BLEND;
  gl##blendFunc gl##._ONE gl##._ONE_MINUS_SRC_ALPHA_;
  let ppu = Camera.pixels_per_unit cam *. cam.dpr in
  let sx = 2. *. ppu /. w and sy = 2. *. ppu /. h in
  let calls = ref 0 and triangles = ref 0 and segments = ref 0 in
  let current = ref `None in
  let use p =
    if !current <> p then begin
      current := p;
      match p with
      | `Fill ->
          gl##useProgram t.fp.fp;
          gl##bindVertexArray t.vao;
          gl##activeTexture gl##._TEXTURE0;
          gl##uniform1i t.fp.f_points 0;
          gl##uniform1i t.fp.f_width width;
          gl##uniform2f t.fp.f_scale (Js.float sx) (Js.float sy)
      | `Line -> Line_program.use t.line ~ppu ~w ~h
      | `Cover ->
          gl##useProgram t.cover.cp;
          gl##bindVertexArray t.vao
      | `None -> ()
    end
  in
  let centre c = (cam.cx -. c.origin_x, cam.cy -. c.origin_y) in
  let layers = if t.layering then m.layers else t.flat_layers in
  let butt (l : Map_manifest.layer) = t.layering && (l.pass = Casing || l.pass = Inline) && l.bucket > 0 in
  let stencil_layer (l : Map_manifest.layer) key chunks =
    (* Stencil: winding numbers of the rings of every chunk; then one cover quad. *)
    let covered = ref Map_chunk.empty_box in
    List.iter
      (fun c ->
        match c.groups.(key) with
        | Some gr when gr.ring_count > 0 ->
            if Map_chunk.is_empty !covered then begin
              use `Fill;
              gl##enable gl##._STENCIL_TEST_;
              gl##colorMask Js._false Js._false Js._false Js._false;
              gl##stencilFunc gl##._ALWAYS 0 0xff;
              gl##stencilOpSeparate gl##._FRONT gl##._KEEP gl##._KEEP gl##._INCR_WRAP_;
              gl##stencilOpSeparate gl##._BACK gl##._KEEP gl##._KEEP gl##._DECR_WRAP_
            end;
            covered := Map_chunk.union !covered c.box;
            gl##bindTexture gl##._TEXTURE_2D_ c.texture;
            let cx, cy = centre c in
            gl##uniform2f t.fp.f_centre (Js.float cx) (Js.float cy);
            (match (t.fans, t.multi, c.fan_elements) with
            | Fan_indices, _, Some (buf, ty, size) ->
                let first, count = c.fan_ranges.(key) in
                gl##bindBuffer gl##._ELEMENT_ARRAY_BUFFER_ buf;
                gl##drawElements gl##._TRIANGLE_FAN_ count ty (size * first);
                incr calls;
                (* n + 1 indices per ring of n points, n - 2 triangles. *)
                triangles := !triangles + count - (3 * gr.ring_count)
            | Multi_draw, Some ext, _ ->
                ignore
                  (Js.Unsafe.meth_call ext "multiDrawArraysWEBGL"
                     [|
                       Js.Unsafe.inject gl##._TRIANGLE_FAN_; Js.Unsafe.inject c.ring_first; Js.Unsafe.inject gr.ring_first;
                       Js.Unsafe.inject c.ring_count; Js.Unsafe.inject gr.ring_first; Js.Unsafe.inject gr.ring_count;
                     |]);
                incr calls
            | _ ->
                for k = gr.ring_first to gr.ring_first + gr.ring_count - 1 do
                  gl##drawArrays gl##._TRIANGLE_FAN_ (int32_at c.ring_first k) (int32_at c.ring_count k);
                  incr calls
                done);
            if c.fan_elements = None then
              for k = gr.ring_first to gr.ring_first + gr.ring_count - 1 do
                triangles := !triangles + int32_at c.ring_count k - 2
              done
        | _ -> ())
      chunks;
    if not (Map_chunk.is_empty !covered) then begin
      use `Cover;
      gl##colorMask Js._true Js._true Js._true Js._true;
      gl##stencilFunc gl##._NOTEQUAL 0 0xff;
      gl##stencilOp gl##._KEEP gl##._KEEP gl##._ZERO_;
      let b = !covered in
      let clip v lo s = Float.max (-1.) (Float.min 1. ((v -. lo) *. s)) in
      gl##uniform4f t.cover.c_rect
        (Js.float (clip b.min_x cam.cx sx))
        (Js.float (clip b.min_y cam.cy sy))
        (Js.float (clip b.max_x cam.cx sx))
        (Js.float (clip b.max_y cam.cy sy));
      Line_program.set_colour gl t.cover.c_colour l.paint.colour;
      gl##drawArrays gl##._TRIANGLE_STRIP_ 0 4;
      incr calls;
      gl##disable gl##._STENCIL_TEST_
    end
  in
  List.iter
    (fun chunks ->
      Array.iter
        (fun (l : Map_manifest.layer) ->
          if cam.zoom >= l.paint.min_zoom && List.mem l.kind t.kinds then begin
            let key = (l.cls * m.buckets) + l.bucket in
            match (l.kind, t.fill) with
            | Triangles, Stencil -> stencil_layer l key chunks
            | Triangles, (Triangles | Triangles_coded) ->
                let first = ref true in
                List.iter
                  (fun c ->
                    match (c.groups.(key), c.elements) with
                    | Some gr, Some (buf, ty, size) when gr.index_count > 0 ->
                        use `Fill;
                        if !first then begin
                          Line_program.set_colour gl t.fp.f_colour l.paint.colour;
                          first := false
                        end;
                        gl##bindTexture gl##._TEXTURE_2D_ c.texture;
                        gl##bindBuffer gl##._ELEMENT_ARRAY_BUFFER_ buf;
                        let cx, cy = centre c in
                        gl##uniform2f t.fp.f_centre (Js.float cx) (Js.float cy);
                        gl##drawElements gl##._TRIANGLES gr.index_count ty (size * gr.index_first);
                        incr calls;
                        triangles := !triangles + (gr.index_count / 3)
                    | _ -> ())
                  chunks
            | Segments, _ ->
                let half = Map_pack.width_px m.frame l.paint ~zoom:cam.zoom *. cam.dpr /. 2. in
                List.iter
                  (fun c ->
                    match c.groups.(key) with
                    | Some gr when gr.point_count > 1 ->
                        use `Line;
                        Line_program.bind_points t.line ~texture:c.texture ~width:c.width;
                        let cx, cy = centre c in
                        Line_program.set_centre t.line cx cy;
                        (* Bridges end square, so that their casing does not cut
                           across the road they continue. *)
                        Line_program.draw t.line ~butt:(butt l) ~first:gr.point_first ~count:gr.point_count
                          ~colour:l.paint.colour ~half_width:half;
                        incr calls;
                        segments := !segments + gr.point_count - 1
                    | _ -> ())
                  chunks
          end)
        layers)
    passes;
  let oc, os = Overlay.draw t.overlays t.line ~cx:cam.cx ~cy:cam.cy ~ppu ~w ~h ~dpr:cam.dpr in
  gl##bindVertexArray_ Js.null;
  Gl.check gl "drawing";
  { Renderer.draw_calls = !calls + oc; triangles = !triangles; segments = !segments + os }
