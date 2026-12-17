open Js_of_ocaml
open Map_format

let width_shift = 10
let width = 1 lsl width_shift

let fill_vertex =
  Printf.sprintf
    {|#version 300 es
uniform highp sampler2D u_points;
uniform vec2 u_centre;  // view centre, Mercator metres from the chunk's origin
uniform vec2 u_scale;   // clip units per Mercator metre
void main() {
  vec2 p = texelFetch(u_points, ivec2(gl_VertexID & %d, gl_VertexID >> %d), 0).xy;
  gl_Position = vec4((p - u_centre) * u_scale, 0.0, 1.0);
}
|}
    (width - 1) width_shift

let fill_fragment =
  {|#version 300 es
precision mediump float;
uniform vec4 u_colour;  // premultiplied
out vec4 o_colour;
void main() { o_colour = u_colour; }
|}

type decoder = Direct | Via_bytes | Wasm of Tri_wasm.t

type fill_program = {
  fp : WebGL.program Js.t;
  f_centre : [ `vec2 ] WebGL.uniformLocation Js.t;
  f_scale : [ `vec2 ] WebGL.uniformLocation Js.t;
  f_colour : [ `vec4 ] WebGL.uniformLocation Js.t;
}

type chunk = {
  index : int;
  tier : int;
  origin_x : float;
  origin_y : float;
  texture : WebGL.texture Js.t;
  width : int;
  elements : (WebGL.buffer Js.t * WebGL.dataType * int) option;
      (** Buffer, type, bytes per index. *)
  groups : Map_chunk.group option array;  (** By [cls * buckets + bucket]. *)
  distances : (WebGL.texture Js.t * int) option;
      (** The distances along the lines of the groups with a dashed layer
          (Dash.arc_lengths), packed group after group, and the texture's width
          (Line_program.distances_width). *)
  dist_shift : int array;
      (** By key, for those groups: the texel of point [i] is [i + shift]. *)
  bytes : int;
}

type t = {
  gl : Gl.ctx;
  manifest : Map_manifest.t;
  fp : fill_program;
  line : Line_program.t;
  vao : WebGL2.vertexArrayObject Js.t;
  overlays : Overlay.t;
  decoder : decoder;
  mutable kinds : Map_pack.kind list;
  mutable layering : bool;
  mutable casing : bool;
  mutable last_decode_ms : float;
  mutable check_uploads : bool;
  mutable last_check_ms : float;
  mutable draws : int;
  flat_layers : Map_manifest.layer array;
      (** Sorted by style z: layering off. *)
  dashed : bool array;
      (** By key: the group has a dashed layer (none with dashes off). *)
  dash_fit : bool;
  mutable dash_ms : float;
  mutable dash_points : int;
  mutable dash_bytes : int;
}

let now () = Js.to_float Performance.performance##now

let paint_equal (a : Map_pack.paint) (b : Map_pack.paint) =
  Float.equal a.colour.r b.colour.r
  && Float.equal a.colour.g b.colour.g
  && Float.equal a.colour.b b.colour.b
  && Float.equal a.colour.a b.colour.a
  && Float.equal a.width.metres b.width.metres
  && Float.equal a.width.min_px b.width.min_px
  && Float.equal a.width.max_px b.width.max_px
  && Float.equal a.extra_px b.extra_px
  && Float.equal a.min_zoom b.min_zoom
  && Float.equal a.fade_zoom b.fade_zoom
  &&
  match (a.dash, b.dash) with
  | None, None -> true
  | Some x, Some y ->
      Float.equal x.dash_px y.dash_px
      && Float.equal x.gap_px y.gap_px
      && Float.equal x.dash_w y.dash_w
      && Float.equal x.gap_w y.gap_w
      && Bool.equal x.round y.round
      && Bool.equal x.ornament y.ornament
  | _ -> false

let create ?(decoder = Direct) ?(dashes = true) ?(dash_fit = true) (gl : Gl.ctx)
    (m : Map_manifest.t) =
  let p =
    Gl.program gl ~name:"chunk fill" ~vertex:fill_vertex ~fragment:fill_fragment
  in
  gl##useProgram p;
  gl##uniform1i (Gl.uniform gl p "u_points") 0;
  let fp =
    {
      fp = p;
      f_centre = Gl.uniform gl p "u_centre";
      f_scale = Gl.uniform gl p "u_scale";
      f_colour = Gl.uniform gl p "u_colour";
    }
  in
  (* Layering off is M6a's drawing: no bridge levels, and no arrows (a pack has none). *)
  let flat_layers =
    Array.to_list m.layers
    |> List.filter (fun (l : Map_manifest.layer) -> l.pass != Arrows)
    |> List.stable_sort (fun (a : Map_manifest.layer) b ->
        let flat (l : Map_manifest.layer) =
          l.z - (Map_manifest.level l.bucket * m.layer_step)
        in
        let c = compare (flat a) (flat b) in
        if c <> 0 then c
        else
          let c = compare a.cls b.cls in
          if c <> 0 then c else compare a.bucket b.bucket)
    |> Array.of_list
  in
  {
    gl;
    manifest = m;
    fp;
    line = Line_program.create gl;
    vao = gl##createVertexArray;
    overlays = Overlay.create gl;
    decoder;
    kinds = [ Triangles; Segments ];
    layering = true;
    casing = true;
    last_decode_ms = 0.;
    check_uploads = false;
    last_check_ms = 0.;
    draws = 0;
    flat_layers;
    dashed =
      (let d = Array.make (Array.length m.classes * m.buckets) false in
       if dashes then
         Array.iter
           (fun (l : Map_manifest.layer) ->
             if Option.is_some l.paint.dash then
               d.((l.cls * m.buckets) + l.bucket) <- true)
           m.layers;
       d);
    dash_fit;
    dash_ms = 0.;
    dash_points = 0;
    dash_bytes = 0;
  }

let last_decode_ms t = t.last_decode_ms
let dash_stats t = (t.dash_ms, t.dash_points, t.dash_bytes)
let last_check_ms t = t.last_check_ms
let set_check_uploads t b = t.check_uploads <- b

let decoder_name t =
  match t.decoder with
  | Direct -> "ocaml"
  | Via_bytes -> "bytes"
  | Wasm _ -> "wasm"

let overlays t = t.overlays
let set_kinds t k = t.kinds <- k
let set_layering t b = t.layering <- b
let set_casing t b = t.casing <- b
let bytes c = c.bytes
let index c = c.index
let tier c = c.tier

let groups_by_key t (gs : Map_chunk.group array) =
  let m = t.manifest in
  let groups = Array.make (Array.length m.classes * m.buckets) None in
  Array.iter
    (fun (g : Map_chunk.group) ->
      groups.((g.cls * m.buckets) + g.bucket) <- Some g)
    gs;
  groups

let element_buffer t (a, wide) =
  let gl = t.gl in
  gl##bindVertexArray t.vao;
  let b = Gl.static_buffer gl gl##._ELEMENT_ARRAY_BUFFER_ a in
  gl##bindVertexArray_ Js.null;
  if wide then (b, gl##._UNSIGNED_INT_, 4) else (b, gl##._UNSIGNED_SHORT_, 2)

let no_shift = [||]

(* The distances along the lines of the groups with a dashed layer, from the chunk's
   points: a texture (as wide as the points'), the shift of each group, the points. *)
let distances t (xy : Map_pack.float32s) (groups : Map_chunk.group array) =
  let m = t.manifest in
  let dashed (g : Map_chunk.group) =
    g.point_count > 0 && t.dashed.((g.cls * m.buckets) + g.bucket)
  in
  let n =
    Array.fold_left
      (fun n g -> if dashed g then n + g.point_count else n)
      0 groups
  in
  if n = 0 then (None, no_shift, 0)
  else begin
    let t0 = now () in
    let out =
      Bigarray.Array1.create Bigarray.float32 Bigarray.c_layout (2 * n)
    in
    let shift = Array.make (Array.length t.dashed) 0 and pos = ref 0 in
    Array.iter
      (fun (g : Map_chunk.group) ->
        if dashed g then begin
          Dash.arc_lengths xy ~first:g.point_first ~count:g.point_count out
            ~pos:!pos;
          shift.((g.cls * m.buckets) + g.bucket) <- !pos - g.point_first;
          pos := !pos + g.point_count
        end)
      groups;
    let width = Line_program.distances_width n in
    let tex = Line_program.texture t.gl ~width out in
    t.dash_ms <- t.dash_ms +. (now () -. t0);
    t.dash_points <- t.dash_points + n;
    t.dash_bytes <- t.dash_bytes + Line_program.texture_bytes ~width ~points:n;
    (Some (tex, width), shift, n)
  end

let make t ~index ~tier ~origin_x ~origin_y ~texture ~points ~elements ~indices
    ~xy groups =
  let distances, dist_shift, dist_points = distances t xy groups in
  if t.check_uploads then begin
    let t0 = now () in
    Gl.check t.gl "uploading a chunk";
    t.last_check_ms <- now () -. t0
  end
  else t.last_check_ms <- 0.;
  {
    index;
    tier;
    origin_x;
    origin_y;
    texture;
    width;
    elements;
    groups = groups_by_key t groups;
    distances;
    dist_shift;
    bytes =
      (Line_program.texture_bytes ~width ~points
      + (match distances with
        | Some (_, width) ->
            Line_program.texture_bytes ~width ~points:dist_points
        | None -> 0)
      + match elements with Some (_, _, s) -> s * indices | None -> 0);
  }

let upload ?raw t ~index (c : Map_chunk.t) =
  let gl = t.gl in
  let n = Map_chunk.points c in
  let texture = Line_program.texture gl ~width c.points in
  (* The coded triangles: decoded to an index buffer here, straight into a typed array
     (or into bytes, then copied: [decoder=bytes], to compare), or by the Rust decoder
     from the chunk's bytes as fetched. *)
  t.last_decode_ms <- 0.;
  let elements =
    if Map_chunk.triangle_count c = 0 then None
    else begin
      let t0 = now () in
      let a =
        match (t.decoder, raw) with
        | Direct, _ | Wasm _, None -> (
            match Tri_codec.decode c with
            | U16 a ->
                ( (Gl.typed_array Typed_array.Int16_unsigned a
                    :> Typed_array.arrayBufferView Js.t),
                  false )
            | U32 a ->
                ( (Gl.typed_array Typed_array.Int32_signed a
                    :> Typed_array.arrayBufferView Js.t),
                  true ))
        | Via_bytes, _ ->
            let b = Tri_codec.decode_bytes c in
            ( (Typed_array.Bytes.to_uint8Array b
                :> Typed_array.arrayBufferView Js.t),
              n > Map_chunk.max_u16_points )
        | Wasm w, Some (buf, pos, len) ->
            let features =
              Array.fold_left
                (fun n (g : Map_chunk.group) -> n + g.feature_count)
                0 c.groups
            in
            Tri_wasm.decode w buf ~pos ~len ~points:n ~features
              ~indices:(3 * Map_chunk.triangle_count c)
      in
      t.last_decode_ms <- now () -. t0;
      Some (element_buffer t a)
    end
  in
  make t ~index ~tier:c.tier ~origin_x:c.origin_x ~origin_y:c.origin_y ~texture
    ~points:n ~elements
    ~indices:(3 * Map_chunk.triangle_count c)
    ~xy:c.points c.groups

let wasm t =
  match t.decoder with Wasm w -> Some w | Direct | Via_bytes -> None

let upload_v3 t w ~index (h : Map_chunk_v3.head) buf ~pos ~len =
  let t0 = now () in
  let indices = Map_chunk_v3.index_count h in
  let d =
    Tri_wasm.decode_v3 w buf ~pos ~len ~points:(Map_chunk_v3.points h)
      ~features:(Map_chunk_v3.features h) ~indices
  in
  t.last_decode_ms <- now () -. t0;
  (* Both straight from the module's memory. *)
  let texture =
    Line_program.texture_of_view t.gl ~width d.points d.point_count
  in
  let elements =
    if d.index_count = 0 then None
    else Some (element_buffer t (d.indices, d.wide))
  in
  (* The distances from the same memory, before the next call of the decoder. *)
  let xy = Bigarray.array1_of_genarray (Typed_array.to_genarray d.points) in
  make t ~index ~tier:h.tier ~origin_x:h.origin_x ~origin_y:h.origin_y ~texture
    ~points:d.point_count ~elements ~indices ~xy (Map_chunk_v3.v2_groups h)

let free t c =
  let gl = t.gl in
  gl##deleteTexture c.texture;
  Option.iter (fun (d, _) -> gl##deleteTexture d) c.distances;
  Option.iter (fun (b, _, _) -> gl##deleteBuffer b) c.elements

(* ---- Drawing ---- *)

(* The least width of a road (CSS pixels) whose one-way arrows are drawn: the head, 1
   narrower than the road, is then at least 4 wide at device pixel ratios under 2,
   twice and a half the shaft's 1.6 (on a road of 4.1 pixels, minor roads at zoom 16, a
   head of 3.1 read as a dash at dpr 1); at least 3 wide from 2 (8 device pixels at
   2.625: an arrow). 3.5 until December 17, 2026, when the head was 1.5 wider than the
   road. *)
let arrow_min_px ~dpr = if dpr >=. 2. then 4. else 5.

let draw ?labels ?relief t (cam : Camera.t) passes =
  let gl = t.gl and m = t.manifest in
  let w = Float.round (cam.width *. cam.dpr)
  and h = Float.round (cam.height *. cam.dpr) in
  gl##viewport 0 0 (int_of_float w) (int_of_float h);
  let r, g, b, a = Line_program.premultiplied m.background in
  gl##clearColor (Js.float r) (Js.float g) (Js.float b) (Js.float a);
  gl##clear gl##._COLOR_BUFFER_BIT_;
  gl##enable gl##._BLEND;
  gl##blendFunc gl##._ONE gl##._ONE_MINUS_SRC_ALPHA_;
  let ppu = Camera.pixels_per_unit cam *. cam.dpr in
  let sx = 2. *. ppu /. w and sy = 2. *. ppu /. h in
  let calls = ref 0 and triangles = ref 0 and segments = ref 0 in
  let current = ref `None and fill_scale_set = ref false in
  let use p =
    if !current != p then begin
      current := p;
      match p with
      | `Fill ->
          gl##useProgram t.fp.fp;
          gl##bindVertexArray t.vao;
          gl##activeTexture gl##._TEXTURE0;
          if not !fill_scale_set then begin
            gl##uniform2f t.fp.f_scale (Js.float sx) (Js.float sy);
            fill_scale_set := true
          end
      | `Line -> Line_program.use t.line ~ppu ~w ~h
      | `None -> ()
    end
  in
  let centre c = (cam.cx -. c.origin_x, cam.cy -. c.origin_y) in
  let layers = if t.layering then m.layers else t.flat_layers in
  let butt (l : Map_manifest.layer) =
    t.layering
    && (l.pass == Casing || l.pass == Inline)
    && Map_manifest.level l.bucket > 0
  in
  (* One-way arrows at least every 100 CSS pixels along a segment (more for the longer
     arrows of wide roads: Line_program), none on roads narrower than
     [arrow_min_px]. *)
  let arrows (l : Map_manifest.layer) =
    if l.pass == Arrows then Some (100. *. cam.dpr, cam.dpr) else None
  in
  let arrows_drawn (l : Map_manifest.layer) =
    l.pass != Arrows
    || Map_pack.width_px m.frame l.paint ~zoom:cam.zoom
       >=. arrow_min_px ~dpr:cam.dpr
  in
  (* Consecutive line layers of one class and pass with the same paint (a road's one-way
     and two-way buckets of a level): drawn as one, chunk by chunk, and as one call
     where the chunk's groups are adjacent (the groups are sorted by bucket, so they are
     when no bridge group of the class lies between). Their order does not matter:
     blending a colour over itself commutes, up to the rounding of the 8-bit target
     (measured against drawing them apart: 0 to 313 pixels of a 1280 x 813 view differ,
     by 1 or 2 of 255, where two antialiased edges overlap). *)
  let same (a : Map_manifest.layer) (b : Map_manifest.layer) =
    t.layering && a.kind == Segments && b.kind == Segments && a.cls = b.cls
    && a.pass == b.pass && a.pass != Arrows
    && paint_equal a.paint b.paint
    && Bool.equal (butt a) (butt b)
  in
  let n_layers = Array.length layers in
  let rec run_end i =
    if i + 1 < n_layers && same layers.(i) layers.(i + 1) then run_end (i + 1)
    else i
  in
  let draw_layers accept =
    let draw_chunks chunks =
      let i = ref 0 in
      while !i < n_layers do
        let l = layers.(!i) in
        let last = run_end !i in
        let first_layer = !i in
        i := last + 1;
        if
          accept l
          && cam.zoom >=. l.paint.min_zoom
          && List.memq l.kind t.kinds
          && (t.casing || l.pass != Casing)
          && arrows_drawn l
          (* An ornament is drawn dashed or not at all (dash=0). *)
          &&
          match l.paint.dash with
          | Some { ornament = true; _ } ->
              t.dashed.((l.cls * m.buckets) + l.bucket)
          | _ -> true
        then begin
          let key = (l.cls * m.buckets) + l.bucket in
          (* A fade from min_zoom (buildings): the colour's alpha. *)
          let colour =
            let o = Map_pack.opacity l.paint ~zoom:cam.zoom in
            if o >=. 1. then l.paint.colour
            else { l.paint.colour with a = l.paint.colour.a *. o }
          in
          match l.kind with
          | Triangles ->
              let first = ref true in
              List.iter
                (fun c ->
                  match (c.groups.(key), c.elements) with
                  | Some gr, Some (buf, ty, size) when gr.index_count > 0 ->
                      use `Fill;
                      if !first then begin
                        Line_program.set_colour gl t.fp.f_colour colour;
                        first := false
                      end;
                      gl##bindTexture gl##._TEXTURE_2D_ c.texture;
                      gl##bindBuffer gl##._ELEMENT_ARRAY_BUFFER_ buf;
                      let cx, cy = centre c in
                      gl##uniform2f t.fp.f_centre (Js.float cx) (Js.float cy);
                      gl##drawElements gl##._TRIANGLES gr.index_count ty
                        (size * gr.index_first);
                      incr calls;
                      triangles := !triangles + (gr.index_count / 3)
                  | _ -> ())
                chunks
          | Segments ->
              let half =
                Map_pack.width_px m.frame l.paint ~zoom:cam.zoom
                *. cam.dpr /. 2.
              in
              (* A dashed layer (Dash): its pattern at this zoom, from the
                 stroke's width at the zoom step's integer zoom. *)
              let dash =
                match l.paint.dash with
                | Some d
                  when l.pass != Arrows
                       && t.dashed.((l.cls * m.buckets) + l.bucket) ->
                    let period, fraction =
                      Dash.pattern d
                        ~width:(fun zoom ->
                          Map_pack.width_px m.frame l.paint ~zoom)
                        ~dpr:cam.dpr ~zoom:cam.zoom
                    in
                    Some
                      {
                        Line_program.period;
                        fraction;
                        round = d.round;
                        fit = t.dash_fit;
                      }
                | _ -> None
              in
              List.iter
                (fun c ->
                  (* The ranges of points to draw: the run's groups present, adjacent
                       ones coalesced. *)
                  let ranges = ref [] in
                  for j = first_layer to last do
                    let lj = layers.(j) in
                    let key = (lj.cls * m.buckets) + lj.bucket in
                    match c.groups.(key) with
                    | Some gr when gr.point_count > 1 -> (
                        (* Adjacent groups of a dashed run are adjacent in the
                           distances too (packed in group order). *)
                        match !ranges with
                        | (f, n, k) :: rest when f + n = gr.point_first ->
                            ranges := (f, n + gr.point_count, k) :: rest
                        | rs ->
                            ranges :=
                              (gr.point_first, gr.point_count, key) :: rs)
                    | _ -> ()
                  done;
                  if not (List.is_empty !ranges) then begin
                    use `Line;
                    Line_program.bind_points t.line ~texture:c.texture
                      ~width:c.width;
                    let cx, cy = centre c in
                    Line_program.set_centre t.line cx cy;
                    (match (dash, c.distances) with
                    | Some _, Some (texture, width) ->
                        Line_program.bind_distances t.line ~texture ~width
                    | _ -> ());
                    List.iter
                      (fun (first, count, key) ->
                        let dash =
                          match (dash, c.distances) with
                          | Some d, Some _ -> Some (d, c.dist_shift.(key))
                          | _ -> None
                        in
                        (* Bridges end square, so that their casing does not cut
                             across the road they continue. *)
                        Line_program.draw t.line ~butt:(butt l)
                          ?arrows:(arrows l) ?dash ~first ~count ~colour
                          ~half_width:half;
                        incr calls;
                        segments := !segments + count - 1)
                      (List.rev !ranges)
                  end)
                chunks
        end
      done
    in
    List.iter draw_chunks passes
  in
  (match relief with
  | Some dem when Relief.ready dem ->
      (* Style: landcover at 10..18. Keep the sea (5) with water (20)
         above terrain. Composite once even with a fallback tier. *)
      let landcover (l : Map_manifest.layer) = l.z >= 10 && l.z < 20 in
      draw_layers landcover;
      let n = Relief.draw dem m.frame cam in
      current := `None;
      calls := !calls + n;
      triangles := !triangles + (2 * n);
      draw_layers (fun l -> not (landcover l))
  | _ -> draw_layers (fun _ -> true));
  let lc = match labels with Some f -> f () | None -> 0 in
  let oc, os =
    Overlay.draw t.overlays t.line ~cx:cam.cx ~cy:cam.cy ~ppu ~w ~h ~dpr:cam.dpr
  in
  gl##bindVertexArray_ Js.null;
  (* getError waits for the GPU process: a stall of 1 to 5 ms per frame when it is busy
     (measured on the zoom benchmark, more while label images are uploaded). Checked
     every 64 frames, and when the errors are read (__map.errors). *)
  t.draws <- t.draws + 1;
  if t.draws land 63 = 1 then Gl.check gl "drawing";
  {
    Renderer.draw_calls = !calls + lc + oc;
    triangles = !triangles;
    segments = !segments + os;
  }
