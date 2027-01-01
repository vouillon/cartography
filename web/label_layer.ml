open Js_of_ocaml
open Map_format
module P = Label_place

(* The classes the shader holds colours for, stored in a std140 UBO (2 * 512 vec4s =
   16 KB, the WebGL 2 minimum MAX_UNIFORM_BLOCK_SIZE) rather than default-block vertex
   uniforms (which cap out at 256 vec4s). *)
let max_classes = 512

let vertex ~tilted =
  "#version 300 es\n"
  ^ (if tilted then Perspective.glsl else "")
  ^ {|
uniform vec2 u_centre;     // view centre - reference point, frame metres
uniform float u_ppu;       // device pixels per metre
uniform vec2 u_rot;        // cosine and sine of the bearing
|}
  ^ (if tilted then
       "uniform vec2 u_since;      // of what the view turned by since the \
        layout\n"
     else "")
  ^ {|uniform vec2 u_half;       // half the drawing buffer, device pixels
uniform float u_now;       // ms
uniform vec2 u_atlas;      // atlas size, pixels
|}
  ^ (if tilted then
       "uniform float u_h0;        // reference elevation in tilted view, metres\n"
     else "")
  ^ Printf.sprintf
      {|layout(std140) uniform Styles {
  vec4 u_fill[%d];         // premultiplied
  vec4 u_halo[%d];
};
layout(location = 0) in vec2 a_anchor;   // frame metres - reference point
layout(location = 1) in vec2 a_offset;   // device pixels, y down
layout(location = 2) in vec2 a_uv;       // atlas pixels
layout(location = 3) in vec4 a_misc;     // class, fade start (ms), fade direction, mode (0 ribbon, 1 snap mask, 2 snap RGBA)
|}
      max_classes max_classes
  ^ (if tilted then
       "layout(location = 4) in float a_lift;    // > -1e8: exact absolute \
        elevation (m) on a lifted 3D bridge; else ground\n"
     else "")
  ^ {|out vec2 v_uv;
flat out vec4 v_fill;
flat out vec4 v_halo;
flat out float v_alpha;   // negative for direct RGBA glyphs
void main() {
  float t = clamp((u_now - a_misc.y) / (a_misc.z > 0.0 ? 200.0 : 150.0), 0.0, 1.0);
  float alpha = a_misc.z > 0.0 ? t : 1.0 - t;
  if (alpha <= 0.0) {
    gl_Position = vec4(2.0, 2.0, 2.0, 1.0);
    v_uv = vec2(0.0);
    v_fill = vec4(0.0);
    v_halo = vec4(0.0);
    v_alpha = 0.0;
    return;
  }
  vec2 p = (a_anchor - u_centre) * u_ppu;
  // The texts are laid out for the bearing; only the anchors turn, and those along a line
  // in a tilted view, that is not laid out at every frame.
  p = vec2(p.x * u_rot.x - p.y * u_rot.y, -(p.x * u_rot.y + p.y * u_rot.x));
|}
  ^ (if tilted then
       {|  vec2 flip = vec2(1.0, -1.0);
  vec2 at = p * flip / u_half;
  // Along a line, the text lies on the ground (or lifted bridge deck); else it stands.
  vec2 o = a_offset * flip;
  o = vec2(o.x * u_since.x - o.y * u_since.y, o.x * u_since.y + o.y * u_since.x);
  vec2 q_pos = a_misc.w > 0.5 ? at : at + o / u_half;
  highp float z_m = a_lift > -1e8 ? (a_lift - u_h0) : ground(q_pos);
  vec4 c = u_tilt * vec4(q_pos, z_m, 1.0);
  if (c.w <= 0.0) { alpha = 0.0; gl_Position = vec4(2.0, 2.0, 2.0, 1.0); }
  else {
    if (a_misc.w > 0.5) {
      // Not to whole pixels: as the view moves, each would tremble on its own.
      vec2 q = c.xy / c.w * u_half + a_offset * flip;
      c.xy = q / u_half * c.w;
    }
    gl_Position = vec4(c.xy, 0.0, c.w);
  }
|}
     else
       {|  if (a_misc.w > 0.5) p = floor(p + u_half + 0.5) - u_half;
  p += a_offset;
  gl_Position = vec4(p.x / u_half.x, -p.y / u_half.y, 0.0, 1.0);
|})
  ^ Printf.sprintf
      {|  v_uv = a_uv / u_atlas;
  int cls = clamp(int(a_misc.x + 0.5), 0, %d);
  v_fill = u_fill[cls];
  v_halo = u_halo[cls];
  v_alpha = a_misc.w > 1.5 ? -alpha : alpha;
}
|}
      (max_classes - 1)

let fragment =
  {|#version 300 es
precision mediump float;
uniform sampler2D u_tex;
in highp vec2 v_uv;
flat in vec4 v_fill;
flat in vec4 v_halo;
flat in float v_alpha;
out vec4 o_colour;
void main() {
  vec4 t = texture(u_tex, v_uv);
  if (v_alpha < 0.0) {
    o_colour = vec4(t.rgb * t.a, t.a) * (-v_alpha);
  } else {
    vec4 f = v_fill * t.r;
    vec4 h = v_halo * t.g;
    o_colour = (f + h * (1.0 - f.a)) * v_alpha;
  }
}
|}

module Int_tbl = Hashtbl.Make (Int)

(* The candidates of a label chunk (those of its pass), decoded once and kept while the
   chunk is in the set (or in the set being prepared); never measured (a chain measures
   copies). *)
type chunk = {
  labels : Map_labels.t;  (** The chunk decoded from (physically). *)
  ranked : P.ranked_chunk;  (** Its candidates and their order. *)
  chunk_zooms : (float * float) array;
  high : P.ranked_chunk;
      (** Of the chunk of a label set: its high summits ({!Summits}), apart:
          placed in the first pass. *)
  high_zooms : (float * float) array;
}

(* The candidates of one pass of a set, its chunks' in the set's order. *)
type pass = { ranking : P.ranking; zooms : (float * float) array }

(* The candidates of one set of label chunks, placed by the chain of steps
   ({!Label_place.chain}), a few candidates at a time, each measured when first tried;
   the points of interest (the label sets' chunks) by a second chain, in the room the
   first leaves. *)
type job = {
  key : int list;  (** The set's label chunks. *)
  base_key : int list;
      (** Those of the first pass: the tier's own label chunks, then those of
          the label sets with high summits. *)
  own : pass;  (** Of the tier's own label chunks. *)
  pois : pass;  (** Of the label sets' chunks (the second pass). *)
  base : float;  (** The least zoom of the set's tier, less 0.5. *)
  chain : P.chain;
  poi_chain : P.chain option;
      (** Under [chain]; none without points of interest. *)
  created : float;  (** [now ()] when its set was taken. *)
  mutable frames : int;  (** Frames that worked on it. *)
  mutable work_ms : float;
  mutable applied : bool;  (** One of its steps was shown. *)
}

(* A new set being prepared, within the frame budget: its chunks not decoded yet
   decoded, one at a time, then the orders of its two passes merged, a merge at a time,
   then its job made. *)
type prep = {
  set_key : int list;
  own_chunks : (int * Map_labels.t) list;
  set_chunks : (int * Map_labels.t) list;
  high_chunks : (int * Map_labels.t) list;
      (** Those of [set_chunks] with high summits. *)
  prep_base : float;
  kept : (pass * P.chain) option;
      (** The current job's labels and chain, kept (the same own chunks). *)
  mutable todo : (int * int * Map_labels.t) list;  (** Pass, chunk, labels. *)
  mutable own_work : P.ranking_work option;
  mutable poi_work : P.ranking_work option;
  taken : float;  (** [now ()] when the set was taken. *)
  mutable prep_ms : float;
  mutable prep_frames : int;
}

(* The labels of the step shown: all those placed in the set of chunks. Only those near
   the view have an item ([items]); kept to make them again when the view leaves the
   box they were made for. *)
type step = {
  own_placed : P.placed array;
  poi_placed : P.placed array;
  cand : int -> P.candidate;
      (** By rank (in [own_placed], then [poi_placed]): the label's candidate,
          as measured (the chain's; the worker's, read when first asked). *)
  reach : int -> float;  (** By rank: {!reach} of its candidate. *)
  mutable at : float;  (** When it was shown (ms since [base]). *)
}

(* A label placed near the view. *)
type item = {
  c : P.candidate;  (** As the chain measured it. *)
  p : P.placed;
  rank : int;
      (** Its index in the labels of the step shown ([own_placed], then
          [poi_placed]); -1 fading out. *)
  instance : int;  (** {!Label_place.instance}. *)
  mutable t0 : float;  (** Start of the fade (ms since [base]). *)
  dir : float;  (** 1 fading in or shown, -1 fading out. *)
  mutable hid : float;
      (** Shown ([dir] 1) but hidden while the view is zoomed out below its step
          (too close to a label before it): since when (ms since [base]); nan
          when not hidden. *)
  mutable plen : float;
      (** A line label's path length (frame units), once {!declutter} needed it;
          nan before. *)
  mutable awaited : bool;
      (** [true] while waiting for the remote drawer to upload this item's
          image; {!layout} stamps [t0] when it first becomes ready. *)
}

(* Items by label instance (the fades kept from one step to the next). *)
module Item_tbl = Hashtbl.Make (struct
  type t = item

  let equal a b = a.instance = b.instance && P.same_label a.c b.c
  let hash a = ((P.label_hash a.c * 31) + a.instance) land max_int
end)

type stats = {
  candidates : int;
  placed : int;
  poi_candidates : int;
  pois : int;
  near : int;
  drawn : int;
  dropped : int;
  placements : int;
  place_ms : float;
  place_max_ms : float;
  place_total_ms : float;
  layout_ms : float;
  layouts : int;
  vertices : int;
  update_ms : float;
  draw_ms : float;
  atlas : Text_atlas.stats;
  jobs : int;
  job_ms : float;
  job_max_ms : float;
  job_frames : int;
  job_work_ms : float;
  job_max_work_ms : float;
  new_jobs : int;
  new_job_ms : float;
  new_job_max_ms : float;
  new_job_total_ms : float;
  chains : int;
  candidates_ms : float;
  order_ms : float;
  chain_ms : float;
  decoded : int;
  job_candidates : int * int;
  contour_ms : float;
  contour_max_ms : float;
  contour_total_ms : float;
  contour_frames : int;
  frame : frame;
}

and frame = {
  f_place : float;
  f_apply : float;
  f_read : float;
  f_raster : float;
  f_atlas : float;
  f_upload : float;
  f_reset : float;
  f_layout : float;
  f_readback : float;
  f_texts : int;
  f_uploads : int;
}

type prog = {
  program : WebGL.program Js.t;
  u_centre : [ `vec2 ] WebGL.uniformLocation Js.t;
  u_ppu : Js.number_t WebGL.uniformLocation Js.t;
  u_rot : [ `vec2 ] WebGL.uniformLocation Js.t;
  u_since : [ `vec2 ] WebGL.uniformLocation Js.t option;
  u_half : [ `vec2 ] WebGL.uniformLocation Js.t;
  u_now : Js.number_t WebGL.uniformLocation Js.t;
  u_atlas : [ `vec2 ] WebGL.uniformLocation Js.t;
  u_h0 : Js.number_t WebGL.uniformLocation Js.t option;
  persp : Perspective.locs option;
}

type t = {
  gl : Gl.ctx;
  manifest : Map_manifest.t;
  smooth_tier : int;
      (** The tier whose lines are drawn as curves, which line labels follow;
          -1: none. *)
  styles : Map_labels.style array;
      (** The manifest's own array, which {!Label_remote} reads too: scaled in
          place by {!set_text_scale}. *)
  atlas_styles : Map_labels.style array;
  base_styles : Map_labels.style array;
      (** Those of [atlas_styles] at a text scale of 1. *)
  mutable text_scale : float;
  atlas : Text_atlas.t;
  prog_2d : prog Lazy.t;
  prog_3d : prog Lazy.t;
  ubo : WebGL.buffer Js.t;
  palette : Typed_array.float32Array Js.t;
  vao : WebGL2.vertexArrayObject Js.t;
  vbuf : WebGL.buffer Js.t;
  mutable base : float;
  mutable enabled : bool;
  mutable theme : Map_theme.t;
  mutable routes : bool * bool;
      (** Whether the signs of cycle and hiking routes are shown. *)
  mutable job : job option;
  mutable prep : prep option;
  chunks : chunk Int_tbl.t;  (** Decoded, by number. *)
  mutable last_own : P.ranking option;  (** Of the last job made. *)
  mutable last_pois : P.ranking option;
  mutable shown : (int list * int) option;  (** The job and step of [items]. *)
  mutable instant_initial : bool;
      (** True until the second placement arrives so the initial screen's labels
          appear immediately without a 200 ms startup fade-in. *)
  trees : float array Int_tbl.t;  (** By label chunk. *)
  mutable trees_version : int;
  mutable shown_bearing : float;
      (** The bearing ({!Camera.t.label_bearing}) they were placed for. *)
  mutable chain_bearing : float;
      (** That of the job and of the set being prepared, without the worker. *)
  mutable step : step option;  (** Its labels. *)
  mutable n_placed : int;  (** In [step], points of interest apart. *)
  mutable n_pois : int;
  mutable items : item list;
      (** The labels of [step] near the view (in [raster_box]), in its order,
          then those fading out. *)
  mutable previous_contours : Relief.contour list;
  mutable contours : Relief.contour list;
  mutable contours_stale : bool;
  mutable contour_step : int;
  mutable contour_ppu : float;
  mutable contour_declutter_ppu : float;
  mutable gaps : (Relief.contour * float) list;
  mutable drawn : item list;  (** Of the last layout. *)
  mutable raster_box : Camera.region;
      (** Every item in it (by its centre) is in the atlas, unless the atlas is
          full; [items] are the labels near it. *)
  mutable dropped : int;
  mutable raster_pending : bool;
  mutable reset_in_box : bool;
      (** Texts near the view left for the next frames. *)
  mutable layout_bearing : float;
  mutable tilt_recent : bool;  (** Some hidden a moment ago may come back. *)
  mutable tilt_behind : bool;  (** Drawn since for another view tilted. *)
  mutable tilt_x : float;
  mutable tilt_y : float;
  mutable tilt_pitch : float;
  mutable tilt_at : float;  (** The view tilted they were laid out for. *)
  mutable layout_zoom : float;
  mutable dirty : bool;
  mutable pending : bool;  (** The view's step is not shown yet. *)
  mutable pending_at : float;  (** Since when (nan: it is). *)
  mutable tidy_zoom : float;
  mutable ref_x : float;
  mutable ref_y : float;
  mutable n_indices : int;
  mutable n_vertices : int;
  mutable vbuf_cap : int;
  mutable ibuf_cap : int;
  mutable static_nv : int;
  mutable static_ni : int;
  mutable line_entries : (item * Text_atlas.entry) list;
  mutable can_reuse_static : bool;
  mutable n_candidates : int;
  mutable n_poi_candidates : int;
  mutable eligible_pending : (job * int) option;
      (** Deferred local eligible-candidate count, computed lazily in {!stats}.
      *)
  mutable has_lines : bool;
      (** [true] when [t.items] contains at least one line label (needs
          {!P.ribbon} re-layout on zoom changes). *)
  mutable placements : int;
  mutable place_ms : float;
  mutable place_max_ms : float;
  mutable place_total_ms : float;
  mutable layout_ms : float;
  mutable layouts : int;
  mutable update_ms : float;
  mutable draw_ms : float;
  mutable jobs : int;
  mutable job_ms : float;
  mutable job_max_ms : float;
  mutable job_frames : int;
  mutable job_work_ms : float;
  mutable job_max_work_ms : float;
  mutable new_jobs : int;
  mutable new_job_ms : float;
  mutable new_job_max_ms : float;
  mutable new_job_total_ms : float;
  mutable chains : int;
  mutable candidates_ms : float;
  mutable order_ms : float;
  mutable chain_ms : float;
  mutable decoded : int;
  mutable contour_ms : float;  (** The contour labels of the last frame. *)
  mutable f_place : float;
      (** The last frame: placing (the page's chains), applying a step (the
          matching with the labels shown for the fades, the items near the view;
          reads of the worker's candidates apart), reading the worker's
          candidates, rasterising (of which drawing texts and uploading them:
          atlas), the layout of the items (in {!draw}). *)
  mutable f_apply : float;
  mutable f_read : float;
  mutable f_raster : float;
  mutable f_atlas : float;
  mutable f_upload : float;
  mutable f_reset : float;
  mutable f_readback : float;
  mutable remote_draw : bool;
      (** With the worker: it draws the atlas's images (labelworkerdraw=0: the
          page does). *)
  mutable remote_pre : bool;
      (** It draws a result's images with it, unasked (labelworkerpre=0: only
          when asked). *)
  mutable hide : bool;
      (** Labels hidden when zoomed out below their step ({!declutter};
          labelhide=0: not). *)
  mutable hidden : int;  (** By the last {!declutter}. *)
  mutable declutter_ms : float;
  mutable declutter_max_ms : float;
  mutable declutters : int;
  mutable dc_boxes : float array;  (** {!declutter}'s boxes accepted. *)
  mutable dc_n : int;
  mutable dc_cells : int list array;
      (** By cell of a grid over twice the view: indices of its boxes. *)
  mutable raster_frame : bool;
      (** The raster budget is the frame's (both calls of a frame share it) and
          the canvas is read after each image, so that the clock sees its
          drawing (the worker's path: measured, the canvas draws when read,
          about 2 ms an image at a pixel ratio of 2.625, so that 4 images then a
          read went up to 15 ms over the budget). *)
  mutable f_texts : int;
  mutable f_uploads : int;
  mutable f_layout : float;
  mutable contour_max_ms : float;
  mutable contour_total_ms : float;
  mutable contour_frames : int;
  mutable remote : remote option;
      (** [labelworker=1]: the placements of a worker. *)
  mutable worker : Label_remote.t option;
      (** The worker, still there after a fallback (its statistics). *)
  mutable fallback : string option;
      (** The worker failed: why (the page places the labels since). *)
  mutable remote_key : int list;  (** The last such. *)
  mutable remote_pages_ok : bool;
  mutable check_widths : bool;
  mutable width_checks : int;
  mutable width_mismatches : int;
  mutable width_max_diff : float;
  mutable bridge_version : int;
  mutable bridge_height :
    x:float -> y:float -> tx:float -> ty:float -> float option;
  power_tower_cls : bool array;
  mutable pylon_version : int;
  mutable hide_pylon : x:float -> y:float -> bool;
  mutable verts :
    (float, Bigarray.float32_elt, Bigarray.c_layout) Bigarray.Array1.t;
  mutable idx : (int32, Bigarray.int32_elt, Bigarray.c_layout) Bigarray.Array1.t;
}

and remote = {
  r : Label_remote.t;
  source : unit -> Chunk_loader.label_request;
      (** The loader's label chunks of the view, and the state of its pages. *)
  on_fallback : unit -> unit;  (** The loader fetches the label chunks again. *)
}

let now () = Js.to_float Performance.performance##now
let fade_out_ms = 150.
let hidden_now = -.fade_out_ms -. 1.
let hide_margin = 0.02
let fade_in_ms = 200.
let floats = 11
let ground_sentinel = -1e9

let contour_style : Map_labels.style =
  {
    name = "contour";
    placement = Line;
    size_px = 11.;
    bold = true;
    italic = false;
    colour = { r = 0.48; g = 0.29; b = 0.14; a = 0.88 };
    halo = { r = 1.; g = 0.98; b = 0.91; a = 0.93 };
    halo_px = 1.6;
    repeat_px = 250.;
    max_angle = 0.;
    padding_px = 0.;
    uppercase = false;
    tracking_px = 0.;
    wrap_chars = 0;
    offset_px = 0.;
    shield = None;
  }

let create ?atlas_rows ?dpr ?remote ?(smooth_tier = -1) (gl : Gl.ctx)
    (m : Map_manifest.t) =
  let styles = m.label_classes in
  if Array.length styles > max_classes then
    invalid_arg
      (Printf.sprintf
         "Label_layer.create: %d label classes exceed shader limit of %d"
         (Array.length styles) max_classes);
  (* Keep all manifest classes, even if a map uses the last shader slot. *)
  let atlas_styles =
    if Array.length styles = max_classes then styles
    else Array.append styles [| contour_style |]
  in
  let finish_prog ~tilted pend =
    let p = Gl.finish_program gl pend in
    gl##useProgram p;
    gl##uniform1i (Gl.uniform gl p "u_tex") 0;
    let block : Js.Unsafe.any =
      Js.Unsafe.meth_call gl "getUniformBlockIndex"
        [| Js.Unsafe.inject p; Js.Unsafe.inject (Js.string "Styles") |]
    in
    let invalid : Js.Unsafe.any =
      Js.Unsafe.get gl (Js.string "INVALID_INDEX")
    in
    if Js.strict_equals block invalid then
      raise (Gl.Error "no uniform block Styles");
    ignore
      (Js.Unsafe.meth_call gl "uniformBlockBinding"
         [| Js.Unsafe.inject p; block; Js.Unsafe.inject 0 |]
        : Js.Unsafe.any);
    {
      program = p;
      u_centre = Gl.uniform gl p "u_centre";
      u_ppu = Gl.uniform gl p "u_ppu";
      u_rot = Gl.uniform gl p "u_rot";
      u_since = (if tilted then Some (Gl.uniform gl p "u_since") else None);
      u_half = Gl.uniform gl p "u_half";
      u_now = Gl.uniform gl p "u_now";
      u_atlas = Gl.uniform gl p "u_atlas";
      u_h0 = (if tilted then Some (Gl.uniform gl p "u_h0") else None);
      persp = (if tilted then Some (Perspective.locs gl p) else None);
    }
  in
  let prog_2d =
    lazy
      (finish_prog ~tilted:false
         (Gl.start_program gl ~name:"labels 2d" ~vertex:(vertex ~tilted:false)
            ~fragment))
  and prog_3d =
    lazy
      (finish_prog ~tilted:true
         (Gl.start_program gl ~name:"labels 3d" ~vertex:(vertex ~tilted:true)
            ~fragment))
  in
  let palette = new%js Typed_array.float32Array (8 * max_classes) in
  let fill_palette theme =
    Array.iteri
      (fun i (s : Map_labels.style) ->
        let colour, halo =
          Map_theme.label_colours theme s.name ~colour:s.colour ~halo:s.halo
        in
        let put base (c : Map_pack.colour) =
          let r, g, b, al = Line_program.premultiplied c in
          List.iteri
            (fun j v ->
              Typed_array.set palette (base + (4 * i) + j) (Js.float v))
            [ r; g; b; al ]
        in
        put 0 colour;
        put (4 * max_classes) halo)
      atlas_styles
  in
  fill_palette Map_theme.General;
  let ubo_target : WebGL.bufferTarget =
    Js.Unsafe.get gl (Js.string "UNIFORM_BUFFER")
  in
  let ubo = Gl.static_buffer gl ubo_target palette in
  ignore
    (Js.Unsafe.meth_call gl "bindBufferBase"
       [|
         Js.Unsafe.inject ubo_target; Js.Unsafe.inject 0; Js.Unsafe.inject ubo;
       |]
      : Js.Unsafe.any);
  let vao = gl##createVertexArray in
  gl##bindVertexArray vao;
  let vbuf = gl##createBuffer and ibuf = gl##createBuffer in
  gl##bindBuffer gl##._ARRAY_BUFFER_ vbuf;
  List.iter
    (fun (loc, size, off) ->
      gl##enableVertexAttribArray loc;
      gl##vertexAttribPointer loc size gl##._FLOAT Js._false (4 * floats)
        (4 * off))
    [ (0, 2, 0); (1, 2, 2); (2, 2, 4); (3, 4, 6); (4, 1, 10) ];
  gl##bindBuffer gl##._ELEMENT_ARRAY_BUFFER_ ibuf;
  gl##bindVertexArray_ Js.null;
  {
    gl;
    manifest = m;
    smooth_tier;
    styles;
    atlas_styles;
    base_styles = Array.copy atlas_styles;
    text_scale = 1.;
    atlas =
      Text_atlas.create ?rows:atlas_rows ?dpr ?remote ~icons:m.extras.icons gl
        atlas_styles;
    prog_2d;
    prog_3d;
    ubo;
    palette;
    vao;
    vbuf;
    base = now ();
    enabled = true;
    theme = Map_theme.General;
    routes = (false, false);
    job = None;
    prep = None;
    chunks = Int_tbl.create 512;
    last_own = None;
    last_pois = None;
    shown = None;
    instant_initial = true;
    trees = Int_tbl.create 64;
    trees_version = 0;
    shown_bearing = 0.;
    chain_bearing = 0.;
    step = None;
    n_placed = 0;
    n_pois = 0;
    items = [];
    drawn = [];
    previous_contours = [];
    contours = [];
    contours_stale = false;
    contour_step = 0;
    contour_ppu = nan;
    contour_declutter_ppu = nan;
    gaps = [];
    raster_box = { Camera.planes = [| 0.; 0.; -1. |]; corners = [| (0., 0.) |] };
    dropped = 0;
    raster_pending = false;
    reset_in_box = false;
    layout_bearing = 0.;
    tilt_recent = false;
    tilt_behind = false;
    tilt_x = 0.;
    tilt_y = 0.;
    tilt_pitch = 0.;
    tilt_at = 0.;
    layout_zoom = nan;
    dirty = false;
    pending_at = nan;
    tidy_zoom = nan;
    pending = false;
    ref_x = 0.;
    ref_y = 0.;
    n_indices = 0;
    n_vertices = 0;
    vbuf_cap = 0;
    ibuf_cap = 0;
    static_nv = 0;
    static_ni = 0;
    line_entries = [];
    can_reuse_static = false;
    n_candidates = 0;
    n_poi_candidates = 0;
    eligible_pending = None;
    has_lines = false;
    placements = 0;
    place_ms = 0.;
    place_max_ms = 0.;
    place_total_ms = 0.;
    layout_ms = 0.;
    layouts = 0;
    update_ms = 0.;
    draw_ms = 0.;
    jobs = 0;
    job_ms = 0.;
    job_max_ms = 0.;
    job_frames = 0;
    job_work_ms = 0.;
    job_max_work_ms = 0.;
    new_jobs = 0;
    new_job_ms = 0.;
    new_job_max_ms = 0.;
    new_job_total_ms = 0.;
    chains = 0;
    candidates_ms = 0.;
    order_ms = 0.;
    chain_ms = 0.;
    decoded = 0;
    contour_ms = 0.;
    f_place = 0.;
    f_apply = 0.;
    f_read = 0.;
    f_raster = 0.;
    f_atlas = 0.;
    f_upload = 0.;
    f_reset = 0.;
    f_readback = 0.;
    raster_frame = false;
    remote_draw = true;
    remote_pre = true;
    hide = true;
    hidden = 0;
    declutter_ms = 0.;
    declutter_max_ms = 0.;
    declutters = 0;
    dc_boxes = Array.make 4096 0.;
    dc_n = 0;
    dc_cells = [||];
    f_texts = 0;
    f_uploads = 0;
    f_layout = 0.;
    contour_max_ms = 0.;
    contour_total_ms = 0.;
    contour_frames = 0;
    remote = None;
    worker = None;
    fallback = None;
    remote_key = [];
    remote_pages_ok = false;
    check_widths = false;
    width_checks = 0;
    width_mismatches = 0;
    width_max_diff = 0.;
    bridge_version = 0;
    bridge_height = (fun ~x:_ ~y:_ ~tx:_ ~ty:_ -> None);
    power_tower_cls =
      Array.map
        (fun (s : Map_labels.style) -> String.equal s.name "poi_power_tower")
        styles;
    pylon_version = 0;
    hide_pylon = (fun ~x:_ ~y:_ -> false);
    verts =
      Bigarray.Array1.create Bigarray.float32 Bigarray.c_layout (floats * 4096);
    idx = Bigarray.Array1.create Bigarray.int32 Bigarray.c_layout 8192;
  }

let set_enabled t b =
  t.trees_version <- t.trees_version + 1;
  t.enabled <- b;
  t.dirty <- true

let set_bridge_height t ~version f =
  if version <> t.bridge_version then begin
    t.bridge_version <- version;
    t.bridge_height <- f;
    t.dirty <- true
  end
  else t.bridge_height <- f

let set_pylon_mask t ~version f =
  if version <> t.pylon_version then begin
    t.pylon_version <- version;
    t.hide_pylon <- f;
    t.dirty <- true
  end
  else t.hide_pylon <- f

let path_tangent (c : P.candidate) x y =
  let n = Array.length c.xs in
  if n < 2 then (1., 0.)
  else begin
    let best_d2 = ref Float.infinity and bx = ref 1. and by = ref 0. in
    for i = 0 to n - 2 do
      let x0 = c.xs.(i) and y0 = c.ys.(i) in
      let vx = c.xs.(i + 1) -. x0 and vy = c.ys.(i + 1) -. y0 in
      let l2 = (vx *. vx) +. (vy *. vy) in
      if l2 >. 1e-6 then begin
        let f =
          Float.max 0.
            (Float.min 1. ((((x -. x0) *. vx) +. ((y -. y0) *. vy)) /. l2))
        in
        let rx = x -. (x0 +. (f *. vx)) and ry = y -. (y0 +. (f *. vy)) in
        let d2 = (rx *. rx) +. (ry *. ry) in
        if d2 <. !best_d2 then begin
          best_d2 := d2;
          let inv = 1. /. Float.sqrt l2 in
          bx := vx *. inv;
          by := vy *. inv
        end
      end
    done;
    (!bx, !by)
  end

let strip_tangent (strips : P.strip array) k =
  let n = Array.length strips in
  if n < 2 then (1., 0.)
  else
    let i0 = if k < n - 1 then k else n - 2 in
    let dx = strips.(i0 + 1).px -. strips.(i0).px
    and dy = strips.(i0 + 1).py -. strips.(i0).py in
    let l = Float.hypot dx dy in
    if l >. 1e-5 then (dx /. l, dy /. l) else (1., 0.)

let lift_of t ~x ~y ~tx ~ty =
  match t.bridge_height ~x ~y ~tx ~ty with
  | Some h -> h
  | None -> ground_sentinel

let upload_palette t =
  Array.iteri
    (fun i (s : Map_labels.style) ->
      let colour, halo =
        Map_theme.label_colours t.theme s.name ~colour:s.colour ~halo:s.halo
      in
      let put base (c : Map_pack.colour) =
        let r, g, b, al = Line_program.premultiplied c in
        List.iteri
          (fun j v ->
            Typed_array.set t.palette (base + (4 * i) + j) (Js.float v))
          [ r; g; b; al ]
      in
      put 0 colour;
      put (4 * max_classes) halo)
    t.atlas_styles;
  let ubo_target : WebGL.bufferTarget =
    Js.Unsafe.get t.gl (Js.string "UNIFORM_BUFFER")
  in
  t.gl##bindBuffer ubo_target t.ubo;
  t.gl##bufferSubData ubo_target 0 t.palette;
  t.gl##bindBuffer_ ubo_target Js.null

(* Other labels are shown, or from other zooms. *)
let choose_again t =
  Option.iter (fun rem -> Label_remote.restart rem.r) t.remote;
  Int_tbl.reset t.chunks;
  t.job <- None;
  t.prep <- None;
  t.last_own <- None;
  t.last_pois <- None;
  if Option.is_some t.shown then t.instant_initial <- false;
  t.shown <- None;
  t.step <- None;
  t.pending <- true;
  t.dirty <- true

let set_theme t theme =
  if t.theme != theme then begin
    t.theme <- theme;
    upload_palette t;
    Text_atlas.set_theme t.atlas theme;
    t.dirty <- true;
    t.raster_pending <- true;
    choose_again t;
    Option.iter (fun rem -> Label_remote.set_theme rem.r theme) t.remote
  end

let set_routes t (cycling, hiking) =
  let c, h = t.routes in
  if not (Bool.equal c cycling && Bool.equal h hiking) then begin
    t.routes <- (cycling, hiking);
    choose_again t;
    Option.iter (fun rem -> Label_remote.set_routes rem.r t.routes) t.remote
  end

let set_icon_paths t text =
  Map_manifest.set_icon_paths t.manifest text;
  Text_atlas.icons_changed t.atlas;
  Option.iter (fun rem -> Label_remote.set_icon_paths rem.r text) t.remote;
  t.dirty <- true;
  t.raster_pending <- true

(* Every width changes: nothing placed stays. *)
let drop_placed t =
  Option.iter (fun rem -> Label_remote.restart rem.r) t.remote;
  t.shown <- None;
  t.step <- None;
  t.n_placed <- 0;
  t.n_pois <- 0;
  t.eligible_pending <- None;
  t.items <- [];
  t.drawn <- [];
  t.has_lines <- false;
  t.raster_pending <- false;
  t.dropped <- 0;
  t.dirty <- true

let set_text_scale t k =
  if k <>. t.text_scale then begin
    t.text_scale <- k;
    let n = Array.length t.styles in
    Array.iteri
      (fun i s ->
        let s = Map_labels.scale_text k s in
        t.atlas_styles.(i) <- s;
        if i < n then t.styles.(i) <- s)
      t.base_styles;
    Text_atlas.restyled t.atlas;
    Int_tbl.reset t.chunks;
    t.job <- None;
    t.prep <- None;
    t.last_own <- None;
    t.last_pois <- None;
    drop_placed t;
    t.pending <- true;
    Option.iter (fun rem -> Label_remote.set_text_scale rem.r k) t.remote
  end

(* ---- Candidates ---- *)

(* A high summit, placed in the first pass ({!Summits}). *)
let is_high t (l : Map_labels.label) =
  Summits.is_high t.styles ~cls:l.cls ~priority:l.priority ~text:l.text
  && Map_theme.shows_label t.routes t.styles.(l.cls).name

(* The candidates of a chunk of the classes of a pass (the second: points of interest),
   each with its icon's size if it has one, in the chunk's order; then their order
   ({!Label_place.sorted}). Kept while the chunk is in the set: a set taken decodes only
   the chunks that arrived. The candidates of a set are its chunks', in the set's
   order. *)
let decode t ~pass i (ch : Map_labels.t) =
  let m = t.manifest in
  let out = ref [] and high_out = ref [] in
  Array.iter
    (fun (l : Map_labels.label) ->
      if
        l.cls >= 0
        && l.cls < Array.length t.styles
        && Map_manifest.class_pass m l.cls = pass
        && Map_theme.shows_label t.routes t.styles.(l.cls).name
        && not (Trees.is_plain t.styles l)
      then begin
        let s = t.styles.(l.cls) in
        let high = pass = 1 && is_high t l in
        let line = s.placement == Line && l.point_count >= 2 in
        let n = if line then l.point_count else 1 in
        let xs =
          Array.init n (fun k ->
              ch.origin_x +. ch.points.{2 * (l.point_first + k)})
        in
        let ys =
          Array.init n (fun k ->
              ch.origin_y +. ch.points.{(2 * (l.point_first + k)) + 1})
        in
        let xs, ys, corners =
          if line && ch.tier = t.smooth_tier then Line_smooth.path xs ys
          else (xs, ys, [||])
        in
        let icon =
          if Trees.is_tree t.styles l then Trees.no_icon
          else
            match Map_manifest.class_icon m l.cls with
            | -1 -> 0.
            | i -> m.extras.icons.(i).icon_px
        in
        let text, note =
          if Text_atlas.is_signs s then Route_sign.split l.text else (l.text, "")
        in
        let raw =
          if s.uppercase then Js.to_string (Js.string text)##toUpperCase
          else text
        in
        let c =
          {
            P.priority =
              (if high then Summits.priority l.priority
               else Trees.label_priority t.styles l);
            osm_type = l.osm_type;
            id = l.id;
            piece = l.piece;
            cls = l.cls;
            text =
              P.label_text ~wrap_chars:s.wrap_chars ~icon ~cls_name:s.name raw;
            note;
            line;
            width = 0.;
            height = 0.;
            padding = s.padding_px;
            repeat = s.repeat_px;
            max_angle = s.max_angle;
            offset = s.offset_px;
            shield = Option.is_some s.shield;
            icon;
            corners;
            xs;
            ys;
          }
        in
        let min_zoom = Map_theme.label_zoom t.theme s.name l.min_zoom in
        let out = if high then high_out else out in
        out := (c, (min_zoom, l.max_zoom)) :: !out
      end)
    ch.labels;
  let t0 = now () in
  let ranked out =
    let a = Array.of_list (List.rev out) in
    let cands = Array.map fst a in
    ({ P.chunk = i; cands; order = P.sorted cands }, Array.map snd a)
  in
  let ranked, chunk_zooms = ranked !out
  and high, high_zooms = ranked !high_out in
  let sort_ms = now () -. t0 in
  ({ labels = ch; ranked; chunk_zooms; high; high_zooms }, sort_ms)

(* ---- Placement ---- *)

(* The view box widened by [margin] of its size on each side, frame coordinates. *)
let view_box (cam : Camera.t) margin = Camera.view_box cam ~margin

(* How far it reaches from its anchor, CSS pixels ({!P.reach}). *)
let reach ?(icon_only = false) (c : P.candidate) =
  P.reach_placed ~icon_only ~icon:c.icon ~width:c.width ~height:c.height

let has_text (it : item) =
  (not it.p.icon_only) && not (String.equal it.c.text "")

(* The item's centre is in the box grown by its [reach]: a label centred outside the view
   but reaching into it is rasterised too. *)
let within ~ppu (box : Camera.region) it =
  let r = reach ~icon_only:it.p.icon_only it.c /. ppu in
  P.in_region box.planes ~r it.p.x it.p.y

(* A label near the box (its centre in the box grown by twice its [reach]) has an item:
   every label [within] the box, or reaching into a view in it, has one as long as the
   view stays in the box (a zoom out of more than 1.5 leaves it), and what is drawn there
   is what all the labels placed would draw. No allocation: the step's labels are tested
   at every change of box. *)
let near ~ppu (box : Camera.region) reach (p : P.placed) =
  P.in_region box.planes ~r:(2. *. reach /. ppu) p.x p.y

(* The view leaves the box. *)
let leaves t (cam : Camera.t) =
  not (Camera.inside (Camera.region cam ~margin:0.) t.raster_box)

(* The images of the items near the view (a quarter of the view around it), when the view
   leaves the box last rasterised for ([moved]): a placement rasterises only what may be
   seen, and a full atlas is emptied and filled again with that only. *)
(* At most [raster_budget_ms] of rasterising per frame (measured: a zoom on Paris at a
   pixel ratio of 2.625 drew 300 ms of new texts, up to 100 ms in one placement); the
   rest at the next frames, by priority (the order of [items]), each label fading in once
   its image is there. The canvas defers its drawing until it is read: the images are
   uploaded (read) every four texts, else the clock saw only the calls and the drawing
   came all at once in the final upload (35 to 45 ms after a pan's placement). *)
let raster_budget_ms = 4.

(* Images drawn by the worker uploaded per frame, at most (about; the rest at the next
   frames): with it, at most 2 ms of uploads in a frame of the Paris and Luxembourg
   zooms at a pixel ratio of 2.625 (bench/m10-france.md). *)
let upload_max_bytes = 1 lsl 20
let icon_of t (c : P.candidate) = Map_manifest.class_icon t.manifest c.cls

(* The images of an item are in the atlas: its text's (unless empty) and its icon's.
   Both lookups run without short-circuiting so [Text_atlas.find_icon] still stamps
   the icon's shelf during [begin_pass] even when the text is missing. *)
let ready t it =
  let c = it.c in
  let text_ok =
    (not (has_text it))
    || Option.is_some (Text_atlas.find t.atlas ~cls:c.cls c.text)
  and icon_ok =
    c.icon <. 1. || Option.is_some (Text_atlas.find_icon t.atlas (icon_of t c))
  in
  text_ok && icon_ok

(* [moved]: the box was just set ([force]: by a placement, whose new labels fade in from
   its time). *)
let rec rasterise t (cam : Camera.t) ~moved ~force =
  if moved || t.raster_pending then begin
    let t0 = now () and a0 = Text_atlas.stats t.atlas in
    rasterise_ t cam ~moved ~force;
    let a1 = Text_atlas.stats t.atlas in
    t.f_raster <- t.f_raster +. (now () -. t0);
    t.f_atlas <- t.f_atlas +. (a1.raster_ms -. a0.raster_ms);
    t.f_upload <- t.f_upload +. (a1.upload_ms -. a0.upload_ms);
    t.f_reset <- t.f_reset +. (a1.reset_ms -. a0.reset_ms);
    t.f_readback <- t.f_readback +. (a1.readback_ms -. a0.readback_ms);
    t.f_texts <- t.f_texts + (a1.rasterised - a0.rasterised);
    t.f_uploads <- t.f_uploads + (a1.uploads - a0.uploads)
  end

and rasterise_ t (cam : Camera.t) ~moved ~force =
  if moved || t.raster_pending then begin
    let box = t.raster_box in
    let start = now () in
    let budget, every =
      if t.raster_frame then (raster_budget_ms -. t.f_raster, 0)
      else (raster_budget_ms, 3)
    in
    let time = start -. t.base in
    let ppu = Camera.pixels_per_unit cam in
    let tilted = Camera.tilted cam in
    (* Tilted, there may be too many around the screen for those on it, or soon. *)
    let soon it =
      (not tilted) || Camera.near_screen cam ~margin:150. (it.p.x, it.p.y)
    in
    let fill () =
      (* A pass: first every image the box needs that is there is marked (so that the
         atlas evicts none of them), then the missing ones are drawn. *)
      Text_atlas.begin_pass t.atlas;
      (* Those drawn too that no item to come needs. *)
      List.iter
        (fun it -> if it.dir <. 0. then ignore (ready t it : bool))
        t.items;
      List.iter
        (fun (a : Relief.contour) ->
          ignore
            (Text_atlas.find t.atlas ~cls:(Array.length t.styles)
               (string_of_int a.metres)
              : Text_atlas.entry option))
        t.contours;
      let missing = ref 0
      and missing_soon = ref false
      and pending = ref false
      and added = ref false
      and batch = ref 0 in
      let wanted =
        List.filter
          (fun it -> it.dir >. 0. && within ~ppu box it && not (ready t it))
          t.items
      in
      let wanted =
        if not tilted then wanted
        else
          (* First, as the others may find the atlas full. *)
          let first, others = List.partition soon wanted in
          first @ others
      in
      let rec loop = function
        | [] -> ()
        | it :: rest ->
            let c = it.c in
            (* Two labels of one text (or icon): the second finds the first's image. *)
            if ready t it then loop rest
            else if now () -. start >. budget then pending := true
            else if (not (soon it)) && Text_atlas.needed t.atlas >. 0.8 then begin
              (* Room left for those that come on the screen as the view turns. *)
              incr missing;
              loop rest
            end
            else begin
              let text_res =
                if not (has_text it) then `Ready
                else
                  match Text_atlas.get t.atlas ~cls:c.cls c.text with
                  | Some _ -> `Drawn
                  | None ->
                      if Text_atlas.is_waiting t.atlas ~cls:c.cls c.text then
                        `Waiting
                      else `Full
              and icon_res =
                if c.icon <. 1. then `Ready
                else
                  let ic = icon_of t c in
                  match Text_atlas.get_icon t.atlas ic with
                  | Some _ -> `Drawn
                  | None ->
                      if Text_atlas.is_waiting_icon t.atlas ic then `Waiting
                      else `Full
              in
              (match (text_res, icon_res) with
              | `Full, _ | _, `Full ->
                  incr missing;
                  if soon it then missing_soon := true
              | `Waiting, _ | _, `Waiting ->
                  (* Async remote drawer request: do not flush local canvas or
                     mark dirty until uploaded; stamp [t0] once pixels arrive. *)
                  if it.dir >. 0. then it.awaited <- true
              | _ ->
                  (* Locally rasterised synchronously: flush every few texts so
                     the budget clock includes canvas drawing. *)
                  incr batch;
                  if every = 0 || !batch land every = 0 then
                    Text_atlas.flush t.atlas;
                  added := true;
                  if it.dir >. 0. && (not force) && not t.instant_initial then
                    it.t0 <- time);
              loop rest
            end
      in
      loop wanted;
      (!missing, !missing_soon, !pending, !added)
    in
    let missing, missing_soon, pending, added = fill () in
    (* The atlas evicts its least recently used shelves; when that is not enough (what
       the view needs is in every shelf), the images of the labels shown are packed
       again, at most once per box: what then does not fit is dropped (no loop). It was
       emptied before December 23, 2026: every label then vanished until drawn again,
       every second or two of panning with large text on a phone. *)
    let did_reset = missing_soon && not t.reset_in_box in
    let missing, _, pending, added =
      if not did_reset then (missing, missing_soon, pending, added)
      else begin
        let used = Text_atlas.Pair_tbl.create 512 in
        let use k = Text_atlas.Pair_tbl.replace used k () in
        let images it use =
          if has_text it then
            use (it.c.cls, it.c.text)
              (Text_atlas.find t.atlas ~cls:it.c.cls it.c.text);
          if it.c.icon >=. 1. then
            let ic = icon_of t it.c in
            use (Text_atlas.icon_key ic) (Text_atlas.find_icon t.atlas ic)
        in
        let area = ref 0 and there = ref 0 and absent = ref 0 in
        let add k (e : Text_atlas.entry option) =
          if not (Text_atlas.Pair_tbl.mem used k) then begin
            (match e with
            | Some e ->
                area := !area + (e.w * e.h);
                incr there
            | None -> incr absent);
            use k
          end
        in
        let others =
          List.filter
            (fun it ->
              if it.dir <. 0. || (within ~ppu box it && soon it) then begin
                images it add;
                false
              end
              else within ~ppu box it)
            t.items
        in
        List.iter
          (fun (a : Relief.contour) ->
            use (Array.length t.styles, string_of_int a.metres))
          t.contours;
        (* Those there of the others, but for some room: they would be drawn again, and
           again at each box while turning. *)
        let most =
          (* Those still to be drawn first need as much each, about: all of them, once the
             size of the text is changed. *)
          let each =
            let a = ref !area and n = ref !there in
            let count _ (e : Text_atlas.entry option) =
              Option.iter
                (fun (e : Text_atlas.entry) ->
                  a := !a + (e.w * e.h);
                  incr n)
                e
            in
            List.iter (fun it -> images it count) others;
            !a / max 1 !n
          in
          min
            (Text_atlas.area t.atlas * 6 / 10)
            ((Text_atlas.area t.atlas * 3 / 4) - (!absent * each))
        in
        List.iter
          (fun it ->
            images it (fun k e ->
                if Option.is_some e && !area <= most then add k e))
          others;
        Text_atlas.make_room t.atlas ~keep:(Text_atlas.Pair_tbl.mem used);
        t.reset_in_box <- true;
        fill ()
      end
    in
    t.dropped <- missing;
    t.raster_pending <- pending;
    if added then Text_atlas.flush t.atlas;
    if moved || added || did_reset then t.dirty <- true
  end

(* ---- Items: the labels of the step shown near the view (December 15, 2026) ---- *)

(* [f rank c p] for each label of the step near [box], in the step's order. *)
let iter_near ~ppu box (s : step) f =
  let go base (placed : P.placed array) =
    for i = 0 to Array.length placed - 1 do
      let p = placed.(i) in
      if near ~ppu box (s.reach (base + i)) p then
        f (base + i) (s.cand (base + i)) p
    done
  in
  go 0 s.own_placed;
  go (Array.length s.own_placed) s.poi_placed

(* The items of the labels of [s] near [box]: those of [items] (of [s]) kept, with their
   fade; the others shown from [s.at] (they were placed all along, outside the box:
   off-screen). *)
let near_items ~ppu box (s : step) items =
  let old = Int_tbl.create 64 in
  List.iter
    (fun it -> if it.dir >. 0. then Int_tbl.replace old it.rank it)
    items;
  let out = ref [] in
  iter_near ~ppu box s (fun rank c p ->
      out :=
        (match Int_tbl.find_opt old rank with
        | Some it -> it
        | None ->
            {
              c;
              p;
              rank;
              instance = P.instance p;
              t0 = s.at;
              dir = 1.;
              hid = Float.nan;
              plen = Float.nan;
              awaited = false;
            })
        :: !out);
  List.rev !out

(* The view left the box: a new box around it, and the items of the step shown near
   it (those fading out stay until done). Measured: under a millisecond. *)
let rebuild t (cam : Camera.t) =
  t.raster_box <- Camera.region cam ~margin:0.25;
  t.reset_in_box <- false;
  match t.step with
  | Some s ->
      let ppu = Camera.pixels_per_unit cam in
      let items =
        near_items ~ppu t.raster_box s t.items
        @ List.filter (fun it -> it.dir <. 0.) t.items
      in
      t.items <- items;
      t.has_lines <- List.exists (fun it -> it.c.line && not it.c.shield) items
  | None -> ()

(* The base zoom of the chains of a set (as {!start_prep}). *)
let base_of t key =
  let m = t.manifest in
  match key with
  | i :: _ -> m.tiers.(Map_manifest.tier_of_chunk m i).min_zoom -. 0.5
  | [] -> 0.

(* Whether the view is zoomed out below the shown step's zoom (including below step 0
   when zooming out across a tier boundary while the coarser tier is still loading). *)
let is_below t (cam : Camera.t) =
  t.hide
  &&
  match t.shown with
  | Some (key, k) ->
      cam.zoom <. P.step_zoom ~base:(base_of t key) k -. hide_margin
  | None -> false

(* The view has turned since the labels shown were placed: they follow it, upright, and
   may meet until placed again. *)
let is_turned t (cam : Camera.t) =
  t.hide && Option.is_some t.shown && cam.bearing <>. t.shown_bearing

(* The labels of step [k] of the job replace those shown: kept ones keep their fade,
   new ones fade in, the others fade out; near a new box around the view (as the
   unrestricted list of all the labels placed, there). *)
let apply_step t (cam : Camera.t) ~key ~k ~bearing ~cand ~reach
    (own_placed : P.placed array) (poi_placed : P.placed array) =
  let time = now () -. t.base in
  let ppu = Camera.pixels_per_unit cam in
  let box = Camera.region cam ~margin:0.25 in
  let new_zoom = P.step_zoom ~base:(base_of t key) k in
  let below_new = t.hide && cam.zoom <. new_zoom -. hide_margin in
  let stepping_down =
    match t.shown with
    | Some (pk, pk_step) -> new_zoom <. P.step_zoom ~base:(base_of t pk) pk_step
    | None -> false
  in
  (* Track which ranks were actually in the old [t.items] so labels that were
     off-screen outside the old box do not enter [dying] and flash on exit. *)
  let was_active = Int_tbl.create 64 in
  List.iter
    (fun it -> if it.dir >. 0. then Int_tbl.replace was_active it.rank ())
    t.items;
  let prev =
    match t.step with
    | Some s -> Array.of_list (near_items ~ppu box s t.items)
    | None -> [||]
  in
  let first_load = t.instant_initial && Option.is_none t.shown in
  if Option.is_some t.shown then t.instant_initial <- false;
  let stamp = if first_load then time -. fade_in_ms else time in
  let old = Item_tbl.create (2 * Array.length prev) in
  Array.iteri (fun i it -> Item_tbl.add old it i) prev;
  let kept = Array.make (Array.length prev) false in
  let s = { own_placed; poi_placed; cand; reach; at = stamp } in
  let fresh = ref [] in
  iter_near ~ppu box s (fun rank c p ->
      let it =
        {
          c;
          p;
          rank;
          instance = P.instance p;
          t0 = stamp;
          dir = 1.;
          hid = Float.nan;
          plen = Float.nan;
          awaited = false;
        }
      in
      (match Item_tbl.find_opt old it with
      | Some i ->
          Item_tbl.remove old it;
          kept.(i) <- true;
          it.awaited <- prev.(i).awaited;
          if Float.is_nan prev.(i).hid then it.t0 <- prev.(i).t0
          else if Camera.tilted cam then begin
            (* Hidden for want of room: not shown for a moment by each placement. *)
            it.hid <- prev.(i).hid;
            it.t0 <- prev.(i).t0
          end
          else if below_new then
            (* Still zoomed out below the arriving step: keep hidden so an
               intermediate step never flashes occluded labels back in. *)
            it.hid <- prev.(i).hid
            (* Else: back at or above the step's zoom; fade in again. *)
      | None -> ());
      fresh := it :: !fresh);
  let dying = ref [] in
  if not (stepping_down || below_new) then
    Array.iteri
      (fun i it ->
        if (not kept.(i)) && Int_tbl.mem was_active it.rank then begin
          let t0 = if Float.is_nan it.hid then time else it.hid in
          if time -. t0 <. fade_out_ms then
            dying :=
              {
                it with
                rank = -1;
                t0;
                dir = -1.;
                hid = Float.nan;
                awaited = false;
              }
              :: !dying
        end)
      prev;
  let fading =
    if stepping_down || below_new then []
    else
      List.filter
        (fun it -> it.dir <. 0. && time -. it.t0 <. fade_out_ms)
        t.items
  in
  let items = List.rev_append !fresh (List.rev_append !dying fading) in
  t.items <- items;
  t.has_lines <- List.exists (fun it -> it.c.line && not it.c.shield) items;
  t.step <- Some s;
  t.raster_box <- box;
  t.reset_in_box <- false;
  t.shown <- Some (key, k);
  t.shown_bearing <- bearing

let apply t (cam : Camera.t) j k (own_placed : P.placed array)
    (poi_placed : P.placed array) =
  let own_cands = P.candidates j.chain
  and poi_cands =
    match j.poi_chain with Some pc -> P.candidates pc | None -> [||]
  in
  let n0 = Array.length own_placed in
  let cand r =
    if r < n0 then own_cands.(own_placed.(r).cand)
    else poi_cands.(poi_placed.(r - n0).cand)
  in
  let placed_of r = if r < n0 then own_placed.(r) else poi_placed.(r - n0) in
  apply_step t cam ~bearing:t.chain_bearing ~key:j.key ~k ~cand
    ~reach:(fun r -> reach ~icon_only:(placed_of r).icon_only (cand r))
    own_placed poi_placed;
  (* After a worker fallback, once a local step replaces [t.step] we can release
     the worker's cached candidate buffers while keeping its stats. *)
  if Option.is_none t.remote then Option.iter Label_remote.clear_rows t.worker;
  let count (placed : P.placed array) cands =
    let n = ref 0 and m = ref 0 in
    Array.iter
      (fun (p : P.placed) ->
        if (cands.(p.cand) : P.candidate).icon >. 0. then incr m else incr n)
      placed;
    (!n, !m)
  in
  let n0, m0 = count own_placed (P.candidates j.chain) in
  let n1, m1 =
    match j.poi_chain with
    | Some pc -> count poi_placed (P.candidates pc)
    | None -> (0, 0)
  in
  t.n_placed <- n0 + n1;
  t.n_pois <- m0 + m1;
  t.eligible_pending <- Some (j, k);
  let r0 = t.f_raster in
  rasterise t cam ~moved:true ~force:true;
  t.dirty <- true;
  t.f_raster -. r0

(* At most [budget_ms] of measuring and placing per frame (measured before: a single
   placement took up to 37 ms at the desktop, 75 ms on a phone), the rest at the next
   frames; what is shown meanwhile stays. While no label is shown at all (the page
   loading), [first_budget_ms]: the first labels come sooner. *)
let budget_ms = 4.
let first_budget_ms = 12.

let work t (cam : Camera.t) (j : job) ~deadline =
  let t0 = now () in
  let continue () = now () <. deadline in
  let k = P.level ~base:j.base cam.label_zoom in
  let applied = ref false in
  begin match t.shown with
  | Some (key, k')
    when List.equal Int.equal key j.key
         && k' = k
         && t.shown_bearing =. t.chain_bearing ->
      ()
  | _ -> (
      j.frames <- j.frames + 1;
      (* The points of interest's chain advances the labels' first (under it). *)
      let r =
        match j.poi_chain with
        | None ->
            Option.map (fun b -> (b, [||])) (P.advance j.chain k ~continue)
        | Some pc -> (
            match P.advance pc k ~continue with
            | None -> None
            | Some pp ->
                Option.map
                  (fun b -> (b, pp))
                  (P.advance j.chain k ~continue:(fun () -> true)))
      in
      t.f_place <- t.f_place +. (now () -. t0);
      match r with
      | Some (b, pp) ->
          applied := true;
          let t1 = now () in
          let raster_dt = apply t cam j k b pp in
          t.f_apply <- t.f_apply +. (now () -. t1 -. raster_dt)
      | None -> ())
  end;
  let dt = now () -. t0 in
  j.work_ms <- j.work_ms +. dt;
  (match t.shown with
  | Some (key, _) when key == j.key && not j.applied ->
      j.applied <- true;
      t.jobs <- t.jobs + 1;
      t.job_ms <- now () -. j.created;
      t.job_max_ms <- Float.max t.job_max_ms t.job_ms;
      t.job_frames <- j.frames;
      t.job_work_ms <- j.work_ms;
      t.job_max_work_ms <- Float.max t.job_max_work_ms j.work_ms
  | _ -> ());
  if dt >. 0.05 then begin
    t.placements <- t.placements + 1;
    t.place_ms <- dt;
    t.place_max_ms <- Float.max t.place_max_ms dt;
    t.place_total_ms <- t.place_total_ms +. dt
  end;
  !applied

(* A text is measured the first time the chain tries it (only the labels eligible up to
   the step asked are); a text larger than the atlas keeps a width of 0: never placed. *)
let measure t _ (c : P.candidate) =
  if (not (String.equal c.text "")) && Text_atlas.fits t.atlas ~cls:c.cls c.text
  then begin
    let width, height = Text_atlas.size t.atlas ~cls:c.cls c.text in
    { c with width; height }
  end
  else c

let min_size t _ (c : P.candidate) =
  if not (String.equal c.text "") then
    Text_atlas.min_size t.atlas ~cls:c.cls c.text
  else (0., 0.)

(* A chain over the candidates of a pass, in their order (merged, not sorted again). *)
let make_chain ?under ?one_band t ~base (pass : pass) =
  t.chains <- t.chains + 1;
  P.chain ?under ?one_band
    ~rotation:(Camera.rotation t.chain_bearing)
    ~measure:(measure t) ~min_size:(min_size t)
    ~order:(P.ranking_order pass.ranking)
    ~base
    (P.ranking_cands pass.ranking)
    pass.zooms

let set_trees t i trees =
  (match trees with
  | Some a -> Int_tbl.replace t.trees i a
  | None -> Int_tbl.remove t.trees i);
  t.trees_version <- t.trees_version + 1

let tree_chunks t =
  if t.enabled then Int_tbl.fold (fun i _ l -> i :: l) t.trees [] else []

let trees t =
  ( t.trees_version,
    fun () ->
      if t.enabled then Int_tbl.fold (fun _ a l -> a :: l) t.trees [] else [] )

(* A chunk decoded, if it is the same one. *)
let lookup t i (l : Map_labels.t) =
  match Int_tbl.find_opt t.chunks i with
  | Some c when c.labels == l -> Some c
  | _ -> None

(* The chain of the tier's own labels is kept when only the label sets change (those of
   the points of interest of zoom 17 arriving or leaving): its steps are not computed
   again. The chunks decoded are kept for those of the current set and of the new
   one. *)
let start_prep t (s : (int * Map_labels.t) list) key =
  let m = t.manifest in
  let base =
    match s with
    | (i, _) :: _ ->
        (* The loader keeps a tier until 0.3 zoom below it (hysteresis): the chain starts
           below that, so that labels are never placed at a zoom above the view's. *)
        m.tiers.(Map_manifest.tier_of_chunk m i).min_zoom -. 0.5
    | [] -> 0.
  in
  let ntiers = Array.length m.tiers in
  let set_chunks, own_chunks =
    List.partition
      (fun (i, _) -> Map_manifest.label_tier_of_chunk m i >= ntiers)
      s
  in
  let high_chunks =
    List.filter
      (fun (i, (ch : Map_labels.t)) ->
        match lookup t i ch with
        | Some c -> Array.length c.high.cands > 0
        | None -> Array.exists (is_high t) ch.labels)
      set_chunks
  in
  let base_key = List.map fst own_chunks @ List.map fst high_chunks in
  let kept =
    match t.job with
    | Some j when List.equal Int.equal j.base_key base_key && j.base =. base ->
        Some (j.own, j.chain)
    | _ -> None
  in
  let wanted = Int_tbl.create 512 in
  List.iter (fun i -> Int_tbl.replace wanted i ()) key;
  Option.iter
    (fun (j : job) -> List.iter (fun i -> Int_tbl.replace wanted i ()) j.key)
    t.job;
  Int_tbl.filter_map_inplace
    (fun i c -> if Int_tbl.mem wanted i then Some c else None)
    t.chunks;
  Int_tbl.fold
    (fun i _ l -> if Int_tbl.mem wanted i then l else i :: l)
    t.trees []
  |> List.iter (fun i -> set_trees t i None);
  let todo pass l = List.map (fun (i, ch) -> (pass, i, ch)) l in
  {
    set_key = key;
    own_chunks;
    set_chunks;
    high_chunks;
    prep_base = base;
    kept;
    todo =
      (if Option.is_some kept then [] else todo 0 own_chunks)
      @ todo 1 set_chunks;
    own_work = None;
    poi_work = None;
    taken = now ();
    prep_ms = 0.;
    prep_frames = 0;
  }

let make_job t (p : prep) =
  let pass_of w chunks ~high =
    let ranking = P.ranked w in
    let zooms part =
      List.map (fun (i, l) -> part (Option.get (lookup t i l)))
    in
    {
      ranking;
      zooms =
        Array.concat
          (zooms (fun c -> c.chunk_zooms) chunks
          @ zooms (fun c -> c.high_zooms) high);
    }
  in
  let base = p.prep_base in
  let own, chain =
    match p.kept with
    | Some k -> k
    | None ->
        let own =
          pass_of (Option.get p.own_work) p.own_chunks ~high:p.high_chunks
        in
        (own, make_chain ~one_band:true t ~base own)
  in
  let pois = pass_of (Option.get p.poi_work) p.set_chunks ~high:[] in
  let poi_chain =
    if Array.length pois.zooms = 0 then None
    else Some (make_chain ~under:chain t ~base pois)
  in
  t.last_own <- Some own.ranking;
  t.last_pois <- Some pois.ranking;
  let wanted = Int_tbl.create 512 in
  List.iter (fun i -> Int_tbl.replace wanted i ()) p.set_key;
  Int_tbl.filter_map_inplace
    (fun i c -> if Int_tbl.mem wanted i then Some c else None)
    t.chunks;
  {
    key = p.set_key;
    base_key = List.map fst p.own_chunks @ List.map fst p.high_chunks;
    own;
    pois;
    base;
    chain;
    poi_chain;
    created = p.taken;
    frames = 0;
    work_ms = 0.;
    applied = false;
  }

(* Some work on the set being prepared until [deadline] (at least a chunk decoded or a
   merge); its job once made. *)
let prepare t (p : prep) ~deadline =
  let t0 = now () in
  let units = ref 0 in
  let go () = !units = 0 || now () <. deadline in
  let rec decode_next () =
    match p.todo with
    | (pass, i, l) :: rest when go () ->
        p.todo <- rest;
        if Option.is_none (lookup t i l) then begin
          let td = now () in
          let c, sort_ms = decode t ~pass i l in
          Int_tbl.replace t.chunks i c;
          (if pass = 1 && not (Int_tbl.mem t.trees i) then
             match Trees.of_labels t.styles l with
             | [||] -> ()
             | a -> set_trees t i (Some a));
          t.decoded <- t.decoded + 1;
          t.candidates_ms <- t.candidates_ms +. (now () -. td -. sort_ms);
          t.order_ms <- t.order_ms +. sort_ms;
          incr units
        end;
        decode_next ()
    | _ -> ()
  in
  decode_next ();
  if List.is_empty p.todo then begin
    let tr = now () in
    let ranked l =
      List.map (fun (i, ch) -> (Option.get (lookup t i ch)).ranked) l
    and high l =
      List.map (fun (i, ch) -> (Option.get (lookup t i ch)).high) l
    in
    if Option.is_none p.kept && Option.is_none p.own_work && go () then begin
      p.own_work <-
        Some
          (P.rank ?prev:t.last_own (ranked p.own_chunks @ high p.high_chunks));
      incr units
    end;
    if Option.is_none p.poi_work && go () then begin
      p.poi_work <- Some (P.rank ?prev:t.last_pois (ranked p.set_chunks));
      incr units
    end;
    let merge = function
      | Some w ->
          while (not (P.rank_done w)) && go () do
            ignore (P.rank_step w : bool);
            incr units
          done
      | None -> ()
    in
    merge p.own_work;
    merge p.poi_work;
    t.order_ms <- t.order_ms +. (now () -. tr)
  end;
  let finished = function Some w -> P.rank_done w | None -> false in
  let ready =
    List.is_empty p.todo
    && (Option.is_some p.kept || finished p.own_work)
    && finished p.poi_work
  in
  let job =
    if ready && go () then begin
      let tc = now () in
      let j = make_job t p in
      t.chain_ms <- t.chain_ms +. (now () -. tc);
      Some j
    end
    else None
  in
  p.prep_ms <- p.prep_ms +. (now () -. t0);
  p.prep_frames <- p.prep_frames + 1;
  job

(* The labels of the view have been waited for a while: they may never come (without a
   network). *)
let late t =
  (not (Float.is_nan t.pending_at)) && now () -. t.pending_at >. 3000.

(* After a placement step (either kind): the box, the images, the fades. *)
let tidy t (cam : Camera.t) ~raster t_start =
  (* While zooming out below the shown step with a coarser step pending, do not
     pull in and rasterise off-screen labels from the outdated dense step. *)
  let skip_grow = is_below t cam && t.pending in
  let moved = (not skip_grow) && leaves t cam in
  if moved then rebuild t cam;
  (* What was left to draw is, once the zoom stops: the coarser step may never come
     (without a network), and frames would be asked for until then. *)
  let still = cam.zoom =. t.tidy_zoom in
  t.tidy_zoom <- cam.zoom;
  if not t.pending then t.pending_at <- nan
  else if Float.is_nan t.pending_at then t.pending_at <- t_start;
  if moved || (raster && ((not skip_grow) || still)) then
    rasterise t cam ~moved ~force:false;
  (* Drop finished fade-outs. *)
  let time = now () -. t.base in
  if
    List.exists
      (fun it -> it.dir <. 0. && time -. it.t0 >=. fade_out_ms)
      t.items
  then begin
    let items =
      List.filter
        (fun it -> it.dir >. 0. || time -. it.t0 <. fade_out_ms)
        t.items
    in
    t.items <- items;
    t.has_lines <- List.exists (fun it -> it.c.line && not it.c.shield) items;
    t.dirty <- true
  end;
  t.update_ms <- now () -. t_start

(* The step of the view's set shown (with the worker). *)
let remote_shown t (cam : Camera.t) =
  t.remote_pages_ok
  &&
  match t.shown with
  | Some (key, k) ->
      List.equal Int.equal key t.remote_key
      && k = P.level ~base:(base_of t key) cam.label_zoom
      && t.shown_bearing =. cam.label_bearing
  | None -> false

(* With the worker (labelworker=1): the view's label chunks and zoom sent; a result of
   the view's step shown as a placement of its own would be. The label chunks of the
   view are sent once the pages of its geometry are loaded (the loader's order: the
   map of the view before its labels); until then the last set sent stays. *)
let update_remote t rm (cam : Camera.t) =
  let r = rm.r in
  let t_start = now () in
  if Text_atlas.set_dpr t.atlas cam.dpr then drop_placed t;
  let q : Chunk_loader.label_request = rm.source () in
  let key, pages_ok =
    if q.view_requested then (q.key, q.pages_ok) else (t.remote_key, false)
  in
  t.remote_key <- key;
  t.remote_pages_ok <- pages_ok;
  t.raster_frame <- true;
  (* The images arrived, at most [upload_max_bytes] in the frame (those a result
     applied below finds drawn in advance too). *)
  let bytes0 = (Text_atlas.stats t.atlas).upload_bytes in
  let upload () =
    let t0 = now () in
    let max_bytes =
      upload_max_bytes - ((Text_atlas.stats t.atlas).upload_bytes - bytes0)
    in
    if max_bytes > 0 && Text_atlas.upload_arrived t.atlas ~max_bytes > 0 then begin
      Label_remote.mark r "upload";
      t.dirty <- true
    end;
    let dt = now () -. t0 in
    t.f_raster <- t.f_raster +. dt;
    t.f_atlas <- t.f_atlas +. dt;
    t.f_upload <- t.f_upload +. dt
  in
  upload ();
  if t.remote_draw && t.remote_pre then begin
    Label_remote.set_images r
      ~box:(Camera.region cam ~margin:0.25)
      ~inner:(Camera.region cam ~margin:0.)
      ~ppu:(Camera.pixels_per_unit cam)
      ~atlas_gen:(Text_atlas.generation t.atlas)
  end;
  (* The middle of its step, all the worker needs: not a message at each frame of a zoom. *)
  let zoom =
    let base = base_of t key in
    P.step_zoom ~base (P.level ~base cam.label_zoom) +. (P.step /. 2.)
  in
  Label_remote.view r ~key ~pages_ok ~map_ok:q.map_ok ~zoom
    ~bearing:cam.label_bearing ~dpr:cam.dpr
    ~ah:(Text_atlas.height t.atlas);
  let applied = ref false in
  (match Label_remote.take r with
  | Some (res : Label_remote.result) when res.dpr =. cam.dpr ->
      (* Apply any result at the current DPR even if [cam.zoom] crossed a step
         boundary before [take] ran: dropping it while the worker already set
         [st.shown = Some (key, k)] would deadlock if zoom jitters back to [k]. *)
      applied := true;
      let prev_key = Option.map fst t.shown in
      let t0 = now () in
      let n0 = Array.length res.own in
      let entry i = if i < n0 then res.own.(i) else res.pois.(i - n0) in
      let placed_of i =
        if i < n0 then res.own_placed.(i) else res.poi_placed.(i - n0)
      in
      let r0 = Label_remote.frame_read_ms r in
      Label_remote.mark r "apply";
      apply_step t cam ~key:res.key ~k:res.k ~bearing:res.bearing
        ~cand:(fun i -> Label_remote.read r (entry i))
        ~reach:(fun i ->
          Label_remote.reach ~icon_only:(placed_of i).icon_only (entry i))
        res.own_placed res.poi_placed;
      t.f_apply <-
        t.f_apply +. (now () -. t0) -. (Label_remote.frame_read_ms r -. r0);
      t.n_placed <- res.placed;
      t.n_pois <- res.pois_placed;
      t.n_candidates <- res.candidates;
      t.n_poi_candidates <- res.poi_candidates;
      t.eligible_pending <- None;
      rasterise t cam ~moved:true ~force:true;
      upload ();
      t.dirty <- true;
      let new_set =
        match prev_key with
        | Some pk -> not (List.equal Int.equal pk res.key)
        | None -> true
      in
      if new_set && List.equal Int.equal res.key key then t.jobs <- t.jobs + 1;
      let dt = now () -. t0 in
      t.placements <- t.placements + 1;
      t.place_ms <- dt;
      t.place_max_ms <- Float.max t.place_max_ms dt;
      t.place_total_ms <- t.place_total_ms +. dt
  | _ -> ());
  t.pending <- not (remote_shown t cam);
  tidy t cam ~raster:(not !applied) t_start;
  (* A pan rebuild in [tidy] may have hit pre-drawn images in [t.pre]; upload
     them immediately so they appear on this frame rather than a frame later. *)
  if Text_atlas.has_arrived t.atlas then upload ();
  (* Waiting for the worker: for the view's labels, or for images it was asked to draw. *)
  Label_remote.check r ~waiting:t.pending
    ~images:(Text_atlas.waiting t.atlas > 0);
  Text_atlas.send t.atlas;
  t.f_read <- Label_remote.frame_read_ms r;
  Label_remote.end_frame r

let update_local t (cam : Camera.t) set =
  let t_start = now () in
  if Text_atlas.set_dpr t.atlas cam.dpr then begin
    t.job <- None;
    t.prep <- None;
    drop_placed t
  end;
  if cam.label_bearing <>. t.chain_bearing then begin
    t.job <- None;
    t.prep <- None;
    t.chain_bearing <- cam.label_bearing
  end;
  let deadline =
    t_start
    +.
    if List.is_empty t.items && t.n_placed + t.n_pois = 0 then first_budget_ms
    else budget_ms
  in
  (* A new set: prepared (the current job stays meanwhile), unless it is the current
     job's again. *)
  (match set with
  | Some s ->
      let key = List.map fst s in
      let same (k : int list) = List.equal Int.equal k key in
      if Option.fold ~none:false ~some:(fun (j : job) -> same j.key) t.job then
        t.prep <- None
      else if
        not (Option.fold ~none:false ~some:(fun p -> same p.set_key) t.prep)
      then t.prep <- Some (start_prep t s key)
  | None -> ());
  (match t.prep with
  | Some p -> (
      match prepare t p ~deadline with
      | Some j ->
          t.prep <- None;
          t.job <- Some j;
          t.new_jobs <- t.new_jobs + 1;
          t.new_job_ms <- p.prep_ms;
          t.new_job_max_ms <- Float.max t.new_job_max_ms p.prep_ms;
          t.new_job_total_ms <- t.new_job_total_ms +. p.prep_ms
      | None -> ())
  | None -> ());
  let applied =
    match t.job with
    | Some j when Option.is_none t.prep -> work t cam j ~deadline
    | _ -> false
  in
  t.pending <-
    (Option.is_some t.prep
    ||
    match t.job with
    | Some j -> (
        match t.shown with
        | Some (key, k) ->
            not
              (List.equal Int.equal key j.key
              && k = P.level ~base:j.base cam.label_zoom
              && t.shown_bearing =. t.chain_bearing)
        | None -> true)
    | None -> false);
  tidy t cam ~raster:(not applied) t_start

(* The worker failed (did not start, crashed, stopped answering): the page places the
   labels from now on, as without the worker. What is shown stays until its own
   placement replaces it (the same labels keep their fades). *)
let fall_back t rm reason =
  t.remote <- None;
  t.raster_frame <- false;
  if t.remote_draw then begin
    (* Drawn here again, from an empty atlas. *)
    Text_atlas.set_drawer t.atlas None;
    t.raster_pending <- true;
    t.dirty <- true
  end;
  t.fallback <- Some reason;
  t.shown <- None;
  t.pending <- true;
  rm.on_fallback ()

let update t (cam : Camera.t) set =
  t.f_place <- 0.;
  t.f_apply <- 0.;
  t.f_read <- 0.;
  t.f_raster <- 0.;
  t.f_atlas <- 0.;
  t.f_upload <- 0.;
  t.f_reset <- 0.;
  t.f_readback <- 0.;
  t.f_texts <- 0;
  t.f_uploads <- 0;
  t.f_layout <- 0.;
  (match t.remote with
  | Some rm -> (
      match Label_remote.failed rm.r with
      | Some reason -> fall_back t rm reason
      | None -> ())
  | None -> ());
  match t.remote with
  | Some rm -> update_remote t rm cam
  | None -> update_local t cam set

(* Contour numbers have the lowest priority. Test against the placed vector
   labels before touching the atlas. A line label fits inside its half-length
   around the anchor, in any orientation. *)
let contour_count t = if t.enabled then List.length t.gaps else 0

let set_contours t cam ~step candidates =
  let clear () =
    t.previous_contours <- [];
    t.contours_stale <- false;
    t.contour_step <- 0;
    t.contour_ppu <- nan;
    t.contour_declutter_ppu <- nan;
    if not (List.is_empty t.contours) then begin
      t.contours <- [];
      t.dirty <- true
    end
  in
  let same (a : Relief.contour) (b : Relief.contour) =
    a.x =. b.x && a.y =. b.y && a.metres = b.metres && a.tx =. b.tx
    && a.ty =. b.ty
  in
  let select_contours ~ppu ~span_scale ~step list =
    let accepted = ref [] in
    (* Precompute obstacle shapes once for active, visible, non-hidden vector
       labels so [set_contours] does not reallocate [P.icon_box] tuples or test
       hidden/off-screen items on every contour candidate. *)
    let vx0, vy0, vx1, vy1 = view_box cam 0.25 in
    let obstacles =
      if List.is_empty list then [||]
      else
        List.filter_map
          (fun it ->
            if it.dir <. 0. || not (Float.is_nan it.hid) then None
            else
              let c = it.c in
              let r =
                (21. +. c.padding +. reach ~icon_only:it.p.icon_only c) /. ppu
              in
              if
                it.p.x <. vx0 -. r
                || it.p.x >. vx1 +. r
                || it.p.y <. vy0 -. r
                || it.p.y >. vy1 +. r
              then None
              else
                let radius = 21. +. c.padding in
                if c.line && not c.shield then
                  let rr = radius +. (c.width /. 2.) +. (c.height /. 2.) in
                  Some (`Circle (it.p.x, it.p.y, rr *. rr))
                else if c.icon >. 0. then
                  let x0, y0, x1, y1 =
                    P.icon_box ~icon_only:it.p.icon_only c 0. 0.
                  in
                  Some
                    (`Icon
                       ( it.p.x,
                         it.p.y,
                         x0 -. radius,
                         y0 -. radius,
                         x1 +. radius,
                         y1 +. radius ))
                else
                  Some
                    (`Box
                       ( it.p.x,
                         it.p.y,
                         radius +. (c.width /. 2.),
                         radius +. (c.height /. 2.) )))
          t.items
        |> Array.of_list
    in
    let n_obs = Array.length obstacles in
    let overlaps (a : Relief.contour) =
      let rec go i =
        if i >= n_obs then false
        else
          let hit =
            match Array.unsafe_get obstacles i with
            | `Circle (px, py, r2) ->
                let dx = (a.x -. px) *. ppu and dy = (a.y -. py) *. ppu in
                (dx *. dx) +. (dy *. dy) <. r2
            | `Icon (px, py, x0, y0, x1, y1) ->
                let dx, dy =
                  Camera.turn cam ((a.x -. px) *. ppu) ((a.y -. py) *. ppu)
                in
                dx >. x0 && dx <. x1 && -.dy >. y0 && -.dy <. y1
            | `Box (px, py, hw, hh) ->
                let dx, dy =
                  Camera.turn cam ((a.x -. px) *. ppu) ((a.y -. py) *. ppu)
                in
                abs_float dx <. hw && abs_float dy <. hh
          in
          hit || go (i + 1)
      in
      go 0
    in
    let interval = 5 * step in
    let free (a : Relief.contour) =
      let span = a.span *. span_scale in
      if span <. 5. then false
      else
        let is_major = a.metres mod interval = 0 in
        let close (b : Relief.contour) =
          let d =
            if not is_major then
              if a.metres = b.metres then contour_style.repeat_px *. 1.4
              else 190.
            else if a.metres = b.metres then contour_style.repeat_px
            else 110.
          in
          let dx = (a.x -. b.x) *. ppu and dy = (a.y -. b.y) *. ppu in
          (dx *. dx) +. (dy *. dy) <. d *. d
        in
        if List.exists close !accepted then false
        else
          (* Long spans have first choice. In the remaining space allow the
             contour to bend within the rounded ends of the gap. *)
          let width, _ =
            Text_atlas.size t.atlas ~cls:(Array.length t.styles)
              (string_of_int a.metres)
          in
          span
          >=. Float.max 5. ((width /. 2.) -. contour_style.halo_px -. 1. -. 6.)
          && not (overlaps a)
    in
    List.iter (fun a -> if free a then accepted := a :: !accepted) list;
    !accepted
  in
  let hold_contours () =
    t.contours_stale <- true;
    if not (List.is_empty t.contours) then begin
      let ppu = Camera.pixels_per_unit cam in
      let step_grew = t.contour_step > 0 && step > t.contour_step in
      let zoomed_out =
        Float.is_finite t.contour_declutter_ppu
        && ppu <. t.contour_declutter_ppu
      in
      if step_grew || zoomed_out then begin
        let interval = 5 * step in
        let valid =
          List.filter
            (fun (a : Relief.contour) ->
              if step > 50 then a.metres mod interval = 0
              else a.metres mod step = 0)
            (List.rev t.contours)
        in
        let ordered =
          if step_grew then
            let majors, minors =
              List.partition
                (fun (a : Relief.contour) -> a.metres mod interval = 0)
                valid
            in
            majors @ minors
          else valid
        in
        let span_scale =
          if Float.is_finite t.contour_ppu && t.contour_ppu >. 0. then
            ppu /. t.contour_ppu
          else 1.
        in
        let kept = select_contours ~ppu ~span_scale ~step ordered in
        t.contour_declutter_ppu <- ppu;
        if step_grew then t.contour_step <- step;
        if not (List.equal same kept t.contours) then begin
          t.contours <- kept;
          t.dirty <- true
        end
      end
    end
  in
  if not (t.enabled && Array.length t.styles < max_classes) then ()
  else if step <= 0 then clear ()
  else
    match candidates with
    | Some [] -> clear ()
    | None -> hold_contours ()
    | Some _ when (t.pending && not (late t)) || t.raster_pending ->
        hold_contours ()
    | Some candidates
      when t.dirty || t.contours_stale || t.previous_contours != candidates ->
        t.previous_contours <- candidates;
        t.contours_stale <- false;
        t.contour_step <- step;
        let ppu = Camera.pixels_per_unit cam in
        let accepted = select_contours ~ppu ~span_scale:1. ~step candidates in
        t.contour_ppu <- ppu;
        t.contour_declutter_ppu <- ppu;
        if not (List.equal same accepted t.contours) then begin
          t.contours <- accepted;
          t.dirty <- true
        end
    | Some _ -> ()

(* ---- Layout ---- *)

let grow ?(preserve_v = 0) ?(preserve_i = 0) t ~vertices ~indices =
  if Bigarray.Array1.dim t.verts < floats * vertices then begin
    let next =
      Bigarray.Array1.create Bigarray.float32 Bigarray.c_layout
        (floats * max vertices (2 * Bigarray.Array1.dim t.verts / floats))
    in
    if preserve_v > 0 then
      Bigarray.Array1.blit
        (Bigarray.Array1.sub t.verts 0 (floats * preserve_v))
        (Bigarray.Array1.sub next 0 (floats * preserve_v));
    t.verts <- next
  end;
  if Bigarray.Array1.dim t.idx < indices then begin
    let next =
      Bigarray.Array1.create Bigarray.int32 Bigarray.c_layout
        (max indices (2 * Bigarray.Array1.dim t.idx))
    in
    if preserve_i > 0 then
      Bigarray.Array1.blit
        (Bigarray.Array1.sub t.idx 0 preserve_i)
        (Bigarray.Array1.sub next 0 preserve_i);
    t.idx <- next
  end

(* ---- Zooming out below the step shown (December 17, 2026) ---- *)

(* The labels of a step are placed apart at its zoom and stay so above it; below it,
   until the step of the view is shown, their anchors converge while their size stays:
   they would pile up. So below the step's zoom (by more than [hide_margin]), each
   layout takes the labels shown in the step's order (its own labels, then points of
   interest) and immediately hides any label that meets one taken before it (their
   boxes as placed: with their padding), or a line label whose path became shorter
   than its text; dying fade-out items that collide are dropped immediately too.
   Hidden labels stay hidden until the zoom is back above the step's (then fade in)
   or a new step replaces them. Nothing changes at or above the step's zoom, so what
   a step shows settled is as before. *)

(* [f x0 y0 x1 y1] for the boxes of an item (CSS pixels from the view's centre, y up), with
   [pad] times its padding: an icon's and text's, a text's, or along a line label's
   ribbon (every other strip, from [strips]). *)
let item_boxes cam ~pad it (strips : P.strip array) f =
  let c = it.c in
  let x, y = Camera.offset cam (it.p.x, it.p.y) in
  let pd = pad *. c.padding in
  if Array.length strips > 0 then begin
    let hh = (c.height /. 2.) +. pd in
    let n = Array.length strips in
    let i = ref 0 in
    while !i < n do
      let (s : P.strip) = strips.(!i) in
      let sx, sy = Camera.offset cam (s.px, s.py) in
      f (sx -. hh) (sy -. hh) (sx +. hh) (sy +. hh);
      i := if !i = n - 1 then n else min (n - 1) (!i + 2)
    done
  end
  else if c.icon >. 0. then begin
    (* [P.poi_boxes] has y down (the text below the icon), these boxes y up. *)
    let d = c.padding -. pd in
    List.iter
      (fun (x0, y0, x1, y1) -> f (x0 +. d) (-.y1 +. d) (x1 -. d) (-.y0 -. d))
      (P.poi_boxes ~icon_only:it.p.icon_only c x (-.y))
  end
  else
    let hw = (c.width /. 2.) +. pd and hh = (c.height /. 2.) +. pd in
    f (x -. hw) (y -. hh) (x +. hw) (y +. hh)

let path_length it =
  if Float.is_nan it.plen then begin
    let c = it.c in
    let l = ref 0. in
    for i = 1 to Array.length c.xs - 1 do
      l :=
        !l +. Float.hypot (c.xs.(i) -. c.xs.(i - 1)) (c.ys.(i) -. c.ys.(i - 1))
    done;
    it.plen <- !l
  end;
  it.plen

let dc_cell = 64.

let declutter t (cam : Camera.t) ~below entries =
  let time = now () -. t.base in
  if below then
    begin if cam.width >. 0. && cam.height >. 0. then begin
      let t0 = now () in
      let ppu = Camera.pixels_per_unit cam in
      (* The grid: over twice the view around its centre, boxes beyond its edges in its
         edge cells. *)
      let gw = max 1 (int_of_float (Float.ceil (2. *. cam.width /. dc_cell)))
      and gh =
        max 1 (int_of_float (Float.ceil (2. *. cam.height /. dc_cell)))
      in
      if Array.length t.dc_cells < gw * gh then
        t.dc_cells <- Array.make (gw * gh) []
      else Array.fill t.dc_cells 0 (gw * gh) [];
      t.dc_n <- 0;
      let ox = cam.width and oy = cam.height in
      let cells x0 y0 x1 y1 f =
        let g v o n =
          max 0 (min (n - 1) (int_of_float ((v +. o) /. dc_cell)))
        in
        let gx0 = g x0 ox gw and gx1 = g x1 ox gw in
        let gy0 = g y0 oy gh and gy1 = g y1 oy gh in
        for gy = gy0 to gy1 do
          for gx = gx0 to gx1 do
            f ((gy * gw) + gx)
          done
        done
      in
      let meets x0 y0 x1 y1 =
        let b = t.dc_boxes in
        let hit = ref false in
        cells x0 y0 x1 y1 (fun key ->
            if not !hit then
              List.iter
                (fun i ->
                  let o = 4 * i in
                  if
                    Array.unsafe_get b o <. x1
                    && x0 <. Array.unsafe_get b (o + 2)
                    && Array.unsafe_get b (o + 1) <. y1
                    && y0 <. Array.unsafe_get b (o + 3)
                  then hit := true)
                (Array.unsafe_get t.dc_cells key));
        !hit
      in
      let add x0 y0 x1 y1 =
        if 4 * (t.dc_n + 1) > Array.length t.dc_boxes then begin
          let a = Array.make (2 * Array.length t.dc_boxes) 0. in
          Array.blit t.dc_boxes 0 a 0 (4 * t.dc_n);
          t.dc_boxes <- a
        end;
        let i = t.dc_n and o = 4 * t.dc_n in
        t.dc_boxes.(o) <- x0;
        t.dc_boxes.(o + 1) <- y0;
        t.dc_boxes.(o + 2) <- x1;
        t.dc_boxes.(o + 3) <- y1;
        t.dc_n <- i + 1;
        cells x0 y0 x1 y1 (fun key -> t.dc_cells.(key) <- i :: t.dc_cells.(key))
      in
      let hidden = ref 0 in
      let recent = ref false in
      let geom_collides it strips =
        (it.c.line && path_length it *. ppu <. it.c.width)
        ||
        let hit = ref false in
        (* In a tilted view, two names must not take turns as it moves: one hidden comes
           back later, with room around it, and one shown may come closer. *)
        let more =
          if not (Camera.tilted cam) then 0.
          else if Float.is_nan it.hid then
            if time -. it.t0 <. 1. then 4. else -3.
          else 14.
        in
        let shown = Float.is_nan it.hid in
        let behind_limit = if shown then 0.01 else -0.005 in
        (Camera.tilted cam
        && Camera.away cam (it.p.x, it.p.y) >. if shown then 2.6 else 2.45)
        || (item_boxes cam ~pad:1. it strips (fun x0 y0 x1 y1 ->
                if not !hit then
                  hit :=
                    meets (x0 -. more) (y0 -. more) (x1 +. more) (y1 +. more));
            !hit)
        || Camera.tilted cam
           && Camera.behind ~limit:behind_limit cam (it.p.x, it.p.y)
              >. behind_limit
      in
      List.iter
        (fun (it, _, _, strips) ->
          if it.dir >. 0. && it.rank >= 0 then
            if (not (Float.is_nan it.hid)) && not (Camera.tilted cam) then
              incr hidden
            else
              let cooldown =
                Camera.tilted cam
                && (not (Float.is_nan it.hid))
                && time -. it.hid <. 600.
              in
              if geom_collides it strips then begin
                (* Hide immediately rather than fading over 150 ms while converging
                   or during initial startup before labels are settled. *)
                if (not (Camera.tilted cam)) || t.instant_initial then
                  it.hid <- hidden_now
                else if Float.is_nan it.hid then begin
                  (* It fades out from what it was, nothing for a new one. *)
                  let seen = Float.min 1. ((time -. it.t0) /. fade_in_ms) in
                  if seen <=. 0. then it.hid <- hidden_now
                  else it.hid <- time -. (fade_out_ms *. (1. -. seen))
                end;
                incr hidden
              end
              else if cooldown then begin
                (* Blocked solely by the 600 ms anti-flicker cooldown: re-check once
                   it expires so this label can reappear. *)
                recent := true;
                incr hidden
              end
              else begin
                if not (Float.is_nan it.hid) then begin
                  it.hid <- Float.nan;
                  it.t0 <- time
                end;
                item_boxes cam ~pad:1. it strips add
              end
          else if it.dir <. 0. then
            if not (Float.is_nan it.hid) then ()
            else if geom_collides it strips then begin
              it.hid <- hidden_now;
              it.t0 <- hidden_now
            end
            else item_boxes cam ~pad:1. it strips add)
        entries;
      t.hidden <- !hidden;
      t.tilt_recent <- Camera.tilted cam && !recent;
      let dt = now () -. t0 in
      t.declutter_ms <- dt;
      t.declutter_max_ms <- Float.max t.declutter_max_ms dt;
      t.declutters <- t.declutters + 1
    end
    end
  else begin
    (* At or above the step's zoom (or a new step): those hidden fade in again. *)
    t.hidden <- 0;
    t.tilt_recent <- false;
    List.iter
      (fun it ->
        if it.dir >. 0. && not (Float.is_nan it.hid) then begin
          it.hid <- Float.nan;
          it.t0 <- time
        end)
      t.items
  end

let same_gaps a b =
  let rec go l1 l2 =
    match (l1, l2) with
    | [], [] -> true
    | (c1, w1) :: t1, (c2, w2) :: t2 ->
        c1 == c2 && Float.equal w1 w2 && go t1 t2
    | _ -> false
  in
  go a b

let upload_buffers t ~v_from ~nv ~i_from ~ni =
  if ni > 0 then begin
    let gl = t.gl in
    gl##bindVertexArray t.vao;
    gl##bindBuffer gl##._ARRAY_BUFFER_ t.vbuf;
    let vf = floats * nv in
    if vf > t.vbuf_cap then begin
      let cap = max vf (t.vbuf_cap + (t.vbuf_cap / 2) + (floats * 256)) in
      grow ~preserve_v:nv t ~vertices:(cap / floats) ~indices:0;
      let fv =
        Gl.typed_array Typed_array.Float32 (Bigarray.Array1.sub t.verts 0 cap)
      in
      gl##bufferData gl##._ARRAY_BUFFER_ fv gl##._DYNAMIC_DRAW_;
      t.vbuf_cap <- cap
    end
    else if nv > v_from then begin
      let fv =
        Gl.typed_array Typed_array.Float32
          (Bigarray.Array1.sub t.verts (floats * v_from)
             (floats * (nv - v_from)))
      in
      gl##bufferSubData gl##._ARRAY_BUFFER_ (4 * floats * v_from) fv
    end;
    if ni > t.ibuf_cap then begin
      let cap = max ni (t.ibuf_cap + (t.ibuf_cap / 2) + 512) in
      grow ~preserve_i:ni t ~vertices:0 ~indices:cap;
      let iv =
        Gl.typed_array Typed_array.Int32_signed
          (Bigarray.Array1.sub t.idx 0 cap)
      in
      gl##bufferData gl##._ELEMENT_ARRAY_BUFFER_ iv gl##._DYNAMIC_DRAW_;
      t.ibuf_cap <- cap
    end
    else if ni > i_from then begin
      let iv =
        Gl.typed_array Typed_array.Int32_signed
          (Bigarray.Array1.sub t.idx i_from (ni - i_from))
      in
      gl##bufferSubData gl##._ELEMENT_ARRAY_BUFFER_ (4 * i_from) iv
    end;
    gl##bindVertexArray_ Js.null
  end

let layout_lines_only t (cam : Camera.t) t0 =
  let ppu = Camera.pixels_per_unit cam in
  let ribbons =
    List.filter_map
      (fun (it, e) ->
        let c = it.c in
        let strips =
          P.ribbon ~rotation:(cam.cos, cam.sin) ~ppu c it.p
            ~step:(Float.max 3. (c.height /. 2.5))
        in
        if Array.length strips = 0 then None else Some (it, e, strips))
      t.line_entries
  in
  let extra_v =
    List.fold_left (fun n (_, _, s) -> n + (2 * Array.length s)) 0 ribbons
  in
  let extra_i =
    List.fold_left (fun n (_, _, s) -> n + (6 * (Array.length s - 1))) 0 ribbons
  in
  grow ~preserve_v:t.static_nv ~preserve_i:t.static_ni t
    ~vertices:(t.static_nv + extra_v) ~indices:(t.static_ni + extra_i);
  let v = t.verts and ix = t.idx in
  let nv = ref t.static_nv and ni = ref t.static_ni in
  let vert ~ax ~ay ~ox ~oy ~u ~w ~cls ~t0 ~dir ~snap ~lift =
    let o = floats * !nv in
    v.{o} <- ax -. t.ref_x;
    v.{o + 1} <- ay -. t.ref_y;
    v.{o + 2} <- ox;
    v.{o + 3} <- oy;
    v.{o + 4} <- u;
    v.{o + 5} <- w;
    v.{o + 6} <- float cls;
    v.{o + 7} <- t0;
    v.{o + 8} <- dir;
    v.{o + 9} <- snap;
    v.{o + 10} <- lift;
    incr nv
  in
  let quad a b c d =
    let i = !ni in
    let a = Int32.of_int a and c = Int32.of_int c in
    ix.{i} <- a;
    ix.{i + 1} <- Int32.of_int b;
    ix.{i + 2} <- c;
    ix.{i + 3} <- a;
    ix.{i + 4} <- c;
    ix.{i + 5} <- Int32.of_int d;
    ni := i + 6
  in
  List.iter
    (fun (it, (e : Text_atlas.entry), strips) ->
      let c = it.c in
      let cls = c.cls in
      let t0, dir =
        if Float.is_nan it.hid then (it.t0, it.dir) else (it.hid, -1.)
      in
      let x0 = float e.x and y0 = float e.y in
      let y1 = float (e.y + e.h) in
      let hh = float e.h /. 2. in
      Array.iteri
        (fun k (s : P.strip) ->
          let u = x0 +. (s.u *. float e.w) in
          let tx, ty = strip_tangent strips k in
          let lift = lift_of t ~x:s.px ~y:s.py ~tx ~ty in
          vert ~ax:s.px ~ay:s.py ~ox:(-.s.nx *. hh) ~oy:(-.s.ny *. hh) ~u ~w:y0
            ~cls ~t0 ~dir ~snap:0. ~lift;
          vert ~ax:s.px ~ay:s.py ~ox:(s.nx *. hh) ~oy:(s.ny *. hh) ~u ~w:y1 ~cls
            ~t0 ~dir ~snap:0. ~lift;
          if k > 0 then
            let b = !nv - 4 in
            quad b (b + 2) (b + 3) (b + 1))
        strips)
    ribbons;
  upload_buffers t ~v_from:t.static_nv ~nv:!nv ~i_from:t.static_ni ~ni:!ni;
  t.n_indices <- !ni;
  t.n_vertices <- !nv;
  t.layout_zoom <- cam.zoom;
  t.layouts <- t.layouts + 1;
  t.layout_ms <- now () -. t0;
  t.f_layout <- t.layout_ms

let layout t (cam : Camera.t) =
  let t0 = now () in
  let elapsed = t0 -. t.base in
  let below = is_below t cam || is_turned t cam || Camera.tilted cam in
  if
    (not t.dirty) && t.can_reuse_static && t.hidden = 0 && (not below)
    && (not (t.tilt_pitch >. 0.))
    && cam.bearing =. t.layout_bearing
    && elapsed <=. 3_600_000.
  then layout_lines_only t cam t0
  else begin
    (* Keep fade timestamps small enough for float32 in long-lived sessions (rebase hourly). *)
    if elapsed >. 3_600_000. then begin
      t.base <- t0;
      List.iter
        (fun it ->
          let shifted = it.t0 -. elapsed in
          it.t0 <-
            (if it.dir >. 0. && shifted <. -.fade_in_ms then -.fade_in_ms
             else shifted);
          if not (Float.is_nan it.hid) then
            it.hid <- Float.max hidden_now (it.hid -. elapsed))
        t.items;
      Option.iter
        (fun s -> s.at <- Float.max (-.fade_in_ms) (s.at -. elapsed))
        t.step
    end;
    let time = t0 -. t.base in
    if
      t.instant_initial && t.layouts > 0
      && (cam.cx <>. t.tilt_x || cam.cy <>. t.tilt_y
        || cam.pitch <>. t.tilt_pitch
         || cam.bearing <>. t.layout_bearing
         || cam.zoom <>. t.layout_zoom)
    then t.instant_initial <- false;
    t.tilt_x <- cam.cx;
    t.tilt_y <- cam.cy;
    t.tilt_pitch <- cam.pitch;
    t.tilt_at <- t0;
    let ppu = Camera.pixels_per_unit cam and dpr = cam.dpr in
    t.ref_x <- cam.cx;
    t.ref_y <- cam.cy;
    let nv = ref 0 and ni = ref 0 in
    (* An item's images: its text's (none for an icon alone) and its icon's (if any). *)
    let entries =
      List.filter_map
        (fun it ->
          let c = it.c in
          let text =
            if not (has_text it) then None
            else Text_atlas.find t.atlas ~cls:c.cls c.text
          in
          let suppress_icon =
            c.cls >= 0
            && c.cls < Array.length t.power_tower_cls
            && t.power_tower_cls.(c.cls)
            && t.hide_pylon ~x:it.p.x ~y:it.p.y
          in
          let want_icon = c.icon >=. 1. && not suppress_icon in
          let icon =
            if want_icon then Text_atlas.find_icon t.atlas (icon_of t c)
            else None
          in
          if
            ((not (has_text it)) && not want_icon)
            || Camera.tilted cam
               && not (Camera.near_screen cam ~margin:200. (it.p.x, it.p.y))
            || (has_text it && Option.is_none text)
            || (want_icon && Option.is_none icon)
          then None
          else begin
            if it.awaited then begin
              it.awaited <- false;
              if it.dir >. 0. && not t.instant_initial then it.t0 <- time
            end;
            let already_hidden =
              below
              && (not (Camera.tilted cam))
              && (not (Float.is_nan it.hid))
              && time -. it.hid >=. fade_out_ms
            in
            let strips =
              if c.line && (not c.shield) && not already_hidden then
                P.ribbon ~rotation:(cam.cos, cam.sin) ~ppu c it.p
                  ~step:(Float.max 3. (c.height /. 2.5))
              else [||]
            in
            Some (it, text, icon, strips)
          end)
        t.items
    in
    declutter t cam ~below entries;
    let time = now () -. t.base in
    (* Those hidden and faded out: not drawn. *)
    let entries =
      List.filter
        (fun (it, _, _, _) ->
          Float.is_nan it.hid || time -. it.hid <. fade_out_ms)
        entries
    in
    t.drawn <-
      List.filter_map
        (fun (it, _, _, _) ->
          if it.dir >. 0. && Float.is_nan it.hid then Some it else None)
        entries;
    let static_entries, dynamic_entries =
      List.partition (fun (_, _, _, s) -> Array.length s = 0) entries
    in
    let quads (_, text, icon, s) =
      if Array.length s > 0 then 0
      else
        (if Option.is_some text then 1 else 0)
        + if Option.is_some icon then 1 else 0
    in
    let vertices =
      List.fold_left
        (fun n ((_, _, _, s) as e) ->
          n
          + (4 * quads e)
          + if Array.length s = 0 then 0 else 2 * Array.length s)
        0 entries
    in
    let indices =
      List.fold_left
        (fun n ((_, _, _, s) as e) ->
          n
          + (6 * quads e)
          + if Array.length s = 0 then 0 else 6 * (Array.length s - 1))
        0 entries
    in
    (* All vector images above are marked for this pass. Skip a number if
     the atlas has no room left. *)
    let cls = Array.length t.styles in
    let numbers =
      List.filter_map
        (fun (a : Relief.contour) ->
          Option.map
            (fun entry -> (a, entry))
            (Text_atlas.get t.atlas ~cls (string_of_int a.metres)))
        t.contours
    in
    let next_gaps =
      List.map
        (fun (a, (e : Text_atlas.entry)) -> (a, float e.w /. (2. *. dpr)))
        numbers
    in
    if not (same_gaps t.gaps next_gaps) then t.gaps <- next_gaps;
    let number_count = List.length numbers in
    grow t
      ~vertices:(vertices + (4 * number_count))
      ~indices:(indices + (6 * number_count));
    let v = t.verts and ix = t.idx in
    let vert ~ax ~ay ~ox ~oy ~u ~w ~cls ~t0 ~dir ~snap ~lift =
      let o = floats * !nv in
      v.{o} <- ax -. t.ref_x;
      v.{o + 1} <- ay -. t.ref_y;
      v.{o + 2} <- ox;
      v.{o + 3} <- oy;
      v.{o + 4} <- u;
      v.{o + 5} <- w;
      v.{o + 6} <- float cls;
      v.{o + 7} <- t0;
      v.{o + 8} <- dir;
      v.{o + 9} <- snap;
      v.{o + 10} <- lift;
      incr nv
    in
    let quad a b c d =
      let i = !ni in
      let a = Int32.of_int a and c = Int32.of_int c in
      ix.{i} <- a;
      ix.{i + 1} <- Int32.of_int b;
      ix.{i + 2} <- c;
      ix.{i + 3} <- a;
      ix.{i + 4} <- c;
      ix.{i + 5} <- Int32.of_int d;
      ni := i + 6
    in
    List.iter
      (fun ((a : Relief.contour), (e : Text_atlas.entry)) ->
        let tx, ty =
          (* Along the contour (down), on the turned map; read from left to right. *)
          let x, y = Camera.turn cam a.tx (-.a.ty) in
          if cam.bearing <>. 0. && x <. 0. then (-.x, y) else (x, -.y)
        in
        let corner x y =
          let dx = float x -. (float e.w /. 2.)
          and dy = float y -. (float e.h /. 2.) in
          vert ~ax:a.x ~ay:a.y
            ~ox:((dx *. tx) -. (dy *. ty))
            ~oy:((dx *. ty) +. (dy *. tx))
            ~u:(float (e.x + x))
            ~w:(float (e.y + y))
            ~cls ~t0:(-.fade_in_ms) ~dir:1. ~snap:0. ~lift:ground_sentinel
        in
        let b = !nv in
        corner 0 0;
        corner e.w 0;
        corner e.w e.h;
        corner 0 e.h;
        quad b (b + 1) (b + 2) (b + 3))
      numbers;
    (* Static quads first: zoom-only frames keep [0 .. static_nv) intact on the GPU. *)
    List.iter
      (fun (it, text, icon, _) ->
        let c = it.c in
        let cls = c.cls in
        let t0, dir =
          if Float.is_nan it.hid then (it.t0, it.dir) else (it.hid, -1.)
        in
        let lift =
          if c.line then
            let tx, ty = path_tangent c it.p.x it.p.y in
            lift_of t ~x:it.p.x ~y:it.p.y ~tx ~ty
          else ground_sentinel
        in
        let image ?(snap = 1.) (e : Text_atlas.entry) ~ox ~oy =
          let x0 = float e.x
          and y0 = float e.y
          and x1 = float (e.x + e.w)
          and y1 = float (e.y + e.h) in
          let ax = it.p.x and ay = it.p.y in
          let b = !nv in
          vert ~ax ~ay ~ox ~oy ~u:x0 ~w:y0 ~cls ~t0 ~dir ~snap ~lift;
          vert ~ax ~ay
            ~ox:(ox +. float e.w)
            ~oy ~u:x1 ~w:y0 ~cls ~t0 ~dir ~snap ~lift;
          vert ~ax ~ay
            ~ox:(ox +. float e.w)
            ~oy:(oy +. float e.h)
            ~u:x1 ~w:y1 ~cls ~t0 ~dir ~snap ~lift;
          vert ~ax ~ay ~ox
            ~oy:(oy +. float e.h)
            ~u:x0 ~w:y1 ~cls ~t0 ~dir ~snap ~lift;
          quad b (b + 1) (b + 2) (b + 3)
        in
        let centred ?(snap = 1.) (e : Text_atlas.entry) =
          image ~snap e ~ox:(float (-(e.w / 2))) ~oy:(float (-(e.h / 2)))
        in
        match (icon, text) with
        | Some ie, _ ->
            (* The icon centred on the anchor, the text centred below it. *)
            centred ie;
            Option.iter
              (fun (e : Text_atlas.entry) ->
                image e
                  ~ox:(float (-(e.w / 2)))
                  ~oy:(Float.round (((c.icon /. 2.) +. P.icon_gap) *. dpr)))
              text
        | None, Some e -> centred ~snap:(if c.shield then 2. else 1.) e
        | None, None -> ())
      static_entries;
    t.static_nv <- !nv;
    t.static_ni <- !ni;
    t.line_entries <-
      List.filter_map
        (fun (it, text, _, _) ->
          if it.c.line && not it.c.shield then
            Option.map (fun e -> (it, e)) text
          else None)
        entries;
    t.can_reuse_static <- (not below) && t.hidden = 0;
    List.iter
      (fun (it, text, _, strips) ->
        let c = it.c in
        let cls = c.cls in
        let t0, dir =
          if Float.is_nan it.hid then (it.t0, it.dir) else (it.hid, -1.)
        in
        let e : Text_atlas.entry = Option.get text in
        let x0 = float e.x and y0 = float e.y in
        let y1 = float (e.y + e.h) in
        let hh = float e.h /. 2. in
        Array.iteri
          (fun k (s : P.strip) ->
            let u = x0 +. (s.u *. float e.w) in
            let tx, ty = strip_tangent strips k in
            let lift = lift_of t ~x:s.px ~y:s.py ~tx ~ty in
            vert ~ax:s.px ~ay:s.py ~ox:(-.s.nx *. hh) ~oy:(-.s.ny *. hh) ~u
              ~w:y0 ~cls ~t0 ~dir ~snap:0. ~lift;
            vert ~ax:s.px ~ay:s.py ~ox:(s.nx *. hh) ~oy:(s.ny *. hh) ~u ~w:y1
              ~cls ~t0 ~dir ~snap:0. ~lift;
            if k > 0 then
              let b = !nv - 4 in
              quad b (b + 2) (b + 3) (b + 1))
          strips)
      dynamic_entries;
    upload_buffers t ~v_from:0 ~nv:!nv ~i_from:0 ~ni:!ni;
    t.n_indices <- !ni;
    t.n_vertices <- !nv;
    t.layout_zoom <- cam.zoom;
    t.layout_bearing <- cam.bearing;
    t.dirty <- false;
    t.layouts <- t.layouts + 1;
    t.layout_ms <- now () -. t0;
    t.f_layout <- t.layout_ms
  end

(* Zoom-only frames only need [layout] when line ribbons must be re-tessellated
   or decluttering may hide/unhide labels; point labels and contour numbers
   rescale via uniform [u_ppu] alone. *)
let behind_tilted t (cam : Camera.t) =
  Camera.tilted cam
  && (cam.cx <>. t.tilt_x || cam.cy <>. t.tilt_y || cam.pitch <>. t.tilt_pitch
     || cam.bearing <>. t.layout_bearing
     || cam.zoom <>. t.layout_zoom || t.tilt_recent)

let needs_layout t (cam : Camera.t) =
  t.dirty
  || ((not (Camera.tilted cam)) && t.tilt_pitch >. 0.)
  || behind_tilted t cam
     && (now () -. t.tilt_at >. 120.
        || Float.abs (Camera.difference cam.bearing t.layout_bearing) >. 12.
        || Float.abs (cam.zoom -. t.layout_zoom) >. 0.1)
  || (not (Camera.tilted cam))
     && (cam.bearing <>. t.layout_bearing
        || cam.zoom <>. t.layout_zoom
           && (t.has_lines || t.hidden > 0 || is_below t cam))

let contour_gaps t (cam : Camera.t) =
  if not t.enabled then []
  else begin
    if needs_layout t cam then begin
      layout t cam;
      (* Flush any contour numbers requested inside [layout] when a remote drawer is on,
         and arm the worker watchdog if contour draws are now in flight. *)
      Text_atlas.send t.atlas;
      if Text_atlas.waiting t.atlas > 0 then
        Option.iter
          (fun rm -> Label_remote.check rm.r ~waiting:t.pending ~images:true)
          t.remote
    end;
    t.gaps
  end

let prepare_layout t (cam : Camera.t) =
  if not t.enabled then false
  else if needs_layout t cam then begin
    layout t cam;
    t.tilt_behind <- behind_tilted t cam;
    true
  end
  else begin
    t.tilt_behind <- behind_tilted t cam;
    false
  end

let draw ?tilt ?(h0 = 0.) ?(defer_layout = false) t (cam : Camera.t) =
  let t_start = now () in
  t.draw_ms <- 0.;
  if not t.enabled then 0
  else begin
    (* Never defer when [t.dirty] is set: atlas uploads, evictions, or
       compactions may have changed texture coordinates since the last layout,
       so drawing the previous VBO would sample wrong/garbage glyphs. *)
    let must_layout =
      t.dirty || ((not (Camera.tilted cam)) && t.tilt_pitch >. 0.)
    in
    let needs = needs_layout t cam in
    (* Not for long: a picture may be drawn over many frames. The 2D label
       shader has no [u_since] compensation, so never defer in 2D when zoom or
       bearing changed (avoids street-name orientation/spacing lag). *)
    let deferred =
      defer_layout && needs && (not must_layout)
      && (Camera.tilted cam
         || (cam.bearing =. t.layout_bearing && cam.zoom =. t.layout_zoom))
      && now () -. t.tilt_at <. 250.
      && Float.abs (Camera.difference cam.bearing t.layout_bearing) <. 15.
      && Float.abs (cam.zoom -. t.layout_zoom) <. 0.15
    in
    if needs && not deferred then layout t cam;
    t.tilt_behind <- behind_tilted t cam || deferred;
    if t.n_indices = 0 then 0
    else begin
      let gl = t.gl in
      let w = float gl##.drawingBufferWidth
      and h = float gl##.drawingBufferHeight in
      if w <=. 0. || h <=. 0. then 0
      else begin
        let pr =
          Lazy.force (if Option.is_some tilt then t.prog_3d else t.prog_2d)
        in
        gl##useProgram pr.program;
        Option.iter (fun persp -> Perspective.set gl persp tilt) pr.persp;
        gl##bindVertexArray t.vao;
        Text_atlas.flush t.atlas;
        gl##activeTexture gl##._TEXTURE0;
        gl##bindTexture gl##._TEXTURE_2D_ (Text_atlas.texture t.atlas);
        gl##uniform2f pr.u_centre
          (Js.float (cam.cx -. t.ref_x))
          (Js.float (cam.cy -. t.ref_y));
        gl##uniform1f pr.u_ppu
          (Js.float (Camera.pixels_per_unit cam *. cam.dpr));
        gl##uniform2f pr.u_rot (Js.float cam.cos) (Js.float cam.sin);
        Option.iter
          (fun u_since ->
            let cos, sin =
              Camera.rotation (Camera.difference t.layout_bearing cam.bearing)
            and k =
              if Float.is_finite t.layout_zoom then
                Float.pow 2. (cam.zoom -. t.layout_zoom)
              else 1.
            in
            gl##uniform2f u_since (Js.float (cos *. k)) (Js.float (sin *. k)))
          pr.u_since;
        gl##uniform2f pr.u_half (Js.float (w /. 2.)) (Js.float (h /. 2.));
        gl##uniform1f pr.u_now (Js.float (now () -. t.base));
        gl##uniform2f pr.u_atlas
          (Js.float (float (Text_atlas.width t.atlas)))
          (Js.float (float (Text_atlas.height t.atlas)));
        Option.iter (fun u_h0 -> gl##uniform1f u_h0 (Js.float h0)) pr.u_h0;
        gl##drawElements gl##._TRIANGLES t.n_indices gl##._UNSIGNED_INT_ 0;
        gl##bindVertexArray_ Js.null;
        t.draw_ms <- now () -. t_start;
        1
      end
    end
  end

(* [dirty]: a change not laid out yet. The placement may be advanced outside a frame
   (the [__map.settled] hook updates the layer itself); until a frame lays it out, what
   is drawn, and {!placed}, are of the state before (a smoke test saw a settled view
   report the labels of the previous step). *)
let busy t =
  t.pending || t.raster_pending || (t.enabled && t.dirty)
  || Text_atlas.waiting t.atlas > 0

let fading t =
  let time = now () -. t.base in
  List.exists
    (fun it ->
      if not (Float.is_nan it.hid) then time -. it.hid <. fade_out_ms
      else if it.dir >. 0. then time -. it.t0 <. fade_in_ms
      else time -. it.t0 <. fade_out_ms)
    t.items

(* Only reschedule rAF when there is runnable main-thread work or an active fade, not
   while merely waiting on async worker/network replies (which invoke [on_change] or
   the worker watchdog timer). *)
let animating t =
  (Option.is_none t.remote && t.pending)
  || t.raster_pending || (t.enabled && t.dirty)
  || Text_atlas.has_arrived t.atlas
  || fading t

let next_tilt_ms t =
  if t.enabled && t.tilt_behind then
    Some (Float.max 0. (120. -. (now () -. t.tilt_at)))
  else None

let shown_current t (cam : Camera.t) =
  if Option.is_some t.remote then remote_shown t cam
  else
    match t.job with
    | Some j when Option.is_none t.prep -> (
        match t.shown with
        | Some (key, k) ->
            List.equal Int.equal key j.key
            && k = P.level ~base:j.base cam.label_zoom
            && t.shown_bearing =. cam.label_bearing
        | None -> false)
    | _ -> false

let settled t cam =
  shown_current t cam
  && not (busy t || fading t || (t.enabled && behind_tilted t cam))

let complete t cam = shown_current t cam && not (busy t)

let flush_eligible t =
  match t.eligible_pending with
  | None -> ()
  | Some (j, k) ->
      t.eligible_pending <- None;
      let z = P.step_zoom ~base:j.base k in
      let eligible (pass : pass) =
        let cands = P.ranking_cands pass.ranking in
        let n = ref 0 and m = ref 0 in
        Array.iteri
          (fun i (lo, hi) ->
            if lo <. z +. P.step && hi >. z then
              if (cands.(i) : P.candidate).icon >. 0. then incr m else incr n)
          pass.zooms;
        (!n, !m)
      in
      let e0, f0 = eligible j.own and e1, f1 = eligible j.pois in
      t.n_candidates <- e0 + e1;
      t.n_poi_candidates <- f0 + f1

let stats t =
  flush_eligible t;
  {
    candidates = t.n_candidates;
    placed = t.n_placed;
    poi_candidates = t.n_poi_candidates;
    pois = t.n_pois;
    near =
      List.fold_left (fun n it -> if it.dir >. 0. then n + 1 else n) 0 t.items;
    drawn = List.length t.drawn;
    dropped = t.dropped;
    placements = t.placements;
    place_ms = t.place_ms;
    place_max_ms = t.place_max_ms;
    place_total_ms = t.place_total_ms;
    layout_ms = t.layout_ms;
    layouts = t.layouts;
    vertices = t.n_vertices;
    update_ms = t.update_ms;
    draw_ms = t.draw_ms;
    atlas = Text_atlas.stats t.atlas;
    jobs = t.jobs;
    job_ms = t.job_ms;
    job_max_ms = t.job_max_ms;
    job_frames = t.job_frames;
    job_work_ms = t.job_work_ms;
    job_max_work_ms = t.job_max_work_ms;
    new_jobs = t.new_jobs;
    new_job_ms = t.new_job_ms;
    new_job_max_ms = t.new_job_max_ms;
    new_job_total_ms = t.new_job_total_ms;
    chains = t.chains;
    candidates_ms = t.candidates_ms;
    order_ms = t.order_ms;
    chain_ms = t.chain_ms;
    decoded = t.decoded;
    contour_ms = t.contour_ms;
    contour_max_ms = t.contour_max_ms;
    contour_total_ms = t.contour_total_ms;
    contour_frames = t.contour_frames;
    frame =
      {
        f_place = t.f_place;
        f_apply = t.f_apply;
        f_read = t.f_read;
        f_raster = t.f_raster;
        f_atlas = t.f_atlas;
        f_upload = t.f_upload;
        f_reset = t.f_reset;
        f_readback = t.f_readback;
        f_texts = t.f_texts;
        f_uploads = t.f_uploads;
        f_layout = t.f_layout;
      };
    job_candidates =
      (match t.job with
      | Some j ->
          ( Array.length (P.ranking_cands j.own.ranking),
            Array.length (P.ranking_cands j.pois.ranking) )
      | None -> (0, 0));
  }

let placed t (cam : Camera.t) =
  let items = t.drawn in
  Js.Unsafe.inject
    (Js.array
       (Array.of_list
          (List.map
             (fun it ->
               let x, y = Camera.to_screen cam (it.p.x, it.p.y) in
               Js.Unsafe.inject
                 (Js.array
                    [|
                      Js.Unsafe.inject
                        (Js.string (if it.p.icon_only then "" else it.c.text));
                      Js.Unsafe.inject (Js.string t.styles.(it.c.cls).name);
                      Js.Unsafe.inject (Js.number_of_float x);
                      Js.Unsafe.inject (Js.number_of_float y);
                      Js.Unsafe.inject (Js.bool it.c.line);
                    |]))
             items)))

(* Contour labels may be admitted: the label chunks of the view are loaded (the page's
   placement), or a placement of the worker is shown. *)
let labels_known t chunks =
  match t.remote with
  | Some _ -> Option.is_some t.step
  | None -> Option.is_some chunks

let note_contour_ms t dt =
  t.contour_ms <- dt;
  t.contour_max_ms <- Float.max t.contour_max_ms dt;
  t.contour_total_ms <- t.contour_total_ms +. dt;
  t.contour_frames <- t.contour_frames + 1

(* With the worker, it draws the atlas's images too (Text_atlas.set_drawer): measured
   (December 16, 2026, Paris and Luxembourg zooms at a pixel ratio of 2.625), drawing
   the texts was nearly all the page's time on labels in the frames over budget. *)
let set_remote t r ~source ~on_fallback =
  t.remote <- Some { r; source; on_fallback };
  t.worker <- Some r;
  Label_remote.set_on_trees r (set_trees t);
  Label_remote.set_theme r t.theme;
  Label_remote.set_routes r t.routes;
  Label_remote.set_text_scale r t.text_scale;
  if t.remote_draw then begin
    Text_atlas.set_drawer t.atlas (Some (Label_remote.draw r));
    Label_remote.set_on_drawn r (Text_atlas.receive t.atlas);
    Label_remote.set_on_offer r (Text_atlas.offer t.atlas)
  end

let set_check_widths t b = t.check_widths <- b
let set_remote_draw t b = t.remote_draw <- b
let set_remote_pre t b = t.remote_pre <- b

let set_hide t b =
  if not (Bool.equal t.hide b) then begin
    t.hide <- b;
    t.dirty <- true
  end

type declutter_stats = {
  hidden : int;
  declutters : int;
  declutter_ms : float;
  declutter_max_ms : float;
}

let declutter_stats (t : t) : declutter_stats =
  {
    hidden = t.hidden;
    declutters = t.declutters;
    declutter_ms = t.declutter_ms;
    declutter_max_ms = t.declutter_max_ms;
  }

let overlaps t (cam : Camera.t) =
  let ppu = Camera.pixels_per_unit cam in
  let hw = cam.width /. 2. and hh = cam.height /. 2. in
  let boxes =
    List.filter_map
      (fun it ->
        let c = it.c in
        let strips =
          if c.line && not c.shield then
            P.ribbon ~rotation:(cam.cos, cam.sin) ~ppu c it.p
              ~step:(Float.max 3. (c.height /. 2.5))
          else [||]
        in
        let l = ref [] in
        item_boxes cam ~pad:0. it strips (fun x0 y0 x1 y1 ->
            if x0 <. hw && x1 >. -.hw && y0 <. hh && y1 >. -.hh then
              l := (x0, y0, x1, y1) :: !l);
        if List.is_empty !l then None else Some (Array.of_list !l))
      t.drawn
    |> Array.of_list
  in
  let meet (a0, b0, a1, b1) (c0, d0, c1, d1) =
    a0 <. c1 && c0 <. a1 && b0 <. d1 && d0 <. b1
  in
  let n = ref 0 in
  Array.iteri
    (fun i bi ->
      for j = i + 1 to Array.length boxes - 1 do
        if Array.exists (fun a -> Array.exists (meet a) boxes.(j)) bi then
          incr n
      done)
    boxes;
  !n

(* A width the worker measured (device pixels): the atlas's, unless checking (then the
   page measures it too, and counts the differences). *)
let seed_width t ~cls text w =
  if t.check_widths then begin
    let mine = Text_atlas.text_width t.atlas ~cls text in
    t.width_checks <- t.width_checks + 1;
    if mine <>. w then begin
      t.width_mismatches <- t.width_mismatches + 1;
      t.width_max_diff <- Float.max t.width_max_diff (Float.abs (mine -. w))
    end
  end
  else Text_atlas.set_width t.atlas ~cls text w

let remote_stats t =
  Option.map
    (fun r ->
      let o = Label_remote.stats r in
      List.iter
        (fun (k, v) -> Js.Unsafe.set o (Js.string k) (Js.number_of_float v))
        [
          ("widthChecks", float t.width_checks);
          ("widthMismatches", float t.width_mismatches);
          ("widthMaxDiff", t.width_max_diff);
        ];
      Js.Unsafe.set o (Js.string "fallback")
        (match t.fallback with
        | Some m -> Js.Unsafe.inject (Js.string m)
        | None -> Js.Unsafe.inject Js.null);
      o)
    t.worker

let remote_reset_max t = Option.iter Label_remote.reset_max t.worker
let remote_kill t = Option.iter (fun rm -> Label_remote.kill rm.r) t.remote

(* Every label of the step shown (not only those near the view): [text, class, x, y]
   in frame coordinates, in the step's order; and the box of the items. For tests (it
   reads every candidate the worker sent). *)
let step_labels t =
  let a =
    match t.step with
    | None -> [||]
    | Some s ->
        let n = Array.length s.own_placed + Array.length s.poi_placed in
        Array.init n (fun i ->
            let p =
              if i < Array.length s.own_placed then s.own_placed.(i)
              else s.poi_placed.(i - Array.length s.own_placed)
            in
            let c = s.cand i in
            Js.Unsafe.inject
              (Js.array
                 [|
                   Js.Unsafe.inject
                     (Js.string (if p.icon_only then "" else c.text));
                   Js.Unsafe.inject (Js.string t.styles.(c.cls).name);
                   Js.Unsafe.inject (Js.number_of_float p.x);
                   Js.Unsafe.inject (Js.number_of_float p.y);
                 |]))
  in
  let x0, y0, x1, y1 =
    Array.fold_left
      (fun (x0, y0, x1, y1) (x, y) ->
        (Float.min x0 x, Float.min y0 y, Float.max x1 x, Float.max y1 y))
      (infinity, infinity, neg_infinity, neg_infinity)
      t.raster_box.corners
  in
  Js.Unsafe.obj
    [|
      ("labels", Js.Unsafe.inject (Js.array a));
      ( "box",
        Js.Unsafe.inject
          (Js.array (Array.map Js.number_of_float [| x0; y0; x1; y1 |])) );
      ( "shown",
        match t.shown with
        | Some (key, k) ->
            Js.Unsafe.inject
              (Js.array
                 [|
                   Js.Unsafe.inject
                     (Js.number_of_float (float (List.length key)));
                   Js.Unsafe.inject (Js.number_of_float (float k));
                 |])
        | None -> Js.Unsafe.inject Js.null );
    |]

(* A text in a line of {!dump}: a tab as a space, a newline (between the lines of a
   point of interest's name) as [\\n]. *)
let escape text =
  String.concat "\\n"
    (String.split_on_char '\n'
       (String.map (fun ch -> if Char.equal ch '\t' then ' ' else ch) text))

(* The sizes of texts as this page measures them, CSS pixels: [[cls, text], ...] (a
   class's index or name) to [[width, height], ...] (a text of several lines as a point
   of interest's name). For tests. *)
let measure_texts t (a : Js.Unsafe.any) =
  let arr : Js.Unsafe.any Js.js_array Js.t = Js.Unsafe.coerce a in
  let n = arr##.length in
  Js.Unsafe.inject
    (Js.array
       (Array.init n (fun i ->
            let e = Js.Unsafe.get a i in
            let k = Js.Unsafe.get e 0 in
            let cls =
              if String.equal (Js.to_string (Js.typeof k)) "string" then (
                let name = Js.to_string (Js.Unsafe.coerce k) and r = ref (-1) in
                Array.iteri
                  (fun i (s : Map_labels.style) ->
                    if !r < 0 && String.equal s.name name then r := i)
                  t.styles;
                !r)
              else int_of_float (Js.float_of_number (Js.Unsafe.coerce k))
            and text = Js.to_string (Js.Unsafe.get e 1) in
            let w, h =
              if cls >= 0 && cls < Array.length t.styles then
                Text_atlas.size t.atlas ~cls text
              else (nan, nan)
            in
            Js.array [| Js.number_of_float w; Js.number_of_float h |])))

(* The placement of the current job, as text, for a native replay ([test_label_kept
   replay]): the base, the step shown, the set's chunks; each chain's candidates as
   measured (one line each: chain, priority, type, id, piece, class, line, width,
   height, padding, repeat, max angle, icon, zooms, the width and height measured now
   if the chain did not, points, text), then the candidates placed at each step up to
   the one shown. Without the worker only. *)
let dump t =
  let b = Buffer.create (1 lsl 20) in
  (match t.job with
  | None -> ()
  | Some j ->
      let k = match t.shown with Some (_, k) -> k | None -> -1 in
      Printf.bprintf b "job\t%h\t%d\t%s\n" j.base k
        (String.concat "," (List.map string_of_int j.key));
      let chains =
        (0, j.chain, j.own.zooms)
        ::
        (match j.poi_chain with
        | Some c -> [ (1, c, j.pois.zooms) ]
        | None -> [])
      in
      List.iter
        (fun (n, ch, zooms) ->
          Array.iteri
            (fun i (c : P.candidate) ->
              let lo, hi = zooms.(i) in
              let full =
                if c.width >. 0. then c else measure t () (c : P.candidate)
              in
              Printf.bprintf b
                "c\t%d\t%d\t%d\t%h\t%d\t%d\t%b\t%h\t%h\t%h\t%h\t%h\t%h\t%h\t%h\t%h\t%h\t%s\t%s\t%s\n"
                n c.priority c.osm_type c.id c.piece c.cls c.line c.width
                c.height c.padding c.repeat c.max_angle c.icon lo hi full.width
                full.height
                (String.concat ","
                   (Array.to_list (Array.map (Printf.sprintf "%h") c.xs)))
                (String.concat ","
                   (Array.to_list (Array.map (Printf.sprintf "%h") c.ys)))
                (escape c.text))
            (P.candidates ch))
        chains;
      for s = 0 to k do
        List.iter
          (fun (n, ch, _) ->
            match P.advance ch s ~continue:(fun () -> true) with
            | Some a ->
                Printf.bprintf b "p\t%d\t%d\t%s\n" n s
                  (String.concat ","
                     (Array.to_list
                        (Array.map
                           (fun (q : P.placed) -> string_of_int q.cand)
                           a)))
            | None -> ())
          chains
      done);
  Js.Unsafe.inject (Js.string (Buffer.contents b))

type picked = {
  text : string;
  style : string;
  x : float;
  y : float;
  is_poi : bool;
  routes : Route_sign.route list list;
  sign : int;
}

let pick t (cam : Camera.t) (sx, sy) =
  let ppu = Camera.pixels_per_unit cam in
  let qx = sx -. (cam.width /. 2.) and qy = (cam.height /. 2.) -. sy in
  let best = ref None in
  let consider it dx dy =
    let dist2 = (dx *. dx) +. (dy *. dy) in
    let c = it.c in
    if String.length c.text > 0 then begin
      let style = t.styles.(c.cls).name in
      if not (String.equal style "contour") then begin
        let is_poi = c.icon >. 0. || String.starts_with ~prefix:"poi_" style in
        let tier =
          if is_poi then 0
          else if String.equal style "housenumber" then 2
          else 1
        in
        let take =
          match !best with
          | None -> true
          | Some (bt, bd, _) -> tier < bt || (tier = bt && dist2 <. bd)
        in
        if take then
          best :=
            Some
              ( tier,
                dist2,
                {
                  text = c.text;
                  style;
                  x = it.p.x;
                  y = it.p.y;
                  is_poi;
                  routes = Route_sign.routes c.note;
                  sign =
                    (if Text_atlas.is_signs t.styles.(c.cls) then
                       Text_atlas.sign_at t.atlas ~cls:c.cls c.text dx
                     else 0);
                } )
      end
    end
  in
  let pad_px = 8. in
  List.iter
    (fun it ->
      if it.rank >= 0 then begin
        let c = it.c in
        let strips =
          if c.line && not c.shield then
            P.ribbon ~rotation:(cam.cos, cam.sin) ~ppu c it.p
              ~step:(Float.max 3. (c.height /. 2.5))
          else [||]
        in
        let hit = ref false in
        item_boxes cam ~pad:0. it strips (fun x0 y0 x1 y1 ->
            if
              qx >=. x0 -. pad_px
              && qx <=. x1 +. pad_px
              && qy >=. y0 -. pad_px
              && qy <=. y1 +. pad_px
            then hit := true);
        if !hit then
          let ix, iy = Camera.offset cam (it.p.x, it.p.y) in
          let dx = qx -. ix and dy = qy -. iy in
          consider it dx dy
      end)
    t.drawn;
  Option.map (fun (_, _, pk) -> pk) !best
