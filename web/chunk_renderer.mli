(** Draws chunked maps ({!Map_format.Map_manifest}) with WebGL2.

    {b Upload.} A chunk of format 2: its points section (float32, relative to
    the chunk's origin) is uploaded as an RG32F texture straight from the typed
    array viewing the fetched bytes; its coded triangles are decoded on the main
    thread to an index buffer (u16, or u32 above 65,535 points; see {!decoder}),
    uploaded as an element buffer. A chunk of format 3
    ({!Map_format.Map_chunk_v3}): with the wasm decoder, points and indices
    decoded by one call into the module's memory and uploaded from there
    ({!upload_v3}); with the OCaml one, converted to a chunk of format 2
    ({!Map_format.Map_chunk_v3.to_chunk}) and uploaded as one. Nothing else is
    kept: the fetched buffer can be collected once a chunk is uploaded.

    {b Drawing.} Layers in the manifest's order (the style's z-order, with the
    layering buckets), and within a layer, the chunks given: global z-order
    across chunks.
    - Strokes: {!Line_program} on the chunk's points texture.
    - Fills: vertex pulling: [drawElements] with no attribute, so [gl_VertexID]
      is the index, and the vertex shader reads the point from the texture. (M6c
      measured stencil-then-cover against these triangles on a phone and removed
      it.)
    - Road strokes of bridges (a bucket of level above 0) end square
      ({!Line_program.draw}).
    - One-way arrows (pass [Arrows], one-way buckets): {!Line_program.draw}
      [~arrows], over the road's inline, about one per 100 CSS pixels of
      segment, on roads drawn at least 5 CSS pixels wide (4 at device pixel
      ratios of 2 or more).
    - Dashed layers ({!Map_format.Map_pack.dash}, {!Map_format.Dash}): when a
      chunk is uploaded, the distances along its polylines are computed for the
      groups of the classes with a dashed layer, from the points decoded (the
      same with both decoders), into a second RG32F texture (8 bytes per point
      of those groups, counted in {!bytes}); the stroke shader reads them
      ({!Line_program.draw} [~dash]).
    - Area patterns ({!Map_format.Map_pack.pattern}, {!Map_format.Pattern}): a
      pattern layer draws its class's triangles again with a program of its own,
      whose fragment shader covers each pixel by the pattern's marks at its
      position on the Mercator plane (from [gl_FragCoord] and the view centre's
      position in the pattern, computed in float64 per layer): no data per
      chunk, continuous across chunks and polygons; plain fills keep their
      shader.
    - A layer with a fade ({!Map_format.Map_pack.opacity}: buildings from zoom
      14) is drawn with its colour's alpha scaled: a uniform, no cost per
      feature. Each chunk's points are relative to its origin: the view centre
      is passed as [camera - origin], computed in float64. *)

type decoder =
  | Direct
      (** {!Map_format.Tri_codec.decode}: straight into a typed array (default).
      *)
  | Via_bytes
      (** Into OCaml bytes, then copied to a typed array (to compare). *)
  | Wasm of Tri_wasm.t
      (** The Rust decoder ([data/tricodec.wasm]), from the chunk's bytes as
          fetched ([upload ~raw]); without them, [Direct]. *)

type t

val create :
  ?decoder:decoder ->
  ?dashes:bool ->
  ?dash_fit:bool ->
  ?patterns:bool ->
  ?pattern_band:float ->
  ?offsets:bool ->
  ?smooth:bool ->
  ?shadows:bool ->
  ?tall:string ->
  ?grain:bool ->
  ?depth:bool ->
  ?multidraw:bool ->
  ?shore:bool ->
  Gl.ctx ->
  Map_format.Map_manifest.t ->
  t
(** [decoder]: default [Direct]. [dashes] (default [true]): the dashed layers
    dashed, else solid and the ornaments left out (no distances computed).
    [dash_fit] (default [true]): a whole number of periods per polyline
    ({!Map_format.Dash}). [patterns] (default [true]): the pattern layers drawn,
    else left out; [pattern_band]: the crossfade band of
    {!Map_format.Pattern.steps} (default its [default_band]; 0: a jump at the
    half levels). [offsets] (default [true]): the strokes beside their line
    ({!Map_format.Map_pack.offset}) drawn, else left out. [smooth] (default
    [false]): smooth roads, paths, routes, railways, waterways and running track
    lines in the full-detail tier of format 3 maps. [depth] (default [true]):
    draw opaque fills front-to-back into the depth buffer (chunk-outer, batching
    all opaque fill layers of a chunk together), then translucent fills,
    patterns, and strokes back-to-front with depth testing. [multidraw] (default
    [true]): use [WEBGL_multi_draw] when supported to issue all opaque fills of
    a chunk in one call. [shore] (default [true]): shade the water along its
    shores ({!Shore}); needs [depth]. [tall]: the buildings with their height
    ({!Extrude}); needs [depth]; ["0"]: flat, else some of ["acre"] (default),
    to time them: the ambient occlusion and the cast shadows on the ground, the
    sunlit rims and the edges of the roofs. *)

val dash_stats : t -> float * int * int
(** Since creation: milliseconds computing distances along lines at upload,
    their points, and the bytes of their textures. *)

val decoder_name : t -> string
(** ["wasm"], ["ocaml"] ([Direct]) or ["bytes"]. *)

val last_decode_ms : t -> float
(** The time the last {!upload} spent decoding coded triangles. *)

val last_check_ms : t -> float
(** The time the last upload spent in [getError] (0 when not checked). *)

val set_check_uploads : t -> bool -> unit
(** Whether each upload ends with [getError] (default [false]: it waits for the
    GPU process; see {!Chunk_loader.create}). *)

val line : t -> Line_program.t
val overlays : t -> Overlay.t

val trees : t -> Tree_layer.t
(** Drawn over the map, under the labels: the lines of trees of the chunks, and
    the trees given by {!Tree_layer.set_trees}. *)

val bridges : t -> Bridge_layer.t
(** 3D elevated bridges and viaducts drawn in the tilted view's raised pass. *)

val tunnels : t -> Tunnel_layer.t
(** 3D underground X-ray tunnels drawn in the tilted view's raised pass. *)

val cables : t -> Cable_layer.t
(** 3D aerialways and power lines drawn in the tilted view's raised pass. *)

type chunk
(** A chunk on the GPU. *)

val prepare_bridges :
  ?fast:bool ->
  t ->
  Camera.t ->
  h0:float ->
  ground:(float -> float -> float) ->
  ground_stamp:int ->
  chunk list list ->
  unit
(** Updates the 3D viaduct mesh and ground-skipping sets before the ground
    pictures are updated in tilted mode. *)

val upload :
  ?routes:string ->
  ?raw:Js_of_ocaml.Typed_array.arrayBuffer Js_of_ocaml.Js.t * int * int ->
  t ->
  index:int ->
  Map_format.Map_chunk.t ->
  chunk
(** [routes] gives packed route membership from a format 3 chunk. [raw]: the
    buffer the chunk was read from, its position and length (for the wasm
    decoder). *)

val wasm : t -> Tri_wasm.t option
(** The wasm decoder, with [Wasm]. *)

val smooth_tier : t -> int option
(** The tier whose roads, railways and rivers are drawn as curves, if any. *)

val masks : t -> int * bool array * bool array * Tri_wasm.smoothing option
(** [(buckets, dashed, has_offset, smoothing)] masks for configuring an
    off-thread [tricodec.wasm] decoder. *)

val tall_config :
  t ->
  (float * int array * int array * float array * float array * int array) option
(** [(frame_origin_y, style_rows, slope_kind, slope_base, slope_top, part_kind)]
    for building {!Extrude} row/slope/base textures off the main thread in
    {!Decode_worker}, or [None] when 3D buildings are disabled. *)

val upload_v3_decoded : t -> index:int -> Tri_wasm.decoded -> chunk * int
(** Uploads a format-3 chunk already decoded by [tricodec.wasm] (either on the
    main thread or in {!Decode_worker}). Returns the GPU chunk and its triangle
    count.
    @raise Map_format.Container.Format_error on an out-of-range group. *)

val upload_v3 :
  t ->
  Tri_wasm.t ->
  index:int ->
  expected_points:int ->
  expected_features:int ->
  Js_of_ocaml.Typed_array.arrayBuffer Js_of_ocaml.Js.t ->
  pos:int ->
  len:int ->
  chunk * int
(** A chunk of format 3 (its geometry prefix at bytes [pos .. pos + len - 1] of
    the buffer, validated against [expected_points] and [expected_features] from
    the manifest): parsed and decoded into points, indices, per-group bounding
    boxes, dashed arc lengths, and wrapped closed offset rings in one call of
    the wasm decoder, then uploaded from its memory. Returns the GPU chunk and
    its triangle count. {!last_decode_ms}: that call.
    @raise Map_format.Container.Format_error on a decoding or count mismatch. *)

val free : t -> chunk -> unit

val bytes : chunk -> int
(** Cache bytes including GPU buffers and retained road geometry. *)

val index : chunk -> int
val tier : chunk -> int

val set_kinds : t -> Map_format.Map_pack.kind list -> unit
(** Draws only the layers of these kinds (debugging; default: both). *)

val can_tall : t -> bool
(** Whether the buildings can be drawn with their height (it needs [depth]). *)

val tall : t -> bool
(** Whether they are, from {!Extrude.from_zoom}; else they are flat. *)

val set_tall : t -> bool -> unit
(** Draws them so or flat, from the next frame. *)

val set_casing : t -> bool -> unit
(** [false]: road casings are not drawn (to measure their cost); default [true].
*)

val set_layering : t -> bool -> unit
(** [false]: the layering buckets are ignored, every layer drawn at its style
    [z], and no one-way arrows (M6a's drawing, which the equivalence test of
    [web/test/chunks.sh] compares with a pack); default [true]. *)

val set_theme : t -> Map_format.Map_theme.t -> unit
(** Applies a runtime theme ({!Map_format.Map_theme}) to the renderer's layers
    and background without re-uploading chunks. *)

val set_routes : t -> Map_format.Map_theme.routes -> unit
(** Marked routes shown or hidden in every theme. *)

val background : t -> Map_format.Map_pack.colour
(** Current themed background colour. *)

type stage =
  | All
  | Ground  (** Without the buildings raised: a picture of the ground. *)
  | Kinds
      (** Only what the ground is made of, at the bottom left, half as wide and
          high: red for rock and what is not known, green for woods, blue for
          scree and shingle, alpha for water. The camera is of that size. *)
  | Kinds_water
      (** Same target as [Kinds], drawing only water fills (when no steep slopes
          are present so landcover rock/woods/scree channels are unused). *)
  | Raised of Perspective.t
      (** Only them, over what is there; the camera is of the view from above
          that the perspective places. *)

val noise_glsl : string
(** [noiseGrid], of the grain of the paper, [landcover(place, grain, kind)], of
    the textures over it, and [sides(slope)]: how much of it is left out of the
    pictures with {!sides}. [u_noise] is unit 2. *)

type sides = {
  slopes : Js_of_ocaml.WebGL.texture Js_of_ocaml.Js.t;
      (** Half-resolution slopes from {!Relief.draw} [~slopes:true] for this
          view. *)
  inv_ex : float;  (** [1. /. Relief.exaggeration] *)
}

val texture_strength : zoom:float -> float * float
(** Of the textures of the woods and the rock, and of the scree. *)

val draw :
  ?labels:(unit -> int) ->
  ?relief:Relief.t ->
  ?sides:sides ->
  ?fbo:Js_of_ocaml.WebGL.framebuffer Js_of_ocaml.Js.t ->
  ?size:int * int ->
  ?stage:stage ->
  ?ground:(float -> float -> float) ->
  ?ground_nan:(float -> float -> float) ->
  ?ground_stamp:int ->
  ?tunnel_context:int * int * int * (unit -> chunk list) ->
  ?cover:(float * float * float) array ->
  ?h0:float ->
  ?view_zoom:float ->
  ?lod_bias:float ->
  ?distant:bool ->
  ?fast:bool ->
  t ->
  Camera.t ->
  chunk list list ->
  Renderer.stats
(** [ground]: for [Raised], the height at a place, metres over that of the
    centre. Clears, then draws each list of chunks in turn (all its layers),
    then [labels] (which gives its draw calls), then the overlays. With [sides],
    without grain nor contour lines on the steep sides of these heights. With
    [relief], landcover from all passes is drawn first, then terrain once, then
    water and the other layers. Consecutive line layers of a class and pass with
    the same paint (a road's one-way and two-way buckets) are drawn chunk by
    chunk, in one call where the chunk's groups are adjacent. *)

type ground_job
(** Incremental [Ground] picture render split across multiple frames into an
    offscreen [fbo]. *)

val start_ground :
  ?relief:Relief.t ->
  ?sides:sides ->
  fbo:Js_of_ocaml.WebGL.framebuffer Js_of_ocaml.Js.t ->
  size:int * int ->
  ?lod_bias:float ->
  ?distant:bool ->
  budget_calls:int ->
  budget_ms:float ->
  t ->
  Camera.t ->
  chunk list list ->
  Renderer.stats * ground_job option
(** Runs the initial bounded slice (translucent coverage prep, or base
    opaque/background fills when prep is empty) into [fbo]. Returns
    [(stats, Some job)] if more slices remain, or [(stats, None)] if the entire
    picture already completed synchronously. *)

val step_ground :
  ground_job ->
  budget_calls:int ->
  budget_ms:float ->
  (Renderer.stats * bool) option
(** Advances [job] by up to [budget_calls] draw calls or [budget_ms] ms. Returns
    [None] if chunks were freed or renderer styles changed (abort),
    [Some (stats, false)] if more slices remain, or [Some (stats, true)] once
    the picture is complete. *)
