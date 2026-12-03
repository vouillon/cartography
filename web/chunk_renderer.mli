(** Draws chunked maps ({!Map_format.Map_manifest}) with WebGL2.

    {b Upload.} A chunk needs no decoding: its points section (float32, relative to the
    chunk's origin) is uploaded as an RG32F texture straight from the typed array viewing
    the fetched bytes; its triangle indices (u16 or u32) as an element buffer from their
    view; its rings (stencil fills) are copied into two small [Int32Array]s kept on the
    CPU (the arguments of [multiDrawArraysWEBGL]). Nothing else is kept: the fetched
    buffer can be collected once a chunk is uploaded.

    {b Drawing.} Layers in the manifest's order (the style's z-order, with the layering
    buckets), and within a layer, the chunks given: global z-order across chunks.
    - Strokes: {!Line_program} on the chunk's points texture.
    - Fills, triangles: vertex pulling: [drawElements] with no attribute, so
      [gl_VertexID] is the index, and the vertex shader reads the point from the texture.
    - Fills, stencil-then-cover (the old Android renderer): for each chunk, the rings of
      the layer's group as triangle fans (see {!fans}) into the stencil buffer with colour writes off, the
      front faces incrementing and the back faces decrementing (wrapping) — the
      stencil then holds the winding number; then one cover quad, over the union of the
      chunks' boxes, drawn where the stencil is not 0 and resetting it to 0. Edges are
      antialiased by the canvas's MSAA, which multisamples the stencil too.
    - Road strokes of bridges (bucket above 0) end square ({!Line_program.draw}).
    Each chunk's points are relative to its origin: the view centre is passed as
    [camera - origin], computed in float64. *)


type fill = Triangles | Stencil

type fans =
  | Fan_indices
      (** The rings as triangle fans in an element buffer built at upload (each ring's
          point indices, then the primitive restart index): one [drawElements] per
          chunk and layer. *)
  | Multi_draw  (** [multiDrawArraysWEBGL] over the rings' ranges (no buffer). *)

type t

val create : ?fans:fans -> Gl.ctx -> Map_format.Map_manifest.t -> fill:fill -> t
(** [fans] (default [Fan_indices]; [Multi_draw] needs [WEBGL_multi_draw]): how the
    stencil path draws its fans. *)
(** @raise Failure if the chunks lack what [fill] needs. *)

val fill : t -> fill
val fans : t -> fans
val overlays : t -> Overlay.t

type chunk
(** A chunk on the GPU. *)

val upload : t -> index:int -> Map_format.Map_chunk.t -> chunk
val free : t -> chunk -> unit

val bytes : chunk -> int
(** GPU bytes (texture, element buffer) plus the CPU copies kept. *)

val index : chunk -> int
val tier : chunk -> int

val set_kinds : t -> Map_format.Map_pack.kind list -> unit
(** Draws only the layers of these kinds (debugging; default: both). *)

val set_layering : t -> bool -> unit
(** [false]: the layering buckets are ignored, every layer drawn at its style [z]
    (the M6a order); default [true]. *)

val draw : t -> Camera.t -> chunk list list -> Renderer.stats
(** Clears, then draws each list of chunks in turn (all its layers), then the
    overlays. *)

val multi_draw : t -> bool
(** [WEBGL_multi_draw] is available. *)
