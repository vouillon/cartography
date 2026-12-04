(** Draws chunked maps ({!Map_format.Map_manifest}) with WebGL2.

    {b Upload.} A chunk's points section (float32, relative to the chunk's origin) is
    uploaded as an RG32F texture straight from the typed array viewing the fetched
    bytes; its coded triangles are decoded on the main thread to an index buffer (u16,
    or u32 above 65,535 points; see {!decoder}), uploaded as an element buffer. Nothing
    else is kept: the fetched buffer can be collected once a chunk is uploaded.

    {b Drawing.} Layers in the manifest's order (the style's z-order, with the layering
    buckets), and within a layer, the chunks given: global z-order across chunks.
    - Strokes: {!Line_program} on the chunk's points texture.
    - Fills: vertex pulling: [drawElements] with no attribute, so [gl_VertexID] is the
      index, and the vertex shader reads the point from the texture. (M6c measured
      stencil-then-cover against these triangles on a phone and removed it.)
    - Road strokes of bridges (a bucket of level above 0) end square
      ({!Line_program.draw}).
    - One-way arrows (pass [Arrows], one-way buckets): {!Line_program.draw}
      [~arrows], over the road's inline, about one per 90 CSS pixels of segment.
    - A layer with a fade ({!Map_format.Map_pack.opacity}: buildings from zoom 14) is
      drawn with its colour's alpha scaled: a uniform, no cost per feature.
    Each chunk's points are relative to its origin: the view centre is passed as
    [camera - origin], computed in float64. *)


type decoder =
  | Direct  (** {!Map_format.Tri_codec.decode}: straight into a typed array (default). *)
  | Via_bytes  (** Into OCaml bytes, then copied to a typed array (to compare). *)
  | Wasm of Tri_wasm.t
      (** The Rust decoder ([data/tricodec.wasm]), from the chunk's bytes as fetched
          ([upload ~raw]); without them, [Direct]. *)

type t

val create : ?decoder:decoder -> Gl.ctx -> Map_format.Map_manifest.t -> t
(** [decoder]: default [Direct]. *)

val decoder_name : t -> string
(** ["wasm"], ["ocaml"] ([Direct]) or ["bytes"]. *)

val last_decode_ms : t -> float
(** The time the last {!upload} spent decoding coded triangles. *)

val overlays : t -> Overlay.t

type chunk
(** A chunk on the GPU. *)

val upload : ?raw:Js_of_ocaml.Typed_array.arrayBuffer Js_of_ocaml.Js.t * int * int -> t -> index:int -> Map_format.Map_chunk.t -> chunk
(** [raw]: the buffer the chunk was read from, its position and length (for the wasm
    decoder). *)
val free : t -> chunk -> unit

val bytes : chunk -> int
(** GPU bytes (texture, element buffer). *)

val index : chunk -> int
val tier : chunk -> int

val set_kinds : t -> Map_format.Map_pack.kind list -> unit
(** Draws only the layers of these kinds (debugging; default: both). *)

val set_casing : t -> bool -> unit
(** [false]: road casings are not drawn (to measure their cost); default [true]. *)

val set_layering : t -> bool -> unit
(** [false]: the layering buckets are ignored, every layer drawn at its style [z],
    and no one-way arrows (M6a's drawing, which the equivalence test of
    [web/test/chunks.sh] compares with a pack); default [true]. *)

val draw : ?labels:(unit -> int) -> t -> Camera.t -> chunk list list -> Renderer.stats
(** Clears, then draws each list of chunks in turn (all its layers), then [labels] (which
    gives its draw calls), then the overlays. Consecutive line layers of a class and pass
    with the same paint (a road's one-way and two-way buckets) are drawn chunk by chunk,
    in one call where the chunk's groups are adjacent. *)
