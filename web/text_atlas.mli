(** The glyph atlas of the labels (M9): each label's whole text rasterised once
    by the browser's 2D canvas, into one RGBA texture.

    {b Why whole texts, by the browser.} The 2D canvas shapes text (Arabic
    joining, ligatures, combining marks), applies the bidirectional algorithm
    (Hebrew and Arabic read right to left) and falls back across the system's
    fonts (Cyrillic, Greek, CJK), for every script, with no font shipped.
    Per-glyph atlases (bitmap or SDF) lose shaping and bidi: measured in the M9
    spike, Arabic and Hebrew come out as isolated letters in reverse order.
    Labels are drawn at a constant size in device pixels, so a bitmap at the
    device pixel ratio is drawn 1:1 (crisp at any fractional zoom; an SDF gains
    nothing there); curved labels warp the image along the road
    ({!Map_format.Label_place.ribbon}), with bilinear filtering.

    {b Channels.} The canvas is opaque black; the halo is drawn in green (stroke
    and fill of the text), then the text in red, added: R is the coverage of the
    glyphs, G that of the halo, so one image serves any colours (the shader
    composes the class's colours, text over halo).

    {b Packing.} Shelves (rows of images of similar height), filled left to
    right. When the atlas is full, the least recently used shelf of the image's
    height is emptied and refilled (images of a shelf not used since the last
    {!begin_pass} only): the caller marks what it needs by a pass. When no shelf
    can be emptied, {!get} gives [None]: the caller {!reset}s the atlas and
    rasterises what it draws again (before the eviction, M9's second round,
    every full atlas was reset). The atlas is 2048 by 1024 device pixels (by
    2048 above a device pixel ratio of 1.5): 8 or 16 MB of GPU memory, and as
    much CPU memory for its copy in a canvas (texts are drawn in place there,
    and {!flush} uploads, per shelf, the columns drawn since the last flush: a
    few uploads per placement, not one per text, nor whole rows of the atlas). A
    change of device pixel ratio resets it. *)

type t

type entry = {
  x : int;
  y : int;
  w : int;
  h : int;  (** Device pixels in the atlas. *)
}

val create :
  ?rows:int ->
  ?icons:Map_format.Map_manifest.icon array ->
  Gl.ctx ->
  Map_format.Map_labels.style array ->
  t
(** [rows]: the atlas's height in pixels, instead of 1024 or 2048 (tests).
    [icons]: those of the manifest (points of interest). *)

val set_dpr : t -> float -> bool
(** The device pixel ratio to rasterise at; [true] if it changed (the atlas and
    the measures are then reset). *)

val text_width : t -> cls:int -> string -> float
(** The width of a text as the canvas measures it, device pixels (cached). *)

val set_width : t -> cls:int -> string -> float -> unit
(** A width measured elsewhere (the label worker), cached as if measured here
    (unless it already is). *)

val size : t -> cls:int -> string -> float * float
(** The size of a label's image (text, halo and a margin), CSS pixels: the text
    measured by the canvas (cached), not rasterised. Equal to the entry's [w],
    [h] divided by the pixel ratio. *)

val min_size : t -> cls:int -> string -> float * float
(** A guaranteed lower bound on {!size} (CSS pixels) without calling the canvas:
    exact when the text is already cached in [t], otherwise exact height plus a
    conservative lower bound on width. *)

val fits : t -> cls:int -> string -> bool
(** The label's image is at most as wide as the atlas and a quarter as high (a
    longer text is never drawn). *)

val find : t -> cls:int -> string -> entry option
(** The label's image if in the atlas (no rasterising). *)

val get : t -> cls:int -> string -> entry option
(** The label's image, rasterised if needed (uploaded by the next {!flush});
    [None] when the atlas is full (or the image larger than the atlas). *)

val find_icon : t -> int -> entry option
(** The image of an icon (an index into [icons]) if in the atlas. *)

val get_icon : t -> int -> entry option
(** The image of an icon, rasterised if needed: its SVG path (a [Path2D]) scaled
    to [icon_px] times the pixel ratio and centred, filled in red over its halo
    in green (a stroke of [icon_halo_px] on both sides, and the fill), as a
    text: the shader colours it with the class's colours. One image per icon,
    shared by every class that has it. [None] when the atlas is full. *)

val flush : t -> unit
(** Uploads the columns drawn since the last flush, per shelf. The canvas draws
    when it is read, here: the time of the {!get}s is mostly spent in the next
    flush. *)

val begin_pass : t -> unit
(** A new pass: the images {!find} or {!get} give from now on are kept until the
    next pass (eviction takes shelves of no image of the current pass). *)

val reset : t -> unit
val texture : t -> Js_of_ocaml.WebGL.texture Js_of_ocaml.Js.t
val width : t -> int
val height : t -> int

type stats = {
  entries : int;
  rasterised : int;  (** Since the start. *)
  raster_ms : float;
      (** Main-thread time drawing texts and uploading, since the start. *)
  measured : int;
  measure_ms : float;
  resets : int;
  evictions : int;  (** Shelves emptied for others. *)
  uploads : int;
  upload_bytes : int;
  bytes : int;  (** GPU bytes of the atlas (and CPU bytes of its canvas). *)
  used : float;  (** Share of the atlas's height used by shelves. *)
}

val stats : t -> stats
