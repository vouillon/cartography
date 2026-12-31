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
  ?dpr:float ->
  ?remote:bool ->
  ?icons:Map_format.Map_manifest.icon array ->
  Gl.ctx ->
  Map_format.Map_labels.style array ->
  t
(** [rows]: the atlas's height in pixels, instead of 1024 or 2048 (tests).
    [dpr]: initial device pixel ratio (avoids a startup resize reset). [remote]:
    when true, starts with a 1x1 backing canvas (a worker draws). [icons]: those
    of the manifest (points of interest). *)

val icons_changed : t -> unit
(** The paths of the icons were filled in: their images are drawn again. *)

val restyled : t -> unit
(** The array of styles was changed in place: the atlas and the measures are
    reset. *)

val set_theme : t -> Map_format.Map_theme.t -> unit
(** The theme of the signs ({!Map_format.Map_theme.shield_colours}), whose
    colours are in their images: the atlas is reset when they change. *)

val set_dpr : t -> float -> bool
(** The device pixel ratio to rasterise at; [true] if it changed (the atlas and
    the measures are then reset). *)

val block_px :
  Map_format.Map_labels.style -> dpr:float -> lines:int -> float -> int * int
(** [block_px style ~dpr ~lines text_w]: the image of a text of [lines] lines
    whose widest is [text_w] device pixels wide, device pixels: the halo on both
    sides and a pixel of margin; 1.5 times the font size high for the first
    line, {!Map_format.Label_place.line_em} times it for each other. *)

val widest : (string -> float) -> string -> float
(** [widest f text]: the largest [f] of the lines of [text]. *)

val measure_text : Js_of_ocaml.Js.Unsafe.any -> string -> float
(** With the font of a 2D context, in its pixels. *)

val is_signs : Map_format.Map_labels.style -> bool
(** The labels of the class are signs of routes ({!Map_format.Route_sign}). *)

val signs_width :
  Map_format.Map_labels.style ->
  dpr:float ->
  (string -> float) ->
  string ->
  float
(** Their width, device pixels, given that of the text on a sign. *)

val sign_at : t -> cls:int -> string -> float -> int
(** {!Map_format.Route_sign.index_at}, in CSS pixels. *)

val least_width : Map_format.Map_labels.style -> dpr:float -> string -> float
(** A lower bound of a text's width (its widest line), device pixels, without
    measuring it. *)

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

val area : t -> int
(** Pixels of its texture. *)

val needed : t -> float
(** The part of it whose shelves have an image used by this pass: 1 when none
    can be freed. *)

val make_room : t -> keep:(int * string -> bool) -> unit
(** Frees the atlas of all but the images [keep] accepts (their class and text;
    {!icon_key} for an icon): packed again in a second texture (kept for the
    next time), still drawn and never missing from the screen. Without a drawer,
    {!reset}. *)

val icon_key : int -> int * string

module Pair_tbl : Hashtbl.S with type key = int * string

(** {1 Drawing elsewhere (the label worker)}

    The texts and icons can be drawn by another thread (a worker's
    [OffscreenCanvas], same fonts, same calls): the packing, the passes and the
    eviction stay here; {!get} then asks for the image (its place in the atlas
    taken) and gives [None] until it has come back and been uploaded ({!find}
    likewise; {!is_waiting} tells it from a full atlas). Measured on the label
    worker's path (December 16, 2026): the canvas draws a text when read, about
    2 ms a text at a pixel ratio of 2.625 on the laptop, up to 8 ms for one,
    while the upload of its pixels takes a few hundredths of that. *)

val set_drawer :
  t ->
  (Js_of_ocaml.Js.Unsafe.any -> Js_of_ocaml.Js.Unsafe.any array -> unit) option ->
  unit
(** [Some post]: images are asked of [post message transfer] (one message per
    {!send}); [None]: drawn here. Empties the atlas (not counted in [resets]:
    those are the atlas found full). *)

val is_waiting : t -> cls:int -> string -> bool
val is_waiting_icon : t -> int -> bool

val waiting : t -> int
(** Images asked and not uploaded yet. *)

val has_arrived : t -> bool
(** [true] when images returned by the drawer are still queued for
    {!upload_arrived}. *)

val send : t -> unit
(** Posts the images asked since the last send (none: nothing). *)

val draw_batch :
  canvas:Js_of_ocaml.Js.Unsafe.any ->
  ctx:Js_of_ocaml.Js.Unsafe.any ->
  paths:Js_of_ocaml.Js.Unsafe.any option array ->
  icons:Map_format.Map_manifest.icon array ->
  styles:Map_format.Map_labels.style array ->
  Js_of_ocaml.Js.Unsafe.any ->
  Js_of_ocaml.Js.Unsafe.any * Js_of_ocaml.Js.Unsafe.any array
(** The drawer's side: the images of a message of {!send} drawn on [canvas] (its
    2D context [ctx], grown as needed) and read; the answer for {!receive} and
    the buffers to transfer. *)

val receive : t -> Js_of_ocaml.Js.Unsafe.any -> unit
(** The answer of the drawer: its images queued for {!upload_arrived}. *)

val offer : t -> Js_of_ocaml.Js.Unsafe.any -> bool
(** Images the drawer draws without being asked (the label worker: those of a
    result's labels near the view, drawn right after sending it), by key (text
    and class, or icon): announced (fields [ecls], [etexts]: a class, or
    [-1 - i] for icon [i] and an empty text), then drawn ([icls], [itexts],
    [rects], [strip], [stripW], as {!draw_batch} answers, [w + 1] by [h]
    pixels), with [dpr] (others are ignored). {!get} then takes a place for an
    image announced or drawn without asking for it: drawn, it is queued for
    {!upload_arrived} at once; announced, when it comes (asked after
    [promise_ms], 1 s, if it does not). Returns [true] when any offered image
    matched a promised slot (requiring a redraw/upload), [false] when it only
    warmed the pre-drawn cache. *)

val icon_size : dpr:float -> Map_format.Map_manifest.icon -> int * int
(** An icon's image, device pixels. *)

val generation : t -> int
(** Times the atlas was emptied (a reset, a change of ratio or of drawer): the
    images it had are gone. *)

val upload_arrived : t -> max_bytes:int -> int
(** Uploads the images arrived, those still wanted (an image evicted, or the
    atlas reset, since it was asked is dropped), up to about [max_bytes] (the
    rest at the next call); how many became ready. *)

val texture : t -> Js_of_ocaml.WebGL.texture Js_of_ocaml.Js.t
val width : t -> int
val height : t -> int

type stats = {
  entries : int;
  rasterised : int;  (** Since the start. *)
  raster_ms : float;
      (** Main-thread time drawing texts and uploading, since the start. *)
  upload_ms : float;  (** Of which uploading ({!flush}). *)
  readback_ms : float;
      (** Of which reading the canvas ([getImageData]: where it draws). *)
  reset_ms : float;  (** Emptying it ({!reset}), since the start. *)
  measured : int;
  measure_ms : float;
  resets : int;
  compactions : int;  (** Times packed again ({!make_room}). *)
  evictions : int;  (** Shelves emptied for others. *)
  uploads : int;
  upload_bytes : int;
  bytes : int;  (** GPU bytes of the atlas (and CPU bytes of its canvas). *)
  used : float;  (** Share of the atlas's height used by shelves. *)
  predrawn : int;  (** Images drawn in advance by the drawer and used. *)
}

val stats : t -> stats
