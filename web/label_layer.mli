(** Labels on the map (M9): placement, fades and drawing, on the main thread.

    {b Candidates} are the labels of the label chunks of the current tier that meet the
    view ({!Chunk_loader.labels}), only once all of them are loaded: a placement never
    mixes tiers nor depends on the order chunks arrived in. Until a complete set is
    there, the previous placement stays (its labels are anchored in the world).

    {b Placement} ({!Map_format.Label_place.place}, in world pixels) runs when the set
    of candidates changes, and when the zoom changes, at most every 120 ms during a zoom
    (then once more at the final zoom): never while panning. Labels that appear fade in
    (200 ms), those that disappear fade out (150 ms) and no longer block others.

    {b Drawing}: one draw call, from one vertex buffer of quads (a point label) and
    ribbons (a line label: its image warped along the road), anchored in frame
    coordinates relative to a reference point, with pixel offsets: a pan only changes
    uniforms. The buffer is rebuilt after a placement, and at every frame whose zoom
    differs from the last layout (line labels are laid out again along their path).
    Point labels are snapped to the device pixel grid. Fades are computed by the
    shader from the time.

    {b Images} ({!Text_atlas}): texts are measured when first shown (a zoom filter
    first), and rasterised only for the labels placed within a quarter of the view
    around it, again when the view leaves that box; at most 4 ms of rasterising per
    frame, the rest at the next frames (by priority), each label fading in once its
    image is there. *)

type t

val create : ?atlas_rows:int -> Gl.ctx -> Map_format.Map_manifest.t -> t
(** [atlas_rows]: the atlas's height, instead of 1024 or 2048 (tests of a full atlas). *)

val update : t -> Camera.t -> (int * Map_format.Map_labels.t) list option -> unit
(** Before drawing a frame: the label chunks of the view when they are all loaded
    ([None] otherwise). Places and lays out as said above. *)

val draw : t -> Camera.t -> int
(** Draws the labels (blending as the map: premultiplied); the draw calls (0 or 1). *)

val animating : t -> bool
(** Fades in progress or a placement pending: draw another frame. *)

val settled : t -> Camera.t -> bool
(** The last placement is of a complete set at the current zoom, and no fade is in
    progress. *)

val set_enabled : t -> bool -> unit

type stats = {
  candidates : int;  (** Labels of the set, at the zoom of the last placement. *)
  placed : int;
  drawn : int;  (** Placed and in the vertex buffer (an image in the atlas). *)
  dropped : int;  (** Placed near the view but left out: the atlas was full. *)
  placements : int;
  place_ms : float;  (** Of the last placement (measures and rasterising included). *)
  place_max_ms : float;
  place_total_ms : float;
  layout_ms : float;  (** Of the last layout (vertex buffer). *)
  layouts : int;
  vertices : int;
  update_ms : float;  (** Main-thread time of the last {!update} (placements included). *)
  draw_ms : float;  (** Of the last {!draw} (a layout included). *)
  atlas : Text_atlas.stats;
}

val stats : t -> stats

val placed : t -> Camera.t -> Js_of_ocaml.Js.Unsafe.any
(** The labels drawn (placed, not fading out, in the vertex buffer of the last layout):
    [[text, class name, x, y, line]] with [x, y] the CSS pixel of the text's centre in the
    current view (possibly outside it). *)
