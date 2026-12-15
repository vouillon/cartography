(** Labels on the map (M9): placement, fades and drawing, on the main thread.

    {b Candidates} are the labels of the label chunks of the current tier that
    meet the view ({!Chunk_loader.labels}), only once all of them are loaded: a
    placement never mixes tiers nor depends on the order chunks arrived in.
    Until a complete set is there, the previous placement stays (its labels are
    anchored in the world).

    {b A new set} (December 15, 2026) is taken in the same slices of work as the
    placement (below), the previous labels staying meanwhile: the candidates of
    each label chunk are decoded and sorted once, and kept while the chunk stays
    in the set; the order of the set's candidates is the previous set's, without
    the chunks that left, with those that arrived merged in
    ({!Map_format.Label_place.rank}): exactly the order a full sort gives
    ([test/render/test_label_order.ml]). A pan, which changes the set every few
    frames at zoom 14 in Paris (about 130,000 candidates), thus no longer
    decodes and sorts them all at each change.

    {b Placement} ({!Map_format.Label_place.chain}, in world pixels): not at the
    camera's zoom but at steps of a quarter zoom from the tier's least zoom less
    0.5 (the loader keeps a tier until 0.3 zoom below it), each step from the
    one below (hysteresis: zooming in only adds point labels, zooming out only
    removes them). Never while panning. The work (measuring the texts, then the
    steps) is cut in slices of at most 4 ms per frame (a few candidates more; 12
    ms while no label is shown yet); what is shown stays until the view's step
    is ready. Steps computed are kept for the set, so a zoom back shows them at
    once. Labels that appear fade in (200 ms), those that disappear fade out
    (150 ms) and no longer block others.

    {b Invariant.} Once settled ({!settled}), the labels shown are step
    [floor ((zoom - base) / 0.25)] (base: the tier's least zoom less 0.5) of the
    chain of the set of candidates: a function of the label chunks of the view
    (those of its tier) and of the zoom only. Not of the order chunks arrived
    in, the zooms or views visited before, nor of the frame rate (tested in
    [test/render/test_labels.ml] for the chain, and by [web/test/smoke.sh] in
    the browser: a view reached directly and by a detour shows the same labels).
    One caveat: within 0.3 zoom below a tier's least zoom, the loader's tier
    itself depends on whether the view came from above or below (its
    hysteresis), and so do the label chunks.

    {b Drawing}: one draw call, from one vertex buffer of quads (a point label)
    and ribbons (a line label: its image warped along the road), anchored in
    frame coordinates relative to a reference point, with pixel offsets: a pan
    only changes uniforms. The buffer is rebuilt after a placement, and at every
    frame whose zoom differs from the last layout (line labels are laid out
    again along their path). Point labels are snapped to the device pixel grid.
    Fades are computed by the shader from the time.

    {b Points of interest} (December 12, 2026; manifests of version 9): the
    label chunks of the tier's label sets ({!Chunk_loader}) hold classes of the
    second pass, placed by a second chain over the first
    ({!Map_format.Label_place.chain}'s [under]): at each step, in the room the
    labels of that step left, so the labels are placed exactly as without them.
    The first chain is kept when only the label sets change (the set of zoom
    16.5 arriving). A point of interest is drawn as its icon (an image of the
    atlas, centred on its anchor) and its name on the right, if it has one: two
    quads of the class's colours.

    {b Images} ({!Text_atlas}): texts are measured when the chain first tries
    them (the labels eligible up to the step placed), and rasterised only for
    the labels placed within a quarter of the view around it (a label's centre
    within its half width of that box), again when the view leaves that box; at
    most 4 ms of rasterising per frame, the rest at the next frames (by
    priority), each label fading in once its image is there. A full atlas evicts
    its least recently used shelves; it is emptied only when that is not enough.
*)

type t

val create : ?atlas_rows:int -> Gl.ctx -> Map_format.Map_manifest.t -> t
(** [atlas_rows]: the atlas's height, instead of 1024 or 2048 (tests of a full
    atlas).
    @raise Invalid_argument with more than 96 label classes. *)

val update :
  t -> Camera.t -> (int * Map_format.Map_labels.t) list option -> unit
(** Before drawing a frame: the label chunks of the view when they are all
    loaded ([None] otherwise). Places and lays out as said above. *)

val set_contours : t -> Camera.t -> Relief.contour list -> unit
(** Select index contour numbers after vector placement and before drawing. *)

val contour_count : t -> int

val contour_gaps : t -> Camera.t -> (Relief.contour * float) list
(** Prepare the layout before drawing the terrain. Only labels with a text image
    in this frame get a gap. *)

val draw : t -> Camera.t -> int
(** Draws the labels (blending as the map: premultiplied); the draw calls (0 or
    1). *)

val animating : t -> bool
(** Fades in progress, a placement pending, or a change not yet laid out (by
    {!draw}): draw another frame. *)

val settled : t -> Camera.t -> bool
(** The last placement is of a complete set at the current zoom, no fade is in
    progress, and it has been laid out: what is drawn, and {!placed}, are that
    placement. *)

val set_enabled : t -> bool -> unit

type stats = {
  candidates : int;
      (** Labels of the set eligible at the step shown (points of interest
          apart). *)
  placed : int;  (** Points of interest apart. *)
  poi_candidates : int;  (** Points of interest eligible at the step shown. *)
  pois : int;  (** Points of interest placed. *)
  drawn : int;  (** Placed and in the vertex buffer (an image in the atlas). *)
  dropped : int;  (** Placed near the view but left out: the atlas was full. *)
  placements : int;
      (** Frames that measured or placed (slices of placement work). *)
  place_ms : float;  (** Of the last such slice. *)
  place_max_ms : float;
  place_total_ms : float;
  layout_ms : float;  (** Of the last layout (vertex buffer). *)
  layouts : int;
  vertices : int;
  update_ms : float;
      (** Main-thread time of the last {!update} (placements included). *)
  draw_ms : float;  (** Of the last {!draw} (a layout included). *)
  atlas : Text_atlas.stats;
  jobs : int;  (** Sets of label chunks placed (shown at least once). *)
  job_ms : float;
      (** The last set: from its chunks all loaded to its first labels shown
          (the latency a new set adds; the previous labels stay meanwhile). *)
  job_max_ms : float;
  job_frames : int;  (** The last set: frames that worked on it until shown. *)
  job_work_ms : float;
      (** The last set: main-thread time measuring and placing until shown. *)
  job_max_work_ms : float;
  new_jobs : int;
      (** Sets of label chunks taken (their job made; not those replaced while
          being prepared). *)
  new_job_ms : float;
      (** The last such: main-thread time preparing it, over its frames. *)
  new_job_max_ms : float;
  new_job_total_ms : float;
  chains : int;  (** Chains begun (the labels', the points of interest's). *)
  candidates_ms : float;
      (** In all: decoding the label chunks arriving into candidates (sets
          replaced while prepared included). *)
  order_ms : float;
      (** In all: sorting the chunks arriving, merging the orders (likewise). *)
  chain_ms : float;  (** In all: making the jobs (their chains). *)
}

val stats : t -> stats

val placed : t -> Camera.t -> Js_of_ocaml.Js.Unsafe.any
(** The labels drawn (placed, not fading out, in the vertex buffer of the last
    layout): [[text, class name, x, y, line]] with [x, y] the CSS pixel of the
    text's centre in the current view (possibly outside it); for a point of
    interest, of its icon's centre (its text may be empty). *)
