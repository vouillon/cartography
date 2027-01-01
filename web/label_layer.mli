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
    is ready, but below the zoom of the step shown, the labels that come too
    close to one taken before them are hidden ({!set_hide}). Steps computed are
    kept for the set, so a zoom back shows them at once. Labels that appear fade
    in (200 ms), those that disappear fade out (150 ms) and no longer block
    others.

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
    atlas, centred on its anchor) and its name centred below it, if it has one:
    two quads of the class's colours.

    {b Images} ({!Text_atlas}): texts are measured when the chain first tries
    them (the labels eligible up to the step placed), and rasterised only for
    the labels placed within a quarter of the view around it (a label's centre
    within its half width of that box), again when the view leaves that box; at
    most 4 ms of rasterising per frame, the rest at the next frames (by
    priority), each label fading in once its image is there. A full atlas evicts
    its least recently used shelves; it is emptied only when that is not enough.

    {b Labels near the view} (December 15, 2026). Of the labels of the step
    shown (at zoom 19 in Paris, about 4,500 placed in the set of chunks, for 120
    in the view: a street's name repeats along it), only those near the box of
    the images (the centre within twice the half width of the box) have an item:
    the state of a label drawn (its fade), laid out, rasterised, tested against
    contour numbers. When a step is shown, the items are made for a new box
    around the view; when the view leaves the box, again from the step kept (the
    step's labels tested against the box without allocating, the items of the
    labels still near kept with their fades; under a millisecond). What is drawn
    in the view is what the list of all the labels placed drew, and the cost of
    a step shown follows the labels near the view, not those placed (before: 70
    to 290 ms in one frame at zoom 19 in Paris, a table of 5,000 labels whose
    hash put most in one bucket).

    {b Fades.} A label kept from a step to the next keeps its fade; the same
    label is the same object, piece and class at the same arc length along its
    path ({!Map_format.Label_place.instance}: each instance of a repeated name
    has its own; before, the position was rounded to 32 slots of the path, and
    instances of a long street shared one, mixing their fades). A label placed
    all along that enters the box by a pan shows as it would have: faded in from
    the time its step was shown (its image drawn then: from then). *)

type t

val create :
  ?atlas_rows:int ->
  ?smooth_tier:int ->
  Gl.ctx ->
  Map_format.Map_manifest.t ->
  t
(** [atlas_rows]: the atlas's height, instead of 1024 or 2048 (tests of a full
    atlas). [smooth_tier]: the tier whose lines are drawn as curves
    ({!Chunk_renderer.smooth_tier}), which its line labels follow.
    @raise Invalid_argument with more than 512 label classes. *)

val update :
  t -> Camera.t -> (int * Map_format.Map_labels.t) list option -> unit
(** Before drawing a frame: the label chunks of the view when they are all
    loaded ([None] otherwise). Places and lays out as said above. *)

val set_contours :
  t -> Camera.t -> step:int -> Relief.contour list option -> unit
(** Select contour numbers after vector placement and before drawing. Pass
    [None] while terrain or labels are still settling to keep the currently
    shown numbers instead of flashing them off; pass [Some []] or [~step:0] to
    clear them immediately. *)

val contour_count : t -> int

val contour_gaps : t -> Camera.t -> (Relief.contour * float) list
(** Prepare the layout before drawing the terrain. Only labels with a text image
    in this frame get a gap. *)

val set_bridge_height :
  t ->
  version:int ->
  (x:float -> y:float -> tx:float -> ty:float -> float option) ->
  unit
(** Supplies the current 3D bridge deck elevation lookup (absolute metres above
    sea level) so road names and shields sit on top of lifted 3D bridges.
    Changing [version] triggers a layout refresh. *)

val set_pylon_mask : t -> version:int -> (x:float -> y:float -> bool) -> unit
(** Supplies a predicate reporting where 3D vertical power pylons are currently
    drawn, suppressing the redundant 2D pylon POI icon there. Changing [version]
    triggers a layout refresh. *)

val draw :
  ?tilt:Perspective.t -> ?h0:float -> ?defer_layout:bool -> t -> Camera.t -> int
(** Draws the labels (blending as the map: premultiplied); the draw calls (0 or
    1). When [defer_layout] is true, defers tilt layout/declutter to the next
    frame so it does not collide with a terrain picture redraw. *)

val prepare_layout : t -> Camera.t -> bool
(** Rebuilds the label vertex buffer after {!update} when needed so the next
    frame's {!draw} can submit immediately; returns [true] if a new layout was
    built. *)

val animating : t -> bool
(** Fades in progress, a placement pending, or a change not yet laid out (by
    {!draw}): draw another frame. *)

val next_tilt_ms : t -> float option
(** In a tilted view, milliseconds until the next throttled layout pass (when
    the view moved or hidden labels may come back), or [None]. *)

val settled : t -> Camera.t -> bool
(** The last placement is of a complete set at the current zoom, no fade is in
    progress, and it has been laid out: what is drawn, and {!placed}, are that
    placement. *)

val complete : t -> Camera.t -> bool
(** As {!settled}, fades apart: the labels of the view all drawn (their images
    uploaded). *)

val tree_chunks : t -> int list
(** Those {!trees} come from. *)

val trees : t -> int * (unit -> float array list)
(** The trees of the label chunks in view ({!Map_format.Trees.of_labels}), for
    {!Tree_layer.set_trees}: a number that changes when they do. *)

val set_enabled : t -> bool -> unit

val set_theme : t -> Map_format.Map_theme.t -> unit
(** Sets the active runtime theme for label/POI zoom filtering (locally and in
    the worker, if attached), resetting placement chains cleanly. *)

val set_routes : t -> bool * bool -> unit
(** Whether the signs of cycle and hiking routes ({!Map_format.Route_sign}) are
    shown: {!Map_format.Map_theme.shows_routes}. At first, neither. *)

val set_unwritten : t -> (int * float) list -> unit
(** The OSM objects ([osm_type] and [id], as in {!type-picked}) whose labels are
    not drawn. They keep their places among the others. *)

val set_text_scale : t -> float -> unit
(** The size of every text, relative to the map's styles (1 at first). Also in
    the worker, if attached. *)

type stats = {
  candidates : int;
      (** Labels of the set eligible at the step shown (points of interest
          apart). *)
  placed : int;
      (** Labels placed in the set at the step shown (points of interest apart),
          near the view or not. *)
  poi_candidates : int;  (** Points of interest eligible at the step shown. *)
  pois : int;  (** Points of interest placed (in the set). *)
  near : int;
      (** Of [placed] and [pois], those near the view (December 15, 2026): those
          with an item, which may be drawn. *)
  drawn : int;
      (** Near the view and in the vertex buffer (an image in the atlas). Before
          December 15, 2026, all the labels placed were in the vertex buffer
          when their image was in the atlas (repeats of a street's name far off
          the view included). *)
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
  decoded : int;
      (** In all: label chunks decoded into candidates (a chunk kept from a set
          to the next is not decoded again). *)
  job_candidates : int * int;
      (** The current job's candidates, of every chunk of its set (not only
          those eligible): the labels', the second pass's. *)
  contour_ms : float;
      (** The contour labels of the last frame with a relief: their candidates
          from the relief, tested against the labels, the gaps (main thread). *)
  contour_max_ms : float;
  contour_total_ms : float;
  contour_frames : int;
  frame : frame;  (** The last frame's time, by part. *)
}

and frame = {
  f_place : float;
  f_apply : float;
  f_read : float;
  f_raster : float;
  f_atlas : float;
  f_upload : float;  (** Of [f_atlas]: uploading. *)
  f_reset : float;  (** Emptying the atlas (not in [f_atlas]). *)
  f_layout : float;
  f_readback : float;  (** Of [f_upload]: reading the canvas (it draws then). *)
  f_texts : int;  (** Images rasterised. *)
  f_uploads : int;
}
(** Main-thread ms of the last frame: placing (the page's chains), applying a
    step (matching with the labels shown for the fades, the items near the view;
    the worker's candidates read apart), reading the worker's candidates,
    rasterising (of which drawing the texts and uploading them: [f_atlas]), the
    layout of the items (the instance buffer, in {!draw}). *)

val stats : t -> stats

(** {1 The label worker ([labelworker=1])} *)

val set_icon_paths : t -> string -> unit
(** The drawings of the icons, for a manifest that has them in a file of its own
    ({!Map_format.Map_manifest.set_icon_paths}).
    @raise Map_format.Container.Format_error when they are not its icons. *)

val set_remote :
  t -> Label_remote.t -> Chunk_loader.t -> on_change:(unit -> unit) -> unit
(** From now on the placements come from the worker, and the loader only gives
    the label chunks of the view and the state of their pages and of the view's
    geometry ({!Chunk_loader.set_remote_labels}); {!update} sends the chunks
    (once the pages of the view's geometry are in: the map of the view before
    its labels) with the zoom, and shows each result of the view's step as it
    shows its own placements (the items, the atlas, the fades and the drawing
    are the same). If the worker fails ({!Label_remote.failed}), {!update}
    places the labels on the page from then on, the loader fetches the label
    chunks again, and [on_change] is called. *)

val labels_known : t -> (int * Map_format.Map_labels.t) list option -> bool
(** Contour labels may be admitted (after the other labels): the label chunks
    given ({!Chunk_loader.labels}) are there, or, with the worker (whose chunks
    the loader does not hold), one of its placements is shown. *)

val note_contour_ms : t -> float -> unit
(** The time a frame spent on contour labels (main thread; {!stats}). *)

val set_remote_draw : t -> bool -> unit
(** With the worker, whether it draws the atlas's images (default [true]; before
    {!set_remote}). *)

val set_remote_pre : t -> bool -> unit
(** With the worker drawing, whether it draws a result's images with it, without
    being asked (default [true]). *)

val set_hide : t -> bool -> unit
(** Whether the labels shown are hidden when they come too close to one another
    while the view is zoomed out below the zoom of the step shown, until the
    view's step is shown (default [true]; [labelhide=0]: not). Nothing changes
    at or above the step's zoom. *)

type declutter_stats = {
  hidden : int;  (** Labels hidden at the last layout. *)
  declutters : int;  (** Layouts that hid labels (or checked). *)
  declutter_ms : float;  (** The last one's time. *)
  declutter_max_ms : float;
}

val declutter_stats : t -> declutter_stats

val overlaps : t -> Camera.t -> int
(** Pairs of labels drawn (those hidden apart) whose boxes, without their
    padding, meet on screen (a check for tests: quadratic). *)

val set_check_widths : t -> bool -> unit
(** The widths the worker sends are measured again by the page and compared
    (counted in {!remote_stats}), not used. *)

val seed_width : t -> cls:int -> string -> float -> unit
(** A text width the worker measured (device pixels), given to the atlas. *)

val remote_stats : t -> Js_of_ocaml.Js.Unsafe.any option

val remote_reset_max : t -> unit
(** {!Label_remote.reset_max}, with the worker. *)

val remote_kill : t -> unit
(** {!Label_remote.kill}, with the worker (a test of the fallback). *)

val step_labels : t -> Js_of_ocaml.Js.Unsafe.any
(** Every label of the step shown, not only those near the view:
    [{labels: [[text, class name, x, y]] (frame coordinates, in the step's
     order), box: the box of the items [[x0, y0, x1, y1]], shown: [set size,
     step]}]. For tests (with the worker it reads every candidate it sent). *)

val measure_texts : t -> Js_of_ocaml.Js.Unsafe.any -> Js_of_ocaml.Js.Unsafe.any
(** [[cls, text], ...] (a class's index or name) to their sizes as measured
    here, [[width, height], ...] (CSS pixels; for tests). *)

val dump : t -> Js_of_ocaml.Js.Unsafe.any
(** The current job's chains as text: their candidates as measured and the
    candidates placed at each step up to the one shown (for
    [test_label_kept replay]; without the worker). *)

val placed : t -> Camera.t -> Js_of_ocaml.Js.Unsafe.any
(** The labels drawn (placed, not fading out, in the vertex buffer of the last
    layout: near the view): [[text, class name, x, y, line]] with [x, y] the CSS
    pixel of the text's centre in the current view (possibly outside it); for a
    point of interest, of its icon's centre (its text may be empty). *)

type picked = {
  text : string;
  style : string;
  osm_type : int;  (** 0 node, 1 way, 2 relation. *)
  id : float;  (** The OSM id. *)
  line : bool;  (** Along a road or a river, or one of its signs. *)
  x : float;
  y : float;
  is_poi : bool;
  routes : Map_format.Route_sign.route list list;
      (** Of the signs of a route: those of each sign. *)
  sign : int;  (** The sign nearest to the place, from 0. *)
}

val pick : t -> Camera.t -> float * float -> picked option
(** [pick t cam (sx, sy)]: finds the drawn POI or label whose screen box
    contains [(sx, sy)] (with touch-friendly padding), preferring POIs and the
    closest centre. *)
