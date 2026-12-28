(** Label placement (M9): which labels to draw and where, for a zoom. Pure code,
    shared by the browser client and the native tests (the client runs exactly
    this).

    {b Space.} Placement works in {e world pixels} at the zoom given: frame
    coordinates (Mercator metres) times [ppu] (CSS pixels per metre), [y]
    downwards. It does not depend on the view centre: panning moves every label
    alike, so the client places again only when the zoom or the set of
    candidates changes, never while panning, and labels never flicker under a
    pan.

    {b Turned map} (December 23, 2026). With a [rotation], the cosine and the
    sine of the bearing at the top of the screen (default: north), the world
    pixels are those of the map turned so: the texts are upright, or read left
    to right, on the turned screen. What is placed stays in frame coordinates.

    {b Order.} Candidates are taken by decreasing priority, then increasing OSM
    type, id and piece ({!Map_format.Map_labels.compare_label}): the result
    depends on the set of candidates, not on their order in the array (so not on
    the order chunks arrived in).

    {b Point labels} are centred on their anchor; placed when their box (the
    text's, plus padding) meets no box placed before.

    {b Line labels} follow their path: the text is centred at the middle of the
    path and, on a path longer than twice the class's [repeat] spacing, also at
    the middle plus and minus multiples of it (tried nearest the middle first).
    A position is taken when the text fits on the path, the path under it does
    not turn by more than [max_angle] within any stretch as long as the text is
    high (nor by more than twice that over the whole text), its boxes (squares
    of the text's height along the path) meet no box placed before, and no label
    of the same class and text is placed within [repeat] pixels. The text reads
    left to right: when the path runs leftwards under it, it is laid along the
    path backwards.

    {b Collisions} are tested on a grid of 64-pixel cells.

    {b Hysteresis} ({!chain}): the client does not place at the camera's zoom
    but at steps of a quarter zoom from its tier's least zoom, each step from
    the one below: the point labels placed at step [k] are tried first at step
    [k + 1] (they always fit again: their anchors move apart as the zoom grows,
    their boxes keep their size), then all the others by priority, a line label
    placed at step [k] trying first the places it had there (the same arc
    lengths, in metres). Zooming in only adds point labels and zooming out only
    removes them (but for those whose zoom range ends); a line label stays where
    it was unless a label of higher priority now needs the room or the path
    under it bends too much at the new scale.

    {b Bands} (December 15, 2026): the labels with an icon (points of interest)
    are tried before those without (in the second pass, the house numbers), and
    the labels kept are tried first only within their band: a house number kept
    from step [k] is tried at step [k + 1] after every point of interest, and
    gives its room to one that now fits there (it may then disappear while
    zooming in). A chain without icons (the first pass) is one band, its order
    as before.

    {b Kept by class} (December 15, 2026): in the band with an icon, a point
    label kept from step [k] is tried ahead of the labels of its class only (one
    class a category of points of interest), not of the others: at step [k + 1]
    the candidates are by priority, but a kept label is tried just before the
    best label of its class not kept when that one outranks it. A kept café is
    still tried before the other cafés, no longer before a museum or a pharmacy
    that outranks it (and may then disappear while zooming in). The categories
    have bands of priority of their own; were two classes to interleave, a kept
    label goes ahead of one of another class of higher priority only when a
    label of its own class not kept outranks that one. Without an icon, the
    labels kept are tried first, as above. *)

type candidate = {
  priority : int;
  osm_type : int;
  id : float;
  piece : int;
  cls : int;
  text : string;
  note : string;
      (** Not drawn directly, used to identify route signs ({!Route_sign.split})
          so line placement can try shifted positions beside overlapping names.
      *)
  line : bool;
  width : float;  (** Of the text's image, CSS pixels. *)
  height : float;
  padding : float;
  repeat : float;
      (** CSS pixels; 0: no repeat, no distance between same texts. *)
  max_angle : float;  (** Degrees. *)
  offset : float;
      (** Line labels: perpendicular normal offset from the path, CSS pixels (0:
          on the line; positive: above the left-to-right reading direction). *)
  shield : bool;
      (** Line labels: draw as an upright pill/badge centred on the path rather
          than curved along it. *)
  icon : float;
      (** The side of its icon, CSS pixels; 0: none. A point label with an icon
          (a point of interest) has the icon centred on its anchor and its text,
          if any ([text] may be [""]; of several lines, {!wrap}), centred below
          it ({!icon_gap} between them); its boxes ({!poi_boxes}): the icon's
          and the text's, each with the padding. *)
  corners : int array;
      (** Line labels whose path was smoothed ({!Line_smooth}): the indices in
          [xs] of the original vertices, the only ones where the path is taken
          to turn, so that the curves do not hide labels. [[||]]: all. *)
  xs : float array;  (** Frame coordinates: the anchor, or the path. *)
  ys : float array;
}

type placed = {
  cand : int;  (** Index into the array of candidates. *)
  x : float;
  y : float;
      (** Frame coordinates of the text's centre (with an icon: of the icon's).
      *)
  s : float;
      (** Line labels: arc length of the centre along the path, metres. *)
  reversed : bool;  (** Line labels: laid along the path backwards. *)
  icon_only : bool;
      (** Point of interest placed as its icon alone (unnamed, or text collided
          / did not fit). *)
  boxes : (float * float * float * float) list;
      (** The boxes it occupies, world pixels: [x0, y0, x1, y1]. *)
}

val place :
  ?rotation:float * float -> ppu:float -> candidate array -> placed array
(** In placement order. *)

val compare_candidates : candidate -> candidate -> int

val sorted : candidate array -> int array
(** The indices of the candidates in the order they are taken: by
    {!compare_candidates}, ties (equal candidates) by index. *)

val icon_gap : float
(** CSS pixels between the bottom of an icon and the top of its text's image
    (which has its own margin above the glyphs). *)

val line_em : float
(** The spacing of the lines of a text of several lines, in font sizes. *)

val wrap_chars : int
(** 12: the most code points in a line of a point of interest's name, where it
    can (December 17, 2026; [bench/m10-france.md], "Points of interest: the name
    below the icon"). *)

val area_wrap_chars : int
(** 14: the most code points in a line of an area label's name, where it can. *)

val max_lines : int
(** 3: the most lines of a wrapped label's name. *)

val wrap : ?chars:int -> ?lines:int -> string -> string
(** [wrap ~chars ~lines text] breaks [text] at spaces and after hyphens. Lines
    fit [chars] code points (default {!wrap_chars}) where possible, with longer
    unbreakable words on their own. The width increases only enough to fit
    [lines] (default {!max_lines}) without truncation. Among layouts with the
    fewest lines, minimise the sum of squared line lengths, favouring fuller
    earlier lines on ties. [chars <= 0] disables wrapping and [lines <= 0]
    removes the line limit. *)

val is_area_class : string -> bool
(** [true] for area label classes whose names wrap onto multiple lines. *)

val poi_text : icon:float -> string -> string
(** A label's text as placed and drawn: {!wrap} for a label with an icon
    ([icon > 0.]), unchanged otherwise. *)

val label_text :
  ?wrap_chars:int -> icon:float -> cls_name:string -> string -> string
(** A label's text as placed and drawn: {!wrap} at [wrap_chars] when positive,
    else {!wrap} at {!wrap_chars} for a label with an icon ([icon > 0.]), else
    {!wrap} at {!area_wrap_chars} for area classes, unchanged otherwise. *)

val line_count : string -> int
(** The lines of a text: one more than its newlines. *)

val poi_boxes :
  ?icon_only:bool ->
  candidate ->
  float ->
  float ->
  (float * float * float * float) list
(** [poi_boxes ?icon_only c x y]: the boxes of a label with an icon at the world
    pixel [(x, y)], with its padding: the icon's, and its text's below it if it
    has one and [not icon_only]. *)

val icon_box :
  ?icon_only:bool ->
  candidate ->
  float ->
  float ->
  float * float * float * float
(** [icon_box ?icon_only c x y]: the box spanning {!poi_boxes}. *)

val reach : icon:float -> width:float -> height:float -> float
(** How far a point label reaches from its anchor at most, CSS pixels (without
    its padding): the larger of half its text's width and height; with an icon,
    also the icon's half and the text below it. *)

val in_region : float array -> r:float -> float -> float -> bool
(** [in_region q ~r x y]: the point is at most [r] out of the convex region of
    the half-planes [q], three numbers each, [(nx, ny, c)]: inside,
    [nx x + ny y + c >= 0], [(nx, ny)] of length 1. *)

val reach_placed :
  icon_only:bool -> icon:float -> width:float -> height:float -> float
(** Like {!reach}, taking into account whether a point of interest was placed as
    its icon alone. *)

(** {1 The order of the candidates of a list of chunks}

    The client's candidates are the concatenation of those of its label chunks
    (December 15, 2026). Their order, {!sorted} of the concatenation (by
    {!compare_candidates}, then by chunk in the list, then by row), is kept from
    one list of chunks to the next: the previous order restricted to the chunks
    kept, and the chunks arriving, each sorted once on its own, merged into it.
    The result is exactly {!sorted} of the concatenation. *)

type ranked_chunk = {
  chunk : int;  (** Its number (the same chunk in another list). *)
  cands : candidate array;
  order : int array;  (** [sorted cands]. *)
}

type ranking
(** The order of a list of chunks. *)

type ranking_work
(** A ranking in progress (the merges left). *)

val rank : ?prev:ranking -> ranked_chunk list -> ranking_work
(** [rank ~prev chunks]: the concatenation of the chunks' candidates and, from
    [prev], the order of those kept: a chunk of [prev] of the same number with
    the same candidates (physically), all such chunks in the same relative order
    as in [prev] (else none is kept). Linear in the candidates. *)

val rank_step : ranking_work -> bool
(** Merges the two shortest runs left (the kept chunks' order, each arriving
    chunk's); [true] when one is left. *)

val rank_done : ranking_work -> bool

val rank_kept : ranking_work -> int
(** Candidates whose order was kept from [prev]. *)

val ranked : ranking_work -> ranking
(** The merges left, then the result. *)

val rank_all : ?prev:ranking -> ranked_chunk list -> ranking

val ranking_cands : ranking -> candidate array
(** The concatenation of the chunks' candidates (to give to {!chain}). *)

val ranking_order : ranking -> int array
(** [sorted (ranking_cands r)] (to give to {!chain} as [order]). *)

(** {1 The placement chain}

    {b Invariant.} For a candidate array [C] (with each candidate's zoom range)
    and a zoom [z], the labels shown are [P(level z)], where [P(0)] is {!place}
    at the base zoom of the candidates eligible there (but by band: those with
    an icon first), and [P(k + 1)] is the placement at zoom [base + (k + 1) / 4]
    of the candidates eligible there, by band (those with an icon, then the
    others); with an icon, by priority but each point label placed in [P(k)]
    just before the best label of its class not placed in [P(k)] when that one
    outranks it; without, the point labels placed in [P(k)] tried first (by
    priority), then all the others by priority (the line labels of [P(k)] at
    their places there first): a function of the set [C] and of [z] only, not of
    the order of [C] (as {!place}), the zooms visited before, nor of how the
    work was cut ({!advance}). A candidate of range [\[lo, hi)] is eligible at
    step [k] of zoom [z_k] when [lo < z_k + step] and [hi > z_k]: it shows from
    the step whose quarter holds [lo]. *)

val step : float
(** 0.25. *)

type chain

val chain :
  ?under:chain ->
  ?rotation:float * float ->
  ?measure:(int -> candidate -> candidate) ->
  ?min_size:(int -> candidate -> float * float) ->
  ?order:int array ->
  ?one_band:bool ->
  base:float ->
  candidate array ->
  (float * float) array ->
  chain
(** [chain ~base cands zooms]: [zooms.(i)] is the [\[min_zoom, max_zoom)] of
    [cands.(i)]. No work yet.

    [measure i c] (lazy measuring): the candidate [c] (number [i]) with its text
    measured ([width], [height]), called once, the first time it is tried (the
    candidates are copied first): the placement is the same as with every
    candidate measured beforehand, as the order of the candidates does not
    depend on their size. Candidates that cannot fit even with a minimal box
    (e.g. a point of interest whose icon alone does not fit, a point label whose
    anchor is already covered or too close to a same text, or a line shorter
    than its padding) are left unmeasured until a step where they might fit.

    [min_size i c]: optional lower bound [(min_w, min_h)] on the measured
    [(width, height)] of [c], used to reject candidates that cannot fit before
    calling [measure]. Must never exceed the size returned by [measure].

    [order]: [sorted cands], computed by the caller (e.g. merged from orders
    kept per chunk); not checked, and kept by the chain (not copied).

    [one_band] (default: no): the labels with an icon are tried with those
    without, in the order of these, not in a band of their own before them: the
    high summits ({!Summits}) among the names of the places.

    [under] (a second pass, the points of interest, December 12, 2026): another
    chain of the same base, placed first. Step [k] of this chain begins with the
    boxes of step [k] of [under] in its grid, so its labels take the room the
    other left and never change it: [under]'s steps are exactly as without this
    chain. A label of this chain kept from step [k - 1] is tried at step [k] as
    usual (first in its band, or ahead of its class), but may then not fit (a
    label of [under] that moved or appeared took its room, a point of interest
    of another class tried before it, or, a house number, a point of interest of
    the band before): in this chain every label is tested. *)

val candidates : chain -> candidate array
(** The candidates of a chain, measured as far as tried (with [measure]). *)

val level : base:float -> float -> int
(** The step of a zoom: [floor ((zoom - base) / step)], at least 0. *)

val step_zoom : base:float -> int -> float
(** [base + k * step]: the zoom step [k] places at. *)

val advance : chain -> int -> continue:(unit -> bool) -> placed array option
(** [advance c k ~continue]: [P(k)], computing the steps up to [k] as long as
    [continue ()] holds (asked after every candidate tried, so that every call
    does some work, and before each step begun after one this call finished: a
    call past its deadline finishes at most one step); [None] when it stopped
    before. Steps computed are kept (a zoom back costs nothing) and the work
    resumes where it stopped. The placed labels keep their [boxes] (a chain
    [under] another needs them). With [under], also advances [under] to [k]. *)

val computed : chain -> int
(** Steps computed. *)

(** {1 Instances}

    A line label may be placed several times along its path, [repeat] pixels
    apart: each placement is an instance. The client keeps a label's fade from
    one placement to the next by its instance (December 15, 2026): the same
    label ({!same_label}) and the same {!instance}. *)

val instance : placed -> int
(** The arc length of the label's centre along its path ([s]) in centimetres,
    rounded (0 for a point label). The instances of a candidate at one step are
    at least [repeat] pixels apart (metres at any zoom): distinct. An instance
    kept from a step to the next keeps its arc length (in metres, up to rounding
    errors far below a centimetre), so its value; so does the same candidate
    placed at the same arc length from another set of candidates (its path is
    its chunk's). A new instance (the zoom changed the spacing) has another
    value. *)

val same_label : candidate -> candidate -> bool
(** The same OSM object, piece and class. *)

val label_hash : candidate -> int
(** A hash of what {!same_label} compares, non-negative, computed without
    allocation in integers of 31 bits (the client's, in WebAssembly). *)

(** {1 Laying a line label out} *)

type strip = {
  px : float;
  py : float;  (** Frame coordinates of the path point. *)
  nx : float;
  ny : float;
      (** Unit normal, screen orientation ([y] down), pointing to the text's
          bottom. *)
  u : float;  (** Position across the text, 0 (left edge) to 1 (right edge). *)
}

val ribbon :
  ?rotation:float * float ->
  ppu:float ->
  candidate ->
  placed ->
  step:float ->
  strip array
(** The text's image warped along the path: boundaries every [step] CSS pixels
    (and at both ends) across the text's width; the image's column [u] goes from
    [p - n h / 2] to [p + n h / 2]. Normals are averaged over the text's height,
    so that the ribbon turns smoothly at the path's vertices. Beyond the path's
    ends (after a zoom since placement), the path is extended straight. *)

(** {1 For tests} *)

val path_turns : float array -> float array -> (float * float) list
(** [(arc length, turn in degrees)] at each interior vertex of a path (any
    units). *)
