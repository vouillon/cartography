(** Label placement (M9): which labels to draw and where, for a zoom. Pure code,
    shared by the browser client and the native tests (the client runs exactly
    this).

    {b Space.} Placement works in {e world pixels} at the zoom given: frame
    coordinates (Mercator metres) times [ppu] (CSS pixels per metre), [y]
    downwards. It does not depend on the view centre: panning moves every label
    alike, so the client places again only when the zoom or the set of
    candidates changes, never while panning, and labels never flicker under a
    pan.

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
  line : bool;
  width : float;  (** Of the text's image, CSS pixels. *)
  height : float;
  padding : float;
  repeat : float;
      (** CSS pixels; 0: no repeat, no distance between same texts. *)
  max_angle : float;  (** Degrees. *)
  icon : float;
      (** The side of its icon, CSS pixels; 0: none. A point label with an icon
          (a point of interest) has the icon centred on its anchor and its text,
          if any ([text] may be [""]), on the icon's right ({!icon_gap} between
          them), both centred vertically; its one box spans both, plus padding.
      *)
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
  boxes : (float * float * float * float) list;
      (** The boxes it occupies, world pixels: [x0, y0, x1, y1]. *)
}

val place : ppu:float -> candidate array -> placed array
(** In placement order. *)

val compare_candidates : candidate -> candidate -> int

val sorted : candidate array -> int array
(** The indices of the candidates in the order they are taken: by
    {!compare_candidates}, ties (equal candidates) by index. *)

val icon_gap : float
(** 1: CSS pixels between an icon and its text. *)

val icon_box : candidate -> float -> float -> float * float * float * float
(** [icon_box c x y]: the box of a label with an icon at the world pixel
    [(x, y)]. *)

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
  ?measure:(int -> candidate -> candidate) ->
  ?min_size:(int -> candidate -> float * float) ->
  ?order:int array ->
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

    [under] (a second pass, the points of interest, December 12, 2026): another
    chain of the same base, placed first. Step [k] of this chain begins with the
    boxes of step [k] of [under] in its grid, so its labels take the room the
    other left and never change it: [under]'s steps are exactly as without this
    chain, unless {!hold} links them. A label of this chain kept from step
    [k - 1] is tried at step [k] as usual (first in its band, or ahead of its
    class), but may then not fit (a label of [under] that moved or appeared took
    its room, a point of interest of another class tried before it, or, a house
    number, a point of interest of the band before): in this chain every label
    is tested. *)

val hold : chain -> by:chain -> against:(int -> bool) -> unit
(** [hold c ~by ~against] (December 17, 2026): at each step [k] of zoom at least
    {!hold_zoom}, the line labels of [c] of the classes [against] accepts avoid
    the boxes of the landmarks of [by] (points of interest of priority at least
    {!landmark_priority}) placed at step [k - 1] (at their places there, at the
    scale of step [k]); [by] is advanced to [k - 1] first. For a chain [by]
    placed under [c] ([by = chain ~under:c]) and the classes of roads: a
    landmark shown is no longer pushed out by a street's name appearing or
    moving on it while zooming in (a road has other places along its path, or
    its name waits; a river's name, the labels of places and areas keep their
    precedence). From that zoom, step [k] of [c] depends on step [k - 1] of
    [by]. *)

val road_class : Map_labels.style array -> int -> bool
(** The classes of roads (named [road_...]: [Label_style]'s), what {!hold} holds
    against in the client. *)

val landmark_priority : int
(** 795,000: in [Poi_style]'s group 1, the named points of its first six
    categories (rail stations to castles) and the larger sites of the others
    (with the size term: a theatre from about 2,800 m{^ 2}); group 2 is below
    706,500 (checked by [test_chunks]). Measured in 18 views of central Paris at
    zooms 14 to 19 with the browser's widths of the texts (December 17, 2026):
    the points from 750,000 holding from the chain's least zoom, street names
    36% fewer at zoom 15, 19% at 16; these, from {!hold_zoom}, none and 4%. *)

val hold_zoom : float
(** 15.75: the least zoom of a step where landmarks hold their room. From the
    least zoom of the chain the landmarks placed early, with room to spare, kept
    it from the street names of every zoom above (25% fewer at zoom 15). Only a
    landmark placed at the step below is held: the Opéra Garnier, which no step
    below 17.5 has room for in the browser, is not brought earlier. *)

val hold_landmarks : bool ref
(** For tests: [false] makes {!hold} hold nothing (as before December 17, 2026).
*)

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

val ribbon : ppu:float -> candidate -> placed -> step:float -> strip array
(** The text's image warped along the path: boundaries every [step] CSS pixels
    (and at both ends) across the text's width; the image's column [u] goes from
    [p - n h / 2] to [p + n h / 2]. Normals are averaged over the text's height,
    so that the ribbon turns smoothly at the path's vertices. Beyond the path's
    ends (after a zoom since placement), the path is extended straight. *)

(** {1 For tests} *)

val path_turns : float array -> float array -> (float * float) list
(** [(arc length, turn in degrees)] at each interior vertex of a path (any
    units). *)
