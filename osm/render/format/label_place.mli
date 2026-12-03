(** Label placement (M9): which labels to draw and where, for a zoom. Pure code, shared by
    the browser client and the native tests (the client runs exactly this).

    {b Space.} Placement works in {e world pixels} at the zoom given: frame coordinates
    (Mercator metres) times [ppu] (CSS pixels per metre), [y] downwards. It does not
    depend on the view centre: panning moves every label alike, so the client places
    again only when the zoom or the set of candidates changes, never while panning,
    and labels never flicker under a pan.

    {b Order.} Candidates are taken by decreasing priority, then increasing OSM type,
    id and piece ({!Map_format.Map_labels.compare_label}): the result depends on the set
    of candidates, not on their order in the array (so not on the order chunks arrived
    in).

    {b Point labels} are centred on their anchor; placed when their box (the text's,
    plus padding) meets no box placed before.

    {b Line labels} follow their path: the text is centred at the middle of the path
    and, on a path longer than twice the class's [repeat] spacing, also at the middle
    plus and minus multiples of it (tried nearest the middle first). A position is
    taken when the text fits on the path, the path under it does not turn by more than
    [max_angle] within any stretch as long as the text is high (nor by more than twice
    that over the whole text), its boxes (squares of the text's height along the
    path) meet no box placed before, and no label of the same class and text is placed
    within [repeat] pixels. The text reads left to right: when the path runs leftwards
    under it, it is laid along the path backwards.

    {b Collisions} are tested on a grid of 64-pixel cells. *)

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
  repeat : float;  (** CSS pixels; 0: no repeat, no distance between same texts. *)
  max_angle : float;  (** Degrees. *)
  xs : float array;  (** Frame coordinates: the anchor, or the path. *)
  ys : float array;
}

type placed = {
  cand : int;  (** Index into the array of candidates. *)
  x : float;
  y : float;  (** Frame coordinates of the text's centre. *)
  s : float;  (** Line labels: arc length of the centre along the path, metres. *)
  reversed : bool;  (** Line labels: laid along the path backwards. *)
  boxes : (float * float * float * float) list;
      (** The boxes it occupies, world pixels: [x0, y0, x1, y1]. *)
}

val place : ppu:float -> candidate array -> placed array
(** In placement order. *)

val compare_candidates : candidate -> candidate -> int

(** {1 Laying a line label out} *)

type strip = {
  px : float;
  py : float;  (** Frame coordinates of the path point. *)
  nx : float;
  ny : float;  (** Unit normal, screen orientation ([y] down), pointing to the text's bottom. *)
  u : float;  (** Position across the text, 0 (left edge) to 1 (right edge). *)
}

val ribbon : ppu:float -> candidate -> placed -> step:float -> strip array
(** The text's image warped along the path: boundaries every [step] CSS pixels (and at
    both ends) across the text's width; the image's column [u] goes from [p - n h / 2]
    to [p + n h / 2]. Normals are averaged over the text's height, so that the ribbon
    turns smoothly at the path's vertices. Beyond the path's ends (after a zoom since
    placement), the path is extended straight. *)

(** {1 For tests} *)

val path_turns : float array -> float array -> (float * float) list
(** [(arc length, turn in degrees)] at each interior vertex of a path (any units). *)
