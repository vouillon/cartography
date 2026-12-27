open Map_format

(** 3D elevated bridges and valley viaducts rendered in the tilted view's raised
    pass: abutment-to-abutment decks with road styling, solid concrete
    girders/undersides, and slender tapered piers down to the terrain. *)

type span = {
  cls : int;
  bucket : int;
  level : int;
  pt_first : int;
  pt_count : int;
  pts : float array;
      (** Interleaved frame coordinates [x0; y0; x1; y1; ...]. *)
  length : float;  (** Mercator length along the polyline. *)
  min_x : float;
  min_y : float;
  max_x : float;
  max_y : float;
}

type style = {
  width_merc : float;
      (** Road width in Mercator frame units at the current zoom. *)
  inline : Map_format.Map_pack.colour;
  casing : Map_format.Map_pack.colour;
  is_rail : bool;
}

type t

val from_zoom : float
(** Minimum zoom at which bridges are lifted into 3D in tilted views. *)

val create : Gl.ctx -> Map_format.Map_pack.frame -> t

val extract :
  cls:int ->
  bucket:int ->
  level:int ->
  origin_x:float ->
  origin_y:float ->
  read:(int -> float) ->
  first:int ->
  count:int ->
  span list
(** Extracts whole bridge polylines (split on NaN break markers) from a chunk
    group's point range into frame coordinates. *)

val prepare :
  ?fast:bool ->
  t ->
  Camera.t ->
  theme:Map_theme.t ->
  h0:float ->
  ground:(float -> float -> float) ->
  ground_stamp:int ->
  style:(cls:int -> bucket:int -> style option) ->
  routes:(chunk:int -> span -> (Map_format.Map_pack.colour * float) list) ->
  routes_shown:int ->
  chunks:(int * span list) list ->
  unit
(** Evaluates visible bridge spans and updates the 3D viaduct mesh cache when
    chunks, ground heights, zoom, or theme change. Only genuine valley/gorge
    viaducts (and any sibling spans sharing a skipped chunk group) are lifted;
    flat urban and river bridges stay on the ground layer. [routes]: the marked
    routes along a span, their colours and widths (frame units), drawn on the
    deck; [routes_shown] tells which are shown. With [fast], a build less than
    220 ms after another is put off ({!stale}). *)

val stale : t -> bool
(** Whether the last {!prepare} put a build off: another frame must be asked
    for, even if nothing moves any more. *)

val draw_3d :
  ?fast:bool ->
  t ->
  Camera.t ->
  tilt:Perspective.t ->
  theme:Map_theme.t ->
  h0:float ->
  ground:(float -> float -> float) ->
  ground_stamp:int ->
  style:(cls:int -> bucket:int -> style option) ->
  routes:(chunk:int -> span -> (Map_format.Map_pack.colour * float) list) ->
  routes_shown:int ->
  chunks:(int * span list) list ->
  int * int
(** Draws 3D viaduct decks and piers for the visible chunks (calling {!prepare}
    if needed). Returns [(draw_calls, triangles)]. *)

val skip_ground_ranges : t -> chunk:int -> key:int -> (int * int) list
(** Sorted [(pt_first, pt_count)] point ranges within chunk [chunk]'s road/rail
    group [key] that are lifted into 3D and should be omitted from the ground
    picture pass. Empty when no span in that group is lifted. *)

val skip_ground_deck :
  t -> min_x:float -> min_y:float -> max_x:float -> max_y:float -> bool
(** True if a [bridge_deck] polygon (or group) bounding box intersects a lifted
    3D viaduct centerline and should be skipped on the ground. *)

val ground_version : t -> int
(** Monotonic counter incremented only when the set of ground-skipped viaduct
    groups changes, so ground pictures redraw cleanly when viaducts appear. *)

val version : t -> int
(** Monotonic counter incremented whenever the 3D bridge geometry rebuilds, but
    for a build without any bridge after another. *)

val deck_height_at :
  t -> x:float -> y:float -> tx:float -> ty:float -> float option
(** If frame point [(x, y)] with unit road tangent [(tx, ty)] lies on a lifted
    3D bridge deck, returns [Some h_abs] (exact elevation in metres above sea
    level slightly above the deck surface) so road labels and shields sit on the
    bridge rather than the valley floor below. *)
