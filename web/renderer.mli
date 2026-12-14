(** Draws a map pack with WebGL2: the batches of the pack in order, one draw
    call each.

    - Fills: indexed triangles ([fill_xy], [fill_idx]), one colour per batch.
    - Strokes: {!Line_program}, from [line_xy] uploaded as a float texture
      (RG32F); the width is a uniform computed per batch from the zoom
      ({!Map_format.Map_pack.width_px}). (A first version drew one instance of a
      4-vertex strip per segment: in headless Chrome with SwiftShader, Monaco's
      lines took 9.9 s per frame that way, against 0.28 s with vertex pulling,
      at 400 x 300 pixels.)

    Antialiasing of fills: the canvas's MSAA. Colours are premultiplied. *)

type t

val create : Gl.ctx -> Map_format.Map_pack.t -> t

type stats = { draw_calls : int; triangles : int; segments : int }

val draw : t -> Camera.t -> stats
(** Clears and draws the whole pack at the camera's view, on a drawing buffer of
    [width * dpr] by [height * dpr] device pixels. *)

val overlays : t -> Overlay.t
(** Drawn on top of the map's batches. *)

val gl : t -> Gl.ctx

val set_kinds : t -> Map_format.Map_pack.kind list -> unit
(** Draws only the batches of these kinds (debugging; default: both). *)
