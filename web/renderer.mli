(** Draws a map pack with WebGL2: the batches of the pack in order, one draw call each.

    - Fills: indexed triangles ([fill_xy], [fill_idx]), one colour per batch.
    - Strokes: vertex pulling. [line_xy] is uploaded as a float texture (RG32F), and a
      batch is one non-instanced draw of 6 vertices per segment, with no vertex
      attribute: vertex [k] reads the endpoints of segment [first + k / 6] from the
      texture ([texelFetch]) and becomes corner [k mod 6] of a quad around it, in device
      pixels, half a width plus one pixel of margin on each side and past each end. The
      fragment shader keeps the pixels within half a width of the segment (a capsule),
      with one pixel of antialiasing. Consecutive capsules overlap into round joins and
      caps; the width is a uniform computed per batch from the zoom
      ({!Map_format.Map_pack.width_px}). Segments touching a break point are moved out of
      the clip volume. (A first version drew one instance of a 4-vertex strip per
      segment: in headless Chrome with SwiftShader, Monaco's lines took 9.9 s per frame
      that way, against 0.28 s with vertex pulling, at 400 x 300 pixels.)

    Antialiasing of fills: the canvas's MSAA. Colours are premultiplied. *)

type t

val create : Gl.ctx -> Map_format.Map_pack.t -> t

type stats = { draw_calls : int; triangles : int; segments : int }

val draw : t -> Camera.t -> stats
(** Clears and draws the whole pack at the camera's view, on a drawing buffer of
    [width * dpr] by [height * dpr] device pixels. *)

(** {1 Overlays}

    Dynamic polylines drawn on top of the map after its batches (a route, markers),
    with the same line program: each overlay is a points texture of fixed capacity,
    filled from a typed array ([texSubImage2D] of the rows used, from the array
    itself: no copy), and a list of batches of its points, drawn like segment batches
    (a break point, {!Map_format.Map_pack.break}, separates lines; a segment of length
    0 is a disc). The static path is unchanged. *)

type overlay
type overlay_batch = { first : int; count : int; colour : Map_format.Map_pack.colour; width_px : float }
(** Points [first .. first + count - 1]; [width_px] in CSS pixels. *)

val overlay : t -> capacity:int -> overlay
(** A new overlay, drawn after those created before. Allocates the texture once. *)

val set_overlay_points : t -> overlay -> Js_of_ocaml.Typed_array.float32Array Js_of_ocaml.Js.t -> points:int -> unit
(** Uploads the first [points] points (x, y interleaved, frame coordinates) of the
    array. @raise Invalid_argument above the capacity. *)

val set_overlay_batches : overlay -> overlay_batch list -> unit

val gl : t -> Gl.ctx

val set_kinds : t -> Map_format.Map_pack.kind list -> unit
(** Draws only the batches of these kinds (debugging; default: both). *)
