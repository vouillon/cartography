(** A prototype: the map tilted, over the relief of the ground. Its pictures
    seen from above are laid on a mesh; the buildings and the names are then
    drawn over it ({!Perspective}). *)

type t

val create : Gl.ctx -> t option

val abandon : t -> unit
(** Forgets the picture being drawn, if any: something else is drawn meanwhile.
*)

val moving : t -> bool
(** [true] while the camera has moved within the last 120 ms. *)

type views = {
  pictures : Camera.t array;
  middle_box : float * float * float;
  afar_box : float * float * float;
}
(** Views from above, 3 to 5: around the centre; twice as wide at half the
    resolution; four times from the zoom below; and further ones for the
    horizon. The boxes, of the second and of the third: half the sizes and how
    far the centre is up, CSS pixels. *)

val views : Camera.t -> below:float -> views
(** [below]: how far under the centre the ground may be, CSS pixels. *)

val perspective :
  t ->
  Camera.t ->
  views ->
  h0:float ->
  px_per_metre:float ->
  float * float * float ->
  Perspective.t
(** For things placed in the box of a view. *)

val cover : t -> views -> (float * float * float) array
(** From the clip space of the second view to those of the first two pictures as
    drawn, two rows each: they are seen up to 0.90 (none from 0.98), the next
    ones further. *)

val covers : (float * float * float) array -> views -> float -> float -> bool
(** With {!cover}: whether a point of the frame is seen in one of them. *)

type contents = { chunks : int list; tiles : Relief.shown list }

val update :
  t ->
  Camera.t ->
  views ->
  version:int ->
  chunk_stamp:(int -> int) ->
  tree_stamp:int ->
  contents:(int -> Camera.t -> contents) ->
  h0:float ->
  exaggeration:(int -> float) ->
  ready:(int -> bool) ->
  stamp:(int -> int) ->
  heights:(int -> Camera.t -> unit) ->
  slopes:(int -> Camera.t -> bool) ->
  kinds:
    (int ->
    fbo:Js_of_ocaml.WebGL.framebuffer Js_of_ocaml.Js.t ->
    size:int * int ->
    Camera.t ->
    bool) ->
  picture:
    (int ->
    ?sides:Chunk_renderer.sides ->
    ?fbo:Js_of_ocaml.WebGL.framebuffer Js_of_ocaml.Js.t ->
    ?size:int * int ->
    Camera.t ->
    float) ->
  start_picture:
    (int ->
    ?sides:Chunk_renderer.sides ->
    fbo:Js_of_ocaml.WebGL.framebuffer Js_of_ocaml.Js.t ->
    size:int * int ->
    Camera.t ->
    float * (unit -> bool option) option) ->
  bool
(** [contents]: what there is now for a picture in such a view; it is drawn
    again for something new, or for another [version]. [exaggeration]: the slope
    exaggeration used by [slopes] for picture [i]. Draws again some of the
    pictures whose heights are [ready], on the canvas or offscreen for distant
    ones, with their heights above [h0] from the third; [stamp]: another number
    when [heights] would draw something else at the same place. [slopes] draws
    {!Relief.draw} its [slopes], or returns [false]. [kinds] draws what the
    ground is made of ({!Chunk_renderer.Kinds}), or returns [false]; [picture]
    returns the interval of its contour lines, for {!draw} to draw them on the
    steep sides; whether others are still of another view or version. *)

val draw :
  ?fine:bool ->
  ?steep:bool ->
  ?elev_range:float * float ->
  t ->
  Camera.t ->
  views ->
  Perspective.t ->
  h0:float ->
  px_per_metre:float ->
  contrast:float ->
  dark:bool ->
  background:Map_format.Map_pack.colour ->
  haze:float * float * float ->
  unit
(** The ground, with the light of {!Relief}, of this [contrast]. The
    perspective: of [afar]. What is not drawn yet has the colour of the
    [background], under the haze. When [fine] is true (default), uses the finer
    [128x128] clipmap mesh; when false, uses [96x96] to save vertex work under
    dense 3D buildings. [elev_range] gives conservative [(min_m, max_m)] DEM
    bounds for block frustum culling (default [(-500., 9000.)]); passing
    [(0., 0.)] selects a coarse [32x32] flat-plane mesh. *)
