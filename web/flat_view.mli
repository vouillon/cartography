(** The map seen from above. *)

val draw :
  ?budget:float ->
  ?shows_relief:bool ->
  ?relief:Relief.t ->
  ?labels:Label_layer.t ->
  motion:Motion.t ->
  Chunk_renderer.t ->
  Chunk_loader.t ->
  Camera.t ->
  Renderer.stats * (unit -> bool)
(** Asks for the chunks of the view and draws those there. The function is for
    after the commands are flushed: while the map moves, it prepares the relief
    and the labels of the next frame, and tells whether this needs another one.
    [budget]: the milliseconds that a frame gives to the chunks received (see
    {!Chunk_loader}). [shows_relief] (default [true]): [false] hides [relief].
*)
