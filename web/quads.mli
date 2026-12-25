(** The indices of the quads of the segments, that the vertex shaders of the
    lines and of the walls make from [gl_VertexID]: the two triangles of the
    segment [i] have the ids [6 i] to [6 i + 5], of which [6 i + 3] and
    [6 i + 4] are the corners [6 i + 2] and [6 i + 1] again. With the indices, a
    GPU runs the vertex shader four times for a segment rather than six, for the
    same triangles in the same order. *)

type t

val create : Gl.ctx -> t

val bind : t -> unit
(** To the vertex array bound. *)

val draw : t -> int -> unit
(** The first [n] segments. The buffer must be bound. *)
