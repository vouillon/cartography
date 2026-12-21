(** The curves of the lines drawn, for the paths of their labels.

    The same interpolation as the geometry decoder's
    ([tricodec-rs/src/smooth.rs]: keep them in step), which rounds the gentle
    bends of roads, railways and rivers in the full-detail tier by up to 1.1 m,
    30 pixels at z22. *)

val path : float array -> float array -> float array * float array * int array
(** [path xs ys]: the polyline (Mercator metres) with its gentle bends
    interpolated by centripetal Catmull-Rom curves, each segment cut into at
    most four. Every original vertex is kept, at the indices returned ([[||]] if
    the line is unchanged); sharp corners stay. *)
