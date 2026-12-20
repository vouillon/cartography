(** Post-transform vertex cache: a FIFO simulation and Tom Forsyth's
    "Linear-Speed Vertex Cache Optimisation" (2006) reordering of an index
    buffer. A measurement tool ([osmq map-sizes --triangles]): the build does
    not reorder indices.

    Triangles are three vertex indices each, in \[0, nverts). Only the order of
    the triangles changes; each triangle keeps its vertices in the same order
    (its winding and first vertex). *)

val fifo_misses : cache:int -> nverts:int -> int array -> int
(** Vertices fetched (cache misses) drawing the triangles in order through a
    FIFO cache of [cache] entries, initially empty (a hit does not refresh an
    entry). ACMR = misses / triangles; the floor is the number of distinct
    vertices. *)

val forsyth : ?cache:int -> nverts:int -> int array -> int array
(** The triangles reordered by Forsyth's algorithm: the scores of the article
    (cache decay power 1.5, 0.75 for the last triangle's vertices, valence boost
    2 n{^ -1/2}), an LRU model of [cache] entries (default 32); the next
    triangle is the best among those of the vertices in the model, or the best
    remaining one when none is left. *)
