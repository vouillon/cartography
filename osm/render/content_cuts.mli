(** Where a sequence of rows is cut into chunks, so that two builds of a map
    from slightly different data cut alike: a client fetches only the chunks
    whose bytes it does not have (web/README.md, "Offline"), and with chunks
    filled to a size one after the other, a row added moves every later cut.

    {b The rule.} A chunk begins where the previous one ends. Rows are added to
    it until the next one would take it over [high] bytes, and it is then cut
    before one of its rows (or the next): of those before which it holds at
    least [low] bytes, the one of least hash ({!row_hash}), the first of equals.
    The rows after the cut begin the next chunk. When there is none (the next
    row is a very large one), it is cut before the next row. So a chunk holds at
    most [high] bytes unless it is a single row, and at least [low] unless it is
    the last, or the next row is large or a jump away ({!jump_coords}): a jump
    always cuts, wherever the chunk is.

    A cut depends only on the rows between the previous cut and [high] bytes
    further. After a row that changed, the next cut is the same one unless the
    change is at the row of least hash or moved it across an end of the window
    [low, high], and once a cut is the same, all the later ones are.
    bench/m10-france.md, "Chunks shared between two builds", has the
    measurements. *)

val row_hash : osm_type:int -> id:int -> piece:int -> int
(** The hash of a row's identity: OSM type (a code from 0 to 3), id and piece
    number; not its place in the table nor its coordinates, which other edits
    change. Part of what decides a map's chunks: to change it is to have every
    client fetch every chunk again. *)

val jump_coords :
  margin:float ->
  float ->
  float ->
  float ->
  float ->
  float ->
  float ->
  float ->
  float ->
  bool
(** [Chunk_build.jump] on the coordinates of the two boxes. *)

val low_of : int -> int
(** The least size of the window for chunks of about a size: 0.75 of it. *)

val high_of : int -> int
(** The largest: 1.2 of it. *)

type t

val create :
  ?margin:float ->
  ?max_points:int ->
  low:int ->
  high:int ->
  (rows:int -> jump:bool -> float array -> unit) ->
  t
(** [create ~low ~high cut]: [cut ~rows ~jump box] is called for each chunk, in
    order, as soon as its end is known: its number of rows, whether it ends
    before a jump, the union of its rows' boxes. A box is min x, min y, max x,
    max y; this one is only valid during the call. [margin]: that of the jumps
    (none: no cut at a jump). [max_points]: a chunk of several rows has no more
    points (default: no limit).
    @raise Invalid_argument if [low < 0] or [high < low]. *)

val add :
  t ->
  ?near:float array ->
  ?box:float array ->
  size:int ->
  points:int ->
  hash:int ->
  unit ->
  unit
(** The next row. Its [box] is needed with [margin], and for that of [cut]
    (copied: the array can be used again). [near] (default [box]): the box a
    jump is judged on, when the row is itself a run of rows. At most the rows of
    a chunk of [high] bytes are held. *)

val finish : t -> unit
(** No more rows: the rest is the last chunk. *)
