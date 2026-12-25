(** The chunks of the routing cell pack (format 8 or 7, {!Route_pack}) with
    their coding undone, as {!Chunk_unpack} does those of the map: kind
    {!Chunk_unpack.Routing}. One kind for the four chunks, which the first byte
    tells apart ([ck_kind] of the manifest): a chunk's number does not say what
    it is, and only the pages of the index do.

    The values are also made to stay the same when something else changes. A new
    vertex shifts the ranks after it, a new arc the numbers of those after:

    - the arcs of a cell or a piece, all those of its contraction hierarchy, are
      given by the few that are not implied: when a vertex goes, its upper
      neighbours are joined, so a vertex has those of the vertices below it of
      which it is the first;
    - the arc of an edge is its lower end and its place among the arcs of that
      end, not its number;
    - the ids of the edges, which are not in order, are given sorted: what is
      new between two of them shows once;
    - what jumps from one to the next (the lower end of an edge, the middle
      vertex of an arc) is told from the nearest of the last 8 ({e near}): there
      is mostly nothing new between the two;
    - in a metric of a piece, what goes down is told from what goes up: the same
      thing where nothing is one-way.

    Nothing but the chunk is needed to unpack it nor to pack it again.

    {v
    kind         u8       0 geometry, 1 piece, 2 metric of a piece, 3 cell; 5 piece,
                          7 cell, with arcs moved by turn restrictions

    Geometry
      head       4 uleb   chunk, edges, points, quantum
      box        4 zigzag
      mask       uleb     its length, then its bytes
      ids        uleb     sorted, each from the one before
      places     uleb     per edge, of its id among them: j, near the j-th last place
      places     zigzag   per edge: from that one
      e_len, shape_counts, pt_anchors, pt_deltas     uleb

    Piece, cell
      head       uleb     4 or 6
      profiles   uleb     their number, then per profile the length of its name and it
      arcs       uleb     their number
      rank (of a piece's vertices), or boundary (of a cell)     uleb, the gaps
      inner      uleb     per vertex: its arcs not implied, to vertices of the chunk
      outer      uleb     per vertex: to the others
      heads      uleb     of the inner ones: from the one before, or the vertex, less one
      heads      uleb     of the outer ones: from the one before, or the first outer vertex
      edges      uleb     0: a loop; 1 + j: near the j-th last lower end
      ends       zigzag   per edge not a loop, from that one
      places     uleb     of its arc among those of its lower end
      e_loop, e_flags, e_w of each profile     uleb
      moved      uleb     5 and 7: the number of directions, m_dir, m_count, the
                          number of arcs, m_ends (routing-rs/cch/src/cells.rs)

    Metric of a piece
      head       3 uleb   piece, metric, arcs
      w_up       uleb
      w_down     zigzag   from w_up
      how_up     uleb     0: none; 1: an edge; 2 + j: a vertex, near the j-th last
      values     uleb     the edge, or zigzag from that vertex
      how_down   uleb     0: as up; else 1 + the same
      values     uleb
    v} *)

val unpack : string -> string
(** @raise Container.Format_error
      also on what the browser's 31-bit integers could not hold, and on arcs
      that are not those of a contraction hierarchy.
    @raise Bp32.Format_error *)

val repack : string -> string
(** @raise Container.Format_error
    @raise Bp32.Format_error
    @raise Invalid_argument
      on values that their coding does not take ({!Chunk_unpack.repack} makes
      them all {!Container.Format_error}). *)
