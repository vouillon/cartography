(** Joining lines that meet end to end: roads, paths, railways, waterways and
    coastlines split into several OSM ways become one polyline each, before the
    zoom tiers ({!Tiers}) simplify and cut them. The old renderer
    ([~/sources/osm]) did the same at display time: it chained the edges of a
    leaf, per category and layer, into strokes ([osm_display.ml], [find_paths]).

    {b What joins.} Two lines join at a node when:
    - both are complete ways (every node located: the node's coordinates are
      then the end vertex of both) that are not closed (a closed way's two ends
      are the same node: it is a loop already, and joins nothing);
    - the node is an {e end} of both (its first or last node: a line passing
      through a node is never cut there, and nothing joins at a node in the
      middle of a line);
    - they have the same {e key}: the style class ({!Style.classify}), the
      layering bucket ({!Layering.bucket}) and the layer, bridge and tunnel
      state of their tags ({!state}): so lines are never joined across a change
      of class, layer, bridge or tunnel, even when the renderer would draw both
      alike. The bucket holds the one-way bit ({!Layering}): one-way roads join
      one-way roads only.

    {b Junctions.} At a node where exactly two ends of a key meet, they join.
    Where three or more meet (a fork, a crossing of four ways ending there,
    duplicated ways), the ends are paired by straightest continuation ({!pair}):
    the pair whose directions out of the node are closest to opposite first,
    then the next among the ends left, and so on (ties broken by way id and
    end), so that a road continues straight through a junction and the side
    branch ends there; an odd end is left alone. Why pair rather than leave such
    nodes unjoined: a through road then stays one polyline across a fork, which
    is what simplification and the strokes' joins gain from, and the rule is
    local (one node at a time) and deterministic. Rendering does not depend on
    the pairing: every segment is a capsule, so a round join and two round caps
    draw the same pixels; only bridges (square ends, [Line_program] [butt])
    differ, where a join replaces two square ends.

    {b Chains.} Every line has at most one partner at each end, so the joined
    lines form paths and cycles ({!chains}). A chain is identified by its
    smallest way id. An open chain starts at the terminal way of smaller id,
    from its free end; a cycle (a ring of ways, e.g. a roundabout split in
    several ways) starts at its smallest way, in that way's direction, and comes
    back to its first vertex. Ways are reversed as needed, except one-way ones
    (M9, second round: the style draws arrows along them): a way mapped against
    its direction of travel ([oneway=-1]) is reversed when classified
    ({!classified}: its vertices, first and last node), so every one-way line
    runs in its direction of travel; at a node, a one-way key pairs only the
    last end of one way with the first end of another ({!pair} [~directed]); and
    a one-way open chain starts at its terminal whose first end is free (named,
    as any chain, by its smallest way), so that no member is ever reversed.

    {b Attributes.} A joined line keeps the class and bucket (equal for its
    ways) and gets the chain's id as its [osm_id]: the tier tables and chunks
    name a joined line by its smallest way (a run, below, by its own smallest
    way). The member ways are not lost: [render/line_chains] maps every way of a
    chain of two or more to its chain, position and direction, and the [ways]
    column of [render/lines] lists them in order (for picking and, later, names
    for labels, which the tier tables do not keep today).

    {b Runs.} A joined line is longer than its ways, and a chunk's box is the
    union of its features' boxes: in the last tier, long joined lines stretched
    the boxes of the street-level chunks, so that a view intersected more of
    them (averaged over views around the centres of Luxembourg and Paris: 1 to
    6% more bytes fetched than with unjoined ways at zoom 16.5, 5 to 9% at zoom
    17.5). So a tier may bound the joined lines ({!Tiers.tier}[.chain_px], 256
    pixels at zoom 16, 611 Mercator metres, in the last tier only; the coarse
    tiers keep whole chains, for simplification): a line is cut at its members'
    junctions into runs ({!runs}), never inside a way, so a run of several ways
    is within the bound (a run of one way may be larger, as without joining),
    the segments are unchanged, and each way is in exactly one run. Bridges
    (level above 0) are not cut, as their square ends would show, nor lines with
    a stroke beside them ({!Layering.beside}: a notch at a cut on a bend). A run
    is named by its smallest way (the chain's id when the run is the whole
    chain): the [osm_id] of a tier row of a line is always one of its ways,
    which [render/line_chains] maps to its chain. The chain's id thus names the
    whole chain in the coarse tiers but, in the last, only the run that holds
    that way; the members of a run are not stored, but {!runs} on the row of
    [render/lines] at the tier's bound gives them again (bridges whole). With
    the bound, street-level views fetch no more than with unjoined ways (3 to 9%
    fewer bytes over the same views), and the runs give back only part of the
    gain of joining (Luxembourg's last tier: 59.26 MB whole chains, 59.77 MB
    runs, 60.89 MB unjoined).

    {b In the engine} ({!materialize}): the ends of the lines (a row function,
    two rows per line), grouped by key and node (small groups: the ends at one
    node), give the links ({!pair}); the links, grouped by key, give the place
    of every joined way ({!chains}: an aggregate over the links of one key,
    compact integers, not the geometry); the lines, joined to their places and
    grouped by chain, are concatenated ({!concat}). Every step sorts its input
    totally, so the result does not depend on the number of domains or the
    memory budget. *)

open Engine

val track_id : int -> int
(** The id of the line of the track laid in a way that is also a road
    ({!Style.track_class}). *)

val low_tunnel_id : int -> int
(** The id of the line of a large road in a tunnel at the low zooms
    ({!Style.low_tunnel}). *)

val long_river_id : int -> int
(** The id of the line of a way of a long river ({!Build.long_river_class}). *)

(** {1 The pure core} *)

type end_ = {
  way : int;
  last : bool;  (** The way's last node (else its first). *)
  dx : float;
  dy : float;
      (** Direction out of the node along the way, to its nearest vertex with
          other coordinates (longitude difference scaled by the cosine of the
          latitude, latitude difference); [(0, 0)] when the way has no such
          vertex. *)
}

val pair : ?directed:bool -> end_ array -> (end_ * end_) list
(** The ends of one key meeting at one node, paired (see above). Two ends of the
    same way are never paired; with [~directed:true] (a one-way key), only a
    last end with a first end. Independent of the order of the array. *)

type place = { member : int; chain : int; seq : int; reversed : bool }
(** Way [member] is the [seq]-th of chain [chain], traversed backwards when
    [reversed]. *)

val chains : ?directed:bool -> (int * bool * int * bool) array -> place array
(** [chains links]: [(way, last, other, other_last)] joins the given end of
    [way] to the given end of [other]; each link may be given once or from both
    sides. The places of every way that has a link, sorted by way. Ways without
    link are alone (not listed). Independent of the order of the array. With
    [~directed:true] (links of {!pair} [~directed:true]: each joins a last end
    to a first end), an open chain starts at its terminal whose first end is
    free and no member is reversed. *)

val chains_with_cycles :
  ?directed:bool -> (int * bool * int * bool) array -> (place * bool) array
(** {!chains}, each place with whether its chain is a cycle. *)

val concat : (int array * int array * bool) list -> int array * int array
(** The vertices of a chain: its members' [(lons, lats, reversed)] in order,
    each reversed when said, the vertex shared with the previous member kept
    once.
    @raise Invalid_argument
      if a member does not start where the previous one ends. *)

val unit_m : float
(** Mercator metres per 1e-7 degree of longitude. *)

val runs :
  max_extent:float -> int array -> int array -> int array -> (int * int) list
(** [runs ~max_extent lons lats starts]: a joined line ([lons], [lats], its
    members starting at the vertices [starts], the first at 0, each ending where
    the next starts) cut at its members' junctions into runs of consecutive
    members, [(first, last)] (inclusive), in order: greedily from the first
    member, a run takes the next member while its box (in Mercator metres) stays
    within [max_extent] on both axes. A run of one member may be larger (a way
    is never cut). [infinity]: one run.
    @raise Invalid_argument on inconsistent arrays. *)

(** {1 Tags} *)

val state : Style.tags -> int
(** The layer, bridge and tunnel state: [layer] (an integer, else 0, clamped to
    [-100 .. 100]), [bridge] and [tunnel] present and not ["no"]. *)

(** {1 The queries} *)

(** The classified lines: {!Osm_geometry.Feature_tables.Lines} and
    {!Osm_geometry.Feature_tables.Coastlines} with a style class, and their key.
*)
module Line : sig
  val def : Table.def
  val osm_id : int E.t
  val cls : int E.t
  val bucket : int E.t
  val state : int E.t
  val lons : int list E.t
  val lats : int list E.t
  val first_node : int E.t
  val last_node : int E.t
  val complete : bool E.t
end

val classified : ?directed:bool -> Build.tables -> Q.t
(** Bound to {!Line}. One-way roads mapped against their direction of travel are
    reversed. *)

val oriented :
  string ->
  int E.t ->
  string list E.t ->
  string list E.t ->
  int list E.t ->
  int list E.t
(** [oriented name cls keys values l]: the list [l] (a way's longitudes or
    latitudes) reversed when the way of class [cls] and tags [keys], [values] is
    one-way against its direction ({!Layering.oneway} [= -1]). *)

(** [render/line_chains]: the place of every way of a chain of two or more. *)
module Place : sig
  val def : Table.def
  val way : int E.t
  val chain : int E.t

  val seq : int E.t
  (** From 0. *)

  val reversed : bool E.t

  val cycle : bool E.t
  (** The chain is a cycle. *)
end

val places : Q.t -> Q.t
(** [places lines] ([lines] bound to {!Line}), bound to {!Place}, unique on
    [way]. *)

(** [render/lines]: one row per chain (a joined line, or a line alone). *)
module Joined : sig
  val def : Table.def

  val osm_id : int E.t
  (** The chain: its smallest way. *)

  val cls : int E.t
  val bucket : int E.t
  val lons : int list E.t
  val lats : int list E.t

  val ways : int list E.t
  (** The member ways, in order. *)

  val starts : int list E.t
  (** The first vertex of each member (the last vertex of the previous one,
      shared). *)

  val min_lon : int E.t
  val min_lat : int E.t
  val max_lon : int E.t
  val max_lat : int E.t
  val hilbert : int E.t
end

type stats = {
  lines : int;  (** Classified lines. *)
  joined : int;  (** Lines in chains of two or more. *)
  chains : int;  (** Chains of two or more. *)
  cycles : int;  (** Of which cycles. *)
  rows : int;  (** Rows of [render/lines]: [lines - joined + chains]. *)
}

val materialize :
  ?sort:bool -> ?directed:bool -> Db.t -> Build.tables -> Table.t * stats
(** Writes [render/line_chains] ({!places}, sorted by [way]) and [render/lines]
    (bound to {!Joined}, sorted by [hilbert], [osm_id] when [sort] is true, the
    default), and returns the latter. With [~directed:false] (default [true]),
    the key has no one-way bit (the bucket is the level: one-way and two-way
    ways join, in any direction) and the tables are
    [render/line_chains_undirected] and [render/lines_undirected]: the coarse
    tiers', which draw no arrows. *)

val materialize_both :
  ?drop_intermediate:bool ->
  ?coarse_keep:(int -> bool) ->
  Db.t ->
  Build.tables ->
  (Table.t * stats) * (Table.t * stats)
(** Materialises both directed ([render/lines]) and undirected
    ([render/lines_undirected]) joined line tables from a single classification
    pass over [geometry/lines] and [geometry/coastlines]. When
    [drop_intermediate] is true, skips the redundant Hilbert sorts of
    [render/lines] and [render/lines_undirected], skips writing
    [render/line_chains_undirected], and (when [coarse_keep] is given) restricts
    [render/lines_undirected] to classes used by undirected tiers. *)

val split_routes :
  (int -> int) -> int array -> (int * int) list -> (int * int) list
(** Split inclusive member runs at changes of marked-route membership, keeping
    the existing cuts and the order of the joined ways. *)
