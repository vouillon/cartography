(** Geometry data model: struct-of-arrays views and append-only builders.

    Coordinates are fixed-point integers in units of 10{^ -7} degree (the OSM
    convention): [x] is the longitude, [y] the latitude, so
    [|x| <= 1_800_000_000] and [|y| <= 900_000_000]. They are stored as [int32]
    in off-heap buffers ({!Engine_buffer.int32s}) and read as native OCaml ints
    for arithmetic. The [y] axis points north, so "counter-clockwise" (CCW)
    means counter-clockwise on a map with north up.

    A geometry is a pair of coordinate buffers plus offset arrays: offsets of
    rings (or line parts) into the vertices, and offsets of polygons into the
    rings. This is the layout of an engine list column, so an aggregate UDF can
    hand out a group's column slices ([Bigarray.Array1.sub], no copy) and call
    the algorithms directly.

    Rings are always stored {e without} a repeated closing vertex: a ring of [n]
    vertices has the [n] edges [(v{_i}, v{_(i+1) mod n})]. *)

type int32s = Engine_buffer.int32s

(** A sequence of vertices. *)
module Coords : sig
  type t = private { xs : int32s; ys : int32s }
  (** Vertex [i] is [(xs.{i}, ys.{i})]. Both buffers have the same length. *)

  val make : int32s -> int32s -> t
  (** @raise Invalid_argument if the lengths differ. *)

  val empty : t
  val length : t -> int
  val x : t -> int -> int
  val y : t -> int -> int

  val sub : t -> pos:int -> len:int -> t
  (** Vertices [pos .. pos + len - 1], sharing the buffers (no copy). *)

  val of_arrays : int array -> int array -> t
  (** Copies into fresh buffers.
      @raise Invalid_argument
        if the lengths differ or a value does not fit in 32 bits. *)

  val of_list : (int * int) list -> t
  val to_list : t -> (int * int) list
  val to_arrays : t -> int array * int array
end

(** A polygon: an outer ring followed by zero or more holes. *)
module Polygon : sig
  type t = { coords : Coords.t; rings : int array }
  (** [rings] has length [num_rings + 1] and is non-decreasing, with
      [rings.(0) = 0] and [rings.(num_rings) = Coords.length coords]. Ring [k]
      is vertices [rings.(k) .. rings.(k+1) - 1]. Ring 0 is the outer ring.
      Orientation is not enforced by the type; {!Ring_assembly} produces CCW
      outer rings and CW holes. *)

  val num_rings : t -> int
  val num_vertices : t -> int

  val ring : t -> int -> Coords.t
  (** No copy. *)

  val of_rings : Coords.t list -> t
  (** Copies. The first ring is the outer ring. *)

  val of_lists : (int * int) list list -> t
  val to_lists : t -> (int * int) list list
end

(** Several polygons sharing one vertex buffer. *)
module Multi_polygon : sig
  type t = { coords : Coords.t; rings : int array; polygons : int array }
  (** [rings] as in {!Polygon.t} (offsets into the vertices, over all polygons);
      [polygons] has length [num_polygons + 1] and gives offsets into the rings:
      polygon [p] owns rings [polygons.(p) .. polygons.(p+1) - 1], the first of
      them being its outer ring. *)

  val empty : t
  val num_polygons : t -> int

  val polygon : t -> int -> Polygon.t
  (** Shares the vertex buffers; allocates the (small) rebased ring offsets. *)

  val to_lists : t -> (int * int) list list list
end

(** Several lines sharing one vertex buffer (also: the output of line clipping).
*)
module Multi_line : sig
  type t = { coords : Coords.t; parts : int array }
  (** [parts] has length [num_parts + 1]; part [k] is vertices
      [parts.(k) .. parts.(k+1) - 1]. *)

  val num_parts : t -> int
  val part : t -> int -> Coords.t
  val to_lists : t -> (int * int) list list
end

(** Growable int arrays, used for index outputs (triangles, kept vertices) and
    internally by {!Builder}. Amortised O(1) append, no allocation per element.
*)
module Ints : sig
  type t

  val create : ?capacity:int -> unit -> t
  val length : t -> int
  val get : t -> int -> int
  val set : t -> int -> int -> unit
  val add : t -> int -> unit
  val clear : t -> unit

  val truncate : t -> int -> unit
  (** [truncate v n] keeps the first [n] elements. *)

  val to_array : t -> int array
  val to_list : t -> int list

  val to_int32s : t -> int32s
  (** For direct upload (e.g. a WebGL index buffer).
      @raise Invalid_argument if a value does not fit in 32 bits. *)

  val unsafe_ensure : t -> int -> int array
  (** Ensure room for [n] more elements and return the backing array. *)

  val unsafe_set_len : t -> int -> unit
  (** Set the length directly after writing into the backing array. *)
end

(** Append-only builder for vertices grouped into parts (rings or line parts),
    and parts grouped into polygons. *)
module Builder : sig
  type t

  val create : unit -> t
  val clear : t -> unit

  val add : t -> int -> int -> unit
  (** Appends a vertex to the current part. *)

  val part_length : t -> int
  (** Number of vertices in the current (unfinished) part. *)

  val last_x : t -> int

  val last_y : t -> int
  (** The last vertex of the current part.
      @raise Invalid_argument if the part is empty. *)

  val end_part : t -> unit
  (** Finishes the current part. An empty part is ignored. *)

  val discard_part : t -> unit
  (** Drops the vertices of the current part. *)

  val end_polygon : t -> unit
  (** Groups the parts finished since the previous [end_polygon] into a polygon.
      A polygon with no part is ignored. *)

  val num_parts : t -> int
  val num_polygons : t -> int

  val multi_polygon : t -> Multi_polygon.t
  (** Copies the contents out. Parts finished after the last [end_polygon] are
      not included. *)

  val multi_line : t -> Multi_line.t
  (** Copies the finished parts out, ignoring polygon grouping. *)

  val multi_polygon_arrays :
    t -> int array * int array * int array * int array
  (** [(xs, ys, rings, polygons)] copied directly into OCaml int arrays,
      without allocating off-heap Bigarrays. *)

  val multi_line_arrays : t -> int array * int array * int array
  (** [(xs, ys, parts)] copied directly into OCaml int arrays, without
      allocating off-heap Bigarrays. *)

  val unsafe_xs : t -> Ints.t
  val unsafe_ys : t -> Ints.t
end
