(** The routing runtime (Rust, [routing-rs/cch], compiled to wasm32) seen from
    OCaml.

    The module is instantiated through the JavaScript [WebAssembly] API (the
    same code under wasm_of_ocaml and js_of_ocaml); its exports are called
    through [Js.Unsafe]. The routing pack is copied once into the module's
    memory ([rt_alloc], then [rt_open], which takes it); the result record and
    the polyline arena are then read through typed arrays over that memory,
    wrapped as Bigarrays without copy.

    {b Memory rule} ([routing-rs/cch/src/ffi.rs]): only [rt_alloc] and [rt_open]
    can grow the module's memory, which detaches every view on it. The views are
    made right after [rt_open] and kept; after each later call, [memory.buffer]
    is compared with the buffer of the views (a pointer comparison) and the
    views are re-created if it changed, which the protocol says never happens
    ({!views_made} counts them: 1).

    Everything here is synchronous and runs where it is called (the main
    thread). Moving routing to a worker means running this module there and
    exchanging the request (snap: slot, metric, point; route: metric) and the
    result (the record, the polyline) as messages: the callers in [main.ml] only
    use the functions below. *)

open Js_of_ocaml

type t

type exports
(** The instance's exports. *)

val instantiate : Typed_array.arrayBuffer Js.t -> exports Promise.t
(** Compiles and instantiates the module (no imports). *)

val open_ : exports -> Typed_array.arrayBuffer Js.t -> t
(** Reads the pack's header ({!Map_format.Route_pack.read_header}), copies the
    pack into the module and opens it.
    @raise Failure if the runtime rejects it. *)

(** {1 Cell packs (M8)}

    A cell pack ({!Map_format.Route_pack.read_cells_manifest}) is opened from
    its manifest; per profile group, the skeleton T and the cells are then
    fetched by HTTP range from the chunks file with their geometry chunks
    (chunks at most 16 KiB apart in the file in one request; the pack lays out
    what is fetched together contiguously) and loaded ([rt_cells_load]: each
    load may grow the memory and moves the polyline arena, so the views are made
    again after it). A metric needs only its group's chunks: switching to a
    profile of another group fetches that group's T (and then its cells as they
    are asked for), never the other group's. A snap or a route answers [2] when
    it needs an unloaded cell ({!need_cell}; a route, in the hybrid mode, names
    every cell its path needs: {!need_cells}): fetch them ({!fetch_cells}),
    customise and retry.

    {b Offline store} (M8, with [?store]): chunks are read from the store when
    it has them (keys: the manifest's hash64 of each chunk); the others are
    fetched through the store's worker, which checks them against their hash
    before keeping them. A stored chunk the runtime refuses at load is removed
    and fetched again. The runtime owns a copy of every loaded chunk (copied
    into its memory), so the store may evict a loaded chunk at any time: only a
    later page load then fetches it again. *)

module Int_tbl : Hashtbl.S with type key = int

type cells = {
  manifest : Map_format.Route_pack.cells_manifest;
  chunks_url : string;
  loaded : bool array;  (** Per chunk. *)
  kind : int array;
      (** Per chunk, its loading rank: 0 geometry, 1 a T, 2 a cell, 3 defaults.
      *)
  pending : unit Promise.t Int_tbl.t;
  mutable fetched : float;  (** Bytes fetched, manifest included. *)
  mutable fetches : int;  (** HTTP requests, manifest excluded. *)
  mutable cell_ms : float;  (** Last customisation: the cells' step, ms. *)
  mutable t_ms : float;  (** ... and T's. *)
  mutable custom_cells : int;
      (** Cells customised by the last customisation. *)
  mutable hybrid : bool;
  store : Store.t option;
  keys : string array;
      (** Store keys of the chunks ({!Store.routing_key}), with a store. *)
  mutable store_hits : int;  (** Chunks loaded from the offline store. *)
  mutable store_bytes : float;
}

val open_any :
  ?store:Store.t ->
  exports ->
  Typed_array.arrayBuffer Js.t ->
  url:string ->
  hybrid:bool ->
  t Promise.t
(** A monolithic pack ({!open_}), or a cell pack's manifest ([url] ends in
    [.rcells]; the chunks are [NAME.rchunks]): opened, in the hybrid mode if
    asked; nothing fetched yet ({!fetch_group}). *)

val open_cells :
  ?store:Store.t ->
  exports ->
  Typed_array.arrayBuffer Js.t ->
  chunks_url:string ->
  t
(** Opens a cell pack's manifest; nothing is loaded. *)

val cells : t -> cells option

val is_loaded : t -> int -> bool
(** A chunk. *)

val part_loaded : t -> int -> bool

val group_of_metric : t -> int -> int
(** 0 for a monolithic pack. *)

val fetch_chunks : t -> int list -> unit Promise.t
(** Fetches (once) and loads chunks; each needs what it depends on to be loaded
    or among them. Forgets the customisations. Rejected when a chunk cannot be
    fetched (offline) or is refused; the chunks are then no longer pending (a
    later call asks again). *)

val chunk_keys : Map_format.Container.source -> int -> string array
(** [chunk_keys manifest n]: the store keys of the [n] chunks of a cell pack's
    manifest. *)

val fetch_group : t -> int -> unit Promise.t
(** A group's skeleton T and its geometry. *)

val fetch_part : t -> int -> unit Promise.t
(** A part, its geometry, and for a cell its group's T. *)

val fetch_cells : t -> int list -> unit Promise.t
(** Cells (indices over all groups), as {!fetch_part}. *)

val fetch_defaults : t -> int -> unit Promise.t
(** The hybrid defaults of metric [k] (and its group's T), if the pack has them.
*)

val need_cell : t -> int
(** The cell asked for by the last snap or route that answered 2. *)

val need_cells : t -> int list
(** Every cell the last route that answered 2 needs (the path's cells not
    loaded, in path order; [[need_cell t]] after a snap). *)

val set_hybrid : t -> bool -> bool
(** Hybrid mode (when the pack has the defaults): routes through unloaded cells,
    unpacking asks for them. Strict (default): routes stay in the loaded cells.
*)

val header : t -> Map_format.Route_pack.header

val metric_count : t -> int
(** The profiles, then the length metric. *)

val polyline_capacity : t -> int

val runtime_bytes : t -> int
(** Bytes the runtime allocated at open, beyond the pack (its estimate). *)

val memory_bytes : t -> int
(** Size of the module's memory now. *)

val views_made : t -> int
(** Times the views were (re)made: 1 unless the memory rule was broken. *)

val customize : t -> int -> unit
(** On a cell pack: the loaded cells that need it, then T (timed in {!cells}).
    @raise Failure on an error status. *)

val is_customized : t -> int -> bool

val snap :
  t -> slot:int -> metric:int -> x:float -> y:float -> max_dist:float -> int
(** Status: 0 found, 1 no open road within [max_dist] (frame units), negative:
    an error ([routing-rs/cch/src/ffi.rs]). *)

val route : ?cost_only:bool -> t -> metric:int -> int
(** From slot 0 to slot 1. Status: 0 a route, 1 none, negative: an error. With
    [~cost_only:true], no unpacking: only the cost and kind are set (no length,
    no polyline). *)

(** {1 The result record} *)

val cost : t -> float
(** Of the last route: deciseconds for the profiles, decimetres for the length
    metric. *)

val length_dm : t -> float
val points : t -> int
val path_arcs : t -> int

val kind : t -> int
(** 0 none, 1 along one edge, 2 through the graph. *)

val queries : t -> int

type snapped = {
  found : bool;
  qx : float;
  qy : float;
  edge : int;
  seg : int;
  x : float;
  y : float;
  dist : float;
}

val snapped : t -> int -> snapped
(** Slot 0 or 1. *)

val record : t -> int -> float
(** Raw access to the record (index as in ffi.rs). *)

val polyline : t -> Typed_array.float32Array Js.t
(** The arena (capacity points, x, y): the last route's points first. A view of
    the module's memory, valid until {!close}. *)

val polyline_xy :
  t -> (float, Bigarray.float32_elt, Bigarray.c_layout) Bigarray.Array1.t
(** The same memory as a Bigarray (no copy). *)

val close : t -> unit
