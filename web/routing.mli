(** The routing runtime (Rust, [routing-rs/cch], compiled to wasm32) seen from OCaml.

    The module is instantiated through the JavaScript [WebAssembly] API (the same code
    under wasm_of_ocaml and js_of_ocaml); its exports are called through
    [Js.Unsafe]. The routing pack is copied once into the module's memory
    ([rt_alloc], then [rt_open], which takes it); the result record and the polyline
    arena are then read through typed arrays over that memory, wrapped as Bigarrays
    without copy.

    {b Memory rule} ([routing-rs/cch/src/ffi.rs]): only [rt_alloc] and [rt_open] can
    grow the module's memory, which detaches every view on it. The views are made right
    after [rt_open] and kept; after each later call, [memory.buffer] is compared with
    the buffer of the views (a pointer comparison) and the views are re-created if it
    changed, which the protocol says never happens ({!views_made} counts them: 1).

    Everything here is synchronous and runs where it is called (the main thread).
    Moving routing to a worker means running this module there and exchanging the
    request (snap: slot, metric, point; route: metric) and the result (the record, the
    polyline) as messages: the callers in [main.ml] only use the functions below. *)

open Js_of_ocaml

type t

type exports
(** The instance's exports. *)

val instantiate : Typed_array.arrayBuffer Js.t -> exports Promise.t
(** Compiles and instantiates the module (no imports). *)

val open_ : exports -> Typed_array.arrayBuffer Js.t -> t
(** Reads the pack's header ({!Map_format.Route_pack.read_header}), copies the pack
    into the module and opens it.
    @raise Failure if the runtime rejects it. *)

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
(** @raise Failure on an error status. *)

val is_customized : t -> int -> bool

val snap : t -> slot:int -> metric:int -> x:float -> y:float -> max_dist:float -> int
(** Status: 0 found, 1 no open road within [max_dist] (frame units), negative: an
    error ([routing-rs/cch/src/ffi.rs]). *)

val route : ?cost_only:bool -> t -> metric:int -> int
(** From slot 0 to slot 1. Status: 0 a route, 1 none, negative: an error. With
    [~cost_only:true], no unpacking: only the cost and kind are set (no length, no
    polyline). *)

(** {1 The result record} *)

val cost : t -> float
(** Of the last route: deciseconds for the profiles, decimetres for the length metric. *)

val length_dm : t -> float
val points : t -> int
val path_arcs : t -> int
val kind : t -> int
(** 0 none, 1 along one edge, 2 through the graph. *)

val queries : t -> int

type snapped = { found : bool; qx : float; qy : float; edge : int; seg : int; x : float; y : float; dist : float }

val snapped : t -> int -> snapped
(** Slot 0 or 1. *)

val record : t -> int -> float
(** Raw access to the record (index as in ffi.rs). *)

val polyline : t -> Typed_array.float32Array Js.t
(** The arena (capacity points, x, y): the last route's points first. A view of the
    module's memory, valid until {!close}. *)

val polyline_xy : t -> (float, Bigarray.float32_elt, Bigarray.c_layout) Bigarray.Array1.t
(** The same memory as a Bigarray (no copy). *)

val close : t -> unit
