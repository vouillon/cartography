(** The routing runtime (Rust, [routing-rs/cch], compiled to wasm32) seen from
    OCaml. Supports monolithic routing packs (format 3) and format-7 cell packs
    (path-wise precomputed separator pieces, optional spatial index pages
    [NAME.rcellsidx], and unified [SHA-256/128] content hashing). *)

open Js_of_ocaml

type t
type exports

val instantiate : Typed_array.arrayBuffer Js.t -> exports Promise.t
(** Compiles and instantiates the module (no imports). *)

val open_ : exports -> Typed_array.arrayBuffer Js.t -> t
(** Opens a monolithic routing pack.
    @raise Failure if the runtime rejects it. *)

(** {1 Cell packs (format 7, M10 phase 3)} *)

module Int_tbl : Hashtbl.S with type key = int

type need = Need_page of int | Need_chunk of int

type cells = {
  manifest : Map_format.Route_pack.cells_manifest;
  index_url : string;
  chunks_url : string;
  loaded : bool array;  (** Per chunk. *)
  page_loaded : bool array;  (** Per manifest page. *)
  pending : unit Promise.t Int_tbl.t;
  pending_pages : unit Promise.t Int_tbl.t;
  mutable on_page_load : (int list -> unit) list;
  mutable loads : int;  (** Pages and chunks loaded so far. *)
  mutable on_load : (unit -> unit) list;
      (** Called once, at the next load ({!fetch_some}). *)
  mutable fetched : float;  (** Bytes fetched, root manifest included. *)
  mutable fetches : int;  (** HTTP requests, root manifest excluded. *)
  mutable cell_ms : float;  (** Last customisation: ms. *)
  mutable custom_cells : int;
  store : Store.t option;
  page_keys : string array;  (** Store keys of manifest pages. *)
  keys : string option array;
      (** Store keys of chunks (populated from root manifest and loaded pages).
      *)
  mutable store_hits : int;
  mutable store_bytes : float;
}

val open_any :
  ?store:Store.t ->
  exports ->
  Typed_array.arrayBuffer Js.t ->
  url:string ->
  t Promise.t
(** Opens a monolithic pack ({!open_}), or a format-7 cell pack manifest
    ([NAME.rcells]; index [NAME.rcellsidx], chunks [NAME.rchunks]). *)

val open_cells :
  ?store:Store.t ->
  exports ->
  Typed_array.arrayBuffer Js.t ->
  index_url:string ->
  chunks_url:string ->
  t
(** Opens a format-7 cell pack's root manifest; nothing is loaded yet. *)

val cells : t -> cells option

val on_page_load : t -> (int list -> unit) -> unit
(** Registers a callback invoked with newly loaded chunk ids whenever manifest
    index pages finish loading (for {!Offline.register_routing}). *)

val is_loaded : t -> int -> bool
(** Whether chunk [ch] is loaded. *)

val group_of_metric : t -> int -> int
(** 0 for a monolithic pack. *)

val fetch_pages : t -> int list -> unit Promise.t
(** Fetches (once) and loads manifest index pages from [NAME.rcellsidx]. *)

val fetch_chunks : t -> int list -> unit Promise.t
(** Fetches (once) and loads chunks from [NAME.rchunks] in dependency order
    (geometry -> piece -> piece metric -> cell). *)

val fetch_needed : t -> need list -> unit Promise.t
(** Fetches all needed pages and chunks reported by {!needed}. *)

val fetch_some :
  t -> need list -> after:float -> unit Promise.t * unit Promise.t
(** As {!fetch_needed} (the first promise). The second one resolves earlier:
    [after] milliseconds after the first page or chunk is loaded, whoever asked
    for it, so that the caller can try again and ask for what comes next while
    the rest is on its way (asking again for that costs nothing). *)

val loads : t -> int
(** Pages and chunks loaded so far. *)

val fetch_all : t -> unit Promise.t
(** Loads every page and every chunk of every group (test hook). *)

val needed : t -> need list
(** Pages and chunks requested by the last snap or route that returned [2]. *)

val loaded_cells : t -> int -> int
(** Number of loaded cells in group [g] ([g < 0] for all groups). *)

val loaded_pieces : t -> int -> int
(** Number of loaded separator pieces in group [g] ([g < 0] for all groups). *)

val header : t -> Map_format.Route_pack.header
val metric_count : t -> int
val polyline_capacity : t -> int
val runtime_bytes : t -> int
val memory_bytes : t -> int
val views_made : t -> int

val customize : t -> int -> unit
(** Customises metric [k] (on a cell pack, any currently loaded cells of its
    group not yet customised; separator pieces are precomputed). *)

val is_customized : t -> int -> bool

val snap :
  t -> slot:int -> metric:int -> x:float -> y:float -> max_dist:float -> int

val route : ?cost_only:bool -> t -> metric:int -> int

(** {1 The result record} *)

val cost : t -> float

val time : t -> float
(** The travel time of the last route, in the same unit as {!cost}: what it
    costs in the metric which the pack gives for that
    ({!Map_format.Route_pack.t}). *)

val length_dm : t -> float
val points : t -> int
val path_arcs : t -> int
val kind : t -> int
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
val record : t -> int -> float
val polyline : t -> Typed_array.float32Array Js.t

val polyline_xy :
  t -> (float, Bigarray.float32_elt, Bigarray.c_layout) Bigarray.Array1.t

val close : t -> unit
