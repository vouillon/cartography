(** The Rust chunk decoder ([tricodec-rs], compiled to [data/tricodec.wasm],
    interface version 5): from the chunk's bytes as fetched (format 3: its
    geometry prefix), produces renderer-ready unpacked points (row-padded for
    single-call texture upload), triangle indices, parsed group records, tight
    per-group bounding boxes, dashed polyline arc lengths, and wrapped closed
    offset rings in one call. See [tricodec-rs/src/ffi.rs] for the export table
    and memory protocol. *)

open Js_of_ocaml

type t
type module_ = Js.Unsafe.any
type smoothing = { smooth_tier : int; smooth_classes : int array }

val compile : Typed_array.arrayBuffer Js.t -> module_ Promise.t
(** Compiles [data/tricodec.wasm] once into a [WebAssembly.Module] that can be
    instantiated on the main thread and structured-cloned to decode workers
    without recompiling. *)

val instantiate_module : module_ -> t Promise.t
(** Instantiates a pre-compiled [module_].
    @raise Failure (in the promise) if the module's interface version differs.
*)

val load : Typed_array.arrayBuffer Js.t -> (t * module_) Promise.t
(** Both: the module is for the decode workers. *)

val instantiate : Typed_array.arrayBuffer Js.t -> t Promise.t
(** @raise Failure (in the promise) if the module's interface version differs.
*)

val set_masks :
  t ->
  owner:int ->
  buckets:int ->
  dashed:bool array ->
  has_offset:bool array ->
  smoothing:smoothing option ->
  unit
(** Configures the decoder's road smoothing, dashed and offset `(cls, bucket)`
    bitsets for [owner] (no-op if [owner] is already active). *)

val decode :
  t ->
  Typed_array.arrayBuffer Js.t ->
  pos:int ->
  len:int ->
  points:int ->
  features:int ->
  indices:int ->
  Typed_array.arrayBufferView Js.t * bool
(** [decode t buf ~pos ~len ~points ~features ~indices]: the index buffer of the
    chunk of format 2 at bytes [pos .. pos + len - 1] of [buf], as a view of the
    module's memory (valid until the next call) and whether its indices are
    [u32] (else [u16]).
    @raise Map_format.Container.Format_error on a decoding error. *)

val smooth_line :
  t ->
  Typed_array.float32Array Js.t ->
  points:int ->
  (Typed_array.float32Array Js.t * Typed_array.float32Array Js.t) option
(** Smoothed xy and arc length pairs for one planned route, valid until the next
    decoder call. [None] keeps the original polyline. *)

type decoded = {
  tier : int;
  origin_x : float;
  origin_y : float;
  points : Typed_array.float32Array Js.t;
      (** Row-padded to a multiple of 1024 points ([2 * padded_points] floats).
      *)
  point_count : int;
  padded_points : int;
  indices : Typed_array.arrayBufferView Js.t;
      (** [Uint32Array] if [wide], else [Uint16Array]. *)
  index_count : int;
  wide : bool;
  group_count : int;
  groups : Typed_array.int32Array Js.t;
      (** 9 ints per group: cls, bucket, layout, point_first, point_count,
          index_first, index_count, feature_first, feature_count. *)
  source_ranges : Typed_array.int32Array Js.t;
      (* pre-smoothing first, count per group *)
  route_ranges : Typed_array.int32Array Js.t; (* flags, group, first, count *)
  group_boxes : Typed_array.float32Array Js.t;
      (** 4 floats per group: min_x, min_y, max_x, max_y. *)
  group_dist_shifts : Typed_array.int32Array Js.t;
      (** 1 int per group: shift into [distances], or [i32::MIN] if not dashed.
      *)
  group_offset_ranges : Typed_array.int32Array Js.t;
      (** 2 ints per group: [(slice_first, slice_count)] into [offset_slices].
      *)
  distances : (Typed_array.float32Array Js.t * int * int) option;
      (** [(view, dist_count, padded_dist_points)] when dashed groups exist. *)
  offset_points : (Typed_array.float32Array Js.t * int * int) option;
      (** [(view, offset_point_count, padded_offset_points)] when closed offset
          rings exist. *)
  offset_slices : Typed_array.int32Array Js.t option;
      (** 4 ints per slice: wrapped (0|1), first, count, orig_first. *)
  tall_rows : (Typed_array.uint8Array Js.t * int) option;
      (** [(view, padded_points)] row-padded RG8 texture bytes when built in
          {!Decode_worker}. *)
  slope_corners : (Typed_array.uint8Array Js.t * int) option;
      (** [(view, padded_points)] row-padded RGBA8 texture bytes when built in
          {!Decode_worker}. *)
  building_bases : (Typed_array.int16Array Js.t * int) option;
      (** [(view, padded_points)] row-padded RG16I texture ({!Bases}) when built
          in {!Decode_worker}. *)
}
(** Views of the module's memory, valid until the next call. *)

val decode_v3 :
  t ->
  Typed_array.arrayBuffer Js.t ->
  pos:int ->
  len:int ->
  points:int ->
  features:int ->
  decoded
(** A chunk of format 3 in one call: parses and validates the geometry prefix
    ([pos .. pos + len - 1]) against [points] and [features] from the manifest,
    and decodes points, triangle indices, per-group bboxes, dashed arc lengths,
    and wrapped closed offset rings directly into the module's memory.
    @raise Map_format.Container.Format_error on a decoding or count mismatch. *)
