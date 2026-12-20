(** Geometry in the engine: the area assembly aggregate, conversions between the
    stored layout and {!Spatial_geom.Geom}, and measures as expressions. *)

open Engine
open Spatial_geom

(** {1 Area assembly} *)

(** The outputs of {!assemble} (as in {!Feature_tables.Areas}). *)
module Assembled : sig
  val def : Table.def
  val lons : int list E.t
  val lats : int list E.t
  val rings : int list E.t
  val polygons : int list E.t
  val complete : bool E.t
  val diagnostics : string E.t
end

val assemble :
  way:int E.t ->
  role:string E.t ->
  first_node:int E.t ->
  last_node:int E.t ->
  lons:int list E.t ->
  lats:int list E.t ->
  complete:bool E.t ->
  Agg.record E.t
(** The aggregate assembling the member ways of a group (one area) into a
    multipolygon with {!Ring_assembly.assemble}, members taken in input order.
    Each input row is a member way: its id, role, first and last node
    references, located nodes and completeness; [complete] is null for a way
    missing from the extract.

    A member way that is missing, has no node, or has a missing node is left
    out, and the area is then incomplete (as GDAL and osmium do: a ring with a
    missing node is not guessed). *)

val assemble_way :
  way:int E.t ->
  first_node:int E.t ->
  last_node:int E.t ->
  lons:int list E.t ->
  lats:int list E.t ->
  complete:bool E.t ->
  Q.t ->
  Q.t
(** Row-level equivalent of {!assemble} for a single outer member way
    (preserving sort and uniqueness properties without a singleton [group_by]).
    Outputs the columns of {!Assembled}. *)

(** Fused output of {!assemble_way_polygon}: {!Assembled} plus bounding box and
    Hilbert key, dropping empty/unclosed/degenerate rows directly. *)
module Assembled_polygon : sig
  val def : Table.def
  val lons : int list E.t
  val lats : int list E.t
  val rings : int list E.t
  val polygons : int list E.t
  val complete : bool E.t
  val diagnostics : string E.t
  val min_lon : int E.t
  val min_lat : int E.t
  val max_lon : int E.t
  val max_lat : int E.t
  val hilbert : int E.t
end

val assemble_way_row :
  first_v:Slice.Int.view ->
  last_v:Slice.Int.view ->
  lons_v:Slice.Int_list.view ->
  lats_v:Slice.Int_list.view ->
  lons_c:int list Slice.t ->
  complete_v:Slice.Bool.view ->
  xs_buf:int array ref ->
  ys_buf:int array ref ->
  ring2:int array ->
  Rows.t ->
  int ->
  unit
(** Row-level fused polygon assembly + bounding box + Hilbert key into
    {!Assembled_polygon}; commits a row only when valid (non-degenerate, closed,
    complete). *)

val assemble_way_polygon :
  first_node:int E.t ->
  last_node:int E.t ->
  lons:int list E.t ->
  lats:int list E.t ->
  complete:bool E.t ->
  Q.t ->
  Q.t
(** Fused {!assemble_way} + non-empty filter + {!with_bbox} in one pass. *)

val diagnostic_kinds : Ring_assembly.diagnostic list -> string
(** As in {!Feature_tables.Areas.diagnostics}. *)

(** {1 Conversions} *)

val coords : int list -> int list -> Geom.Coords.t

val multi_polygon :
  int list -> int list -> int list -> int list -> Geom.Multi_polygon.t
(** [multi_polygon lons lats rings polygons]. *)

(** {1 Measures} *)

val length_m : int list E.t -> int list E.t -> float E.t
(** [length_m lons lats]: {!Measure.length_m} of a line. *)

val area_m2 :
  int list E.t -> int list E.t -> int list E.t -> int list E.t -> float E.t
(** [area_m2 lons lats rings polygons]: {!Measure.multi_polygon_area_m2}. *)

(** {1 Bounding box and Hilbert key} *)

val with_bbox : lons:int list E.t -> lats:int list E.t -> Q.t -> Q.t
(** Adds the columns [min_lon], [min_lat], [max_lon], [max_lat] of the vertices
    and [hilbert], {!Spatial.Hilbert.expr} of the centre of the box. *)
