(** The [HeaderBlock] of a PBF file (its first blob, of type [OSMHeader]). *)

type bbox = { left : int; right : int; top : int; bottom : int }
(** In nanodegrees. *)

type t = {
  required_features : string list;
      (** e.g. ["OsmSchema-V0.6"; "DenseNodes"], in file order. *)
  optional_features : string list;  (** e.g. ["Sort.Type_then_ID"]. *)
  bbox : bbox option;
  writing_program : string option;
  source : string option;
  replication_timestamp : int option;  (** Seconds since the epoch. *)
  replication_sequence_number : int option;
  replication_base_url : string option;
}

val decode : string -> t
(** Decodes a serialised [HeaderBlock].
    @raise Wire.Malformed *)

val sorted_type_then_id : t -> bool
(** Whether the optional feature [Sort.Type_then_ID] is announced: nodes, then
    ways, then relations, each by increasing id. This is a claim by the writer;
    {!Order} checks it. *)

val supported_features : string list
(** Required features this reader understands: [OsmSchema-V0.6], [DenseNodes],
    and [LocationsOnWays] (whose way coordinates are ignored).
    [HistoricalInformation] is not supported: versions and the visible flag are
    skipped, so a history file would be misread. *)

val unsupported_features : t -> string list
(** The required features not in {!supported_features}. *)
