(** A decoded [PrimitiveBlock], in columnar form.

    Each element type is a set of off-heap columns (Bigarrays), in file order.
    Variable-length attributes (tags, way refs, relation members) are in CSR
    form: an offsets column with one more entry than there are elements, element
    [i] owning entries [offsets.{i} .. offsets.{i+1} - 1] of the child columns.
    Strings are indices into the block's string table; every index is checked to
    be within the table.

    Metadata (version, timestamp, changeset, user, visible) is skipped, as are
    changesets and the way coordinates of [LocationsOnWays].

    A block does not share memory with the blob it was decoded from and stays
    valid for as long as it is referenced. *)

open Engine_buffer

type kind = Node | Way | Relation

type strings = {
  data : string;  (** All strings of the table, concatenated. *)
  offsets : int32s;
      (** Length [count + 1]: string [i] is
          [String.sub data offsets.{i} (offsets.{i+1} - offsets.{i})]. String 0
          is by convention the empty string. *)
}

type tags = {
  offsets : int32s;  (** Length [elements + 1], indices into [keys]/[values]. *)
  keys : int32s;  (** String-table indices. *)
  values : int32s;  (** String-table indices. *)
}

type nodes = {
  ids : int64s;
  lons : int32s;  (** Longitude in units of 1e-7 degrees. *)
  lats : int32s;  (** Latitude in units of 1e-7 degrees. *)
  tags : tags;
}

type ways = {
  ids : int64s;
  ref_offsets : int32s;  (** Length [ways + 1], indices into [refs]. *)
  refs : int64s;  (** Node ids, delta-decoded. *)
  tags : tags;
}

type relations = {
  ids : int64s;
  member_offsets : int32s;  (** Length [relations + 1]. *)
  member_ids : int64s;  (** Delta-decoded. *)
  member_types : uint8s;  (** 0 node, 1 way, 2 relation (see {!member_kind}). *)
  member_roles : int32s;  (** String-table indices. *)
  tags : tags;
}

type segment = { kind : kind; first : int; count : int }
(** A maximal run of elements of one kind, in file order: elements
    [first .. first + count - 1] of that kind's columns. Blocks written by the
    usual tools have a single segment; several segments record how groups of
    different kinds were interleaved, for order checking. *)

type t = {
  strings : strings;
  nodes : nodes;  (** From DenseNodes and plain Node groups alike. *)
  ways : ways;
  relations : relations;
  segments : segment array;
}

val decode : string -> t
(** Decodes a serialised [PrimitiveBlock].
    @raise Wire.Malformed
      if the block is invalid, including coordinates that are not a whole number
      of 1e-7 degrees or do not fit in 32 bits.
    @raise Wire.Unsupported
      for valid protobuf this decoder does not handle (unpacked or duplicated
      repeated fields). *)

val node_count : t -> int
val way_count : t -> int
val relation_count : t -> int
val string_count : t -> int

val string : t -> int -> string
(** [string b i] is string [i] of the table (a fresh copy). *)

val member_kind : int -> kind
(** Decodes a [member_types] entry. *)

val kind_name : kind -> string
(** ["node"], ["way"] or ["relation"]. *)
