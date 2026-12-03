(** See {!Osm_base}. *)

open Engine

module Nodes : sig
  val path : string
  val def : Table.def

  val table : Db.t -> Table.t
  (** The stored table of the database, bound to [def]. *)

  val id : int E.t
  val lon : int E.t
  val lat : int E.t
end

module Node_tags : sig
  val path : string
  val def : Table.def

  val table : Db.t -> Table.t
  (** The stored table of the database, bound to [def]. *)

  val node : int E.t
  val key : string E.t
  val value : string E.t
end

module Ways : sig
  val path : string
  val def : Table.def

  val table : Db.t -> Table.t
  (** The stored table of the database, bound to [def]. *)

  val id : int E.t
end

module Way_nodes : sig
  val path : string
  val def : Table.def

  val table : Db.t -> Table.t
  (** The stored table of the database, bound to [def]. *)

  val way : int E.t
  val seq : int E.t
  val node : int E.t
end

module Way_tags : sig
  val path : string
  val def : Table.def

  val table : Db.t -> Table.t
  (** The stored table of the database, bound to [def]. *)

  val way : int E.t
  val key : string E.t
  val value : string E.t
end

module Relations : sig
  val path : string
  val def : Table.def

  val table : Db.t -> Table.t
  (** The stored table of the database, bound to [def]. *)

  val id : int E.t
end

module Rel_members : sig
  val path : string
  val def : Table.def

  val table : Db.t -> Table.t
  (** The stored table of the database, bound to [def]. *)

  val rel : int E.t
  val seq : int E.t
  val member_type : string E.t
  val member : int E.t
  val role : string E.t
end

module Rel_tags : sig
  val path : string
  val def : Table.def

  val table : Db.t -> Table.t
  (** The stored table of the database, bound to [def]. *)

  val rel : int E.t
  val key : string E.t
  val value : string E.t
end

(** The header of the PBF file, as one row (written by {!Osm_base.load}; databases loaded
    before it existed have no such table). The bounding box is in nanodegrees, as in the
    file; a field the file does not give is null. *)
module Header : sig
  val path : string
  val def : Table.def

  val table : Db.t -> Table.t
  (** The stored table of the database, bound to [def]. *)

  val left : int E.t
  val bottom : int E.t
  val right : int E.t
  val top : int E.t
  val source : string E.t
  val writing_program : string E.t

  val replication_timestamp : int E.t
  (** Seconds since the epoch. *)

  val replication_sequence_number : int E.t
  val replication_base_url : string E.t
  val required_features : string list E.t
  val optional_features : string list E.t
end
