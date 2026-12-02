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
