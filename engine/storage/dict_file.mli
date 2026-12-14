(** The database dictionary on disk: two append-only files in a directory.

    - [data]: all strings, concatenated;
    - [ends]: the end offset in [data] of each string, as 64-bit little-endian
      words.

    The number of strings is the number of whole words of [ends]; bytes of
    [data] past the last end are ignored (an interrupted append). Both files are
    mapped, so opening costs nothing proportional to their size; the hash index
    needed to add or look up strings is built on first use (see {!Dict}). *)

type t

val open_ : string -> t
(** [open_ dir] opens (creating them if needed) the dictionary files in [dir].
    @raise Storage_error.Error if they are inconsistent. *)

val dict : t -> Dict.t
(** The dictionary: the strings on disk, then those added since. *)

val persisted : t -> int
(** Number of strings on disk. *)

val persist : t -> unit
(** Appends the strings added since the last {!persist} (or {!open_}) to the
    files, and flushes them to disk.
    @raise Storage_error.Error
      if the files were extended by another handle since (concurrent writers).
*)

val bytes : t -> int
(** Size of the files. *)
