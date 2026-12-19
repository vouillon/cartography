(** Column files: the pages of one column, one per row group, then a directory.

    Layout, in 64-bit little-endian words:
    {v
    "OSMNGCOL" version
    page_0 ... page_{n-1}                         (see {!Page})
    directory: n entries of 8 words: offset words rows nulls has_zone min max checksum
    n directory_offset "COLUMNS."
    v}
    Offsets are in words from the start of the file. The checksum is
    {!Codec.checksum} of the page's words, verified on each read. A file is read
    through [mmap]: opening it reads only the trailer and the directory. *)

val version : int

(** {1 Writing} *)

type writer

val create : ?scratch:bool -> string -> writer
(** When [~scratch:true] (for ephemeral spills), skips compression trials, zone
    maps, and checksums. *)

val add : writer -> 'a Column.t -> unit
(** Appends the page of a row group. *)

type encoded_page

val encode_page : ?scratch:bool -> ?buf:Words.t -> 'a Column.t -> encoded_page
(** Pure page encoding, safe to run concurrently across row groups in the domain
    pool. When [~buf] is given, that {!Words.t} is cleared and reused (caller
    must not reuse it until {!write_encoded} has finished). *)

val write_encoded : writer -> encoded_page -> unit
(** Appends a page encoded by {!encode_page} to the file. *)

val close : writer -> unit
(** Writes the directory and closes the file. *)

val abort : writer -> unit
(** Closes the file (which is left incomplete). *)

(** {1 Reading} *)

type t

val open_ : ?scratch:bool -> string -> t
(** @raise Storage_error.Error if the file is missing, truncated or malformed.
*)

val row_groups : t -> int
val rows : t -> int -> int
val null_count : t -> int -> int

val zone : t -> int -> (int64 * int64) option
(** See {!Page.zone}. *)

val read : t -> 'a Type.t -> dict:Dict.t -> int -> 'a Column.t
(** Decodes row group [i]. The column may share memory with the mapped file.
    @raise Storage_error.Error if the page is corrupted. *)

val advise_willneed : t -> int -> unit
(** Initiates asynchronous readahead ([MADV_WILLNEED]) for row group [i]. *)

val release : t -> unit
(** Immediately releases the mapped file's page-cache pages and unmaps it.
    Caller must not read from [t] afterwards. *)
