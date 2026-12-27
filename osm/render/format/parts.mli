(** Multi-part data file addressing via chunk-aligned cut points.

    A large data file ([.chunks], [.rchunks], [.dempack]) can be split at chunk
    or blob boundaries into files of at most a target size (e.g. 480 MiB, below
    Cloudflare's 512 MB cacheable file limit). Every chunk keeps its original
    byte offset in the virtual concatenation; the manifest stores only the
    strictly increasing cut points [B_1, B_2, ...] where overflow parts begin.

    Part 0 keeps the base URL/filename ([NAME.chunks]); part [p >= 1] inserts
    [.%03d] before the extension ([NAME.001.chunks], [NAME.002.chunks], ...). *)

val is_name : string -> bool
(** Whether a name that a file gives (of a data file, {!Route_pack}, or of the
    patches, {!Patch_chain}) is that of a file next to it, and can be put in a
    URL as it is: at most 255 bytes, no directory, no leading dot, none of
    [\ ? # % :], of the spaces and of the control characters. *)

val of_offset : float array -> float -> int * float
(** [of_offset parts offset] returns [(p, base)] where [p] is the part index (0
    for the base file, 1.. for overflow parts) and [base] is the virtual byte
    offset where part [p] starts ([0.] for part 0, [parts.(p - 1)] for
    [p >= 1]). [parts] must be strictly increasing. *)

val part_end : float array -> total:float -> int -> float
(** Virtual end offset (exclusive) of part [p]: [parts.(p)] for
    [p < Array.length parts], [total] for the last part. *)

val part_url : string -> int -> string
(** [part_url base p]: [base] when [p = 0]; for [p >= 1], inserts [".%03d"]
    before the extension of the path component, preserving any [?query] or
    [#fragment]. *)

val check : total:float -> float array -> (unit, string) result
(** Checks that [parts] is a strictly increasing sequence of finite integers
    strictly between [0.] and [total]. *)

val check_span :
  total:float -> float array -> offset:float -> length:int -> bool
(** Whether [\[offset, offset + length)] lies within [[0, total]] and does not
    cross any cut point in [parts]. *)

val plan_cuts :
  max_bytes:float -> total:float -> (float * int) list -> float array
(** [plan_cuts ~max_bytes ~total spans] computes greedy cut points from
    non-overlapping [(offset, length)] spans (any order; duplicates ignored) so
    every part is at most [max_bytes] bytes and no span crosses a cut point.
    Returns [[||]] when [total <= max_bytes].
    @raise Invalid_argument
      if [max_bytes <= 0], spans overlap or exceed [total], or any single span
      exceeds [max_bytes]. *)
