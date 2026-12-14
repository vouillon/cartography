(** Errors in stored data: missing, truncated or corrupted files, a manifest
    that cannot be parsed, data that does not match its declaration. *)

exception Error of string

val fail : ('a, unit, string, 'b) format4 -> 'a
(** [fail fmt ...] raises {!Error} with the formatted message. *)
