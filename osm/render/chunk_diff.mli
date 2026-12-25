(** Making the patches of chunks ({!Map_format.Chunk_patch}): the build side. *)

val patch : references:string list -> string -> string * int list
(** [patch ~references chunk], all unpacked ({!Map_format.Chunk_unpack}): the
    patch, and the references it uses (their positions in the list, increasing):
    the others are not to be given when it is applied. Copies as long as a
    search bounded in time finds; the same result for the same input. *)

val patch_opt : references:string list -> string -> (string * int list) option
(** As {!patch}, but returns [None] without deflating when no bytes are copied
    from any reference. *)
