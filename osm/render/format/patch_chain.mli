(** The steps between the versions of a map, or of its routing: the small file
    with which a client that is several versions behind finds the patches of
    each ({!Patch_set}).

    Next to the data of each version, [NAME.NEW.patchchain], NEW being the
    identity of its manifest, written after the patches to it by
    [osmq map-patch]: the steps of the version before, from its own file, and
    the one from it. So a publisher keeps this file and the version before, no
    other one.

    A client which holds another version than the server's asks for the file of
    that one, once. Without it (404), or if no steps lead from the version held
    ({!path}), it updates without patches.

    The names of the files of a step are made of identities and never given to
    others, but that of this file is when a version is published again after
    another one: it is then written again, with one more step. So it is not to
    be cached for long, as the manifests.

    {v
    offset  size
    0       8     magic "OSMCHAIN"
    8       4     version, u32: 1
    12      4     L, u32: length of the rest
    16      16    MD5 of the rest
    32      L     the steps
    v}

    The steps: their number (uleb), then per step the identities of the old
    manifest and of the new one (16 bytes each), the length of the name of the
    data file of the new version (uleb) and this name, the length of the index
    of the patches and that of its start ({!Patch_set.head_length} and what is
    before) (uleb). *)

type step = {
  old_identity : string;
  new_identity : string;
  data : string;
      (** What names its files, with [old_identity] ({!Patch_set.index_name} and
          the others): a file name, without a directory. *)
  index_length : int;
  start_length : int;  (** To the end of the head of the index. *)
}

val max_steps : int
(** 1000. *)

val name : data:string -> identity:string -> string
(** The name of the file, from the data file of the version (as published, dated
    or not) and the identity of its manifest. *)

val read : string -> step list
(** @raise Container.Format_error *)

val to_string : step list -> string
(** @raise Invalid_argument if {!read} would refuse it. *)

val add : step list -> step -> step list
(** With one more step at the end, instead of that between the same versions if
    there was one. The first ones are left out beyond {!max_steps}. *)

val path : step list -> held:string -> newest:string -> step list option
(** The fewest steps from a version to another, by their identities. *)
