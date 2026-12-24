(** The patches from a build of a chunked map to the next one
    ({!Map_format.Patch_set}): what [osmq map-patch] writes.

    For each chunk of the new map that the old one does not have (the geometry
    prefixes, the label chunks) and each such index page: a patch from at most 2
    old chunks, those of its tier with the most of its features, looked for
    among those whose box meets its own; for a page, from that of the same tier
    at the same rank, and the one before or the one after. {!Patch_build} does
    the rest. In memory: the two manifests, and a few MB per domain. *)

type map

val read_map : string -> map
(** A manifest, with its index file.
    @raise Failure if it is not of chunk format 3 with SHA-256/128 hashes.
    @raise Map_format.Container.Format_error *)

val identity : map -> string
(** 16 bytes. *)

val chain_file : map -> dir:string -> string
(** The file of the steps to this version ({!Map_format.Patch_chain}), next to
    its data in [dir]. *)

val write :
  ?max_bytes:int ->
  ?steps:Map_format.Patch_chain.step list ->
  old:map ->
  map ->
  dir:string ->
  Patch_build.result
(** Writes the patches and their index in [dir], named as
    {!Map_format.Patch_set} says, and {!chain_file}: [steps], those to the old
    build, and this one.
    @raise Failure as {!Patch_build.write}. *)
