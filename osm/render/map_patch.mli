(** The patches from an older build of a chunked map to a new one
    ({!Map_format.Patch_set}): what [osmq map-patch] writes.

    For each chunk of the new map that the old one does not have (the geometry
    prefixes, the label chunks) and each such index page: a patch from at most 3
    old chunks, those of its tier with the most of its features, looked for
    among those whose box meets its own; for a page, from those of the same tier
    around the same rank. {!Patch_build} does the rest. In memory: the two
    manifests, and a few MB per domain. *)

type map

val read_map : string -> map
(** A manifest, with its index file.
    @raise Failure if it is not of chunk format 3 with SHA-256/128 hashes.
    @raise Map_format.Container.Format_error *)

val write : ?max_bytes:int -> old:map -> map -> dir:string -> Patch_build.result
(** Writes the index and the patches in [dir], named as {!Map_format.Patch_set}
    says.
    @raise Failure as {!Patch_build.write}. *)
