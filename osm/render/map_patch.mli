(** The patches from an older build of a chunked map to a new one
    ({!Map_format.Patch_set}): what [osmq map-patch] writes.

    For each chunk of the new map that the old one does not have (the geometry
    prefixes, the label chunks) and each such index page: a patch from at most 3
    old chunks, those of its tier with the most of its features, looked for
    among those whose box meets its own; for a page, from those of the same tier
    around the same rank. A chunk has none if the patch is not a quarter smaller
    than the chunk, if nothing old resembles it, or if the client's code does
    not give its bytes back. Every patch is applied, as the client does, before
    it is written.

    {b Cost.} The chunks are read as they are needed, 256 consecutive ones a
    task: memory is the two manifests and a few MB per domain, whatever the size
    of the maps. The files do not depend on the number of domains
    ([Engine_pool.Pool]). *)

type map

val read_map : string -> map
(** A manifest, with its index file.
    @raise Failure if it is not of chunk format 3 with SHA-256/128 hashes.
    @raise Map_format.Container.Format_error *)

type counts = {
  patches : int;
  whole_bytes : int;  (** What a client fetches of these chunks without. *)
  patch_bytes : int;
  left : int;  (** The changed chunks without a patch. *)
  left_bytes : int;
}

type result = {
  patches_file : string;
  index_file : string;
  index_bytes : int;
  geometry : counts;
  labels : counts;
  pages : counts;
  reasons : (string * int) list;  (** Why chunks have none, and how many. *)
}

val total : result -> counts

val write : old:map -> map -> dir:string -> result
(** Writes the two files in [dir], named as {!Map_format.Patch_set} says.
    @raise Failure
      if the maps are the same, if a chunk differs from its hash, or if the
      patches would make a file too large to be cached (480 MB). *)
