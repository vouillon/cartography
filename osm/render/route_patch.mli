(** The patches from an older build of a routing cell pack
    ({!Map_format.Route_pack}, format 7) to a new one: what [osmq map-patch]
    writes for them, from the published files alone ([NAME.rcells],
    [NAME.rcellsidx], [NAME.rchunks] and its parts).

    The old items that a new one is made from ({!Patch_build} does the rest):

    - for a geometry chunk, at most 3, those with the most of its edges (by
      their first points), among the 32 whose box is the nearest;
    - for a cell, at most 3 of the same profiles, those with the most of its
      edges (of the geometry of both), among the 8 whose box is the nearest;
    - for a separator piece, the one of the same profiles whose box, that of all
      that lies below it, is the nearest; for a metric of it, the same metric of
      that one;
    - for an index page, the one at the same rank among those of the same
      profiles.

    A chunk that two groups of profiles have a copy of gets one patch, that of
    the copy with the lowest number.

    In memory: the two manifests with their indexes, the box of every chunk, and
    a few MB per domain. *)

type pack

val read_pack : string -> pack
(** From the manifest, [NAME.rcells], the other files next to it.
    @raise Failure if an index page differs from its hash.
    @raise Map_format.Container.Format_error *)

val write :
  ?max_bytes:int -> old:pack -> pack -> dir:string -> Patch_build.result
(** Writes the index and the patches in [dir], named as
    {!Map_format.Patch_set.undated} says.
    @raise Failure as {!Patch_build.write}. *)
