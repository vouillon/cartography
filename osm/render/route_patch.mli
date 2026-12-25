(** The patches from a build of a routing cell pack ({!Map_format.Route_pack},
    formats 7 to 9) to the next one: what [osmq map-patch] writes for them, from
    the published files alone ([NAME.rcells], [NAME.rcellsidx], [NAME.rchunks]
    and its parts).

    The old item that a new one is made from ({!Patch_build} does the rest),
    always a single one: the others may be out of a downloaded region, and what
    they save is little.

    - for a geometry chunk, the one with the most of its edges (by their first
      points), among the 32 whose box is the nearest;
    - for a cell, the one of the same profiles with the most of its edges (of
      the geometry of both), among the 8 whose box is the nearest;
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
(** From the manifest, [NAME.rcells], the other files next to it, of the same
    name or of that which it gives.
    @raise Failure if an index page differs from its hash.
    @raise Map_format.Container.Format_error *)

val identity : pack -> string
(** 16 bytes. *)

val chain_file : pack -> dir:string -> string
(** The file of the steps to this version ({!Map_format.Patch_chain}), next to
    its data in [dir]. *)

val write :
  ?max_bytes:int ->
  ?steps:Map_format.Patch_chain.step list ->
  old:pack ->
  pack ->
  dir:string ->
  Patch_build.result
(** Writes the patches and their index in [dir], named as
    {!Map_format.Patch_set.undated} says, and {!chain_file}: [steps], those to
    the old build, and this one.
    @raise Failure as {!Patch_build.write}. *)
