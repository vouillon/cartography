(** The patches from one version of a map to another ([osmq map-patch]), and how
    a client finds them.

    Two files next to the data of the new map, named after it and the identity
    of the manifest of the old one (what the offline store calls the version
    held: the first 16 bytes of the SHA-256 of the manifest, in hexadecimal):
    [NAME.OLD.patchidx], the index, and [NAME.OLD.patches], the patches
    ({!Chunk_patch}) one after the other. Patches of more than 480 MB are cut
    into several files, each patch whole in one of them, named as the parts of
    the data of a map ({!Parts}): [NAME.OLD.patches], [NAME.OLD.001.patches],
    ... A client which holds the old version asks for the index, once; when
    there is none (404) it updates without patches. Several old versions can
    have their patches to a new one.

    The routing cell pack ({!Route_pack}) has its own two files, made and found
    in the same way, from the identities of its manifests ({!undated}). Groups
    of profiles have copies of the same chunks: only the first, by number, has a
    patch, and the index names it for the others.

    {b Items.} The chunks of a manifest by number, then the pages of its index
    file: [chunks + p] for page [p]. An item of the new map has a patch or none
    (unchanged, or not worth one); a patch names its references, items of the
    old map. A client fetches the hashes from the manifests it has.

    {b The index}:

    {v
    offset  size
    0       8     magic "OSMPATCH"
    8       4     version, u32: 2
    12      4     H, u32: length of the head
    16      16    identity of the old manifest
    32      16    identity of the new manifest
    48      16    MD5 of the identities and the head
    64      H     the head
            ...   the blocks, one after the other
    v}

    The head, all uleb but the checksums: the number of parts of the patches and
    the length of each (hence the cut points; at least a byte each if there are
    several); the {e runs} of the new items, then those of the old ones: their
    number, then per run its kind ({!Chunk_unpack.code}) and its count of items
    (a kind not known: a client leaves the run alone); then for each block of
    256 new items: the length of the block (0: no patch), the bytes of its
    patches, and, unless it is empty, the first 4 bytes of its MD5.

    A block, per item, a uleb: 0, no patch; 1, the same bytes as an item before,
    whose patch is to be used: then its number (zigzag, from the number after
    the last one so named in the block, the first from 0); else the length of
    its patch plus one, then the number of references (uleb, 1 to 8) and each
    (zigzag, from the reference before it in the block, the first from 0). The
    patches are in the order of the items, those of a block after those of the
    blocks before, whatever the parts.

    So a client reads the head and the blocks of the items it needs, by range.
    The head takes 7 to 9 bytes a block: some 300 kB for the routing of the
    planet. The checksums only spare requests for nothing: what proves a chunk
    is its hash. *)

type t

type patch = {
  part : int;  (** The file of patches, 0 for the first. *)
  offset : int;  (** In this file. *)
  length : int;
  references : int list;  (** Old items, 1 to 8. *)
}

type item =
  | Patch of patch
  | Same_as of int
      (** The bytes of this item, before it: its patch if it has one. *)

val block_items : int
(** 256. *)

val index_name : data:string -> old_identity:string -> string
(** The name of the index, from the data file of the new manifest ([data]) and
    the 16 bytes of the identity. *)

val patches_name : data:string -> old_identity:string -> string
(** The name of the patches, or of their first part: {!Parts.part_url} gives the
    others. *)

val undated : data:string -> identity:string -> string
(** The [data] to give the two functions above when the data file keeps its name
    from a build to the next, as the routing's: with the identity of the new
    manifest in it. So the files are [NAME.NEW.OLD.patchidx] and
    [NAME.NEW.OLD.patches], and one never replaces another. *)

val fixed : int
(** The bytes before the head: 64. *)

val head_length : string -> int
(** From the first {!fixed} bytes at least.
    @raise Container.Format_error *)

val read : string -> t
(** The start of an index, up to the end of its head at least.
    @raise Container.Format_error *)

val old_identity : t -> string
val new_identity : t -> string

val patches_length : t -> float
(** Of all the parts. *)

val parts : t -> float array
(** Where the parts after the first begin in the patches taken as a whole
    ({!Parts}). *)

val kind : t -> int -> Chunk_unpack.kind option
(** Of a new item; [None] also if there is no such item. *)

val old_kind : t -> int -> Chunk_unpack.kind option

val block_of : int -> int
(** The block of a new item. *)

val block : t -> int -> (int * int) option
(** The range of a block in the index (offset, length); [None]: no patch in it,
    or no such block. *)

val read_block : t -> int -> string -> (int * item) list
(** What a block says, by item, from its bytes; the items without a patch left
    out.
    @raise Container.Format_error *)

(** {1 Writing} *)

type entry =
  | Nothing
  | Patched of { length : int; references : int list }
  | Same of int  (** An item before, which has a patch. *)

type writer
(** The index being made, an item after the other: in memory, its bytes only. *)

val writer : ?max_bytes:int -> unit -> writer
(** [max_bytes]: the longest part, below 2{^ 30} (the default).
    @raise Invalid_argument *)

val add : writer -> entry -> int
(** The entry of the next item. Returns the part that its patch goes to, at the
    end: the last one, or a new one when it does not fit there.
    @raise Invalid_argument
      if a patch is longer than a part, or on bad references. *)

val finish :
  writer ->
  old_identity:string ->
  new_identity:string ->
  old_runs:(Chunk_unpack.kind * int) list ->
  new_runs:(Chunk_unpack.kind * int) list ->
  string
(** The index.
    @raise Invalid_argument
      if the runs do not count the items added, or if the head is longer than a
      client accepts. *)
