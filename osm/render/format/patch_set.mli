(** The patches from one version of a map to the next ([osmq map-patch]).

    A release makes patches from the version before it only: a {e step}. A
    client several versions behind applies those of several steps in a row;
    which ones is what {!Patch_chain} says, and {!Patch_plan} chooses the
    patches to fetch.

    The files of a step are next to the data of the new map, named after it and
    the identity of the manifest of the old one (what the offline store calls
    the version held: the first 16 bytes of the SHA-256 of the manifest, in
    hexadecimal):

    - [NAME.OLD.patchidx], the index;
    - [NAME.OLD.patches], the patches ({!Chunk_patch}) one after the other;
    - [NAME.OLD.aside.patches], if there are any: patches of some of the same
      items that need fewer old ones, for the clients that lack the others (at
      the edge of a region). They are apart so that the first ones are fetched
      by long ranges.

    Patches of more than 480 MB are cut into several files, each patch whole in
    one of them, named as the parts of the data of a map ({!Parts}):
    [NAME.OLD.patches], [NAME.OLD.001.patches], ...

    The routing cell pack ({!Route_pack}) has its own files, made and found in
    the same way, from the identities of its manifests ({!undated}). Groups of
    profiles have copies of the same chunks: only the first, by number, has a
    patch, and the index names it for the others.

    {b Items.} The chunks of a manifest by number, then the pages of its index
    file: [chunks + p] for page [p]. The index says where the bytes of each item
    of the new version come from: an item of the old one, unchanged, or a patch,
    which names its references, items of the old one. So a client can go through
    a version whose manifest it does not have. Those of the versions it has give
    the hashes.

    {b The index}:

    {v
    offset  size
    0       8     magic "OSMPATCH"
    8       4     version, u32: 3
    12      4     H, u32: length of the head
    16      16    identity of the old manifest
    32      16    identity of the new manifest
    48      16    MD5 of the identities and the head
    64      H     the head
            ...   the directory: its pages, one after the other
            ...   the blocks, one after the other
    v}

    The items are in {e blocks} of 256, and the blocks in pages of the
    directory, 256 in each. All numbers are uleb but the checksums, the first 4
    bytes of an MD5.

    The head: the number of parts of the patches and the length of each (hence
    the cut points; at least a byte each if there are several); the same for the
    patches aside (0 parts: none); the {e runs} of the new items, then those of
    the old ones: their number, then per run its kind ({!Chunk_unpack.code}) and
    its count of items (a kind not known: a client leaves the run alone); then
    per page of the directory: its length, the bytes of its blocks, of their
    patches and of those aside, and its checksum.

    A page of the directory, per block: its length (0: nothing known of its
    items), the bytes of its patches, of those aside and, unless it is empty,
    its checksum.

    A block: entries, each of which begins with a number [t]. By [t mod 4], with
    [n = t / 4]:

    - 0: [n + 1] items of which nothing is known: to be fetched whole;
    - 1: [n + 1] items unchanged: then the number of the old item of the first,
      those of the others follow it;
    - 2: [n + 1] items with the same bytes as others before them in the new
      version, which have a patch: then the number of that of the first, those
      of the others follow it;
    - 3: one item with a patch, which has [n mod 8 + 1] references, and [n / 8]
      patches aside: then the length of its patch and each reference; then for
      each patch aside its length and which of the references it is made from,
      only one (0: the first).

    The number of an old item is a zigzag, from the one after the last named in
    the block, the first from the number of the first item of the block; that of
    a copy, in the same way, from the one after the last named so. The patches
    are in the order of the items, whatever the parts, and so are those aside.

    So a client reads the head, then the pages of the directory and the blocks
    of the items it needs, by range. For the 7 million items of the routing of
    the planet, the head takes 2 kB and the directory 250 kB. The checksums only
    spare requests for nothing: what proves a chunk is its hash. *)

type t

type patch = {
  aside : bool;  (** In the files of patches aside. *)
  part : int;  (** The file of patches, 0 for the first. *)
  offset : int;  (** In this file. *)
  length : int;
  references : int list;  (** Old items, 1 to 8. *)
}

type item =
  | Unchanged of int  (** The bytes of this old item. *)
  | Same_as of int  (** The bytes of this item, before it, which has a patch. *)
  | Patch of patch * patch list
      (** Its patch, then those aside, each made from one of its references. *)

val block_items : int
(** 256. *)

val max_part : int
(** The most bytes of a part, and of an index: below 2{^ 30}. *)

val hex : string -> string
(** An identity as in the names of files. *)

val index_name : data:string -> old_identity:string -> string
(** The name of the index, from the data file of the new manifest ([data]) and
    the 16 bytes of the identity. *)

val patches_name : data:string -> old_identity:string -> string
(** The name of the patches, or of their first part: {!Parts.part_url} gives the
    others. *)

val aside_name : data:string -> old_identity:string -> string
(** The same for the patches aside. *)

val undated : data:string -> identity:string -> string
(** The [data] to give the two functions above when the data file may keep its
    name from a build to the next, as the routing's when its manifest does not
    name it ({!Route_pack}): with the identity of the new manifest in it. So the
    files are [NAME.NEW.OLD.patchidx], [NAME.NEW.OLD.patches]..., and one never
    replaces another. *)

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

val length : t -> int
(** Of the whole index. *)

val patches_length : t -> aside:bool -> float
(** Of all the parts. *)

val parts : t -> aside:bool -> float array
(** Where the parts after the first begin in the patches taken as a whole
    ({!Parts}). *)

val kind : t -> int -> Chunk_unpack.kind option
(** Of a new item; [None] also if there is no such item. *)

val old_kind : t -> int -> Chunk_unpack.kind option

val block_of : int -> int
(** The block of a new item. *)

val page_of : int -> int
(** The page of the directory where a block is. *)

val page : t -> int -> (int * int) option
(** The range of a page of the directory in the index (offset, length); [None]:
    no such page. *)

type page

val read_page : t -> int -> string -> page
(** From its bytes.
    @raise Container.Format_error *)

val block : page -> int -> (int * int) option
(** The range of a block of this page in the index; [None]: nothing known of its
    items, or not in this page. *)

val read_block : t -> page -> int -> string -> (int * item) list
(** What a block says, by item, from its bytes; the items of which nothing is
    known left out.
    @raise Container.Format_error *)

(** {1 Writing} *)

type entry =
  | Nothing
  | Old of int  (** Unchanged: this old item. *)
  | Patched of {
      length : int;
      references : int list;
      aside : (int * int) list;
          (** The patches aside: length, position of the reference; at most 3.
          *)
    }
  | Same of int  (** An item before, which has a patch. *)

type writer
(** The index being made, an item after the other: in memory, its bytes only. *)

val writer : ?max_bytes:int -> unit -> writer
(** [max_bytes]: the longest part, at most {!max_part} (the default).
    @raise Invalid_argument *)

val add : writer -> entry -> int * int list
(** The entry of the next item. Returns the part that its patch goes to, at the
    end, and that of each of those aside: the last one, or a new one when it
    does not fit there.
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
