(** The chunks of a map with their coding undone, to compare those of two builds
    of the map ({!Chunk_patch}): the streams of bits (Rice, BP32, the two bits
    of a triangle) and deflate make the bytes of two chunks differ everywhere
    after the first value that changed. Here every value is some whole bytes, in
    the order of the chunk, and the coding has no choice left: {!repack} gives
    the bytes of the chunk back, which its content hash proves.

    Unsigned LEB128 varints ([uleb]) and zigzag values, unless said otherwise.
    Native code and browser. *)

(** What the bytes are, and so how they are unpacked. The code is that of a
    patch set ({!Patch_set}): a code never changes meaning, and a client leaves
    alone those it does not know. *)
type kind =
  | Raw  (** As they are: the pages of an index file ({!Map_manifest}). *)
  | Geometry  (** The geometry prefix of a chunk of format 3. *)
  | Labels  (** A label chunk of format 2. *)
  | Tail
      (** The tail of a chunk of format 3, its metadata. A region downloaded
          does not have them: no patch is made of them. *)
  | Routing
      (** A chunk of the routing cell pack, format 9 or 7 ({!Route_unpack}). Its
          index pages are {!Raw}. *)

val code : kind -> int
val of_code : int -> kind option

val deflated : kind -> string -> (int * int) option
(** [Some (length, pos)] when the chunk must be inflated before {!unpack}: from
    the raw deflate stream at [pos], to its end, [length] bytes exactly.
    Inflating is the caller's: asynchronous in a browser.
    @raise Container.Format_error *)

val unpack : kind -> string -> string
(** The unpacked form of a chunk's bytes, or of what they inflate to
    ({!deflated}).

    {v
    Geometry
      flags        u8       1: route flags
      tier         u8
      header       7 f64    origin x, y, box min x, y, max x, y, quantum
      groups       uleb     their number, then per group: class, bucket + 16 * layout,
                            points, indices, features
      multi_parts  uleb     their number, then per entry: feature (from the entry before),
                            extra parts
      lengths      2 uleb   bytes of the topology, bytes of the triangle bits as stored
      part_lens    uleb
      routes       u8       per feature, if flagged
      anchors      zigzag   2 per feature
      deltas       zigzag   2 per other vertex
      topology     bytes
      bits         u8       per two bits, low ones first

    Labels (the body, Map_labels "Format 2")
      the body up to its ids, as it is; the anchors, then the deltas, zigzag; the texts

    Tail
      features     uleb
      feat_info    u8       per feature
      ids          bytes    feat_id_delta as it is

    Routing: see Route_unpack
    v}
    @raise Container.Format_error *)

val repack : kind -> string -> string
(** The bytes of the chunk, as stored (deflated again if it was).
    @raise Container.Format_error
      if they are not an unpacked chunk. Allocates in proportion to what it is
      given. *)
