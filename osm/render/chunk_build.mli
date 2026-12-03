(** A chunked map (M6b): the manifest and the data file of an extract
    ({!Map_format.Map_manifest}, {!Map_format.Map_chunk}).

    For each tier ({!Tiers}): the tier table is built, then read in its order (Hilbert
    key, then OSM type, id and piece), with the triangles of the filled areas computed by
    an engine row function ({!Build.triangles}, the same as the M6a pack); features are
    projected to the frame (Mercator metres from the origin of {!Build.extent}, the frame
    of the M6a pack, so routing packs built for it overlay the map) and appended to the
    current chunk until it would exceed the target size (or 65,535 points, beyond which
    indices would not fit in 16 bits; a single larger feature gets a chunk of its own,
    with 32-bit indices); its size is estimated from the sections the fill option
    writes. A chunk is therefore a contiguous run of the tier's features,
    and a leaf of the tier's tree in the manifest. Each chunk is written at the next
    multiple of 64 bytes of the data file; its hash is BLAKE2b-128 of its bytes.

    The output depends only on the database's tables and the options: the same input
    gives byte-identical files. *)

open Engine

type fill =
  | Triangles  (** Triangle indices (build-time ear clipping). *)
  | Triangles_coded
      (** The same triangles coded with two bits each ({!Map_format.Tri_codec}), decoded
          to indices on the client. *)
  | Stencil  (** Rings only (stencil-then-cover on the client, no triangulation). *)
  | Both  (** Triangle indices and rings. *)
  | All  (** Triangle indices, coded triangles and rings (for comparisons). *)

type options = {
  target_bytes : int;  (** Chunk size to aim for (default 128 KB). *)
  fill : fill;  (** Default [Triangles]. *)
  fanout : int;  (** Of the chunk tree (default 16). *)
  tiers : Tiers.tier array;  (** Default {!Tiers.defaults}. *)
}

val default_options : options

type tier_stats = {
  tier : Tiers.stats;
  chunks : int;
  bytes : int;  (** Sum of the chunks' lengths. *)
  chunk_sizes : int array;  (** Sorted. *)
  features : int;
  points : int;  (** Including closing and break points. *)
  triangles : int;
  rings : int;
  point_bytes : int;
  index_bytes : int;
  ring_bytes : int;
  feature_bytes : int;
  coded_bytes : int;  (** Sections [tri_topology] and [tri_bits]. *)
  coded_features : int;  (** Features with triangles, coded. *)
  explicit_features : (Map_format.Tri_codec.failure * int) list;
      (** Features with triangles the codec left as explicit indices, by reason. *)
  tier_seconds : float;  (** CPU of the tier table (classification, simplification, sort). *)
  chunk_seconds : float;  (** CPU of the chunks, triangulation included. *)
  triangulation_seconds : float;
}

val build :
  ?options:options -> Db.t -> Build.tables -> manifest:string -> data:string -> Map_format.Map_manifest.t * tier_stats array
(** Writes the data file and the manifest (whose [data] is the data file's base name, so
    both go to the same directory), and the tier tables [render/tier<k>] to the
    database. *)

val point_layout : cls:int -> closed:bool -> int array -> int
(** [point_layout ~cls ~closed parts]: the number of points a feature takes in a chunk:
    rings of a class with a stroke and polylines are followed by a break point, rings
    are closed again when the class has a stroke. *)
