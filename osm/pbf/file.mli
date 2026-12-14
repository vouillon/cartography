(** File layer: the sequence of [BlobHeader]/[Blob] pairs.

    A PBF file is a sequence of blobs, each preceded by a 4-byte big-endian
    length and a [BlobHeader]. The first blob is an [OSMHeader]; the others are
    [OSMData] blobs holding one [PrimitiveBlock] each. *)

type blob = {
  kind : string;  (** [BlobHeader.type]: ["OSMHeader"], ["OSMData"], ... *)
  offset : int;  (** File offset of the blob's length prefix. *)
  data : string;  (** The serialised [Blob] message, still compressed. *)
}

val max_header_size : int
(** 64 KiB, the format's limit on a [BlobHeader]. *)

val max_blob_size : int
(** 32 MiB, the format's limit on a [Blob], compressed or not. *)

val read_blob : In_channel.t -> blob option
(** Reads the next blob, or [None] at end of file.
    @raise Wire.Malformed if the file is truncated or a header is invalid. *)

val decompress : string -> string
(** The payload of a serialised [Blob]: raw or zlib-inflated.
    @raise Wire.Unsupported for other compressions.
    @raise Wire.Malformed on corrupt data or a size mismatch. *)

val read_header : In_channel.t -> Header.t
(** Reads the first blob, which must be an [OSMHeader], and decodes it. *)
