(** The routing pack (M7; format 5: one topology per profile group, M8, turn
    restrictions, u64 shape/segment indices, and 0.1 m i32 grid coordinates;
    formats 3 and 4 are still read) and the routing cell pack (format 9, M10
    phase 3: path-wise precomputed separator pieces, optional spatial index
    pages, SHA-256/128 content hashing). *)

type float32s = Container.float32s
type int32s = Container.int32s
type int64s = Container.int64s

type t = {
  frame : Map_pack.frame;
  profiles : string array;
  graph : string;  (** The OSMGRAPH file. *)
  groups : int array;
      (** Group of each metric: the profiles, then the length of the edges if
          the pack has that metric (it finds the shortest routes, and is not
          needed to tell the length of a route). *)
  time_metric : int array;
      (** For each metric, the one, of the same group, whose weights are the
          travel times: itself unless its costs count more than the time.
          Section [time_metric], optional: without it, every metric is its own.
      *)
  cchs : string array;  (** The OSMCCH file of each group. *)
  copies : (int32s * int32s) option array;
      (** Per group, the copies of vertices with which its topology obeys turn
          restrictions, if any: the vertex of each, and the arcs next to them
          ([copy_of:<g>], [copy_arcs:<g>]: [routing-rs/cch/src/copies.rs]). *)
  restrictions : int32s;
      (** The turn restrictions they are made from
          ([routing-rs/cch-build/src/turns.rs]); empty without any. *)
  arc_edge : int32s;
  shape_first : int64s;
  shape_xy : int32s;  (** Exact 0.1 m integer grid coordinates (x, y) pairs. *)
  snap_seg : int64s;
}

val magic : string
val version : int
val version_v4 : int
val version_v3 : int
val to_bytes : t -> bytes

type header = {
  h_frame : Map_pack.frame;
  h_profiles : string array;
  h_groups : int array;  (** Group of each metric. *)
  h_time_metric : int array;
  h_bytes : int;  (** File length. *)
  h_arcs : int;
  h_edges : int;
  h_shape_points : int;
  h_segments : int;
}

val read_header : Container.source -> header
(** What the client needs before handing the bytes to the runtime.
    @raise Container.Format_error *)

val read : Container.source -> t
(** The whole pack (tests).
    @raise Container.Format_error *)

val parse_groups : string -> string array -> int array
(** [parse_groups spec profiles]: the group of each metric from a spec such as
    ["car;bicycle,foot"]; with the length metric if the spec names [length].
    @raise Failure otherwise. *)

(** {1 The routing pack in cells (format 9, M10 phase 3)}

    Per profile group, its CCH is cut into self-contained cell chunks
    ([OSMRCELL]) and path-wise precomputed separator pieces ([OSMRSEPP] +
    per-metric [OSMRSEPM]), with edge geometry in shared chunks ([OSMRGEOM]), a
    small root manifest ([NAME.rcells], [OSMRCMAN]), and optional spatial index
    pages ([NAME.rcellsidx], [OSMRCPAG]). Every chunk and index page carries a
    16-byte [SHA-256/128] content hash.

    The files of the chunks and of the index are those next to the manifest with
    its own name, unless it names them: it then has a section [data_file] (u8),
    the name of the first file of chunks, [DATA.rchunks] ({!Parts.is_name}), the
    others being [DATA.001.rchunks]... ({!Parts}) and [DATA.rcellsidx]. So a new
    version is published under names of its own, as a map ([data_file] of
    {!Map_manifest}), and its manifest alone is replaced. Only the manifest
    differs ([cch cell-split --name]). Without turn restrictions, its version is
    then 8 instead of 7: a client from before refuses it, and does not look for
    the chunks where they are not. The section in version 7, or version 8
    without it, is an error. With turn restrictions the version is 9, with the
    section or without. *)

val cells_magic : string
val page_magic : string

val cells_version : int
(** 10: of a manifest with Layer 1 shortcut summaries/prefetch and Layer 2
    pre-unpacked transit chunks ([OSMRTRAN]), and of those chunks. *)

val v9_version : int
(** 9: of the manifest of a pack with turn restrictions (without transit), and
    of chunks with moved arcs. *)

val named_version : int
(** 8: of a manifest without turn restrictions, with [data_file]. No page or
    chunk has it. *)

val plain_version : int
(** 7: of a manifest without turn restrictions nor [data_file], of all the
    pages, and of the chunks without turn restrictions in all the packs. *)

val read_cells_container : magic:string -> Container.source -> Container.t
(** A page or a chunk of the pack in cells, of format 10, 9 or 7. *)

val hash_bytes : int

type chunk_meta = {
  ck_kind : int;
      (** 0: geometry, 1: separator piece, 2: piece metric, 3: cell, 4: transit.
      *)
  ck_arg0 : int;
  ck_arg1 : int;
  ck_offset : float;
  ck_length : int;
  ck_hash : string;  (** 16-byte SHA-256/128 digest. *)
}

type piece_info = {
  p_group : int;
  p_parent : int;  (** Global piece index, or -1 for a root piece. *)
  p_chunk : int;
  p_metric_chunks : int array;
  p_geom_chunks : int array;
  p_nodes : int;
  p_arcs : int;
}

type cell_info = {
  cl_rank_begin : int;
  cl_rank_end : int;
  cl_parent_piece : int;  (** Global piece index, or -1 if none. *)
  cl_bbox : float array;  (** 4 floats: min_x, min_y, max_x, max_y. *)
  cl_boxes : float array;  (** 4 floats per k-d leaf box. *)
  cl_mask : int;
  cl_nodes : int;
  cl_boundary : int;
  cl_chunk : int;
  cl_geom_chunks : int array;
  cl_tgeom_count : int;
      (** Leading entries in [cl_geom_chunks] used by [OSMRTRAN] (format 10). *)
  cl_transit_chunks : int array;
      (** Per metric slot of this cell's group (-1 if none), or empty for format
          < 10. *)
}

type page_dir = {
  pg_group : int;
  pg_first_cell : int;
  pg_cell_count : int;
  pg_bbox : float array;  (** 4 floats. *)
  pg_boxes : float array;  (** 4 floats per cover box. *)
  pg_mask : int;
  pg_offset : float;
  pg_length : int;
  pg_hash : string;  (** 16-byte SHA-256/128 digest. *)
}

type cells_manifest = {
  c_frame : Map_pack.frame;
  c_profiles : string array;
  c_metric_group : int array;
  c_time_metric : int array;  (** As in {!t}, from the same optional section. *)
  c_groups : int;
  c_group_first_piece : int array;
  c_group_pieces : int array;
  c_group_first_cell : int array;
  c_group_cells : int array;
  c_group_first_page : int array;
  c_group_pages : int array;
  c_pieces_arr : piece_info array;
  c_cells_arr : cell_info option array;
  c_pages : page_dir array;
  c_page_loaded : bool array;
  c_chunks : chunk_meta option array;
  c_pieces : int;
  c_cells : int;
  c_edges : int;
  c_points : float;
  c_max_edge_points : int;
  c_chunks_bytes : float;
  c_chunk_parts : float array;
      (** Optional strictly increasing cut points [B_1, B_2, ...] splitting
          [NAME.rchunks] into [NAME.rchunks], [NAME.001.rchunks], ...; empty
          when unsplit. *)
  c_data : string option;
      (** The name of the file of chunks, if the manifest gives it. *)
  c_index_bytes : float;
  c_bytes : int;  (** Root manifest length. *)
}

val read_cells_manifest : Container.source -> cells_manifest
(** Reads a root manifest ([OSMRCMAN], version 7, 8 or 9).
    @raise Container.Format_error *)

val cells_files : cells_manifest -> manifest:string -> string * string
(** The index file and the file of chunks (its first part), from the path or the
    URL of the manifest. The query of the URL is kept, except for the files that
    the manifest names. *)

val load_cells_page : cells_manifest -> int -> Container.source -> int list
(** Parses [OSMRCPAG] page [pg], installs its chunks and cells into the manifest
    in place, and returns the chunk ids present in the page.
    @raise Container.Format_error *)

val chunk_count : cells_manifest -> int
val chunk_meta : cells_manifest -> int -> chunk_meta option
val chunk_range : cells_manifest -> int -> float * int
val piece_ancestors : cells_manifest -> int -> int list
val piece_chunks : cells_manifest -> int -> int list
val cell_chunks : cells_manifest -> int -> int list

val pages_in_box :
  cells_manifest -> int -> float -> float -> float -> float -> int list
(** Pages of group [g] whose bounding box meets [x0, y0, x1, y1]. *)

val cells_in_box :
  cells_manifest -> int -> float -> float -> float -> float -> int list
(** Loaded cells of group [g] one of whose k-d segment boxes meets
    [x0, y0, x1, y1]. *)
