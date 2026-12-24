(** The routing pack (M7; format 3, M8: one topology per profile group) and the
    routing cell pack (format 7, M10 phase 3: path-wise precomputed separator
    pieces, optional spatial index pages, SHA-256/128 content hashing). *)

type float32s = Container.float32s
type int32s = Container.int32s

type t = {
  frame : Map_pack.frame;
  profiles : string array;
  graph : string;  (** The OSMGRAPH file. *)
  groups : int array;  (** Group of each metric (profiles, then length). *)
  cchs : string array;  (** The OSMCCH file of each group. *)
  arc_edge : int32s;
  shape_first : int32s;
  shape_xy : float32s;
  snap_seg : int32s;
}

val magic : string
val version : int
val to_bytes : t -> bytes

type header = {
  h_frame : Map_pack.frame;
  h_profiles : string array;
  h_groups : int array;  (** Group of each metric. *)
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
    ["car;bicycle,foot,length"].
    @raise Failure otherwise. *)

(** {1 The routing pack in cells (format 7, M10 phase 3)}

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
    differs ([cch cell-split --name]), and its version is then 8 instead of 7: a
    client from before refuses it, and does not look for the chunks where they
    are not. The section without this version, or the version without it, is an
    error. *)

val cells_magic : string
val page_magic : string
val cells_version : int

val named_version : int
(** That of a manifest with [data_file]; its chunks and pages are still of
    {!cells_version}. *)

val hash_bytes : int

type chunk_meta = {
  ck_kind : int;
      (** 0: geometry, 1: separator piece, 2: piece metric, 3: cell. *)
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
  c_points : int;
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
(** Reads a format-7 root manifest ([OSMRCMAN], version 7, or 8 with
    [data_file]).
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
