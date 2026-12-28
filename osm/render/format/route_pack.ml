open Bigarray

type float32s = Container.float32s
type int32s = Container.int32s
type int64s = Container.int64s

type t = {
  frame : Map_pack.frame;
  profiles : string array;
  graph : string;
  groups : int array;
  time_metric : int array;
  cchs : string array;
  copies : (int32s * int32s) option array;
  restrictions : int32s;
  arc_edge : int32s;
  shape_first : int64s;
  shape_xy : int32s;
  snap_seg : int64s;
}

let magic = "OSMROUTE"
let version = 5
let version_v4 = 4
let version_v3 = 3

(* The version of a container (0 when it is too short to have one). *)
let version_of (src : Container.source) =
  if src.length < 12 then 0
  else Int32.to_int (String.get_int32_le (src.sub_string ~pos:8 ~len:4) 0)

let older =
  "an older routing pack (format 1: one topology for every profile; 2: its \
   cells); rebuild it with osmq routing-pack (format 5: one topology per \
   profile group, turn restrictions, u64 shape/segment indices, 0.1 m i32 \
   coordinates)"

let fail fmt = Printf.ksprintf (fun s -> raise (Container.Format_error s)) fmt

let to_bytes t =
  let names =
    String.concat "" (Array.to_list (Array.map (fun s -> s ^ "\n") t.profiles))
  in
  Container.to_bytes ~magic ~version
    ([
       ( "frame",
         Container.F64
           (Array1.of_array float64 c_layout (Map_pack.frame_floats t.frame)) );
       ("profiles", Bytes names);
       ("graph", Bytes t.graph);
       ( "groups",
         U32 (Array1.of_array int32 c_layout (Array.map Int32.of_int t.groups))
       );
       ( "time_metric",
         U32
           (Array1.of_array int32 c_layout
              (Array.map Int32.of_int t.time_metric)) );
     ]
    @ List.concat
        (List.mapi
           (fun g c ->
             (Printf.sprintf "cch:%d" g, Container.Bytes c)
             ::
             (match t.copies.(g) with
             | None -> []
             | Some (copy_of, arcs) ->
                 [
                   (Printf.sprintf "copy_of:%d" g, Container.U32 copy_of);
                   (Printf.sprintf "copy_arcs:%d" g, U32 arcs);
                 ]))
           (Array.to_list t.cchs))
    @ (if Array1.dim t.restrictions = 0 then []
       else [ ("restrictions", Container.U32 t.restrictions) ])
    @ [
        ("arc_edge", Container.U32 t.arc_edge);
        ("shape_first", U64 t.shape_first);
        ("shape_xy", I32 t.shape_xy);
        ("snap_seg", U64 t.snap_seg);
      ])

type header = {
  h_frame : Map_pack.frame;
  h_profiles : string array;
  h_groups : int array;
  h_time_metric : int array;
  h_bytes : int;
  h_arcs : int;
  h_edges : int;
  h_shape_points : int;
  h_segments : int;
}

let count c name dtype =
  match Container.find c name with
  | None -> fail "missing section %s" name
  | Some e when Container.dtype_code e.dtype <> Container.dtype_code dtype ->
      fail "section %s: element type %s" name (Container.dtype_name e.dtype)
  | Some e -> e.count

let profiles_of c =
  match String.split_on_char '\n' (Container.bytes c "profiles") with
  | [] -> [||]
  | l -> Array.of_list (List.filteri (fun i _ -> i < List.length l - 1) l)

let groups_of c profiles =
  let n = Array.length profiles in
  let a = Container.u32s c "groups" in
  let metrics = Array1.dim a in
  if metrics <> n && metrics <> n + 1 then
    fail "groups: %d values for %d profiles" metrics n;
  let g = Array.init metrics (fun i -> Container.to_u32 a.{i}) in
  if Array.exists (fun x -> x < 0 || x >= n) (Array.sub g 0 n) then
    fail "groups: group out of range";
  let ng = Array.fold_left max (-1) (Array.sub g 0 n) + 1 in
  for i = 0 to ng - 1 do
    if not (Array.exists (( = ) i) (Array.sub g 0 n)) then
      fail "groups: group %d has no profile" i
  done;
  if metrics > n && (ng = 0 || g.(n) >= ng) then
    fail "groups: the length metric in no group";
  g

let group_count groups = Array.fold_left max (-1) groups + 1

(* The section [time_metric], of the metrics of the groups [groups]. *)
let time_metric_of c groups =
  let n = Array.length groups in
  match Container.find c "time_metric" with
  | None -> Array.init n Fun.id
  | Some _ ->
      let a = Container.u32s c "time_metric" in
      if Array1.dim a <> n then
        fail "time_metric: %d values for %d metrics" (Array1.dim a) n;
      Array.init n (fun k ->
          let t = Container.to_u32 a.{k} in
          if t >= n || groups.(t) <> groups.(k) then
            fail "time_metric: that of metric %d is not in its group" k;
          t)

let open_route_container (src : Container.source) =
  let v =
    match version_of src with
    | v when v = version_v3 || v = version_v4 -> v
    | _ -> version
  in
  (v, Container.read ~older ~magic ~version:v src)

let read_header_from v c (src : Container.source) =
  let frame = Map_pack.frame_of_floats (Container.f64s c "frame") in
  let profiles = profiles_of c in
  let groups = groups_of c profiles in
  ignore (count c "graph" Container.U8);
  for g = 0 to group_count groups - 1 do
    ignore (count c (Printf.sprintf "cch:%d" g) Container.U8)
  done;
  let legacy = v < version in
  let idx_dt : Container.dtype = if legacy then U32 else U64 in
  let xy_dt : Container.dtype = if legacy then F32 else I32 in
  let edges = count c "shape_first" idx_dt - 1
  and points = count c "shape_xy" xy_dt in
  if edges < 0 then fail "shape_first: empty";
  if points mod 2 <> 0 then fail "shape_xy: odd length";
  {
    h_frame = frame;
    h_profiles = profiles;
    h_groups = groups;
    h_time_metric = time_metric_of c groups;
    h_bytes = src.length;
    h_arcs = count c "arc_edge" U32;
    h_edges = edges;
    h_shape_points = points / 2;
    h_segments = count c "snap_seg" idx_dt;
  }

let read_header (src : Container.source) =
  let v, c = open_route_container src in
  read_header_from v c src

let widen_u32 (a : int32s) =
  let n = Array1.dim a in
  let out = Array1.create int64 c_layout n in
  for i = 0 to n - 1 do
    Array1.unsafe_set out i
      (Int64.logand (Int64.of_int32 (Array1.unsafe_get a i)) 0xFFFF_FFFFL)
  done;
  out

let quantise_f32s (a : float32s) =
  let n = Array1.dim a in
  let out = Array1.create int32 c_layout n in
  for i = 0 to n - 1 do
    let v = Array1.unsafe_get a i in
    let q = Float.round (v *. 10.) in
    if (not (Float.is_finite q)) || q <. -2147483648. || q >. 2147483647. then
      fail "shape_xy: coordinate %g out of i32 0.1 m grid range" v;
    Array1.unsafe_set out i (Int32.of_float q)
  done;
  out

let read (src : Container.source) =
  let v, c = open_route_container src in
  let h = read_header_from v c src in
  let u32s_opt name =
    Option.map (fun _ -> Container.u32s c name) (Container.find c name)
  in
  let shape_first, shape_xy, snap_seg =
    if v < version then
      ( widen_u32 (Container.u32s c "shape_first"),
        quantise_f32s (Container.f32s c "shape_xy"),
        widen_u32 (Container.u32s c "snap_seg") )
    else
      ( Container.u64s c "shape_first",
        Container.i32s c "shape_xy",
        Container.u64s c "snap_seg" )
  in
  let t =
    {
      frame = h.h_frame;
      profiles = h.h_profiles;
      graph = Container.bytes c "graph";
      groups = h.h_groups;
      time_metric = h.h_time_metric;
      cchs =
        Array.init (group_count h.h_groups) (fun g ->
            Container.bytes c (Printf.sprintf "cch:%d" g));
      copies =
        Array.init (group_count h.h_groups) (fun g ->
            match
              ( u32s_opt (Printf.sprintf "copy_of:%d" g),
                u32s_opt (Printf.sprintf "copy_arcs:%d" g) )
            with
            | None, None -> None
            | Some copy_of, Some arcs -> Some (copy_of, arcs)
            | _ -> fail "copy_of:%d: without copy_arcs, or the reverse" g);
      restrictions =
        Option.value (u32s_opt "restrictions")
          ~default:(Array1.create int32 c_layout 0);
      arc_edge = Container.u32s c "arc_edge";
      shape_first;
      shape_xy;
      snap_seg;
    }
  in
  let np = Int64.of_int h.h_shape_points in
  if
    (not (Int64.equal t.shape_first.{0} 0L))
    || not (Int64.equal t.shape_first.{h.h_edges} np)
  then fail "shape_first: does not span shape_xy";
  for e = 0 to h.h_edges - 1 do
    if Int64.compare (Int64.sub t.shape_first.{e + 1} t.shape_first.{e}) 2L < 0
    then fail "edge %d: fewer than 2 points" e
  done;
  let get32 a i = Container.to_u32 a.{i} in
  for a = 0 to h.h_arcs - 1 do
    if get32 t.arc_edge a >= 2 * h.h_edges then
      fail "arc_edge.{%d}: no such edge" a
  done;
  t

let parse_groups spec profiles =
  let n = Array.length profiles in
  let groups = Array.make (n + 1) (-1) in
  let parts =
    List.filter
      (fun s -> not (String.equal s ""))
      (String.split_on_char ';' spec)
  in
  List.iteri
    (fun g names ->
      List.iter
        (fun name ->
          let k =
            if String.equal name "length" then n
            else
              match Array.find_index (String.equal name) profiles with
              | Some k -> k
              | None -> failwith (Printf.sprintf "--groups: no profile %s" name)
          in
          if groups.(k) >= 0 then
            failwith (Printf.sprintf "--groups: %s twice" name);
          groups.(k) <- g)
        (String.split_on_char ',' names))
    parts;
  Array.iteri
    (fun k g ->
      if k < n && g < 0 then
        failwith
          (Printf.sprintf "--groups: profile %s in no group" profiles.(k)))
    groups;
  List.iteri
    (fun g _ ->
      if not (Array.exists (( = ) g) (Array.sub groups 0 n)) then
        failwith "--groups: a group without a profile")
    parts;
  if groups.(n) < 0 then Array.sub groups 0 n else groups

(* ---- The pack in cells (formats 7 to 10) ---- *)

let cells_magic = "OSMRCMAN"
let page_magic = "OSMRCPAG"
let cells_version = 10
let v9_version = 9
let named_version = 8
let plain_version = 7
let hash_bytes = 16

let cells_older =
  "an older routing pack in cells (formats 2 to 6); rebuild it with osmq \
   routing-pack --cells, or osmq routing-pack then cch cells (format 10)"

type chunk_meta = {
  ck_kind : int;
  ck_arg0 : int;
  ck_arg1 : int;
  ck_offset : float;
  ck_length : int;
  ck_hash : string;
}

type piece_info = {
  p_group : int;
  p_parent : int;
  p_chunk : int;
  p_metric_chunks : int array;
  p_geom_chunks : int array;
  p_nodes : int;
  p_arcs : int;
}

type cell_info = {
  cl_rank_begin : int;
  cl_rank_end : int;
  cl_parent_piece : int;
  cl_bbox : float array;
  cl_boxes : float array;
  cl_mask : int;
  cl_nodes : int;
  cl_boundary : int;
  cl_chunk : int;
  cl_geom_chunks : int array;
  cl_tgeom_count : int;
  cl_transit_chunks : int array;
}

type page_dir = {
  pg_group : int;
  pg_first_cell : int;
  pg_cell_count : int;
  pg_bbox : float array;
  pg_boxes : float array;
  pg_mask : int;
  pg_offset : float;
  pg_length : int;
  pg_hash : string;
}

type cells_manifest = {
  c_frame : Map_pack.frame;
  c_profiles : string array;
  c_metric_group : int array;
  c_time_metric : int array;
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
  c_data : string option;
  c_index_bytes : float;
  c_bytes : int;
}

let get_u32 c name n =
  let a = Container.u32s c name in
  if n >= 0 && Array1.dim a <> n then
    fail "section %s: %d elements, expected %d" name (Array1.dim a) n;
  Array.init (Array1.dim a) (fun i -> Container.to_u32 a.{i})

let get_u32_opt c name n =
  let a = Container.u32s c name in
  if n >= 0 && Array1.dim a <> n then
    fail "section %s: %d elements, expected %d" name (Array1.dim a) n;
  Array.init (Array1.dim a) (fun i ->
      if Int32.equal a.{i} (-1l) then -1 else Container.to_u32 a.{i})

let u32_float (x : int32) =
  let f = Int32.to_float x in
  if f <. 0. then f +. 4294967296. else f

let u64_of_lo_hi (lo : int32) (hi : int32) =
  u32_float lo +. (u32_float hi *. 4294967296.)

let parse_chunk_table c ~total_chunks ~chunks_bytes ~chunk_parts =
  let ids = get_u32 c "chunk_id" (-1) in
  let n = Array.length ids in
  let kinds = Container.bytes c "chunk_kind" in
  if String.length kinds <> n then fail "chunk_kind: wrong length";
  let arg0 = get_u32 c "chunk_arg0" n in
  let arg1 = get_u32 c "chunk_arg1" n in
  let offsets = Container.f64s c "chunk_offset" in
  if Array1.dim offsets <> n then fail "chunk_offset: wrong length";
  let lens = get_u32 c "chunk_len" n in
  let hashes = Container.bytes c "chunk_hash" in
  if String.length hashes <> hash_bytes * n then fail "chunk_hash: wrong length";
  Array.init n (fun i ->
      let id = ids.(i) in
      if id < 0 || id >= total_chunks then fail "chunk_id %d out of range" id;
      let off = offsets.{i} and len = lens.(i) in
      if off <. 0. || off +. float len >. chunks_bytes then
        fail "chunk %d past chunks file" id;
      if
        Array.length chunk_parts > 0
        && not
             (Parts.check_span ~total:chunks_bytes chunk_parts ~offset:off
                ~length:len)
      then fail "chunk %d crosses a chunk_parts boundary" id;
      ( id,
        {
          ck_kind = Char.code kinds.[i];
          ck_arg0 = arg0.(i);
          ck_arg1 = arg1.(i);
          ck_offset = off;
          ck_length = len;
          ck_hash = String.sub hashes (hash_bytes * i) hash_bytes;
        } ))

let parse_cells_sections c m ~total_chunks =
  let ranks = get_u32 c "cell_rank" (2 * m) in
  let parent_piece = get_u32_opt c "cell_parent_piece" m in
  let bbox = Container.f32s c "cell_bbox" in
  if Array1.dim bbox <> 4 * m then fail "cell_bbox: wrong length";
  let box_first = get_u32 c "cell_box_first" (m + 1) in
  let boxes = Container.f32s c "cell_boxes" in
  if Array1.dim boxes <> 4 * box_first.(m) then
    fail "cell_box_first: does not span cell_boxes";
  let mask = get_u32 c "cell_mask" m in
  let stats = get_u32 c "cell_stats" (4 * m) in
  let cell_chunk = get_u32 c "cell_chunk" m in
  let geom_first = get_u32 c "cell_geom_first" (m + 1) in
  let geom_chunks = get_u32 c "cell_geom_chunk" (-1) in
  if geom_first.(m) <> Array.length geom_chunks then
    fail "cell_geom_first: does not span cell_geom_chunk";
  let transit_secs =
    let has_tf = Option.is_some (Container.find c "cell_transit_first") in
    let has_tc = Option.is_some (Container.find c "cell_transit_chunk") in
    let has_tg = Option.is_some (Container.find c "cell_tgeom_count") in
    if has_tf || has_tc || has_tg then begin
      if not (has_tf && has_tc && has_tg) then
        fail "partial cell transit sections";
      let tf = get_u32 c "cell_transit_first" (m + 1) in
      let tc = get_u32_opt c "cell_transit_chunk" (-1) in
      if tf.(0) <> 0 || tf.(m) <> Array.length tc then
        fail "cell_transit_first: wrong length";
      let tgc = get_u32 c "cell_tgeom_count" m in
      Some (tf, tc, tgc)
    end
    else None
  in
  Array.init m (fun i ->
      let ch = cell_chunk.(i) in
      if ch < 0 || ch >= total_chunks then fail "cell_chunk %d out of range" ch;
      let b0 = box_first.(i) and b1 = box_first.(i + 1) in
      if b0 > b1 then fail "cell_box_first: decreasing";
      let g0 = geom_first.(i) and g1 = geom_first.(i + 1) in
      if g0 > g1 then fail "cell_geom_first: decreasing";
      let gcs = Array.sub geom_chunks g0 (g1 - g0) in
      Array.iter
        (fun gc ->
          if gc < 0 || gc >= total_chunks then
            fail "cell_geom_chunk %d out of range" gc)
        gcs;
      let cl_tgeom_count, cl_transit_chunks =
        match transit_secs with
        | None -> (0, [||])
        | Some (tf, tc, tgc) ->
            let cnt = tgc.(i) in
            if cnt < 0 || cnt > Array.length gcs then
              fail "cell_tgeom_count %d out of range" cnt;
            let t0 = tf.(i) and t1 = tf.(i + 1) in
            if t0 < 0 || t0 > t1 || t1 > Array.length tc then
              fail "cell_transit_first: out of range";
            let tcs = Array.sub tc t0 (t1 - t0) in
            Array.iter
              (fun x ->
                if x < -1 || x >= total_chunks then
                  fail "cell_transit_chunk %d out of range" x)
              tcs;
            (cnt, tcs)
      in
      {
        cl_rank_begin = ranks.(2 * i);
        cl_rank_end = ranks.((2 * i) + 1);
        cl_parent_piece = parent_piece.(i);
        cl_bbox = Array.init 4 (fun j -> bbox.{(4 * i) + j});
        cl_boxes = Array.init (4 * (b1 - b0)) (fun j -> boxes.{(4 * b0) + j});
        cl_mask = mask.(i);
        cl_nodes = stats.(4 * i);
        cl_boundary = stats.((4 * i) + 1);
        cl_chunk = ch;
        cl_geom_chunks = gcs;
        cl_tgeom_count;
        cl_transit_chunks;
      })

let data_ext = ".rchunks"

let is_data_name s =
  Parts.is_name s
  && Filename.check_suffix s data_ext
  && String.length s > String.length data_ext
  && String.is_valid_utf_8 s

let read_cells_manifest (src : Container.source) =
  let version =
    match version_of src with
    | v when v = plain_version || v = named_version || v = v9_version -> v
    | _ -> cells_version
  in
  let c = Container.read ~older:cells_older ~magic:cells_magic ~version src in
  let data =
    let present = Option.is_some (Container.find c "data_file") in
    (* An older client would not see it, and read other files. *)
    if present && version = plain_version then
      fail "data_file: in a manifest of version %d" version;
    if present || version = named_version then begin
      let s = Container.bytes c "data_file" in
      if not (is_data_name s) then fail "data_file: not a name: %S" s;
      Some s
    end
    else None
  in
  let frame = Map_pack.frame_of_floats (Container.f64s c "frame") in
  let profiles = profiles_of c in
  let sizes_raw = Container.u32s c "sizes" in
  if Array1.dim sizes_raw <> 16 then
    fail "section sizes: %d elements, expected 16" (Array1.dim sizes_raw);
  let sz i = Container.to_u32 sizes_raw.{i} in
  let metrics = sz 3 in
  if metrics <> Array.length profiles && metrics <> Array.length profiles + 1
  then fail "sizes: metric count";
  let ng = sz 5
  and ns = sz 6
  and nm = sz 7
  and nc = sz 9
  and nrc = sz 10
  and npg = sz 11 in
  (* The limits of the runtime (cells.rs): no more is allocated for a damaged file. *)
  if
    ng >= 1 lsl 20
    || ns >= 1 lsl 22
    || nm >= 1 lsl 24
    || nc >= 1 lsl 26
    || nrc > nc
    || npg >= 1 lsl 20
  then fail "sizes: too large";
  let index_bytes = u64_of_lo_hi sizes_raw.{12} sizes_raw.{13}
  and chunks_bytes = u64_of_lo_hi sizes_raw.{14} sizes_raw.{15} in
  let metric_group = get_u32 c "metric_group" metrics in
  let group = get_u32 c "group" (8 * ng) in
  let g_first_piece = Array.init ng (fun g -> group.((8 * g) + 1))
  and g_pieces = Array.init ng (fun g -> group.((8 * g) + 2))
  and g_first_cell = Array.init ng (fun g -> group.((8 * g) + 3))
  and g_cells = Array.init ng (fun g -> group.((8 * g) + 4))
  and g_first_page = Array.init ng (fun g -> group.((8 * g) + 5))
  and g_pages = Array.init ng (fun g -> group.((8 * g) + 6)) in
  let p_parent = get_u32_opt c "piece_parent" ns in
  let p_nodes = get_u32 c "piece_nodes" ns in
  let p_arcs = get_u32 c "piece_arcs" ns in
  let p_chunk = get_u32 c "piece_chunk" ns in
  let pm_first = get_u32 c "piece_metric_first" (ns + 1) in
  let pm_chunk = get_u32 c "piece_metric_chunk" (-1) in
  if pm_first.(ns) <> Array.length pm_chunk then
    fail "piece_metric_first: wrong length";
  let pg_first = get_u32 c "piece_geom_first" (ns + 1) in
  let pg_chunk = get_u32 c "piece_geom_chunk" (-1) in
  if pg_first.(ns) <> Array.length pg_chunk then
    fail "piece_geom_first: wrong length";
  let piece_group p =
    let g = ref 0 in
    for i = 0 to ng - 1 do
      if g_first_piece.(i) <= p && p < g_first_piece.(i) + g_pieces.(i) then
        g := i
    done;
    !g
  in
  let pieces_arr =
    Array.init ns (fun p ->
        {
          p_group = piece_group p;
          p_parent = p_parent.(p);
          p_chunk = p_chunk.(p);
          p_metric_chunks =
            Array.sub pm_chunk pm_first.(p) (pm_first.(p + 1) - pm_first.(p));
          p_geom_chunks =
            Array.sub pg_chunk pg_first.(p) (pg_first.(p + 1) - pg_first.(p));
          p_nodes = p_nodes.(p);
          p_arcs = p_arcs.(p);
        })
  in
  let chunk_parts =
    match Container.find c "chunk_parts" with
    | None -> [||]
    | Some _ ->
        let pf = Container.f64s c "chunk_parts" in
        let n = Array1.dim pf in
        if n = 0 then fail "chunk_parts: empty";
        let arr = Array.init n (fun i -> pf.{i}) in
        (match Parts.check ~total:chunks_bytes arr with
        | Ok () -> ()
        | Error msg -> fail "chunk_parts: %s" msg);
        arr
  in
  let chunks = Array.make nc None in
  let root_entries =
    parse_chunk_table c ~total_chunks:nc ~chunks_bytes ~chunk_parts
  in
  if Array.length root_entries <> nrc then
    fail "chunk_id: %d root chunks, expected %d" (Array.length root_entries) nrc;
  Array.iter (fun (id, meta) -> chunks.(id) <- Some meta) root_entries;
  let pages =
    if npg = 0 then [||]
    else
      let pg_group = get_u32 c "page_group" npg in
      let pg_cells = get_u32 c "page_cells" (2 * npg) in
      let pg_bbox = Container.f32s c "page_bbox" in
      if Array1.dim pg_bbox <> 4 * npg then fail "page_bbox: wrong length";
      let pg_box_opt =
        match Container.find c "page_box_first" with
        | None -> None
        | Some _ ->
            let bf = get_u32 c "page_box_first" (npg + 1) in
            let bx = Container.f32s c "page_boxes" in
            if Array1.dim bx <> 4 * bf.(npg) then
              fail "page_boxes: wrong length";
            Some (bf, bx)
      in
      let pg_mask = get_u32 c "page_mask" npg in
      let pg_off = Container.f64s c "page_offset" in
      if Array1.dim pg_off <> npg then fail "page_offset: wrong length";
      let pg_len = get_u32 c "page_len" npg in
      let pg_hash = Container.bytes c "page_hash" in
      if String.length pg_hash <> hash_bytes * npg then
        fail "page_hash: wrong length";
      Array.init npg (fun i ->
          let off = pg_off.{i} and len = pg_len.(i) in
          if off <. 0. || off +. float len >. index_bytes then
            fail "page %d past index file" i;
          let bbox = Array.init 4 (fun j -> pg_bbox.{(4 * i) + j}) in
          let boxes =
            match pg_box_opt with
            | Some (bf, bx) ->
                let b0 = bf.(i) and b1 = bf.(i + 1) in
                Array.init (4 * (b1 - b0)) (fun j -> bx.{(4 * b0) + j})
            | None -> if bbox.(0) <=. bbox.(2) then bbox else [||]
          in
          {
            pg_group = pg_group.(i);
            pg_first_cell = pg_cells.(2 * i);
            pg_cell_count = pg_cells.((2 * i) + 1);
            pg_bbox = bbox;
            pg_boxes = boxes;
            pg_mask = pg_mask.(i);
            pg_offset = off;
            pg_length = len;
            pg_hash = String.sub pg_hash (hash_bytes * i) hash_bytes;
          })
  in
  let cells_arr = Array.make nm None in
  if npg = 0 && nm > 0 then begin
    let inline = parse_cells_sections c nm ~total_chunks:nc in
    Array.iteri (fun i ci -> cells_arr.(i) <- Some ci) inline
  end;
  {
    c_frame = frame;
    c_profiles = profiles;
    c_metric_group = metric_group;
    c_time_metric = time_metric_of c metric_group;
    c_groups = ng;
    c_group_first_piece = g_first_piece;
    c_group_pieces = g_pieces;
    c_group_first_cell = g_first_cell;
    c_group_cells = g_cells;
    c_group_first_page = g_first_page;
    c_group_pages = g_pages;
    c_pieces_arr = pieces_arr;
    c_cells_arr = cells_arr;
    c_pages = pages;
    c_page_loaded = Array.make npg false;
    c_chunks = chunks;
    c_pieces = ns;
    c_cells = nm;
    c_edges = sz 0;
    c_points = u32_float sizes_raw.{1};
    c_max_edge_points = sz 4;
    c_chunks_bytes = chunks_bytes;
    c_chunk_parts = chunk_parts;
    c_data = data;
    c_index_bytes = index_bytes;
    c_bytes = src.length;
  }

let read_cells_container ~magic src =
  let version =
    match version_of src with
    | v when v = plain_version || v = v9_version || v = cells_version -> v
    | _ -> cells_version
  in
  Container.read ~older:cells_older ~magic ~version src

let cells_files m ~manifest =
  let index_ext = ".rcellsidx" in
  let i =
    let stop c = Option.value ~default:max_int (String.index_opt manifest c) in
    min (String.length manifest) (min (stop '?') (stop '#'))
  in
  let path = String.sub manifest 0 i in
  match m.c_data with
  | Some data ->
      let file = Filename.concat (Filename.dirname path) data in
      (Filename.chop_suffix file data_ext ^ index_ext, file)
  | None ->
      let query = String.sub manifest i (String.length manifest - i) in
      let base = Filename.remove_extension path in
      (base ^ index_ext ^ query, base ^ data_ext ^ query)

let load_cells_page m pg (src : Container.source) =
  if pg < 0 || pg >= Array.length m.c_pages then fail "no such page %d" pg;
  let pd = m.c_pages.(pg) in
  let c = read_cells_container ~magic:page_magic src in
  let head = get_u32 c "head" 4 in
  if
    head.(0) <> pg
    || head.(1) <> pd.pg_group
    || head.(2) <> pd.pg_first_cell
    || head.(3) <> pd.pg_cell_count
  then fail "page %d header mismatch" pg;
  let entries =
    parse_chunk_table c ~total_chunks:(Array.length m.c_chunks)
      ~chunks_bytes:m.c_chunks_bytes ~chunk_parts:m.c_chunk_parts
  in
  let cells =
    parse_cells_sections c pd.pg_cell_count
      ~total_chunks:(Array.length m.c_chunks)
  in
  Array.iter (fun (id, meta) -> m.c_chunks.(id) <- Some meta) entries;
  Array.iteri
    (fun i ci -> m.c_cells_arr.(pd.pg_first_cell + i) <- Some ci)
    cells;
  m.c_page_loaded.(pg) <- true;
  Array.to_list (Array.map fst entries)

let chunk_count m = Array.length m.c_chunks
let chunk_meta m ch = m.c_chunks.(ch)

let chunk_range m ch =
  match m.c_chunks.(ch) with
  | Some ck -> (ck.ck_offset, ck.ck_length)
  | None -> fail "chunk %d metadata not loaded" ch

let piece_ancestors m p =
  let rec go acc cur =
    if cur < 0 then List.rev acc
    else go (cur :: acc) m.c_pieces_arr.(cur).p_parent
  in
  go [] p

let piece_chunks m p =
  let pi = m.c_pieces_arr.(p) in
  Array.to_list pi.p_geom_chunks
  @ [ pi.p_chunk ]
  @ Array.to_list pi.p_metric_chunks

let cell_chunks m c =
  match m.c_cells_arr.(c) with
  | Some ci ->
      let tcs =
        Array.to_list ci.cl_transit_chunks |> List.filter (fun ch -> ch >= 0)
      in
      Array.to_list ci.cl_geom_chunks @ tcs @ [ ci.cl_chunk ]
  | None -> []

let box_meets a i x0 y0 x1 y1 =
  a.(i) <=. a.(i + 2)
  && a.(i) <=. x1
  && a.(i + 2) >=. x0
  && a.(i + 1) <=. y1
  && a.(i + 3) >=. y0

let pages_in_box m g x0 y0 x1 y1 =
  let p0 = m.c_group_first_page.(g) and np = m.c_group_pages.(g) in
  List.filter
    (fun pg ->
      let pd = m.c_pages.(pg) in
      box_meets pd.pg_bbox 0 x0 y0 x1 y1
      &&
      let nb = Array.length pd.pg_boxes / 4 in
      let rec any b =
        b < nb && (box_meets pd.pg_boxes (4 * b) x0 y0 x1 y1 || any (b + 1))
      in
      any 0)
    (List.init np (fun i -> p0 + i))

let cells_in_box m g x0 y0 x1 y1 =
  let c0 = m.c_group_first_cell.(g) and nm = m.c_group_cells.(g) in
  List.filter
    (fun c ->
      match m.c_cells_arr.(c) with
      | None -> false
      | Some ci ->
          box_meets ci.cl_bbox 0 x0 y0 x1 y1
          &&
          let nb = Array.length ci.cl_boxes / 4 in
          let rec any b =
            b < nb && (box_meets ci.cl_boxes (4 * b) x0 y0 x1 y1 || any (b + 1))
          in
          any 0)
    (List.init nm (fun i -> c0 + i))
