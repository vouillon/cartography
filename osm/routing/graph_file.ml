module A = Bigarray.Array1
module B = Engine_buffer
module C = Engine_core.Column
module S = Engine_core.Slice
module PT = Engine_plan.Table

type stats = {
  nodes : int;
  arcs : int;
  length_dm : int;
  open_arcs : (string * int) list;
}

type int32s = B.int32s
type int64s = B.int64s

let inf = 0xFFFF_FFFF
let inf_i32 = -1l

(* ---- Graph ---- *)

type t = {
  lon : int32s;
  lat : int32s;
  first_out : int64s;
  head : int32s;
  length : int32s;
  metrics : (string * int32s) list;
  arc_edge : int32s;
  edge_rows : int32s;
  total_length_dm : int;
}

let col_pos tbl name =
  let schema = PT.schema tbl in
  let rec find i =
    if i >= Array.length schema then
      invalid_arg (Printf.sprintf "Graph_file.build: missing column %s" name)
    else if String.equal (fst schema.(i)) name then i
    else find (i + 1)
  in
  find 0

let int_view (col : C.any) =
  S.Int.of_slice (S.of_column (C.cast Engine_core.Type.Int col))

let col_length (col : C.any) = match col with C.Any c -> C.length c
let buf_cap = 65_536
let max_u32 = 0xFFFF_FFFF
let max_u31 = 0x7FFF_FFFF

(* Pass 1 (shared by in-memory and striped builders): scan edge chunks in parallel to
   count per-tail out-degrees atomically into [deg], compute CSR prefix sums [first_out],
   per-chunk starting kept-edge index [chunk_e0], total kept edges, and total length. *)
let pass1 ~use_parallel ~edges ~edge_cols ~np ~n =
  let ne_chunks = PT.chunk_count edges in
  let deg = B.create B.int32 n in
  B.unsafe_zero_i32 deg 0 n;
  let chunk_kept = Array.make ne_chunks 0 in
  let chunk_len = Array.make ne_chunks 0 in
  let[@inline] any_open (cols : S.Int.view array) i =
    let any = ref false in
    for k = 0 to np - 1 do
      let c = Array.unsafe_get cols k in
      if (not (S.Int.is_null c i)) && S.Int.get c i <> inf then any := true
    done;
    !any
  in
  let p1_lock = Mutex.create () in
  let p1_pool : B.int32s Queue.t = Queue.create () in
  let acquire_p1 () =
    Mutex.protect p1_lock (fun () ->
        if Queue.is_empty p1_pool then B.create B.int32 buf_cap
        else Queue.pop p1_pool)
  in
  let release_p1 buf =
    Mutex.protect p1_lock (fun () -> Queue.push buf p1_pool)
  in
  let pass1_chunk c =
    let cols = PT.read_chunk ~columns:edge_cols edges c in
    let len_b = col_length cols.(0) in
    let srcv = int_view cols.(0)
    and dstv = int_view cols.(1)
    and lenv = int_view cols.(2) in
    let fwd = Array.init np (fun k -> int_view cols.(3 + k)) in
    let bwd = Array.init np (fun k -> int_view cols.(3 + np + k)) in
    let tails = acquire_p1 () in
    Fun.protect
      ~finally:(fun () -> release_p1 tails)
      (fun () ->
        let nb = ref 0 and tot = ref 0 and kr = ref 0 in
        let flush () =
          if !nb > 0 then begin
            Engine_kernels.Active.csr_add_degrees ~tails ~len:!nb ~deg;
            nb := 0
          end
        in
        for i = 0 to len_b - 1 do
          if !nb + 2 > buf_cap then flush ();
          tot := !tot + S.Int.get lenv i;
          let open_f = any_open fwd i in
          let open_b = any_open bwd i in
          if open_f then begin
            A.unsafe_set tails !nb (Int32.of_int (S.Int.get srcv i));
            incr nb
          end;
          if open_b then begin
            A.unsafe_set tails !nb (Int32.of_int (S.Int.get dstv i));
            incr nb
          end;
          if open_f || open_b then incr kr
        done;
        flush ();
        chunk_kept.(c) <- !kr;
        chunk_len.(c) <- !tot)
  in
  if use_parallel && ne_chunks > 1 then
    Engine_pool.Pool.iter ~n:ne_chunks pass1_chunk
  else
    for c = 0 to ne_chunks - 1 do
      pass1_chunk c
    done;
  let first_out = B.create B.int64 (n + 1) in
  A.unsafe_set first_out 0 0L;
  let acc = ref 0L in
  for u = 0 to n - 1 do
    let d_u =
      Int64.of_int (Int32.to_int (A.unsafe_get deg u) land 0xFFFF_FFFF)
    in
    acc := Int64.add !acc d_u;
    A.unsafe_set first_out (u + 1) !acc
  done;
  let m = Int64.to_int !acc in
  let chunk_e0 = Array.make ne_chunks 0 in
  let kept_total = ref 0 and total_length_dm = ref 0 in
  for c = 0 to ne_chunks - 1 do
    chunk_e0.(c) <- !kept_total;
    kept_total := !kept_total + chunk_kept.(c);
    total_length_dm := !total_length_dm + chunk_len.(c)
  done;
  (deg, first_out, m, chunk_e0, !kept_total, !total_length_dm)

let max_weight_u32 = 0xFFFF_FFFE

let[@inline] clamp_u32_weight x =
  if x < 0 then 0 else if x > max_weight_u32 then max_weight_u32 else x

let[@inline] load_weights ~np (w : int32 array) (cols : S.Int.view array) i =
  let any = ref false in
  for k = 0 to np - 1 do
    let c = Array.unsafe_get cols k in
    let x = if S.Int.is_null c i then inf else S.Int.get c i in
    if x = inf then Array.unsafe_set w k inf_i32
    else begin
      Array.unsafe_set w k (Int32.of_int (clamp_u32_weight x));
      any := true
    end
  done;
  !any

let check_limits ~need_edge_map ~n ~m ~kept_total ~edges =
  if n >= max_u32 then
    invalid_arg "Graph_file: graph exceeds 2^32 - 2 nodes for OSMGRAPH v1";
  if m >= max_u32 then
    invalid_arg "Graph_file.output: graph exceeds 2^32 - 2 arcs for OSMGRAPH v1";
  if need_edge_map && kept_total >= max_u31 then
    invalid_arg
      "Graph_file: graph exceeds 2^31 - 2 kept edges for OSMROUTE v3 arc_edge";
  if need_edge_map && PT.length edges > max_u32 then
    invalid_arg
      "Graph_file: edge table exceeds 2^32 - 1 rows for OSMROUTE v3 edge_rows"

let build_in_memory_from_pass1 ~use_parallel ~need_edge_map ~vertices ~edges
    ~edge_cols ~np ~n ~deg ~first_out ~m ~chunk_e0 ~kept_total ~total_length_dm
    =
  let lon = B.create B.int32 n and lat = B.create B.int32 n in
  B.unsafe_zero_i32 lon 0 n;
  B.unsafe_zero_i32 lat 0 n;
  let v_cols =
    [
      col_pos vertices "vertex"; col_pos vertices "lon"; col_pos vertices "lat";
    ]
  in
  let nv_chunks = PT.chunk_count vertices in
  let scatter_vertices c =
    let cols = PT.read_chunk ~columns:v_cols vertices c in
    let len_b = col_length cols.(0) in
    let vv = int_view cols.(0)
    and lonv = int_view cols.(1)
    and latv = int_view cols.(2) in
    for i = 0 to len_b - 1 do
      let v = S.Int.get vv i in
      A.unsafe_set lon v (Int32.of_int (S.Int.get lonv i));
      A.unsafe_set lat v (Int32.of_int (S.Int.get latv i))
    done
  in
  if use_parallel && nv_chunks > 1 then
    Engine_pool.Pool.iter ~n:nv_chunks scatter_vertices
  else
    for c = 0 to nv_chunks - 1 do
      scatter_vertices c
    done;
  let ne_chunks = PT.chunk_count edges in
  let cursor = deg in
  B.unsafe_zero_i32 cursor 0 n;
  let parallel_pass2 = use_parallel && ne_chunks > 1 && kept_total <= max_u31 in
  let need_arc_edge = need_edge_map || parallel_pass2 in
  let head = B.create B.int32 m in
  let length = B.create B.int32 m in
  let metrics = Array.init np (fun _ -> B.create B.int32 m) in
  let metric_ptrs = Engine_kernels.Chunk_ptrs.of_i32 metrics in
  let arc_edge = B.create B.int32 (if need_arc_edge then m else 0) in
  let edge_rows = B.create B.int32 (if need_edge_map then kept_total else 0) in
  let p2_lock = Mutex.create () in
  let p2_pool :
      (B.int32s * B.int32s * B.int32s * B.int32s * B.int32s * int32 array)
      Queue.t =
    Queue.create ()
  in
  let acquire_p2 () =
    Mutex.protect p2_lock (fun () ->
        if Queue.is_empty p2_pool then
          ( B.create B.int32 buf_cap,
            B.create B.int32 buf_cap,
            B.create B.int32 buf_cap,
            B.create B.int32 buf_cap,
            B.create B.int32 (np * buf_cap),
            Array.make np inf_i32 )
        else Queue.pop p2_pool)
  in
  let release_p2 bufs =
    Mutex.protect p2_lock (fun () -> Queue.push bufs p2_pool)
  in
  let pass2_chunk c =
    let cols = PT.read_chunk ~columns:edge_cols edges c in
    let len_b = col_length cols.(0) in
    let srcv = int_view cols.(0)
    and dstv = int_view cols.(1)
    and lenv = int_view cols.(2) in
    let fwd = Array.init np (fun k -> int_view cols.(3 + k)) in
    let bwd = Array.init np (fun k -> int_view cols.(3 + np + k)) in
    let ((tails, heads, lengths, arc_edges, w_flat, w) as bufs) =
      acquire_p2 ()
    in
    Fun.protect
      ~finally:(fun () -> release_p2 bufs)
      (fun () ->
        let nb = ref 0 in
        let e = ref chunk_e0.(c) in
        let row = ref (PT.chunk_start edges c) in
        let flush () =
          if !nb > 0 then begin
            Engine_kernels.Active.csr_scatter_arcs ~tails ~heads ~lengths
              ~arc_edges ~w_flat ~w_stride:buf_cap ~np ~len:!nb ~first_out
              ~cursor ~out_head:head ~out_length:length ~out_arc_edge:arc_edge
              ~out_metrics:metric_ptrs;
            nb := 0
          end
        in
        for i = 0 to len_b - 1 do
          if !nb + 2 > buf_cap then flush ();
          let len_i = Int32.of_int (clamp_u32_weight (S.Int.get lenv i)) in
          let kept = ref false in
          if load_weights ~np w fwd i then begin
            kept := true;
            let idx = !nb in
            A.unsafe_set tails idx (Int32.of_int (S.Int.get srcv i));
            A.unsafe_set heads idx (Int32.of_int (S.Int.get dstv i));
            A.unsafe_set lengths idx len_i;
            A.unsafe_set arc_edges idx (Int32.of_int (2 * !e));
            for k = 0 to np - 1 do
              A.unsafe_set w_flat ((k * buf_cap) + idx) (Array.unsafe_get w k)
            done;
            nb := idx + 1
          end;
          if load_weights ~np w bwd i then begin
            kept := true;
            let idx = !nb in
            A.unsafe_set tails idx (Int32.of_int (S.Int.get dstv i));
            A.unsafe_set heads idx (Int32.of_int (S.Int.get srcv i));
            A.unsafe_set lengths idx len_i;
            A.unsafe_set arc_edges idx (Int32.of_int ((2 * !e) + 1));
            for k = 0 to np - 1 do
              A.unsafe_set w_flat ((k * buf_cap) + idx) (Array.unsafe_get w k)
            done;
            nb := idx + 1
          end;
          if !kept then begin
            if need_edge_map then A.unsafe_set edge_rows !e (Int32.of_int !row);
            incr e
          end;
          incr row
        done;
        flush ())
  in
  if parallel_pass2 then Engine_pool.Pool.iter ~n:ne_chunks pass2_chunk
  else
    for c = 0 to ne_chunks - 1 do
      pass2_chunk c
    done;
  if parallel_pass2 && n > 0 && m > 1 then begin
    let nt = min n (max 1 (8 * Engine_pool.Pool.domains ())) in
    Engine_pool.Pool.iter ~n:nt (fun t ->
        let u_start = t * n / nt and u_end = (t + 1) * n / nt in
        Engine_kernels.Active.csr_sort_tails ~u_start ~u_end ~first_out
          ~arc_edge ~head ~length ~out_metrics:metric_ptrs)
  end;
  {
    lon;
    lat;
    first_out;
    head;
    length;
    metrics =
      List.mapi
        (fun k (p : Profile.metric) -> (p.metric, metrics.(k)))
        Profile.metrics;
    arc_edge;
    edge_rows;
    total_length_dm;
  }

(* Parallel two-pass CSR builder backed by off-heap 32-bit Bigarrays:
   - Pass 1 scans edge chunks in parallel, counting per-tail out-degrees atomically into
     a single shared [deg] buffer and recording per-chunk kept-edge counts & lengths.
   - Vertices are scattered into [lon]/[lat] in parallel by chunk.
   - Pass 2 scans edge chunks in parallel, claiming unique arc slots via an atomic per-tail
     cursor and scattering [head]/[length]/[arc_edge]/[metrics] plus [edge_rows].
   - Pass 3 (only when parallel with >1 edge chunks) canonicalizes each vertex's adjacency
     list in parallel by sorting on unsigned 32-bit [arc_edge = 2 e + r], producing the
     exact bit-for-bit order of sequential construction on any domain count. *)
let build_gen ~need_edge_map ~vertices ~edges =
  let n = PT.length vertices in
  let use_parallel =
    Engine_pool.Pool.parallel ()
    &&
    match Engine_kernels.Active.current () with
    | Rust -> true
    | Ocaml -> false
  in
  let profiles = Array.of_list Profile.metrics in
  let np = Array.length profiles in
  let edge_cols =
    [
      col_pos edges "source"; col_pos edges "target"; col_pos edges "length_dm";
    ]
    @ Array.to_list
        (Array.map
           (fun (p : Profile.metric) -> col_pos edges (p.metric ^ "_fwd_ds"))
           profiles)
    @ Array.to_list
        (Array.map
           (fun (p : Profile.metric) -> col_pos edges (p.metric ^ "_bwd_ds"))
           profiles)
  in
  let deg, first_out, m, chunk_e0, kept_total, total_length_dm =
    pass1 ~use_parallel ~edges ~edge_cols ~np ~n
  in
  check_limits ~need_edge_map ~n ~m ~kept_total ~edges;
  build_in_memory_from_pass1 ~use_parallel ~need_edge_map ~vertices ~edges
    ~edge_cols ~np ~n ~deg ~first_out ~m ~chunk_e0 ~kept_total ~total_length_dm

let build ~vertices ~edges = build_gen ~need_edge_map:true ~vertices ~edges

let sections_of g =
  let n = A.dim g.lon in
  if Int64.compare (A.unsafe_get g.first_out n) 0xFFFF_FFFFL > 0 then
    invalid_arg "Graph_file.output: graph exceeds 2^32 - 1 arcs for OSMGRAPH v1";
  let u32_i32 name a =
    { Flat_out.name; dtype = 4; count = A.dim a; write = Flat_out.int32s a }
  in
  let i32_i32 name a = { (u32_i32 name a) with dtype = 5 } in
  let u32_i64 name a =
    { Flat_out.name; dtype = 4; count = A.dim a; write = Flat_out.int64s_u32 a }
  in
  [
    u32_i64 "first_out" g.first_out;
    u32_i32 "head" g.head;
    i32_i32 "lon" g.lon;
    i32_i32 "lat" g.lat;
    u32_i32 "edge:length_dm" g.length;
  ]
  @ List.map (fun (name, a) -> u32_i32 ("edge:" ^ name) a) g.metrics

let output oc g =
  ignore (Flat_out.write oc ~magic:"OSMGRAPH" ~version:1 (sections_of g) : int)

let output_file path g =
  ignore
    (Flat_out.write_file path ~magic:"OSMGRAPH" ~version:1 (sections_of g)
      : int)

let stats g =
  let m = A.dim g.head in
  let count_open (a : int32s) =
    let c = ref 0 in
    for i = 0 to m - 1 do
      if not (Int32.equal (A.unsafe_get a i) inf_i32) then incr c
    done;
    !c
  in
  let metrics_arr = Array.of_list g.metrics in
  let nm = Array.length metrics_arr in
  let counts = Array.make nm 0 in
  if Engine_pool.Pool.parallel () && nm > 1 && m >= 16_384 then
    Engine_pool.Pool.iter ~n:nm (fun k ->
        counts.(k) <- count_open (snd metrics_arr.(k)))
  else
    for k = 0 to nm - 1 do
      counts.(k) <- count_open (snd metrics_arr.(k))
    done;
  {
    nodes = A.dim g.lon;
    arcs = m;
    length_dm = g.total_length_dm;
    open_arcs = List.init nm (fun k -> (fst metrics_arr.(k), counts.(k)));
  }

(* Vertex-striped out-of-core CSR writer: produces byte-for-byte identical OSMGRAPH v1
   (and optional raw u32 arc_edge file) while bounding peak arc + coordinate arrays to
   [~stripe_bytes]. *)
let write_streamed ~stripe_bytes ~graph_file ~arc_edge_file ~need_edge_map
    ~vertices ~edges =
  let n = PT.length vertices in
  let use_parallel =
    Engine_pool.Pool.parallel ()
    &&
    match Engine_kernels.Active.current () with
    | Rust -> true
    | Ocaml -> false
  in
  let profiles = Array.of_list Profile.metrics in
  let np = Array.length profiles in
  let edge_cols =
    [
      col_pos edges "source"; col_pos edges "target"; col_pos edges "length_dm";
    ]
    @ Array.to_list
        (Array.map
           (fun (p : Profile.metric) -> col_pos edges (p.metric ^ "_fwd_ds"))
           profiles)
    @ Array.to_list
        (Array.map
           (fun (p : Profile.metric) -> col_pos edges (p.metric ^ "_bwd_ds"))
           profiles)
  in
  let deg, first_out, m, chunk_e0, kept_total, total_length_dm =
    pass1 ~use_parallel ~edges ~edge_cols ~np ~n
  in
  check_limits ~need_edge_map ~n ~m ~kept_total ~edges;
  let ne_chunks = PT.chunk_count edges in
  let parallel_pass2 = use_parallel && ne_chunks > 1 && kept_total <= max_u31 in
  let need_ae = need_edge_map || parallel_pass2 in
  let bytes_per_arc = (2 + np + if need_ae then 1 else 0) * 4 in
  let arc_bytes = m * bytes_per_arc in
  let coord_bytes = n * 8 in
  let stripe_budget_opt =
    match stripe_bytes with
    | Some sb -> Some (max 1 sb)
    | None ->
        let budget =
          match Engine.Config.memory_budget () with
          | Some b -> b
          | None -> 4 lsl 30
        in
        let resident =
          ((n + 1) * 8) + if need_edge_map then kept_total * 4 else 0
        in
        let avail = max (16 lsl 20) ((budget / 2) - resident) in
        if arc_bytes + coord_bytes + resident > max (64 lsl 20) (budget / 2)
        then Some avail
        else None
  in
  match stripe_budget_opt with
  | None ->
      let g =
        build_in_memory_from_pass1 ~use_parallel ~need_edge_map ~vertices ~edges
          ~edge_cols ~np ~n ~deg ~first_out ~m ~chunk_e0 ~kept_total
          ~total_length_dm
      in
      output_file graph_file g;
      Option.iter
        (fun f ->
          Out_channel.with_open_bin f (fun oc -> Flat_out.int32s g.arc_edge oc))
        arc_edge_file;
      (stats g, g.edge_rows, m)
  | Some stripe_budget ->
      ignore (B.try_destroy deg);
      Fun.protect
        ~finally:(fun () -> ignore (B.try_destroy first_out))
        (fun () ->
          let section_specs =
            [
              ("first_out", 4, n + 1);
              ("head", 4, m);
              ("lon", 5, n);
              ("lat", 5, n);
              ("edge:length_dm", 4, m);
            ]
            @ List.map
                (fun (p : Profile.metric) -> ("edge:" ^ p.metric, 4, m))
                Profile.metrics
          in
          let layout =
            Flat_out.plan ~magic:"OSMGRAPH" ~version:1 section_specs
          in
          let edge_rows =
            B.create B.int32 (if need_edge_map then kept_total else 0)
          in
          let open_counts = Array.make np 0 in
          let with_opt_out f_opt k =
            match f_opt with
            | None -> k None
            | Some path ->
                Out_channel.with_open_bin path (fun oc -> k (Some oc))
          in
          Out_channel.with_open_bin graph_file (fun oc ->
              with_opt_out arc_edge_file (fun ae_oc ->
                  Out_channel.output_bytes oc layout.header;
                  (* Zero-fill alignment gaps between sections up to [file_len]. *)
                  let pos = ref (Bytes.length layout.header) in
                  for k = 0 to Array.length layout.offsets - 1 do
                    let gap = layout.offsets.(k) - !pos in
                    if gap > 0 then begin
                      Out_channel.seek oc (Int64.of_int !pos);
                      Out_channel.output_string oc (String.make gap '\000')
                    end;
                    pos := layout.offsets.(k) + layout.lengths.(k)
                  done;
                  (* Section 0: first_out. *)
                  Out_channel.seek oc (Int64.of_int layout.offsets.(0));
                  Flat_out.int64s_u32 first_out oc;
                  (* Sections 2 & 3: lon and lat, written in vertex stripes and immediately freed
                 before allocating arc arrays. *)
                  let v_cols =
                    [
                      col_pos vertices "vertex";
                      col_pos vertices "lon";
                      col_pos vertices "lat";
                    ]
                  in
                  let nv_chunks = PT.chunk_count vertices in
                  let v_stripe_len =
                    max 1 (min (max 1 n) (max 1 (stripe_budget / 8)))
                  in
                  let v0 = ref 0 in
                  while !v0 < n do
                    let lo = !v0 in
                    let hi = min n (lo + v_stripe_len) in
                    let vlen = hi - lo in
                    let s_lon = B.create B.int32 vlen
                    and s_lat = B.create B.int32 vlen in
                    B.unsafe_zero_i32 s_lon 0 vlen;
                    B.unsafe_zero_i32 s_lat 0 vlen;
                    let scatter_v c =
                      let cols = PT.read_chunk ~columns:v_cols vertices c in
                      let len_b = col_length cols.(0) in
                      let vv = int_view cols.(0)
                      and lonv = int_view cols.(1)
                      and latv = int_view cols.(2) in
                      for i = 0 to len_b - 1 do
                        let v = S.Int.get vv i in
                        if v >= lo && v < hi then begin
                          let idx = v - lo in
                          A.unsafe_set s_lon idx
                            (Int32.of_int (S.Int.get lonv i));
                          A.unsafe_set s_lat idx
                            (Int32.of_int (S.Int.get latv i))
                        end
                      done
                    in
                    if use_parallel && nv_chunks > 1 then
                      Engine_pool.Pool.iter ~n:nv_chunks scatter_v
                    else
                      for c = 0 to nv_chunks - 1 do
                        scatter_v c
                      done;
                    Out_channel.seek oc
                      (Int64.of_int (layout.offsets.(2) + (4 * lo)));
                    Flat_out.int32s s_lon oc;
                    Out_channel.seek oc
                      (Int64.of_int (layout.offsets.(3) + (4 * lo)));
                    Flat_out.int32s s_lat oc;
                    ignore (B.try_destroy s_lon);
                    ignore (B.try_destroy s_lat);
                    v0 := hi
                  done;
                  (* Partition vertices into disjoint stripes whose arc + vertex arrays fit in
                     [stripe_budget] (accounting for 12 B/vertex in stripe_fo + stripe_cursor). *)
                  let stripes_rev = ref [] in
                  let cur_lo = ref 0 in
                  let cur_arcs = ref 0 in
                  let cur_bytes = ref 0 in
                  for u = 0 to n - 1 do
                    let d_u =
                      Int64.to_int
                        (Int64.sub
                           (A.unsafe_get first_out (u + 1))
                           (A.unsafe_get first_out u))
                    in
                    let u_bytes = (d_u * bytes_per_arc) + 12 in
                    if u > !cur_lo && !cur_bytes + u_bytes > stripe_budget
                    then begin
                      if !cur_arcs > 0 then begin
                        let base =
                          Int64.to_int (A.unsafe_get first_out !cur_lo)
                        in
                        stripes_rev :=
                          (!cur_lo, u, base, !cur_arcs) :: !stripes_rev
                      end;
                      cur_lo := u;
                      cur_arcs := 0;
                      cur_bytes := 0
                    end;
                    cur_arcs := !cur_arcs + d_u;
                    cur_bytes := !cur_bytes + u_bytes
                  done;
                  if !cur_arcs > 0 then begin
                    let base = Int64.to_int (A.unsafe_get first_out !cur_lo) in
                    stripes_rev := (!cur_lo, n, base, !cur_arcs) :: !stripes_rev
                  end;
                  let stripes = Array.of_list (List.rev !stripes_rev) in
                  let n_stripes = Array.length stripes in
                  let finalize_stripe ~u_len ~base_arc ~stripe_m ~stripe_fo
                      ~s_head ~s_length ~s_arc_edge ~s_metrics ~s_metric_ptrs =
                    if parallel_pass2 && u_len > 0 && stripe_m > 1 then begin
                      let nt =
                        min u_len (max 1 (8 * Engine_pool.Pool.domains ()))
                      in
                      Engine_pool.Pool.iter ~n:nt (fun t ->
                          let u_start = t * u_len / nt
                          and u_end = (t + 1) * u_len / nt in
                          Engine_kernels.Active.csr_sort_tails ~u_start ~u_end
                            ~first_out:stripe_fo ~arc_edge:s_arc_edge
                            ~head:s_head ~length:s_length
                            ~out_metrics:s_metric_ptrs)
                    end;
                    for k = 0 to np - 1 do
                      let a = s_metrics.(k) in
                      let cnt = ref 0 in
                      for i = 0 to stripe_m - 1 do
                        if not (Int32.equal (A.unsafe_get a i) inf_i32) then
                          incr cnt
                      done;
                      open_counts.(k) <- open_counts.(k) + !cnt
                    done;
                    let byte_off = 4 * base_arc in
                    Out_channel.seek oc
                      (Int64.of_int (layout.offsets.(1) + byte_off));
                    Flat_out.int32s s_head oc;
                    Out_channel.seek oc
                      (Int64.of_int (layout.offsets.(4) + byte_off));
                    Flat_out.int32s s_length oc;
                    for k = 0 to np - 1 do
                      Out_channel.seek oc
                        (Int64.of_int (layout.offsets.(5 + k) + byte_off));
                      Flat_out.int32s s_metrics.(k) oc
                    done;
                    Option.iter
                      (fun aoc -> Flat_out.int32s s_arc_edge aoc)
                      ae_oc;
                    ignore (B.try_destroy stripe_fo);
                    ignore (B.try_destroy s_head);
                    ignore (B.try_destroy s_length);
                    ignore (B.try_destroy s_arc_edge);
                    Array.iter (fun a -> ignore (B.try_destroy a)) s_metrics
                  in
                  let make_stripe_arrays ~u_lo ~u_hi ~base_arc ~stripe_m =
                    let u_len = u_hi - u_lo in
                    let stripe_fo = B.create B.int64 (u_len + 1) in
                    let base64 = Int64.of_int base_arc in
                    for u' = 0 to u_len do
                      A.unsafe_set stripe_fo u'
                        (Int64.sub (A.unsafe_get first_out (u_lo + u')) base64)
                    done;
                    let stripe_cursor = B.create B.int32 u_len in
                    B.unsafe_zero_i32 stripe_cursor 0 u_len;
                    let s_head = B.create B.int32 stripe_m in
                    let s_length = B.create B.int32 stripe_m in
                    let s_metrics =
                      Array.init np (fun _ -> B.create B.int32 stripe_m)
                    in
                    let s_metric_ptrs =
                      Engine_kernels.Chunk_ptrs.of_i32 s_metrics
                    in
                    let s_arc_edge =
                      B.create B.int32 (if need_ae then stripe_m else 0)
                    in
                    ( u_len,
                      stripe_fo,
                      stripe_cursor,
                      s_head,
                      s_length,
                      s_metrics,
                      s_metric_ptrs,
                      s_arc_edge )
                  in
                  if n_stripes <= 4 then begin
                    (* Direct filtered scan per stripe: zero temporary disk files. *)
                    for s = 0 to n_stripes - 1 do
                      let u_lo, u_hi, base_arc, stripe_m = stripes.(s) in
                      let ( u_len,
                            stripe_fo,
                            stripe_cursor,
                            s_head,
                            s_length,
                            s_metrics,
                            s_metric_ptrs,
                            s_arc_edge ) =
                        make_stripe_arrays ~u_lo ~u_hi ~base_arc ~stripe_m
                      in
                      let record_edge_rows = need_edge_map && s = 0 in
                      let p2_lock = Mutex.create () in
                      let p2_pool :
                          (B.int32s
                          * B.int32s
                          * B.int32s
                          * B.int32s
                          * B.int32s
                          * int32 array)
                          Queue.t =
                        Queue.create ()
                      in
                      let acquire_p2 () =
                        Mutex.protect p2_lock (fun () ->
                            if Queue.is_empty p2_pool then
                              ( B.create B.int32 buf_cap,
                                B.create B.int32 buf_cap,
                                B.create B.int32 buf_cap,
                                B.create B.int32 buf_cap,
                                B.create B.int32 (np * buf_cap),
                                Array.make np inf_i32 )
                            else Queue.pop p2_pool)
                      in
                      let release_p2 bufs =
                        Mutex.protect p2_lock (fun () ->
                            Queue.push bufs p2_pool)
                      in
                      let pass2_stripe_chunk c =
                        let cols = PT.read_chunk ~columns:edge_cols edges c in
                        let len_b = col_length cols.(0) in
                        let srcv = int_view cols.(0)
                        and dstv = int_view cols.(1)
                        and lenv = int_view cols.(2) in
                        let fwd =
                          Array.init np (fun k -> int_view cols.(3 + k))
                        in
                        let bwd =
                          Array.init np (fun k -> int_view cols.(3 + np + k))
                        in
                        let ((tails, heads, lengths, arc_edges, w_flat, w) as
                             bufs) =
                          acquire_p2 ()
                        in
                        Fun.protect
                          ~finally:(fun () -> release_p2 bufs)
                          (fun () ->
                            let nb = ref 0 in
                            let e = ref chunk_e0.(c) in
                            let row = ref (PT.chunk_start edges c) in
                            let flush () =
                              if !nb > 0 then begin
                                Engine_kernels.Active.csr_scatter_arcs ~tails
                                  ~heads ~lengths ~arc_edges ~w_flat
                                  ~w_stride:buf_cap ~np ~len:!nb
                                  ~first_out:stripe_fo ~cursor:stripe_cursor
                                  ~out_head:s_head ~out_length:s_length
                                  ~out_arc_edge:s_arc_edge
                                  ~out_metrics:s_metric_ptrs;
                                nb := 0
                              end
                            in
                            for i = 0 to len_b - 1 do
                              if !nb + 2 > buf_cap then flush ();
                              let src = S.Int.get srcv i
                              and dst = S.Int.get dstv i in
                              let len_i =
                                Int32.of_int
                                  (clamp_u32_weight (S.Int.get lenv i))
                              in
                              let kept = ref false in
                              if load_weights ~np w fwd i then begin
                                kept := true;
                                if src >= u_lo && src < u_hi then begin
                                  let idx = !nb in
                                  A.unsafe_set tails idx
                                    (Int32.of_int (src - u_lo));
                                  A.unsafe_set heads idx (Int32.of_int dst);
                                  A.unsafe_set lengths idx len_i;
                                  A.unsafe_set arc_edges idx
                                    (Int32.of_int (2 * !e));
                                  for k = 0 to np - 1 do
                                    A.unsafe_set w_flat
                                      ((k * buf_cap) + idx)
                                      (Array.unsafe_get w k)
                                  done;
                                  nb := idx + 1
                                end
                              end;
                              if load_weights ~np w bwd i then begin
                                kept := true;
                                if dst >= u_lo && dst < u_hi then begin
                                  let idx = !nb in
                                  A.unsafe_set tails idx
                                    (Int32.of_int (dst - u_lo));
                                  A.unsafe_set heads idx (Int32.of_int src);
                                  A.unsafe_set lengths idx len_i;
                                  A.unsafe_set arc_edges idx
                                    (Int32.of_int ((2 * !e) + 1));
                                  for k = 0 to np - 1 do
                                    A.unsafe_set w_flat
                                      ((k * buf_cap) + idx)
                                      (Array.unsafe_get w k)
                                  done;
                                  nb := idx + 1
                                end
                              end;
                              if !kept then begin
                                if record_edge_rows then
                                  A.unsafe_set edge_rows !e (Int32.of_int !row);
                                incr e
                              end;
                              incr row
                            done;
                            flush ())
                      in
                      if parallel_pass2 then
                        Engine_pool.Pool.iter ~n:ne_chunks pass2_stripe_chunk
                      else
                        for c = 0 to ne_chunks - 1 do
                          pass2_stripe_chunk c
                        done;
                      ignore (B.try_destroy stripe_cursor);
                      finalize_stripe ~u_len ~base_arc ~stripe_m ~stripe_fo
                        ~s_head ~s_length ~s_arc_edge ~s_metrics ~s_metric_ptrs
                    done
                  end
                  else begin
                    (* Multi-stripe bucketing in batches of at most 64 temporary files so FD
                   usage stays bounded while scanning [edges] only once per 64 stripes. *)
                    let rec_i32s = 4 + np in
                    let rec_bytes = rec_i32s * 4 in
                    let max_batch_stripes = 64 in
                    let b0 = ref 0 in
                    while !b0 < n_stripes do
                      let b_start = !b0 in
                      let b_end = min n_stripes (b_start + max_batch_stripes) in
                      let nb_stripes = b_end - b_start in
                      let u_min, _, _, _ = stripes.(b_start) in
                      let _, u_max, _, _ = stripes.(b_end - 1) in
                      let b_u_hi =
                        Array.init nb_stripes (fun i ->
                            let _, hi, _, _ = stripes.(b_start + i) in
                            hi)
                      in
                      let b_u_lo =
                        Array.init nb_stripes (fun i ->
                            let lo, _, _, _ = stripes.(b_start + i) in
                            lo)
                      in
                      let stripe_of u =
                        let lo = ref 0 and hi = ref (nb_stripes - 1) in
                        while !lo < !hi do
                          let mid = (!lo + !hi) lsr 1 in
                          if u < Array.unsafe_get b_u_hi mid then hi := mid
                          else lo := mid + 1
                        done;
                        !lo
                      in
                      let paths =
                        Array.init nb_stripes (fun i ->
                            Printf.sprintf "%s.stripe.%d.%d" graph_file
                              (Unix.getpid ()) (b_start + i))
                      in
                      let ocs =
                        let opened = ref [] in
                        try
                          Array.map
                            (fun p ->
                              let oc = Out_channel.open_bin p in
                              opened := oc :: !opened;
                              oc)
                            paths
                        with exn ->
                          List.iter Out_channel.close_noerr !opened;
                          Array.iter
                            (fun p -> try Sys.remove p with Sys_error _ -> ())
                            paths;
                          raise exn
                      in
                      let locks =
                        Array.init nb_stripes (fun _ -> Mutex.create ())
                      in
                      let record_edge_rows = need_edge_map && b_start = 0 in
                      let buf_recs = max 1 (16_384 / rec_bytes) in
                      let buf_bytes = buf_recs * rec_bytes in
                      let bucket_lock = Mutex.create () in
                      let bucket_pool :
                          (bytes array * int array * int32 array) Queue.t =
                        Queue.create ()
                      in
                      let acquire_bucket () =
                        Mutex.protect bucket_lock (fun () ->
                            if Queue.is_empty bucket_pool then
                              ( Array.init nb_stripes (fun _ ->
                                    Bytes.create buf_bytes),
                                Array.make nb_stripes 0,
                                Array.make np inf_i32 )
                            else Queue.pop bucket_pool)
                      in
                      let release_bucket bufs =
                        Mutex.protect bucket_lock (fun () ->
                            Queue.push bufs bucket_pool)
                      in
                      Fun.protect
                        ~finally:(fun () ->
                          Array.iter Out_channel.close_noerr ocs;
                          Array.iter
                            (fun p -> try Sys.remove p with Sys_error _ -> ())
                            paths)
                        (fun () ->
                          let bucket_chunk c =
                            let cols =
                              PT.read_chunk ~columns:edge_cols edges c
                            in
                            let len_b = col_length cols.(0) in
                            let srcv = int_view cols.(0)
                            and dstv = int_view cols.(1)
                            and lenv = int_view cols.(2) in
                            let fwd =
                              Array.init np (fun k -> int_view cols.(3 + k))
                            in
                            let bwd =
                              Array.init np (fun k ->
                                  int_view cols.(3 + np + k))
                            in
                            let ((local_bufs, local_pos, w) as bufs) =
                              acquire_bucket ()
                            in
                            Array.fill local_pos 0 nb_stripes 0;
                            Fun.protect
                              ~finally:(fun () -> release_bucket bufs)
                              (fun () ->
                                let flush_local si =
                                  let n = Array.unsafe_get local_pos si in
                                  if n > 0 then begin
                                    let buf = Array.unsafe_get local_bufs si in
                                    Mutex.protect (Array.unsafe_get locks si)
                                      (fun () ->
                                        Out_channel.output
                                          (Array.unsafe_get ocs si) buf 0 n);
                                    Array.unsafe_set local_pos si 0
                                  end
                                in
                                let emit_arc u h len_i ae_i =
                                  if u >= u_min && u < u_max then begin
                                    let si = stripe_of u in
                                    let lo = Array.unsafe_get b_u_lo si in
                                    if u >= lo then begin
                                      let p = Array.unsafe_get local_pos si in
                                      let p =
                                        if p + rec_bytes > buf_bytes then begin
                                          flush_local si;
                                          0
                                        end
                                        else p
                                      in
                                      let buf =
                                        Array.unsafe_get local_bufs si
                                      in
                                      Bytes.set_int32_ne buf p
                                        (Int32.of_int (u - lo));
                                      Bytes.set_int32_ne buf (p + 4)
                                        (Int32.of_int h);
                                      Bytes.set_int32_ne buf (p + 8) len_i;
                                      Bytes.set_int32_ne buf (p + 12) ae_i;
                                      for k = 0 to np - 1 do
                                        Bytes.set_int32_ne buf
                                          (p + 16 + (4 * k))
                                          (Array.unsafe_get w k)
                                      done;
                                      Array.unsafe_set local_pos si
                                        (p + rec_bytes)
                                    end
                                  end
                                in
                                let e = ref chunk_e0.(c) in
                                let row = ref (PT.chunk_start edges c) in
                                for i = 0 to len_b - 1 do
                                  let src = S.Int.get srcv i
                                  and dst = S.Int.get dstv i in
                                  let len_i =
                                    Int32.of_int
                                      (clamp_u32_weight (S.Int.get lenv i))
                                  in
                                  let kept = ref false in
                                  if load_weights ~np w fwd i then begin
                                    kept := true;
                                    emit_arc src dst len_i
                                      (Int32.of_int (2 * !e))
                                  end;
                                  if load_weights ~np w bwd i then begin
                                    kept := true;
                                    emit_arc dst src len_i
                                      (Int32.of_int ((2 * !e) + 1))
                                  end;
                                  if !kept then begin
                                    if record_edge_rows then
                                      A.unsafe_set edge_rows !e
                                        (Int32.of_int !row);
                                    incr e
                                  end;
                                  incr row
                                done;
                                for si = 0 to nb_stripes - 1 do
                                  flush_local si
                                done)
                          in
                          if parallel_pass2 then
                            Engine_pool.Pool.iter ~n:ne_chunks bucket_chunk
                          else
                            for c = 0 to ne_chunks - 1 do
                              bucket_chunk c
                            done;
                          Array.iter Out_channel.close ocs;
                          let tails = B.create B.int32 buf_cap in
                          let heads = B.create B.int32 buf_cap in
                          let lengths = B.create B.int32 buf_cap in
                          let arc_edges = B.create B.int32 buf_cap in
                          let w_flat = B.create B.int32 (np * buf_cap) in
                          Fun.protect
                            ~finally:(fun () ->
                              ignore (B.try_destroy tails);
                              ignore (B.try_destroy heads);
                              ignore (B.try_destroy lengths);
                              ignore (B.try_destroy arc_edges);
                              ignore (B.try_destroy w_flat))
                            (fun () ->
                              let read_recs =
                                min buf_cap (max 1 (262_144 / rec_bytes))
                              in
                              let rbuf = Bytes.create (read_recs * rec_bytes) in
                              for si = 0 to nb_stripes - 1 do
                                let u_lo, u_hi, base_arc, stripe_m =
                                  stripes.(b_start + si)
                                in
                                let ( u_len,
                                      stripe_fo,
                                      stripe_cursor,
                                      s_head,
                                      s_length,
                                      s_metrics,
                                      s_metric_ptrs,
                                      s_arc_edge ) =
                                  make_stripe_arrays ~u_lo ~u_hi ~base_arc
                                    ~stripe_m
                                in
                                In_channel.with_open_bin paths.(si) (fun ic ->
                                    let rem = ref stripe_m in
                                    while !rem > 0 do
                                      let n_take = min read_recs !rem in
                                      let nbytes = n_take * rec_bytes in
                                      (match
                                         In_channel.really_input ic rbuf 0
                                           nbytes
                                       with
                                      | Some () -> ()
                                      | None ->
                                          invalid_arg
                                            "Graph_file: truncated stripe \
                                             bucket");
                                      for r = 0 to n_take - 1 do
                                        let o = r * rec_bytes in
                                        A.unsafe_set tails r
                                          (Bytes.get_int32_ne rbuf o);
                                        A.unsafe_set heads r
                                          (Bytes.get_int32_ne rbuf (o + 4));
                                        A.unsafe_set lengths r
                                          (Bytes.get_int32_ne rbuf (o + 8));
                                        A.unsafe_set arc_edges r
                                          (Bytes.get_int32_ne rbuf (o + 12));
                                        for k = 0 to np - 1 do
                                          A.unsafe_set w_flat
                                            ((k * buf_cap) + r)
                                            (Bytes.get_int32_ne rbuf
                                               (o + 16 + (4 * k)))
                                        done
                                      done;
                                      Engine_kernels.Active.csr_scatter_arcs
                                        ~tails ~heads ~lengths ~arc_edges
                                        ~w_flat ~w_stride:buf_cap ~np
                                        ~len:n_take ~first_out:stripe_fo
                                        ~cursor:stripe_cursor ~out_head:s_head
                                        ~out_length:s_length
                                        ~out_arc_edge:s_arc_edge
                                        ~out_metrics:s_metric_ptrs;
                                      rem := !rem - n_take
                                    done);
                                ignore (B.try_destroy stripe_cursor);
                                (try Sys.remove paths.(si)
                                 with Sys_error _ -> ());
                                finalize_stripe ~u_len ~base_arc ~stripe_m
                                  ~stripe_fo ~s_head ~s_length ~s_arc_edge
                                  ~s_metrics ~s_metric_ptrs
                              done));
                      b0 := b_end
                    done
                  end;
                  Out_channel.flush oc;
                  if Int64.to_int (Out_channel.length oc) <> layout.file_len
                  then invalid_arg "Graph_file: striped output length mismatch"));
          ( {
              nodes = n;
              arcs = m;
              length_dm = total_length_dm;
              open_arcs =
                List.mapi
                  (fun k (p : Profile.metric) -> (p.metric, open_counts.(k)))
                  Profile.metrics;
            },
            edge_rows,
            m ))

let write file ~vertices ~edges =
  let st, _, _ =
    write_streamed ~stripe_bytes:None ~graph_file:file ~arc_edge_file:None
      ~need_edge_map:false ~vertices ~edges
  in
  st

let write_striped ?stripe_bytes file ~vertices ~edges =
  let st, _, _ =
    write_streamed ~stripe_bytes ~graph_file:file ~arc_edge_file:None
      ~need_edge_map:false ~vertices ~edges
  in
  st

let write_with_edge_map ?stripe_bytes ~arc_edge_file ~vertices ~edges graph_file
    =
  write_streamed ~stripe_bytes ~graph_file ~arc_edge_file:(Some arc_edge_file)
    ~need_edge_map:true ~vertices ~edges

let write_node_ids file ~vertices =
  let columns = [ col_pos vertices "vertex"; col_pos vertices "node" ] in
  Out_channel.with_open_bin file (fun oc ->
      let next = ref 0 in
      for c = 0 to PT.chunk_count vertices - 1 do
        let cols = PT.read_chunk ~columns vertices c in
        let len = col_length cols.(0) in
        let vertex = int_view cols.(0) and node = int_view cols.(1) in
        let buf = Bytes.create (8 * len) in
        for i = 0 to len - 1 do
          if S.Int.get vertex i <> !next then
            invalid_arg "Graph_file.write_node_ids: vertices not dense";
          incr next;
          Bytes.set_int64_le buf (8 * i) (Int64.of_int (S.Int.get node i))
        done;
        Out_channel.output_bytes oc buf
      done)
