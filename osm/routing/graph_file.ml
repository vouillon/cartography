module A = Bigarray.Array1
module B = Engine_buffer
module C = Engine_core.Column
module S = Engine_core.Slice
module PT = Engine_plan.Table

type stats = { nodes : int; arcs : int; length_dm : int; open_arcs : (string * int) list }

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

let int_view (col : C.any) = S.Int.of_slice (S.of_column (C.cast Engine_core.Type.Int col))

let col_length (col : C.any) = match col with C.Any c -> C.length c

let buf_cap = 65_536

(* Parallel two-pass CSR builder backed by off-heap 32-bit Bigarrays:
   - Vertices are scattered into [lon]/[lat] in parallel by chunk.
   - Pass 1 scans edge chunks in parallel, counting per-tail out-degrees atomically into
     a single shared [deg] buffer and recording per-chunk kept-edge counts & lengths.
   - Pass 2 scans edge chunks in parallel, claiming unique arc slots via an atomic per-tail
     cursor and scattering [head]/[length]/[arc_edge]/[metrics] plus [edge_rows].
   - Pass 3 (only when parallel with >1 edge chunks) canonicalizes each vertex's adjacency
     list in parallel by sorting on unsigned 32-bit [arc_edge = 2 e + r], producing the
     exact bit-for-bit order of sequential construction on any domain count. *)
let build_gen ~need_edge_map ~vertices ~edges =
  let n = PT.length vertices in
  let lon = B.create B.int32 n and lat = B.create B.int32 n in
  B.unsafe_zero_i32 lon 0 n;
  B.unsafe_zero_i32 lat 0 n;
  let use_parallel =
    Engine_pool.Pool.parallel ()
    && match Engine_kernels.Active.current () with Rust -> true | Ocaml -> false
  in
  (* Vertices: scatter (lon, lat) by dense vertex id. *)
  let v_cols = [ col_pos vertices "vertex"; col_pos vertices "lon"; col_pos vertices "lat" ] in
  let nv_chunks = PT.chunk_count vertices in
  let scatter_vertices c =
    let cols = PT.read_chunk ~columns:v_cols vertices c in
    let len_b = col_length cols.(0) in
    let vv = int_view cols.(0) and lonv = int_view cols.(1) and latv = int_view cols.(2) in
    for i = 0 to len_b - 1 do
      let v = S.Int.get vv i in
      A.unsafe_set lon v (Int32.of_int (S.Int.get lonv i));
      A.unsafe_set lat v (Int32.of_int (S.Int.get latv i))
    done
  in
  if use_parallel && nv_chunks > 1 then Engine_pool.Pool.iter ~n:nv_chunks scatter_vertices
  else
    for c = 0 to nv_chunks - 1 do
      scatter_vertices c
    done;

  let profiles = Array.of_list Profile.all in
  let np = Array.length profiles in
  let edge_cols =
    [ col_pos edges "source"; col_pos edges "target"; col_pos edges "length_dm" ]
    @ Array.to_list (Array.map (fun (p : Profile.t) -> col_pos edges (p.name ^ "_fwd_ds")) profiles)
    @ Array.to_list (Array.map (fun (p : Profile.t) -> col_pos edges (p.name ^ "_bwd_ds")) profiles)
  in
  let ne_chunks = PT.chunk_count edges in

  let[@inline] any_open (cols : S.Int.view array) i =
    let any = ref false in
    for k = 0 to np - 1 do
      let c = Array.unsafe_get cols k in
      if (not (S.Int.is_null c i)) && S.Int.get c i <> inf then any := true
    done;
    !any
  in
  let[@inline] load_weights (w : int32 array) (cols : S.Int.view array) i =
    let any = ref false in
    for k = 0 to np - 1 do
      let c = Array.unsafe_get cols k in
      let x = if S.Int.is_null c i then inf else S.Int.get c i in
      Array.unsafe_set w k (Int32.of_int x);
      if x <> inf then any := true
    done;
    !any
  in

  (* Pass 1: per-tail out-degrees (shared atomic [deg]), per-chunk kept rows & length. *)
  let deg = B.create B.int32 n in
  B.unsafe_zero_i32 deg 0 n;
  let chunk_kept = Array.make ne_chunks 0 in
  let chunk_len = Array.make ne_chunks 0 in
  let p1_lock = Mutex.create () in
  let p1_pool : B.int32s Queue.t = Queue.create () in
  let acquire_p1 () =
    Mutex.protect p1_lock (fun () ->
        if Queue.is_empty p1_pool then B.create B.int32 buf_cap else Queue.pop p1_pool)
  in
  let release_p1 buf = Mutex.protect p1_lock (fun () -> Queue.push buf p1_pool) in
  let pass1_chunk c =
    let cols = PT.read_chunk ~columns:edge_cols edges c in
    let len_b = col_length cols.(0) in
    let srcv = int_view cols.(0) and dstv = int_view cols.(1) and lenv = int_view cols.(2) in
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
  if use_parallel && ne_chunks > 1 then Engine_pool.Pool.iter ~n:ne_chunks pass1_chunk
  else
    for c = 0 to ne_chunks - 1 do
      pass1_chunk c
    done;

  (* Prefix sums: [first_out], per-chunk starting kept-edge id [chunk_e0], [total_length_dm]. *)
  let first_out = B.create B.int64 (n + 1) in
  A.unsafe_set first_out 0 0L;
  let acc = ref 0L in
  for u = 0 to n - 1 do
    let d_u = Int64.of_int (Int32.to_int (A.unsafe_get deg u) land 0xFFFF_FFFF) in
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

  (* Reuse [deg] as the atomic per-tail scatter cursor (zeroed in one memset). *)
  let cursor = deg in
  B.unsafe_zero_i32 cursor 0 n;

  let parallel_pass2 = use_parallel && ne_chunks > 1 in
  let need_arc_edge = need_edge_map || parallel_pass2 in
  let head = B.create B.int32 m in
  let length = B.create B.int32 m in
  let metrics = Array.init np (fun _ -> B.create B.int32 m) in
  let metric_ptrs = Engine_kernels.Chunk_ptrs.of_i32 metrics in
  let arc_edge = B.create B.int32 (if need_arc_edge then m else 0) in
  let edge_rows = B.create B.int32 (if need_edge_map then !kept_total else 0) in

  (* Pass 2: scatter arcs into CSR arrays using atomic per-tail cursors. *)
  let p2_lock = Mutex.create () in
  let p2_pool : (B.int32s * B.int32s * B.int32s * B.int32s * B.int32s * int32 array) Queue.t =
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
  let release_p2 bufs = Mutex.protect p2_lock (fun () -> Queue.push bufs p2_pool) in
  let pass2_chunk c =
    let cols = PT.read_chunk ~columns:edge_cols edges c in
    let len_b = col_length cols.(0) in
    let srcv = int_view cols.(0) and dstv = int_view cols.(1) and lenv = int_view cols.(2) in
    let fwd = Array.init np (fun k -> int_view cols.(3 + k)) in
    let bwd = Array.init np (fun k -> int_view cols.(3 + np + k)) in
    let ((tails, heads, lengths, arc_edges, w_flat, w) as bufs) = acquire_p2 () in
    Fun.protect
      ~finally:(fun () -> release_p2 bufs)
      (fun () ->
        let nb = ref 0 in
        let e = ref chunk_e0.(c) in
        let row = ref (PT.chunk_start edges c) in
        let flush () =
          if !nb > 0 then begin
            Engine_kernels.Active.csr_scatter_arcs ~tails ~heads ~lengths ~arc_edges ~w_flat
              ~w_stride:buf_cap ~np ~len:!nb ~first_out ~cursor ~out_head:head ~out_length:length
              ~out_arc_edge:arc_edge ~out_metrics:metric_ptrs;
            nb := 0
          end
        in
        for i = 0 to len_b - 1 do
          if !nb + 2 > buf_cap then flush ();
          let len_i = Int32.of_int (S.Int.get lenv i) in
          let kept = ref false in
          if load_weights w fwd i then begin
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
          if load_weights w bwd i then begin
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

  (* Pass 3: canonicalize adjacency lists by unsigned 32-bit [arc_edge] when Pass 2 ran in parallel. *)
  if parallel_pass2 && n > 0 && m > 1 then begin
    let nt = min n (max 1 (8 * Engine_pool.Pool.domains ())) in
    Engine_pool.Pool.iter ~n:nt (fun t ->
        let u_start = t * n / nt and u_end = (t + 1) * n / nt in
        Engine_kernels.Active.csr_sort_tails ~u_start ~u_end ~first_out ~arc_edge ~head ~length
          ~out_metrics:metric_ptrs)
  end;

  {
    lon;
    lat;
    first_out;
    head;
    length;
    metrics = List.mapi (fun k (p : Profile.t) -> (p.name, metrics.(k))) Profile.all;
    arc_edge;
    edge_rows;
    total_length_dm = !total_length_dm;
  }

let build ~vertices ~edges = build_gen ~need_edge_map:true ~vertices ~edges

let output oc g =
  let n = A.dim g.lon in
  if Int64.compare (A.unsafe_get g.first_out n) 0xFFFF_FFFFL > 0 then
    invalid_arg "Graph_file.output: graph exceeds 2^32 - 1 arcs for OSMGRAPH v1";
  let u32_i32 name a = { Flat_out.name; dtype = 4; count = A.dim a; write = Flat_out.int32s a } in
  let i32_i32 name a = { (u32_i32 name a) with dtype = 5 } in
  let u32_i64 name a =
    { Flat_out.name; dtype = 4; count = A.dim a; write = Flat_out.int64s_u32 a }
  in
  let sections =
    [
      u32_i64 "first_out" g.first_out;
      u32_i32 "head" g.head;
      i32_i32 "lon" g.lon;
      i32_i32 "lat" g.lat;
      u32_i32 "edge:length_dm" g.length;
    ]
    @ List.map (fun (name, a) -> u32_i32 ("edge:" ^ name) a) g.metrics
  in
  ignore (Flat_out.write oc ~magic:"OSMGRAPH" ~version:1 sections : int)

let stats g =
  let m = A.dim g.head in
  let count_open (a : int32s) =
    let c = ref 0 in
    for i = 0 to m - 1 do
      if not (Int32.equal (A.unsafe_get a i) inf_i32) then incr c
    done;
    !c
  in
  {
    nodes = A.dim g.lon;
    arcs = m;
    length_dm = g.total_length_dm;
    open_arcs = List.map (fun (name, a) -> (name, count_open a)) g.metrics;
  }

let write file ~vertices ~edges =
  let g = build_gen ~need_edge_map:false ~vertices ~edges in
  Out_channel.with_open_bin file (fun oc -> output oc g);
  stats g
