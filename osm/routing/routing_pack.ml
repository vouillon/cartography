open Bigarray
module Map_pack = Map_format.Map_pack
module Route_pack = Map_format.Route_pack

type stats = {
  graph : Graph_file.stats;
  edges : int;
  shape_points : int;
  segments : int;
}

type sizes = { file_bytes : int; graph_bytes : int; cch_bytes : int list }

let hilbert_order xs ys =
  let n = Array.length xs in
  let range a =
    Array.fold_left
      (fun (lo, hi) x -> (Float.min lo x, Float.max hi x))
      (infinity, neg_infinity) a
  in
  let x0, x1 = range xs and y0, y1 = range ys in
  let side = 65535. in
  let q v lo hi =
    if hi >. lo then int_of_float ((v -. lo) /. (hi -. lo) *. side) else 0
  in
  let keys =
    Array.init n (fun i ->
        Spatial.Hilbert.key ~order:16 (q xs.(i) x0 x1) (q ys.(i) y0 y1))
  in
  let order = Array.init n Fun.id in
  Array.stable_sort (fun i j -> compare keys.(i) keys.(j)) order;
  order

(* A frame coordinate on the 0.1 m grid: [quantise_grid] returns the exact
   signed 32-bit integer multiple of 0.1 m stored in OSMROUTE v5 and OSMRGEOM
   (range +/-214,748 km, uniform 5 cm max error everywhere on Earth). *)
let quantise v = (Float.round (v *. 10.) /. 10.) +. 0.

let quantise_grid v =
  let q = Float.round (v *. 10.) in
  if (not (Float.is_finite q)) || q <. -2147483648. || q >. 2147483647. then
    invalid_arg
      (Printf.sprintf
         "Routing_pack.quantise_grid: coordinate %g out of i32 0.1 m grid range"
         v);
  Int32.of_float q

module PT = Engine_plan.Table

let col_pos tbl name =
  let schema = PT.schema tbl in
  let rec find i =
    if i >= Array.length schema then
      invalid_arg (Printf.sprintf "Routing_pack.shapes: missing column %s" name)
    else if String.equal (fst schema.(i)) name then i
    else find (i + 1)
  in
  find 0

let int_list_view (col : Engine_core.Column.any) =
  Engine_core.Slice.Int_list.of_slice
    (Engine_core.Slice.of_column
       (Engine_core.Column.cast (Engine_core.Type.List Engine_core.Type.Int) col))

(* Count shape points per kept edge in parallel across chunks and compute the
   exclusive prefix-sum offsets [shape_first] (unsigned 64-bit in OSMROUTE v5,
   removing the 2^32 - 2 point limit). *)
let count_shapes ~edges ~(edge_rows : Graph_file.int32s) =
  let ne = Array1.dim edge_rows in
  let first = Array1.create int64 c_layout (ne + 1) in
  if ne = 0 then begin
    Array1.unsafe_set first 0 0L;
    (first, [| 0 |], 0, 0, -1, -1)
  end
  else begin
    let nc = PT.chunk_count edges in
    let lons_col = col_pos edges "lons" in
    let lats_col = col_pos edges "lats" in
    let[@inline] edge_row i =
      Int32.to_int (Array1.unsafe_get edge_rows i) land 0xFFFF_FFFF
    in
    let lower_bound target =
      let lo = ref 0 and hi = ref ne in
      while !lo < !hi do
        let mid = (!lo + !hi) lsr 1 in
        if edge_row mid < target then lo := mid + 1 else hi := mid
      done;
      !lo
    in
    let chunk_e0 = Array.make (nc + 1) 0 in
    for c = 0 to nc - 1 do
      chunk_e0.(c) <- lower_bound (PT.chunk_start edges c)
    done;
    chunk_e0.(nc) <- lower_bound (PT.length edges);
    if chunk_e0.(nc) <> ne then
      invalid_arg "Routing_pack.shapes: edge_rows out of range";
    (* Pass 1: count shape points per kept edge in parallel across chunks. *)
    Engine_pool.Pool.iter ~n:nc (fun c ->
        let e0 = chunk_e0.(c) and e1 = chunk_e0.(c + 1) in
        if e0 < e1 then begin
          let row0 = PT.chunk_start edges c in
          let cols = PT.read_chunk ~columns:[ lons_col ] edges c in
          let lons_v = int_list_view cols.(0) in
          for e = e0 to e1 - 1 do
            let i = edge_row e - row0 in
            let len =
              Engine_core.Slice.Int_list.row_end lons_v i
              - Engine_core.Slice.Int_list.row_start lons_v i
            in
            Array1.unsafe_set first e (Int64.of_int len)
          done
        end);
    (* Sequential exclusive prefix sum to compute per-edge offsets and segment count. *)
    let points = ref 0 and segs = ref 0 in
    for e = 0 to ne - 1 do
      let len = Int64.to_int (Array1.unsafe_get first e) in
      Array1.unsafe_set first e (Int64.of_int !points);
      points := !points + len;
      if len >= 2 then segs := !segs + (len - 1)
    done;
    let total_points = !points in
    Array1.unsafe_set first ne (Int64.of_int total_points);
    (first, chunk_e0, total_points, !segs, lons_col, lats_col)
  end

(* Project and quantise kept edges in-memory into a single int32 [shape_xy]
   array on the 0.1 m grid (used when shapes + radix-sort scratch fit in RAM). *)
let project_shapes_in_memory ~frame ~edges ~(edge_rows : Graph_file.int32s)
    ~(first : (int64, int64_elt, c_layout) Array1.t) ~chunk_e0 ~total_points
    ~lons_col ~lats_col =
  let xy = Array1.create int32 c_layout (2 * total_points) in
  if total_points = 0 then xy
  else begin
    let nc = Array.length chunk_e0 - 1 in
    let[@inline] edge_row i =
      Int32.to_int (Array1.unsafe_get edge_rows i) land 0xFFFF_FFFF
    in
    Engine_pool.Pool.iter ~n:nc (fun c ->
        let e0 = chunk_e0.(c) and e1 = chunk_e0.(c + 1) in
        if e0 < e1 then begin
          let row0 = PT.chunk_start edges c in
          let cols = PT.read_chunk ~columns:[ lons_col; lats_col ] edges c in
          let lons_v = int_list_view cols.(0) in
          let lats_v = int_list_view cols.(1) in
          for e = e0 to e1 - 1 do
            let i = edge_row e - row0 in
            let x0 = Engine_core.Slice.Int_list.row_start lons_v i
            and x1 = Engine_core.Slice.Int_list.row_end lons_v i in
            let y0 = Engine_core.Slice.Int_list.row_start lats_v i in
            let k0 = Int64.to_int (Array1.unsafe_get first e) in
            for p = 0 to x1 - x0 - 1 do
              let lon = Engine_core.Slice.Int_list.elem lons_v (x0 + p) in
              let lat = Engine_core.Slice.Int_list.elem lats_v (y0 + p) in
              let kk = k0 + p in
              Array1.unsafe_set xy (2 * kk)
                (quantise_grid (Map_pack.x_of_lon frame lon));
              Array1.unsafe_set xy
                ((2 * kk) + 1)
                (quantise_grid (Map_pack.y_of_lat frame lat))
            done
          done
        end);
    xy
  end

(* Stream projected int32 [shape_xy] (0.1 m grid units) directly to
   [shape_xy_file] in parallel chunk buffers, simultaneously computing the exact
   segment midpoint bounding box (bit-identical to the in-memory path). *)
let write_shapes_streaming ~frame ~edges ~(edge_rows : Graph_file.int32s)
    ~(first : (int64, int64_elt, c_layout) Array1.t) ~chunk_e0 ~total_points
    ~lons_col ~lats_col shape_xy_file =
  let nc = Array.length chunk_e0 - 1 in
  let file_bytes = 8 * total_points in
  Out_channel.with_open_bin shape_xy_file (fun oc ->
      if file_bytes > 0 then begin
        Out_channel.seek oc (Int64.of_int (file_bytes - 1));
        Out_channel.output_char oc '\000'
      end);
  let[@inline] edge_row i =
    Int32.to_int (Array1.unsafe_get edge_rows i) land 0xFFFF_FFFF
  in
  let[@inline] first_u64 i = Int64.to_int (Array1.unsafe_get first i) in
  let cx0 = Array.make nc infinity
  and cx1 = Array.make nc neg_infinity
  and cy0 = Array.make nc infinity
  and cy1 = Array.make nc neg_infinity in
  Engine_pool.Pool.iter ~n:nc (fun c ->
      let e0 = chunk_e0.(c) and e1 = chunk_e0.(c + 1) in
      if e0 < e1 then begin
        let p_base = first_u64 e0 and p_end = first_u64 e1 in
        let pts = p_end - p_base in
        if pts > 0 then begin
          let buf = Array1.create int32 c_layout (2 * pts) in
          Fun.protect
            ~finally:(fun () -> ignore (Engine_buffer.try_destroy buf))
            (fun () ->
              let row0 = PT.chunk_start edges c in
              let cols =
                PT.read_chunk ~columns:[ lons_col; lats_col ] edges c
              in
              let lons_v = int_list_view cols.(0) in
              let lats_v = int_list_view cols.(1) in
              let lx0 = ref infinity
              and lx1 = ref neg_infinity
              and ly0 = ref infinity
              and ly1 = ref neg_infinity in
              for e = e0 to e1 - 1 do
                let i = edge_row e - row0 in
                let x0 = Engine_core.Slice.Int_list.row_start lons_v i
                and x1 = Engine_core.Slice.Int_list.row_end lons_v i in
                let y0 = Engine_core.Slice.Int_list.row_start lats_v i in
                let k0 = first_u64 e - p_base in
                let len = x1 - x0 in
                for p = 0 to len - 1 do
                  let lon = Engine_core.Slice.Int_list.elem lons_v (x0 + p) in
                  let lat = Engine_core.Slice.Int_list.elem lats_v (y0 + p) in
                  let kk = k0 + p in
                  Array1.unsafe_set buf (2 * kk)
                    (quantise_grid (Map_pack.x_of_lon frame lon));
                  Array1.unsafe_set buf
                    ((2 * kk) + 1)
                    (quantise_grid (Map_pack.y_of_lat frame lat))
                done;
                for p = 0 to len - 2 do
                  let kk = k0 + p in
                  let mx =
                    (Int32.to_float (Array1.unsafe_get buf (2 * kk))
                    +. Int32.to_float (Array1.unsafe_get buf (2 * (kk + 1))))
                    /. 2.
                  and my =
                    (Int32.to_float (Array1.unsafe_get buf ((2 * kk) + 1))
                    +. Int32.to_float
                         (Array1.unsafe_get buf ((2 * (kk + 1)) + 1)))
                    /. 2.
                  in
                  lx0 := Float.min !lx0 mx;
                  lx1 := Float.max !lx1 mx;
                  ly0 := Float.min !ly0 my;
                  ly1 := Float.max !ly1 my
                done
              done;
              cx0.(c) <- !lx0;
              cx1.(c) <- !lx1;
              cy0.(c) <- !ly0;
              cy1.(c) <- !ly1;
              let oc =
                Out_channel.open_gen
                  [ Open_wronly; Open_binary ]
                  0 shape_xy_file
              in
              Fun.protect
                ~finally:(fun () -> Out_channel.close oc)
                (fun () ->
                  Out_channel.seek oc (Int64.of_int (8 * p_base));
                  Flat_out.int32s buf oc))
        end
      end);
  let x0 = ref infinity
  and x1 = ref neg_infinity
  and y0 = ref infinity
  and y1 = ref neg_infinity in
  for c = 0 to nc - 1 do
    x0 := Float.min !x0 cx0.(c);
    x1 := Float.max !x1 cx1.(c);
    y0 := Float.min !y0 cy0.(c);
    y1 := Float.max !y1 cy1.(c)
  done;
  (!x0, !x1, !y0, !y1)

let read_exact ic buf pos len =
  let rec go off rem =
    if rem > 0 then begin
      let r = In_channel.input ic buf off rem in
      if r = 0 then invalid_arg "Routing_pack: unexpected EOF on temp file";
      go (off + r) (rem - r)
    end
  in
  go pos len

let open_bins n path_of =
  let opened = ref [] in
  try
    Array.init n (fun i ->
        let oc = Out_channel.open_bin (path_of i) in
        opened := oc :: !opened;
        oc)
  with exn ->
    List.iter Out_channel.close_noerr !opened;
    raise exn

(* Out-of-core top-bit Hilbert partitioned sort of snapping segments.
   Reads [shape_xy_file] (i32 0.1 m grid pairs) in bounded stripes, partitions
   12-byte (u32 key, u64 seg) records into [1 lsl pbits] strictly ordered
   Hilbert buckets on disk (preserving exact increasing segment order within
   each bucket for identical tie-breaking), then radix-sorts each partition
   into [snap_seg_file] as u64. Peak RAM stays bounded well below [mem_limit]
   even past 2^32 shape points. *)
let write_snap_segments_streaming
    ~(first : (int64, int64_elt, c_layout) Array1.t) ~n_segments
    ~bbox:(x0, x1, y0, y1) ~mem_limit ~tmp shape_xy_file snap_seg_file =
  let ne = Array1.dim first - 1 in
  let[@inline] first_u64 i = Int64.to_int (Array1.unsafe_get first i) in
  let target_part_mem = max (4 lsl 20) (mem_limit / 2) in
  let pbits =
    let rec pick b =
      if b >= 8 then 8
      else
        let p = 1 lsl b in
        if (n_segments + p - 1) / p * 32 <= target_part_mem then b
        else pick (b + 1)
    in
    pick 4
  in
  let n_parts = 1 lsl pbits in
  let shift = 32 - pbits in
  let part_path p = Printf.sprintf "%s.snap_p%d" tmp p in
  let part_counts = Array.make n_parts 0 in
  let cleanup_parts () =
    for p = 0 to n_parts - 1 do
      try Sys.remove (part_path p) with Sys_error _ -> ()
    done
  in
  Fun.protect ~finally:cleanup_parts (fun () ->
      (* Phase A: stream shape_xy_file in bounded edge stripes, compute Hilbert
         keys in parallel, and scatter (u32 key, u64 seg) to top-bit partitions. *)
      let part_ocs = open_bins n_parts part_path in
      let buf_cap = 32_760 in
      (* multiple of 12 *)
      let part_bufs = Array.init n_parts (fun _ -> Bytes.create buf_cap) in
      let part_pos = Array.make n_parts 0 in
      let flush_part p =
        let len = part_pos.(p) in
        if len > 0 then begin
          Out_channel.output part_ocs.(p) part_bufs.(p) 0 len;
          part_pos.(p) <- 0
        end
      in
      let close_all_parts () =
        for p = 0 to n_parts - 1 do
          (try flush_part p with _ -> ());
          try Out_channel.close part_ocs.(p) with _ -> ()
        done
      in
      Fun.protect ~finally:close_all_parts (fun () ->
          let side = 65535. in
          let[@inline] q v lo hi =
            if hi >. lo then int_of_float ((v -. lo) /. (hi -. lo) *. side)
            else 0
          in
          let stripe_target_pts =
            max 262_144 (min 2_000_000 (mem_limit / 32))
          in
          let io_buf = Bytes.create 1_048_576 in
          In_channel.with_open_bin shape_xy_file (fun ic ->
              let e0 = ref 0 in
              while !e0 < ne do
                let p_base = first_u64 !e0 in
                let e1 = ref (!e0 + 1) in
                while !e1 < ne && first_u64 !e1 - p_base < stripe_target_pts do
                  incr e1
                done;
                let e0_v = !e0 and e1_v = !e1 in
                let p_end = first_u64 e1_v in
                let pts = p_end - p_base in
                let stripe_segs = ref 0 in
                for e = e0_v to e1_v - 1 do
                  let len = first_u64 (e + 1) - first_u64 e in
                  if len >= 2 then stripe_segs := !stripe_segs + (len - 1)
                done;
                let stripe_segs = !stripe_segs in
                if stripe_segs > 0 then begin
                  let xy = Array1.create int32 c_layout (2 * pts) in
                  let s_keys =
                    Engine_buffer.create Engine_buffer.int32 stripe_segs
                  in
                  let s_segs =
                    Engine_buffer.create Engine_buffer.int64 stripe_segs
                  in
                  Fun.protect
                    ~finally:(fun () ->
                      ignore (Engine_buffer.try_destroy xy);
                      ignore (Engine_buffer.try_destroy s_keys);
                      ignore (Engine_buffer.try_destroy s_segs))
                    (fun () ->
                      (* Read 2*pts int32 values sequentially from shape_xy_file. *)
                      let total_ints = 2 * pts in
                      let f_off = ref 0 in
                      while !f_off < total_ints do
                        let nf =
                          min (Bytes.length io_buf / 4) (total_ints - !f_off)
                        in
                        read_exact ic io_buf 0 (nf * 4);
                        for j = 0 to nf - 1 do
                          Array1.unsafe_set xy (!f_off + j)
                            (Bytes.get_int32_le io_buf (j * 4))
                        done;
                        f_off := !f_off + nf
                      done;
                      let nd = Engine_pool.Pool.domains () in
                      let ne_s = e1_v - e0_v in
                      let nt =
                        if nd <= 1 || ne_s < 1024 then 1
                        else min ne_s (max 1 (4 * nd))
                      in
                      let tile_off = Array.make nt 0 in
                      let acc = ref 0 in
                      for t = 0 to nt - 1 do
                        tile_off.(t) <- !acc;
                        let te0 = e0_v + (t * ne_s / nt)
                        and te1 = e0_v + ((t + 1) * ne_s / nt) in
                        for e = te0 to te1 - 1 do
                          let len = first_u64 (e + 1) - first_u64 e in
                          if len >= 2 then acc := !acc + (len - 1)
                        done
                      done;
                      Engine_pool.Pool.iter ~n:nt (fun t ->
                          let te0 = e0_v + (t * ne_s / nt)
                          and te1 = e0_v + ((t + 1) * ne_s / nt) in
                          let out_i = ref tile_off.(t) in
                          for e = te0 to te1 - 1 do
                            let k0 = first_u64 e
                            and k1 = first_u64 (e + 1) - 2 in
                            for k = k0 to k1 do
                              let lk = k - p_base in
                              let mx =
                                (Int32.to_float (Array1.unsafe_get xy (2 * lk))
                                +. Int32.to_float
                                     (Array1.unsafe_get xy (2 * (lk + 1))))
                                /. 2.
                              and my =
                                (Int32.to_float
                                   (Array1.unsafe_get xy ((2 * lk) + 1))
                                +. Int32.to_float
                                     (Array1.unsafe_get xy ((2 * (lk + 1)) + 1))
                                )
                                /. 2.
                              in
                              let key =
                                Spatial.Hilbert.key ~order:16 (q mx x0 x1)
                                  (q my y0 y1)
                              in
                              Array1.unsafe_set s_keys !out_i (Int32.of_int key);
                              Array1.unsafe_set s_segs !out_i (Int64.of_int k);
                              incr out_i
                            done
                          done);
                      (* Scatter in exact segment order so equal-key ties match in-memory sort. *)
                      for i = 0 to stripe_segs - 1 do
                        let k32 = Array1.unsafe_get s_keys i in
                        let s64 = Array1.unsafe_get s_segs i in
                        let b = (Int32.to_int k32 land 0xFFFF_FFFF) lsr shift in
                        let pos = part_pos.(b) in
                        let pb = part_bufs.(b) in
                        Bytes.set_int32_le pb pos k32;
                        Bytes.set_int64_le pb (pos + 4) s64;
                        let next_pos = pos + 12 in
                        part_pos.(b) <- next_pos;
                        part_counts.(b) <- part_counts.(b) + 1;
                        if next_pos = buf_cap then flush_part b
                      done)
                end
                else if pts > 0 then
                  In_channel.seek ic
                    (Int64.add (In_channel.pos ic) (Int64.of_int (8 * pts)));
                e0 := e1_v
              done));
      (* Phase B: sort each Hilbert partition independently and write u64 segs
         to its disjoint byte range in snap_seg_file. Recursively sub-partitions
         any skewed bucket whose radix-sort working set (32 B/seg) exceeds
         [target_part_mem]. *)
      let rec sort_partition ~io_buf ~path ~m ~bits_left ~tag oc =
        if m <= 0 then try Sys.remove path with Sys_error _ -> ()
        else if bits_left <= 0 then begin
          (* All records in this partition share the exact same 32-bit Hilbert key:
             stream their u64 segment indices directly in arrival order (O(1) RAM). *)
          In_channel.with_open_bin path (fun ic ->
              let out_buf = Bytes.create 1_048_576 in
              let rem = ref m in
              while !rem > 0 do
                let batch =
                  min
                    (min (Bytes.length io_buf / 12) (Bytes.length out_buf / 8))
                    !rem
                in
                read_exact ic io_buf 0 (batch * 12);
                for j = 0 to batch - 1 do
                  let s64 = Bytes.get_int64_le io_buf ((j * 12) + 4) in
                  Bytes.set_int64_le out_buf (j * 8) s64
                done;
                Out_channel.output oc out_buf 0 (batch * 8);
                rem := !rem - batch
              done);
          try Sys.remove path with Sys_error _ -> ()
        end
        else if m <= 0xFFFF_FFFF && m * 32 <= target_part_mem then begin
          let keys = Engine_buffer.create Engine_buffer.int64 m in
          let segs = Engine_buffer.create Engine_buffer.int64 m in
          let order = Engine_buffer.create Engine_buffer.int32 m in
          Fun.protect
            ~finally:(fun () ->
              ignore (Engine_buffer.try_destroy keys);
              ignore (Engine_buffer.try_destroy segs);
              ignore (Engine_buffer.try_destroy order))
            (fun () ->
              In_channel.with_open_bin path (fun ic ->
                  let idx = ref 0 in
                  while !idx < m do
                    let batch = min (Bytes.length io_buf / 12) (m - !idx) in
                    read_exact ic io_buf 0 (batch * 12);
                    for j = 0 to batch - 1 do
                      let k32 = Bytes.get_int32_le io_buf (j * 12) in
                      let s64 = Bytes.get_int64_le io_buf ((j * 12) + 4) in
                      let p = !idx + j in
                      Array1.unsafe_set keys p
                        (Int64.logand (Int64.of_int32 k32) 0xFFFF_FFFFL);
                      Array1.unsafe_set segs p s64;
                      Array1.unsafe_set order p (Int32.of_int p)
                    done;
                    idx := !idx + batch
                  done);
              (try Sys.remove path with Sys_error _ -> ());
              if m > 1 then begin
                let tmp_keys = Engine_buffer.create Engine_buffer.int64 m in
                let tmp_idx = Engine_buffer.create Engine_buffer.int32 m in
                Fun.protect
                  ~finally:(fun () ->
                    ignore (Engine_buffer.try_destroy tmp_keys);
                    ignore (Engine_buffer.try_destroy tmp_idx))
                  (fun () ->
                    Engine_kernels.Active.radix_sort keys order tmp_keys tmp_idx
                      ~len:m ~bits:32)
              end;
              let per = Bytes.length io_buf / 8 in
              let i = ref 0 in
              while !i < m do
                let k = min per (m - !i) in
                for j = 0 to k - 1 do
                  let src =
                    Int32.to_int (Array1.unsafe_get order (!i + j))
                    land 0xFFFF_FFFF
                  in
                  Bytes.set_int64_le io_buf (j * 8) (Array1.unsafe_get segs src)
                done;
                Out_channel.output oc io_buf 0 (k * 8);
                i := !i + k
              done)
        end
        else begin
          let sub_bits = min 4 bits_left in
          let n_sub = 1 lsl sub_bits in
          let sub_shift = bits_left - sub_bits in
          let sub_mask = n_sub - 1 in
          let sub_path s = Printf.sprintf "%s.snap_%s_%d" tmp tag s in
          let sub_counts = Array.make n_sub 0 in
          let cleanup_sub () =
            for s = 0 to n_sub - 1 do
              try Sys.remove (sub_path s) with Sys_error _ -> ()
            done
          in
          Fun.protect ~finally:cleanup_sub (fun () ->
              let sub_ocs = open_bins n_sub sub_path in
              let sub_cap = 32_760 in
              let sub_bufs = Array.init n_sub (fun _ -> Bytes.create sub_cap) in
              let sub_pos = Array.make n_sub 0 in
              let flush_sub s =
                let len = sub_pos.(s) in
                if len > 0 then begin
                  Out_channel.output sub_ocs.(s) sub_bufs.(s) 0 len;
                  sub_pos.(s) <- 0
                end
              in
              let close_subs () =
                for s = 0 to n_sub - 1 do
                  (try flush_sub s with _ -> ());
                  try Out_channel.close sub_ocs.(s) with _ -> ()
                done
              in
              Fun.protect ~finally:close_subs (fun () ->
                  In_channel.with_open_bin path (fun ic ->
                      let rem = ref m in
                      while !rem > 0 do
                        let batch = min (Bytes.length io_buf / 12) !rem in
                        read_exact ic io_buf 0 (batch * 12);
                        for j = 0 to batch - 1 do
                          let k32 = Bytes.get_int32_le io_buf (j * 12) in
                          let s64 = Bytes.get_int64_le io_buf ((j * 12) + 4) in
                          let b =
                            ((Int32.to_int k32 land 0xFFFF_FFFF) lsr sub_shift)
                            land sub_mask
                          in
                          let pos = sub_pos.(b) in
                          let sb = sub_bufs.(b) in
                          Bytes.set_int32_le sb pos k32;
                          Bytes.set_int64_le sb (pos + 4) s64;
                          let next_pos = pos + 12 in
                          sub_pos.(b) <- next_pos;
                          sub_counts.(b) <- sub_counts.(b) + 1;
                          if next_pos = sub_cap then flush_sub b
                        done;
                        rem := !rem - batch
                      done));
              (try Sys.remove path with Sys_error _ -> ());
              for s = 0 to n_sub - 1 do
                sort_partition ~io_buf ~path:(sub_path s) ~m:sub_counts.(s)
                  ~bits_left:sub_shift
                  ~tag:(Printf.sprintf "%s_%d" tag s)
                  oc
              done)
        end
      in
      let part_off = Array.make n_parts 0 in
      let off_acc = ref 0 in
      for p = 0 to n_parts - 1 do
        part_off.(p) <- !off_acc;
        off_acc := !off_acc + (part_counts.(p) * 8)
      done;
      let max_conc =
        if Engine_pool.Pool.parallel () then
          max 1
            (min
               (Engine_pool.Pool.domains ())
               (mem_limit / max 1 target_part_mem))
        else 1
      in
      if max_conc > 1 && n_parts > 1 then begin
        (* Pre-create the output file, then sort batches of up to [max_conc]
           partitions in parallel, each writing its disjoint byte range. *)
        Out_channel.with_open_bin snap_seg_file ignore;
        let p0 = ref 0 in
        while !p0 < n_parts do
          let batch = min max_conc (n_parts - !p0) in
          let base = !p0 in
          Engine_pool.Pool.iter ~n:batch (fun j ->
              let p = base + j in
              let m = part_counts.(p) in
              if m <= 0 then
                try Sys.remove (part_path p) with Sys_error _ -> ()
              else
                let io_buf = Bytes.create 1_048_560 in
                let oc =
                  Out_channel.open_gen
                    [ Open_wronly; Open_binary ]
                    0o600 snap_seg_file
                in
                Fun.protect
                  ~finally:(fun () -> Out_channel.close_noerr oc)
                  (fun () ->
                    Out_channel.seek oc (Int64.of_int part_off.(p));
                    sort_partition ~io_buf ~path:(part_path p) ~m
                      ~bits_left:shift ~tag:(string_of_int p) oc));
          p0 := !p0 + batch
        done
      end
      else begin
        let io_buf = Bytes.create 1_048_560 in
        Out_channel.with_open_bin snap_seg_file (fun oc ->
            for p = 0 to n_parts - 1 do
              sort_partition ~io_buf ~path:(part_path p) ~m:part_counts.(p)
                ~bits_left:shift ~tag:(string_of_int p) oc
            done)
      end)

(* The segments (point [k] to [k + 1] within an edge), in Hilbert order of their
   midpoints computed on the i32 0.1 m grid coordinates: stably radix-sorted
   off-heap on the 32-bit order-16 Hilbert key with unsigned 64-bit segment
   indices. *)
let snap_segments (first : (int64, int64_elt, c_layout) Array1.t)
    (xy : (int32, int32_elt, c_layout) Array1.t) =
  let ne = Array1.dim first - 1 in
  if ne <= 0 then Engine_buffer.create Engine_buffer.int64 0
  else begin
    let[@inline] get (a : (int64, int64_elt, c_layout) Array1.t) i =
      Int64.to_int (Array1.unsafe_get a i)
    in
    let[@inline] mid c k =
      (Int32.to_float (Array1.unsafe_get xy ((2 * k) + c))
      +. Int32.to_float (Array1.unsafe_get xy ((2 * (k + 1)) + c)))
      /. 2.
    in
    let nd = Engine_pool.Pool.domains () in
    let nt = if nd <= 1 || ne < 4096 then 1 else min ne (max 1 (8 * nd)) in
    let tile_n = Array.make nt 0 in
    let tile_x0 = Array.make nt infinity in
    let tile_x1 = Array.make nt neg_infinity in
    let tile_y0 = Array.make nt infinity in
    let tile_y1 = Array.make nt neg_infinity in
    Engine_pool.Pool.iter ~n:nt (fun t ->
        let e0 = t * ne / nt and e1 = (t + 1) * ne / nt in
        let cnt = ref 0
        and lx0 = ref infinity
        and lx1 = ref neg_infinity
        and ly0 = ref infinity
        and ly1 = ref neg_infinity in
        for e = e0 to e1 - 1 do
          let k0 = get first e and k1 = get first (e + 1) - 2 in
          if k0 <= k1 then begin
            cnt := !cnt + (k1 - k0 + 1);
            for k = k0 to k1 do
              let mx = mid 0 k and my = mid 1 k in
              lx0 := Float.min !lx0 mx;
              lx1 := Float.max !lx1 mx;
              ly0 := Float.min !ly0 my;
              ly1 := Float.max !ly1 my
            done
          end
        done;
        tile_n.(t) <- !cnt;
        tile_x0.(t) <- !lx0;
        tile_x1.(t) <- !lx1;
        tile_y0.(t) <- !ly0;
        tile_y1.(t) <- !ly1);
    let tile_off = Array.make nt 0 in
    let n = ref 0
    and x0 = ref infinity
    and x1 = ref neg_infinity
    and y0 = ref infinity
    and y1 = ref neg_infinity in
    for t = 0 to nt - 1 do
      tile_off.(t) <- !n;
      n := !n + tile_n.(t);
      x0 := Float.min !x0 tile_x0.(t);
      x1 := Float.max !x1 tile_x1.(t);
      y0 := Float.min !y0 tile_y0.(t);
      y1 := Float.max !y1 tile_y1.(t)
    done;
    let n = !n and x0 = !x0 and x1 = !x1 and y0 = !y0 and y1 = !y1 in
    let side = 65535. in
    let[@inline] q v lo hi =
      if hi >. lo then int_of_float ((v -. lo) /. (hi -. lo) *. side) else 0
    in
    let keys = Engine_buffer.create Engine_buffer.int64 n in
    let segs = Engine_buffer.create Engine_buffer.int64 n in
    let order = Engine_buffer.create Engine_buffer.int32 n in
    Fun.protect
      ~finally:(fun () ->
        ignore (Engine_buffer.try_destroy keys);
        ignore (Engine_buffer.try_destroy segs);
        ignore (Engine_buffer.try_destroy order))
      (fun () ->
        Engine_pool.Pool.iter ~n:nt (fun t ->
            let e0 = t * ne / nt and e1 = (t + 1) * ne / nt in
            let i = ref tile_off.(t) in
            for e = e0 to e1 - 1 do
              let k0 = get first e and k1 = get first (e + 1) - 2 in
              for k = k0 to k1 do
                let key =
                  Spatial.Hilbert.key ~order:16
                    (q (mid 0 k) x0 x1)
                    (q (mid 1 k) y0 y1)
                in
                Array1.unsafe_set keys !i (Int64.of_int key);
                Array1.unsafe_set segs !i (Int64.of_int k);
                Array1.unsafe_set order !i (Int32.of_int !i);
                incr i
              done
            done);
        if n > 1 then begin
          let tmp_keys = Engine_buffer.create Engine_buffer.int64 n in
          let tmp_idx = Engine_buffer.create Engine_buffer.int32 n in
          Fun.protect
            ~finally:(fun () ->
              ignore (Engine_buffer.try_destroy tmp_keys);
              ignore (Engine_buffer.try_destroy tmp_idx))
            (fun () ->
              Engine_kernels.Active.radix_sort keys order tmp_keys tmp_idx
                ~len:n ~bits:32)
        end;
        let out = Engine_buffer.create Engine_buffer.int64 n in
        for i = 0 to n - 1 do
          let src = Int32.to_int (Array1.unsafe_get order i) land 0xFFFF_FFFF in
          Array1.unsafe_set out i (Array1.unsafe_get segs src)
        done;
        out)
  end

(* Conservative peak RSS estimate for building one CCH topology group.
   Measured on France (17.5M nodes, 44.6M arcs): car (25.2M open arcs) peaks at
   2.63 GB and bicycle,foot (44.4M open arcs) peaks at 5.03 GB (~115 B/open_arc).
   140 B/open_arc + 56 B/node + 64 MiB leaves ~1.4x headroom including partition
   reuse (--nodes + --previous). *)
let estimate_group_bytes ~(gstats : Graph_file.stats) ~has_turns open_arcs =
  let base = (open_arcs * 140) + (gstats.nodes * 56) + (64 lsl 20) in
  if has_turns then base + (open_arcs * 40) + (gstats.nodes * 24) else base

(* Distribute [total] worker threads across [ng] concurrent CCH builds, weighted
   quadratically by each group's open-arc count (matching FlowCutter's super-linear
   work ratio, e.g. car vs bicycle,foot gets ~1:3 threads instead of 1:1) so total
   active Rayon threads stay bounded by [total]. *)
let split_group_threads ~total group_arcs =
  let ng = Array.length group_arcs in
  let threads = Array.make ng 1 in
  let rem = total - ng in
  if rem > 0 then begin
    let weights =
      Array.map
        (fun a ->
          let x = float (max 1 a) in
          x *. x)
        group_arcs
    in
    let wsum = Array.fold_left ( +. ) 0. weights in
    let assigned = ref 0 in
    let fracs = Array.make ng (0., 0) in
    for i = 0 to ng - 1 do
      let exact = float rem *. weights.(i) /. wsum in
      let whole = int_of_float exact in
      threads.(i) <- threads.(i) + whole;
      assigned := !assigned + whole;
      fracs.(i) <- (exact -. float whole, i)
    done;
    Array.sort
      (fun (fa, ia) (fb, ib) ->
        let c = Float.compare fb fa in
        if c <> 0 then c else Int.compare ia ib)
      fracs;
    for k = 0 to rem - !assigned - 1 do
      let _, i = fracs.(k) in
      threads.(i) <- threads.(i) + 1
    done
  end;
  threads

let default_groups = "car;bicycle,foot,bicycle_fast,bicycle_safe"

type turns = { arc_edge : string; restrictions : string; copies : string }

(* The vehicle of the restrictions: a group obeys them if it is alone in it. *)
let restricted_profile = Profile.car.name

(* Off-heap in-place heapsort of parallel (way: int64, piece: int32) key arrays. *)
let sort_way_piece (ways : (int64, int64_elt, c_layout) Array1.t)
    (pieces : (int32, int32_elt, c_layout) Array1.t) n =
  let[@inline] cmp_ij i j =
    let c =
      Int64.compare (Array1.unsafe_get ways i) (Array1.unsafe_get ways j)
    in
    if c <> 0 then c
    else Int32.compare (Array1.unsafe_get pieces i) (Array1.unsafe_get pieces j)
  in
  let[@inline] swap i j =
    let tw = Array1.unsafe_get ways i in
    Array1.unsafe_set ways i (Array1.unsafe_get ways j);
    Array1.unsafe_set ways j tw;
    let tp = Array1.unsafe_get pieces i in
    Array1.unsafe_set pieces i (Array1.unsafe_get pieces j);
    Array1.unsafe_set pieces j tp
  in
  let sift_down start stop =
    let root = ref start in
    let cont = ref true in
    while !cont do
      let child = (2 * !root) + 1 in
      if child >= stop then cont := false
      else begin
        let best = ref !root in
        if cmp_ij !best child < 0 then best := child;
        if child + 1 < stop && cmp_ij !best (child + 1) < 0 then
          best := child + 1;
        if !best = !root then cont := false
        else begin
          swap !root !best;
          root := !best
        end
      end
    done
  in
  for start = (n / 2) - 1 downto 0 do
    sift_down start n
  done;
  for stop = n - 1 downto 1 do
    swap 0 stop;
    sift_down 0 stop
  done

let find_way_piece (ways : (int64, int64_elt, c_layout) Array1.t)
    (pieces : (int32, int32_elt, c_layout) Array1.t) n (w : int64) (p : int32) =
  let lo = ref 0 and hi = ref (n - 1) and found = ref (-1) in
  while !lo <= !hi && !found < 0 do
    let mid = (!lo + !hi) lsr 1 in
    let c = Int64.compare (Array1.unsafe_get ways mid) w in
    let c =
      if c <> 0 then c else Int32.compare (Array1.unsafe_get pieces mid) p
    in
    if c = 0 then found := mid
    else if c < 0 then lo := mid + 1
    else hi := mid - 1
  done;
  !found

(* Writes the restrictions as [cch build --restrictions] reads them, the edges numbered as
   in the pack. Two-pass streaming over [restrictions] + parallel chunk scan over [edges]
   using a compact off-heap sorted [(way, piece)] lookup table (no full materialization of
   restrictions in the OCaml heap, no unbounded Buffer.t). *)
let write_restrictions ~edges ~(edge_rows : Graph_file.int32s) restrictions file
    =
  let open Engine in
  let module R = Route_tables.Restrictions in
  let cap = ref 1024 and nk = ref 0 in
  let k_way = ref (Engine_buffer.create Engine_buffer.int64 !cap) in
  let k_piece = ref (Engine_buffer.create Engine_buffer.int32 !cap) in
  let grow () =
    let ncap = !cap * 2 in
    let nw = Engine_buffer.create Engine_buffer.int64 ncap in
    Array1.blit (Array1.sub !k_way 0 !nk) (Array1.sub nw 0 !nk);
    ignore (Engine_buffer.try_destroy !k_way);
    k_way := nw;
    let np = Engine_buffer.create Engine_buffer.int32 ncap in
    Array1.blit (Array1.sub !k_piece 0 !nk) (Array1.sub np 0 !nk);
    ignore (Engine_buffer.try_destroy !k_piece);
    k_piece := np;
    cap := ncap
  in
  Fun.protect
    ~finally:(fun () ->
      ignore (Engine_buffer.try_destroy !k_way);
      ignore (Engine_buffer.try_destroy !k_piece))
    (fun () ->
      Q.scan restrictions
      |> Q.iter_rows (fun r ->
          let ways = Row.get r R.ways and pieces = Row.get r R.pieces in
          List.iter2
            (fun w p ->
              if !nk = !cap then grow ();
              let i = !nk in
              Array1.unsafe_set !k_way i (Int64.of_int w);
              Array1.unsafe_set !k_piece i (Int32.of_int p);
              nk := i + 1)
            ways pieces);
      let total_k = !nk in
      if total_k = 0 then Out_channel.with_open_bin file ignore
      else begin
        let ways_ba = !k_way and pieces_ba = !k_piece in
        sort_way_piece ways_ba pieces_ba total_k;
        let nu = ref 0 in
        for i = 0 to total_k - 1 do
          let w = Array1.unsafe_get ways_ba i
          and p = Array1.unsafe_get pieces_ba i in
          if
            !nu = 0
            || not
                 (Int64.equal w (Array1.unsafe_get ways_ba (!nu - 1))
                 && Int32.equal p (Array1.unsafe_get pieces_ba (!nu - 1)))
          then begin
            Array1.unsafe_set ways_ba !nu w;
            Array1.unsafe_set pieces_ba !nu p;
            incr nu
          end
        done;
        let nu = !nu in
        let k_edge = Engine_buffer.create Engine_buffer.int32 nu in
        Array1.fill k_edge (-1l);
        Fun.protect
          ~finally:(fun () -> ignore (Engine_buffer.try_destroy k_edge))
          (fun () ->
            (* Compact way bloom filter to skip >95% of non-restricted edges in 1 probe. *)
            let bloom_bits = if nu < 100_000 then 1 lsl 23 else 1 lsl 26 in
            let bloom_mask = bloom_bits - 1 in
            let bloom = Bytes.make (bloom_bits lsr 3) '\000' in
            let[@inline] bloom_h w =
              let x = w lxor (w lsr 31) in
              let x = x * 0x2545f4914f6cdd1d in
              x lxor (x lsr 29) land bloom_mask
            in
            for i = 0 to nu - 1 do
              let h = bloom_h (Int64.to_int (Array1.unsafe_get ways_ba i)) in
              let bi = h lsr 3 in
              Bytes.unsafe_set bloom bi
                (Char.unsafe_chr
                   (Char.code (Bytes.unsafe_get bloom bi) lor (1 lsl (h land 7))))
            done;
            let ne = Array1.dim edge_rows in
            let lower_bound row =
              let lo = ref 0 and hi = ref ne in
              while !lo < !hi do
                let mid = (!lo + !hi) lsr 1 in
                if
                  Int32.to_int (Array1.unsafe_get edge_rows mid)
                  land 0xFFFF_FFFF
                  < row
                then lo := mid + 1
                else hi := mid
              done;
              !lo
            in
            let columns = [ col_pos edges "way"; col_pos edges "piece" ] in
            let ints col =
              Engine_core.(
                Slice.Int.of_slice (Slice.of_column (Column.cast Type.Int col)))
            in
            let scan_chunk c =
              let row0 = PT.chunk_start edges c
              and row1 = PT.chunk_start edges (c + 1) in
              let e_lo = lower_bound row0 and e_hi = lower_bound row1 in
              if e_lo < e_hi then begin
                let cols = PT.read_chunk ~columns edges c in
                let way = ints cols.(0) and piece = ints cols.(1) in
                for e = e_lo to e_hi - 1 do
                  let row =
                    Int32.to_int (Array1.unsafe_get edge_rows e)
                    land 0xFFFF_FFFF
                  in
                  let i = row - row0 in
                  let w = Engine_core.Slice.Int.get way i in
                  let h = bloom_h w in
                  if
                    (Char.code (Bytes.unsafe_get bloom (h lsr 3)) lsr (h land 7))
                    land 1
                    <> 0
                  then
                    let p = Engine_core.Slice.Int.get piece i in
                    let idx =
                      find_way_piece ways_ba pieces_ba nu (Int64.of_int w)
                        (Int32.of_int p)
                    in
                    if idx >= 0 then
                      Array1.unsafe_set k_edge idx (Int32.of_int e)
                done
              end
            in
            let nc = PT.chunk_count edges in
            if Engine_pool.Pool.parallel () && nc > 1 then
              Engine_pool.Pool.iter ~n:nc scan_chunk
            else
              for c = 0 to nc - 1 do
                scan_chunk c
              done;
            Out_channel.with_open_bin file (fun oc ->
                let buf = Bytes.create 65_536 in
                let pos = ref 0 in
                let flush () =
                  if !pos > 0 then begin
                    Out_channel.output oc buf 0 !pos;
                    pos := 0
                  end
                in
                let u32 v =
                  if !pos + 4 > Bytes.length buf then flush ();
                  Bytes.set_int32_le buf !pos (Int32.of_int v);
                  pos := !pos + 4
                in
                Q.scan restrictions
                |> Q.iter_rows (fun r ->
                    let only = Row.get r R.only
                    and ways = Row.get r R.ways
                    and pieces = Row.get r R.pieces
                    and reversed = Row.get r R.reversed in
                    u32 (Bool.to_int only);
                    u32 (List.length ways);
                    let rec emit ws ps rs =
                      match (ws, ps, rs) with
                      | w :: ws, p :: ps, rev :: rs ->
                          let idx =
                            find_way_piece ways_ba pieces_ba nu (Int64.of_int w)
                              (Int32.of_int p)
                          in
                          let e =
                            if idx < 0 then -1
                            else Int32.to_int (Array1.unsafe_get k_edge idx)
                          in
                          if e < 0 then
                            failwith
                              "a turn restriction on an edge that is not \
                               there: extract the routing graph again";
                          u32 ((2 * e) + rev);
                          emit ws ps rs
                      | [], [], [] -> ()
                      | _ -> invalid_arg "write_restrictions: mismatched lists"
                    in
                    emit ways pieces reversed);
                flush ()))
      end)

let write ?restrictions ?(on_before_cch = ignore) ~frame ~groups ~cch ~vertices
    ~edges ~tmp out =
  let graph_file = tmp ^ ".graph" in
  let arc_edge_file = tmp ^ ".arc_edge" in
  let cch_file g = Printf.sprintf "%s.%d.cch" tmp g in
  let profiles =
    Array.of_list
      (List.map (fun (m : Profile.metric) -> m.metric) Profile.metrics)
  in
  let groups = Route_pack.parse_groups groups profiles in
  let time_metric = Array.init (Array.length groups) Fun.id in
  List.iteri
    (fun k m ->
      let time = Profile.time_metric m in
      Array.iteri
        (fun t name ->
          if String.equal name time.metric then
            if groups.(t) = groups.(k) then time_metric.(k) <- t
            else
              failwith
                (Printf.sprintf "--groups: %s and %s in two groups" m.metric
                   name))
        profiles)
    Profile.metrics;
  let ng =
    Array.fold_left max (-1) (Array.sub groups 0 (Array.length profiles)) + 1
  in
  let shape_xy_file = tmp ^ ".shape_xy" in
  let snap_seg_file = tmp ^ ".snap_seg" in
  let restrictions_file = tmp ^ ".restrictions" in
  let edge_rows_file = tmp ^ ".edge_rows" in
  let copies_file g = Printf.sprintf "%s.%d" tmp g in
  let copy_files g =
    List.map
      (fun kind -> (kind, copies_file g ^ "." ^ kind))
      [ "copy_of"; "copy_arcs" ]
  in
  let temporary =
    graph_file :: arc_edge_file :: shape_xy_file :: snap_seg_file
    :: restrictions_file :: edge_rows_file
    :: List.concat_map
         (fun g -> cch_file g :: List.map snd (copy_files g))
         (List.init ng Fun.id)
  in
  let remove_temp () =
    List.iter (fun f -> try Sys.remove f with Sys_error _ -> ()) temporary
  in
  remove_temp ();
  Fun.protect ~finally:remove_temp (fun () ->
      (* Stream the graph and arc_edge to disk (out-of-core in vertex stripes when above
         budget) so CCH builders and shape extraction never compete with CSR RAM. *)
      let gstats, edge_rows, n_arcs =
        Graph_file.write_with_edge_map ~arc_edge_file ~vertices ~edges
          graph_file
      in
      let n_edges = Array1.dim edge_rows in
      let restrictions =
        match restrictions with
        | None -> 0
        | Some r ->
            write_restrictions ~edges ~edge_rows r restrictions_file;
            if Sys.file_exists restrictions_file then
              Flat_out.file_length restrictions_file
            else 0
      in
      (* For large graphs (e.g. Planet, >256 MiB edge_rows), spill edge_rows to
         disk across the CCH subprocesses so it does not compete for RAM. *)
      let spilled_edge_rows = n_edges * 4 > 256 lsl 20 in
      if spilled_edge_rows then begin
        Out_channel.with_open_bin edge_rows_file (fun oc ->
            Flat_out.int32s edge_rows oc);
        ignore (Engine_buffer.try_destroy edge_rows)
      end;
      on_before_cch ();
      Engine.Memory.reclaim ();
      let profile_list = Array.to_list profiles in
      let group_profiles =
        Array.init ng (fun gi ->
            List.filteri (fun k _ -> groups.(k) = gi) profile_list)
      in
      let group_has_turns gi =
        match group_profiles.(gi) with
        | [ profile ]
          when String.equal profile restricted_profile && restrictions > 0 ->
            true
        | _ -> false
      in
      let group_arcs =
        Array.init ng (fun gi ->
            let n =
              List.fold_left
                (fun acc p ->
                  match
                    List.find_map
                      (fun (name, k) ->
                        if String.equal name p then Some k else None)
                      gstats.open_arcs
                  with
                  | Some k -> max acc k
                  | None -> acc)
                0 group_profiles.(gi)
            in
            if n > 0 then n else max 1 gstats.arcs)
      in
      let total_est_bytes =
        Array.fold_left ( + ) 0
          (Array.init ng (fun gi ->
               estimate_group_bytes ~gstats ~has_turns:(group_has_turns gi)
                 group_arcs.(gi)))
      in
      let total_threads = max 1 (Engine.Config.domains ()) in
      let parent_resident = if spilled_edge_rows then 0 else n_edges * 4 in
      let parallel_groups =
        ng > 1 && total_threads >= 8
        &&
        match Engine.Config.memory_budget () with
        | None -> total_est_bytes + parent_resident <= 16 lsl 30
        | Some b -> b >= total_est_bytes + parent_resident
      in
      let build_group ~threads gi =
        let turns =
          if group_has_turns gi then
            Some
              {
                arc_edge = arc_edge_file;
                restrictions = restrictions_file;
                copies = copies_file gi;
              }
          else None
        in
        cch ~threads ~graph:graph_file ~open_:group_profiles.(gi) ~turns
          (cch_file gi)
      in
      if parallel_groups then begin
        let group_threads =
          split_group_threads ~total:total_threads group_arcs
        in
        let handles =
          List.init (ng - 1) (fun i ->
              let gi = i + 1 in
              Domain.spawn (fun () ->
                  build_group ~threads:group_threads.(gi) gi))
        in
        let err =
          try
            build_group ~threads:group_threads.(0) 0;
            None
          with exn -> Some exn
        in
        let err =
          List.fold_left
            (fun acc h ->
              match Domain.join h with
              | () -> acc
              | exception exn -> (
                  match acc with None -> Some exn | some -> some))
            err handles
        in
        Option.iter raise err
      end
      else
        for gi = 0 to ng - 1 do
          build_group ~threads:total_threads gi
        done;
      let edge_rows =
        if not spilled_edge_rows then edge_rows
        else begin
          let er = Engine_buffer.create Engine_buffer.int32 n_edges in
          In_channel.with_open_bin edge_rows_file (fun ic ->
              let buf = Bytes.create 1_048_576 in
              let idx = ref 0 in
              while !idx < n_edges do
                let batch = min (Bytes.length buf / 4) (n_edges - !idx) in
                read_exact ic buf 0 (batch * 4);
                for j = 0 to batch - 1 do
                  Array1.unsafe_set er (!idx + j)
                    (Bytes.get_int32_le buf (j * 4))
                done;
                idx := !idx + batch
              done);
          (try Sys.remove edge_rows_file with Sys_error _ -> ());
          er
        end
      in
      let shape_first, chunk_e0, points, n_segments, lons_col, lats_col =
        count_shapes ~edges ~edge_rows
      in
      let mem_limit =
        match Engine.Config.memory_budget () with
        | Some b -> max (1 lsl 20) (b / 2)
        | None -> 4 lsl 30
      in
      let est_in_mem = ((n_edges + 1) * 8) + (points * 8) + (n_segments * 32) in
      let use_streaming =
        n_segments > 0 && (n_segments > 0xFFFF_FFFF || est_in_mem > mem_limit)
      in
      Fun.protect
        ~finally:(fun () ->
          ignore (Engine_buffer.try_destroy edge_rows);
          ignore (Engine_buffer.try_destroy shape_first))
        (fun () ->
          let write_pack ~shape_xy_sec ~snap_seg_sec =
            let names =
              String.concat ""
                (Array.to_list (Array.map (fun s -> s ^ "\n") profiles))
            in
            let section name dtype count write =
              { Flat_out.name; dtype; count; write }
            in
            let file name f =
              section name 1 (Flat_out.file_length f) (Flat_out.file f)
            in
            let words name f =
              section name 4 (Flat_out.file_length f / 4) (Flat_out.file f)
            in
            let frame_floats = Map_pack.frame_floats frame in
            (* The sections of {!Map_format.Route_pack.to_bytes}, in its order. *)
            let sections =
              [
                section "frame" 7
                  (Array.length frame_floats)
                  (Flat_out.floats_f64 frame_floats);
                section "profiles" 1 (String.length names)
                  (Flat_out.string names);
                file "graph" graph_file;
                section "groups" 4 (Array.length groups)
                  (Flat_out.ints_u32 groups);
                section "time_metric" 4 (Array.length time_metric)
                  (Flat_out.ints_u32 time_metric);
              ]
              @ List.concat
                  (List.init ng (fun g ->
                       file (Printf.sprintf "cch:%d" g) (cch_file g)
                       ::
                       (if group_has_turns g then
                          List.filter_map
                            (fun (kind, f) ->
                              if Sys.file_exists f then
                                Some (words (Printf.sprintf "%s:%d" kind g) f)
                              else None)
                            (copy_files g)
                        else [])))
              @ (if restrictions > 0 then
                   [ words "restrictions" restrictions_file ]
                 else [])
              @ [
                  section "arc_edge" 4 n_arcs (Flat_out.file arc_edge_file);
                  section "shape_first" 8 (Array1.dim shape_first)
                    (Flat_out.int64s shape_first);
                  shape_xy_sec;
                  snap_seg_sec;
                ]
            in
            let bytes =
              Flat_out.write_file out ~magic:Route_pack.magic
                ~version:Route_pack.version sections
            in
            ( {
                graph = gstats;
                edges = n_edges;
                shape_points = points;
                segments = n_segments;
              },
              {
                file_bytes = bytes;
                graph_bytes = Flat_out.file_length graph_file;
                cch_bytes =
                  List.init ng (fun g -> Flat_out.file_length (cch_file g));
              } )
          in
          if use_streaming then begin
            let bbox =
              write_shapes_streaming ~frame ~edges ~edge_rows ~first:shape_first
                ~chunk_e0 ~total_points:points ~lons_col ~lats_col shape_xy_file
            in
            ignore (Engine_buffer.try_destroy edge_rows);
            write_snap_segments_streaming ~first:shape_first ~n_segments ~bbox
              ~mem_limit ~tmp shape_xy_file snap_seg_file;
            write_pack
              ~shape_xy_sec:
                {
                  Flat_out.name = "shape_xy";
                  dtype = 5;
                  count = 2 * points;
                  write = Flat_out.file shape_xy_file;
                }
              ~snap_seg_sec:
                {
                  Flat_out.name = "snap_seg";
                  dtype = 8;
                  count = n_segments;
                  write = Flat_out.file snap_seg_file;
                }
          end
          else begin
            let shape_xy =
              project_shapes_in_memory ~frame ~edges ~edge_rows
                ~first:shape_first ~chunk_e0 ~total_points:points ~lons_col
                ~lats_col
            in
            ignore (Engine_buffer.try_destroy edge_rows);
            Fun.protect
              ~finally:(fun () -> ignore (Engine_buffer.try_destroy shape_xy))
              (fun () ->
                let snap_seg = snap_segments shape_first shape_xy in
                Fun.protect
                  ~finally:(fun () ->
                    ignore (Engine_buffer.try_destroy snap_seg))
                  (fun () ->
                    write_pack
                      ~shape_xy_sec:
                        {
                          Flat_out.name = "shape_xy";
                          dtype = 5;
                          count = Array1.dim shape_xy;
                          write = Flat_out.int32s shape_xy;
                        }
                      ~snap_seg_sec:
                        {
                          Flat_out.name = "snap_seg";
                          dtype = 8;
                          count = Array1.dim snap_seg;
                          write = Flat_out.int64s snap_seg;
                        }))
          end))

let build ?restrictions ~frame ~groups ~cch ~vertices ~edges () =
  let out = Filename.temp_file "osm-ng-routing-pack" ".routing" in
  Fun.protect
    ~finally:(fun () -> try Sys.remove out with Sys_error _ -> ())
    (fun () ->
      let read f = In_channel.with_open_bin f In_channel.input_all in
      let write_file f s =
        Out_channel.with_open_bin f (fun oc -> Out_channel.output_string oc s)
      in
      let cch ~threads:_ ~graph ~open_ ~turns file =
        let restrictions = Option.map (fun t -> read t.restrictions) turns in
        let topology, copy_of, copy_arcs =
          cch (read graph) ~open_ ~restrictions
        in
        write_file file topology;
        Option.iter
          (fun t ->
            write_file (t.copies ^ ".copy_of") copy_of;
            write_file (t.copies ^ ".copy_arcs") copy_arcs)
          turns
      in
      let stats, _ =
        write ?restrictions ~frame ~groups ~cch ~vertices ~edges ~tmp:out out
      in
      let bytes = In_channel.with_open_bin out In_channel.input_all in
      (Route_pack.read (Map_format.Container.source_of_string bytes), stats))
