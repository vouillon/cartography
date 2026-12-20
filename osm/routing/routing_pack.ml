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

(* A frame coordinate on the 0.1 grid ([Route_pack]: the cell pack stores the
   coordinates as integers on this grid, and must give back the monolithic pack's
   float32 values bit for bit). *)
(* [+. 0.] turns -0 (from a coordinate within 0.05 below the origin) into 0: the
   cell pack stores the integer, which gives back 0. *)
let quantise v = (Float.round (v *. 10.) /. 10.) +. 0.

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
       (Engine_core.Column.cast
          (Engine_core.Type.List Engine_core.Type.Int) col))

(* The shapes of the kept rows ([edge_rows], increasing), projected and quantised:
   [shape_first] (one offset per edge, then the total) and [shape_xy]. Two
   parallel chunk scans of the edges, the first to count the points, so that the
   coordinates go straight into float32 arrays. *)
let shapes ~frame ~edges ~(edge_rows : Graph_file.int32s) =
  let ne = Array1.dim edge_rows in
  let first = Array1.create int32 c_layout (ne + 1) in
  if ne = 0 then begin
    Array1.unsafe_set first 0 0l;
    (first, Array1.create float32 c_layout 0, 0)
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
            Array1.unsafe_set first e (Int32.of_int len)
          done
        end);
    (* Sequential exclusive prefix sum to compute per-edge offsets. *)
    let points = ref 0 in
    for e = 0 to ne - 1 do
      let len = Int32.to_int (Array1.unsafe_get first e) land 0xFFFF_FFFF in
      Array1.unsafe_set first e (Int32.of_int !points);
      points := !points + len
    done;
    let total_points = !points in
    if total_points > 0xFFFF_FFFF then
      invalid_arg
        "Routing_pack.shapes: exceeds 2^32 - 1 shape points for OSMROUTE v3";
    Array1.unsafe_set first ne (Int32.of_int total_points);
    (* Pass 2: project and quantise coordinates directly into disjoint ranges of [xy]. *)
    let xy = Array1.create float32 c_layout (2 * total_points) in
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
            let k0 = Int32.to_int (Array1.unsafe_get first e) land 0xFFFF_FFFF in
            for p = 0 to x1 - x0 - 1 do
              let lon = Engine_core.Slice.Int_list.elem lons_v (x0 + p) in
              let lat = Engine_core.Slice.Int_list.elem lats_v (y0 + p) in
              let kk = k0 + p in
              Array1.unsafe_set xy (2 * kk)
                (quantise (Map_pack.x_of_lon frame lon));
              Array1.unsafe_set xy ((2 * kk) + 1)
                (quantise (Map_pack.y_of_lat frame lat))
            done
          done
        end);
    (first, xy, total_points)
  end

(* The segments (point [k] to [k + 1] within an edge), in Hilbert order of their
   midpoints computed on the float32 values: stably radix-sorted off-heap on the 32-bit
   order-16 Hilbert key with unsigned 32-bit segment indices, supporting up to 2^32 - 1
   shape points without OCaml heap pressure or 2^30 bit-packing limits. *)
let snap_segments (first : (int32, int32_elt, c_layout) Array1.t)
    (xy : (float, float32_elt, c_layout) Array1.t) =
  let ne = Array1.dim first - 1 in
  if ne <= 0 then Engine_buffer.create Engine_buffer.int32 0
  else begin
    let[@inline] get (a : (int32, int32_elt, c_layout) Array1.t) i =
      Int32.to_int (Array1.unsafe_get a i) land 0xFFFF_FFFF
    in
    let[@inline] mid c k =
      (Array1.unsafe_get xy ((2 * k) + c)
      +. Array1.unsafe_get xy ((2 * (k + 1)) + c))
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
    let segs = Engine_buffer.create Engine_buffer.int32 n in
    Fun.protect
      ~finally:(fun () -> ignore (Engine_buffer.try_destroy keys))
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
                Array1.unsafe_set segs !i (Int32.of_int k);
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
              Engine_kernels.Active.radix_sort keys segs tmp_keys tmp_idx ~len:n
                ~bits:32)
        end);
    segs
  end

(* Conservative peak RSS estimate for building one CCH topology group.
   Measured on France (17.5M nodes, 44.6M arcs): car (25.2M open arcs) peaks at
   2.63 GB and bicycle,foot (44.4M open arcs) peaks at 5.03 GB (~115 B/open_arc).
   140 B/open_arc + 32 B/node + 64 MiB leaves ~1.4x headroom. *)
let estimate_group_bytes ~(gstats : Graph_file.stats) open_arcs =
  (open_arcs * 140) + (gstats.nodes * 32) + (64 lsl 20)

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

let write ~frame ~groups ~cch ~vertices ~edges ~tmp out =
  let graph_file = tmp ^ ".graph" in
  let arc_edge_file = tmp ^ ".arc_edge" in
  let cch_file g = Printf.sprintf "%s.%d.cch" tmp g in
  let profiles =
    Array.of_list (List.map (fun (p : Profile.t) -> p.name) Profile.all)
  in
  let groups = Route_pack.parse_groups groups profiles in
  let ng =
    Array.fold_left max (-1) (Array.sub groups 0 (Array.length profiles)) + 1
  in
  let temporary = graph_file :: arc_edge_file :: List.init ng cch_file in
  Fun.protect
    ~finally:(fun () ->
      List.iter (fun f -> try Sys.remove f with Sys_error _ -> ()) temporary)
    (fun () ->
      (* Stream the graph and arc_edge to disk (out-of-core in vertex stripes when above
         budget) so CCH builders and shape extraction never compete with CSR RAM. *)
      let gstats, edge_rows, n_arcs =
        Graph_file.write_with_edge_map ~arc_edge_file ~vertices ~edges
          graph_file
      in
      let n_edges = Array1.dim edge_rows in
      Gc.full_major ();
      let profile_list = Array.to_list profiles in
      let group_profiles =
        Array.init ng (fun gi ->
            List.filteri (fun k _ -> groups.(k) = gi) profile_list)
      in
      let group_arcs =
        Array.init ng (fun gi ->
            let n =
              List.fold_left
                (fun acc p ->
                  match
                    List.find_map
                      (fun (name, k) -> if String.equal name p then Some k else None)
                      gstats.open_arcs
                  with
                  | Some k -> max acc k
                  | None -> acc)
                0 group_profiles.(gi)
            in
            if n > 0 then n else max 1 gstats.arcs)
      in
      let total_est_bytes =
        Array.fold_left
          (fun acc a -> acc + estimate_group_bytes ~gstats a)
          0 group_arcs
      in
      let total_threads = max 1 (Engine.Config.domains ()) in
      let parallel_groups =
        ng > 1 && total_threads >= 8
        &&
        match Engine.Config.memory_budget () with
        | None -> total_est_bytes <= 16 lsl 30
        | Some b -> b >= total_est_bytes
      in
      let build_group ~threads gi =
        cch ~threads ~graph:graph_file ~open_:group_profiles.(gi) (cch_file gi)
      in
      if parallel_groups then begin
        let group_threads = split_group_threads ~total:total_threads group_arcs in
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
              | exception exn -> (match acc with None -> Some exn | some -> some))
            err handles
        in
        Option.iter raise err
      end
      else
        for gi = 0 to ng - 1 do
          build_group ~threads:total_threads gi
        done;
      let shape_first, shape_xy, points =
        Fun.protect
          ~finally:(fun () -> ignore (Engine_buffer.try_destroy edge_rows))
          (fun () -> shapes ~frame ~edges ~edge_rows)
      in
      Fun.protect
        ~finally:(fun () ->
          ignore (Engine_buffer.try_destroy shape_first);
          ignore (Engine_buffer.try_destroy shape_xy))
        (fun () ->
          let snap_seg = snap_segments shape_first shape_xy in
          let n_segments = Array1.dim snap_seg in
          Fun.protect
            ~finally:(fun () -> ignore (Engine_buffer.try_destroy snap_seg))
            (fun () ->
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
                ]
                @ List.init ng (fun g ->
                    file (Printf.sprintf "cch:%d" g) (cch_file g))
                @ [
                    section "arc_edge" 4 n_arcs (Flat_out.file arc_edge_file);
                    section "shape_first" 4 (Array1.dim shape_first)
                      (Flat_out.int32s shape_first);
                    section "shape_xy" 6 (Array1.dim shape_xy)
                      (Flat_out.float32s shape_xy);
                    section "snap_seg" 4 (Array1.dim snap_seg)
                      (Flat_out.int32s snap_seg);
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
                } ))))

let build ~frame ~groups ~cch ~vertices ~edges =
  let out = Filename.temp_file "osm-ng-routing-pack" ".routing" in
  Fun.protect
    ~finally:(fun () -> try Sys.remove out with Sys_error _ -> ())
    (fun () ->
      let cch ~threads:_ ~graph ~open_ file =
        let g = In_channel.with_open_bin graph In_channel.input_all in
        Out_channel.with_open_bin file (fun oc ->
            Out_channel.output_string oc (cch g ~open_))
      in
      let stats, _ = write ~frame ~groups ~cch ~vertices ~edges ~tmp:out out in
      let bytes = In_channel.with_open_bin out In_channel.input_all in
      (Route_pack.read (Map_format.Container.source_of_string bytes), stats))
