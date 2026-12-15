open Engine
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

(* The shapes of the kept rows ([edge_rows], increasing), projected and quantised:
   [shape_first] (one offset per edge, then the total) and [shape_xy]. Two scans of
   the edges, the first to count the points, so that the coordinates go straight into
   float32 arrays. *)
let shapes ~frame ~edges ~(edge_rows : Graph_file.int32s) =
  let ne = Array1.dim edge_rows in
  let first = Array1.create int32 c_layout (ne + 1) in
  let points = ref 0 in
  let row = ref 0 and e = ref 0 in
  let edge_row i =
    Int32.to_int (Array1.unsafe_get edge_rows i) land 0xFFFF_FFFF
  in
  Q.scan edges
  |> Q.select [ Route_tables.Edges.lons ]
  |> Q.iter_batches (fun b ->
      let lons_v =
        Slice.Int_list.of_slice (Batch.column b Route_tables.Edges.lons)
      in
      let len_b = Batch.length b in
      for i = 0 to len_b - 1 do
        if !e < ne && edge_row !e = !row then begin
          first.{!e} <- Int32.of_int !points;
          points :=
            !points
            + (Slice.Int_list.row_end lons_v i
              - Slice.Int_list.row_start lons_v i);
          incr e
        end;
        incr row
      done);
  if !points > 0xFFFF_FFFF then
    invalid_arg
      "Routing_pack.shapes: exceeds 2^32 - 1 shape points for OSMROUTE v3";
  first.{ne} <- Int32.of_int !points;
  let xy = Array1.create float32 c_layout (2 * !points) in
  let k = ref 0 in
  row := 0;
  e := 0;
  Q.scan edges
  |> Q.select [ Route_tables.Edges.lons; Route_tables.Edges.lats ]
  |> Q.iter_batches (fun b ->
      let lons_v =
        Slice.Int_list.of_slice (Batch.column b Route_tables.Edges.lons)
      in
      let lats_v =
        Slice.Int_list.of_slice (Batch.column b Route_tables.Edges.lats)
      in
      let len_b = Batch.length b in
      for i = 0 to len_b - 1 do
        if !e < ne && edge_row !e = !row then begin
          let x0 = Slice.Int_list.row_start lons_v i
          and x1 = Slice.Int_list.row_end lons_v i in
          let y0 = Slice.Int_list.row_start lats_v i in
          for p = 0 to x1 - x0 - 1 do
            let lon = Slice.Int_list.elem lons_v (x0 + p) in
            let lat = Slice.Int_list.elem lats_v (y0 + p) in
            let kk = !k in
            xy.{2 * kk} <- quantise (Map_pack.x_of_lon frame lon);
            xy.{(2 * kk) + 1} <- quantise (Map_pack.y_of_lat frame lat);
            k := kk + 1
          done;
          incr e
        end;
        incr row
      done);
  (first, xy, !points)

(* The segments (point [k] to [k + 1] within an edge), in Hilbert order of their
   midpoints computed on the float32 values: stably radix-sorted off-heap on the 32-bit
   order-16 Hilbert key with unsigned 32-bit segment indices, supporting up to 2^32 - 1
   shape points without OCaml heap pressure or 2^30 bit-packing limits. *)
let snap_segments (first : (int32, int32_elt, c_layout) Array1.t)
    (xy : (float, float32_elt, c_layout) Array1.t) =
  let ne = Array1.dim first - 1 in
  let get (a : (int32, int32_elt, c_layout) Array1.t) i =
    Int32.to_int a.{i} land 0xFFFF_FFFF
  in
  let iter f =
    for e = 0 to ne - 1 do
      for k = get first e to get first (e + 1) - 2 do
        f k
      done
    done
  in
  let mid c k = (xy.{(2 * k) + c} +. xy.{(2 * (k + 1)) + c}) /. 2. in
  let n = ref 0
  and x0 = ref infinity
  and x1 = ref neg_infinity
  and y0 = ref infinity
  and y1 = ref neg_infinity in
  iter (fun k ->
      incr n;
      x0 := Float.min !x0 (mid 0 k);
      x1 := Float.max !x1 (mid 0 k);
      y0 := Float.min !y0 (mid 1 k);
      y1 := Float.max !y1 (mid 1 k));
  let side = 65535. in
  let q v lo hi =
    if hi >. lo then int_of_float ((v -. lo) /. (hi -. lo) *. side) else 0
  in
  let n = !n in
  let keys = Engine_buffer.create Engine_buffer.int64 n in
  let segs = Engine_buffer.create Engine_buffer.int32 n in
  let i = ref 0 in
  iter (fun k ->
      let key =
        Spatial.Hilbert.key ~order:16
          (q (mid 0 k) !x0 !x1)
          (q (mid 1 k) !y0 !y1)
      in
      Array1.unsafe_set keys !i (Int64.of_int key);
      Array1.unsafe_set segs !i (Int32.of_int k);
      incr i);
  if n > 1 then begin
    let tmp_keys = Engine_buffer.create Engine_buffer.int64 n in
    let tmp_idx = Engine_buffer.create Engine_buffer.int32 n in
    Engine_kernels.Active.radix_sort keys segs tmp_keys tmp_idx ~len:n ~bits:32
  end;
  segs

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
      Gc.full_major ();
      for gi = 0 to ng - 1 do
        cch ~graph:graph_file
          ~open_:
            (List.filteri (fun k _ -> groups.(k) = gi) (Array.to_list profiles))
          (cch_file gi)
      done;
      let shape_first, shape_xy, points = shapes ~frame ~edges ~edge_rows in
      let snap_seg = snap_segments shape_first shape_xy in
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
          section "profiles" 1 (String.length names) (Flat_out.string names);
          file "graph" graph_file;
          section "groups" 4 (Array.length groups) (Flat_out.ints_u32 groups);
        ]
        @ List.init ng (fun g -> file (Printf.sprintf "cch:%d" g) (cch_file g))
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
        Out_channel.with_open_bin out (fun oc ->
            Flat_out.write oc ~magic:Route_pack.magic
              ~version:Route_pack.version sections)
      in
      ( {
          graph = gstats;
          edges = Array1.dim edge_rows;
          shape_points = points;
          segments = Array1.dim snap_seg;
        },
        {
          file_bytes = bytes;
          graph_bytes = Flat_out.file_length graph_file;
          cch_bytes = List.init ng (fun g -> Flat_out.file_length (cch_file g));
        } ))

let build ~frame ~groups ~cch ~vertices ~edges =
  let out = Filename.temp_file "osm-ng-routing-pack" ".routing" in
  Fun.protect
    ~finally:(fun () -> try Sys.remove out with Sys_error _ -> ())
    (fun () ->
      let cch ~graph ~open_ file =
        let g = In_channel.with_open_bin graph In_channel.input_all in
        Out_channel.with_open_bin file (fun oc ->
            Out_channel.output_string oc (cch g ~open_))
      in
      let stats, _ = write ~frame ~groups ~cch ~vertices ~edges ~tmp:out out in
      let bytes = In_channel.with_open_bin out In_channel.input_all in
      (Route_pack.read (Map_format.Container.source_of_string bytes), stats))
