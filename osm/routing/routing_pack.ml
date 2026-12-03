open Engine
open Bigarray
module Map_pack = Map_format.Map_pack
module Route_pack = Map_format.Route_pack

type stats = { graph : Graph_file.stats; edges : int; shape_points : int; segments : int }

let hilbert_order xs ys =
  let n = Array.length xs in
  let range a = Array.fold_left (fun (lo, hi) x -> (Float.min lo x, Float.max hi x)) (infinity, neg_infinity) a in
  let x0, x1 = range xs and y0, y1 = range ys in
  let side = 65535. in
  let q v lo hi = if hi > lo then int_of_float ((v -. lo) /. (hi -. lo) *. side) else 0 in
  let keys = Array.init n (fun i -> Spatial.Hilbert.key ~order:16 (q xs.(i) x0 x1) (q ys.(i) y0 y1)) in
  let order = Array.init n Fun.id in
  Array.stable_sort (fun i j -> compare keys.(i) keys.(j)) order;
  order

let u32s a = Array1.of_array int32 c_layout (Array.map Int32.of_int a)

let build ~frame ~groups ~cch ~vertices ~edges =
  let g = Graph_file.build ~vertices ~edges in
  let graph = Bytes.unsafe_to_string (Graph_file.to_bytes g) in
  let profiles = Array.of_list (List.map fst g.metrics) in
  let groups = Route_pack.parse_groups groups profiles in
  let ng = Array.fold_left max (-1) (Array.sub groups 0 (Array.length profiles)) + 1 in
  let cchs =
    Array.init ng (fun gi ->
        cch graph ~open_:(List.filteri (fun k _ -> groups.(k) = gi) (Array.to_list profiles)))
  in
  (* The shapes of the kept rows, projected. *)
  let kept = Hashtbl.create (Array.length g.edge_rows) in
  Array.iter (fun r -> Hashtbl.replace kept r ()) g.edge_rows;
  let xs = Dynarray.create () and ys = Dynarray.create () and first = Dynarray.create () in
  let row = ref 0 in
  Q.scan edges
  |> Q.select [ Route_tables.Edges.lons; Route_tables.Edges.lats ]
  |> Q.iter_rows (fun r ->
      if Hashtbl.mem kept !row then begin
        Dynarray.add_last first (Dynarray.length xs);
        List.iter2
          (fun lon lat ->
            Dynarray.add_last xs (Map_pack.x_of_lon frame lon);
            Dynarray.add_last ys (Map_pack.y_of_lat frame lat))
          (Row.get r Route_tables.Edges.lons)
          (Row.get r Route_tables.Edges.lats)
      end;
      incr row);
  let points = Dynarray.length xs in
  Dynarray.add_last first points;
  let first = Dynarray.to_array first in
  let ne = Array.length first - 1 in
  assert (ne = Array.length g.edge_rows);
  let shape_xy = Array1.create float32 c_layout (2 * points) in
  Dynarray.iteri (fun i x -> shape_xy.{2 * i} <- x) xs;
  Dynarray.iteri (fun i y -> shape_xy.{(2 * i) + 1} <- y) ys;
  (* Segments, in Hilbert order of their midpoints (computed on the float32 values). *)
  let segs = Dynarray.create () in
  for e = 0 to ne - 1 do
    for k = first.(e) to first.(e + 1) - 2 do
      Dynarray.add_last segs k
    done
  done;
  let segs = Dynarray.to_array segs in
  let mid c k = (shape_xy.{(2 * k) + c} +. shape_xy.{(2 * (k + 1)) + c}) /. 2. in
  let order = hilbert_order (Array.map (mid 0) segs) (Array.map (mid 1) segs) in
  let snap_seg = Array.map (fun i -> segs.(i)) order in
  let pack : Route_pack.t =
    {
      frame;
      profiles;
      graph;
      groups;
      cchs;
      arc_edge = u32s g.arc_edge;
      shape_first = u32s first;
      shape_xy;
      snap_seg = u32s snap_seg;
    }
  in
  (pack, { graph = Graph_file.stats g; edges = ne; shape_points = points; segments = Array.length segs })
