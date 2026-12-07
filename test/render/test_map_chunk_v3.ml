open Map_format

let source b = Container.source_of_string (Bytes.to_string b)

let () =
  let c : Map_chunk_v3.t =
    {
      tier = 3;
      origin_x = 0.;
      origin_y = 0.;
      box = { Map_chunk.min_x = 0.; min_y = 0.; max_x = 1.; max_y = 1. };
      quantum = 0.1;
      groups =
        [|
          {
            Map_chunk_v3.cls = 1;
            bucket = 0;
            layout = Map_chunk_v3.Raw;
            point_first = 0;
            point_count = 3;
            index_first = 0;
            index_count = 0;
            feature_first = 0;
            feature_count = 1;
          };
        |];
      part_lens = [| 3 |];
      multi_parts = [];
      anchors = [| 0; 0 |];
      deltas = [| 10; 0; 0; 10 |];
      coded = { Map_chunk_v3.topology = ""; bits = "" };
      feat_info = [| 1 |];
      feat_id = [| 42L |];
    }
  in
  let bytes = Map_chunk_v3.to_bytes c in
  let r = Map_chunk_v3.read (source bytes) in
  assert (r.quantum = c.quantum);
  assert (r.groups = c.groups);
  assert (r.part_lens = c.part_lens);
  assert (r.anchors = c.anchors && r.deltas = c.deltas);
  assert (r.feat_info = c.feat_info && r.feat_id = c.feat_id);
  assert (Bytes.equal bytes (Map_chunk_v3.to_bytes r));
  let v2 =
    {
      Map_chunk.tier = 3;
      origin_x = 0.;
      origin_y = 0.;
      box = c.box;
      points =
        Bigarray.Array1.of_array Bigarray.float32 Bigarray.c_layout [| 0.; 0.; 1.; 0.; 1.; 1. |];
      groups =
        [|
          {
            Map_chunk.cls = 1;
            bucket = 0;
            point_first = 0;
            point_count = 3;
            index_first = 0;
            index_count = 0;
            feature_first = 0;
            feature_count = 1;
          };
        |];
      coded = { Map_chunk.topology = ""; bits = "" };
      feat_point = Bigarray.Array1.of_array Bigarray.int32 Bigarray.c_layout [| 0l |];
      feat_info =
        Bigarray.Array1.of_array Bigarray.int32 Bigarray.c_layout
          [| Map_chunk.info ~cls:1 ~bucket:0 ~osm_type:Map_chunk.Way ~piece:false |];
      feat_id = Bigarray.Array1.of_array Bigarray.float64 Bigarray.c_layout [| 42. |];
    }
  in
  let converted = Map_chunk_v3.of_chunk ~quantum:0.1 ~fill:(fun _ -> false) v2 in
  assert (converted.groups.(0).layout = Map_chunk_v3.Raw);
  assert (converted.part_lens = [| 3 |]);
  assert (converted.anchors = [| -5; -5 |]);
  assert (converted.deltas = [| 10; 0; 0; 10 |]);
  let expanded = Map_chunk_v3.to_chunk converted in
  Map_chunk.check expanded;
  assert (Map_chunk.points expanded = 3);
  assert (expanded.points.{0} = -0.5 && expanded.points.{2} = 0.5 && expanded.points.{5} = 0.5)
