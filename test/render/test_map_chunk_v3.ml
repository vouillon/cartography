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
  assert (Bytes.equal bytes (Map_chunk_v3.to_bytes r))
