type layout = Raw | Open | Closed

type group = {
  cls : int;
  bucket : int;
  layout : layout;
  point_first : int;
  point_count : int;
  index_first : int;
  index_count : int;
  feature_first : int;
  feature_count : int;
}

type coded = { topology : string; bits : string }

type t = {
  tier : int;
  origin_x : float;
  origin_y : float;
  box : Map_chunk.box;
  quantum : float;
  groups : group array;
  part_lens : int array;
  multi_parts : (int * int) list;
  anchors : int array;
  deltas : int array;
  coded : coded;
  feat_info : int array;
  feat_id : int64 array;
}

let magic = "OSMCHUNK"
let version = 3
let fail fmt = Printf.ksprintf (fun s -> raise (Container.Format_error s)) fmt

let layout_code = function Raw -> 0 | Open -> 1 | Closed -> 2
let layout_of_code = function 0 -> Raw | 1 -> Open | 2 -> Closed | n -> fail "group: invalid layout %d" n

let i32_array a =
  Bigarray.Array1.of_array Bigarray.int32 Bigarray.c_layout (Array.map Int32.of_int a)

let groups_payload groups =
  i32_array
    (Array.of_list
       (Array.to_list groups
       |> List.concat_map (fun g ->
              [
                g.cls;
                g.bucket;
                layout_code g.layout;
                g.point_first;
                g.point_count;
                g.index_first;
                g.index_count;
                g.feature_first;
                g.feature_count;
              ])))

let zigzag_values a = Array.map Bp32.zigzag32 a

let rec to_bytes t =
  validate t;
  let chunk =
    Bigarray.Array1.of_array Bigarray.float64 Bigarray.c_layout
      [|
        float t.tier;
        t.origin_x;
        t.origin_y;
        t.box.min_x;
        t.box.min_y;
        t.box.max_x;
        t.box.max_y;
        t.quantum;
      |]
  in
  let anchors = Bp32.encode (zigzag_values t.anchors) in
  let deltas = Bp32.encode (zigzag_values t.deltas) in
  Container.to_bytes ~magic ~version
    [
      ("chunk", Container.F64 chunk);
      ("groups", Container.I32 (groups_payload t.groups));
      ("part_lens", Container.Bytes (Bp32.encode t.part_lens));
      ("multi_parts", Container.Bytes (Bp32.encode_multi_parts t.multi_parts));
      ("pt_anchors", Container.Bytes anchors);
      ("pt_deltas", Container.Bytes deltas);
      ("tri_topology", Container.Bytes t.coded.topology);
      ("tri_bits", Container.Bytes t.coded.bits);
      ("feat_info_rle", Container.Bytes (Bp32.encode_rle3 t.feat_info));
      ("feat_id_delta", Container.Bytes (Bp32.encode_deltas64 t.feat_id));
    ]



and read src =
  try
    let c = Container.read ~older:"a chunk of an older map: rebuild the map with osmq render-chunks" ~magic ~version src in
  let h = Container.f64s c "chunk" in
  if Bigarray.Array1.dim h <> 8 then fail "chunk: expected 8 values";
  let g = Container.i32s c "groups" in
  if Bigarray.Array1.dim g mod 9 <> 0 then fail "groups: values are not a multiple of 9";
  let groups =
    Array.init (Bigarray.Array1.dim g / 9) (fun k ->
        let v i = Int32.to_int g.{(9 * k) + i} in
        {
          cls = v 0;
          bucket = v 1;
          layout = layout_of_code (v 2);
          point_first = v 3;
          point_count = v 4;
          index_first = v 5;
          index_count = v 6;
          feature_first = v 7;
          feature_count = v 8;
        })
  in
  let feature_count = Array.fold_left (fun n g -> n + max 0 g.feature_count) 0 groups in
  let parts =
    Array.fold_left
      (fun n g ->
        if g.feature_count < 0 then n else n + g.feature_count)
      0 groups
  in
  let multi_parts = Bp32.decode_multi_parts (Container.bytes c "multi_parts") in
  let extra_for_feature =
    let a = Array.make feature_count 0 in
    List.iter
      (fun (i, extra) ->
        if i < 0 || i >= feature_count then fail "multi_parts feature %d out of range" i;
        a.(i) <- extra)
      multi_parts;
    a
  in
  let total_parts = parts + Array.fold_left ( + ) 0 extra_for_feature in
  let part_lens = Bp32.decode (Container.bytes c "part_lens") ~count:total_parts in
  let anchors = Bp32.decode (Container.bytes c "pt_anchors") ~count:(2 * feature_count) |> Array.map Bp32.unzigzag32 in
  let stored_vertices = Array.fold_left ( + ) 0 part_lens in
  let deltas = Bp32.decode (Container.bytes c "pt_deltas") ~count:(2 * (stored_vertices - feature_count)) |> Array.map Bp32.unzigzag32 in
  let feat_info = Bp32.decode_rle3 (Container.bytes c "feat_info_rle") ~count:feature_count in
  let feat_id = Bp32.decode_deltas64 (Container.bytes c "feat_id_delta") ~count:feature_count in
  let t =
    {
      tier = int_of_float h.{0};
      origin_x = h.{1};
      origin_y = h.{2};
      box = { Map_chunk.min_x = h.{3}; min_y = h.{4}; max_x = h.{5}; max_y = h.{6} };
      quantum = h.{7};
      groups;
      part_lens;
      multi_parts;
      anchors;
      deltas;
      coded = { topology = Container.bytes c "tri_topology"; bits = Container.bytes c "tri_bits" };
      feat_info;
      feat_id;
    }
  in
    validate t;
    t
  with
  | Bp32.Format_error m -> fail "%s" m
  | Invalid_argument m -> fail "%s" m

and validate t =
  let finite x = Float.is_finite x in
  if not (finite t.origin_x && finite t.origin_y && finite t.quantum && t.quantum > 0.)
  then fail "chunk: non-finite origin or quantum";
  let b = t.box in
  if not (finite b.min_x && finite b.min_y && finite b.max_x && finite b.max_y) then fail "chunk: non-finite box";
  let nf = Array.length t.feat_info in
  if Array.length t.feat_id <> nf then fail "feature metadata lengths differ";
  if Array.length t.anchors <> 2 * nf then fail "anchor count differs from features";
  let expected_parts =
    let n = ref nf in
    let previous = ref (-1) in
    List.iter
      (fun (i, extra) ->
        if i <= !previous || i < 0 || i >= nf || extra < 1 then fail "invalid multi_parts entry";
        previous := i;
        n := !n + extra)
      t.multi_parts;
    !n
  in
  if Array.length t.part_lens <> expected_parts then fail "part count differs from groups";
  Array.iteri (fun i l -> if l < 1 then fail "part %d has invalid length %d" i l) t.part_lens;
  Array.iteri (fun i v -> if v < 0 || v > 7 then fail "feature info %d is outside 3 bits" i) t.feat_info;
  let np = ref 0 and ni = ref 0 and feature = ref 0 and part = ref 0 in
  Array.iteri
    (fun k g ->
      if k > 0 then begin
        let p = t.groups.(k - 1) in
        if (p.cls, p.bucket) >= (g.cls, g.bucket) then fail "group %d: not sorted" k
      end;
      if g.cls < 0 || g.bucket < 0 || g.point_first < 0 || g.point_count < 0 || g.index_first < 0
         || g.index_count < 0 || g.feature_first < 0 || g.feature_count < 0
      then fail "group %d: negative field" k;
      if g.point_first <> !np || g.index_first <> !ni || g.feature_first <> !feature then
        fail "group %d: ranges are not contiguous" k;
      if g.index_count mod 3 <> 0 then fail "group %d: index count is not a multiple of 3" k;
      np := !np + g.point_count;
      ni := !ni + g.index_count;
      let group_points = ref 0 in
      for f = g.feature_first to g.feature_first + g.feature_count - 1 do
        let extra = match List.assoc_opt f t.multi_parts with Some n -> n | None -> 0 in
        let nparts = 1 + extra in
        if !part + nparts > Array.length t.part_lens then fail "group %d: parts out of range" k;
        let unpacked = ref 0 in
        for p = 0 to nparts - 1 do
          let l = t.part_lens.(!part + p) in
          let min_len = match g.layout with Raw | Closed -> 3 | Open -> 2 in
          if l < min_len then fail "feature %d: part %d is too short" f p;
          unpacked :=
            !unpacked
            + l
            + (match g.layout with Raw -> 0 | Open -> 1 | Closed -> 2)
        done;
        group_points := !group_points + !unpacked;
        part := !part + nparts
      done;
      if !group_points <> g.point_count then fail "group %d: unpacked point count differs" k;
      feature := !feature + g.feature_count)
    t.groups;
  if !feature <> nf then fail "group feature count differs from metadata (%d <> %d)" !feature nf;
  if !part <> Array.length t.part_lens then fail "part count differs from groups";
  let stored = Array.fold_left ( + ) 0 t.part_lens in
  if Array.length t.deltas <> 2 * (stored - nf) then fail "delta count differs from part lengths"

let check = validate
