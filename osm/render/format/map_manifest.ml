open Bigarray

type box = Map_chunk.box

type layer = {
  cls : int;
  bucket : int;
  kind : Map_pack.kind;
  pass : Map_pack.pass;
  z : int;
  paint : Map_pack.paint;
}

type tier = {
  min_zoom : float;
  max_zoom : float;
  tolerance_m : float;
  grid_m : float;
  chunk_first : int;
  chunk_count : int;
}

type chunk = { offset : float; length : int; box : box; features : int; points : int; hash : string }
type label_tier = { label_first : int; label_count : int }

type t = {
  frame : Map_pack.frame;
  background : Map_pack.colour;
  classes : string array;
  layers : layer array;
  buckets : int;
  layer_step : int;
  fanout : int;
  tiers : tier array;
  chunks : chunk array;
  nodes : box array array array;
  label_classes : Map_labels.style array;
  label_tiers : label_tier array;
  label_nodes : box array array array;
  data : string;
  data_length : float;
}

let magic = "OSMMAP\000\000"
let version = 4
let level b = b land 3
let oneway b = b land 4 <> 0
let fail fmt = Printf.ksprintf (fun s -> raise (Container.Format_error s)) fmt
let hash_len = 16

let levels ~fanout leaves =
  if fanout < 2 then invalid_arg "Map_manifest.levels";
  let up boxes =
    let n = (Array.length boxes + fanout - 1) / fanout in
    Array.init n (fun i ->
        let b = ref Map_chunk.empty_box in
        for j = i * fanout to min (Array.length boxes) ((i + 1) * fanout) - 1 do
          b := Map_chunk.union !b boxes.(j)
        done;
        !b)
  in
  let rec go acc boxes = if Array.length boxes <= fanout then List.rev acc else let l = up boxes in go (l :: acc) l in
  Array.of_list (go [] leaves)

(* ---- Writing ---- *)

let f64 a = Array1.of_array float64 c_layout a
let f32 a = Array1.of_array float32 c_layout a
let i32 l = Array1.of_array int32 c_layout (Array.of_list (List.map Int32.of_int l))
let box_floats (b : box) = [ b.min_x; b.min_y; b.max_x; b.max_y ]

let to_bytes t =
  let p = t.layers in
  let layer_ints =
    i32
      (List.concat_map
         (fun l -> [ l.cls; Map_pack.kind_code l.kind; Map_pack.pass_code l.pass; l.z; l.bucket; 0; 0; 0 ])
         (Array.to_list p))
  in
  let paints =
    f32
      (Array.concat
         (List.map
            (fun l ->
              let q = l.paint in
              [|
                q.colour.r; q.colour.g; q.colour.b; q.colour.a; q.width.metres; q.width.min_px; q.width.max_px;
                q.extra_px; q.min_zoom; q.fade_zoom; 0.; 0.;
              |])
            (Array.to_list p)))
  in
  let level_list = ref [] and node_list = ref [] and n_nodes = ref 0 and n_levels = ref 0 in
  (* The levels of a tree, appended to the levels and nodes sections: its first level. *)
  let add_levels levels =
    let first = !n_levels in
    Array.iter
      (fun level ->
        level_list := !level_list @ [ !n_nodes; Array.length level ];
        Array.iter (fun b -> node_list := List.rev_append (box_floats b) !node_list) level;
        n_nodes := !n_nodes + Array.length level;
        incr n_levels)
      levels;
    float first
  in
  let tiers =
    Array.mapi
      (fun k tr ->
        let first = add_levels t.nodes.(k) in
        [|
          tr.min_zoom; tr.max_zoom; tr.tolerance_m; tr.grid_m; float tr.chunk_first; float tr.chunk_count; first;
          float (Array.length t.nodes.(k));
        |])
      t.tiers
  in
  let label_tiers =
    Array.mapi
      (fun k lt ->
        let first = add_levels t.label_nodes.(k) in
        [| float lt.label_first; float lt.label_count; first; float (Array.length t.label_nodes.(k)) |])
      t.label_tiers
  in
  let chunks =
    Array.concat
      (List.map
         (fun c ->
           Array.of_list ([ c.offset; float c.length ] @ box_floats c.box @ [ float c.features; float c.points ]))
         (Array.to_list t.chunks))
  in
  Array.iter (fun c -> if String.length c.hash <> hash_len then invalid_arg "Map_manifest.to_bytes: hash") t.chunks;
  Container.to_bytes ~magic ~version
    [
      ("frame", Container.F64 (f64 (Map_pack.frame_floats t.frame)));
      ("background", F32 (f32 [| t.background.r; t.background.g; t.background.b; t.background.a |]));
      ("class_names", Bytes (String.concat "" (List.map (fun s -> s ^ "\n") (Array.to_list t.classes))));
      ("layers", I32 layer_ints);
      ("paints", F32 paints);
      ( "meta",
        F64
          (f64
             [| float t.fanout; 0.; 0.; t.data_length; float t.buckets; float t.layer_step; 0.; 0. |]) );
      ("data_file", Bytes t.data);
      ("tiers", F64 (f64 (Array.concat (Array.to_list tiers))));
      ("chunks", F64 (f64 chunks));
      ("chunk_hash", Bytes (String.concat "" (List.map (fun c -> c.hash) (Array.to_list t.chunks))));
      ("label_names", Bytes (String.concat "" (List.map (fun (s : Map_labels.style) -> s.name ^ "\n") (Array.to_list t.label_classes))));
      ("label_styles", F32 (f32 (Array.concat (List.map Map_labels.style_floats (Array.to_list t.label_classes)))));
      ("label_tiers", F64 (f64 (Array.concat (Array.to_list label_tiers))));
      ("levels", I32 (i32 !level_list));
      ("nodes", F64 (f64 (Array.of_list (List.rev !node_list))));
    ]

(* ---- Checking ---- *)

let check t =
  let nc = Array.length t.classes in
  if t.fanout < 2 then fail "fanout %d" t.fanout;
  if t.buckets < 1 then fail "buckets %d" t.buckets;
  Array.iteri
    (fun i l ->
      if l.cls < 0 || l.cls >= nc then fail "layer %d: class %d" i l.cls;
      if l.bucket < 0 || l.bucket >= t.buckets then fail "layer %d: bucket %d" i l.bucket;
      if i > 0 && t.layers.(i - 1).z > l.z then fail "layer %d: z %d after %d (not sorted)" i l.z t.layers.(i - 1).z;
      match (l.kind, l.pass) with
      | Triangles, Fill | Segments, (Outline | Casing | Inline | Arrows) -> ()
      | _ -> fail "layer %d: pass %s does not match its kind" i (Map_pack.pass_name l.pass))
    t.layers;
  let next = ref 0 in
  Array.iteri
    (fun k tr ->
      if tr.chunk_first <> !next || tr.chunk_count < 0 then fail "tier %d: chunks %d+%d" k tr.chunk_first tr.chunk_count;
      if not (tr.min_zoom < tr.max_zoom) then fail "tier %d: zooms %g..%g" k tr.min_zoom tr.max_zoom;
      if k > 0 && t.tiers.(k - 1).max_zoom <> tr.min_zoom then fail "tier %d: zooms not contiguous" k;
      next := !next + tr.chunk_count;
      let expected = Array.map Array.length (levels ~fanout:t.fanout (Array.make tr.chunk_count Map_chunk.empty_box)) in
      if Array.map Array.length t.nodes.(k) <> expected then fail "tier %d: tree levels of the wrong sizes" k)
    t.tiers;
  if Array.length t.nodes <> Array.length t.tiers then fail "levels for %d tiers" (Array.length t.nodes);
  if Array.length t.label_tiers <> Array.length t.tiers || Array.length t.label_nodes <> Array.length t.tiers then
    fail "label tiers: %d for %d tiers" (Array.length t.label_tiers) (Array.length t.tiers);
  Array.iteri
    (fun k lt ->
      if lt.label_first <> !next || lt.label_count < 0 then fail "label tier %d: chunks %d+%d" k lt.label_first lt.label_count;
      next := !next + lt.label_count;
      let expected = Array.map Array.length (levels ~fanout:t.fanout (Array.make lt.label_count Map_chunk.empty_box)) in
      if Array.map Array.length t.label_nodes.(k) <> expected then fail "label tier %d: tree levels of the wrong sizes" k)
    t.label_tiers;
  if !next <> Array.length t.chunks then fail "tiers cover %d of %d chunks" !next (Array.length t.chunks);
  let end_ = ref 0. in
  Array.iteri
    (fun i c ->
      if Float.rem c.offset 64. <> 0. || c.offset < !end_ || c.length <= 0 then fail "chunk %d: offset %.0f" i c.offset;
      end_ := c.offset +. float c.length;
      if !end_ > t.data_length then fail "chunk %d: beyond the data (%.0f bytes)" i t.data_length;
      if String.length c.hash <> hash_len then fail "chunk %d: hash of %d bytes" i (String.length c.hash))
    t.chunks

let check_tree t =
  Array.iteri
    (fun k tr ->
      let leaves = Array.sub t.chunks tr.chunk_first tr.chunk_count |> Array.map (fun c -> c.box) in
      if levels ~fanout:t.fanout leaves <> t.nodes.(k) then fail "tier %d: node boxes are not the unions of their children" k)
    t.tiers;
  Array.iteri
    (fun k lt ->
      let leaves = Array.sub t.chunks lt.label_first lt.label_count |> Array.map (fun c -> c.box) in
      if levels ~fanout:t.fanout leaves <> t.label_nodes.(k) then
        fail "label tier %d: node boxes are not the unions of their children" k)
    t.label_tiers

(* ---- Reading ---- *)

let older =
  "a map built by an older osmq (no one-way arrows nor fades; or no labels, or explicit, stencil or coded fills): \
   rebuild it with osmq render-chunks"

let read src =
  let c = Container.read ~older ~magic ~version src in
  let frame = Map_pack.frame_of_floats (Container.f64s c "frame") in
  let bg = Container.f32s c "background" in
  if Array1.dim bg <> 4 then fail "background: %d values" (Array1.dim bg);
  let classes =
    match String.split_on_char '\n' (Container.bytes c "class_names") with
    | [] -> [||]
    | l -> Array.of_list (List.filteri (fun i _ -> i < List.length l - 1) l)
  in
  let li = Container.i32s c "layers" and lf = Container.f32s c "paints" in
  let n = Array1.dim li / 8 in
  if Array1.dim li <> n * 8 || Array1.dim lf <> n * 12 then fail "layers and paints: sizes do not match";
  let kind = function 0 -> Map_pack.Triangles | 1 -> Segments | k -> fail "layer kind %d" k in
  let pass = function 0 -> Map_pack.Fill | 1 -> Outline | 2 -> Casing | 3 -> Inline | 4 -> Arrows | p -> fail "layer pass %d" p in
  let layers =
    Array.init n (fun i ->
        let int j = Int32.to_int li.{(i * 8) + j} and fl j = lf.{(i * 12) + j} in
        {
          cls = int 0;
          kind = kind (int 1);
          pass = pass (int 2);
          z = int 3;
          bucket = int 4;
          paint =
            {
              colour = { r = fl 0; g = fl 1; b = fl 2; a = fl 3 };
              width = { metres = fl 4; min_px = fl 5; max_px = fl 6 };
              extra_px = fl 7;
              min_zoom = fl 8;
              fade_zoom = fl 9;
            };
        })
  in
  let meta = Container.f64s c "meta" in
  if Array1.dim meta < 6 then fail "meta: %d values" (Array1.dim meta);
  let tf = Container.f64s c "tiers" and cf = Container.f64s c "chunks" in
  let hashes = Container.bytes c "chunk_hash" in
  let lv = Container.i32s c "levels" and nd = Container.f64s c "nodes" in
  let nt = Array1.dim tf / 8 and nch = Array1.dim cf / 8 in
  if Array1.dim tf <> nt * 8 || Array1.dim cf <> nch * 8 then fail "tiers or chunks: sizes";
  if String.length hashes <> nch * hash_len then fail "chunk_hash: %d bytes for %d chunks" (String.length hashes) nch;
  if Array1.dim lv mod 2 <> 0 || Array1.dim nd mod 4 <> 0 then fail "levels or nodes: sizes";
  let int_of f = if Float.is_integer f && Float.abs f < 1e9 then int_of_float f else fail "not an integer: %g" f in
  let box_at a i = { Map_chunk.min_x = a.{i}; min_y = a.{i + 1}; max_x = a.{i + 2}; max_y = a.{i + 3} } in
  let chunks =
    Array.init nch (fun i ->
        let v j = cf.{(i * 8) + j} in
        {
          offset = v 0;
          length = int_of (v 1);
          box = box_at cf ((i * 8) + 2);
          features = int_of (v 6);
          points = int_of (v 7);
          hash = String.sub hashes (i * hash_len) hash_len;
        })
  in
  let nlev = Array1.dim lv / 2 and nnodes = Array1.dim nd / 4 in
  let level l =
    if l < 0 || l >= nlev then fail "level %d of %d" l nlev;
    let first = Int32.to_int lv.{2 * l} and count = Int32.to_int lv.{(2 * l) + 1} in
    if first < 0 || count < 0 || first + count > nnodes then fail "level %d: nodes %d+%d" l first count;
    Array.init count (fun i -> box_at nd (4 * (first + i)))
  in
  let tiers, nodes =
    Array.split
      (Array.init nt (fun k ->
           let v j = tf.{(k * 8) + j} in
           let lf = int_of (v 6) and lc = int_of (v 7) in
           ( {
               min_zoom = v 0;
               max_zoom = v 1;
               tolerance_m = v 2;
               grid_m = v 3;
               chunk_first = int_of (v 4);
               chunk_count = int_of (v 5);
             },
             Array.init lc (fun l -> level (lf + l)) )))
  in
  let names =
    match String.split_on_char '\n' (Container.bytes c "label_names") with
    | [] -> [||]
    | l -> Array.of_list (List.filteri (fun i _ -> i < List.length l - 1) l)
  in
  let ls = Container.f32s c "label_styles" in
  if Array1.dim ls <> 16 * Array.length names then fail "label_styles: %d values for %d classes" (Array1.dim ls) (Array.length names);
  let label_classes = Array.mapi (fun i name -> Map_labels.style_of_floats ~name (fun j -> ls.{(16 * i) + j})) names in
  let lt = Container.f64s c "label_tiers" in
  if Array1.dim lt mod 4 <> 0 then fail "label_tiers: %d values" (Array1.dim lt);
  let label_tiers, label_nodes =
    Array.split
      (Array.init (Array1.dim lt / 4) (fun k ->
           let v j = int_of lt.{(4 * k) + j} in
           ({ label_first = v 0; label_count = v 1 }, Array.init (v 3) (fun l -> level (v 2 + l)))))
  in
  let t =
    {
      frame;
      background = { r = bg.{0}; g = bg.{1}; b = bg.{2}; a = bg.{3} };
      classes;
      layers;
      fanout = int_of meta.{0};
      data_length = meta.{3};
      buckets = int_of meta.{4};
      layer_step = int_of meta.{5};
      data = Container.bytes c "data_file";
      tiers;
      chunks;
      nodes;
      label_classes;
      label_tiers;
      label_nodes;
    }
  in
  check t;
  t

(* ---- Selection ---- *)

(* The chunks [first, first + count) and the levels [lv] above them. *)
let search_in t ~first ~count lv q =
  let f = t.fanout in
  let acc = ref [] in
  (* Node [i] of level [l] (level 0: the chunks); its children are [i * f ..] of level
     [l - 1]. *)
  let rec visit l i =
    if l = 0 then begin if Map_chunk.intersects t.chunks.(first + i).box q then acc := (first + i) :: !acc end
    else if Map_chunk.intersects lv.(l - 1).(i) q then
      let n = if l = 1 then count else Array.length lv.(l - 2) in
      for c = i * f to min n ((i + 1) * f) - 1 do
        visit (l - 1) c
      done
  in
  let top = Array.length lv in
  let n = if top = 0 then count else Array.length lv.(top - 1) in
  for i = 0 to n - 1 do
    visit top i
  done;
  List.rev !acc

let search t ~tier q =
  let tr = t.tiers.(tier) in
  search_in t ~first:tr.chunk_first ~count:tr.chunk_count t.nodes.(tier) q

let search_labels t ~tier q =
  let lt = t.label_tiers.(tier) in
  search_in t ~first:lt.label_first ~count:lt.label_count t.label_nodes.(tier) q

let brute_force t ~tier q =
  let tr = t.tiers.(tier) in
  List.filter
    (fun i -> Map_chunk.intersects t.chunks.(i).box q)
    (List.init tr.chunk_count (fun k -> tr.chunk_first + k))

let brute_force_labels t ~tier q =
  let lt = t.label_tiers.(tier) in
  List.filter
    (fun i -> Map_chunk.intersects t.chunks.(i).box q)
    (List.init lt.label_count (fun k -> lt.label_first + k))

let is_label_chunk t i =
  Array.length t.label_tiers > 0 && i >= t.label_tiers.(0).label_first

let tier_of_chunk t i =
  let r = ref (-1) in
  Array.iteri (fun k tr -> if i >= tr.chunk_first && i < tr.chunk_first + tr.chunk_count then r := k) t.tiers;
  Array.iteri (fun k lt -> if i >= lt.label_first && i < lt.label_first + lt.label_count then r := k) t.label_tiers;
  if !r < 0 then invalid_arg "Map_manifest.tier_of_chunk";
  !r
