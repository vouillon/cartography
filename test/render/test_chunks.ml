(* M6b chunked maps: chunk and manifest formats (round trip, corruption), the client's
   pure policies (tree search, tier choice, range coalescing, LRU), and on the data files
   (missing ones print SKIP): tiers (simplification bounds, ring validity, shattering
   conserves length and area), chunks (every feature of a tier in exactly one chunk,
   boxes containing the geometry, triangles conserving area), tree search equal to brute
   force on the real manifests, and byte-identical rebuilds (hash stability).

   OSM_NG_TEST_DB=DIR runs the extract checks on an existing assembled database too
   (e.g. Luxembourg), writing its tier tables there. *)

open Engine
open Map_format
module Build = Osm_render.Build
module Tiers = Osm_render.Tiers
module Chunk_build = Osm_render.Chunk_build
module Style = Osm_render.Style
module Geom = Spatial_geom.Geom
module Measure = Spatial_geom.Measure
module Tri_codec = Map_format.Tri_codec

let failures = ref 0

let check name ok detail =
  if ok then Printf.printf "ok   %s\n%!" name
  else begin
    incr failures;
    Printf.printf "FAIL %s: %s\n%!" name detail
  end

let raises f =
  match f () with
  | _ -> false
  | exception Container.Format_error _ -> true

let f32 a = Bigarray.Array1.of_array Bigarray.float32 Bigarray.c_layout a
let f64 a = Bigarray.Array1.of_array Bigarray.float64 Bigarray.c_layout a
let i32 a = Bigarray.Array1.of_array Bigarray.int32 Bigarray.c_layout (Array.map Int32.of_int a)
let u16 a = Bigarray.Array1.of_array Bigarray.int16_unsigned Bigarray.c_layout a
let src_of b = Container.source_of_string (Bytes.to_string b)
let br = Map_pack.break

(* ---- Synthetic formats ---- *)

let synthetic_chunk () : Map_chunk.t =
  (* Group (2, 0): a filled triangle (fill only: no closing point, no break); group
     (5, 1): one polyline. *)
  let info c b = Map_chunk.info ~cls:c ~bucket:b ~osm_type:Way ~piece:false in
  {
    tier = 3;
    origin_x = 100.;
    origin_y = -50.;
    box = { min_x = 100.; min_y = -50.; max_x = 103.; max_y = -48. };
    points = f32 [| 0.; 0.; 1.; 0.; 0.; 1.; 1.; 1.; 3.; 2.; br; br |];
    groups =
      [|
        { cls = 2; bucket = 0; point_first = 0; point_count = 3; index_first = 0; index_count = 3; ring_first = 0;
          ring_count = 1; feature_first = 0; feature_count = 1 };
        { cls = 5; bucket = 1; point_first = 3; point_count = 3; index_first = 3; index_count = 0; ring_first = 1;
          ring_count = 0; feature_first = 1; feature_count = 1 };
      |];
    indices = U16 (u16 [| 0; 1; 2 |]);
    coded = None;
    ring_first = i32 [| 0 |];
    ring_count = i32 [| 3 |];
    feat_point = i32 [| 0; 3 |];
    feat_info = Bigarray.Array1.of_array Bigarray.int32 Bigarray.c_layout [| info 2 0; info 5 1 |];
    feat_id = f64 [| 42.; 1e10 |];
  }

let arr a = Array.init (Bigarray.Array1.dim a) (Bigarray.Array1.get a)

let same_chunk (a : Map_chunk.t) (b : Map_chunk.t) =
  a.tier = b.tier && a.origin_x = b.origin_x && a.origin_y = b.origin_y && a.box = b.box
  && arr a.points = arr b.points && a.groups = b.groups
  && (match (a.indices, b.indices) with
     | U16 x, U16 y -> arr x = arr y
     | U32 x, U32 y -> arr x = arr y
     | No_indices, No_indices -> true
     | _ -> false)
  && arr a.ring_first = arr b.ring_first && arr a.ring_count = arr b.ring_count
  && arr a.feat_point = arr b.feat_point && arr a.feat_info = arr b.feat_info && arr a.feat_id = arr b.feat_id

let test_chunk_format () =
  let c = synthetic_chunk () in
  let b = Map_chunk.to_bytes c in
  let r = Map_chunk.read (src_of b) in
  check "chunk round trip" (same_chunk c r) "differs";
  check "chunk rewrite identical" (Bytes.equal b (Map_chunk.to_bytes r)) "bytes differ";
  (* 32-bit indices (chunks of more than 65,535 points: none in the extracts). *)
  let c32 = { c with indices = U32 (i32 [| 0; 1; 2 |]) } in
  let r32 = Map_chunk.read (src_of (Map_chunk.to_bytes c32)) in
  check "chunk round trip, u32 indices" (same_chunk c32 r32 && Map_chunk.index_get r32 2 = 2) "differs";
  check "chunk round trip, no indices nor rings"
    (let c0 = { c with indices = No_indices; ring_first = i32 [||]; ring_count = i32 [||];
                groups = Array.map (fun (g : Map_chunk.group) -> { g with index_count = 0; index_first = 0; ring_first = 0; ring_count = 0 }) c.groups } in
     same_chunk c0 (Map_chunk.read (src_of (Map_chunk.to_bytes c0))))
    "differs";
  check "chunk feature info"
    (Map_chunk.info_cls r.feat_info.{1} = 5 && Map_chunk.info_bucket r.feat_info.{1} = 1
    && Map_chunk.info_osm_type r.feat_info.{1} = Way && not (Map_chunk.info_piece r.feat_info.{1}))
    "";
  let bad name c' = check ("chunk rejected: " ^ name) (raises (fun () -> Map_chunk.read (src_of (Map_chunk.to_bytes c')))) "accepted" in
  bad "index out of range" { c with indices = U16 (u16 [| 0; 1; 9 |]) };
  bad "group ranges not contiguous" { c with groups = [| c.groups.(0); { (c.groups.(1)) with point_first = 4 } |] };
  bad "groups not sorted" { c with groups = [| c.groups.(1); c.groups.(0) |] };
  bad "ring touching a break" { c with ring_first = i32 [| 3 |] };
  bad "ring of 2 points" { c with ring_count = i32 [| 2 |] };
  bad "feature class differs from its group"
    { c with feat_info = Bigarray.Array1.of_array Bigarray.int32 Bigarray.c_layout [| c.feat_info.{1}; c.feat_info.{1} |] };
  check "chunk truncated rejected" (raises (fun () -> Map_chunk.read (src_of (Bytes.sub b 0 (Bytes.length b - 1))))) "accepted";
  let corrupt = Bytes.copy b in
  Bytes.set corrupt 3 'X';
  check "chunk bad magic rejected" (raises (fun () -> Map_chunk.read (src_of corrupt))) "accepted";
  (* A chunk inside a larger buffer (a coalesced range): read through a sub-source. *)
  let file = Bytes.cat (Bytes.make 128 '\001') b in
  let sub = Container.sub_source (src_of file) ~pos:128 ~len:(Bytes.length b) in
  check "chunk through a sub-source" (same_chunk c (Map_chunk.read sub)) "differs";
  check "misaligned sub-source rejected" (raises (fun () -> Container.sub_source (src_of file) ~pos:100 ~len:10)) "accepted"

let random_boxes rnd n ~spread ~size =
  Array.init n (fun _ ->
      let x = Random.State.float rnd spread and y = Random.State.float rnd spread in
      let w = Random.State.float rnd size and h = Random.State.float rnd size in
      { Map_chunk.min_x = x; min_y = y; max_x = x +. w; max_y = y +. h })

let synthetic_manifest ~fanout ~counts =
  let rnd = Random.State.make [| 7 |] in
  let chunks = ref [] and tiers = ref [] and nodes = ref [] and offset = ref 0. and first = ref 0 in
  List.iteri
    (fun k n ->
      let boxes = random_boxes rnd n ~spread:1000. ~size:(50. *. float (k + 1)) in
      Array.iter
        (fun box ->
          let length = 64 + Random.State.int rnd 1000 in
          chunks := { Map_manifest.offset = !offset; length; box; features = 1; points = 1; hash = String.make 16 'h' } :: !chunks;
          offset := Float.of_int ((int_of_float !offset + length + 63) / 64 * 64))
        boxes;
      nodes := Map_manifest.levels ~fanout boxes :: !nodes;
      tiers :=
        { Map_manifest.min_zoom = float k; max_zoom = (if k = List.length counts - 1 then infinity else float (k + 1));
          tolerance_m = 1.; grid_m = 2.; chunk_first = !first; chunk_count = n }
        :: !tiers;
      first := !first + n)
    counts;
  let paint = { Map_pack.colour = { r = 1.; g = 0.5; b = 0.25; a = 1. }; width = { metres = 2.; min_px = 1.; max_px = 4. }; extra_px = 0.; min_zoom = 3. } in
  {
    Map_manifest.frame =
      { origin_x = 1e6; origin_y = 5e6; min_x = -1.; min_y = -2.; max_x = 3.; max_y = 4.; units_per_metre = 1.5 };
    background = { r = 0.9; g = 0.9; b = 0.9; a = 1. };
    classes = [| "a"; "b" |];
    layers =
      [|
        { cls = 0; bucket = 0; kind = Triangles; pass = Fill; z = 1; paint };
        { cls = 1; bucket = 1; kind = Segments; pass = Inline; z = 5; paint };
      |];
    buckets = 2;
    layer_step = 50;
    triangles = true;
    coded = false;
    rings = false;
    fanout;
    tiers = Array.of_list (List.rev !tiers);
    chunks = Array.of_list (List.rev !chunks);
    nodes = Array.of_list (List.rev !nodes);
    data = "x.chunks";
    data_length = !offset;
  }

let round32 x = Int32.float_of_bits (Int32.bits_of_float x)

let test_manifest () =
  let m = synthetic_manifest ~fanout:4 ~counts:[ 1; 4; 5; 300 ] in
  let b = Map_manifest.to_bytes m in
  let r = Map_manifest.read (src_of b) in
  let paints_32 (l : Map_manifest.layer) =
    let p = l.paint in
    { l with paint = { p with colour = { r = round32 p.colour.r; g = round32 p.colour.g; b = round32 p.colour.b; a = round32 p.colour.a };
                              width = { metres = round32 p.width.metres; min_px = round32 p.width.min_px; max_px = round32 p.width.max_px };
                              min_zoom = round32 p.min_zoom } }
  in
  check "manifest round trip"
    (r.frame = m.frame && r.classes = m.classes && r.layers = Array.map paints_32 m.layers && r.tiers = m.tiers
    && r.chunks = m.chunks && r.nodes = m.nodes && r.data = m.data && r.data_length = m.data_length
    && r.buckets = m.buckets && r.triangles && not r.rings)
    "differs";
  check "manifest rewrite identical" (Bytes.equal b (Map_manifest.to_bytes r)) "";
  Map_manifest.check_tree r;
  check "manifest tree levels" (Array.map Array.length r.nodes.(3) = [| 75; 19; 5; 2 |]) "";
  let bad name m' = check ("manifest rejected: " ^ name) (raises (fun () -> Map_manifest.read (src_of (Map_manifest.to_bytes m')))) "accepted" in
  bad "overlapping chunks" { m with chunks = Array.mapi (fun i c -> if i = 2 then { c with Map_manifest.offset = 0. } else c) m.chunks };
  bad "chunk beyond the data" { m with data_length = 64. };
  bad "layers not sorted" { m with layers = [| m.layers.(1); m.layers.(0) |] };
  bad "bad bucket" { m with layers = [| { (m.layers.(0)) with bucket = 2 } |] };
  bad "tree of the wrong size" { m with nodes = [| [||]; [||]; [||]; [||] |] };
  check "manifest truncated rejected" (raises (fun () -> Map_manifest.read (src_of (Bytes.sub b 0 (Bytes.length b - 8))))) "";
  (* Tree search against brute force, on random queries of all sizes. *)
  let rnd = Random.State.make [| 11 |] in
  let ok = ref true and hits = ref 0 in
  for _ = 1 to 2000 do
    let q = (random_boxes rnd 1 ~spread:1100. ~size:(Random.State.float rnd 400.)).(0) in
    for tier = 0 to 3 do
      let a = Map_manifest.search r ~tier q and b = Map_manifest.brute_force r ~tier q in
      hits := !hits + List.length a;
      if a <> b then ok := false
    done
  done;
  check (Printf.sprintf "tree search = brute force (2000 random boxes, %d hits)" !hits) !ok "differs"

let test_policy () =
  let tiers = (synthetic_manifest ~fanout:4 ~counts:[ 1; 1; 1; 1 ]).tiers in
  let choose current zoom = Chunk_policy.choose_tier tiers ~current ~hysteresis:0.25 ~zoom in
  check "tier for zoom" (List.map (fun z -> Chunk_policy.tier_for_zoom tiers ~zoom:z) [ -1.; 0.; 0.9; 1.; 2.5; 3.; 30. ] = [ 0; 0; 0; 1; 2; 3; 3 ]) "";
  check "hysteresis keeps the tier near a boundary" (choose (Some 1) 2.2 = 1 && choose (Some 2) 1.8 = 2) "";
  check "hysteresis lets go beyond the margin" (choose (Some 1) 2.3 = 2 && choose (Some 2) 1.7 = 1) "";
  check "first view: no hysteresis" (choose None 2.1 = 2) "";
  let r = Chunk_policy.coalesce ~max_gap:10 [ (200., 50, "c"); (0., 64, "a"); (64., 64, "b"); (260., 4, "d"); (1000., 8, "e") ] in
  check "coalesce"
    (List.map (fun (x : _ Chunk_policy.range) -> (x.first, x.last, x.items)) r
    = [ (0., 127., [ "a"; "b" ]); (200., 263., [ "c"; "d" ]); (1000., 1007., [ "e" ]) ])
    "";
  let r = Chunk_policy.coalesce ~max_length:100 ~max_gap:10 [ (0., 64, "a"); (64., 64, "b"); (128., 30, "c") ] in
  check "coalesce, bounded length"
    (List.map (fun (x : _ Chunk_policy.range) -> x.items) r = [ [ "a" ]; [ "b"; "c" ] ])
    "";
  let module L = Chunk_policy.Lru in
  let l = L.create () in
  List.iter (fun (k, b) -> L.add l k ~bytes:b) [ (1, 10); (2, 20); (3, 30); (4, 40) ];
  L.touch l 1;
  check "lru total" (L.bytes l = 100 && L.length l = 4) "";
  check "lru victims, least recent first, skipping kept" (L.victims l ~limit:50 ~keep:(fun k -> k = 3) = [ 2; 4 ]) "";
  check "lru nothing to evict under the limit" (L.victims l ~limit:100 ~keep:(fun _ -> false) = []) "";
  L.remove l 2;
  check "lru remove" (L.bytes l = 80 && not (L.mem l 2)) ""

(* ---- Layering ---- *)

module Layering = Osm_render.Layering

let test_layering () =
  let cls name = Option.get (Array.find_index (fun (c : Style.style_class) -> c.name = name) Style.classes) in
  let primary = cls "primary" and footway = cls "footway" and wood = cls "wood" in
  check "layering buckets"
    (List.map
       (fun (c, tags) -> Layering.bucket c tags)
       [
         (primary, []); (primary, [ ("bridge", "yes") ]); (primary, [ ("bridge", "viaduct"); ("layer", "2") ]);
         (primary, [ ("layer", "5") ]); (primary, [ ("layer", "-1"); ("tunnel", "yes") ]); (primary, [ ("bridge", "no") ]);
         (footway, [ ("bridge", "yes") ]); (wood, [ ("layer", "1") ]); (primary, [ ("layer", "x") ]);
       ]
    = [ 0; 1; 2; 2; 0; 0; 1; 0; 0 ])
    "";
  (* Every layer of a bucket-b road, path or railway comes after every layer of the
     lower buckets of those classes, and the casing of a class before its inline. *)
  let layers = Layering.layers () in
  let pos f = List.filter_map Fun.id (Array.to_list (Array.mapi (fun i l -> if f l then Some i else None) layers)) in
  let ok = ref true in
  for b = 1 to Layering.buckets - 1 do
    let lower = pos (fun (l : Map_manifest.layer) -> Layering.layered l.cls && l.bucket < b) in
    let upper = pos (fun (l : Map_manifest.layer) -> Layering.layered l.cls && l.bucket = b) in
    if List.fold_left max min_int lower > List.fold_left min max_int upper then ok := false
  done;
  Array.iteri
    (fun i (l : Map_manifest.layer) ->
      if l.pass = Inline then
        Array.iteri
          (fun j (k : Map_manifest.layer) -> if k.pass = Casing && k.cls = l.cls && k.bucket = l.bucket && j > i then ok := false)
          layers)
    layers;
  check "layering: higher buckets drawn above, casings before inlines" !ok ""

(* ---- On an extract ---- *)

let ints = Type.(list int)
let read_file f = In_channel.with_open_bin f In_channel.input_all

let multi_polygon xs ys parts polygons =
  { Geom.Multi_polygon.coords = Geom.Coords.of_arrays xs ys; rings = parts; polygons }

let shape_area (_, xs, ys, parts, polygons) = Measure.multi_polygon_area_m2 (multi_polygon xs ys parts polygons)

let shape_length (closed, xs, ys, parts, _) =
  let c = Geom.Coords.of_arrays xs ys in
  let s = ref 0. in
  for k = 0 to Array.length parts - 2 do
    let p = Geom.Coords.sub c ~pos:parts.(k) ~len:(parts.(k + 1) - parts.(k)) in
    s := !s +. if closed then Measure.ring_length_m p else Measure.length_m p
  done;
  !s

(* Tier rows checked on the source features through the row function: simplification
   bounds, ring validity, conservation by shattering. *)
let check_transform name tables =
  let tiers = Tiers.defaults in
  let worst_area = Array.make (Array.length tiers) 0. and short_rings = ref 0 and checked = ref 0 in
  let cut_area_err = ref 0. and cut_len_err = ref 0. and cut = ref 0 and cut_outlines = ref 0 and outline_err = ref 0. in
  let vertices = Array.make (Array.length tiers) 0 and total = ref 0 in
  Tiers.classified tables
  |> Q.iter_rows (fun r ->
      let get n ty = Row.get r (col ~ty n) in
      let cls = get "cls" Type.int and closed = get "closed" Type.bool in
      let shape : Tiers.shape =
        ( closed, Array.of_list (get "lons" ints), Array.of_list (get "lats" ints), Array.of_list (get "parts" ints),
          Array.of_list (get "polygons" ints) )
      in
      let _, xs, _, parts, _ = shape in
      total := !total + Array.length xs;
      Array.iteri
        (fun k tier ->
          if Tiers.in_tier tier cls then begin
            let pieces, shattered = Tiers.transform tier ~cls shape in
            List.iter
              (fun (c, xs, _, parts, _) ->
                vertices.(k) <- vertices.(k) + Array.length xs;
                if c then
                  for j = 0 to Array.length parts - 2 do
                    if parts.(j + 1) - parts.(j) < 3 then incr short_rings
                  done)
              pieces;
            let fill = closed && Style.has_fill cls in
            (* Simplification moves each kept boundary within the tolerance: the area of a
               simplified, unshattered polygon differs by at most its perimeter times the
               tolerance (in metres, generously converted from Mercator). *)
            (match pieces with
            | [ s ] when fill && (not shattered) && tier.tolerance_px > 0. ->
                incr checked;
                let a0 = shape_area shape and a1 = shape_area s in
                let bound = shape_length shape *. Tiers.tolerance_m tier in
                if bound > 0. then worst_area.(k) <- Float.max worst_area.(k) (Float.abs (a1 -. a0) /. bound)
            | _ -> ());
            if shattered && tier.tolerance_px = 0. then begin
              (* Cut points are rounded to the 1e-7 degree grid (half a unit, under 1 cm):
                 errors are bounded by 1 cm times the pieces' boundary length (area) or by
                 2 cm per piece end (length). *)
              incr cut;
              let total f = List.fold_left (fun a p -> a +. f p) 0. pieces in
              let ends = total (fun (_, _, _, parts, _) -> float (2 * (Array.length parts - 1))) in
              if fill then
                cut_area_err := Float.max !cut_area_err
                    (Float.abs (total shape_area -. shape_area shape) /. (0.01 *. total shape_length))
              else if closed then begin
                incr cut_outlines;
                (* Outline-only areas are cut as lines: no ring left, length conserved. *)
                if List.exists (fun (c, _, _, _, _) -> c) pieces then outline_err := infinity
                else outline_err := Float.max !outline_err (Float.abs (total shape_length -. shape_length shape) /. (0.02 *. ends))
              end
              else cut_len_err := Float.max !cut_len_err (Float.abs (total shape_length -. shape_length shape) /. (0.02 *. ends))
            end
          end)
        tiers;
      ignore parts);
  Printf.printf "     vertices: source %d, tiers %s\n" !total (String.concat " / " (Array.to_list (Array.map string_of_int vertices)));
  check (name ^ ": no simplified ring with fewer than 3 vertices") (!short_rings = 0) (string_of_int !short_rings);
  check (name ^ ": simplified areas within perimeter x tolerance")
    (Array.for_all (fun w -> w <= 1.) worst_area)
    (String.concat " " (Array.to_list (Array.map string_of_float worst_area)));
  Printf.printf "     %d polygons simplified; worst |area change| / (perimeter x tolerance) per tier: %s\n" !checked
    (String.concat " " (Array.to_list (Array.map (Printf.sprintf "%.3f") worst_area)));
  check (name ^ ": shattering conserves area, length, outlines cut as lines")
    (!cut_area_err <= 1. && !cut_len_err <= 1. && !outline_err <= 1.)
    (Printf.sprintf "area %g length %g outline %g" !cut_area_err !cut_len_err !outline_err);
  Printf.printf "     last tier: %d features shattered (%d outlines); worst error / rounding bound: area %.2f, length %.2f, outline %.2f\n"
    !cut !cut_outlines !cut_area_err !cut_len_err !outline_err

let tri_area (p : Map_chunk.float32s) i j k =
  let x n = p.{2 * n} and y n = p.{(2 * n) + 1} in
  (((x j -. x i) *. (y k -. y i)) -. ((x k -. x i) *. (y j -. y i))) /. 2.

let ring_area (p : Map_chunk.float32s) a n =
  let s = ref 0. in
  for i = 0 to n - 1 do
    let j = if i = n - 1 then a else a + i + 1 in
    s := !s +. ((p.{2 * (a + i)} *. p.{(2 * j) + 1}) -. (p.{2 * j} *. p.{(2 * (a + i)) + 1}))
  done;
  !s /. 2.

let check_map name db ~dir =
  let manifest = Filename.concat dir (name ^ ".map") and data = Filename.concat dir (name ^ ".chunks") in
  let c0 = Sys.time () in
  let options = { Chunk_build.default_options with fill = All } in
  let m, stats = Chunk_build.build ~options db (Build.tables_of_db db) ~manifest ~data in
  Printf.printf "     built in %.1f s CPU: %d chunks, %.2f MB\n" (Sys.time () -. c0) (Array.length m.chunks) (m.data_length /. 1048576.);
  let file = read_file data in
  let src = Container.source_of_string file in
  let m' = Map_manifest.read (Container.source_of_string (read_file manifest)) in
  check (name ^ ": manifest read back") (m'.chunks = m.chunks && m'.nodes = m.nodes) "";
  (try Map_manifest.check_tree m'; check (name ^ ": tree nodes bound their children") true ""
   with Container.Format_error e -> check (name ^ ": tree nodes bound their children") false e);
  let chunks = Array.map (fun (c : Map_manifest.chunk) -> Map_chunk.read (Container.sub_source src ~pos:(int_of_float c.offset) ~len:c.length)) m.chunks in
  check (name ^ ": hashes are BLAKE2b-128 of the chunks")
    (Array.for_all2 (fun (c : Map_manifest.chunk) _ -> Digest.BLAKE128.substring file (int_of_float c.offset) c.length = c.hash) m.chunks chunks)
    "";
  (* Boxes contain the geometry. *)
  let outside = ref 0 in
  Array.iteri
    (fun i (c : Map_chunk.t) ->
      let b = m.chunks.(i).box in
      if c.box <> b then incr outside;
      for q = 0 to Map_chunk.points c - 1 do
        let x = c.points.{2 * q} and y = c.points.{(2 * q) + 1} in
        if not (Map_pack.is_break x) then
          let x = x +. c.origin_x and y = y +. c.origin_y in
          if x < b.min_x || x > b.max_x || y < b.min_y || y > b.max_y then incr outside
      done)
    chunks;
  check (name ^ ": chunk boxes contain their points") (!outside = 0) (string_of_int !outside);
  (* Coded triangles (M6c): per group, the same triangles as the stored indices, each
     wound the same way. *)
  let differ = ref 0 and decode_errors = ref 0 and coded_chunks = ref 0 in
  let triples (c : Map_chunk.t) (g : Map_chunk.group) =
    List.init (g.index_count / 3) (fun t ->
        let v j = Map_chunk.index_get c (g.index_first + (3 * t) + j) in
        let a = v 0 and b = v 1 and d = v 2 in
        if a <= b && a <= d then (a, b, d) else if b <= d then (b, d, a) else (d, a, b))
    |> List.sort compare
  in
  Array.iter
    (fun (c : Map_chunk.t) ->
      if Map_chunk.has_coded c then begin
        incr coded_chunks;
        match Tri_codec.decode c with
        | indices ->
            let d = { c with indices } in
            Array.iter (fun g -> if triples c g <> triples d g then incr differ) c.groups
        | exception Container.Format_error e ->
            incr decode_errors;
            Printf.printf "     decode: %s\n" e
      end)
    chunks;
  check (Printf.sprintf "%s: coded triangles = stored indices, per group (%d chunks)" name !coded_chunks)
    (!differ = 0 && !decode_errors = 0 && !coded_chunks > 0)
    (Printf.sprintf "%d groups differ, %d chunks not decoded" !differ !decode_errors);
  Array.iteri
    (fun k (s : Chunk_build.tier_stats) ->
      let explicit = List.fold_left (fun a (_, n) -> a + n) 0 s.explicit_features in
      Printf.printf "     tier %d: %d features with triangles, %d explicit%s; indices %d bytes, coded %d bytes\n" k
        (s.coded_features + explicit) explicit
        (String.concat ""
           (List.filter_map
              (fun (f, n) -> if n > 0 then Some (Printf.sprintf ", %s %d" (Tri_codec.failure_name f) n) else None)
              s.explicit_features))
        s.index_bytes s.coded_bytes;
      check (Printf.sprintf "%s: tier %d: no round-trip failure of the codec" name k)
        (List.assoc Tri_codec.Round_trip s.explicit_features = 0) "")
    stats;
  (* Every row of each tier table is in exactly one chunk of that tier: same multiset of
     (type, id, piece flag, points). *)
  Array.iteri
    (fun k (tr : Map_manifest.tier) ->
      let table = Db.table db (Printf.sprintf "render/tier%d" k) ~def:Tiers.Feature.def in
      let key t id piece pts = Printf.sprintf "%s %d %b %d" t id piece pts in
      let expected = Hashtbl.create 1024 in
      Q.scan table
      |> Q.iter_rows (fun r ->
          let open Tiers.Feature in
          let cls = Row.get r cls and closed = Row.get r closed in
          let pts = Chunk_build.point_layout ~cls ~closed (Array.of_list (Row.get r parts)) in
          let k = key (Row.get r osm_type) (Row.get r osm_id) (Row.get r piece > 0) pts in
          Hashtbl.replace expected k (1 + Option.value ~default:0 (Hashtbl.find_opt expected k)));
      let found = Hashtbl.create 1024 and wrong_tier = ref 0 in
      for i = tr.chunk_first to tr.chunk_first + tr.chunk_count - 1 do
        let c = chunks.(i) in
        if c.tier <> k then incr wrong_tier;
        Array.iter
          (fun (g : Map_chunk.group) ->
            for f = g.feature_first to g.feature_first + g.feature_count - 1 do
              let a = Int32.to_int c.feat_point.{f} in
              let e = if f + 1 < g.feature_first + g.feature_count then Int32.to_int c.feat_point.{f + 1} else g.point_first + g.point_count in
              let info = c.feat_info.{f} in
              let t = match Map_chunk.info_osm_type info with Way -> "way" | Relation -> "relation" | Node -> "node" | Sea -> "sea" in
              let kk = key t (int_of_float c.feat_id.{f}) (Map_chunk.info_piece info) (e - a) in
              Hashtbl.replace found kk (1 + Option.value ~default:0 (Hashtbl.find_opt found kk))
            done)
          c.groups
      done;
      let same = Hashtbl.length expected = Hashtbl.length found && Hashtbl.fold (fun k n ok -> ok && Hashtbl.find_opt found k = Some n) expected true in
      check (Printf.sprintf "%s: tier %d: each of its %d rows in exactly one chunk" name k (Table.length table)) (same && !wrong_tier = 0)
        (Printf.sprintf "%d distinct expected, %d found" (Hashtbl.length expected) (Hashtbl.length found)))
    m.tiers;
  (* Triangles against rings, per class, on the stored float32 coordinates. *)
  let n = Style.count in
  let tri = Array.make n 0. and tri_abs = Array.make n 0. and rings = Array.make n 0. in
  let last = Array.length m.tiers - 1 in
  Array.iter
    (fun (c : Map_chunk.t) ->
      if c.tier = last then
        Array.iter
          (fun (g : Map_chunk.group) ->
            for t = 0 to (g.index_count / 3) - 1 do
              let v j = Map_chunk.index_get c (g.index_first + (3 * t) + j) in
              let a = tri_area c.points (v 0) (v 1) (v 2) in
              tri.(g.cls) <- tri.(g.cls) +. a;
              tri_abs.(g.cls) <- tri_abs.(g.cls) +. Float.abs a
            done;
            for r = g.ring_first to g.ring_first + g.ring_count - 1 do
              rings.(g.cls) <- rings.(g.cls) +. ring_area c.points (Int32.to_int c.ring_first.{r}) (Int32.to_int c.ring_count.{r})
            done)
          c.groups)
    chunks;
  let total_r = Array.fold_left ( +. ) 0. rings and total_t = Array.fold_left ( +. ) 0. tri in
  let total_abs = Array.fold_left ( +. ) 0. tri_abs in
  for c = 0 to n - 1 do
    if rings.(c) > 0. then
      Printf.printf "     %-16s rings %14.1f  triangles %+.1e  |triangles| %+.1e (relative, Mercator m2)\n" (Style.name c) rings.(c)
        ((tri.(c) -. rings.(c)) /. rings.(c)) ((tri_abs.(c) -. rings.(c)) /. rings.(c))
  done;
  (* Polygons the triangulation covers only partly (degenerate input, see test_render)
     lose a little area; overlapping triangles would add some. *)
  check (name ^ ": last tier: triangle area = ring area (rel. 1e-3)")
    (Float.abs (total_t -. total_r) <= 1e-3 *. total_r && total_abs -. total_r <= 1e-3 *. total_r)
    (Printf.sprintf "rings %.1f triangles %.1f |triangles| %.1f" total_r total_t total_abs);
  (* Tree search on the real manifest. *)
  let rnd = Random.State.make [| 5 |] in
  let f = m.frame in
  let ok = ref true and hits = ref 0 in
  for _ = 1 to 1000 do
    let w = Random.State.float rnd (f.max_x -. f.min_x) and h = Random.State.float rnd (f.max_y -. f.min_y) in
    let x = f.min_x +. Random.State.float rnd (f.max_x -. f.min_x) -. (w /. 2.) and y = f.min_y +. Random.State.float rnd (f.max_y -. f.min_y) -. (h /. 2.) in
    let q = { Map_chunk.min_x = x; min_y = y; max_x = x +. (w /. 8.); max_y = y +. (h /. 8.) } in
    Array.iteri
      (fun tier _ ->
        let a = Map_manifest.search m ~tier q in
        hits := !hits + List.length a;
        if a <> Map_manifest.brute_force m ~tier q then ok := false)
      m.tiers
  done;
  check (Printf.sprintf "%s: tree search = brute force (1000 boxes, %d hits)" name !hits) !ok "";
  (m, stats, file, read_file manifest)

let test_db name db ~work =
  check_transform name (Build.tables_of_db db);
  let dir = Filename.concat work "out" in
  if not (Sys.file_exists dir) then Sys.mkdir dir 0o755;
  let _, _, data, manifest = check_map name db ~dir in
  if Sys.getenv_opt "OSM_NG_TEST_REBUILD" <> Some "0" then begin
    (* Hash stability: a second build, with two domains and a small memory budget. *)
    let dir2 = Filename.concat work "again" in
    if not (Sys.file_exists dir2) then Sys.mkdir dir2 0o755;
    Config.set_domains 2;
    Config.set_memory_budget (Some (16 * 1024 * 1024));
    let options = { Chunk_build.default_options with fill = All } in
    let _ = Chunk_build.build ~options db (Build.tables_of_db db) ~manifest:(Filename.concat dir2 (name ^ ".map")) ~data:(Filename.concat dir2 (name ^ ".chunks")) in
    Config.set_domains 1;
    Config.set_memory_budget None;
    check (name ^ ": rebuild byte-identical (2 domains, 16 MB budget)")
      (read_file (Filename.concat dir2 (name ^ ".chunks")) = data && read_file (Filename.concat dir2 (name ^ ".map")) = manifest)
      "files differ"
  end

let test_extract pbf =
  let name = Filename.basename pbf |> Filename.remove_extension |> Filename.remove_extension in
  let name = match String.index_opt name '-' with Some i -> String.sub name 0 i | None -> name in
  let work = Filename.temp_dir "osm-ng-chunks-test-" "" in
  Fun.protect ~finally:(fun () -> ignore (Sys.command (Printf.sprintf "rm -rf %s" (Filename.quote work))))
  @@ fun () ->
  Printf.printf "\n=== %s\n%!" name;
  let db = Db.create (Filename.concat work "db") in
  ignore (Osm_base.load db pbf : Osm_base.stats);
  (* With the sea, in the rectangle of the PBF header (as osmq assemble --pbf). *)
  let extract =
    Option.map
      (fun (b : Osm_pbf.Header.bbox) ->
        Osm_geometry.Coast.extract_of_header ~left:b.left ~bottom:b.bottom ~right:b.right ~top:b.top)
      (Osm_pbf.Reader.with_file pbf (fun r -> (Osm_pbf.Reader.header r).bbox))
  in
  ignore (Osm_geometry.Assemble.(run ?extract (in_db db) (base_of_db db)) : Osm_geometry.Assemble.result);
  test_db name db ~work

let () =
  test_chunk_format ();
  test_manifest ();
  test_policy ();
  test_layering ();
  Array.iteri
    (fun i pbf -> if i > 0 then if Sys.file_exists pbf then test_extract pbf else Printf.printf "SKIP %s: missing\n" pbf)
    Sys.argv;
  (match Sys.getenv_opt "OSM_NG_TEST_DB" with
  | Some dir ->
      let work = Filename.temp_dir "osm-ng-chunks-test-" "" in
      Fun.protect ~finally:(fun () -> ignore (Sys.command (Printf.sprintf "rm -rf %s" (Filename.quote work))))
      @@ fun () ->
      Printf.printf "\n=== %s\n%!" dir;
      test_db (Filename.basename dir |> Filename.remove_extension) (Db.open_ dir) ~work
  | None -> ());
  if !failures > 0 then begin
    Printf.printf "%d failures\n" !failures;
    exit 1
  end
