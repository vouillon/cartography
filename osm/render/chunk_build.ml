open Engine
open Map_format
module T = Tiers.Feature

type fill = Triangles | Triangles_coded | Stencil | Both | All
type options = { target_bytes : int; fill : fill; fanout : int; tiers : Tiers.tier array }

let default_options = { target_bytes = 128 * 1024; fill = Triangles; fanout = 16; tiers = Tiers.defaults }

type tier_stats = {
  tier : Tiers.stats;
  chunks : int;
  bytes : int;
  chunk_sizes : int array;
  features : int;
  points : int;
  triangles : int;
  rings : int;
  point_bytes : int;
  index_bytes : int;
  ring_bytes : int;
  feature_bytes : int;
  coded_bytes : int;
  coded_features : int;
  explicit_features : (Tri_codec.failure * int) list;
  tier_seconds : float;
  chunk_seconds : float;
  triangulation_seconds : float;
}

let point_layout ~cls ~closed parts =
  let stroke = Style.has_stroke cls in
  let n = ref 0 in
  for k = 0 to Array.length parts - 2 do
    let len = parts.(k + 1) - parts.(k) in
    n := !n + len + if closed then if stroke then 2 else 0 else 1
  done;
  !n

(* ---- Features read from a tier table ---- *)

type feature = {
  cls : int;
  bucket : int;
  osm_type : Map_chunk.osm_type;
  osm_id : int;
  piece : bool;
  closed : bool;
  xs : float array;  (** Frame coordinates, float64. *)
  ys : float array;
  parts : int array;
  triangles : int array;  (** Indices into the feature's vertices. *)
  rings : bool;  (** Its rings are filled (stencil path). *)
  points : int;  (** {!point_layout}. *)
}

(* The bytes a feature adds to a chunk, to cut chunks of about the target size: coded
   triangles are counted as a few bytes of walk per ring and two bits per triangle. *)
let feature_bytes ~indices ~coded f =
  let nt = Array.length f.triangles / 3 in
  (8 * f.points)
  + (if indices then 2 * 3 * nt else 0)
  + (if coded && nt > 0 then (4 * (Array.length f.parts - 1)) + 1 + ((nt + 3) / 4) else 0)
  + (if f.rings then 8 * (Array.length f.parts - 1) else 0)
  + 16

(* ---- Growable arrays ---- *)

module Grow = struct
  type 'a t = { mutable a : 'a array; mutable n : int; zero : 'a }

  let create zero = { a = Array.make 1024 zero; n = 0; zero }

  let add t x =
    if t.n = Array.length t.a then begin
      let b = Array.make (2 * t.n) t.zero in
      Array.blit t.a 0 b 0 t.n;
      t.a <- b
    end;
    t.a.(t.n) <- x;
    t.n <- t.n + 1

  let length t = t.n
  let to_array t = Array.sub t.a 0 t.n
end

(* ---- One chunk ---- *)

let round32 x = Int32.float_of_bits (Int32.bits_of_float x)

(* Coded features, and those left explicit by reason. *)
type coded_stats = { mutable coded : int; explicit : int array (* by Tri_codec.failures *) }

let failure_index f =
  let rec go i = function [] -> assert false | g :: rest -> if g = f then i else go (i + 1) rest in
  go 0 Tri_codec.failures

let encode ~tier ~indices ~coded ~coded_stats features : Map_chunk.t =
  (* Origin: the centre of the features' bounds, rounded to the metre. *)
  let b = ref Map_chunk.empty_box in
  List.iter
    (fun f ->
      Array.iteri
        (fun i x -> b := Map_chunk.union !b { min_x = x; min_y = f.ys.(i); max_x = x; max_y = f.ys.(i) })
        f.xs)
    features;
  let ox = Float.round ((!b.min_x +. !b.max_x) /. 2.) and oy = Float.round ((!b.min_y +. !b.max_y) /. 2.) in
  let features =
    List.stable_sort (fun a b -> compare (a.cls, a.bucket) (b.cls, b.bucket)) features
  in
  let total_points = List.fold_left (fun n f -> n + f.points) 0 features in
  let pts = Grow.create 0. and idx = Grow.create 0 and rf = Grow.create 0 and rc = Grow.create 0 in
  let fp = Grow.create 0 and fi = Grow.create 0l and fid = Grow.create 0. in
  let box = ref Map_chunk.empty_box in
  let point x y =
    let x = round32 (x -. ox) and y = round32 (y -. oy) in
    Grow.add pts x;
    Grow.add pts y;
    box := Map_chunk.union !box { min_x = x +. ox; min_y = y +. oy; max_x = x +. ox; max_y = y +. oy }
  in
  let break () =
    Grow.add pts Map_pack.break;
    Grow.add pts Map_pack.break
  in
  let groups = ref [] in
  let current = ref None in
  (* Coded triangles: the features of a group with triangles, in order (points relative to
     the feature's first one). *)
  let writer = Tri_codec.writer () and pending = ref [] in
  let close_group () =
    match !current with
    | None -> ()
    | Some (cls, bucket, p0, i0, r0, f0) ->
        if coded && Grow.length idx > i0 then
          List.iter
            (fun tris ->
              match Tri_codec.add_feature writer tris with
              | None -> if Array.length tris > 0 then coded_stats.coded <- coded_stats.coded + 1
              | Some f -> coded_stats.explicit.(failure_index f) <- coded_stats.explicit.(failure_index f) + 1)
            (List.rev !pending);
        pending := [];
        groups :=
          {
            Map_chunk.cls;
            bucket;
            point_first = p0;
            point_count = (Grow.length pts / 2) - p0;
            index_first = i0;
            index_count = Grow.length idx - i0;
            ring_first = r0;
            ring_count = Grow.length rf - r0;
            feature_first = f0;
            feature_count = Grow.length fp - f0;
          }
          :: !groups
  in
  List.iter
    (fun f ->
      (match !current with
      | Some (c, bk, _, _, _, _) when c = f.cls && bk = f.bucket -> ()
      | _ ->
          close_group ();
          current := Some (f.cls, f.bucket, Grow.length pts / 2, Grow.length idx, Grow.length rf, Grow.length fp));
      let first_point = Grow.length pts / 2 in
      Grow.add fp first_point;
      Grow.add fi (Map_chunk.info ~cls:f.cls ~bucket:f.bucket ~osm_type:f.osm_type ~piece:f.piece);
      Grow.add fid (float f.osm_id);
      let stroke = Style.has_stroke f.cls in
      (* Chunk point of each vertex of the feature. *)
      let at = Array.make (Array.length f.xs) 0 in
      for k = 0 to Array.length f.parts - 2 do
        let a = f.parts.(k) and e = f.parts.(k + 1) in
        let start = Grow.length pts / 2 in
        for v = a to e - 1 do
          at.(v) <- Grow.length pts / 2;
          point f.xs.(v) f.ys.(v)
        done;
        if f.closed then begin
          if f.rings then begin
            Grow.add rf start;
            Grow.add rc (e - a)
          end;
          if stroke then begin
            point f.xs.(a) f.ys.(a);
            break ()
          end
        end
        else break ()
      done;
      Array.iter (fun v -> Grow.add idx at.(v)) f.triangles;
      if coded then pending := Array.map (fun v -> at.(v) - first_point) f.triangles :: !pending)
    features;
  close_group ();
  assert (Grow.length pts / 2 = total_points);
  let f32 g = Bigarray.Array1.of_array Bigarray.float32 Bigarray.c_layout (Grow.to_array g) in
  let i32 g = Bigarray.Array1.of_array Bigarray.int32 Bigarray.c_layout (Array.map Int32.of_int (Grow.to_array g)) in
  let has_triangles = List.exists (fun f -> Array.length f.triangles > 0) features in
  let indices : Map_chunk.indices =
    if not (indices && has_triangles) then No_indices
    else if total_points <= Map_chunk.max_u16_points then
      U16 (Bigarray.Array1.of_array Bigarray.int16_unsigned Bigarray.c_layout (Grow.to_array idx))
    else U32 (i32 idx)
  in
  {
    tier;
    origin_x = ox;
    origin_y = oy;
    box = !box;
    points = f32 pts;
    groups = Array.of_list (List.rev !groups);
    indices;
    coded = (if coded && has_triangles then Some { topology = Tri_codec.topology writer; bits = Tri_codec.bits writer } else None);
    ring_first = i32 rf;
    ring_count = i32 rc;
    feat_point = i32 fp;
    feat_info = Bigarray.Array1.of_array Bigarray.int32 Bigarray.c_layout (Grow.to_array fi);
    feat_id = Bigarray.Array1.of_array Bigarray.float64 Bigarray.c_layout (Grow.to_array fid);
  }

(* ---- The map ---- *)

let triangulation_time = ref 0.

let triangulate =
  E.func "triangulate" Type.(list int)
    [
      (Type.int, T.cls); (Type.bool, T.closed); (Type.(list int), T.lons); (Type.(list int), T.lats);
      (Type.(list int), T.parts); (Type.(list int), T.polygons);
    ]
    (fun cls closed lons lats parts polygons ->
      if closed && Style.has_fill cls then begin
        let t0 = Sys.time () in
        let r = Build.triangles lons lats parts polygons in
        triangulation_time := !triangulation_time +. (Sys.time () -. t0);
        r
      end
      else [])

let ints = Type.(list int)

let osm_type = function
  | "way" -> Map_chunk.Way
  | "relation" -> Relation
  | "node" -> Node
  | "sea" -> Sea
  | t -> failwith ("render-chunks: unknown OSM type " ^ t)

let build ?(options = default_options) db tables ~manifest ~data =
  let frame =
    match Build.extent tables with
    | Some (min_lon, min_lat, max_lon, max_lat) -> Build.frame_of_extent ~min_lon ~min_lat ~max_lon ~max_lat
    | None -> failwith "render-chunks: no filled area to frame the map"
  in
  let want_indices = (match options.fill with Triangles | Both | All -> true | Triangles_coded | Stencil -> false)
  and want_coded = (match options.fill with Triangles_coded | All -> true | Triangles | Stencil | Both -> false)
  and want_rings = (match options.fill with Stencil | Both | All -> true | Triangles | Triangles_coded -> false) in
  let want_triangles = want_indices || want_coded in
  let oc = open_out_bin data in
  let offset = ref 0 in
  let entries = Grow.create None in
  let tiers = ref [] and nodes = ref [] and stats = ref [] in
  Fun.protect
    ~finally:(fun () -> close_out_noerr oc)
    (fun () ->
      Array.iteri
        (fun index (tr : Tiers.tier) ->
          let c0 = Sys.time () in
          let table, tstats = Tiers.build db tables ~index tr in
          let c1 = Sys.time () in
          triangulation_time := 0.;
          let first = Grow.length entries in
          let pending = ref [] and pending_bytes = ref 0 and pending_points = ref 0 in
          let sizes = ref [] and n_features = ref 0 and n_points = ref 0 and n_tri = ref 0 and n_rings = ref 0 in
          let b_points = ref 0 and b_index = ref 0 and b_rings = ref 0 and b_feat = ref 0 and b_coded = ref 0 in
          let coded_stats = { coded = 0; explicit = Array.make (List.length Tri_codec.failures) 0 } in
          let emit () =
            if !pending <> [] then begin
              let chunk = encode ~tier:index ~indices:want_indices ~coded:want_coded ~coded_stats (List.rev !pending) in
              let bytes = Map_chunk.to_bytes chunk in
              let len = Bytes.length bytes in
              let pad = ((!offset + 63) / 64 * 64) - !offset in
              output_string oc (String.make pad '\000');
              offset := !offset + pad;
              output_bytes oc bytes;
              let np = Map_chunk.points chunk and nf = Bigarray.Array1.dim chunk.feat_point in
              Grow.add entries
                (Some
                   {
                     Map_manifest.offset = float !offset;
                     length = len;
                     box = chunk.box;
                     features = nf;
                     points = np;
                     hash = Digest.BLAKE128.bytes bytes;
                   });
              offset := !offset + len;
              sizes := len :: !sizes;
              n_features := !n_features + nf;
              n_points := !n_points + np;
              n_tri := !n_tri + Map_chunk.triangle_count chunk;
              Option.iter
                (fun (c : Map_chunk.coded) -> b_coded := !b_coded + String.length c.topology + String.length c.bits)
                chunk.coded;
              n_rings := !n_rings + Bigarray.Array1.dim chunk.ring_first;
              b_points := !b_points + (8 * np);
              b_index :=
                !b_index
                + (Map_chunk.index_count chunk * match chunk.indices with U32 _ -> 4 | U16 _ -> 2 | No_indices -> 0);
              b_rings := !b_rings + (8 * Bigarray.Array1.dim chunk.ring_first);
              b_feat := !b_feat + (16 * nf);
              pending := [];
              pending_bytes := 0;
              pending_points := 0
            end
          in
          let q = Q.scan table in
          let q = if want_triangles then Q.with_column "triangles" triangulate q else q in
          Q.iter_rows
            (fun r ->
              let cls = Row.get r T.cls and closed = Row.get r T.closed in
              let lons = Row.get r T.lons and lats = Row.get r T.lats in
              let parts = Array.of_list (Row.get r T.parts) in
              let triangles = if want_triangles then Array.of_list (Row.get r (col ~ty:ints "triangles")) else [||] in
              let f =
                {
                  cls;
                  bucket = Row.get r T.bucket;
                  osm_type = osm_type (Row.get r T.osm_type);
                  osm_id = Row.get r T.osm_id;
                  piece = Row.get r T.piece > 0;
                  closed;
                  xs = Array.of_list (List.map (Map_pack.x_of_lon frame) lons);
                  ys = Array.of_list (List.map (Map_pack.y_of_lat frame) lats);
                  parts;
                  triangles;
                  rings = want_rings && closed && Style.has_fill cls;
                  points = point_layout ~cls ~closed parts;
                }
              in
              let fb = feature_bytes ~indices:want_indices ~coded:want_coded f in
              if
                !pending <> []
                && (!pending_bytes + fb > options.target_bytes || !pending_points + f.points > Map_chunk.max_u16_points)
              then emit ();
              pending := f :: !pending;
              pending_bytes := !pending_bytes + fb;
              pending_points := !pending_points + f.points)
            q;
          emit ();
          let count = Grow.length entries - first in
          let all = Grow.to_array entries in
          let boxes = Array.init count (fun i -> (Option.get all.(first + i)).Map_manifest.box) in
          nodes := Map_manifest.levels ~fanout:options.fanout boxes :: !nodes;
          tiers :=
            {
              Map_manifest.min_zoom = tr.min_zoom;
              max_zoom = tr.max_zoom;
              tolerance_m = Tiers.tolerance_m tr;
              grid_m = Tiers.grid_m tr;
              chunk_first = first;
              chunk_count = count;
            }
            :: !tiers;
          let sizes = Array.of_list !sizes in
          Array.sort compare sizes;
          stats :=
            {
              tier = tstats;
              chunks = count;
              bytes = Array.fold_left ( + ) 0 sizes;
              chunk_sizes = sizes;
              features = !n_features;
              points = !n_points;
              triangles = !n_tri;
              rings = !n_rings;
              point_bytes = !b_points;
              index_bytes = !b_index;
              ring_bytes = !b_rings;
              feature_bytes = !b_feat;
              coded_bytes = !b_coded;
              coded_features = coded_stats.coded;
              explicit_features = List.mapi (fun i f -> (f, coded_stats.explicit.(i))) Tri_codec.failures;
              tier_seconds = c1 -. c0;
              chunk_seconds = Sys.time () -. c1;
              triangulation_seconds = !triangulation_time;
            }
            :: !stats)
        options.tiers);
  let m =
    {
      Map_manifest.frame;
      background = Style.background;
      classes = Array.map (fun (c : Style.style_class) -> c.name) Style.classes;
      layers = Layering.layers ();
      buckets = Layering.buckets;
      layer_step = Layering.step;
      triangles = want_indices;
      coded = want_coded;
      rings = want_rings;
      fanout = options.fanout;
      tiers = Array.of_list (List.rev !tiers);
      chunks = Array.map Option.get (Grow.to_array entries);
      nodes = Array.of_list (List.rev !nodes);
      data = Filename.basename data;
      data_length = float !offset;
    }
  in
  Map_manifest.check m;
  Out_channel.with_open_bin manifest (fun oc -> Out_channel.output_bytes oc (Map_manifest.to_bytes m));
  (m, Array.of_list (List.rev !stats))
