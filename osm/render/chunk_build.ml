open Engine
open Map_format
module T = Tiers.Feature

type options = {
  target_bytes : int;
  fanout : int;
  tiers : Tiers.tier array;
  join_lines : bool;
  labels : bool;
  label_bytes : int;
  format_v3 : bool;
}

let default_options =
  {
    target_bytes = 128 * 1024;
    fanout = 16;
    tiers = Tiers.defaults;
    join_lines = true;
    labels = true;
    label_bytes = 32 * 1024;
    format_v3 = false;
  }

type tier_stats = {
  tier : Tiers.stats;
  chunks : int;
  bytes : int;
  chunk_sizes : int array;
  features : int;
  points : int;
  triangles : int;
  point_bytes : int;
  feature_bytes : int;
  coded_bytes : int;
  coded_features : int;
  explicit_features : (Tri_codec.failure * int) list;
  tier_seconds : float;
  chunk_seconds : float;
  chunk_wall_seconds : float;
  triangulation_seconds : float;
}

type label_stats = { labels : int; label_points : int; label_chunks : int; label_chunk_bytes : int; text_bytes : int }

type stats = {
  lines : Line_merge.stats option;
  coarse_lines : Line_merge.stats option;
  line_seconds : float;
  line_memory : Memory.usage;
  tiers : tier_stats array;
  label_sources : Labels.stats option;
  label_seconds : float;
  label_tiers : label_stats array;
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
  points : int;  (** {!point_layout}. *)
}

(* The bytes a feature adds to a chunk, to cut chunks of about the target size: coded
   triangles are counted as a few bytes of walk per ring and two bits per triangle. *)
let feature_bytes f =
  let nt = Array.length f.triangles / 3 in
  (8 * f.points) + (if nt > 0 then (4 * (Array.length f.parts - 1)) + 1 + ((nt + 3) / 4) else 0) + 16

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

let v3_quantum tier = match tier with 0 | 1 -> 10. | 2 -> 1. | _ -> 0.1

(* Coded features, and those left explicit by reason. *)
type coded_stats = { mutable coded : int; explicit : int array (* by Tri_codec.failures *) }

let failure_index f =
  let rec go i = function [] -> assert false | g :: rest -> if g = f then i else go (i + 1) rest in
  go 0 Tri_codec.failures

let encode ~tier ~coded_stats features : Map_chunk.t =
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
    List.stable_sort
      (fun a b ->
        let c = Int.compare a.cls b.cls in
        if c <> 0 then c else Int.compare a.bucket b.bucket)
      features
  in
  let total_points = List.fold_left (fun n f -> n + f.points) 0 features in
  let pts = Grow.create 0. in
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
  let writer = Tri_codec.writer () and pending = ref [] and n_indices = ref 0 in
  let close_group () =
    match !current with
    | None -> ()
    | Some (cls, bucket, p0, i0, f0) ->
        if !n_indices > i0 then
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
            index_count = !n_indices - i0;
            feature_first = f0;
            feature_count = Grow.length fp - f0;
          }
          :: !groups
  in
  List.iter
    (fun f ->
      (match !current with
      | Some (c, bk, _, _, _) when c = f.cls && bk = f.bucket -> ()
      | _ ->
          close_group ();
          current := Some (f.cls, f.bucket, Grow.length pts / 2, !n_indices, Grow.length fp));
      let first_point = Grow.length pts / 2 in
      Grow.add fp first_point;
      Grow.add fi (Map_chunk.info ~cls:f.cls ~bucket:f.bucket ~osm_type:f.osm_type ~piece:f.piece);
      Grow.add fid (float f.osm_id);
      let stroke = Style.has_stroke f.cls in
      (* Chunk point of each vertex of the feature. *)
      let at = Array.make (Array.length f.xs) 0 in
      for k = 0 to Array.length f.parts - 2 do
        let a = f.parts.(k) and e = f.parts.(k + 1) in
        for v = a to e - 1 do
          at.(v) <- Grow.length pts / 2;
          point f.xs.(v) f.ys.(v)
        done;
        if f.closed then begin
          if stroke then begin
            point f.xs.(a) f.ys.(a);
            break ()
          end
        end
        else break ()
      done;
      n_indices := !n_indices + Array.length f.triangles;
      pending := Array.map (fun v -> at.(v) - first_point) f.triangles :: !pending)
    features;
  close_group ();
  assert (Grow.length pts / 2 = total_points);
  let f32 g = Bigarray.Array1.of_array Bigarray.float32 Bigarray.c_layout (Grow.to_array g) in
  let i32 g = Bigarray.Array1.of_array Bigarray.int32 Bigarray.c_layout (Array.map Int32.of_int (Grow.to_array g)) in
  {
    tier;
    origin_x = ox;
    origin_y = oy;
    box = !box;
    points = f32 pts;
    groups = Array.of_list (List.rev !groups);
    coded = { topology = Tri_codec.topology writer; bits = Tri_codec.bits writer };
    feat_point = i32 fp;
    feat_info = Bigarray.Array1.of_array Bigarray.int32 Bigarray.c_layout (Grow.to_array fi);
    feat_id = Bigarray.Array1.of_array Bigarray.float64 Bigarray.c_layout (Grow.to_array fid);
  }

(* ---- Label chunks ---- *)

type pending_label = { label : Map_labels.label; lxs : float array; lys : float array }

(* The bytes a label adds to a label chunk. *)
let label_bytes l = 48 + String.length l.label.text + (8 * Array.length l.lxs)

let encode_labels ~tier labels : Map_labels.t =
  let b = ref Map_chunk.empty_box in
  List.iter
    (fun l -> Array.iteri (fun i x -> b := Map_chunk.union !b { min_x = x; min_y = l.lys.(i); max_x = x; max_y = l.lys.(i) }) l.lxs)
    labels;
  let ox = Float.round ((!b.min_x +. !b.max_x) /. 2.) and oy = Float.round ((!b.min_y +. !b.max_y) /. 2.) in
  let pts = Grow.create 0. and box = ref Map_chunk.empty_box in
  let labels =
    List.map
      (fun l ->
        let first = Grow.length pts / 2 in
        Array.iteri
          (fun i x ->
            let x = round32 (x -. ox) and y = round32 (l.lys.(i) -. oy) in
            Grow.add pts x;
            Grow.add pts y;
            box := Map_chunk.union !box { min_x = x +. ox; min_y = y +. oy; max_x = x +. ox; max_y = y +. oy })
          l.lxs;
        { l.label with point_first = first; point_count = Array.length l.lxs })
      labels
  in
  {
    Map_labels.tier;
    origin_x = ox;
    origin_y = oy;
    box = !box;
    labels = Array.of_list labels;
    points = Bigarray.Array1.of_array Bigarray.float32 Bigarray.c_layout (Grow.to_array pts);
  }

(* ---- The map ---- *)

(* Per-domain triangulation timer: avoids contending on a single shared Atomic across
   domains on every filled polygon. *)
let tri_timer_counter = Atomic.make 0
let tri_timer_dls : (int * int ref) ref Domain.DLS.key = Domain.DLS.new_key (fun () -> ref (-1, ref 0))

type tri_timer = { tid : int; tlock : Mutex.t; mutable tlocals : int ref list }

let new_tri_timer () =
  { tid = Atomic.fetch_and_add tri_timer_counter 1; tlock = Mutex.create (); tlocals = [] }

let tri_local (tm : tri_timer) =
  let cell = Domain.DLS.get tri_timer_dls in
  let id, r = !cell in
  if id = tm.tid then r
  else begin
    let r = ref 0 in
    cell := (tm.tid, r);
    Mutex.protect tm.tlock (fun () -> tm.tlocals <- r :: tm.tlocals);
    r
  end

let tri_total_ns (tm : tri_timer) = List.fold_left (fun acc r -> acc + !r) 0 tm.tlocals

let triangulate ~timer =
  E.func "triangulate" Type.(list int)
    [
      (Type.int, T.cls); (Type.bool, T.closed); (Type.(list int), T.lons); (Type.(list int), T.lats);
      (Type.(list int), T.parts); (Type.(list int), T.polygons);
    ]
    (fun cls closed lons lats parts polygons ->
      if closed && Style.has_fill cls then begin
        let t0 = Unix.gettimeofday () in
        let r = Build.triangles lons lats parts polygons in
        let acc = tri_local timer in
        acc := !acc + int_of_float ((Unix.gettimeofday () -. t0) *. 1e9);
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

let index_name manifest = Filename.remove_extension (Filename.basename manifest) ^ ".mapidx"

let write_manifest m ~manifest =
  let m, index = Map_manifest.paginate m ~index:(index_name manifest) in
  Map_manifest.check m;
  (* No index file without pages (and none left from an earlier build). *)
  let path = Filename.concat (Filename.dirname manifest) (index_name manifest) in
  if m.paging.index = "" then (if Sys.file_exists path then Sys.remove path)
  else Out_channel.with_open_bin path (fun oc -> Out_channel.output_string oc index);
  Out_channel.with_open_bin manifest (fun oc -> Out_channel.output_bytes oc (Map_manifest.to_bytes m));
  m

let build ?(options = default_options) db tables ~manifest ~data =
  let frame =
    match Build.extent tables with
    | Some (min_lon, min_lat, max_lon, max_lat) -> Build.frame_of_extent ~min_lon ~min_lat ~max_lon ~max_lat
    | None -> failwith "render-chunks: no filled area to frame the map"
  in
  let c0 = Sys.time () in
  Memory.reset_peak ();
  (* Lines joined twice when some tiers draw arrows and others not: with one-way keys
     for the former, without for the others (more joins, no one-way buckets). *)
  let directed = Array.exists Tiers.directed options.tiers
  and undirected = Array.exists (fun t -> not (Tiers.directed t)) options.tiers in
  let lines, line_stats, coarse_lines, coarse_line_stats =
    if options.join_lines then
      let table, s = if directed then (let t, s = Line_merge.materialize db tables in (Some t, Some s)) else (None, None) in
      let ctable, cs =
        if undirected then (let t, s = Line_merge.materialize ~directed:false db tables in (Some t, Some s)) else (None, None)
      in
      (table, s, ctable, cs)
    else (None, None, None, None)
  in
  let line_seconds = Sys.time () -. c0 in
  let line_memory = Memory.peak () in
  Memory.reset_peak ();
  let oc = open_out_bin data in
  let offset = ref 0 in
  let entries = Grow.create None in
  let tiers = ref [] and nodes = ref [] and stats = ref [] in
  Fun.protect
    ~finally:(fun () -> ())
    (fun () ->
      Array.iteri
        (fun index (tr : Tiers.tier) ->
          let c0 = Sys.time () in
          let lines = if Tiers.directed tr then lines else coarse_lines in
          let table, tstats = Tiers.build ?lines db tables ~index tr in
          let c1 = Sys.time () and w1 = Unix.gettimeofday () in
          let timer = new_tri_timer () in
          let first = Grow.length entries in
          let pending = ref [] and pending_bytes = ref 0 and pending_points = ref 0 in
          let sizes = ref [] and n_features = ref 0 and n_points = ref 0 and n_tri = ref 0 in
          let b_points = ref 0 and b_feat = ref 0 and b_coded = ref 0 in
          let coded_stats = { coded = 0; explicit = Array.make (List.length Tri_codec.failures) 0 } in
          (* Encoding a chunk (and serialising, hashing it) runs as a task of the
             engine's pool, at most [2 * domains] ahead; the chunks are written in
             order by the calling domain, so the bytes do not depend on the number of
             domains. Each task counts its coded features in its own record. *)
          let in_flight = Queue.create () in
          let write (chunk, bytes, box, hash, (cs : coded_stats)) =
            coded_stats.coded <- coded_stats.coded + cs.coded;
            Array.iteri (fun i n -> coded_stats.explicit.(i) <- coded_stats.explicit.(i) + n) cs.explicit;
            let len = Bytes.length bytes in
            let pad = ((!offset + 63) / 64 * 64) - !offset in
            output_string oc (String.make pad '\000');
            offset := !offset + pad;
            output_bytes oc bytes;
            let np = Map_chunk.points chunk and nf = Bigarray.Array1.dim chunk.Map_chunk.feat_point in
            Grow.add entries
              (Some { Map_manifest.offset = float !offset; length = len; box; features = nf; points = np; hash });
            offset := !offset + len;
            sizes := len :: !sizes;
            n_features := !n_features + nf;
            n_points := !n_points + np;
            n_tri := !n_tri + Map_chunk.triangle_count chunk;
            b_coded := !b_coded + String.length chunk.coded.topology + String.length chunk.coded.bits;
            b_points := !b_points + (8 * np);
            b_feat := !b_feat + (16 * nf)
          in
          let drain_to k = while Queue.length in_flight > k do write (Engine_pool.Pool.await (Queue.pop in_flight)) done in
          let emit () =
            if !pending <> [] then begin
              let features = List.rev !pending in
              Queue.push
                (Engine_pool.Pool.async (fun () ->
                     let cs = { coded = 0; explicit = Array.make (List.length Tri_codec.failures) 0 } in
                     let chunk = encode ~tier:index ~coded_stats:cs features in
                     let bytes, box =
                       if options.format_v3 then begin
                         let v3 = Map_chunk_v3.of_chunk ~quantum:(v3_quantum index) chunk in
                         (* The same GPU points, unpacked (the manifest's count). *)
                         assert (Map_chunk_v3.points v3.head = Map_chunk.points chunk);
                         (Map_chunk_v3.to_bytes v3, v3.head.box)
                       end
                       else (Map_chunk.to_bytes chunk, chunk.box)
                     in
                     (chunk, bytes, box, Digest.BLAKE128.bytes bytes, cs)))
                in_flight;
              drain_to (2 * Engine_pool.Pool.domains ());
              pending := [];
              pending_bytes := 0;
              pending_points := 0
            end
          in
          let tri_col = col ~ty:ints "triangles" in
          let q = Q.scan table |> Q.with_column "triangles" (triangulate ~timer) in
          Q.iter_batches
            (fun b ->
              let n = Batch.length b in
              if n > 0 then begin
                let c_cls = Batch.column b T.cls and c_closed = Batch.column b T.closed in
                let c_lons = Batch.column b T.lons and c_lats = Batch.column b T.lats in
                let c_parts = Batch.column b T.parts and c_tri = Batch.column b tri_col in
                let c_bucket = Batch.column b T.bucket and c_type = Batch.column b T.osm_type in
                let c_id = Batch.column b T.osm_id and c_piece = Batch.column b T.piece in
                for i = 0 to n - 1 do
                  let cls = Slice.get c_cls i and closed = Slice.get c_closed i in
                  let lons = Slice.get_int_array c_lons i and lats = Slice.get_int_array c_lats i in
                  let parts = Slice.get_int_array c_parts i in
                  let triangles = Slice.get_int_array c_tri i in
                  let f =
                    {
                      cls;
                      bucket = Slice.get c_bucket i;
                      osm_type = osm_type (Slice.get c_type i);
                      osm_id = Slice.get c_id i;
                      piece = Slice.get c_piece i > 0;
                      closed;
                      xs = Array.map (Map_pack.x_of_lon frame) lons;
                      ys = Array.map (Map_pack.y_of_lat frame) lats;
                      parts;
                      triangles;
                      points = point_layout ~cls ~closed parts;
                    }
                  in
                  let fb = feature_bytes f in
                  if
                    !pending <> []
                    && (!pending_bytes + fb > options.target_bytes || !pending_points + f.points > Map_chunk.max_u16_points)
                  then emit ();
                  pending := f :: !pending;
                  pending_bytes := !pending_bytes + fb;
                  pending_points := !pending_points + f.points
                done
              end)
            q;
          emit ();
          drain_to 0;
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
          Array.sort Int.compare sizes;
          stats :=
            {
              tier = tstats;
              chunks = count;
              bytes = Array.fold_left ( + ) 0 sizes;
              chunk_sizes = sizes;
              features = !n_features;
              points = !n_points;
              triangles = !n_tri;
              point_bytes = !b_points;
              feature_bytes = !b_feat;
              coded_bytes = !b_coded;
              coded_features = coded_stats.coded;
              explicit_features = List.mapi (fun i f -> (f, coded_stats.explicit.(i))) Tri_codec.failures;
              tier_seconds = c1 -. c0;
              chunk_seconds = Sys.time () -. c1;
              chunk_wall_seconds = Unix.gettimeofday () -. w1;
              triangulation_seconds = float (tri_total_ns timer) *. 1e-9;
            }
            :: !stats)
        options.tiers);
  (* The labels: their sources once, then per tier its label chunks, after every
     geometry chunk. *)
  let c0 = Sys.time () in
  let label_sources, label_tables =
    if options.labels then
      let table, s = Labels.materialize db tables in
      (Some s, Array.mapi (fun index tr -> Some (Labels.build db table ~index tr)) options.tiers)
    else (None, Array.map (fun _ -> None) options.tiers)
  in
  let label_tiers = ref [] and label_nodes = ref [] and label_stats = ref [] in
  Fun.protect
    ~finally:(fun () -> close_out_noerr oc)
    (fun () ->
      Array.iteri
        (fun index table ->
          let first = Grow.length entries in
          let pending = ref [] and pending_bytes = ref 0 in
          let n_labels = ref 0 and n_points = ref 0 and n_bytes = ref 0 and n_text = ref 0 in
          let emit () =
            if !pending <> [] then begin
              let chunk = encode_labels ~tier:index (List.rev !pending) in
              Map_labels.check ~classes:Label_style.count chunk;
              let bytes = Map_labels.to_bytes chunk in
              let len = Bytes.length bytes in
              let pad = ((!offset + 63) / 64 * 64) - !offset in
              output_string oc (String.make pad '\000');
              offset := !offset + pad;
              output_bytes oc bytes;
              let np = Bigarray.Array1.dim chunk.points / 2 in
              (* The manifest's box: grown by the reach of the labels' texts. *)
              let tr = options.tiers.(index) in
              let box =
                List.fold_left
                  (fun b (l : pending_label) ->
                    let rx, ry = Labels.reach tr ~cls:l.label.cls ~min_zoom:l.label.min_zoom ~text:l.label.text in
                    let x0 = Array.fold_left Float.min infinity l.lxs and x1 = Array.fold_left Float.max neg_infinity l.lxs in
                    let y0 = Array.fold_left Float.min infinity l.lys and y1 = Array.fold_left Float.max neg_infinity l.lys in
                    Map_chunk.union b { min_x = x0 -. rx; min_y = y0 -. ry; max_x = x1 +. rx; max_y = y1 +. ry })
                  chunk.box !pending
              in
              Grow.add entries
                (Some
                   {
                     Map_manifest.offset = float !offset;
                     length = len;
                     box;
                     features = Array.length chunk.labels;
                     points = np;
                     hash = Digest.BLAKE128.bytes bytes;
                   });
              offset := !offset + len;
              n_labels := !n_labels + Array.length chunk.labels;
              n_points := !n_points + np;
              n_bytes := !n_bytes + len;
              Array.iter (fun (l : Map_labels.label) -> n_text := !n_text + String.length l.text) chunk.labels;
              pending := [];
              pending_bytes := 0
            end
          in
          let module L = Labels.Tier in
          let module T = Labels.Tier in
          Option.iter
            (fun t ->
              Q.scan t
              |> Q.iter_batches (fun b ->
                 let cls_c = Batch.column b L.cls in
                 let priority_c = Batch.column b L.priority in
                 let min_zoom_c = Batch.column b L.min_zoom in
                 let max_zoom_c = Batch.column b L.max_zoom in
                 let text_c = Batch.column b L.text in
                 let osm_type_c = Batch.column b L.osm_type in
                 let osm_id_c = Batch.column b L.osm_id in
                 let piece_c = Batch.column b L.piece in
                 let lons_c = Batch.column b T.lons in
                 let lats_c = Batch.column b T.lats in
                 for row = 0 to Batch.length b - 1 do
                   let lons = Slice.get_int_array lons_c row and lats = Slice.get_int_array lats_c row in
                   let l =
                     {
                       label =
                         {
                           Map_labels.cls = Slice.get cls_c row;
                           priority = Slice.get priority_c row;
                           min_zoom = Slice.get min_zoom_c row;
                           max_zoom = Slice.get max_zoom_c row;
                           text = Slice.get text_c row;
                           osm_type = Slice.get osm_type_c row;
                           id = float (Slice.get osm_id_c row);
                           piece = Slice.get piece_c row;
                           point_first = 0;
                           point_count = 0;
                         };
                       lxs = Array.map (Map_pack.x_of_lon frame) lons;
                       lys = Array.map (Map_pack.y_of_lat frame) lats;
                     }
                   in
                   let lb = label_bytes l in
                   if !pending <> [] && !pending_bytes + lb > options.label_bytes then emit ();
                   pending := l :: !pending;
                   pending_bytes := !pending_bytes + lb
                 done))
            table;
          emit ();
          let count = Grow.length entries - first in
          let all = Grow.to_array entries in
          let boxes = Array.init count (fun i -> (Option.get all.(first + i)).Map_manifest.box) in
          label_nodes := Map_manifest.levels ~fanout:options.fanout boxes :: !label_nodes;
          label_tiers := { Map_manifest.label_first = first; label_count = count } :: !label_tiers;
          label_stats :=
            { labels = !n_labels; label_points = !n_points; label_chunks = count; label_chunk_bytes = !n_bytes; text_bytes = !n_text }
            :: !label_stats)
        label_tables);
  let label_seconds = Sys.time () -. c0 in
  let m =
    {
      Map_manifest.frame;
      background = Style.background;
      classes = Array.map (fun (c : Style.style_class) -> c.name) Style.classes;
      layers = Layering.layers ();
      buckets = Layering.buckets;
      layer_step = Layering.step;
      fanout = options.fanout;
      tiers = Array.of_list (List.rev !tiers);
      chunks = Array.map Option.get (Grow.to_array entries);
      nodes = Array.of_list (List.rev !nodes);
      label_classes = Label_style.styles ();
      label_tiers = Array.of_list (List.rev !label_tiers);
      label_nodes = Array.of_list (List.rev !label_nodes);
      data = Filename.basename data;
      data_length = float !offset;
      chunk_format = (if options.format_v3 then Map_chunk_v3.version else Map_chunk.version);
      paging = Map_manifest.unpaged;
    }
  in
  Map_manifest.check m;
  let m = write_manifest m ~manifest in
  ( m,
    {
      lines = line_stats;
      coarse_lines = coarse_line_stats;
      line_seconds;
      line_memory;
      tiers = Array.of_list (List.rev !stats);
      label_sources;
      label_seconds;
      label_tiers = Array.of_list (List.rev !label_stats);
    } )
