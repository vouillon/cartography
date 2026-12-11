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
  check_fills : bool;
  pois : bool;
  poi_label_bytes : int;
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
    check_fills = false;
    pois = false;
    poi_label_bytes = 8 * 1024;
  }

type fill_stats = {
  filled : int array;
  zero_area : int array;
  uncovered : int array;
  area2 : int array;
  area2_error : int array;
  fallback : int array;
  fallback_uncovered : int array;
  overdrawn : int array;
}

let new_fill_stats () =
  let z () = Array.make Style.count 0 in
  {
    filled = z ();
    zero_area = z ();
    uncovered = z ();
    area2 = z ();
    area2_error = z ();
    fallback = z ();
    fallback_uncovered = z ();
    overdrawn = z ();
  }

type tier_stats = {
  tier : Tiers.stats;
  chunks : int;
  jump_cuts : int;  (** Chunks cut before a row that would grow their box too much ({!jump}). *)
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
  oracle_seconds : float;
  fills : fill_stats;
}

type label_stats = {
  labels : int;
  label_points : int;
  label_chunks : int;
  label_chunk_bytes : int;
  text_bytes : int;
  label_jump_cuts : int;
}

type stats = {
  lines : Line_merge.stats option;
  coarse_lines : Line_merge.stats option;
  line_seconds : float;
  line_memory : Memory.usage;
  tiers : tier_stats array;
  label_sources : Labels.stats option;
  label_seconds : float;
  label_tiers : label_stats array;
  poi_sources : Pois.stats option;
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
  xs : float array;  (** Frame coordinates, float64; format v3: grid integers. *)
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

let v3_quantum tier = match tier with 0 | 1 -> 10. | 2 -> 1. | _ -> 0.1

(* ---- Cuts at jumps ---- *)

(* A chunk is a run of rows of the tier table, in the order of its key (a Hilbert curve
   in Web Mercator, Tiers.Feature.hilbert), cut at about [target_bytes]. Where the data
   is sparse along the curve, two consecutive rows can lie far apart, and a chunk holding
   both gets a box spanning the gap, which every view over it fetches (a chunk of 990 x 861
   km at Iceland's tier 2). So a chunk is also cut before a row across a gap: when its box, grown to
   the row's nearest point and then by a square of [jump_px] pixels at the tier's detail
   zoom, would be more than [jump_factor] times as large in area as without the row. The
   box grown by a view has an area proportional to the number of views, placed uniformly,
   that meet it: such a row would double the fetches of the chunk's bytes. The square is
   of the order of a view at the tier's zooms (a view 800 pixels wide is 800 to 2263
   pixels at the detail zoom in the last tier, from zoom 16 to 14.5); 1024 pixels gave
   the same bytes per view with twice the chunks cut, and a box grown to the whole row
   (not its nearest point) cut a chunk before every large row next to small ones. Measured in bench/m10-france.md,
   "Chunk order in Mercator and cuts at jumps". *)
let jump_px = 2048.
let jump_factor = 2.

(* Whether adding a row of box [r] to a chunk of box [b] (min_x, min_y, max_x, max_y) is a
   jump, [margin] the side of the square in the boxes' units. Only the gap counts: the box
   is grown to the row's nearest point, not to the whole row (a row as large as a cell
   next to a chunk of small rows is no jump). *)
let jump ~margin (x0, y0, x1, y1) (a0, b0, a1, b1) =
  let area x0 y0 x1 y1 = (x1 -. x0 +. margin) *. (y1 -. y0 +. margin) in
  area (Float.min x0 a1) (Float.min y0 b1) (Float.max x1 a0) (Float.max y1 b0) > jump_factor *. area x0 y0 x1 y1

let jump_margin ~format_v3 ~index (tr : Tiers.tier) =
  jump_px *. Tiers.pixel_m tr.detail_zoom /. if format_v3 then v3_quantum index else 1.

let feature_box f =
  let x0 = ref infinity and y0 = ref infinity and x1 = ref neg_infinity and y1 = ref neg_infinity in
  Array.iteri
    (fun i x ->
      let y = f.ys.(i) in
      if x < !x0 then x0 := x;
      if x > !x1 then x1 := x;
      if y < !y0 then y0 := y;
      if y > !y1 then y1 := y)
    f.xs;
  (!x0, !y0, !x1, !y1)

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

(* ---- One chunk of format v3, from features on the tier's grid ---- *)

module Ints = struct
  type t = { mutable a : int array; mutable n : int }

  let create () = { a = Array.make 1024 0; n = 0 }

  (* Room for [n] (at least one) without growing. *)
  let create_n n = { a = Array.make (max n 1) 0; n = 0 }

  let add t x =
    if t.n = Array.length t.a then begin
      let b = Array.make (2 * t.n) 0 in
      Array.blit t.a 0 b 0 t.n;
      t.a <- b
    end;
    t.a.(t.n) <- x;
    t.n <- t.n + 1

  let contents t = Array.sub t.a 0 t.n
end

(* The layout of a group, from what the builder knows of its features: rings of a class
   with a stroke are closed again, so Closed; rings of a fill alone are a run of
   vertices, Raw; lines, Open, and so are outlines (rings of a class with a stroke and
   no fill) in a group that also has lines (their pieces once shattered): those store
   their closing vertex (§4.2). *)
let v3_layout ~cls features =
  let stroke = Style.has_stroke cls in
  let all_closed = List.for_all (fun f -> f.closed) features in
  if all_closed then if stroke then Map_chunk_v3.Closed else Raw
  else if List.exists (fun f -> f.closed && not stroke) features then
    invalid_arg (Printf.sprintf "render-chunks: class %s has unstroked rings and lines" (Style.name cls))
  else Open

(* Fill-only polygons with holes: one part per ring (Raw groups) instead of one part per
   feature. Measured larger (see bench/m10-france.md, "Map chunk v3, phase 2"). *)
let raw_ring_parts = false

let encode_v3 ~tier ~quantum ~coded_stats features : Map_chunk_v3.t =
  (* The features' coordinates are grid integers (as floats). Origin: the middle of
     their bounds, on the grid, as Map_chunk_v3.of_chunk. *)
  let x0 = ref max_int and y0 = ref max_int and x1 = ref min_int and y1 = ref min_int in
  List.iter
    (fun f ->
      Array.iteri
        (fun i x ->
          let x = int_of_float x and y = int_of_float f.ys.(i) in
          if x < !x0 then x0 := x;
          if x > !x1 then x1 := x;
          if y < !y0 then y0 := y;
          if y > !y1 then y1 := y)
        f.xs)
    features;
  let oxq = Float.to_int (Float.round (float (!x0 + !x1) /. 2.))
  and oyq = Float.to_int (Float.round (float (!y0 + !y1) /. 2.)) in
  let box =
    {
      Map_chunk.min_x = float !x0 *. quantum;
      min_y = float !y0 *. quantum;
      max_x = float !x1 *. quantum;
      max_y = float !y1 *. quantum;
    }
  in
  let features =
    List.stable_sort
      (fun a b ->
        let c = Int.compare a.cls b.cls in
        if c <> 0 then c else Int.compare a.bucket b.bucket)
      features
  in
  let nf = List.length features in
  let anchors = Array.make (2 * nf) 0 and feat_info = Array.make nf 0 and feat_id = Array.make nf 0L in
  (* Sized for every point stored (each vertex, and a closing one per part at most). *)
  let nv = List.fold_left (fun n f -> n + Array.length f.xs + Array.length f.parts) 0 features in
  let part_lens = Ints.create () and deltas = Ints.create_n (2 * nv) and multi = Ints.create () in
  let writer = Tri_codec.writer () in
  let n_points = ref 0 and n_indices = ref 0 and fidx = ref 0 in
  (* The runs of features of one group (the features are sorted by group). *)
  let rec run c b acc = function
    | f :: rest when f.cls = c && f.bucket = b -> run c b (f :: acc) rest
    | l -> (List.rev acc, l)
  in
  let rec runs acc = function
    | [] -> List.rev acc
    | f :: _ as l ->
        let same, rest = run f.cls f.bucket [] l in
        runs ((f.cls, f.bucket, same) :: acc) rest
  in
  let groups =
    List.map
      (fun (cls, bucket, fs) ->
        let layout = v3_layout ~cls fs in
        let p0 = !n_points and i0 = !n_indices and f0 = !fidx in
        let ax = ref 0 and ay = ref 0 in
        let pending = ref [] in
        List.iter
          (fun f ->
            let k = !fidx in
            incr fidx;
            feat_info.(k) <- Map_chunk_v3.info_code f.osm_type ~piece:f.piece;
            feat_id.(k) <- Int64.of_int f.osm_id;
            let first_point = !n_points in
            let at = Array.make (Array.length f.xs) 0 in
            let px = ref 0 and py = ref 0 and first = ref true and nparts = ref 0 in
            let store v =
              let x = int_of_float f.xs.(v) - oxq and y = int_of_float f.ys.(v) - oyq in
              if !first then begin
                anchors.(2 * k) <- x - !ax;
                anchors.((2 * k) + 1) <- y - !ay;
                ax := x;
                ay := y;
                first := false
              end
              else begin
                Ints.add deltas (x - !px);
                Ints.add deltas (y - !py)
              end;
              px := x;
              py := y
            in
            let np = Array.length f.parts - 1 in
            (match layout with
            | Raw ->
                let part a e =
                  Ints.add part_lens (e - a);
                  incr nparts;
                  for v = a to e - 1 do
                    at.(v) <- !n_points;
                    incr n_points;
                    store v
                  done
                in
                if raw_ring_parts then
                  for r = 0 to np - 1 do
                    part f.parts.(r) f.parts.(r + 1)
                  done
                else part f.parts.(0) f.parts.(np)
            | Closed | Open ->
                for r = 0 to np - 1 do
                  let a = f.parts.(r) and e = f.parts.(r + 1) in
                  (* An outline in an Open group: its closing vertex stored. *)
                  let closing = f.closed && layout = Open in
                  Ints.add part_lens (e - a + if closing then 1 else 0);
                  incr nparts;
                  for v = a to e - 1 do
                    at.(v) <- !n_points;
                    incr n_points;
                    store v
                  done;
                  if closing then store a;
                  (* Closing vertex (stored or not) and break. *)
                  n_points := !n_points + if f.closed then 2 else 1
                done);
            if !nparts > 1 then begin
              Ints.add multi k;
              Ints.add multi (!nparts - 1)
            end;
            n_indices := !n_indices + Array.length f.triangles;
            pending := Array.map (fun v -> at.(v) - first_point) f.triangles :: !pending)
          fs;
        if !n_indices > i0 then
          List.iter
            (fun tris ->
              match Tri_codec.add_feature writer tris with
              | None -> if Array.length tris > 0 then coded_stats.coded <- coded_stats.coded + 1
              | Some f -> coded_stats.explicit.(failure_index f) <- coded_stats.explicit.(failure_index f) + 1)
            (List.rev !pending);
        {
          Map_chunk_v3.cls;
          bucket;
          layout;
          point_first = p0;
          point_count = !n_points - p0;
          index_first = i0;
          index_count = !n_indices - i0;
          feature_first = f0;
          feature_count = !fidx - f0;
        })
      (runs [] features)
  in
  assert (!n_points = List.fold_left (fun n f -> n + f.points) 0 features);
  let multi = Ints.contents multi in
  {
    Map_chunk_v3.head =
      {
        tier;
        origin_x = float oxq *. quantum;
        origin_y = float oyq *. quantum;
        box;
        quantum;
        groups = Array.of_list groups;
      };
    part_lens = Ints.contents part_lens;
    multi_parts = Array.init (Array.length multi / 2) (fun k -> (multi.(2 * k), multi.((2 * k) + 1)));
    anchors;
    deltas = Ints.contents deltas;
    coded = { topology = Tri_codec.topology writer; bits = Tri_codec.bits writer };
    feat_info;
    feat_id;
  }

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

(* Format 2 (maps of format 3): the points on the tier's grid ({!Tiers.grid_x}, from
   their frame coordinates), the body deflated at level 6 (level 9: 0.01% smaller on
   Luxembourg; bench/m10-france.md, "Label chunks in format 2"). The chunk returned is
   the body as the client reads it. *)
let label_deflate_level = 6

let encode_labels_v2 ?icons ~tier ~quantum labels =
  let n = List.fold_left (fun a l -> a + Array.length l.lxs) 0 labels in
  let xs = Array.make n 0 and ys = Array.make n 0 in
  let first = ref 0 in
  let labels =
    List.map
      (fun l ->
        Array.iteri
          (fun i x ->
            xs.(!first + i) <- Float.to_int (Float.round (x /. quantum));
            ys.(!first + i) <- Float.to_int (Float.round (l.lys.(i) /. quantum)))
          l.lxs;
        let lb = { l.label with point_first = !first; point_count = Array.length l.lxs } in
        first := !first + Array.length l.lxs;
        lb)
      labels
  in
  let body = Map_labels.body_v2 ?icons ~tier ~quantum (Array.of_list labels) ~xs ~ys in
  let chunk = Map_labels.read_body_v2 ?icons body in
  (chunk, Map_labels.stored_v2 ~body ~deflated:(Deflate.deflate_raw ~level:label_deflate_level body))

(* ---- The map ---- *)

(* Per-domain triangulation timer and fill counts: avoids contending on a single shared
   Atomic across domains on every filled polygon. *)
type tri_local = { mutable ns : int; mutable oracle_ns : int; fills : fill_stats }

let tri_timer_counter = Atomic.make 0

let tri_timer_dls : (int * tri_local) ref Domain.DLS.key =
  Domain.DLS.new_key (fun () -> ref (-1, { ns = 0; oracle_ns = 0; fills = new_fill_stats () }))

type tri_timer = { tid : int; tlock : Mutex.t; mutable tlocals : tri_local list }

let new_tri_timer () =
  { tid = Atomic.fetch_and_add tri_timer_counter 1; tlock = Mutex.create (); tlocals = [] }

let tri_local (tm : tri_timer) =
  let cell = Domain.DLS.get tri_timer_dls in
  let id, r = !cell in
  if id = tm.tid then r
  else begin
    let r = { ns = 0; oracle_ns = 0; fills = new_fill_stats () } in
    cell := (tm.tid, r);
    Mutex.protect tm.tlock (fun () -> tm.tlocals <- r :: tm.tlocals);
    r
  end

let tri_total_ns (tm : tri_timer) = List.fold_left (fun acc r -> acc + r.ns) 0 tm.tlocals
let oracle_total_ns (tm : tri_timer) = List.fold_left (fun acc r -> acc + r.oracle_ns) 0 tm.tlocals

let tri_fills (tm : tri_timer) =
  let s = new_fill_stats () in
  let add a b = Array.iteri (fun i v -> a.(i) <- a.(i) + v) b in
  List.iter
    (fun r ->
      add s.filled r.fills.filled;
      add s.zero_area r.fills.zero_area;
      add s.uncovered r.fills.uncovered;
      add s.area2 r.fills.area2;
      add s.area2_error r.fills.area2_error;
      add s.fallback r.fills.fallback;
      add s.fallback_uncovered r.fills.fallback_uncovered;
      add s.overdrawn r.fills.overdrawn)
    tm.tlocals;
  s

(* The triangles of a fill checked against its polygons, exactly on the integer
   coordinates triangulated: a triangle of zero area is counted, and dropped [~on_grid]
   (format v3: Tri_codec refuses a repeated point, and such a triangle draws nothing); the
   feature is [uncovered] when a triangle is wound clockwise or when the triangles' area
   differs from its polygons' (outer rings minus holes), which earcut gives exactly on a
   simple polygon whose holes lie inside it; [overdrawn] when its triangles' areas
   (each counted positive) add up to more than twice its polygons'. *)
let check_fill (st : fill_stats) ~on_grid ~fallback ~cls lons lats parts polygons tris =
  let xs = Array.of_list lons and ys = Array.of_list lats in
  let parts = Array.of_list parts and polygons = Array.of_list polygons in
  let want = ref 0 in
  for p = 0 to Array.length polygons - 2 do
    for k = polygons.(p) to polygons.(p + 1) - 1 do
      let a = abs (Tiers.ring_area2 xs ys parts.(k) (parts.(k + 1) - parts.(k))) in
      want := !want + if k = polygons.(p) then a else -a
    done
  done;
  let got = ref 0 and clockwise = ref false and kept = ref [] and zero = ref 0 and drawn = ref 0 in
  let rec go = function
    | a :: b :: c :: rest ->
        let o = ((xs.(b) - xs.(a)) * (ys.(c) - ys.(a))) - ((xs.(c) - xs.(a)) * (ys.(b) - ys.(a))) in
        if o = 0 then incr zero else if o < 0 then clockwise := true;
        got := !got + o;
        drawn := !drawn + abs o;
        if on_grid && o <> 0 then kept := c :: b :: a :: !kept;
        go rest
    | _ -> ()
  in
  go tris;
  st.zero_area.(cls) <- st.zero_area.(cls) + !zero;
  st.area2.(cls) <- st.area2.(cls) + !want;
  st.area2_error.(cls) <- st.area2_error.(cls) + abs (!got - !want);
  if !clockwise || !got <> !want then begin
    st.uncovered.(cls) <- st.uncovered.(cls) + 1;
    if fallback then st.fallback_uncovered.(cls) <- st.fallback_uncovered.(cls) + 1
  end;
  if !drawn > 2 * !want then st.overdrawn.(cls) <- st.overdrawn.(cls) + 1;
  if on_grid then List.rev !kept else tris

(* Without the oracle: only the zero-area triangles dropped [~on_grid]. *)
let drop_zero_area ~on_grid lons lats tris =
  if not on_grid then tris
  else begin
    let xs = Array.of_list lons and ys = Array.of_list lats in
    let rec go acc = function
      | a :: b :: c :: rest ->
          let o = ((xs.(b) - xs.(a)) * (ys.(c) - ys.(a))) - ((xs.(c) - xs.(a)) * (ys.(b) - ys.(a))) in
          go (if o <> 0 then c :: b :: a :: acc else acc) rest
      | _ -> List.rev acc
    in
    go [] tris
  end

(* The triangles of a fill: the fallback's of the tier table ({!Tiers.snap_full}) when
   there are, else earcut on the row's points; then the oracle ([check]) or, without it,
   the zero-area triangles dropped on the grid. *)
let triangulate ~timer ~on_grid ~check =
  E.func "triangulate" Type.(list int)
    [
      (Type.int, T.cls); (Type.bool, T.closed); (Type.(list int), T.lons); (Type.(list int), T.lats);
      (Type.(list int), T.parts); (Type.(list int), T.polygons); (Type.(list int), T.fallback);
    ]
    (fun cls closed lons lats parts polygons fallback ->
      if closed && Style.has_fill cls then begin
        let acc = tri_local timer in
        let t0 = Unix.gettimeofday () in
        let r = if fallback <> [] then fallback else Build.triangles lons lats parts polygons in
        let t1 = Unix.gettimeofday () in
        acc.ns <- acc.ns + int_of_float ((t1 -. t0) *. 1e9);
        acc.fills.filled.(cls) <- acc.fills.filled.(cls) + 1;
        if fallback <> [] then acc.fills.fallback.(cls) <- acc.fills.fallback.(cls) + 1;
        let r =
          if check then check_fill acc.fills ~on_grid ~fallback:(fallback <> []) ~cls lons lats parts polygons r
          else drop_zero_area ~on_grid lons lats r
        in
        acc.oracle_ns <- acc.oracle_ns + int_of_float ((Unix.gettimeofday () -. t1) *. 1e9);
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
  let m, index = Map_manifest.paginate ~digest:Map_digest.digest m ~index:(index_name manifest) in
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
  (* The content hashes: SHA-256/128 for format 3 (manifest version 8), BLAKE2b-128 for
     format 2 (version 6, unchanged). *)
  let content_hash = if options.format_v3 then Map_manifest.Sha256_128 else Blake2b_128 in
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
          let grid = if options.format_v3 then Some { Tiers.frame; quantum = v3_quantum index } else None in
          let table, tstats = Tiers.build ?lines ?grid db tables ~index tr in
          let c1 = Sys.time () and w1 = Unix.gettimeofday () in
          let timer = new_tri_timer () in
          let first = Grow.length entries in
          let pending = ref [] and pending_bytes = ref 0 and pending_points = ref 0 in
          let pending_box = ref (0., 0., 0., 0.) and jump_cuts = ref 0 in
          (* The side of the square of {!jump}, in the units of the rows' coordinates
             (format v3: grid units). *)
          let margin = jump_margin ~format_v3:options.format_v3 ~index tr in
          let sizes = ref [] and n_features = ref 0 and n_points = ref 0 and n_tri = ref 0 in
          let b_points = ref 0 and b_feat = ref 0 and b_coded = ref 0 in
          let coded_stats = { coded = 0; explicit = Array.make (List.length Tri_codec.failures) 0 } in
          (* Encoding a chunk (and serialising, hashing it) runs as a task of the
             engine's pool, at most [2 * domains] ahead; the chunks are written in
             order by the calling domain, so the bytes do not depend on the number of
             domains. Each task counts its coded features in its own record. *)
          let in_flight = Queue.create () in
          let write ((np, nf, ntri, coded), bytes, prefix, box, (hash, tail_hash), (cs : coded_stats)) =
            coded_stats.coded <- coded_stats.coded + cs.coded;
            Array.iteri (fun i n -> coded_stats.explicit.(i) <- coded_stats.explicit.(i) + n) cs.explicit;
            let len = Bytes.length bytes in
            let pad = ((!offset + 63) / 64 * 64) - !offset in
            output_string oc (String.make pad '\000');
            offset := !offset + pad;
            output_bytes oc bytes;
            Grow.add entries
              (Some { Map_manifest.offset = float !offset; length = len; prefix; box; features = nf; points = np; hash; tail_hash });
            offset := !offset + len;
            sizes := len :: !sizes;
            n_features := !n_features + nf;
            n_points := !n_points + np;
            n_tri := !n_tri + ntri;
            b_coded := !b_coded + coded;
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
                     let counts, bytes, box =
                       if options.format_v3 then begin
                         let v3 = encode_v3 ~tier:index ~quantum:(v3_quantum index) ~coded_stats:cs features in
                         let h = v3.head in
                         ( ( Map_chunk_v3.points h,
                             Map_chunk_v3.features h,
                             Map_chunk_v3.index_count h / 3,
                             String.length v3.coded.topology + String.length v3.coded.bits ),
                           Map_chunk_v3.to_bytes v3,
                           h.box )
                       end
                       else
                         let chunk = encode ~tier:index ~coded_stats:cs features in
                         ( ( Map_chunk.points chunk,
                             Bigarray.Array1.dim chunk.Map_chunk.feat_point,
                             Map_chunk.triangle_count chunk,
                             String.length chunk.coded.topology + String.length chunk.coded.bits ),
                           Map_chunk.to_bytes chunk,
                           chunk.box )
                     in
                     (* Format 3: the geometry prefix (what drawing fetches) and the
                        tail (the metadata) hashed apart; format 2: the whole chunk. *)
                     let prefix =
                       if options.format_v3 then
                         Map_chunk_v3.geometry_length (Map_format.Container.source_of_string (Bytes.unsafe_to_string bytes))
                       else Bytes.length bytes
                     in
                     let hashes =
                       let s = Bytes.unsafe_to_string bytes in
                       ( Map_digest.substring content_hash s ~pos:0 ~len:prefix,
                         if options.format_v3 then Map_digest.substring content_hash s ~pos:prefix ~len:(String.length s - prefix)
                         else Map_manifest.empty_hash content_hash )
                     in
                     (counts, bytes, prefix, box, hashes, cs)))
                in_flight;
              drain_to (2 * Engine_pool.Pool.domains ());
              pending := [];
              pending_bytes := 0;
              pending_points := 0
            end
          in
          let tri_col = col ~ty:ints "triangles" in
          let q = Q.scan table |> Q.with_column "triangles" (triangulate ~timer ~on_grid:options.format_v3 ~check:options.check_fills) in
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
                      (* Format v3: the grid integers of the tier table, as they are. *)
                      xs = (if options.format_v3 then Array.map float lons else Array.map (Map_pack.x_of_lon frame) lons);
                      ys = (if options.format_v3 then Array.map float lats else Array.map (Map_pack.y_of_lat frame) lats);
                      parts;
                      triangles;
                      points = point_layout ~cls ~closed parts;
                    }
                  in
                  let fb = feature_bytes f in
                  let box = feature_box f in
                  if !pending <> [] then begin
                    if !pending_bytes + fb > options.target_bytes || !pending_points + f.points > Map_chunk.max_u16_points then
                      emit ()
                    else if jump ~margin !pending_box box then begin
                      incr jump_cuts;
                      emit ()
                    end
                  end;
                  (pending_box :=
                     if !pending = [] then box
                     else
                       let x0, y0, x1, y1 = !pending_box and a0, b0, a1, b1 = box in
                       (Float.min x0 a0, Float.min y0 b0, Float.max x1 a1, Float.max y1 b1));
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
              (* Format v3: the side of its square cells on the grid (Tiers.grid_cell). *)
              grid_m = (match grid with Some g -> float (Tiers.grid_cell g tr) *. g.quantum | None -> Tiers.grid_m tr);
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
              jump_cuts = !jump_cuts;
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
              oracle_seconds = float (oracle_total_ns timer) *. 1e-9;
              fills = tri_fills timer;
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
  (* The points of interest (format 3): their own label sets, of the last tier. *)
  if options.pois && not options.format_v3 then invalid_arg "Chunk_build: points of interest need format v3";
  (* Points of interest are labels: none without labels. *)
  let options = { options with pois = options.pois && options.labels } in
  let last = Array.length options.tiers - 1 in
  let poi_sources, poi_tables =
    if options.labels && options.pois then begin
      let table, s = Pois.materialize db tables in
      ( Some s,
        Array.init Poi_style.set_count (fun set ->
            let lo, hi = Poi_style.set_bounds set in
            Some
              (Labels.build
                 ~path:(Printf.sprintf "render/poi_labels%d" set)
                 ~where:E.(Labels.Label.min_zoom >= float lo && Labels.Label.min_zoom < float hi)
                 db table ~index:last options.tiers.(last))) )
    end
    else (None, [||])
  in
  let label_classes = if options.pois then Array.append (Label_style.styles ()) (Poi_style.styles ()) else Label_style.styles () in
  let extras =
    if not options.pois then Map_manifest.no_extras
    else
      {
        Map_manifest.sets = Array.init Poi_style.set_count (fun set -> { Map_manifest.set_tier = last; set_min_zoom = Poi_style.set_load_zoom set });
        icons =
          Array.map
            (fun (name, (x, y, w, h), path) ->
              {
                Map_manifest.icon_name = name;
                view = { Map_chunk.min_x = x; min_y = y; max_x = x +. w; max_y = y +. h };
                path;
                icon_px = Poi_style.icon_px;
                icon_halo_px = Poi_style.icon_halo_px;
              })
            Poi_style.icons;
        class_icon = Array.append (Array.make Label_style.count (-1)) (Poi_style.class_icons ());
        class_pass = Array.append (Array.make Label_style.count 0) (Array.make Poi_style.count 1);
      }
  in
  let icons = if options.pois then Some extras.class_icon else None in
  let label_tiers = ref [] and label_nodes = ref [] and label_stats = ref [] in
  Fun.protect
    ~finally:(fun () -> close_out_noerr oc)
    (fun () ->
      Array.iter
        (fun (tier_index, table, target) ->
          let first = Grow.length entries in
          let pending = ref [] and pending_bytes = ref 0 in
          let pending_box = ref (0., 0., 0., 0.) and label_jump_cuts = ref 0 in
          (* Format v3: cuts at jumps too, as the geometry chunks (the labels' rows are in
             frame metres in both formats, the boxes those of the manifest; bench/m10-france.md,
             "Label chunks in format 2"). *)
          let label_jumps = options.format_v3 in
          let margin = jump_margin ~format_v3:false ~index:tier_index options.tiers.(tier_index) in
          let n_labels = ref 0 and n_points = ref 0 and n_bytes = ref 0 and n_text = ref 0 in
          let emit () =
            if !pending <> [] then begin
              let chunk, bytes =
                if options.format_v3 then
                  let chunk, s = encode_labels_v2 ?icons ~tier:tier_index ~quantum:(v3_quantum tier_index) (List.rev !pending) in
                  (chunk, Bytes.unsafe_of_string s)
                else
                  let chunk = encode_labels ~tier:tier_index (List.rev !pending) in
                  (chunk, Map_labels.to_bytes chunk)
              in
              Map_labels.check ~classes:(Array.length label_classes) ?icons chunk;
              let len = Bytes.length bytes in
              let pad = ((!offset + 63) / 64 * 64) - !offset in
              output_string oc (String.make pad '\000');
              offset := !offset + pad;
              output_bytes oc bytes;
              let np = Bigarray.Array1.dim chunk.points / 2 in
              (* The manifest's box: grown by the reach of the labels' texts. *)
              let tr = options.tiers.(tier_index) in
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
                     prefix = len;
                     box;
                     features = Array.length chunk.labels;
                     points = np;
                     hash = Map_digest.digest content_hash (Bytes.unsafe_to_string bytes);
                     tail_hash = Map_manifest.empty_hash content_hash;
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
                   let box =
                     let tr = options.tiers.(tier_index) in
                     let rx, ry = Labels.reach tr ~cls:l.label.cls ~min_zoom:l.label.min_zoom ~text:l.label.text in
                     ( Array.fold_left Float.min infinity l.lxs -. rx,
                       Array.fold_left Float.min infinity l.lys -. ry,
                       Array.fold_left Float.max neg_infinity l.lxs +. rx,
                       Array.fold_left Float.max neg_infinity l.lys +. ry )
                   in
                   if !pending <> [] then begin
                     if !pending_bytes + lb > target then emit ()
                     else if label_jumps && jump ~margin !pending_box box then begin
                       incr label_jump_cuts;
                       emit ()
                     end
                   end;
                   (pending_box :=
                      if !pending = [] then box
                      else
                        let x0, y0, x1, y1 = !pending_box and a0, b0, a1, b1 = box in
                        (Float.min x0 a0, Float.min y0 b0, Float.max x1 a1, Float.max y1 b1));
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
            {
              labels = !n_labels;
              label_points = !n_points;
              label_chunks = count;
              label_chunk_bytes = !n_bytes;
              text_bytes = !n_text;
              label_jump_cuts = !label_jump_cuts;
            }
            :: !label_stats)
        (Array.append
           (Array.mapi (fun index table -> (index, table, options.label_bytes)) label_tables)
           (Array.map (fun table -> (last, table, options.poi_label_bytes)) poi_tables)));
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
      label_classes;
      label_tiers = Array.of_list (List.rev !label_tiers);
      label_nodes = Array.of_list (List.rev !label_nodes);
      data = Filename.basename data;
      data_length = float !offset;
      chunk_format = (if options.format_v3 then Map_chunk_v3.format else Map_chunk.version);
      content_hash;
      paging = Map_manifest.unpaged;
      extras;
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
      poi_sources;
    } )
