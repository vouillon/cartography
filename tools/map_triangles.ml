(* osmq map-sizes --triangles: measurements of the fill triangulations and of the borders
   shared between features, on the chunks as stored (format 3) or converted (format 2,
   as --variants converts them). Nothing in the format, the build or the client changes.
   Write-up: bench/m10-france.md, "Triangulation and shared-border measurements".

   Per chunk, the integer points of format 3 (chunk-local quanta, unpacked to the GPU
   points as V3.to_chunk does) and the decoded triangles (Tri_codec.decode, the order the
   viewer draws). Per feature with triangles (a row of the tier table: a polygon, a
   multipolygon or a piece of a shattered one):

   1. Lawson flips (Tri_measure.Lawson) of a copy of its triangles; then, for both
      triangulations, the (triangle, tile) pairs at screen tiles of 16 and 32 CSS pixels
      at a few zooms per tier, exactly and by bounding box (Tri_measure.Tiles), the
      triangles' perimeter in pixels and their shape (minimum angle, aspect).
   2. Both re-encoded by Tri_codec (the bytes of its two streams, the explicit fallbacks).
   3. FIFO vertex caches of 16 and 32 entries on the drawn order and on Forsyth's
      (Tri_measure.Vcache), per feature (features share no point, so a cache running
      across a group gives the same misses).
   4. Borders shared between features of the chunk: greedy runs as in Map_variants
      (item 7), each classified by its partner, and every ring edge of a fill-only
      feature by the features that also have it. *)

module V3 = Map_format.Map_chunk_v3
module K = Map_format.Map_chunk
module Tri_codec = Map_format.Tri_codec
module Style = Osm_render.Style
module Lawson = Tri_measure.Lawson
module Vcache = Tri_measure.Vcache
module Tiles = Tri_measure.Tiles

(* ---- Classes ---- *)

let families = [| "buildings"; "landuse/natural"; "water"; "other" |]

let family = function
  | "building" -> 0
  | "wood" | "park" | "cemetery" | "grass" | "rock" | "sand" | "glacier"
  | "farmland" | "orchard" | "vineyard" | "residential" | "commercial"
  | "industrial" | "sport" | "parking" | "scree" | "shingle" ->
      1
  | "water" | "sea" -> 2
  | _ -> 3

(* How a class is drawn, from the style by name: fill only, fill and outline, outline
   only (an area class without fill: boundaries), line. *)
type kind = Fill_only | Fill_outlined | Outline_only | Line | Unknown

let kind name =
  match
    Array.find_index
      (fun (c : Style.style_class) -> c.name = name)
      Style.classes
  with
  | None -> Unknown
  | Some i -> (
      match
        (Style.classes.(i).geometry, Style.has_fill i, Style.has_stroke i)
      with
      | Line, _, _ -> Line
      | Area, true, false -> Fill_only
      | Area, true, true -> Fill_outlined
      | Area, false, _ -> Outline_only)

let sizes = [| "<= 8"; "9-64"; "65-512"; "> 512" |]

let size_bucket n =
  if n <= 8 then 0 else if n <= 64 then 1 else if n <= 512 then 2 else 3

(* Zooms per tier: the tier's most detailed zoom (just under its maximum) and one lower;
   the last tier has none, so the closest usual views (18.5, 16.5) and one zoom lower
   each, and its first zoom. Tile sizes in CSS pixels. *)
let zooms (t : Map_format.Map_manifest.tier) =
  if Float.is_integer t.max_zoom && t.max_zoom < 30. then
    [| t.max_zoom -. 0.1; t.max_zoom -. 1.1 |]
  else [| 18.5; 17.5; 16.5; 15.5; t.min_zoom +. 0.5 |]

let tile_sizes = [| 16.; 32. |]

let px_per_unit z =
  256. *. (2. ** z) /. (2. *. Float.pi *. Map_format.Mercator.radius)

(* ---- Accumulation ---- *)

(* Per tier, family, size bucket and triangulation (0 as stored, 1 flipped). *)
type cell = {
  mutable features : int;
  mutable triangles : int;
  mutable zero_area : int;
  mutable clockwise : int;
  mutable angle5 : int;  (** Minimum angle under 5 degrees. *)
  mutable angle1 : int;
  mutable aspect20 : int;  (** Longest edge over 20 times its height. *)
  mutable perimeter : float;  (** Chunk units (quanta). *)
  exact : int array;  (** Per zoom and tile size ([2 z + s]). *)
  bbox : int array;
  floor : float array;
      (** Area in tiles (only for triangulation 0: the same for both). *)
}

type t = {
  tiers : int;
  zooms : float array array;
  quantum : float array;  (** Per tier (from the chunks). *)
  cells : cell array;  (** [((tier * 4 + family) * 4 + bucket) * 2 + k]. *)
  ints : (int * string, int) Hashtbl.t;  (** (tier, measure) *)
  floats : (int * string, float) Hashtbl.t;
}

let create (m : Map_format.Map_manifest.t) =
  let tiers = Array.length m.tiers in
  let zooms = Array.map zooms m.tiers in
  let nz = Array.fold_left (fun a z -> max a (Array.length z)) 0 zooms in
  let cell () =
    {
      features = 0;
      triangles = 0;
      zero_area = 0;
      clockwise = 0;
      angle5 = 0;
      angle1 = 0;
      aspect20 = 0;
      perimeter = 0.;
      exact = Array.make (2 * nz) 0;
      bbox = Array.make (2 * nz) 0;
      floor = Array.make (2 * nz) 0.;
    }
  in
  {
    tiers;
    zooms;
    quantum = Array.make tiers 0.;
    cells = Array.init (tiers * 32) (fun _ -> cell ());
    ints = Hashtbl.create 64;
    floats = Hashtbl.create 16;
  }

let cell t ~tier ~fam ~bucket k =
  t.cells.((((((tier * 4) + fam) * 4) + bucket) * 2) + k)

let add t k n =
  Hashtbl.replace t.ints k
    (n + Option.value ~default:0 (Hashtbl.find_opt t.ints k))

let addf t k n =
  Hashtbl.replace t.floats k
    (n +. Option.value ~default:0. (Hashtbl.find_opt t.floats k))

let get t k = Option.value ~default:0 (Hashtbl.find_opt t.ints k)
let getf t k = Option.value ~default:0. (Hashtbl.find_opt t.floats k)

(* ---- One chunk: the points ---- *)

(* The GPU points of a chunk as integers (chunk-local quanta), as V3.to_chunk unpacks
   them; [feat_point] per feature; per stored vertex its coordinates, feature and part
   (the stored vertices of format 3, without closing vertices or breaks). *)
type points = {
  gx : int array;
  gy : int array;
  feat_point : int array;
      (** First GPU point per feature, and the total at the end. *)
  stored : int array;  (** Stored vertices per feature. *)
  sx : int array;
  sy : int array;
  sfeat : int array;
  spart : int array;
}

let unpack (v : V3.t) =
  let h = v.head in
  let np = V3.points h and nf = V3.features h in
  let ns = Array.fold_left ( + ) 0 v.part_lens in
  let gx = Array.make np 0 and gy = Array.make np 0 in
  let feat_point = Array.make (nf + 1) np and stored = Array.make nf 0 in
  let sx = Array.make ns 0
  and sy = Array.make ns 0
  and sfeat = Array.make ns 0
  and spart = Array.make ns 0 in
  let extra = Array.make nf 0 in
  Array.iter (fun (f, e) -> extra.(f) <- e) v.multi_parts;
  let point = ref 0 and s = ref 0 and delta = ref 0 and part = ref 0 in
  let emit x y =
    gx.(!point) <- x;
    gy.(!point) <- y;
    incr point
  in
  Array.iter
    (fun (g : V3.group) ->
      let ax = ref 0 and ay = ref 0 in
      for f = g.feature_first to g.feature_first + g.feature_count - 1 do
        ax := V3.wrap32 (!ax + v.anchors.(2 * f));
        ay := V3.wrap32 (!ay + v.anchors.((2 * f) + 1));
        feat_point.(f) <- !point;
        let px = ref !ax and py = ref !ay in
        for p = 0 to extra.(f) do
          let length = v.part_lens.(!part) in
          let fx = ref 0 and fy = ref 0 in
          for k = 0 to length - 1 do
            if k > 0 || p > 0 then begin
              px := V3.wrap32 (!px + v.deltas.(!delta));
              py := V3.wrap32 (!py + v.deltas.(!delta + 1));
              delta := !delta + 2
            end;
            if k = 0 then begin
              fx := !px;
              fy := !py
            end;
            emit !px !py;
            sx.(!s) <- !px;
            sy.(!s) <- !py;
            sfeat.(!s) <- f;
            spart.(!s) <- !part;
            incr s
          done;
          stored.(f) <- stored.(f) + length;
          incr part;
          match g.layout with
          | Raw -> ()
          | Open -> emit max_int max_int
          | Closed ->
              emit !fx !fy;
              emit max_int max_int
        done
      done)
    h.groups;
  assert (!point = np && !s = ns);
  { gx; gy; feat_point; stored; sx; sy; sfeat; spart }

(* ---- 1 to 3: triangles ---- *)

let fifo = [| 16; 32 |]

let triangles t ~classes ~tier (v : V3.t) (ch : K.t) (pts : points) =
  let h = v.head in
  let q = h.quantum in
  if t.quantum.(tier) = 0. then t.quantum.(tier) <- q;
  let zs = t.zooms.(tier) in
  let nz = Array.length zs in
  let scales = Array.map (fun z -> px_per_unit z) zs in
  let idx = Tri_codec.decode ch in
  let w0 = Tri_codec.writer () and w1 = Tri_codec.writer () in
  let addt k n = add t (tier, k) n in
  let flip_time = ref 0. and forsyth_time = ref 0. in
  let stats = Lawson.stats () in
  (* Pixel coordinates of a triangle at zoom [z]: global frame units (the chunk's origin
     plus the quanta) times the scale, so the tile grids of all chunks agree. *)
  let measure ~fam ~bucket k (xs : int array) (ys : int array) tris =
    let c = cell t ~tier ~fam ~bucket k in
    let nt = Array.length tris / 3 in
    c.features <- c.features + 1;
    c.triangles <- c.triangles + nt;
    for i = 0 to nt - 1 do
      let a = tris.(3 * i)
      and b = tris.((3 * i) + 1)
      and d = tris.((3 * i) + 2) in
      let ax = xs.(a)
      and ay = ys.(a)
      and bx = xs.(b)
      and by = ys.(b)
      and cx = xs.(d)
      and cy = ys.(d) in
      let o = Lawson.orient ax ay bx by cx cy in
      if o < 0 then c.clockwise <- c.clockwise + 1;
      let sh =
        Tiles.shape (float ax) (float ay) (float bx) (float by) (float cx)
          (float cy)
      in
      if o = 0 then c.zero_area <- c.zero_area + 1
      else begin
        if sh.min_angle < 5. then c.angle5 <- c.angle5 + 1;
        if sh.min_angle < 1. then c.angle1 <- c.angle1 + 1;
        if sh.aspect > 20. then c.aspect20 <- c.aspect20 + 1
      end;
      c.perimeter <- c.perimeter +. sh.perimeter;
      let gx u = h.origin_x +. (float u *. q)
      and gy u = h.origin_y +. (float u *. q) in
      let fax = gx ax
      and fay = gy ay
      and fbx = gx bx
      and fby = gy by
      and fcx = gx cx
      and fcy = gy cy in
      for zi = 0 to nz - 1 do
        let sc = scales.(zi) in
        let pax = fax *. sc
        and pay = fay *. sc
        and pbx = fbx *. sc
        and pby = fby *. sc
        and pcx = fcx *. sc
        and pcy = fcy *. sc in
        for si = 0 to 1 do
          let s = tile_sizes.(si) in
          let j = (2 * zi) + si in
          c.exact.(j) <- c.exact.(j) + Tiles.exact s pax pay pbx pby pcx pcy;
          c.bbox.(j) <- c.bbox.(j) + Tiles.bbox s pax pay pbx pby pcx pcy;
          if k = 0 then
            c.floor.(j) <-
              c.floor.(j) +. (sh.area *. q *. q *. sc *. sc /. (s *. s))
        done
      done
    done
  in
  let ind =
    match idx with
    | K.U16 a -> fun i -> a.{i}
    | K.U32 a -> fun i -> Int32.to_int a.{i}
  in
  Array.iter
    (fun (g : V3.group) ->
      if g.index_count > 0 then begin
        let name = classes.(g.cls) in
        let fam = family name in
        addt "fill groups" 1;
        (* The group's triangles, feature by feature (in feature order, each within its
           feature's points). *)
        let i = ref (g.index_first / 3)
        and stop = (g.index_first + g.index_count) / 3 in
        for f = g.feature_first to g.feature_first + g.feature_count - 1 do
          let p0 = pts.feat_point.(f) and p1 = pts.feat_point.(f + 1) in
          let first = !i in
          while !i < stop && ind (3 * !i) >= p0 && ind (3 * !i) < p1 do
            incr i
          done;
          let nt = !i - first in
          let tris =
            Array.init (3 * nt) (fun j -> ind ((3 * first) + j) - p0)
          in
          if Array.exists (fun u -> u < 0 || u >= p1 - p0) tris then
            failwith "map-sizes --triangles: a triangle outside its feature";
          let fail0 = Tri_codec.add_feature w0 tris in
          Option.iter
            (fun r ->
              addt "codec explicit before" 1;
              addt ("codec fail before " ^ Tri_codec.failure_name r) 1)
            fail0;
          if nt = 0 then ignore (Tri_codec.add_feature w1 tris)
          else begin
            let nv = p1 - p0 in
            let xs = Array.sub pts.gx p0 nv and ys = Array.sub pts.gy p0 nv in
            let bucket = size_bucket pts.stored.(f) in
            let flipped = Array.copy tris in
            let t0 = Unix.gettimeofday () in
            let n =
              match Lawson.flip ~stats ~xs ~ys flipped with
              | n -> n
              | exception Invalid_argument _ ->
                  addt "span too large" 1;
                  0
            in
            flip_time := !flip_time +. (Unix.gettimeofday () -. t0);
            addt "flips" n;
            addt "features" 1;
            if n > 0 then addt "features flipped" 1;
            let fail1 = Tri_codec.add_feature w1 flipped in
            Option.iter
              (fun r ->
                addt "codec explicit after" 1;
                addt ("codec fail after " ^ Tri_codec.failure_name r) 1;
                if Option.is_none fail0 then addt "codec explicit new" 1)
              fail1;
            measure ~fam ~bucket 0 xs ys tris;
            measure ~fam ~bucket 1 xs ys flipped;
            (* 3: vertex caches, per feature. *)
            let t0 = Unix.gettimeofday () in
            let reordered = Vcache.forsyth ~nverts:nv tris in
            forsyth_time := !forsyth_time +. (Unix.gettimeofday () -. t0);
            let distinct =
              let seen = Array.make nv false and d = ref 0 in
              Array.iter
                (fun u ->
                  if not seen.(u) then begin
                    seen.(u) <- true;
                    incr d
                  end)
                tris;
              !d
            in
            let scopes =
              if pts.stored.(f) > 64 then [ "all"; "> 64" ] else [ "all" ]
            in
            List.iter
              (fun sc ->
                addt ("vc triangles " ^ sc) nt;
                addt ("vc vertices " ^ sc) distinct;
                Array.iter
                  (fun c ->
                    addt
                      (Printf.sprintf "vc %d walk %s" c sc)
                      (Vcache.fifo_misses ~cache:c ~nverts:nv tris);
                    addt
                      (Printf.sprintf "vc %d forsyth %s" c sc)
                      (Vcache.fifo_misses ~cache:c ~nverts:nv reordered))
                  fifo)
              scopes
          end
        done;
        if !i <> stop then
          failwith "map-sizes --triangles: triangles left over in a group"
      end)
    h.groups;
  addt "codec stored"
    (String.length v.coded.topology + String.length v.coded.bits);
  addt "codec before"
    (String.length (Tri_codec.topology w0) + String.length (Tri_codec.bits w0));
  addt "codec after"
    (String.length (Tri_codec.topology w1) + String.length (Tri_codec.bits w1));
  addt "skipped orientation" stats.skipped_orientation;
  addt "skipped overlap" stats.skipped_overlap;
  addf t (tier, "flip s") !flip_time;
  addf t (tier, "forsyth s") !forsyth_time

(* ---- 4: shared borders ---- *)

let partners =
  [|
    "same feature (pieces)";
    "same class";
    "other fill-only class";
    "filled and outlined";
    "outline only";
    "line class";
    "other";
  |]

let borders t ~classes ~tier (v : V3.t) (pts : points) =
  let addt k n = add t (tier, k) n in
  let nf = V3.features v.head in
  let fcls = Array.make nf 0 in
  Array.iter
    (fun (g : V3.group) ->
      for f = g.feature_first to g.feature_first + g.feature_count - 1 do
        fcls.(f) <- g.cls
      done)
    v.head.groups;
  let kinds = Array.map kind classes in
  let fkind f = kinds.(fcls.(f)) in
  let meta = Array.length v.feat_id = nf in
  let same_feature a b =
    meta
    && v.feat_id.(a) = v.feat_id.(b)
    && v.feat_info.(a) land 3 = v.feat_info.(b) land 3
  in
  (* The partner's category, for a pair with a fill-only side. *)
  let category a b =
    if fkind a <> Fill_only && fkind b <> Fill_only then -1
    else if same_feature a b then 0
    else if fcls.(a) = fcls.(b) then 1
    else
      match if fkind a = Fill_only then fkind b else fkind a with
      | Fill_only -> 2
      | Fill_outlined -> 3
      | Outline_only -> 4
      | Line -> 5
      | Unknown -> 6
  in
  let ns = Array.length pts.sx in
  for j = 0 to ns - 1 do
    if fkind pts.sfeat.(j) = Fill_only then addt "stored fill-only" 1;
    if fkind pts.sfeat.(j) = Unknown then addt "stored unknown class" 1
  done;
  addt "stored" ns;
  (* Greedy runs, exactly as Map_variants.runs (item 7): each vertex starts the longest
     run (3 or more vertices) equal, forwards or backwards, to a run of an earlier
     feature of the chunk, among the first 16 candidates of its first edge; the run is
     booked on the later feature with the partner it was found in. *)
  let key j =
    ((pts.sx.(j) + (1 lsl 30)) lsl 31) lor (pts.sy.(j) + (1 lsl 30))
  in
  let part_first = Array.make ns 0 and part_last = Array.make ns 0 in
  let j = ref 0 in
  while !j < ns do
    let k = ref !j in
    while !k + 1 < ns && pts.spart.(!k + 1) = pts.spart.(!j) do
      incr k
    done;
    for i = !j to !k do
      part_first.(i) <- !j;
      part_last.(i) <- !k
    done;
    j := !k + 1
  done;
  let edges : (int * int, int * int * int * int) Hashtbl.t =
    Hashtbl.create 4096
  in
  let pending = ref [] in
  let flush () =
    List.iter
      (fun j ->
        let pf = part_first.(j) and pl = part_last.(j) in
        if j < pl then begin
          Hashtbl.add edges (key j, key (j + 1)) (j, 1, pf, pl);
          Hashtbl.add edges (key (j + 1), key j) (j + 1, -1, pf, pl)
        end)
      !pending;
    pending := []
  in
  let j = ref 0 in
  while !j < ns do
    if !j > 0 && pts.sfeat.(!j) <> pts.sfeat.(!j - 1) then flush ();
    let pl = part_last.(!j) in
    let best = ref 0 and partner = ref (-1) in
    if !j < pl then
      List.iteri
        (fun n (i, dir, qf, ql) ->
          if n < 16 then begin
            let k = ref 0 in
            while
              !j + !k <= pl
              && i + (dir * !k) >= qf
              && i + (dir * !k) <= ql
              && pts.sx.(!j + !k) = pts.sx.(i + (dir * !k))
              && pts.sy.(!j + !k) = pts.sy.(i + (dir * !k))
            do
              incr k
            done;
            if !k > !best then begin
              best := !k;
              partner := pts.sfeat.(i)
            end
          end)
        (Hashtbl.find_all edges (key !j, key (!j + 1)));
    if !best >= 3 then begin
      addt "runs" 1;
      addt "run vertices" !best;
      let c = category pts.sfeat.(!j) !partner in
      if c >= 0 then begin
        addt ("runs " ^ partners.(c)) 1;
        addt ("run vertices " ^ partners.(c)) !best
      end;
      for k = !j to !j + !best - 1 do
        pending := k :: !pending
      done;
      j := !j + !best
    end
    else begin
      pending := !j :: !pending;
      incr j
    end
  done;
  (* Every ring edge (two consecutive stored vertices of a part; a ring's closing edge is
     not counted) of a fill-only feature, classified by the other features of the chunk
     that have the same edge (either direction), the first category that applies in the
     order of [partners]. *)
  let ekey a b =
    let ka = key a and kb = key b in
    if ka <= kb then (ka, kb) else (kb, ka)
  in
  let owners : (int * int, int) Hashtbl.t = Hashtbl.create 4096 in
  for j = 0 to ns - 2 do
    if pts.spart.(j + 1) = pts.spart.(j) && key j <> key (j + 1) then begin
      let k = ekey j (j + 1) in
      let f = pts.sfeat.(j) in
      if not (List.mem f (Hashtbl.find_all owners k)) then
        Hashtbl.add owners k f
    end
  done;
  for j = 0 to ns - 2 do
    let f = pts.sfeat.(j) in
    if
      pts.spart.(j + 1) = pts.spart.(j)
      && key j <> key (j + 1)
      && fkind f = Fill_only
    then begin
      addt "edges fill-only" 1;
      let best = ref max_int
      and any = Array.make (Array.length partners) false in
      List.iter
        (fun g ->
          if g <> f then begin
            let c = category f g in
            if c >= 0 then any.(c) <- true;
            if c >= 0 && c < !best then best := c
          end)
        (Hashtbl.find_all owners (ekey j (j + 1)));
      Array.iteri
        (fun c b -> if b then addt ("edges with " ^ partners.(c)) 1)
        any;
      if !best < max_int then begin
        addt "edges shared" 1;
        addt ("edges " ^ partners.(!best)) 1
      end
    end
  done

let chunk t ~classes ~tier (v : V3.t) (ch : K.t) =
  let pts = unpack v in
  triangles t ~classes ~tier v ch pts;
  borders t ~classes ~tier v pts

(* ---- Report ---- *)

let print t =
  let ratio a b =
    if b = 0 then "-" else Printf.sprintf "%.3f" (float a /. float b)
  in
  let ratiof a b = if b = 0. then "-" else Printf.sprintf "%.3f" (a /. b) in
  let pct a b =
    if b = 0 then "-" else Printf.sprintf "%.1f%%" (100. *. float a /. float b)
  in
  (* Sums over the cells selected by [sel tier fam bucket], triangulation [k]. *)
  let sum sel k f =
    let s = ref 0. in
    for tier = 0 to t.tiers - 1 do
      for fam = 0 to 3 do
        for bucket = 0 to 3 do
          if sel tier fam bucket then s := !s +. f (cell t ~tier ~fam ~bucket k)
        done
      done
    done;
    !s
  in
  let isum sel k f = int_of_float (sum sel k (fun c -> float (f c))) in
  let tiers_all f = List.fold_left ( + ) 0 (List.init t.tiers f) in
  Printf.printf
    "\n\
     1. Tiles touched by the fill triangles: as stored, and after Lawson flips \
     (tiles of 16 and 32 CSS pixels at the zoom; a (triangle, tile) pair per \
     tile the triangle overlaps: exact, or by its bounding box; floor: the \
     triangles' area in tiles, which no triangulation of the same polygons \
     changes; excess: the ratio of the pairs above the floor). Whole tiers, \
     not a view. \"all\": every tier at its own zoom of that rank.\n";
  Printf.printf
    "| %-5s | %-5s | %4s | %10s | %12s | %13s | %13s | %6s | %6s | %13s | %13s \
     | %6s |\n"
    "tier" "zoom" "tile" "triangles" "floor" "exact" "exact flipped" "ratio"
    "excess" "bbox" "bbox flipped" "ratio";
  let tile_row name zname sel zi si =
    let j = (2 * zi) + si in
    let e0 = isum sel 0 (fun c -> c.exact.(j))
    and e1 = isum sel 1 (fun c -> c.exact.(j)) in
    let b0 = isum sel 0 (fun c -> c.bbox.(j))
    and b1 = isum sel 1 (fun c -> c.bbox.(j)) in
    let fl = sum sel 0 (fun c -> c.floor.(j)) in
    let nt = isum sel 0 (fun c -> c.triangles) in
    if nt > 0 then
      Printf.printf
        "| %-5s | %-5s | %4.0f | %10d | %12.0f | %13d | %13d | %6s | %6s | \
         %13d | %13d | %6s |\n"
        name zname tile_sizes.(si) nt fl e0 e1 (ratio e1 e0)
        (ratiof (float e1 -. fl) (float e0 -. fl))
        b0 b1 (ratio b1 b0)
  in
  for tier = 0 to t.tiers - 1 do
    Array.iteri
      (fun zi z ->
        for si = 0 to 1 do
          tile_row (string_of_int tier) (Printf.sprintf "%.1f" z)
            (fun k _ _ -> k = tier)
            zi si
        done)
      t.zooms.(tier)
  done;
  for zi = 0 to 1 do
    for si = 0 to 1 do
      tile_row "all" (Printf.sprintf "#%d" (zi + 1)) (fun _ _ _ -> true) zi si
    done
  done;
  Printf.printf
    "\n\
     1b. By class family and polygon size (stored vertices of the feature): \
     each tier at its first zoom, 16-px tiles; perimeter in pixels at that \
     zoom; slivers among the triangles of non-zero area: minimum angle under 5 \
     and 1 degrees, aspect (longest edge over its height) over 20 (as stored \
     -> flipped).\n";
  Printf.printf
    "| %-5s | %-15s | %-6s | %9s | %12s | %12s | %6s | %6s | %12s | %6s | %17s \
     | %17s | %17s |\n"
    "tier" "family" "size" "triangles" "exact" "flipped" "ratio" "bbox r"
    "perimeter px" "ratio" "< 5 deg" "< 1 deg" "aspect > 20";
  let fam_row tname fname bname sel =
    let c k f = isum sel k f in
    let nt = c 0 (fun c -> c.triangles) in
    if nt > 0 then begin
      let per k =
        let s = ref 0. in
        for tier = 0 to t.tiers - 1 do
          let sc = px_per_unit t.zooms.(tier).(0) *. t.quantum.(tier) in
          s :=
            !s
            +. sc
               *. sum
                    (fun k' f b -> k' = tier && sel k' f b)
                    k
                    (fun c -> c.perimeter)
        done;
        !s
      in
      let two f = Printf.sprintf "%d -> %d" (c 0 f) (c 1 f) in
      let e k = c k (fun c -> c.exact.(0))
      and b k = c k (fun c -> c.bbox.(0)) in
      Printf.printf
        "| %-5s | %-15s | %-6s | %9d | %12d | %12d | %6s | %6s | %12.0f | %6s \
         | %17s | %17s | %17s |\n"
        tname fname bname nt (e 0) (e 1)
        (ratio (e 1) (e 0))
        (ratio (b 1) (b 0))
        (per 0)
        (ratiof (per 1) (per 0))
        (two (fun c -> c.angle5))
        (two (fun c -> c.angle1))
        (two (fun c -> c.aspect20))
    end
  in
  let groups tname tsel =
    Array.iteri
      (fun fam fname ->
        Array.iteri
          (fun bucket bname ->
            fam_row tname fname bname (fun k f b ->
                tsel k && f = fam && b = bucket))
          sizes;
        fam_row tname fname "all" (fun k f _ -> tsel k && f = fam))
      families;
    Array.iteri
      (fun bucket bname ->
        fam_row tname "all" bname (fun k _ b -> tsel k && b = bucket))
      sizes;
    fam_row tname "all" "all" (fun k _ _ -> tsel k)
  in
  for tier = 0 to t.tiers - 1 do
    groups (string_of_int tier) (fun k -> k = tier)
  done;
  groups "all" (fun _ -> true);
  Printf.printf
    "\n\
     1c. Flips (time: Lawson.flip alone, half-edge table included, wall clock \
     in this process); triangles as stored that are clockwise or of zero area \
     (never flipped, nor their neighbours).\n";
  Printf.printf
    "| %-5s | %9s | %9s | %10s | %10s | %8s | %9s | %10s | %10s | %10s | %8s | \
     %8s |\n"
    "tier" "features" "flipped" "triangles" "flips" "flip s" "ns/tri"
    "clockwise" "zero area" "skip orient" "overlap" "span";
  let flip_row name f ff =
    let g k = f k in
    let nt =
      isum
        (fun k _ _ -> name = "all" || string_of_int k = name)
        0
        (fun c -> c.triangles)
    in
    let cw =
      isum
        (fun k _ _ -> name = "all" || string_of_int k = name)
        0
        (fun c -> c.clockwise)
    in
    let za =
      isum
        (fun k _ _ -> name = "all" || string_of_int k = name)
        0
        (fun c -> c.zero_area)
    in
    let s = ff "flip s" in
    if g "features" > 0 then
      Printf.printf
        "| %-5s | %9d | %9d | %10d | %10d | %8.2f | %9.0f | %10d | %10d | %10d \
         | %8d | %8d |\n"
        name (g "features") (g "features flipped") nt (g "flips") s
        (1e9 *. s /. float (max 1 nt))
        cw za (g "skipped orientation") (g "skipped overlap")
        (g "span too large")
  in
  for tier = 0 to t.tiers - 1 do
    flip_row (string_of_int tier)
      (fun k -> get t (tier, k))
      (fun k -> getf t (tier, k))
  done;
  flip_row "all"
    (fun k -> tiers_all (fun tier -> get t (tier, k)))
    (fun k ->
      List.fold_left ( +. ) 0.
        (List.init t.tiers (fun tier -> getf t (tier, k))));
  Printf.printf
    "\n\
     2. Tri_codec bytes (tri_topology + tri_bits): as stored, the decoded \
     triangles re-encoded, the flipped ones encoded; features falling back to \
     explicit indices.\n";
  Printf.printf "| %-5s | %12s | %12s | %12s | %8s | %10s | %10s |\n" "tier"
    "stored" "re-encoded" "flipped" "change" "explicit" "flipped";
  let codec_row name g =
    if g "features" > 0 then
      Printf.printf "| %-5s | %12d | %12d | %12d | %8s | %10d | %10d |\n" name
        (g "codec stored") (g "codec before") (g "codec after")
        (Printf.sprintf "%+.2f%%"
           (100.
           *. float (g "codec after" - g "codec before")
           /. float (max 1 (g "codec before"))))
        (g "codec explicit before")
        (g "codec explicit after")
  in
  for tier = 0 to t.tiers - 1 do
    codec_row (string_of_int tier) (fun k -> get t (tier, k))
  done;
  codec_row "all" (fun k -> tiers_all (fun tier -> get t (tier, k)));
  List.iter
    (fun w ->
      Printf.printf "explicit %s, by reason, all tiers:" w;
      List.iter
        (fun r ->
          let n =
            tiers_all (fun tier ->
                get t
                  ( tier,
                    Printf.sprintf "codec fail %s %s" w
                      (Tri_codec.failure_name r) ))
          in
          if n > 0 then Printf.printf " %s %d" (Tri_codec.failure_name r) n)
        Tri_codec.failures;
      Printf.printf "\n")
    [ "before"; "after" ];
  Printf.printf "features coded before and explicit after flipping: %d\n"
    (tiers_all (fun tier -> get t (tier, "codec explicit new")));
  Printf.printf
    "\n\
     3. Vertex cache, FIFO of 16 and 32 entries: ACMR (vertices fetched per \
     triangle) of the drawn order (the walk) and of Forsyth's order of the \
     same triangles; floor = distinct vertices per triangle (every vertex \
     fetched once). Per feature; > 64: features of more than 64 stored \
     vertices.\n";
  Printf.printf "| %-5s | %-5s | %10s | %6s | %8s | %8s | %8s | %8s | %8s |\n"
    "tier" "scope" "triangles" "floor" "walk 16" "Forsyth" "walk 32" "Forsyth"
    "forsyth s";
  let vc_row name sc g gf =
    let nt = g ("vc triangles " ^ sc) in
    if nt > 0 then
      Printf.printf
        "| %-5s | %-5s | %10d | %6s | %8s | %8s | %8s | %8s | %8s |\n" name sc
        nt
        (ratio (g ("vc vertices " ^ sc)) nt)
        (ratio (g ("vc 16 walk " ^ sc)) nt)
        (ratio (g ("vc 16 forsyth " ^ sc)) nt)
        (ratio (g ("vc 32 walk " ^ sc)) nt)
        (ratio (g ("vc 32 forsyth " ^ sc)) nt)
        (if sc = "all" then Printf.sprintf "%.2f" (gf "forsyth s") else "")
  in
  for tier = 0 to t.tiers - 1 do
    List.iter
      (fun sc ->
        vc_row (string_of_int tier) sc
          (fun k -> get t (tier, k))
          (fun k -> getf t (tier, k)))
      [ "all"; "> 64" ]
  done;
  List.iter
    (fun sc ->
      vc_row "all" sc
        (fun k -> tiers_all (fun tier -> get t (tier, k)))
        (fun k ->
          List.fold_left ( +. ) 0.
            (List.init t.tiers (fun tier -> getf t (tier, k)))))
    [ "all"; "> 64" ];
  Printf.printf
    "\n\
     4. Borders shared between features of a chunk. Runs: greedy runs of 3+ \
     stored vertices equal to a run of an earlier feature of the chunk (as \
     --variants, item 7), booked on the later feature, classified by the \
     feature they were found in (the longest of the first 16 candidates), for \
     pairs with a fill-only side (fill-only: a class with a fill and no \
     stroke). Edges: every ring edge of a fill-only feature (closing edges not \
     counted), by the other features having it (first category that applies, \
     in the order of the columns; then, separately, every category present). \
     Filled and outlined: buildings; outline only: boundaries.\n";
  Printf.printf
    "classes not in the style (counted as \"other\"): %d stored vertices\n"
    (tiers_all (fun tier -> get t (tier, "stored unknown class")));
  Printf.printf "| %-5s | %10s | %10s | %10s |" "tier" "stored" "fill-only"
    "run vtx";
  Array.iter (fun p -> Printf.printf " %22s |" p) partners;
  Printf.printf "\n";
  let run_row name g =
    if g "stored" > 0 then begin
      Printf.printf "| %-5s | %10d | %10d | %10d |" name (g "stored")
        (g "stored fill-only") (g "run vertices");
      Array.iter
        (fun p ->
          Printf.printf " %22s |"
            (Printf.sprintf "%d (%s) %d runs"
               (g ("run vertices " ^ p))
               (pct (g ("run vertices " ^ p)) (g "stored fill-only"))
               (g ("runs " ^ p))))
        partners;
      Printf.printf "\n"
    end
  in
  for tier = 0 to t.tiers - 1 do
    run_row (string_of_int tier) (fun k -> get t (tier, k))
  done;
  run_row "all" (fun k -> tiers_all (fun tier -> get t (tier, k)));
  Printf.printf "| %-5s | %12s | %12s |" "tier" "fill-only edges" "shared";
  Array.iter (fun p -> Printf.printf " %22s |" p) partners;
  Printf.printf "\n";
  let edge_row name g =
    if g "edges fill-only" > 0 then begin
      Printf.printf "| %-5s | %15d | %12s |" name (g "edges fill-only")
        (pct (g "edges shared") (g "edges fill-only"));
      Array.iter
        (fun p ->
          Printf.printf " %22s |"
            (Printf.sprintf "%d (%s)"
               (g ("edges " ^ p))
               (pct (g ("edges " ^ p)) (g "edges fill-only"))))
        partners;
      Printf.printf "\n"
    end
  in
  for tier = 0 to t.tiers - 1 do
    edge_row (string_of_int tier) (fun k -> get t (tier, k))
  done;
  edge_row "all" (fun k -> tiers_all (fun tier -> get t (tier, k)));
  Printf.printf
    "Fill-only ring edges with at least one other feature of each category \
     (not exclusive):\n";
  Printf.printf "| %-5s | %15s |" "tier" "fill-only edges";
  Array.iter (fun p -> Printf.printf " %22s |" p) partners;
  Printf.printf "\n";
  let any_row name g =
    if g "edges fill-only" > 0 then begin
      Printf.printf "| %-5s | %15d |" name (g "edges fill-only");
      Array.iter
        (fun p ->
          Printf.printf " %22s |"
            (Printf.sprintf "%d (%s)"
               (g ("edges with " ^ p))
               (pct (g ("edges with " ^ p)) (g "edges fill-only"))))
        partners;
      Printf.printf "\n"
    end
  in
  for tier = 0 to t.tiers - 1 do
    any_row (string_of_int tier) (fun k -> get t (tier, k))
  done;
  any_row "all" (fun k -> tiers_all (fun tier -> get t (tier, k)))
