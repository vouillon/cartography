open Engine
open Map_format
module F = Osm_geometry.Feature_tables
module P = F.Polygons
module Rules = Osm_geometry.Rules

let min (a : int) (b : int) = if a <= b then a else b
let max (a : int) (b : int) = if a >= b then a else b

(* ---- Projected integer coordinates (as Tiers): x the longitude in 1e-7 degree, y the
   Mercator y in the same units, so that distances are the same in every direction. ---- *)

let unit_m = Line_merge.unit_m
let deg v = float v *. 1e-7

external rust_project_y_tagged_n :
  int array -> int array -> (int[@untagged]) -> unit
  = "caml_osmg_project_y_tagged_n_byte" "caml_osmg_project_y_tagged_n"
[@@noalloc]

external rust_unproj_y_tagged : int array -> int array -> unit
  = "caml_osmg_unproj_y_tagged"
[@@noalloc]

type area_scratch = {
  mutable px : int array;
  mutable lats : int array;
  mutable py : int array;
  mutable rings : int array;
  mutable polys : int array;
}

let area_scratch_key =
  Domain.DLS.new_key (fun () ->
      {
        px = Array.make 64 0;
        lats = Array.make 64 0;
        py = Array.make 64 0;
        rings = Array.make 16 0;
        polys = Array.make 8 0;
      })

let ensure_scratch cur n =
  if Array.length cur >= n then cur else Array.make (max n 64) 0

let project_y_scratch lats n =
  let sc = Domain.DLS.get area_scratch_key in
  let buf = ensure_scratch sc.py n in
  if n <= 65_536 && buf != sc.py then sc.py <- buf;
  rust_project_y_tagged_n lats buf n;
  buf

let point_buf_key = Domain.DLS.new_key (fun () -> ([| 0 |], [| 0 |]))

let unproj_y y =
  int_of_float (Float.round (Mercator.lat_of_y (float y *. unit_m) *. 1e7))

let pixel_m z = 2. *. Float.pi *. Mercator.radius /. 256. /. (2. ** z)

let bounds xs ys =
  let x0 = ref max_int
  and y0 = ref max_int
  and x1 = ref min_int
  and y1 = ref min_int in
  Array.iteri
    (fun i x ->
      x0 := min !x0 x;
      x1 := max !x1 x;
      y0 := min !y0 ys.(i);
      y1 := max !y1 ys.(i))
    xs;
  (!x0, !y0, !x1, !y1)

let bounds_slice lons_v lats_v row =
  let a = Slice.Int_list.row_start lons_v row
  and b = Slice.Int_list.row_end lons_v row in
  let la = Slice.Int_list.row_start lats_v row in
  let x0 = ref max_int
  and y0 = ref max_int
  and x1 = ref min_int
  and y1 = ref min_int in
  for k = 0 to b - a - 1 do
    let x = Slice.Int_list.elem lons_v (a + k)
    and y = Slice.Int_list.elem lats_v (la + k) in
    if x < !x0 then x0 := x;
    if x > !x1 then x1 := x;
    if y < !y0 then y0 := y;
    if y > !y1 then y1 := y
  done;
  (!x0, !y0, !x1, !y1)

let hilbert_of_slice lons_v lats_v row =
  let x0, y0, x1, y1 = bounds_slice lons_v lats_v row in
  Spatial.Hilbert.of_lon_lat ((x0 + x1) / 2) ((y0 + y1) / 2)

(* Projected length directly from Slice.Int_list lon/lat columns, using AVX2 batch
   projection into per-domain scratch buffers with zero per-row array allocation. *)
let length_lon_lat_slice lons_v lats_v row =
  let a = Slice.Int_list.row_start lons_v row
  and b = Slice.Int_list.row_end lons_v row in
  let n = b - a in
  if n < 2 then 0.
  else begin
    let la = Slice.Int_list.row_start lats_v row in
    let sc = Domain.DLS.get area_scratch_key in
    let lats = ensure_scratch sc.lats n in
    if n <= 65_536 && lats != sc.lats then sc.lats <- lats;
    for k = 0 to n - 1 do
      Array.unsafe_set lats k (Slice.Int_list.elem lats_v (la + k))
    done;
    let py = project_y_scratch lats n in
    let prev_x = ref (Slice.Int_list.elem lons_v a) in
    let prev_y = ref (Array.unsafe_get py 0) in
    let l = ref 0. in
    for k = 1 to n - 1 do
      let x = Slice.Int_list.elem lons_v (a + k) in
      let y = Array.unsafe_get py k in
      l := !l +. Float.hypot (float (x - !prev_x)) (float (y - !prev_y));
      prev_x := x;
      prev_y := y
    done;
    !l
  end

(* ---- The labels of the map, at full detail: render/labels ---- *)

module Label = struct
  let def = Table.define "render_label"
  let cls = Table.int def "cls"
  let priority = Table.int def "priority"
  let min_zoom = Table.float def "min_zoom"
  let max_zoom = Table.float def "max_zoom"
  let text = Table.string def "text"
  let osm_type = Table.int def "osm_type"
  let osm_id = Table.int def "osm_id"
  let lons = Table.list def Type.int "lons"
  let lats = Table.list def Type.int "lats"
  let hilbert = Table.int def "hilbert"
end

let emit_point out ~cls ~priority ~min_zoom ~max_zoom ~text ~osm_type ~osm_id
    ~lon ~lat =
  let lons, lats = Domain.DLS.get point_buf_key in
  Array.unsafe_set lons 0 lon;
  Array.unsafe_set lats 0 lat;
  let o = Rows.record out in
  Record.set_int o Label.cls cls;
  Record.set_int o Label.priority priority;
  Record.set_float o Label.min_zoom min_zoom;
  Record.set_float o Label.max_zoom max_zoom;
  Record.set_string o Label.text text;
  Record.set_int o Label.osm_type osm_type;
  Record.set_int o Label.osm_id osm_id;
  Record.set_int_subarray o Label.lons lons 0 1;
  Record.set_int_subarray o Label.lats lats 0 1;
  Record.set_int o Label.hilbert (Spatial.Hilbert.of_lon_lat lon lat);
  Rows.commit out

let finish q =
  q
  |> Q.select
       [
         Label.cls;
         Label.priority;
         Label.min_zoom;
         Label.max_zoom;
         Label.text;
         Label.osm_type;
         Label.osm_id;
         Label.lons;
         Label.lats;
         Label.hilbert;
       ]
  |> Q.bind Label.def

(* ---- Density of places: isolation zooms ---- *)

let isolation_px = 110.

(* Mercator metres per pixel at zoom 0. *)
let pixel0 = 2. *. Float.pi *. Mercator.radius /. 256.

type place_input = {
  id : int;
  priority : int;
  floor : float;
  latest : float;
  until : float;  (** max_zoom *)
  x : float;
  y : float;  (** Mercator metres. *)
}

module Flat_grid = struct
  module A = Bigarray.Array1
  module B = Engine_buffer

  let empty_key = Int64.min_int

  type t = {
    mutable keys : B.int64s;
    mutable vals : B.int32s;
    mutable count : int;
    mutable mask : int;
  }

  let create cap =
    let sz = ref 16 in
    let need = max 16 (cap * 2) in
    while !sz < need do
      sz := !sz lsl 1
    done;
    let keys = B.create B.int64 !sz in
    let vals = B.create B.int32 !sz in
    A.fill keys empty_key;
    A.fill vals (-1l);
    { keys; vals; count = 0; mask = !sz - 1 }

  let destroy g =
    ignore (B.try_destroy g.keys : bool);
    ignore (B.try_destroy g.vals : bool);
    g.keys <- B.create B.int64 0;
    g.vals <- B.create B.int32 0;
    g.count <- 0;
    g.mask <- 0

  let[@inline always] mix k =
    let x = k lxor (k lsr 30) in
    let x = x * 0x3f58_476d_1ce4_e5b9 in
    x lxor (x lsr 27)

  let grow g =
    let old_k = g.keys and old_v = g.vals in
    let old_cap = A.dim old_k in
    let new_cap = max 16 (old_cap lsl 1) in
    let nk = B.create B.int64 new_cap in
    let nv = B.create B.int32 new_cap in
    A.fill nk empty_key;
    A.fill nv (-1l);
    let mask = new_cap - 1 in
    for i = 0 to old_cap - 1 do
      let k64 = A.unsafe_get old_k i in
      if not (Int64.equal k64 empty_key) then begin
        let k = Int64.to_int k64 in
        let rec probe s =
          if Int64.equal (A.unsafe_get nk s) empty_key then begin
            A.unsafe_set nk s k64;
            A.unsafe_set nv s (A.unsafe_get old_v i)
          end
          else probe ((s + 1) land mask)
        in
        probe (mix k land mask)
      end
    done;
    g.keys <- nk;
    g.vals <- nv;
    g.mask <- mask;
    ignore (B.try_destroy old_k : bool);
    ignore (B.try_destroy old_v : bool)

  let[@inline always] find g k =
    let k64 = Int64.of_int k in
    let keys = g.keys and vals = g.vals and mask = g.mask in
    let rec probe s =
      let cur = A.unsafe_get keys s in
      if Int64.equal cur k64 then Int32.to_int (A.unsafe_get vals s)
      else if Int64.equal cur empty_key then -1
      else probe ((s + 1) land mask)
    in
    probe (mix k land mask)

  let[@inline always] push g (next : B.int32s) k i =
    if (g.count + 1) * 2 > g.mask + 1 then grow g;
    let k64 = Int64.of_int k in
    let keys = g.keys and vals = g.vals and mask = g.mask in
    let rec probe s =
      let cur = A.unsafe_get keys s in
      if Int64.equal cur k64 then begin
        A.unsafe_set next i (A.unsafe_get vals s);
        A.unsafe_set vals s (Int32.of_int i)
      end
      else if Int64.equal cur empty_key then begin
        A.unsafe_set keys s k64;
        A.unsafe_set vals s (Int32.of_int i);
        g.count <- g.count + 1
      end
      else probe ((s + 1) land mask)
    in
    probe (mix k land mask)
end

module Int_tbl = Hashtbl.Make (Int)

let isolate_core ~n ~(ids : Engine_buffer.int64s) ~(prio : Engine_buffer.int64s)
    ~(floor_arr : Engine_buffer.float64s) ~(latest_arr : Engine_buffer.float64s)
    ~(until_arr : Engine_buffer.float64s) ~(px_arr : Engine_buffer.float64s)
    ~(py_arr : Engine_buffer.float64s) =
  let module A = Bigarray.Array1 in
  let module B = Engine_buffer in
  if n = 0 then [||]
  else
    let order = B.create B.int32 n in
    let vis_r2 = B.create B.float64 n in
    let next_fine = B.create B.int32 n in
    let next_coarse = B.create B.int32 n in
    let grid_fine = Flat_grid.create (max 16 (n / 2)) in
    let grid_coarse_ref = ref None in
    Fun.protect
      ~finally:(fun () ->
        ignore (B.try_destroy order : bool);
        ignore (B.try_destroy vis_r2 : bool);
        ignore (B.try_destroy next_fine : bool);
        ignore (B.try_destroy next_coarse : bool);
        Flat_grid.destroy grid_fine;
        Option.iter Flat_grid.destroy !grid_coarse_ref)
      (fun () ->
        for i = 0 to n - 1 do
          A.unsafe_set order i (Int32.of_int i)
        done;
        (* Off-heap 2-pass stable radix sort: ascending [id], then descending [priority]. *)
        if n > 1 then begin
          let keys = B.create B.int64 n in
          let tk = B.create B.int64 n in
          let ti = B.create B.int32 n in
          Fun.protect
            ~finally:(fun () ->
              ignore (B.try_destroy keys : bool);
              ignore (B.try_destroy tk : bool);
              ignore (B.try_destroy ti : bool))
            (fun () ->
              for i = 0 to n - 1 do
                A.unsafe_set keys i
                  (Int64.logxor (A.unsafe_get ids i) Int64.min_int)
              done;
              Engine_kernels.Active.radix_sort keys order tk ti ~len:n ~bits:64;
              for j = 0 to n - 1 do
                let i = Int32.to_int (A.unsafe_get order j) in
                A.unsafe_set keys j
                  (Int64.lognot
                     (Int64.logxor (A.unsafe_get prio i) Int64.min_int))
              done;
              Engine_kernels.Active.radix_sort keys order tk ti ~len:n ~bits:64)
        end;
        let zoom = Array.make n nan in
        A.fill vis_r2 0.;
        A.fill next_fine (-1l);
        A.fill next_coarse (-1l);
        (* Two-level off-heap spatial grid of visible done (higher-priority) places:
           a fine grid (zoom 13, ~1.95 km) for hamlets/neighbourhoods/localities (>90%
           of places, floor >= 12) and a coarse grid (zoom 9, ~31 km) for wider-radius
           places. Flat open-addressed Bigarray tables + intrusive int32 chains avoid
           OCaml major-heap pressure at Planet scale (~20M places). *)
        let iso_scale = isolation_px *. pixel0 in
        let cell_fine = iso_scale /. (2. ** 13.) in
        let cell_coarse = iso_scale /. (2. ** 9.) in
        let fine_limit = 2. *. cell_fine in
        let last_coarse = ref (-1) in
        for idx = 0 to n - 1 do
          let i = Int32.to_int (A.unsafe_get order idx) in
          let fl = A.unsafe_get floor_arr i in
          let lt = A.unsafe_get latest_arr i in
          if fl <. lt && iso_scale /. (2. ** fl) >. fine_limit then
            last_coarse := idx
        done;
        let grid_coarse =
          Flat_grid.create (max 16 (min (n / 8) (!last_coarse + 1)))
        in
        grid_coarse_ref := Some grid_coarse;
        let[@inline always] pack cx cy =
          ((cx + 0x2000_0000) lsl 30) lor (cy + 0x2000_0000)
        in
        let[@inline always] cell_of c v = int_of_float (Float.floor (v /. c)) in
        let compute_one i =
          let fl = A.unsafe_get floor_arr i in
          let latest = A.unsafe_get latest_arr i in
          if fl >=. latest then latest
          else begin
            let radius = iso_scale /. (2. ** fl) in
            let r0 = radius *. 1.000001 in
            let px = A.unsafe_get px_arr i and py = A.unsafe_get py_arr i in
            let z = ref fl in
            let cur_r2 = ref (r0 *. r0) in
            let scan_grid grid next cell max_r =
              let r_lim = Float.min (Float.sqrt !cur_r2) max_r in
              if r_lim >. 0. && !z <. latest then begin
                let k = ref (int_of_float (Float.ceil (r_lim /. cell))) in
                let cx = cell_of cell px and cy = cell_of cell py in
                let scan_cell a b =
                  let head = Flat_grid.find grid (pack a b) in
                  if head >= 0 then begin
                    let j = ref head in
                    while !j >= 0 && !z <. latest do
                      let jj = !j in
                      let hu = A.unsafe_get until_arr jj in
                      if hu >. !z then begin
                        let dx = A.unsafe_get px_arr jj -. px in
                        let dy = A.unsafe_get py_arr jj -. py in
                        let d2 = (dx *. dx) +. (dy *. dy) in
                        if d2 <=. !cur_r2 && d2 <=. A.unsafe_get vis_r2 jj then begin
                          let d = Float.hypot dx dy in
                          let sep =
                            if d >. 0. then Float.log2 (iso_scale /. d)
                            else infinity
                          in
                          let until = Float.min sep hu in
                          if Array.unsafe_get zoom jj <. until && until >. !z
                          then begin
                            z := until;
                            let r = iso_scale /. (2. ** until) *. 1.000001 in
                            cur_r2 := r *. r;
                            let k' =
                              int_of_float
                                (Float.ceil (Float.min r max_r /. cell))
                            in
                            if k' < !k then k := k'
                          end
                        end
                      end;
                      j := Int32.to_int (A.unsafe_get next jj)
                    done
                  end
                in
                scan_cell cx cy;
                let ring = ref 1 in
                while !ring <= !k && !z <. latest do
                  let r = !ring in
                  let a = ref (cx - r) and a_end = cx + r in
                  while !a <= a_end && !z <. latest do
                    scan_cell !a (cy - r);
                    if !z <. latest then scan_cell !a (cy + r);
                    incr a
                  done;
                  let b = ref (cy - r + 1) and b_end = cy + r - 1 in
                  while !b <= b_end && !z <. latest do
                    scan_cell (cx - r) !b;
                    if !z <. latest then scan_cell (cx + r) !b;
                    incr b
                  done;
                  incr ring
                done
              end
            in
            if radius <=. fine_limit then
              scan_grid grid_fine next_fine cell_fine r0
            else begin
              (* Coarse items (vis_r > fine_limit) live in grid_coarse; fine items
                 (vis_r <= fine_limit) can only block within fine_limit, so scan
                 both grid_coarse and the 5x5 fine-grid neighbourhood. *)
              scan_grid grid_coarse next_coarse cell_coarse r0;
              scan_grid grid_fine next_fine cell_fine (fine_limit *. 1.000001)
            end;
            Float.min latest (Float.ceil (!z *. 20.) /. 20.)
          end
        in
        let commit_one idx i z =
          Array.unsafe_set zoom i z;
          if z <. A.unsafe_get until_arr i then begin
            let vr = iso_scale /. (2. ** z) *. 1.000001 in
            A.unsafe_set vis_r2 i (vr *. vr);
            let px = A.unsafe_get px_arr i and py = A.unsafe_get py_arr i in
            Flat_grid.push grid_fine next_fine
              (pack (cell_of cell_fine px) (cell_of cell_fine py))
              i;
            if idx < !last_coarse && vr >. fine_limit *. 1.000001 then
              Flat_grid.push grid_coarse next_coarse
                (pack (cell_of cell_coarse px) (cell_of cell_coarse py))
                i
          end;
          if idx = !last_coarse then Flat_grid.destroy grid_coarse
        in
        (* Any consecutive run of fine items (radius <= fine_limit) only queries
           [grid_fine] within [fine_limit * 1.000001], even when a lower-priority
           coarse class (like landform) sits later in [order]. Partition such runs
           into conflict-free spatial cells to run in parallel while keeping
           commits bit-exact identical to sequential [isolate]. *)
        let is_fine_item idx =
          let i = Int32.to_int (A.unsafe_get order idx) in
          let fl = A.unsafe_get floor_arr i in
          let lt = A.unsafe_get latest_arr i in
          fl >=. lt || iso_scale /. (2. ** fl) <=. fine_limit
        in
        let use_par = Engine_pool.Pool.parallel () && n >= 4096 in
        let batch_cap = max 512 (32 * max 1 (Engine_pool.Pool.domains ())) in
        let conflict_cell = fine_limit *. 1.000002 in
        let seen_cells : unit Int_tbl.t =
          Int_tbl.create (if use_par then batch_cap * 2 else 0)
        in
        let has_conflict =
          if use_par then Array.make batch_cap false else [||]
        in
        let batch_z = if use_par then Array.create_float batch_cap else [||] in
        let idx = ref 0 in
        while !idx < n do
          let cur = !idx in
          let fine_run =
            if not (use_par && n - cur >= 256) then 0
            else if cur > !last_coarse then min batch_cap (n - cur)
            else
              let lim = min batch_cap (n - cur) in
              let k = ref 0 in
              while !k < lim && is_fine_item (cur + !k) do
                incr k
              done;
              !k
          in
          if fine_run >= 256 then begin
            let bn = fine_run in
            Int_tbl.clear seen_cells;
            let n_indep = ref 0 in
            for k = 0 to bn - 1 do
              let i = Int32.to_int (A.unsafe_get order (cur + k)) in
              let bx = cell_of conflict_cell (A.unsafe_get px_arr i)
              and by = cell_of conflict_cell (A.unsafe_get py_arr i) in
              let conflict = ref false in
              for dx = -1 to 1 do
                if not !conflict then
                  for dy = -1 to 1 do
                    if
                      (not !conflict)
                      && Int_tbl.mem seen_cells (pack (bx + dx) (by + dy))
                    then conflict := true
                  done
              done;
              Array.unsafe_set has_conflict k !conflict;
              if not !conflict then incr n_indep;
              Int_tbl.replace seen_cells (pack bx by) ()
            done;
            if !n_indep >= 64 then begin
              Engine_pool.Pool.iter ~n:bn (fun k ->
                  if not (Array.unsafe_get has_conflict k) then
                    Array.unsafe_set batch_z k
                      (compute_one
                         (Int32.to_int (A.unsafe_get order (cur + k)))));
              for k = 0 to bn - 1 do
                let idx_k = cur + k in
                let i = Int32.to_int (A.unsafe_get order idx_k) in
                let z =
                  if Array.unsafe_get has_conflict k then compute_one i
                  else Array.unsafe_get batch_z k
                in
                commit_one idx_k i z
              done
            end
            else
              for k = 0 to bn - 1 do
                let idx_k = cur + k in
                let i = Int32.to_int (A.unsafe_get order idx_k) in
                commit_one idx_k i (compute_one i)
              done;
            idx := cur + bn
          end
          else begin
            let i = Int32.to_int (A.unsafe_get order cur) in
            commit_one cur i (compute_one i);
            idx := cur + 1
          end
        done;
        zoom)

let isolate (ps : place_input array) =
  let module A = Bigarray.Array1 in
  let module B = Engine_buffer in
  let n = Array.length ps in
  if n = 0 then [||]
  else
    let ids = B.create B.int64 n in
    let prio = B.create B.int64 n in
    let floor_arr = B.create B.float64 n in
    let latest_arr = B.create B.float64 n in
    let until_arr = B.create B.float64 n in
    let px_arr = B.create B.float64 n in
    let py_arr = B.create B.float64 n in
    Fun.protect
      ~finally:(fun () ->
        ignore (B.try_destroy ids : bool);
        ignore (B.try_destroy prio : bool);
        ignore (B.try_destroy floor_arr : bool);
        ignore (B.try_destroy latest_arr : bool);
        ignore (B.try_destroy until_arr : bool);
        ignore (B.try_destroy px_arr : bool);
        ignore (B.try_destroy py_arr : bool))
      (fun () ->
        for i = 0 to n - 1 do
          let p = Array.unsafe_get ps i in
          A.unsafe_set ids i (Int64.of_int p.id);
          A.unsafe_set prio i (Int64.of_int p.priority);
          A.unsafe_set floor_arr i p.floor;
          A.unsafe_set latest_arr i p.latest;
          A.unsafe_set until_arr i p.until;
          A.unsafe_set px_arr i p.x;
          A.unsafe_set py_arr i p.y
        done;
        isolate_core ~n ~ids ~prio ~floor_arr ~latest_arr ~until_arr ~px_arr
          ~py_arr)

module Place_row = struct
  let def = Table.define "render_place_row"
  let cls = Table.int def "cls"
  let priority = Table.int def "priority"
  let floor_zoom = Table.float def "floor_zoom"
  let min_zoom = Table.float def "min_zoom"
  let max_zoom = Table.float def "max_zoom"
  let text = Table.string def "text"
  let osm_id = Table.int def "osm_id"
  let lon = Table.int def "lon"
  let lat = Table.int def "lat"
end

module Isolation = struct
  let def = Table.define "render_place_isolation"
  let cls = Table.list def Type.int "cls"
  let priority = Table.list def Type.int "priority"
  let min_zoom = Table.list def Type.float "min_zoom"
  let max_zoom = Table.list def Type.float "max_zoom"
  let text = Table.list def Type.string "text"
  let osm_id = Table.list def Type.int "osm_id"
  let lon = Table.list def Type.int "lon"
  let lat = Table.list def Type.int "lat"
end

module Place_geom = struct
  let def = Table.define "render_place_geom"
  let lons = Table.list def Type.int "lons"
  let lats = Table.list def Type.int "lats"
  let hilbert = Table.int def "hilbert"
end

(* Place nodes with a name, each from its isolation zoom: a single scan of [t.points],
   then one aggregate over every place ({!isolate}: it needs the neighbours of each)
   emitting all label fields directly without a second scan or join. *)
let places (t : Build.tables) =
  let module Pt = F.Points in
  let pts =
    match Build.point_flags t.points with
    | Some flags ->
        fst
          (Table.with_int8_column t.points ~name:"pt_flg" flags ~decode:Fun.id
             ~keep:(fun f -> f land Build.point_flag_place <> 0)
             ())
    | None -> t.points
  in
  let rows =
    Q.scan pts
    |> Q.flat_map_batch ~at_most_one:true "place_label" Place_row.def
         [ Pt.osm_id; Pt.lon; Pt.lat; Pt.tag_keys; Pt.tag_values ] (fun b out ->
           let osm_id_v = Slice.Int.of_slice (Batch.column b Pt.osm_id) in
           let lon_v = Slice.Int.of_slice (Batch.column b Pt.lon) in
           let lat_v = Slice.Int.of_slice (Batch.column b Pt.lat) in
           let keys_c = Batch.column b Pt.tag_keys in
           let vals_c = Batch.column b Pt.tag_values in
           let kc = Slice.String_list_codes.of_slice keys_c in
           let k_place = Slice.String_list_codes.find_code kc "place" in
           let k_natural = Slice.String_list_codes.find_code kc "natural" in
           let k_name = Slice.String_list_codes.find_code kc "name" in
           let k_int_name = Slice.String_list_codes.find_code kc "int_name" in
           fun row ->
             if
               (k_place >= 0 || k_natural >= 0)
               && (k_name >= 0 || k_int_name >= 0)
             then
               let k0 = Slice.String_list_codes.row_start kc row
               and k1 = Slice.String_list_codes.row_end kc row in
               let rec scan j hk ht =
                 if hk && ht then true
                 else if j = k1 then false
                 else
                   let c = Slice.String_list_codes.code kc j in
                   scan (j + 1)
                     (hk || c = k_place || c = k_natural)
                     (ht || c = k_name || c = k_int_name)
               in
               if scan k0 false false then
                 let tags =
                   Rules.zip (Slice.get keys_c row) (Slice.get vals_c row)
                 in
                 match Label_style.place_class tags with
                 | None -> ()
                 | Some cls -> (
                     match Label_style.text ~cls tags with
                     | None -> ()
                     | Some text ->
                         let c = Label_style.classes.(cls) in
                         let o = Rows.record out in
                         Record.set_int o Place_row.cls cls;
                         Record.set_int o Place_row.priority
                           (Label_style.place_priority ~cls tags);
                         Record.set_float o Place_row.floor_zoom
                           (Label_style.place_floor_zoom ~cls tags);
                         Record.set_float o Place_row.min_zoom
                           (Label_style.place_min_zoom ~cls tags);
                         Record.set_float o Place_row.max_zoom c.max_zoom;
                         Record.set_string o Place_row.text text;
                         Record.set_int o Place_row.osm_id
                           (Slice.Int.get osm_id_v row);
                         Record.set_int o Place_row.lon
                           (Slice.Int.get lon_v row);
                         Record.set_int o Place_row.lat
                           (Slice.Int.get lat_v row);
                         Rows.commit out))
    |> Q.select
         [
           Place_row.cls;
           Place_row.priority;
           Place_row.floor_zoom;
           Place_row.min_zoom;
           Place_row.max_zoom;
           Place_row.text;
           Place_row.osm_id;
           Place_row.lon;
           Place_row.lat;
         ]
  in
  let udf =
    Agg.udf_record "place_isolation" Isolation.def
      [
        Place_row.cls;
        Place_row.priority;
        Place_row.floor_zoom;
        Place_row.min_zoom;
        Place_row.max_zoom;
        Place_row.text;
        Place_row.osm_id;
        Place_row.lon;
        Place_row.lat;
      ] (fun g o ->
        let c x = Group.column g x in
        let cls_c = c Place_row.cls
        and pr = c Place_row.priority
        and fl = c Place_row.floor_zoom in
        let mz = c Place_row.min_zoom
        and xz = c Place_row.max_zoom
        and text_c = c Place_row.text in
        let ids = c Place_row.osm_id
        and lon_c = c Place_row.lon
        and lat_c = c Place_row.lat in
        let ng = Group.length g in
        let z =
          if ng = 0 then [||]
          else
            let module A = Bigarray.Array1 in
            let module B = Engine_buffer in
            let id_b = B.create B.int64 ng in
            let pr_b = B.create B.int64 ng in
            let fl_b = B.create B.float64 ng in
            let mz_b = B.create B.float64 ng in
            let xz_b = B.create B.float64 ng in
            let px_b = B.create B.float64 ng in
            let py_b = B.create B.float64 ng in
            Fun.protect
              ~finally:(fun () ->
                ignore (B.try_destroy id_b : bool);
                ignore (B.try_destroy pr_b : bool);
                ignore (B.try_destroy fl_b : bool);
                ignore (B.try_destroy mz_b : bool);
                ignore (B.try_destroy xz_b : bool);
                ignore (B.try_destroy px_b : bool);
                ignore (B.try_destroy py_b : bool))
              (fun () ->
                let ids_v = Slice.Int.of_slice ids
                and pr_v = Slice.Int.of_slice pr
                and fl_v = Slice.Float.of_slice fl
                and mz_v = Slice.Float.of_slice mz
                and xz_v = Slice.Float.of_slice xz
                and lon_v = Slice.Int.of_slice lon_c
                and lat_v = Slice.Int.of_slice lat_c in
                for i = 0 to ng - 1 do
                  A.unsafe_set id_b i (Int64.of_int (Slice.Int.get ids_v i));
                  A.unsafe_set pr_b i (Int64.of_int (Slice.Int.get pr_v i));
                  A.unsafe_set fl_b i (Slice.Float.get fl_v i);
                  A.unsafe_set mz_b i (Slice.Float.get mz_v i);
                  A.unsafe_set xz_b i (Slice.Float.get xz_v i);
                  A.unsafe_set px_b i (float (Slice.Int.get lon_v i) *. unit_m);
                  A.unsafe_set py_b i
                    (Mercator.y_of_lat (deg (Slice.Int.get lat_v i)))
                done;
                isolate_core ~n:ng ~ids:id_b ~prio:pr_b ~floor_arr:fl_b
                  ~latest_arr:mz_b ~until_arr:xz_b ~px_arr:px_b ~py_arr:py_b)
        in
        Record.set_slice_as_list o Isolation.cls cls_c;
        Record.set_slice_as_list o Isolation.priority pr;
        Record.set_float_array o Isolation.min_zoom z;
        Record.set_slice_as_list o Isolation.max_zoom xz;
        Record.set_slice_as_list o Isolation.text text_c;
        Record.set_slice_as_list o Isolation.osm_id ids;
        Record.set_slice_as_list o Isolation.lon lon_c;
        Record.set_slice_as_list o Isolation.lat lat_c)
  in
  let u_cls = col ~ty:Type.int "cls"
  and u_priority = col ~ty:Type.int "priority"
  and u_min_zoom = col ~ty:Type.float "min_zoom"
  and u_max_zoom = col ~ty:Type.float "max_zoom"
  and u_text = col ~ty:Type.string "text"
  and u_osm_id = col ~ty:Type.int "osm_id"
  and u_lon = col ~ty:Type.int "lon"
  and u_lat = col ~ty:Type.int "lat" in
  rows |> Q.group_by [] [ udf ]
  |> Q.unnest
       [
         Isolation.cls;
         Isolation.priority;
         Isolation.min_zoom;
         Isolation.max_zoom;
         Isolation.text;
         Isolation.osm_id;
         Isolation.lon;
         Isolation.lat;
       ]
  |> Q.flat_map_batch ~at_most_one:true "place_geom" Place_geom.def
       [ u_lon; u_lat ] (fun b out ->
         let lon_v = Slice.Int.of_slice (Batch.column b u_lon)
         and lat_v = Slice.Int.of_slice (Batch.column b u_lat) in
         let lons_buf, lats_buf = Domain.DLS.get point_buf_key in
         fun row ->
           let lon = Slice.Int.get lon_v row
           and lat = Slice.Int.get lat_v row in
           Array.unsafe_set lons_buf 0 lon;
           Array.unsafe_set lats_buf 0 lat;
           let o = Rows.record out in
           Record.set_int_array o Place_geom.lons lons_buf;
           Record.set_int_array o Place_geom.lats lats_buf;
           Record.set_int o Place_geom.hilbert
             (Spatial.Hilbert.of_lon_lat lon lat);
           Rows.commit out)
  |> Q.select
       [
         u_cls;
         u_priority;
         u_min_zoom;
         u_max_zoom;
         u_text;
         E.int 0 |> as_ "osm_type";
         u_osm_id;
         Place_geom.lons;
         Place_geom.lats;
         Place_geom.hilbert;
       ]
  |> Q.bind Label.def

(* The anchor of an area: the pole of inaccessibility of its largest polygon (by the area
   of the outer ring), on projected coordinates; and the area of the whole, square
   Mercator metres. *)
let area_anchor_n_min ~min_area_m2 px lats n_verts rings polygons n_polys =
  let py = project_y_scratch lats n_verts in
  let ring_area k =
    let a = Array.unsafe_get rings k
    and n = Array.unsafe_get rings (k + 1) - Array.unsafe_get rings k in
    let s = ref 0. in
    for i = 0 to n - 1 do
      let j = if i = n - 1 then 0 else i + 1 in
      s :=
        !s
        +. (float (Array.unsafe_get px (a + i))
            *. float (Array.unsafe_get py (a + j))
           -. float (Array.unsafe_get px (a + j))
              *. float (Array.unsafe_get py (a + i)))
    done;
    Float.abs !s /. 2.
  in
  let total = ref 0. and best = ref (-1) and best_area = ref (-1.) in
  for p = 0 to n_polys - 1 do
    let r0 = Array.unsafe_get polygons p
    and r1 = Array.unsafe_get polygons (p + 1) in
    if r1 > r0 then begin
      let outer = ring_area r0 in
      let holes = ref 0. in
      for k = r0 + 1 to r1 - 1 do
        holes := !holes +. ring_area k
      done;
      total := !total +. outer -. !holes;
      if outer >. !best_area then begin
        best_area := outer;
        best := p
      end
    end
  done;
  if !best < 0 then `Empty
  else
    let area = !total *. unit_m *. unit_m in
    if min_area_m2 >. 0. && area <. min_area_m2 then `Too_small
    else begin
      let r0 = Array.unsafe_get polygons !best
      and r1 = Array.unsafe_get polygons (!best + 1) in
      let v0 = Array.unsafe_get rings r0 and v1 = Array.unsafe_get rings r1 in
      let x0 = ref max_int
      and y0 = ref max_int
      and x1 = ref min_int
      and y1 = ref min_int in
      for i = v0 to v1 - 1 do
        let x = Array.unsafe_get px i and y = Array.unsafe_get py i in
        if x < !x0 then x0 := x;
        if x > !x1 then x1 := x;
        if y < !y0 then y0 := y;
        if y > !y1 then y1 := y
      done;
      (* A precision of 1/200 of the polygon's size: the label is a few pixels wide at
         any zoom it is drawn at, and big rings cost less. *)
      let precision =
        Float.max 1. (float (max (!x1 - !x0) (!y1 - !y0)) /. 200.)
      in
      let l =
        Spatial_geom.Polylabel.polygon_tagged ~precision px py rings ~r0 ~r1
      in
      `Anchor (l.x, unproj_y l.y, area)
    end

let area_anchor_n px lats n_verts rings polygons n_polys =
  match
    area_anchor_n_min ~min_area_m2:0. px lats n_verts rings polygons n_polys
  with
  | `Anchor r -> Some r
  | `Empty | `Too_small -> None

let area_anchor px lats rings polygons =
  area_anchor_n px lats (Array.length lats) rings polygons
    (Array.length polygons - 1)

let copy_int_list_into (v : Slice.Int_list.view) row dst =
  let a = Slice.Int_list.row_start v row and b = Slice.Int_list.row_end v row in
  let n = b - a in
  let buf = ensure_scratch dst n in
  for i = 0 to n - 1 do
    Array.unsafe_set buf i (Slice.Int_list.elem v (a + i))
  done;
  (buf, n)

let area_anchor_views_min ~min_area_m2 lons_v lats_v rings_v polys_v row =
  let np_raw =
    Slice.Int_list.row_end polys_v row - Slice.Int_list.row_start polys_v row
  in
  if np_raw < 2 then `Empty
  else begin
    let sc = Domain.DLS.get area_scratch_key in
    let px, nv = copy_int_list_into lons_v row sc.px in
    if nv <= 65_536 && px != sc.px then sc.px <- px;
    let lats, _ = copy_int_list_into lats_v row sc.lats in
    if nv <= 65_536 && lats != sc.lats then sc.lats <- lats;
    let rings, nr = copy_int_list_into rings_v row sc.rings in
    if nr <= 65_536 && rings != sc.rings then sc.rings <- rings;
    let polys, np = copy_int_list_into polys_v row sc.polys in
    if np <= 65_536 && polys != sc.polys then sc.polys <- polys;
    area_anchor_n_min ~min_area_m2 px lats nv rings polys (np - 1)
  end

let area_anchor_views lons_v lats_v rings_v polys_v row =
  match
    area_anchor_views_min ~min_area_m2:0. lons_v lats_v rings_v polys_v row
  with
  | `Anchor r -> Some r
  | `Empty | `Too_small -> None

let area_label_of_style =
  Array.init Style.count (fun c ->
      match Label_style.area_class c with Some lc -> lc | None -> -1)

let building_label = Label_style.index "building"
let landuse_label = Label_style.index "landuse"

(* A named building or landuse area that is a point of interest (a museum, a shopping
   centre) shows its name as one ({!Pois} keeps its text for these label classes), so
   it gets no area label. The same test as {!Pois.areas}: [maybe_poi] is
   {!Poi_style.compile} of the batch; the tags are only decoded for these two label
   classes. *)
let is_poi_area ~maybe_poi ~poi_classify ~cls row =
  (cls = building_label || cls = landuse_label)
  && maybe_poi row
  && fst (poi_classify ~named:true row) >= 0

(* Named areas of the classes with an area label (water, parks, woods, ...), except
   points of interest among buildings and landuse ({!is_poi_area}).
   When {!Build.cached_polygon_classes} is available, bit 7 filters to named area-label
   polygons via {!Table.with_int8_column}, skipping chunks without any named areas before
   decoding geometry. *)
let areas (t : Build.tables) =
  match Build.cached_polygon_classes t.polygons with
  | Some cls_ba ->
      let poly_tbl, area_cls =
        Table.with_int8_column t.polygons ~name:"area_cls" cls_ba
          ~decode:(fun b ->
            if b land Build.poly_flag_area_label = 0 then -1
            else
              let sc = Build.poly_decode_style b in
              if sc < 0 then -1 else Array.unsafe_get area_label_of_style sc)
          ~keep:(fun c -> c >= 0)
          ()
      in
      Q.scan poly_tbl
      |> Q.flat_map_batch ~at_most_one:true "area_label" Label.def
           [
             area_cls;
             P.osm_type;
             P.osm_id;
             P.lons;
             P.lats;
             P.rings;
             P.polygons;
             P.tag_keys;
             P.tag_values;
           ] (fun b out ->
             let cls_v = Slice.Int.of_slice (Batch.column b area_cls) in
             let osm_type_sc =
               Slice.String_codes.of_slice (Batch.column b P.osm_type)
             in
             let rel_code =
               Slice.String_codes.find_code osm_type_sc "relation"
             in
             let osm_id_v = Slice.Int.of_slice (Batch.column b P.osm_id) in
             let lons_v = Slice.Int_list.of_slice (Batch.column b P.lons)
             and lats_v = Slice.Int_list.of_slice (Batch.column b P.lats)
             and rings_v = Slice.Int_list.of_slice (Batch.column b P.rings)
             and polygons_v =
               Slice.Int_list.of_slice (Batch.column b P.polygons)
             in
             let keys_c = Batch.column b P.tag_keys
             and vals_c = Batch.column b P.tag_values in
             let kc = Slice.String_list_codes.of_slice keys_c in
             let vc = Slice.String_list_codes.of_slice vals_c in
             let maybe_poi = Poi_style.compile ~keys:kc ~values:vc in
             let poi_classify =
               Poi_style.compile_classifier ~keys:kc ~values:vc
             in
             let text_of =
               Label_style.compile_text ~lang:None ~keys:kc ~values:vc
             in
             fun row ->
               let cls = Slice.Int.get cls_v row in
               match text_of ~cls row with
               | None -> ()
               | Some _ when is_poi_area ~maybe_poi ~poi_classify ~cls row -> ()
               | Some text -> (
                   match
                     area_anchor_views lons_v lats_v rings_v polygons_v row
                   with
                   | None -> ()
                   | Some (x, y, area_m2) ->
                       let osm_type =
                         if
                           rel_code >= 0
                           && Slice.String_codes.code osm_type_sc row = rel_code
                         then 2
                         else 1
                       in
                       emit_point out ~cls
                         ~priority:(Label_style.size_priority ~cls area_m2)
                         ~min_zoom:(Label_style.area_min_zoom ~cls ~area_m2)
                         ~max_zoom:infinity ~text ~osm_type
                         ~osm_id:(Slice.Int.get osm_id_v row)
                         ~lon:x ~lat:y))
      |> finish
  | None ->
      Q.scan t.polygons
      |> Q.flat_map_batch ~at_most_one:true "area_label" Label.def
           [
             P.osm_type;
             P.osm_id;
             P.lons;
             P.lats;
             P.rings;
             P.polygons;
             P.tag_keys;
             P.tag_values;
           ] (fun b out ->
             let osm_type_c = Batch.column b P.osm_type in
             let osm_id_c = Batch.column b P.osm_id in
             let lons_v = Slice.Int_list.of_slice (Batch.column b P.lons)
             and lats_v = Slice.Int_list.of_slice (Batch.column b P.lats)
             and rings_v = Slice.Int_list.of_slice (Batch.column b P.rings)
             and polygons_v =
               Slice.Int_list.of_slice (Batch.column b P.polygons)
             in
             let keys_c = Batch.column b P.tag_keys
             and vals_c = Batch.column b P.tag_values in
             let kc = Slice.String_list_codes.of_slice keys_c in
             let vc = Slice.String_list_codes.of_slice vals_c in
             let maybe_poi = Poi_style.compile ~keys:kc ~values:vc in
             let poi_classify =
               Poi_style.compile_classifier ~keys:kc ~values:vc
             in
             let k_name = Slice.String_list_codes.find_code kc "name" in
             let classify = Style.compile_classifier Area ~keys:kc ~values:vc in
             let text_of =
               Label_style.compile_text ~lang:None ~keys:kc ~values:vc
             in
             fun row ->
               if k_name >= 0 then
                 let k0 = Slice.String_list_codes.row_start kc row
                 and k1 = Slice.String_list_codes.row_end kc row in
                 let rec has_name j =
                   if j = k1 then false
                   else if Slice.String_list_codes.code kc j = k_name then true
                   else has_name (j + 1)
                 in
                 if has_name k0 then
                   let sc = classify row in
                   if sc >= 0 then
                     let cls = Array.unsafe_get area_label_of_style sc in
                     if cls >= 0 then
                       match text_of ~cls row with
                       | None -> ()
                       | Some _
                         when is_poi_area ~maybe_poi ~poi_classify ~cls row ->
                           ()
                       | Some text -> (
                           match
                             area_anchor_views lons_v lats_v rings_v polygons_v
                               row
                           with
                           | None -> ()
                           | Some (x, y, area_m2) ->
                               let osm_type =
                                 match Slice.get osm_type_c row with
                                 | "relation" -> 2
                                 | _ -> 1
                               in
                               emit_point out ~cls
                                 ~priority:
                                   (Label_style.size_priority ~cls area_m2)
                                 ~min_zoom:
                                   (Label_style.area_min_zoom ~cls ~area_m2)
                                 ~max_zoom:infinity ~text ~osm_type
                                 ~osm_id:(Slice.get osm_id_c row) ~lon:x ~lat:y))
      |> finish

(* ---- Named lines joined end to end: render/label_ways, render/label_chains ---- *)

(* The ways with a line label: their label class and text, and the columns of
   {!Line_merge.Line}, with the key of the joining: the label class, bucket 0, and the
   text (as a hash in [state]), so that ways of the same name join across bridges,
   tunnels and layers, and never across a change of name. *)
module Way = struct
  let def = Table.define "label_way"
  let osm_id = Table.int def "osm_id"
  let cls = Table.int def "cls"
  let bucket = Table.int def "bucket"
  let state = Table.int def "state"
  let text = Table.string def "text"
  let lons = Table.list def Type.int "lons"
  let lats = Table.list def Type.int "lats"
  let first_node = Table.int def "first_node"
  let last_node = Table.int def "last_node"
  let complete = Table.bool def "complete"
end

(* 60 bits of the MD5 of the text: equal texts, equal keys; different texts collide with
   probability 2^-60. *)
let text_key s =
  let d = Digest.string s in
  let b i = Char.code d.[i] in
  let k = ref 0 in
  for i = 0 to 6 do
    k := (!k lsl 8) lor b i
  done;
  !k land ((1 lsl 60) - 1)

(* Offset added to road-ref shield rows in [render/label_ways] so name and ref
   labels of the same OSM way share a single [geometry/lines] scan and
   [Line_merge.places] pass with strictly disjoint, order-preserving ids. *)
let ref_id_offset = 1 lsl 48

(* The rows of the signs of marked routes, further offsets of the same kind. *)
let sign_classes =
  List.mapi
    (fun k (cls, cycle, max_rank) ->
      ((k + 2) * ref_id_offset, cls, cycle, max_rank))
    Label_style.route_signs

let label_ways (t : Build.tables) =
  let signs_of = Build.route_signs t in
  let source (module M : F.LINES) table =
    Q.scan table
    |> Q.flat_map_batch "label_way" Way.def
         [
           M.osm_id;
           M.tag_keys;
           M.tag_values;
           M.lons;
           M.lats;
           M.first_node;
           M.last_node;
           M.complete;
         ] (fun b out ->
           let osm_id_v = Slice.Int.of_slice (Batch.column b M.osm_id) in
           let kc =
             Slice.String_list_codes.of_slice (Batch.column b M.tag_keys)
           in
           let vc =
             Slice.String_list_codes.of_slice (Batch.column b M.tag_values)
           in
           let lons_c = Batch.column b M.lons in
           let lats_c = Batch.column b M.lats in
           let first_v = Slice.Int.of_slice (Batch.column b M.first_node) in
           let last_v = Slice.Int.of_slice (Batch.column b M.last_node) in
           let complete_v = Slice.Bool.of_slice (Batch.column b M.complete) in
           let k_name = Slice.String_list_codes.find_code kc "name" in
           let k_ref = Slice.String_list_codes.find_code kc "ref" in
           let classify = Style.compile_classifier Line ~keys:kc ~values:vc in
           let line_class =
             Label_style.compile_line_class ~keys:kc ~values:vc
           in
           let text_of =
             Label_style.compile_text ~lang:None ~keys:kc ~values:vc
           in
           let name_of =
             Label_style.compile_name ~lang:None ~keys:kc ~values:vc
           in
           let shield_of = Label_style.compile_shield ~keys:kc ~values:vc in
           let emit_way out row ~osm_id ~cls ~text =
             let o = Rows.record out in
             Record.set_int o Way.osm_id osm_id;
             Record.set_int o Way.cls cls;
             Record.set_int o Way.bucket 0;
             Record.set_int o Way.state (text_key text);
             Record.set_string o Way.text text;
             Record.copy_from o Way.lons lons_c row;
             Record.copy_from o Way.lats lats_c row;
             Record.set_int o Way.first_node (Slice.Int.get first_v row);
             Record.set_int o Way.last_node (Slice.Int.get last_v row);
             Record.set_bool o Way.complete (Slice.Bool.get complete_v row);
             Rows.commit out
           in
           let emit_signs out row signs =
             let osm_id = Slice.Int.get osm_id_v row in
             List.iter
               (fun (offset, cls, cycle, max_rank) ->
                 let l =
                   List.filter
                     (fun (s : Build.route_sign) ->
                       Bool.equal s.cycle cycle && s.rank <= max_rank)
                     signs
                   |> List.map (fun (s : Build.route_sign) ->
                       ( s.sign,
                         {
                           Route_sign.network = Route_sign.of_rank s.rank;
                           name = s.name;
                         } ))
                 in
                 if not (List.is_empty l) then
                   emit_way out row ~osm_id:(osm_id + offset) ~cls
                     ~text:(Route_sign.label l))
               sign_classes
           in
           fun row ->
             let sc = ref (-2) in
             let get_sc () =
               if !sc = -2 then sc := classify row;
               !sc
             in
             (match signs_of (Slice.Int.get osm_id_v row) with
             | [] -> ()
             | signs -> if get_sc () >= 0 then emit_signs out row signs);
             if k_name >= 0 || k_ref >= 0 then begin
               let k0 = Slice.String_list_codes.row_start kc row
               and k1 = Slice.String_list_codes.row_end kc row in
               let has_name = ref false and has_ref = ref false in
               for j = k0 to k1 - 1 do
                 let c = Slice.String_list_codes.code kc j in
                 if c = k_name && k_name >= 0 then has_name := true
                 else if c = k_ref && k_ref >= 0 then has_ref := true
               done;
               if !has_name || !has_ref then begin
                 let sc = get_sc () in
                 let oid = Slice.Int.get osm_id_v row in
                 let shield = if !has_ref then shield_of sc row else None in
                 (match shield with
                 | Some (rcls, ref_text) ->
                     emit_way out row ~osm_id:(oid + ref_id_offset) ~cls:rcls
                       ~text:ref_text
                 | None -> ());
                 let cls = line_class sc row in
                 if cls >= 0 then
                   (* When a way emits a road ref shield, emit only its street
                      name here (never duplicating the ref as plain text). *)
                   let text =
                     match shield with
                     | Some (_, ref_text) -> (
                         match name_of row with
                         | Some n when not (String.equal n ref_text) -> Some n
                         | _ -> None)
                     | None -> text_of ~cls row
                   in
                   match text with
                   | None -> ()
                   | Some text -> emit_way out row ~osm_id:oid ~cls ~text
               end
             end)
    |> Q.select
         [
           Way.osm_id;
           Way.cls;
           Way.bucket;
           Way.state;
           Way.text;
           Way.lons;
           Way.lats;
           Way.first_node;
           Way.last_node;
           Way.complete;
         ]
  in
  Q.union [ source (module F.Lines) t.lines ] |> Q.bind Way.def

module Concat = struct
  let def = Table.define "label_concat"
  let lons = Table.list def Type.int "lons"
  let lats = Table.list def Type.int "lats"
end

(* One label per chain of named ways: its whole path, named by its smallest way.
   Singleton ways (not in [places]) bypass [group_by] and sorting by chain id. *)
let chains ways places =
  let module L = Line_merge.Place in
  let emit_line_label ~id_col ~cls_col ~text_col ~lons_col ~lats_col q =
    q
    |> Q.flat_map_batch ~at_most_one:true "chain_label" Label.def
         [ id_col; cls_col; text_col; lons_col; lats_col ] (fun b out ->
           let id_v = Slice.Int.of_slice (Batch.column b id_col) in
           let cls_v = Slice.Int.of_slice (Batch.column b cls_col) in
           let text_c = Batch.column b text_col in
           let lons_c = Batch.column b lons_col in
           let lats_c = Batch.column b lats_col in
           let lons_v = Slice.Int_list.of_slice lons_c in
           let lats_v = Slice.Int_list.of_slice lats_c in
           fun row ->
             let cls = Slice.Int.get cls_v row in
             let c = Label_style.classes.(cls) in
             let len_m = length_lon_lat_slice lons_v lats_v row *. unit_m in
             let h = hilbert_of_slice lons_v lats_v row in
             let raw_id = Slice.Int.get id_v row in
             let osm_id = raw_id land (ref_id_offset - 1) in
             let o = Rows.record out in
             Record.set_int o Label.cls cls;
             Record.set_int o Label.priority
               (Label_style.size_priority ~cls len_m);
             Record.set_float o Label.min_zoom c.min_zoom;
             Record.set_float o Label.max_zoom c.max_zoom;
             Record.set_string o Label.text (Slice.get text_c row);
             Record.set_int o Label.osm_type 1;
             Record.set_int o Label.osm_id osm_id;
             Record.copy_from o Label.lons lons_c row;
             Record.copy_from o Label.lats lats_c row;
             Record.set_int o Label.hilbert h;
             Rows.commit out)
    |> finish
  in
  let singletons =
    Q.scan ways
    |> Q.anti_join ~on:[ (Way.osm_id, L.way) ] (Q.scan places)
    |> emit_line_label ~id_col:Way.osm_id ~cls_col:Way.cls ~text_col:Way.text
         ~lons_col:Way.lons ~lats_col:Way.lats
  in
  let concat_udf =
    Agg.udf_record "label_concat" Concat.def
      [ L.seq; L.reversed; Way.lons; Way.lats ] (fun g o ->
        let ng = Group.length g in
        let revs = Slice.Bool.of_slice (Group.column g L.reversed) in
        let lons = Group.column g Way.lons and lats = Group.column g Way.lats in
        if ng = 1 && not (Slice.Bool.get revs 0) then begin
          Record.copy_from o Concat.lons lons 0;
          Record.copy_from o Concat.lats lats 0
        end
        else begin
          let seqs = Slice.Int.of_slice (Group.column g L.seq) in
          let order = Array.init ng Fun.id in
          if ng = 2 then
            begin if Slice.Int.get seqs 0 > Slice.Int.get seqs 1 then begin
              Array.unsafe_set order 0 1;
              Array.unsafe_set order 1 0
            end
            end
          else if ng > 2 then begin
            let keys = Array.init ng (fun i -> Slice.Int.get seqs i) in
            Int_sort.sort_by_key order keys ng
          end;
          let lv = Slice.Int_list.of_slice lons in
          let tv = Slice.Int_list.of_slice lats in
          let total = ref 0 in
          for k = 0 to ng - 1 do
            let idx = Array.unsafe_get order k in
            let len =
              Slice.Int_list.row_end lv idx - Slice.Int_list.row_start lv idx
            in
            if k = 0 then total := len else total := !total + len - 1
          done;
          let total_n = !total in
          let sc = Domain.DLS.get area_scratch_key in
          let xs = ensure_scratch sc.px total_n in
          if total_n <= 65_536 && xs != sc.px then sc.px <- xs;
          let ys = ensure_scratch sc.lats total_n in
          if total_n <= 65_536 && ys != sc.lats then sc.lats <- ys;
          let pos = ref 0 in
          for k = 0 to ng - 1 do
            let idx = Array.unsafe_get order k in
            let rev = Slice.Bool.get revs idx in
            let a = Slice.Int_list.row_start lv idx
            and b = Slice.Int_list.row_end lv idx in
            let la = Slice.Int_list.row_start tv idx in
            let len = b - a in
            if len = 0 then invalid_arg "Line_merge.concat: empty member";
            let first_x, first_y =
              if rev then
                ( Slice.Int_list.elem lv (b - 1),
                  Slice.Int_list.elem tv (la + len - 1) )
              else (Slice.Int_list.elem lv a, Slice.Int_list.elem tv la)
            in
            let start_j =
              if k = 0 then 0
              else begin
                let p = !pos - 1 in
                if
                  Array.unsafe_get xs p <> first_x
                  || Array.unsafe_get ys p <> first_y
                then invalid_arg "Line_merge.concat: members do not meet";
                1
              end
            in
            let p = ref !pos in
            if rev then
              for j = len - 1 - start_j downto 0 do
                Array.unsafe_set xs !p (Slice.Int_list.elem lv (a + j));
                Array.unsafe_set ys !p (Slice.Int_list.elem tv (la + j));
                incr p
              done
            else
              for j = start_j to len - 1 do
                Array.unsafe_set xs !p (Slice.Int_list.elem lv (a + j));
                Array.unsafe_set ys !p (Slice.Int_list.elem tv (la + j));
                incr p
              done;
            pos := !p
          done;
          Record.set_int_subarray o Concat.lons xs 0 total_n;
          Record.set_int_subarray o Concat.lats ys 0 total_n
        end)
  in
  let cls = col ~ty:Type.int "label_cls"
  and text = col ~ty:Type.string "label_text" in
  let joined =
    Q.scan ways
    |> Q.join ~on:[ (Way.osm_id, L.way) ] (Q.scan places)
    |> Q.group_by [ L.chain ]
         [
           concat_udf;
           Agg.first Way.cls |> as_ "label_cls";
           Agg.first Way.text |> as_ "label_text";
         ]
    |> emit_line_label ~id_col:L.chain ~cls_col:cls ~text_col:text
         ~lons_col:Concat.lons ~lats_col:Concat.lats
  in
  Q.union [ singletons; joined ] |> finish

let housenumber_cls = Label_style.index "housenumber"
let motorway_junction_cls = Label_style.index "motorway_junction"

(* Dense 4-bit slot (1..15; 0 = none) for every distinct [Label_style.area_class]. *)
let area_label_slot_of_style, area_label_cls_of_slot =
  let slots = Array.make Style.count 0 in
  let rev = Array.make 16 (-1) in
  let next = ref 1 in
  for sc = 0 to Style.count - 1 do
    match Label_style.area_class sc with
    | None -> ()
    | Some lc ->
        let found = ref 0 in
        for k = 1 to !next - 1 do
          if rev.(k) = lc then found := k
        done;
        let s =
          if !found > 0 then !found
          else begin
            if !next >= 16 then
              failwith "Labels: too many area label classes for 4-bit meta slot";
            let k = !next in
            rev.(k) <- lc;
            incr next;
            k
          end
        in
        slots.(sc) <- s
  done;
  (slots, rev)

let label_meta_hn = 0x10
let label_meta_maybe_poi = 0x20

(* Fused area-label + polygon-housenumber pass directly over [t.polygons]:
   combines the cached classification and flag byte arrays into one transient
   [uint8] filter column so [geometry/polygons] is scanned once instead of
   twice, with zero intermediate materialization and selection pushdown before
   decoding geometry/tag lists. *)
let polygon_labels_direct (t : Build.tables) cls_ba flg_ba =
  let hn_c = Label_style.classes.(housenumber_cls) in
  let n = Table.length t.polygons in
  let meta_ba = Engine_buffer.create Engine_buffer.uint8 n in
  let module A = Bigarray.Array1 in
  let fill_range lo hi =
    for i = lo to hi - 1 do
      let cb = A.unsafe_get cls_ba i and fb = A.unsafe_get flg_ba i in
      let slot =
        if cb land Build.poly_flag_area_label = 0 then 0
        else
          let sc = Build.poly_decode_style cb in
          if sc < 0 then 0 else Array.unsafe_get area_label_slot_of_style sc
      in
      let m =
        slot
        lor (if fb land Build.poly_flag_hn_unnamed <> 0 then label_meta_hn
             else 0)
        lor
        if slot <> 0 && fb land Build.poly_flag_maybe_poi <> 0 then
          label_meta_maybe_poi
        else 0
      in
      A.unsafe_set meta_ba i m
    done
  in
  let chunk = 262_144 in
  if n >= chunk && Engine_pool.Pool.parallel () then begin
    let chunks = (n + chunk - 1) / chunk in
    Engine_pool.Pool.iter ~n:chunks (fun c ->
        let lo = c * chunk in
        fill_range lo (min n (lo + chunk)))
  end
  else fill_range 0 n;
  let poly_tbl, meta_col =
    Table.with_int8_column t.polygons ~name:"label_meta" meta_ba ~decode:Fun.id
      ~keep:(fun m -> m land 0x1f <> 0)
      ()
  in
  let q =
    Q.scan poly_tbl
    |> Q.flat_map_batch ~at_most_one:true "poly_label" Label.def
         [
           meta_col;
           P.osm_type;
           P.osm_id;
           P.lons;
           P.lats;
           P.rings;
           P.polygons;
           P.tag_keys;
           P.tag_values;
         ] (fun b out ->
           let meta_v = Slice.Int.of_slice (Batch.column b meta_col) in
           let osm_type_c =
             Slice.String_codes.of_slice (Batch.column b P.osm_type)
           and osm_id_v = Slice.Int.of_slice (Batch.column b P.osm_id) in
           let v_rel = Slice.String_codes.find_code osm_type_c "relation" in
           let lons_v = Slice.Int_list.of_slice (Batch.column b P.lons)
           and lats_v = Slice.Int_list.of_slice (Batch.column b P.lats)
           and rings_v = Slice.Int_list.of_slice (Batch.column b P.rings)
           and polygons_v =
             Slice.Int_list.of_slice (Batch.column b P.polygons)
           in
           let keys_c = Batch.column b P.tag_keys
           and vals_c = Batch.column b P.tag_values in
           let kc = Slice.String_list_codes.of_slice keys_c
           and vc = Slice.String_list_codes.of_slice vals_c in
           let poi_classify =
             Poi_style.compile_classifier ~keys:kc ~values:vc
           in
           let text_of =
             Label_style.compile_text ~lang:None ~keys:kc ~values:vc
           in
           fun row ->
             let m = Slice.Int.get meta_v row in
             let slot = m land 0x0f in
             if slot <> 0 then begin
               let acls = Array.unsafe_get area_label_cls_of_slot slot in
               match text_of ~cls:acls row with
               | None -> ()
               | Some _
                 when is_poi_area
                        ~maybe_poi:(fun _ -> m land label_meta_maybe_poi <> 0)
                        ~poi_classify ~cls:acls row ->
                   ()
               | Some text -> (
                   match
                     area_anchor_views lons_v lats_v rings_v polygons_v row
                   with
                   | None -> ()
                   | Some (x, y, area_m2) ->
                       let osm_type =
                         if
                           v_rel >= 0
                           && Slice.String_codes.code osm_type_c row = v_rel
                         then 2
                         else 1
                       in
                       emit_point out ~cls:acls
                         ~priority:(Label_style.size_priority ~cls:acls area_m2)
                         ~min_zoom:
                           (Label_style.area_min_zoom ~cls:acls ~area_m2)
                         ~max_zoom:infinity ~text ~osm_type
                         ~osm_id:(Slice.Int.get osm_id_v row)
                         ~lon:x ~lat:y)
             end
             else if m land label_meta_hn <> 0 then
               match text_of ~cls:housenumber_cls row with
               | None -> ()
               | Some text -> (
                   match
                     area_anchor_views lons_v lats_v rings_v polygons_v row
                   with
                   | None -> ()
                   | Some (x, y, _) ->
                       let osm_type =
                         if
                           v_rel >= 0
                           && Slice.String_codes.code osm_type_c row = v_rel
                         then 2
                         else 1
                       in
                       emit_point out ~cls:housenumber_cls ~priority:hn_c.base
                         ~min_zoom:hn_c.min_zoom ~max_zoom:hn_c.max_zoom ~text
                         ~osm_type
                         ~osm_id:(Slice.Int.get osm_id_v row)
                         ~lon:x ~lat:y))
    |> finish
  in
  (q, meta_ba)

let fixed_point_labels ?(include_polys = true) (t : Build.tables) =
  let hn_c = Label_style.classes.(housenumber_cls) in
  let mj_c = Label_style.classes.(motorway_junction_cls) in
  let module Pt = F.Points in
  let pts =
    match Build.point_flags t.points with
    | Some flags ->
        fst
          (Table.with_int8_column t.points ~name:"pt_flg" flags ~decode:Fun.id
             ~keep:(fun f -> f land Build.point_flag_fixed <> 0)
             ())
    | None -> t.points
  in
  let nodes =
    Q.scan pts
    |> Q.flat_map_batch ~at_most_one:true "fixed_pt_label" Label.def
         [ Pt.osm_id; Pt.lon; Pt.lat; Pt.tag_keys; Pt.tag_values ] (fun b out ->
           let osm_id_v = Slice.Int.of_slice (Batch.column b Pt.osm_id)
           and lon_v = Slice.Int.of_slice (Batch.column b Pt.lon)
           and lat_v = Slice.Int.of_slice (Batch.column b Pt.lat) in
           let kc =
             Slice.String_list_codes.of_slice (Batch.column b Pt.tag_keys)
           and vc =
             Slice.String_list_codes.of_slice (Batch.column b Pt.tag_values)
           in
           let k_hn = Slice.String_list_codes.find_code kc "addr:housenumber" in
           let k_hw = Slice.String_list_codes.find_code kc "highway" in
           let k_name = Slice.String_list_codes.find_code kc "name" in
           let v_mj =
             Slice.String_list_codes.find_code vc "motorway_junction"
           in
           let text_of =
             Label_style.compile_text ~lang:None ~keys:kc ~values:vc
           in
           fun row ->
             let k0 = Slice.String_list_codes.row_start kc row
             and k1 = Slice.String_list_codes.row_end kc row in
             let v0 = Slice.String_list_codes.row_start vc row in
             let is_mj = ref false
             and has_hn = ref false
             and has_name = ref false in
             if k_hn >= 0 || (k_hw >= 0 && v_mj >= 0) then
               for j = k0 to k1 - 1 do
                 let k = Slice.String_list_codes.code kc j in
                 if
                   k = k_hw && v_mj >= 0
                   && Slice.String_list_codes.code vc (v0 + (j - k0)) = v_mj
                 then is_mj := true
                 else if k = k_hn then has_hn := true
                 else if k = k_name then has_name := true
               done;
             let emit_pt cls (c : Label_style.t) =
               match text_of ~cls row with
               | None -> ()
               | Some text ->
                   emit_point out ~cls ~priority:c.base ~min_zoom:c.min_zoom
                     ~max_zoom:c.max_zoom ~text ~osm_type:0
                     ~osm_id:(Slice.Int.get osm_id_v row)
                     ~lon:(Slice.Int.get lon_v row)
                     ~lat:(Slice.Int.get lat_v row)
             in
             (* No house number on a named node (a shop, ...), as on a named
                polygon below. *)
             if !is_mj then emit_pt motorway_junction_cls mj_c
             else if !has_hn && not !has_name then emit_pt housenumber_cls hn_c)
    |> finish
  in
  let polys =
    let emit_hn_poly ?(skip_name_check = false) src =
      src
      |> Q.flat_map_batch ~at_most_one:true "hn_poly" Label.def
           [
             P.osm_type;
             P.osm_id;
             P.lons;
             P.lats;
             P.rings;
             P.polygons;
             P.tag_keys;
             P.tag_values;
           ] (fun b out ->
             let osm_type_sc =
               Slice.String_codes.of_slice (Batch.column b P.osm_type)
             in
             let rel_code =
               Slice.String_codes.find_code osm_type_sc "relation"
             in
             let osm_id_v = Slice.Int.of_slice (Batch.column b P.osm_id) in
             let lons_v = Slice.Int_list.of_slice (Batch.column b P.lons)
             and lats_v = Slice.Int_list.of_slice (Batch.column b P.lats)
             and rings_v = Slice.Int_list.of_slice (Batch.column b P.rings)
             and polygons_v =
               Slice.Int_list.of_slice (Batch.column b P.polygons)
             in
             let kc =
               Slice.String_list_codes.of_slice (Batch.column b P.tag_keys)
             and vc =
               Slice.String_list_codes.of_slice (Batch.column b P.tag_values)
             in
             let k_hn =
               Slice.String_list_codes.find_code kc "addr:housenumber"
             in
             let k_name =
               if skip_name_check then -1
               else Slice.String_list_codes.find_code kc "name"
             in
             let text_of =
               Label_style.compile_text ~lang:None ~keys:kc ~values:vc
             in
             fun row ->
               if k_hn >= 0 then
                 match text_of ~cls:housenumber_cls row with
                 | None -> ()
                 | Some text -> (
                     let no_name =
                       if skip_name_check || k_name < 0 then true
                       else
                         let k0 = Slice.String_list_codes.row_start kc row
                         and k1 = Slice.String_list_codes.row_end kc row in
                         let rec has_name j =
                           if j = k1 then false
                           else if Slice.String_list_codes.code kc j = k_name
                           then true
                           else has_name (j + 1)
                         in
                         not (has_name k0)
                     in
                     if no_name then
                       match
                         area_anchor_views lons_v lats_v rings_v polygons_v row
                       with
                       | None -> ()
                       | Some (x, y, _) ->
                           let osm_type =
                             if
                               rel_code >= 0
                               && Slice.String_codes.code osm_type_sc row
                                  = rel_code
                             then 2
                             else 1
                           in
                           emit_point out ~cls:housenumber_cls
                             ~priority:hn_c.base ~min_zoom:hn_c.min_zoom
                             ~max_zoom:hn_c.max_zoom ~text ~osm_type
                             ~osm_id:(Slice.Int.get osm_id_v row)
                             ~lon:x ~lat:y))
      |> finish
    in
    match Build.cached_polygon_flags t.polygons with
    | Some flags_ba ->
        let poly_tbl, _ =
          Table.with_int8_column t.polygons ~name:"hn_flag" flags_ba
            ~decode:(fun b -> b land Build.poly_flag_hn_unnamed)
            ~keep:(fun f -> f <> 0)
            ()
        in
        emit_hn_poly ~skip_name_check:true (Q.scan poly_tbl)
    | None -> emit_hn_poly (Q.scan t.polygons)
  in
  if include_polys then Q.union [ nodes; polys ] |> finish else nodes

(* ---- All of them ---- *)

let ways_path = "render/label_ways"
let chains_path = "render/label_chains"
let labels_path = "render/labels"
let labels_coarse_path = "render/labels_coarse"
let labels_main_path = "render/labels_main"
let labels_hn_path = "render/labels_hn"

type stats = {
  places : int;
  areas : int;
  ways : int;
  chains : int;
  lines : int;
  rows : int;
}

let line_merge_input ways =
  Q.scan ways
  |> Q.select
       [
         Way.osm_id;
         Way.cls;
         Way.bucket;
         Way.state;
         Way.lons;
         Way.lats;
         Way.first_node;
         Way.last_node;
         Way.complete;
       ]
  |> Q.bind Line_merge.Line.def

let build_sources db (t : Build.tables) =
  let named_ways = ref 0 in
  let ways_q = label_ways t |> Q.order_by [ Way.osm_id ] in
  let w_ways =
    Db.Writer.create ~sorted_by:[ Way.osm_id ] ~trusted_order:true db ways_path
      Way.def
  in
  let ways_ok = ref false in
  Fun.protect
    ~finally:(fun () -> if not !ways_ok then Db.Writer.abort w_ways)
    (fun () ->
      Q.iter_batches
        (fun b ->
          let n = Batch.length b in
          if n > 0 then begin
            let id_v = Slice.Int.of_slice (Batch.column b Way.osm_id) in
            let cnt = ref 0 in
            for i = 0 to n - 1 do
              if Slice.Int.get id_v i < ref_id_offset then incr cnt
            done;
            named_ways := !named_ways + !cnt;
            Db.Writer.add_batch w_ways b
          end)
        ways_q;
      Db.Writer.commit w_ways;
      ways_ok := true);
  let ways = Db.table db ways_path ~def:Way.def in
  let chain_count = ref 0 in
  let chains_q =
    Line_merge.places (line_merge_input ways)
    |> Q.order_by [ Line_merge.Place.way ]
  in
  let w_chains =
    Db.Writer.create ~sorted_by:[ Line_merge.Place.way ]
      ~unique:[ Line_merge.Place.way ] ~trusted_order:true db chains_path
      Line_merge.Place.def
  in
  let chains_ok = ref false in
  Fun.protect
    ~finally:(fun () -> if not !chains_ok then Db.Writer.abort w_chains)
    (fun () ->
      Q.iter_batches
        (fun b ->
          let n = Batch.length b in
          if n > 0 then begin
            let seq_v = Slice.Int.of_slice (Batch.column b Line_merge.Place.seq)
            and way_v =
              Slice.Int.of_slice (Batch.column b Line_merge.Place.way)
            in
            let cnt = ref 0 in
            for i = 0 to n - 1 do
              if
                Slice.Int.get seq_v i = 0
                && Slice.Int.get way_v i < ref_id_offset
              then incr cnt
            done;
            chain_count := !chain_count + !cnt;
            Db.Writer.add_batch w_chains b
          end)
        chains_q;
      Db.Writer.commit w_chains;
      chains_ok := true);
  let places_t = Db.table db chains_path ~def:Line_merge.Place.def in
  let p = places t and c = chains ways places_t in
  let poly_and_fixed, meta_ba_opt =
    match
      ( Build.cached_polygon_classes t.polygons,
        Build.cached_polygon_flags t.polygons )
    with
    | Some cls_ba, Some flg_ba ->
        let pq, meta_ba = polygon_labels_direct t cls_ba flg_ba in
        ([ pq; fixed_point_labels ~include_polys:false t ], Some meta_ba)
    | _ -> ([ areas t; fixed_point_labels ~include_polys:true t ], None)
  in
  let q = Q.union ([ p; c ] @ poly_and_fixed) |> Q.bind Label.def in
  (q, meta_ba_opt, !named_ways, !chain_count)

let count_kinds np na nl (b : Batch.t) =
  let cls_v = Slice.Int.of_slice (Batch.column b Label.cls) in
  let p = ref 0 and a = ref 0 and l = ref 0 in
  for i = 0 to Batch.length b - 1 do
    match Label_style.classes.(Slice.Int.get cls_v i).kind with
    | Place -> incr p
    | Area -> incr a
    | Road | Waterway -> incr l
  done;
  np := !np + !p;
  na := !na + !a;
  nl := !nl + !l

let materialize ?(sort = true) ?(keep_cache = false) db (t : Build.tables) =
  let q, meta_ba_opt, named_ways, chain_count = build_sources db t in
  let q =
    if sort then Q.order_by [ Label.hilbert; Label.osm_type; Label.osm_id ] q
    else q
  in
  let np = ref 0 and na = ref 0 and nl = ref 0 in
  let sorted_by : Exprs.t option =
    if sort then Some [ Label.hilbert; Label.osm_type; Label.osm_id ] else None
  in
  let w =
    Db.Writer.create ?sorted_by ~trusted_order:sort db labels_path Label.def
  in
  let ok = ref false in
  Fun.protect
    ~finally:(fun () ->
      if not !ok then Db.Writer.abort w;
      Option.iter (fun ba -> ignore (Engine_buffer.try_destroy ba)) meta_ba_opt)
    (fun () ->
      Q.iter_batches
        (fun b ->
          if Batch.length b > 0 then begin
            count_kinds np na nl b;
            Db.Writer.add_batch w b
          end)
        q;
      Db.Writer.commit w;
      ok := true);
  if not keep_cache then Build.clear_polygon_classes ();
  let table = Db.table db labels_path ~def:Label.def in
  ( table,
    {
      places = !np;
      areas = !na;
      ways = named_ways;
      chains = chain_count;
      lines = !nl;
      rows = Table.length table;
    } )

let materialize_split ?(keep_cache = false) ~coarse_max_zoom db
    (t : Build.tables) =
  let q, meta_ba_opt, named_ways, chain_count = build_sources db t in
  let np = ref 0 and na = ref 0 and nl = ref 0 in
  let w_coarse = Db.Writer.create db labels_coarse_path Label.def in
  let w_main = Db.Writer.create db labels_main_path Label.def in
  let w_hn = Db.Writer.create db labels_hn_path Label.def in
  let ok = ref false in
  Fun.protect
    ~finally:(fun () ->
      if not !ok then begin
        Db.Writer.abort w_coarse;
        Db.Writer.abort w_main;
        Db.Writer.abort w_hn
      end;
      Option.iter (fun ba -> ignore (Engine_buffer.try_destroy ba)) meta_ba_opt)
    (fun () ->
      let idx_c = ref (Array.make 4096 0)
      and idx_m = ref (Array.make 4096 0)
      and idx_h = ref (Array.make 4096 0) in
      let ensure r n =
        if Array.length !r < n then
          r := Array.make (max n (2 * Array.length !r)) 0;
        !r
      in
      Q.iter_batches
        (fun b ->
          let n = Batch.length b in
          if n > 0 then begin
            let cls_v = Slice.Int.of_slice (Batch.column b Label.cls) in
            let mz_v = Slice.Float.of_slice (Batch.column b Label.min_zoom) in
            let ac = ensure idx_c n
            and am = ensure idx_m n
            and ah = ensure idx_h n in
            let nc = ref 0 and nm = ref 0 and nh = ref 0 in
            let p = ref 0 and a = ref 0 and l = ref 0 in
            for i = 0 to n - 1 do
              let cls = Slice.Int.get cls_v i in
              (match Label_style.classes.(cls).kind with
              | Place -> incr p
              | Area -> incr a
              | Road | Waterway -> incr l);
              if cls = housenumber_cls then begin
                Array.unsafe_set ah !nh i;
                incr nh
              end
              else begin
                Array.unsafe_set am !nm i;
                incr nm;
                if Slice.Float.get mz_v i <. coarse_max_zoom then begin
                  Array.unsafe_set ac !nc i;
                  incr nc
                end
              end
            done;
            np := !np + !p;
            na := !na + !a;
            nl := !nl + !l;
            let nc = !nc and nm = !nm and nh = !nh in
            if nh = n then Db.Writer.add_batch w_hn b
            else begin
              if nm = n then Db.Writer.add_batch w_main b
              else if nm > 0 then
                Db.Writer.add_batch_rows w_main b (Array.sub am 0 nm);
              if nc = n then Db.Writer.add_batch w_coarse b
              else if nc > 0 then
                Db.Writer.add_batch_rows w_coarse b (Array.sub ac 0 nc);
              if nh > 0 then Db.Writer.add_batch_rows w_hn b (Array.sub ah 0 nh)
            end
          end)
        q;
      Db.Writer.commit w_coarse;
      Db.Writer.commit w_main;
      Db.Writer.commit w_hn;
      ok := true);
  if not keep_cache then Build.clear_polygon_classes ();
  let t_coarse = Db.table db labels_coarse_path ~def:Label.def
  and t_main = Db.table db labels_main_path ~def:Label.def
  and t_hn = Db.table db labels_hn_path ~def:Label.def in
  ( (t_coarse, t_main, t_hn),
    {
      places = !np;
      areas = !na;
      ways = named_ways;
      chains = chain_count;
      lines = !nl;
      rows = Table.length t_main + Table.length t_hn;
    } )

(* ---- Per tier: render/labels<k> ---- *)

(* The stored tier table. *)
module Tier = struct
  let def = Table.define "render_labels_tier"
  let cls = Table.int def "cls"
  let priority = Table.int def "priority"
  let min_zoom = Table.float def "min_zoom"
  let max_zoom = Table.float def "max_zoom"
  let text = Table.string def "text"
  let osm_type = Table.int def "osm_type"
  let osm_id = Table.int def "osm_id"
  let piece = Table.int def "piece"
  let lons = Table.list def Type.int "lons"
  let lats = Table.list def Type.int "lats"
  let hilbert = Table.int def "hilbert"
end

module Tier_label = struct
  let def = Table.define "render_tier_label"
  let lons = Table.list def Type.int "lons"
  let lats = Table.list def Type.int "lats"
  let hilbert = Table.int def "hilbert"
end

(* The zooms a tier is drawn at, with the loader's hysteresis (0.3 levels) and a margin. *)
let margin = 0.5

let in_tier (tr : Tiers.tier) ~min_zoom ~max_zoom =
  min_zoom <. tr.max_zoom +. margin && max_zoom >. tr.min_zoom -. margin

let utf8_length s =
  let len = String.length s in
  let n = ref 0 in
  for i = 0 to len - 1 do
    if Char.code (String.unsafe_get s i) land 0xc0 <> 0x80 then incr n
  done;
  !n

let cut_cum_key = Domain.DLS.new_key (fun () -> ref (Array.make 64 0.))

(* A path cut into [n] pieces of equal length, at interpolated points (shared by the
   pieces they separate). *)
let cut px py n =
  if n <= 1 then [ (px, py) ]
  else begin
    let m = Array.length px in
    let cum =
      if m <= 65_536 then begin
        let r = Domain.DLS.get cut_cum_key in
        let cur = !r in
        if Array.length cur >= m then cur
        else begin
          let next = Array.make (max m (2 * Array.length cur)) 0. in
          r := next;
          next
        end
      end
      else Array.make m 0.
    in
    Array.unsafe_set cum 0 0.;
    for i = 1 to m - 1 do
      Array.unsafe_set cum i
        (Array.unsafe_get cum (i - 1)
        +. Float.hypot
             (float (Array.unsafe_get px i - Array.unsafe_get px (i - 1)))
             (float (Array.unsafe_get py i - Array.unsafe_get py (i - 1))))
    done;
    let total = Array.unsafe_get cum (m - 1) in
    let cur_i = ref 1 in
    let point d =
      while !cur_i < m - 1 && Array.unsafe_get cum !cur_i <. d do
        incr cur_i
      done;
      let i = !cur_i in
      let prev_c = Array.unsafe_get cum (i - 1) in
      let seg = Array.unsafe_get cum i -. prev_c in
      let t = if seg >. 0. then (d -. prev_c) /. seg else 0. in
      let lerp a b = a + int_of_float (Float.round (t *. float (b - a))) in
      ( lerp (Array.unsafe_get px (i - 1)) (Array.unsafe_get px i),
        lerp (Array.unsafe_get py (i - 1)) (Array.unsafe_get py i),
        i )
    in
    let pieces = ref [] in
    let sx = ref px.(0) and sy = ref py.(0) and from = ref 1 in
    let fn = float n in
    for k = 1 to n do
      let ex, ey, next =
        if k = n then (px.(m - 1), py.(m - 1), m)
        else point (total *. float k /. fn)
      in
      let v_end = min m next in
      let cap = max 2 (v_end - !from + 2) in
      let xs = Array.make cap 0 and ys = Array.make cap 0 in
      let lx = ref !sx and ly = ref !sy in
      Array.unsafe_set xs 0 !lx;
      Array.unsafe_set ys 0 !ly;
      let w = ref 1 in
      for v = !from to v_end - 1 do
        let vx = Array.unsafe_get px v and vy = Array.unsafe_get py v in
        if vx <> !lx || vy <> !ly then begin
          let pos = !w in
          Array.unsafe_set xs pos vx;
          Array.unsafe_set ys pos vy;
          w := pos + 1;
          lx := vx;
          ly := vy
        end
      done;
      if ex <> !lx || ey <> !ly then begin
        let pos = !w in
        Array.unsafe_set xs pos ex;
        Array.unsafe_set ys pos ey;
        w := pos + 1
      end;
      let len = !w in
      if len >= 2 then
        pieces :=
          (if len = cap then (xs, ys)
           else (Array.sub xs 0 len, Array.sub ys 0 len))
          :: !pieces;
      sx := ex;
      sy := ey;
      from := next
    done;
    List.rev !pieces
  end

(* The placement of a label class: the classes of {!Label_style}, then those of the
   points of interest ({!Poi_style}: points). *)
let is_poi cls = cls >= Label_style.count

let placement cls : Map_labels.placement =
  if is_poi cls then Point else Label_style.classes.(cls).style.placement

(* The pieces of one label in a tier: a point label as it is; a line label simplified (1
   pixel at the tier's detail zoom; not at all in a tier whose geometry is exact: it is
   drawn far beyond its detail zoom, where the text would leave its road), dropped when
   shorter than a guess of its text at the most detailed zoom the tier is drawn at, and
   cut into pieces of at most 1024 pixels at the detail zoom. *)
let tier_pieces_line_n (tr : Tiers.tier) ~cls ~text px_in lats_in n_in =
  let c = Label_style.classes.(cls) in
  let py_in = project_y_scratch lats_in n_in in
  let tolerance =
    if tr.tolerance_px =. 0. then 0. else pixel_m tr.detail_zoom /. unit_m
  in
  let kept =
    Spatial_geom.Simplify.line_arrays ~tolerance px_in py_in ~off:0 ~len:n_in
  in
  let nk = Array.length kept in
  if nk < 2 then []
  else begin
    let total_len = ref 0. in
    let prev = ref (Array.unsafe_get kept 0) in
    for j = 1 to nk - 1 do
      let cur = Array.unsafe_get kept j in
      total_len :=
        !total_len
        +. Float.hypot
             (float (Array.unsafe_get px_in cur - Array.unsafe_get px_in !prev))
             (float (Array.unsafe_get py_in cur - Array.unsafe_get py_in !prev));
      prev := cur
    done;
    let len_m = !total_len *. unit_m in
    let zmax = Float.min 19. (tr.max_zoom +. margin) in
    let text_px =
      if Option.is_some (Route_sign.kind c.style.name) then
        Route_sign.least_width c.style text
      else (0.55 *. c.style.size_px *. float (utf8_length text)) +. 8.
    in
    if len_m /. pixel_m zmax <. text_px then []
    else begin
      let px = Array.make nk 0 and py = Array.make nk 0 in
      for j = 0 to nk - 1 do
        let idx = Array.unsafe_get kept j in
        Array.unsafe_set px j (Array.unsafe_get px_in idx);
        Array.unsafe_set py j (Array.unsafe_get py_in idx)
      done;
      let piece_m = 1024. *. pixel_m tr.detail_zoom in
      let n = max 1 (int_of_float (Float.ceil (len_m /. piece_m))) in
      let unproj_piece (xs, ys) =
        rust_unproj_y_tagged ys ys;
        (xs, ys)
      in
      if n <= 1 then [ unproj_piece (px, py) ]
      else List.map unproj_piece (cut px py n)
    end
  end

let tier_pieces (tr : Tiers.tier) ~cls ~text lons lats =
  match placement cls with
  | Point -> [ (lons, lats) ]
  | Line -> tier_pieces_line_n tr ~cls ~text lons lats (Array.length lons)

(* About the width of the text of a shield, or of the signs of a route, CSS pixels. *)
let shield_text_px (s : Map_labels.style) text =
  if Option.is_some (Route_sign.kind s.name) then Route_sign.guess_width s text
  else 0.65 *. s.size_px *. float (utf8_length text)

(* The reach of a label beyond its points, Mercator metres on each axis: half its text
   (a guess from its length, wider than the canvas's measure for Latin text) and its
   halo and padding, at the most zoomed-out zoom the tier draws it at. A label chunk's
   box in the manifest is grown by the reach of its labels, so that a client fetching
   the label chunks that meet its view gets the labels whose text reaches into it. *)
let reach (tr : Tiers.tier) ~cls ~min_zoom ~text =
  if is_poi cls then begin
    let z = Float.max min_zoom (tr.min_zoom -. margin) in
    let p = pixel_m (Float.max 0. z) in
    let rx, ry = Poi_style.reach_px ~cat:(cls - Label_style.count) ~text in
    (rx *. p, ry *. p)
  end
  else
    let c = Label_style.classes.(cls) in
    let s = c.style in
    let z = Float.max min_zoom (tr.min_zoom -. margin) in
    let p = pixel_m (Float.max 0. z) in
    let h =
      (s.size_px *. 0.75) +. s.halo_px +. s.padding_px +. 1.
      +. Float.abs s.offset_px
    in
    match s.placement with
    | Point ->
        let n = float (utf8_length text) in
        let rx =
          ((0.62 *. s.size_px *. n /. 2.)
          +. (s.tracking_px *. n /. 2.)
          +. s.halo_px +. s.padding_px +. 2.)
          *. p
        in
        let ry =
          (if s.wrap_chars > 0 then
             s.size_px
             *. (0.75
                +. float (Label_place.max_lines - 1)
                   *. Label_place.line_em /. 2.)
             +. s.halo_px +. s.padding_px +. 1.
           else h)
          *. p
        in
        (rx, ry)
    | Line -> (
        match s.shield with
        | Some sh ->
            let rx =
              ((shield_text_px s text /. 2.)
              +. sh.pad_x +. sh.border_px +. s.padding_px +. 2.)
              *. p
            and ry =
              ((s.size_px *. 0.7) +. sh.pad_y +. sh.border_px +. s.padding_px
             +. 1.)
              *. p
            in
            (rx, ry)
        | None -> (h *. p, h *. p))

let compile_reach_into (tr : Tiers.tier) =
  let n_label = Label_style.count in
  let n_total = n_label + Poi_style.count in
  let floor_z = tr.min_zoom -. margin in
  let default_z = Array.make n_total 0. in
  let default_p = Array.make n_total 0. in
  for c = 0 to n_label - 1 do
    let z = Float.max 0. (Float.max Label_style.classes.(c).min_zoom floor_z) in
    default_z.(c) <- z;
    default_p.(c) <- pixel_m z
  done;
  for cat = 0 to Poi_style.count - 1 do
    let z =
      Float.max 0.
        (Float.max
           (Poi_style.group_zoom Poi_style.categories.(cat).group)
           floor_z)
    in
    let c = n_label + cat in
    default_z.(c) <- z;
    default_p.(c) <- pixel_m z
  done;
  fun ~cls ~min_zoom ~text ~lx0 ~ly0 ~lx1 ~ly1 bx0s by0s bx1s by1s k ->
    let z = Float.max 0. (Float.max min_zoom floor_z) in
    let p =
      if
        cls >= 0 && cls < n_total
        && Float.equal z (Array.unsafe_get default_z cls)
      then Array.unsafe_get default_p cls
      else pixel_m z
    in
    let rx, ry =
      if is_poi cls then
        let rx_px, ry_px = Poi_style.reach_px ~cat:(cls - n_label) ~text in
        (rx_px *. p, ry_px *. p)
      else
        let c = Array.unsafe_get Label_style.classes cls in
        let s = c.style in
        let h =
          (s.size_px *. 0.75) +. s.halo_px +. s.padding_px +. 1.
          +. Float.abs s.offset_px
        in
        match s.placement with
        | Point ->
            let n = float (utf8_length text) in
            let rx =
              ((0.62 *. s.size_px *. n /. 2.)
              +. (s.tracking_px *. n /. 2.)
              +. s.halo_px +. s.padding_px +. 2.)
              *. p
            in
            let ry =
              (if s.wrap_chars > 0 then
                 s.size_px
                 *. (0.75
                    +. float (Label_place.max_lines - 1)
                       *. Label_place.line_em /. 2.)
                 +. s.halo_px +. s.padding_px +. 1.
               else h)
              *. p
            in
            (rx, ry)
        | Line -> (
            match s.shield with
            | Some sh ->
                let rx =
                  ((shield_text_px s text /. 2.)
                  +. sh.pad_x +. sh.border_px +. s.padding_px +. 2.)
                  *. p
                and ry =
                  ((s.size_px *. 0.7) +. sh.pad_y +. sh.border_px
                 +. s.padding_px +. 1.)
                  *. p
                in
                (rx, ry)
            | None -> (h *. p, h *. p))
    in
    Array.unsafe_set bx0s k (lx0 -. rx);
    Array.unsafe_set by0s k (ly0 -. ry);
    Array.unsafe_set bx1s k (lx1 +. rx);
    Array.unsafe_set by1s k (ly1 +. ry)

let tier_path index = Printf.sprintf "render/labels%d" index

let query_tables ?where ?(also = []) ?(early = []) tables (tr : Tiers.tier) =
  let hi = tr.max_zoom +. margin in
  let lo = tr.min_zoom -. margin in
  let in_tier q =
    q |> Q.filter E.(Label.min_zoom < float hi && Label.max_zoom > float lo)
  in
  let main_qs = List.map (fun t -> in_tier (Q.scan t)) tables in
  let also_qs =
    List.map (fun (t, keep) -> Q.scan t |> Q.filter keep |> in_tier) also
  in
  let early_qs = List.map (fun (t, keep) -> Q.scan t |> Q.filter keep) early in
  let q =
    match main_qs @ also_qs @ early_qs with
    | [ single ] -> single
    | qs -> Q.union qs |> Q.bind Label.def
  in
  let q = match where with Some w -> Q.filter w q | None -> q in
  (* With rows of other tables, the class too: a point of interest and a house number of
     one element (an unnamed one: Labels.fixed_point_labels) are in one order. *)
  let order : Exprs.t =
    match also with
    | [] -> [ Tier.hilbert; Tier.osm_type; Tier.osm_id; Tier.piece ]
    | _ -> [ Tier.hilbert; Tier.osm_type; Tier.osm_id; Tier.piece; Tier.cls ]
  in
  q
  |> Q.flat_map_batch ~ordinal:"piece" "label_pieces" Tier_label.def
       [ Label.cls; Label.text; Label.lons; Label.lats ] (fun b out ->
         let cls_v = Slice.Int.of_slice (Batch.column b Label.cls) in
         let text_c = Batch.column b Label.text in
         let lons_c = Batch.column b Label.lons in
         let lats_c = Batch.column b Label.lats in
         let lons_v = Slice.Int_list.of_slice lons_c
         and lats_v = Slice.Int_list.of_slice lats_c in
         fun row ->
           let cls = Slice.Int.get cls_v row in
           (* The key of the label chunks' order: the tier tables' (Tiers.box_key, a
                Hilbert curve in Web Mercator), of the box of the label's points. *)
           match placement cls with
           | Point ->
               let a = Slice.Int_list.row_start lons_v row
               and e = Slice.Int_list.row_end lons_v row in
               let key =
                 if e - a = 1 then
                   let x = Slice.Int_list.elem lons_v a
                   and y =
                     Slice.Int_list.elem lats_v
                       (Slice.Int_list.row_start lats_v row)
                   in
                   Tiers.box_key x y x y
                 else
                   let x0, y0, x1, y1 = bounds_slice lons_v lats_v row in
                   Tiers.box_key x0 y0 x1 y1
               in
               let o = Rows.record out in
               Record.copy_from o Tier_label.lons lons_c row;
               Record.copy_from o Tier_label.lats lats_c row;
               Record.set_int o Tier_label.hilbert key;
               Rows.commit out
           | Line ->
               let sc = Domain.DLS.get area_scratch_key in
               let px_in, n_in = copy_int_list_into lons_v row sc.px in
               if n_in <= 65_536 && px_in != sc.px then sc.px <- px_in;
               let lats_in, _ = copy_int_list_into lats_v row sc.lats in
               if n_in <= 65_536 && lats_in != sc.lats then sc.lats <- lats_in;
               List.iter
                 (fun (xs, ys) ->
                   let x0, y0, x1, y1 = bounds xs ys in
                   let o = Rows.record out in
                   Record.set_int_array o Tier_label.lons xs;
                   Record.set_int_array o Tier_label.lats ys;
                   Record.set_int o Tier_label.hilbert
                     (Tiers.box_key x0 y0 x1 y1);
                   Rows.commit out)
                 (tier_pieces_line_n tr ~cls ~text:(Slice.get text_c row) px_in
                    lats_in n_in))
  |> Q.select
       [
         Label.cls;
         Label.priority;
         Label.min_zoom;
         Label.max_zoom;
         Label.text;
         Label.osm_type;
         Label.osm_id;
         col ~ty:Type.int "piece";
         Tier_label.lons;
         Tier_label.lats;
         Tier_label.hilbert;
       ]
  |> Q.bind Tier.def |> Q.order_by order

let query ?where ?also ?early labels tr =
  query_tables ?where ?also ?early [ labels ] tr

let build ?path ?where ?(also = []) ?early db labels ~index (tr : Tiers.tier) =
  let path = Option.value path ~default:(tier_path index) in
  Db.materialize db path (query ?where ~also ?early labels tr);
  Db.table db path ~def:Tier.def
