open Engine
open Spatial_geom
module F = Feature_tables
module CT = F.Coastlines
module SC = F.Sea_cells
module SA = F.Sea_assembly
module CL = Coastline

module Int_tbl = Hashtbl.Make (struct
  type t = int

  let equal (a : int) (b : int) = a = b
  let hash (x : int) = x * 2685821657736338717 land max_int
end)

let[@inline always] pack_ij i j = (j lsl 32) lor (i land 0xffffffff)
let default_cell = 500_000

let extract_of_header ~left ~bottom ~right ~top =
  let down v = if v >= 0 then v / 100 else -((-v + 99) / 100) in
  let up v = -down (-v) in
  { Clip.xmin = down left; ymin = down bottom; xmax = up right; ymax = up top }

let extract_of_db db =
  Option.bind (Osm_base.header db) (fun (h : Osm_pbf.Header.t) ->
      Option.map
        (fun (b : Osm_pbf.Header.bbox) ->
          extract_of_header ~left:b.left ~bottom:b.bottom ~right:b.right
            ~top:b.top)
        h.bbox)

let background_name = function
  | CL.Walk -> "walk"
  | Sea -> "sea"
  | Land -> "land"

let max_messages = 1000
let message d = Format.asprintf "%a" CL.pp_diagnostic d

(* ---- The global step ---- *)

type ends = {
  extract : Clip.rect option;
  grid : CL.grid option;  (** [None] without a valid rectangle. *)
  coastline_ways : int;
  complete : bool;
  chain_ends : CL.ends option;
  extensions : CL.way list;
  extension_diagnostics : CL.diagnostic list;
}

let way_of_slices ~ids ~firsts ~lasts ~lons ~lats k =
  {
    CL.id = Slice.Int.get ids k;
    first_node = Slice.Int.get firsts k;
    last_node = Slice.Int.get lasts k;
    coords =
      Geom.Coords.of_arrays
        (Slice.get_int_array lons k)
        (Slice.get_int_array lats k);
  }

let summary_scratch_key =
  Domain.DLS.new_key (fun () ->
      (ref (Array.make 256 0), ref (Array.make 256 0)))

let summaries_of_row r ~ids ~firsts ~lasts ~lons_v ~lats_v k =
  let id = Slice.Int.get ids k
  and first_node = Slice.Int.get firsts k
  and last_node = Slice.Int.get lasts k in
  let lo = Slice.Int_list.row_start lons_v k
  and hi = Slice.Int_list.row_end lons_v k
  and la_lo = Slice.Int_list.row_start lats_v k in
  let len = hi - lo in
  let xs_ref, ys_ref = Domain.DLS.get summary_scratch_key in
  if len > Array.length !xs_ref then begin
    let cap = max len (2 * Array.length !xs_ref) in
    xs_ref := Array.make cap 0;
    ys_ref := Array.make cap 0
  end;
  let xs = !xs_ref and ys = !ys_ref in
  let has_jump = ref false in
  for idx = 0 to len - 1 do
    let x = Slice.Int_list.elem lons_v (lo + idx)
    and y = Slice.Int_list.elem lats_v (la_lo + idx) in
    Array.unsafe_set xs idx x;
    Array.unsafe_set ys idx y;
    if idx > 0 && abs (x - Array.unsafe_get xs (idx - 1)) > 1_800_000_000 then
      has_jump := true
  done;
  if not !has_jump then
    [ CL.summary_arrays r ~id ~first_node ~last_node xs ys len ]
  else
    let w =
      {
        CL.id;
        first_node;
        last_node;
        coords = Geom.Coords.of_arrays (Array.sub xs 0 len) (Array.sub ys 0 len);
      }
    in
    List.map (CL.summary r) (CL.split_antimeridian w)

let ends ?extract ?(cell = default_cell) ~coastlines () =
  let scan () =
    Q.scan coastlines
    |> Q.select
         [
           CT.osm_id; CT.first_node; CT.last_node; CT.lons; CT.lats; CT.complete;
         ]
  in
  let scan_blocked () =
    Q.scan coastlines
    |> Q.select
         [
           CT.osm_id;
           CT.first_node;
           CT.last_node;
           CT.lons;
           CT.lats;
           CT.min_lon;
           CT.min_lat;
           CT.max_lon;
           CT.max_lat;
         ]
  in
  let valid_rect =
    match extract with
    | Some r when r.Clip.xmin < r.xmax && r.ymin < r.ymax -> Some r
    | _ -> None
  in
  let rows = ref 0 and complete = ref true and summary_chunks = ref [] in
  Q.iter_batches
    (fun b ->
      let nb = Batch.length b in
      if nb > 0 then begin
        rows := !rows + nb;
        let comp = Batch.column b CT.complete in
        let cv = Slice.Bool.of_slice comp in
        for k = 0 to nb - 1 do
          if !complete && (Slice.Bool.is_null cv k || not (Slice.Bool.get cv k))
          then complete := false
        done;
        match valid_rect with
        | None -> ()
        | Some r ->
            let ids = Slice.Int.of_slice (Batch.column b CT.osm_id)
            and firsts = Slice.Int.of_slice (Batch.column b CT.first_node)
            and lasts = Slice.Int.of_slice (Batch.column b CT.last_node)
            and lons_v = Slice.Int_list.of_slice (Batch.column b CT.lons)
            and lats_v = Slice.Int_list.of_slice (Batch.column b CT.lats) in
            let chunk =
              if Engine_pool.Pool.parallel () && nb >= 64 then begin
                let parts =
                  min (Engine_pool.Pool.domains ()) ((nb + 15) / 16)
                in
                let per = (nb + parts - 1) / parts in
                let part_lists = Array.make parts [] in
                Engine_pool.Pool.iter ~n:parts (fun p ->
                    let lo = p * per in
                    let hi = min nb (lo + per) in
                    let acc = ref [] in
                    for k = lo to hi - 1 do
                      acc :=
                        List.rev_append
                          (summaries_of_row r ~ids ~firsts ~lasts ~lons_v
                             ~lats_v k)
                          !acc
                    done;
                    Array.unsafe_set part_lists p (List.rev !acc));
                Array.of_list (List.concat (Array.to_list part_lists))
              end
              else
                let acc = ref [] in
                for k = 0 to nb - 1 do
                  acc :=
                    List.rev_append
                      (summaries_of_row r ~ids ~firsts ~lasts ~lons_v ~lats_v k)
                      !acc
                done;
                Array.of_list (List.rev !acc)
            in
            summary_chunks := chunk :: !summary_chunks
      end)
    (scan ());
  let none =
    {
      extract;
      grid = None;
      coastline_ways = !rows;
      complete = !complete;
      chain_ends = None;
      extensions = [];
      extension_diagnostics = [];
    }
  in
  match valid_rect with
  | Some r ->
      let summaries = Array.concat (List.rev !summary_chunks) in
      let e = CL.ends r summaries in
      let blocked = ref [] in
      if Array.length e.dangling > 0 then begin
        let blk = CL.make_blocker e in
        Q.iter_batches
          (fun b ->
            let nb = Batch.length b in
            if nb > 0 then begin
              let ids = Slice.Int.of_slice (Batch.column b CT.osm_id)
              and firsts = Slice.Int.of_slice (Batch.column b CT.first_node)
              and lasts = Slice.Int.of_slice (Batch.column b CT.last_node)
              and lons = Batch.column b CT.lons
              and lats = Batch.column b CT.lats
              and min_lon = Slice.Int.of_slice (Batch.column b CT.min_lon)
              and min_lat = Slice.Int.of_slice (Batch.column b CT.min_lat)
              and max_lon = Slice.Int.of_slice (Batch.column b CT.max_lon)
              and max_lat = Slice.Int.of_slice (Batch.column b CT.max_lat) in
              let check_row k acc =
                if
                  (not (Slice.Int.is_null min_lon k))
                  && CL.blocker_may_hit blk ~xmin:(Slice.Int.get min_lon k)
                       ~ymin:(Slice.Int.get min_lat k)
                       ~xmax:(Slice.Int.get max_lon k)
                       ~ymax:(Slice.Int.get max_lat k)
                then
                  let w = way_of_slices ~ids ~firsts ~lasts ~lons ~lats k in
                  List.fold_left
                    (fun acc sw ->
                      List.rev_append (CL.blocked_indexed blk sw) acc)
                    acc (CL.split_antimeridian w)
                else acc
              in
              if Engine_pool.Pool.parallel () && nb >= 64 then begin
                let parts =
                  min (Engine_pool.Pool.domains ()) ((nb + 15) / 16)
                in
                let per = (nb + parts - 1) / parts in
                let part_res = Array.make parts [] in
                Engine_pool.Pool.iter ~n:parts (fun p ->
                    let lo = p * per in
                    let hi = min nb (lo + per) in
                    let acc = ref [] in
                    for k = lo to hi - 1 do
                      acc := check_row k !acc
                    done;
                    Array.unsafe_set part_res p !acc);
                for p = 0 to parts - 1 do
                  blocked :=
                    List.rev_append
                      (List.rev (Array.unsafe_get part_res p))
                      !blocked
                done
              end
              else
                for k = 0 to nb - 1 do
                  blocked := check_row k !blocked
                done
            end)
          (scan_blocked ())
      end;
      let exts, xdiag = CL.extend e !blocked in
      {
        none with
        grid = Some (CL.grid r ~cell);
        chain_ends = Some e;
        extensions = List.mapi CL.extension_way exts;
        extension_diagnostics = xdiag;
      }
  | None -> none

(* A grid for the queries that find no cell (no rectangle): any. *)
let grid_of t =
  match t.grid with
  | Some g -> g
  | None -> CL.grid { Clip.xmin = 0; ymin = 0; xmax = 1; ymax = 1 } ~cell:1

(* ---- Cells ---- *)

(* The coastline ways and the extensions, as one input. *)
module Way_in = struct
  let def = Table.define "sea_way"
  let osm_id = Table.int def "osm_id"
  let first_node = Table.int def "first_node"
  let last_node = Table.int def "last_node"
  let lons = Table.list def Type.int "lons"
  let lats = Table.list def Type.int "lats"
end

module Fragment = struct
  let def = Table.define "sea_fragment"
  let j = Table.int def "j"
  let i = Table.int def "i"
  let id = Table.int def "fragment"
  let first_node = Table.int def "fragment_first"
  let last_node = Table.int def "fragment_last"
  let lons = Table.list def Type.int "fragment_lons"
  let lats = Table.list def Type.int "fragment_lats"
end

(* The outputs of the cell aggregate: the columns of Sea_cells but the keys. *)
module Cell_out = struct
  let def = Table.define "sea_cell"
  let crossed = Table.bool def "crossed"
  let lons = Table.list def Type.int "lons"
  let lats = Table.list def Type.int "lats"
  let rings = Table.list def Type.int "rings"
  let polygons = Table.list def Type.int "polygons"
  let land_lons = Table.list def Type.int "land_lons"
  let land_lats = Table.list def Type.int "land_lats"
  let land_rings = Table.list def Type.int "land_rings"
  let land_polygons = Table.list def Type.int "land_polygons"
  let west = Table.bool def "west"
  let east = Table.bool def "east"
  let south = Table.bool def "south"
  let north = Table.bool def "north"
  let pieces = Table.int def "pieces"
  let crossings = Table.int def "crossings"
  let walk_rings = Table.int def "walk_rings"
  let inner_rings = Table.int def "inner_rings"
  let islands = Table.int def "islands"
  let lakes = Table.int def "lakes"
  let messages = Table.list def Type.string "messages"
  let land_messages = Table.list def Type.string "land_messages"
  let kinds = Table.list def Type.string "kinds"
  let land_kinds = Table.list def Type.string "land_kinds"
end

let set_multi_polygon out ~lons ~lats ~rings ~polygons
    (mp : Geom.Multi_polygon.t) =
  let xs, ys = Geom.Coords.to_arrays mp.coords in
  Record.set_int_array out lons xs;
  Record.set_int_array out lats ys;
  Record.set_int_array out rings mp.rings;
  Record.set_int_array out polygons mp.polygons

let cell_udf g =
  let module O = Cell_out in
  Agg.udf_record "sea_cell" O.def
    [
      Fragment.j;
      Fragment.i;
      Fragment.id;
      Fragment.first_node;
      Fragment.last_node;
      Fragment.lons;
      Fragment.lats;
    ] (fun grp out ->
      let column e = Group.column grp e in
      let j = Slice.Int.get (Slice.Int.of_slice (column Fragment.j)) 0
      and i = Slice.Int.get (Slice.Int.of_slice (column Fragment.i)) 0 in
      let ids = Slice.Int.of_slice (column Fragment.id)
      and first = Slice.Int.of_slice (column Fragment.first_node)
      and last = Slice.Int.of_slice (column Fragment.last_node) in
      let lons = column Fragment.lons and lats = column Fragment.lats in
      let ways =
        Array.init (Group.length grp) (fun k ->
            {
              CL.id = Slice.Int.get ids k;
              first_node = Slice.Int.get first k;
              last_node = Slice.Int.get last k;
              coords =
                Geom.Coords.of_arrays
                  (Slice.get_int_array lons k)
                  (Slice.get_int_array lats k);
            })
      in
      let c = CL.cell_sea g i j ways in
      Record.set out O.crossed c.crossed;
      set_multi_polygon out ~lons:O.lons ~lats:O.lats ~rings:O.rings
        ~polygons:O.polygons c.water;
      set_multi_polygon out ~lons:O.land_lons ~lats:O.land_lats
        ~rings:O.land_rings ~polygons:O.land_polygons
        (if c.crossed then Geom.Multi_polygon.empty else c.water_on_land);
      Record.set out O.west c.sides.(0);
      Record.set out O.east c.sides.(1);
      Record.set out O.south c.sides.(2);
      Record.set out O.north c.sides.(3);
      let s = c.cstats in
      List.iter
        (fun (col, v) -> Record.set out col v)
        [
          (O.pieces, s.pieces);
          (O.crossings, s.crossings);
          (O.walk_rings, s.walk_rings);
          (O.inner_rings, s.rings);
          (O.islands, s.islands);
          (O.lakes, s.lakes);
        ];
      Record.set out O.kinds (List.map CL.kind c.cdiagnostics);
      Record.set out O.messages (List.map message c.cdiagnostics);
      Record.set out O.land_kinds (List.map CL.kind c.land_diagnostics);
      Record.set out O.land_messages (List.map message c.land_diagnostics))

let cells t ~coastlines =
  let g = grid_of t in
  let ext f = List.map f t.extensions in
  let coords f (w : CL.way) =
    Array.to_list (f (Geom.Coords.to_arrays w.coords))
  in
  let extensions =
    Table.build Way_in.def
      [
        Table.values Way_in.osm_id (ext (fun w -> w.CL.id));
        Table.values Way_in.first_node (ext (fun w -> w.CL.first_node));
        Table.values Way_in.last_node (ext (fun w -> w.CL.last_node));
        Table.values Way_in.lons (ext (coords fst));
        Table.values Way_in.lats (ext (coords snd));
      ]
  in
  let coastline_ways =
    Q.scan coastlines
    |> (if Option.is_none t.grid then Q.filter (E.bool false) else Fun.id)
    |> Q.select [ CT.osm_id; CT.first_node; CT.last_node; CT.lons; CT.lats ]
  in
  let module O = Cell_out in
  Q.union [ coastline_ways; Q.scan extensions ]
  |> Q.bind Way_in.def
  |> Q.flat_map_batch "sea_fragments" Fragment.def
       [
         Way_in.osm_id;
         Way_in.first_node;
         Way_in.last_node;
         Way_in.lons;
         Way_in.lats;
       ] (fun b out ->
         let ids = Slice.Int.of_slice (Batch.column b Way_in.osm_id)
         and firsts = Slice.Int.of_slice (Batch.column b Way_in.first_node)
         and lasts = Slice.Int.of_slice (Batch.column b Way_in.last_node)
         and lons = Batch.column b Way_in.lons
         and lats = Batch.column b Way_in.lats in
         fun row ->
           let w = way_of_slices ~ids ~firsts ~lasts ~lons ~lats row in
           List.iter
             (fun sw ->
               List.iter
                 (fun ((i, j), (f : CL.way)) ->
                   let xs, ys = Geom.Coords.to_arrays f.coords in
                   let r = Rows.record out in
                   Record.set_int r Fragment.j j;
                   Record.set_int r Fragment.i i;
                   Record.set_int r Fragment.id f.id;
                   Record.set_int r Fragment.first_node f.first_node;
                   Record.set_int r Fragment.last_node f.last_node;
                   Record.set_int_array r Fragment.lons xs;
                   Record.set_int_array r Fragment.lats ys;
                   Rows.commit out)
                 (CL.fragments g sw))
             (CL.split_antimeridian w))
  |> Q.order_by [ Fragment.j; Fragment.i ]
  |> Q.group_by [ Fragment.j; Fragment.i ] [ cell_udf g ]
  |> Q.select
       [
         Fragment.j;
         Fragment.i;
         O.crossed;
         O.lons;
         O.lats;
         O.rings;
         O.polygons;
         O.land_lons;
         O.land_lats;
         O.land_rings;
         O.land_polygons;
         O.west;
         O.east;
         O.south;
         O.north;
         O.pieces;
         O.crossings;
         O.walk_rings;
         O.inner_rings;
         O.islands;
         O.lakes;
         O.messages;
         O.land_messages;
         O.kinds;
         O.land_kinds;
       ]
  |> Q.order_by [ Fragment.j; Fragment.i ]

(* ---- Assembly row: the fill and the totals ---- *)

(* Membership in the runs of one row (sorted by first cell). *)
let in_runs (runs : (int * int) array) i =
  let rec go lo hi =
    lo < hi
    &&
    let m = (lo + hi) / 2 in
    let a, b = runs.(m) in
    if i < a then go lo m else if i > b then go (m + 1) hi else true
  in
  go 0 (Array.length runs)

let runs_by_row runs =
  let tmp = Int_tbl.create 64 in
  List.iter
    (fun (j, a, b) ->
      Int_tbl.replace tmp j
        ((a, b) :: Option.value ~default:[] (Int_tbl.find_opt tmp j)))
    runs;
  let t = Int_tbl.create (Int_tbl.length tmp) in
  Int_tbl.iter (fun j l -> Int_tbl.add t j (Array.of_list (List.rev l))) tmp;
  fun i j ->
    match Int_tbl.find_opt t j with Some arr -> in_runs arr i | None -> false

let assembly t ~cells =
  let g = grid_of t in
  let udf =
    Agg.udf_record "sea_assembly" SA.def
      [
        SC.j;
        SC.i;
        SC.crossed;
        SC.west;
        SC.east;
        SC.south;
        SC.north;
        SC.pieces;
        SC.crossings;
        SC.walk_rings;
        SC.inner_rings;
        SC.islands;
        SC.lakes;
        SC.kinds;
        SC.messages;
        SC.land_kinds;
        SC.land_messages;
      ] (fun grp out ->
        let column e = Group.column grp e in
        let n = Group.length grp in
        let js_s = Slice.Int.of_slice (column SC.j)
        and is_s = Slice.Int.of_slice (column SC.i)
        and cr_s = Slice.Bool.of_slice (column SC.crossed)
        and w_s = Slice.Bool.of_slice (column SC.west)
        and e_s = Slice.Bool.of_slice (column SC.east)
        and s_s = Slice.Bool.of_slice (column SC.south)
        and nn_s = Slice.Bool.of_slice (column SC.north) in
        let inner_s = Slice.Int.of_slice (column SC.inner_rings)
        and pieces_s = Slice.Int.of_slice (column SC.pieces)
        and cross_s = Slice.Int.of_slice (column SC.crossings)
        and walk_s = Slice.Int.of_slice (column SC.walk_rings)
        and isl_s = Slice.Int.of_slice (column SC.islands)
        and lakes_s = Slice.Int.of_slice (column SC.lakes) in
        let kinds_s = column SC.kinds
        and land_kinds_s = column SC.land_kinds
        and msgs_s = column SC.messages
        and land_msgs_s = column SC.land_messages in
        let parts =
          if Engine_pool.Pool.parallel () && n >= 1024 then
            min (Engine_pool.Pool.domains ()) ((n + 255) / 256)
          else 1
        in
        let per = if parts <= 1 then n else (n + parts - 1) / parts in
        (* Phase 1: extract crossed cells and sum integer stats in parallel. *)
        let part_crossed = Array.make parts [||] in
        let part_sums = Array.make parts (0, 0, 0, 0, 0, 0) in
        let run_phase1 p =
          let lo = p * per in
          let hi = min n (lo + per) in
          let cnt = ref 0 in
          let s_inner = ref 0
          and s_pieces = ref 0
          and s_cross = ref 0
          and s_walk = ref 0
          and s_isl = ref 0
          and s_lakes = ref 0 in
          for k = lo to hi - 1 do
            if Slice.Bool.get cr_s k then incr cnt;
            s_inner := !s_inner + Slice.Int.get inner_s k;
            s_pieces := !s_pieces + Slice.Int.get pieces_s k;
            s_cross := !s_cross + Slice.Int.get cross_s k;
            s_walk := !s_walk + Slice.Int.get walk_s k;
            s_isl := !s_isl + Slice.Int.get isl_s k;
            s_lakes := !s_lakes + Slice.Int.get lakes_s k
          done;
          Array.unsafe_set part_sums p
            (!s_inner, !s_pieces, !s_cross, !s_walk, !s_isl, !s_lakes);
          if !cnt > 0 then begin
            let arr = Array.make !cnt (0, 0, [||]) in
            let w = ref 0 in
            for k = lo to hi - 1 do
              if Slice.Bool.get cr_s k then begin
                Array.unsafe_set arr !w
                  ( Slice.Int.get is_s k,
                    Slice.Int.get js_s k,
                    [|
                      Slice.Bool.get w_s k;
                      Slice.Bool.get e_s k;
                      Slice.Bool.get s_s k;
                      Slice.Bool.get nn_s k;
                    |] );
                incr w
              end
            done;
            Array.unsafe_set part_crossed p arr
          end
        in
        if parts > 1 then Engine_pool.Pool.iter ~n:parts run_phase1
        else run_phase1 0;
        let crossed_arr =
          if parts = 1 then part_crossed.(0)
          else Array.concat (Array.to_list part_crossed)
        in
        let sum_inner = ref 0
        and sum_pieces = ref 0
        and sum_cross = ref 0
        and sum_walk = ref 0
        and sum_isl = ref 0
        and sum_lakes = ref 0 in
        for p = 0 to parts - 1 do
          let a, b, c, d, e, f = Array.unsafe_get part_sums p in
          sum_inner := !sum_inner + a;
          sum_pieces := !sum_pieces + b;
          sum_cross := !sum_cross + c;
          sum_walk := !sum_walk + d;
          sum_isl := !sum_isl + e;
          sum_lakes := !sum_lakes + f
        done;
        let fallback =
          match t.chain_ends with Some e -> e.fallback | None -> false
        in
        let runs, corner =
          if Option.is_none t.grid then ([], false)
          else CL.fill g ~cells:crossed_arr ~background:fallback
        in
        let water = runs_by_row runs in
        let filled = List.fold_left (fun s (_, a, b) -> s + b - a + 1) 0 runs in
        (* Phase 2: collect cell diagnostics for the chosen variant in parallel,
           skipping empty diagnostic lists without allocating. *)
        let part_diags = Array.make parts ([], []) in
        let run_phase2 p =
          let lo = p * per in
          let hi = min n (lo + per) in
          let ks = ref [] and ms = ref [] in
          for k = lo to hi - 1 do
            let use_water =
              Slice.Bool.get cr_s k
              || water (Slice.Int.get is_s k) (Slice.Int.get js_s k)
            in
            let k_slice = if use_water then kinds_s else land_kinds_s in
            if Slice.list_length k_slice k > 0 then
              ks := List.rev_append (Slice.get k_slice k) !ks;
            let m_slice = if use_water then msgs_s else land_msgs_s in
            if Slice.list_length m_slice k > 0 then
              ms := List.rev_append (Slice.get m_slice k) !ms
          done;
          Array.unsafe_set part_diags p (List.rev !ks, List.rev !ms)
        in
        if parts > 1 then Engine_pool.Pool.iter ~n:parts run_phase2
        else run_phase2 0;
        let cell_kinds = List.concat_map fst (Array.to_list part_diags)
        and cell_messages = List.concat_map snd (Array.to_list part_diags) in
        let global =
          (match t.chain_ends with Some e -> e.ediagnostics | None -> [])
          @ t.extension_diagnostics
        in
        let no_rectangle = Option.is_none t.extract && t.coastline_ways > 0 in
        let invalid =
          match t.extract with
          | Some r -> not (r.xmin < r.xmax && r.ymin < r.ymax)
          | None -> false
        in
        let kinds =
          List.sort_uniq String.compare
            ((if no_rectangle then [ "no-rectangle" ] else [])
            @ (if invalid then [ "invalid-rectangle" ] else [])
            @ List.map CL.kind global @ cell_kinds)
        in
        Option.iter
          (fun (r : Clip.rect) ->
            Record.set out SA.min_lon r.xmin;
            Record.set out SA.min_lat r.ymin;
            Record.set out SA.max_lon r.xmax;
            Record.set out SA.max_lat r.ymax)
          t.extract;
        Record.set out SA.cell g.cell;
        Record.set out SA.complete t.complete;
        let e = t.chain_ends in
        let ev f = match e with Some e -> f e | None -> 0 in
        List.iter
          (fun (col, v) -> Record.set out col v)
          [
            (SA.ways, ev (fun e -> e.e_ways));
            (SA.chains, ev (fun e -> e.e_chains));
            (SA.closed_chains, ev (fun e -> e.e_closed));
            (SA.outside_chains, ev (fun e -> e.e_outside));
            (SA.dangling, ev (fun e -> Array.length e.dangling));
            (SA.cells, n);
            (SA.crossed_cells, Array.length crossed_arr);
            (SA.filled, filled);
            (SA.inner_rings, !sum_inner);
            (SA.pieces, !sum_pieces);
            (SA.crossings, !sum_cross);
            (SA.walk_rings, !sum_walk);
            (SA.islands, !sum_isl);
            (SA.lakes, !sum_lakes);
          ];
        Record.set out SA.background
          (background_name
             (match e with
             | Some e when e.crosses -> CL.Walk
             | Some _ when corner -> Sea
             | _ -> Land));
        Record.set out SA.diagnostics (String.concat "," kinds);
        Record.set out SA.messages
          (List.filteri
             (fun k _ -> k < max_messages)
             (List.map message global @ cell_messages));
        let n_runs = List.length runs in
        let rj = Array.make n_runs 0
        and ra = Array.make n_runs 0
        and rb = Array.make n_runs 0 in
        List.iteri
          (fun idx (j, a, b) ->
            Array.unsafe_set rj idx j;
            Array.unsafe_set ra idx a;
            Array.unsafe_set rb idx b)
          runs;
        Record.set_int_array out SA.run_j rj;
        Record.set_int_array out SA.run_first ra;
        Record.set_int_array out SA.run_last rb)
  in
  Q.scan cells |> Q.group_by [] [ udf ]

(* ---- The pieces ---- *)

module Piece = struct
  let def = Table.define "sea_piece"
  let j = Table.int def "piece_j"
  let i = Table.int def "piece_i"
  let lons = Table.list def Type.int "lons"
  let lats = Table.list def Type.int "lats"
  let rings = Table.list def Type.int "rings"
  let polygons = Table.list def Type.int "polygons"
end

let cell_ring_rings = [| 0; 4 |]
let cell_ring_polys = [| 0; 1 |]

let cell_ring_buf_key =
  Domain.DLS.new_key (fun () -> (Array.make 4 0, Array.make 4 0))

let emit_cell_ring out (g : CL.grid) i j =
  let r = CL.cell_rect g i j in
  let xs, ys = Domain.DLS.get cell_ring_buf_key in
  Array.unsafe_set xs 0 r.xmin;
  Array.unsafe_set xs 1 r.xmax;
  Array.unsafe_set xs 2 r.xmax;
  Array.unsafe_set xs 3 r.xmin;
  Array.unsafe_set ys 0 r.ymin;
  Array.unsafe_set ys 1 r.ymin;
  Array.unsafe_set ys 2 r.ymax;
  Array.unsafe_set ys 3 r.ymax;
  let o = Rows.record out in
  Record.set_int o Piece.j j;
  Record.set_int o Piece.i i;
  Record.set_int_array o Piece.lons xs;
  Record.set_int_array o Piece.lats ys;
  Record.set_int_array o Piece.rings cell_ring_rings;
  Record.set_int_array o Piece.polygons cell_ring_polys;
  Rows.commit out

let pieces t ~cells ~assembly =
  let g = grid_of t in
  (* What the assembly row says (read once). *)
  let runs = ref [] and complete = ref true and kinds = ref "" in
  Q.iter_batches
    (fun b ->
      if Batch.length b > 0 then begin
        let rj = Slice.get_int_array (Batch.column b SA.run_j) 0
        and ra = Slice.get_int_array (Batch.column b SA.run_first) 0
        and rb = Slice.get_int_array (Batch.column b SA.run_last) 0 in
        let acc = ref [] in
        for k = Array.length rj - 1 downto 0 do
          acc :=
            (Array.unsafe_get rj k, Array.unsafe_get ra k, Array.unsafe_get rb k)
            :: !acc
        done;
        runs := !acc;
        complete :=
          Slice.Bool.get (Slice.Bool.of_slice (Batch.column b SA.complete)) 0;
        kinds := Slice.get (Batch.column b SA.diagnostics) 0
      end)
    (Q.scan assembly
    |> Q.select
         [ SA.run_j; SA.run_first; SA.run_last; SA.complete; SA.diagnostics ]);
  let water = runs_by_row !runs in
  (* Cells not crossed: emitted from their own row, whichever variant. *)
  let not_crossed = Int_tbl.create 64 in
  Q.scan cells
  |> Q.filter E.(not SC.crossed)
  |> Q.select [ SC.i; SC.j ]
  |> Q.iter_batches (fun b ->
      let nb = Batch.length b in
      if nb > 0 then begin
        let is_v = Slice.Int.of_slice (Batch.column b SC.i)
        and js_v = Slice.Int.of_slice (Batch.column b SC.j) in
        for k = 0 to nb - 1 do
          Int_tbl.replace not_crossed
            (pack_ij (Slice.Int.get is_v k) (Slice.Int.get js_v k))
            ()
        done
      end);
  let has_not_crossed = Int_tbl.length not_crossed > 0 in
  let from_cells =
    Q.scan cells
    |> Q.flat_map_batch ~at_most_one:true "sea_cell_water" Piece.def
         [
           SC.j;
           SC.i;
           SC.crossed;
           SC.lons;
           SC.lats;
           SC.rings;
           SC.polygons;
           SC.land_lons;
           SC.land_lats;
           SC.land_rings;
           SC.land_polygons;
         ] (fun b out ->
           let js = Slice.Int.of_slice (Batch.column b SC.j)
           and is = Slice.Int.of_slice (Batch.column b SC.i)
           and crossed = Slice.Bool.of_slice (Batch.column b SC.crossed)
           and w_lons = Batch.column b SC.lons
           and w_lats = Batch.column b SC.lats
           and w_rings = Batch.column b SC.rings
           and w_polys = Batch.column b SC.polygons
           and l_lons = Batch.column b SC.land_lons
           and l_lats = Batch.column b SC.land_lats
           and l_rings = Batch.column b SC.land_rings
           and l_polys = Batch.column b SC.land_polygons in
           fun k ->
             let i = Slice.Int.get is k and j = Slice.Int.get js k in
             let use_water = Slice.Bool.get crossed k || water i j in
             let lons_s, lats_s, rings_s, polys_s =
               if use_water then (w_lons, w_lats, w_rings, w_polys)
               else (l_lons, l_lats, l_rings, l_polys)
             in
             if Slice.list_length polys_s k > 1 then begin
               let r = Rows.record out in
               Record.set_int r Piece.j j;
               Record.set_int r Piece.i i;
               Record.copy_from r Piece.lons lons_s k;
               Record.copy_from r Piece.lats lats_s k;
               Record.copy_from r Piece.rings rings_s k;
               Record.copy_from r Piece.polygons polys_s k;
               Rows.commit out
             end)
  in
  (* Split wide runs into bounded 64-cell sub-runs in an in-memory table so large
     Planet sea grids fan out across all domains via [Table]'s multi-chunk scan instead
     of emitting millions of rectangles sequentially from the 1-row [sea_assembly] table. *)
  let module Run_in = struct
    let def = Table.define "sea_run"
    let j = Table.int def "run_j"
    let first = Table.int def "run_first"
    let last = Table.int def "run_last"
  end in
  let sub_j = ref [] and sub_a = ref [] and sub_b = ref [] in
  List.iter
    (fun (j, a, b) ->
      let cur = ref a in
      while !cur <= b do
        let hi = min b (!cur + 63) in
        sub_j := j :: !sub_j;
        sub_a := !cur :: !sub_a;
        sub_b := hi :: !sub_b;
        cur := hi + 1
      done)
    !runs;
  let runs_tbl =
    Table.build ~chunk_rows:1024 Run_in.def
      [
        Table.values Run_in.j (List.rev !sub_j);
        Table.values Run_in.first (List.rev !sub_a);
        Table.values Run_in.last (List.rev !sub_b);
      ]
  in
  let filled =
    Q.scan runs_tbl
    |> Q.flat_map_batch "sea_filled" Piece.def
         [ Run_in.j; Run_in.first; Run_in.last ] (fun b out ->
           let js = Slice.Int.of_slice (Batch.column b Run_in.j)
           and a_s = Slice.Int.of_slice (Batch.column b Run_in.first)
           and b_s = Slice.Int.of_slice (Batch.column b Run_in.last) in
           fun row ->
             let j = Slice.Int.get js row in
             let a = Slice.Int.get a_s row and hi = Slice.Int.get b_s row in
             for i = a to hi do
               if
                 (not has_not_crossed)
                 || not (Int_tbl.mem not_crossed (pack_ij i j))
               then emit_cell_ring out g i j
             done)
  in
  let columns = g.i1 - g.i0 + 1 in
  let only q =
    Q.select
      [ Piece.j; Piece.i; Piece.lons; Piece.lats; Piece.rings; Piece.polygons ]
      q
  in
  Q.union [ only from_cells; only filled ]
  |> Q.bind Piece.def
  |> Q.select
       [
         E.string "sea" |> as_ "osm_type";
         E.(int 1 + ((Piece.j - int g.j0) * int columns) + (Piece.i - int g.i0))
         |> as_ "osm_id";
         Piece.lons;
         Piece.lats;
         Piece.rings;
         Piece.polygons;
         E.bool !complete |> as_ "complete";
         E.string !kinds |> as_ "diagnostics";
         E.func "natural" Type.(list string) [] [ "natural" ] |> as_ "tag_keys";
         E.func "sea" Type.(list string) [] [ "sea" ] |> as_ "tag_values";
       ]
  |> Shapes.with_bbox ~lons:Piece.lons ~lats:Piece.lats
  |> Q.order_by [ col "hilbert"; col "osm_type"; col "osm_id" ]
