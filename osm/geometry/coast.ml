open Engine
open Spatial_geom
module F = Feature_tables
module CT = F.Coastlines
module SC = F.Sea_cells
module SA = F.Sea_assembly
module CL = Coastline
module Int_tbl = Hashtbl.Make (Int)

module Pair_tbl = Hashtbl.Make (struct
  type t = int * int

  let equal (a1, b1) (a2, b2) = a1 = a2 && b1 = b2
  let hash (a, b) = a * 73856093 lxor (b * 19349663) land max_int
end)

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

let coastline_way row =
  {
    CL.id = Row.get row CT.osm_id;
    first_node = Row.get row CT.first_node;
    last_node = Row.get row CT.last_node;
    coords = Shapes.coords (Row.get row CT.lons) (Row.get row CT.lats);
  }

let ends ?extract ?(cell = default_cell) ~coastlines () =
  let scan () =
    Q.scan coastlines
    |> Q.select
         [
           CT.osm_id; CT.first_node; CT.last_node; CT.lons; CT.lats; CT.complete;
         ]
  in
  let rows = ref 0 and complete = ref true and summaries = ref [] in
  Q.iter_rows
    (fun row ->
      incr rows;
      (match Row.get_opt row CT.complete with
      | Some true -> ()
      | _ -> complete := false);
      Option.iter
        (fun r -> summaries := CL.summary r (coastline_way row) :: !summaries)
        extract)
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
  match extract with
  | Some r when r.xmin < r.xmax && r.ymin < r.ymax ->
      let e = CL.ends r (Array.of_list (List.rev !summaries)) in
      let blocked = ref [] in
      if Array.length e.dangling > 0 then
        Q.iter_rows
          (fun row ->
            blocked :=
              List.rev_append (CL.blocked e (coastline_way row)) !blocked)
          (scan ());
      let exts, xdiag = CL.extend e !blocked in
      {
        none with
        grid = Some (CL.grid r ~cell);
        chain_ends = Some e;
        extensions = List.mapi CL.extension_way exts;
        extension_diagnostics = xdiag;
      }
  | _ -> none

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
  Record.set out lons (Array.to_list xs);
  Record.set out lats (Array.to_list ys);
  Record.set out rings (Array.to_list mp.rings);
  Record.set out polygons (Array.to_list mp.polygons)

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
      let j = Slice.get (column Fragment.j) 0
      and i = Slice.get (column Fragment.i) 0 in
      let ids = column Fragment.id
      and first = column Fragment.first_node
      and last = column Fragment.last_node in
      let lons = column Fragment.lons and lats = column Fragment.lats in
      let ways =
        Array.init (Group.length grp) (fun k ->
            {
              CL.id = Slice.get ids k;
              first_node = Slice.get first k;
              last_node = Slice.get last k;
              coords = Shapes.coords (Slice.get lons k) (Slice.get lats k);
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

let way_of_input row =
  {
    CL.id = Row.get row Way_in.osm_id;
    first_node = Row.get row Way_in.first_node;
    last_node = Row.get row Way_in.last_node;
    coords = Shapes.coords (Row.get row Way_in.lons) (Row.get row Way_in.lats);
  }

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
  |> Q.flat_map "sea_fragments" Fragment.def
       [
         Way_in.osm_id;
         Way_in.first_node;
         Way_in.last_node;
         Way_in.lons;
         Way_in.lats;
       ] (fun row out ->
         List.iter
           (fun ((i, j), (f : CL.way)) ->
             let xs, ys = Geom.Coords.to_arrays f.coords in
             Rows.add out (fun r ->
                 Record.set r Fragment.j j;
                 Record.set r Fragment.i i;
                 Record.set r Fragment.id f.id;
                 Record.set r Fragment.first_node f.first_node;
                 Record.set r Fragment.last_node f.last_node;
                 Record.set r Fragment.lons (Array.to_list xs);
                 Record.set r Fragment.lats (Array.to_list ys)))
           (CL.fragments g (way_of_input row)))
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
        let ints e =
          let s = column e in
          Array.init n (Slice.get s)
        in
        let bools e =
          let s = column e in
          Array.init n (Slice.get s)
        in
        let js = ints SC.j and is = ints SC.i and crossed = bools SC.crossed in
        let w = bools SC.west
        and e_ = bools SC.east
        and s_ = bools SC.south
        and nn = bools SC.north in
        let crossed_cells =
          List.filter_map
            (fun k ->
              if crossed.(k) then
                Some (is.(k), js.(k), [| w.(k); e_.(k); s_.(k); nn.(k) |])
              else None)
            (List.init n Fun.id)
        in
        let fallback =
          match t.chain_ends with Some e -> e.fallback | None -> false
        in
        let runs, corner =
          if Option.is_none t.grid then ([], false)
          else
            CL.fill g ~cells:(Array.of_list crossed_cells) ~background:fallback
        in
        let water = runs_by_row runs in
        (* The variant kept for a cell not crossed: water around if the fill says so. *)
        let water_variant k = crossed.(k) || water is.(k) js.(k) in
        let filled = List.fold_left (fun s (_, a, b) -> s + b - a + 1) 0 runs in
        let sum e = Array.fold_left ( + ) 0 (ints e) in
        let lists e =
          let s = column e in
          Array.init n (Slice.get s)
        in
        let kinds = lists SC.kinds and land_kinds = lists SC.land_kinds in
        let messages = lists SC.messages
        and land_messages = lists SC.land_messages in
        let pick k a b = if water_variant k then a.(k) else b.(k) in
        let cell_kinds =
          List.concat_map
            (fun k -> pick k kinds land_kinds)
            (List.init n Fun.id)
        in
        let cell_messages =
          List.concat_map
            (fun k -> pick k messages land_messages)
            (List.init n Fun.id)
        in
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
            (SA.crossed_cells, List.length crossed_cells);
            (SA.filled, filled);
            (SA.inner_rings, sum SC.inner_rings);
            (SA.pieces, sum SC.pieces);
            (SA.crossings, sum SC.crossings);
            (SA.walk_rings, sum SC.walk_rings);
            (SA.islands, sum SC.islands);
            (SA.lakes, sum SC.lakes);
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
        Record.set out SA.run_j (List.map (fun (j, _, _) -> j) runs);
        Record.set out SA.run_first (List.map (fun (_, a, _) -> a) runs);
        Record.set out SA.run_last (List.map (fun (_, _, b) -> b) runs))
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

let emit_piece out i j (mp : Geom.Multi_polygon.t) =
  if Geom.Multi_polygon.num_polygons mp > 0 then begin
    let xs, ys = Geom.Coords.to_arrays mp.coords in
    Rows.add out (fun r ->
        Record.set r Piece.j j;
        Record.set r Piece.i i;
        Record.set r Piece.lons (Array.to_list xs);
        Record.set r Piece.lats (Array.to_list ys);
        Record.set r Piece.rings (Array.to_list mp.rings);
        Record.set r Piece.polygons (Array.to_list mp.polygons))
  end

let pieces t ~cells ~assembly =
  let g = grid_of t in
  (* What the assembly row says (read once). *)
  let runs = ref [] and complete = ref true and kinds = ref "" in
  Q.iter_rows
    (fun row ->
      let l e = Row.get row e in
      runs :=
        List.map2
          (fun j (a, b) -> (j, a, b))
          (l SA.run_j)
          (List.combine (l SA.run_first) (l SA.run_last));
      complete := l SA.complete;
      kinds := l SA.diagnostics)
    (Q.scan assembly);
  let water = runs_by_row !runs in
  (* Cells not crossed: emitted from their own row, whichever variant. *)
  let not_crossed = Pair_tbl.create 64 in
  Q.scan cells
  |> Q.filter E.(not SC.crossed)
  |> Q.select [ SC.i; SC.j ]
  |> Q.iter_rows (fun row ->
      Pair_tbl.replace not_crossed (Row.get row SC.i, Row.get row SC.j) ());
  let shape l =
    Shapes.multi_polygon (fst (fst l)) (snd (fst l)) (fst (snd l)) (snd (snd l))
  in
  let from_cells =
    Q.scan cells
    |> Q.flat_map "sea_cell_water" Piece.def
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
         ] (fun row out ->
           let get e = Row.get row e in
           let i = get SC.i and j = get SC.j in
           let mp =
             if get SC.crossed || water i j then
               shape
                 ((get SC.lons, get SC.lats), (get SC.rings, get SC.polygons))
             else
               shape
                 ( (get SC.land_lons, get SC.land_lats),
                   (get SC.land_rings, get SC.land_polygons) )
           in
           emit_piece out i j mp)
  in
  let filled =
    Q.scan assembly
    |> Q.select [ SA.run_j; SA.run_first; SA.run_last ]
    |> Q.unnest [ SA.run_j; SA.run_first; SA.run_last ]
    |> Q.flat_map "sea_filled" Piece.def
         [
           col ~ty:Type.int "run_j";
           col ~ty:Type.int "run_first";
           col ~ty:Type.int "run_last";
         ]
         (fun row out ->
           let j = Row.get row (col ~ty:Type.int "run_j") in
           for
             i = Row.get row (col ~ty:Type.int "run_first")
             to Row.get row (col ~ty:Type.int "run_last")
           do
             if not (Pair_tbl.mem not_crossed (i, j)) then
               emit_piece out i j (CL.cell_ring g i j)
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
