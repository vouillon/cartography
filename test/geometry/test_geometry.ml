(* Geometry assembly (Osm_geometry.Assemble) on tiny in-memory base tables: one case
   per rule of Rules and Assemble, checked against hand-computed expectations. *)

open Engine
open Osm_base
open Osm_geometry
open Feature_tables
open Spatial_geom

(* ---- A synthetic extract ---- *)

(* Node [k] at (k mod 10, k / 10) on a grid of 0.001 degree, near Vaduz. *)
let lon_of k = 95_000_000 + (k mod 10 * 10_000)
let lat_of k = 471_000_000 + (k / 10 * 10_000)
let lon = lon_of
let lat = lat_of

type member = W of int * string | R of int * string | N of int * string

let nodes_with_tags =
  [
    (1, [ ("created_by", "JOSM") ]);
    (2, [ ("amenity", "bench"); ("source", "survey") ]);
    (3, [ ("ele", "100") ]);
    (4, [ ("natural", "peak"); ("ele", "2599") ]);
  ]

(* way id, tags, node references (a ring repeats its first node) *)
let ways =
  [
    (* closed building, drawn clockwise *)
    (1, [ ("building", "yes") ], [ 0; 10; 11; 1; 0 ]);
    (* roundabout *)
    ( 2,
      [ ("highway", "primary"); ("junction", "roundabout") ],
      [ 2; 12; 13; 3; 2 ] );
    (* area=no *)
    (3, [ ("landuse", "grass"); ("area", "no") ], [ 4; 14; 15; 5; 4 ]);
    (* r10, outer ring in two halves in opposite directions, untagged; inner ring
       tagged *)
    (11, [], [ 20; 26; 86 ]);
    (12, [], [ 20; 80; 86 ]);
    (13, [ ("natural", "water") ], [ 43; 44; 54; 53; 43 ]);
    (* r20: one closed way, the other member is missing *)
    (21, [], [ 6; 16; 17; 7; 6 ]);
    (* a road with a dangling node reference (999) *)
    (30, [ ("highway", "residential") ], [ 8; 999; 9 ]);
    (* r40: two closed outer ways, one with the relation's tags only, one with a name *)
    (41, [ ("landuse", "meadow") ], [ 90; 91; 81; 90 ]);
    (42, [ ("landuse", "meadow"); ("name", "Wiese") ], [ 93; 94; 84; 93 ]);
    (* r50: old-style multipolygon *)
    (51, [ ("building", "yes"); ("source", "x") ], [ 60; 61; 72; 60 ]);
    (* coastline *)
    (70, [ ("natural", "coastline") ], [ 96; 97; 87; 96 ]);
    (* untagged way, member of nothing *)
    (80, [], [ 30; 31 ]);
    (* r80: an open outer way tagged like its relation, whose ring cannot close (the
       other member is missing) *)
    (81, [ ("landuse", "farmland") ], [ 21; 22; 32 ]);
    (* r60: boundary *)
    (61, [ ("boundary", "administrative") ], [ 35; 36; 46; 35 ]);
  ]

let relations =
  [
    ( 10,
      [ ("type", "multipolygon"); ("landuse", "forest") ],
      [ W (11, "outer"); W (12, "outer"); W (13, "inner") ] );
    ( 20,
      [ ("type", "multipolygon"); ("natural", "water") ],
      [ W (21, "outer"); W (99, "outer") ] );
    ( 40,
      [ ("type", "multipolygon"); ("landuse", "meadow") ],
      [ W (41, "outer"); W (42, "outer") ] );
    (50, [ ("type", "multipolygon") ], [ W (51, "outer") ]);
    ( 60,
      [ ("type", "boundary"); ("boundary", "administrative"); ("name", "X") ],
      [ W (61, "outer"); R (10, "subarea"); N (4, "admin_centre") ] );
    (70, [ ("type", "route"); ("route", "bus") ], [ W (30, "") ]);
    ( 80,
      [ ("type", "multipolygon"); ("landuse", "farmland") ],
      [ W (81, "outer"); W (98, "outer") ] );
  ]

let node_ids =
  List.sort_uniq compare
    (List.concat_map (fun (_, _, ns) -> List.filter (( <> ) 999) ns) ways
    @ List.map fst nodes_with_tags)

let values d l = Table.values d l

let base : Assemble.base =
  let nodes =
    Nodes.(
      Table.build def ~sorted_by:[ id ] ~unique:[ id ]
        [
          values id node_ids;
          values lon (List.map lon_of node_ids);
          values lat (List.map lat_of node_ids);
        ])
  in
  let tag_table def owner key value (rows : (int * (string * string) list) list)
      =
    let rows =
      List.concat_map
        (fun (o, tags) ->
          List.map (fun (k, v) -> (o, k, v)) (List.sort compare tags))
        (List.sort compare rows)
    in
    Table.build def ~sorted_by:[ owner; key ]
      [
        values owner (List.map (fun (o, _, _) -> o) rows);
        values key (List.map (fun (_, k, _) -> k) rows);
        values value (List.map (fun (_, _, v) -> v) rows);
      ]
  in
  let node_tags = Node_tags.(tag_table def node key value nodes_with_tags) in
  let way_tags =
    Way_tags.(
      tag_table def way key value (List.map (fun (w, t, _) -> (w, t)) ways))
  in
  let rel_tags =
    Rel_tags.(
      tag_table def rel key value (List.map (fun (r, t, _) -> (r, t)) relations))
  in
  let way_nodes =
    let rows =
      List.concat_map
        (fun (w, _, ns) -> List.mapi (fun s n -> (w, s, n)) ns)
        (List.sort compare ways)
    in
    Way_nodes.(
      Table.build def ~sorted_by:[ way; seq ] ~unique:[ way; seq ]
        [
          values way (List.map (fun (w, _, _) -> w) rows);
          values seq (List.map (fun (_, s, _) -> s) rows);
          values node (List.map (fun (_, _, n) -> n) rows);
        ])
  in
  let rel_members =
    let rows =
      List.concat_map
        (fun (r, _, ms) ->
          List.mapi
            (fun s m ->
              match m with
              | W (id, role) -> (r, s, "way", id, role)
              | R (id, role) -> (r, s, "relation", id, role)
              | N (id, role) -> (r, s, "node", id, role))
            ms)
        (List.sort compare relations)
    in
    Rel_members.(
      Table.build def ~sorted_by:[ rel; seq ] ~unique:[ rel; seq ]
        [
          values rel (List.map (fun (r, _, _, _, _) -> r) rows);
          values seq (List.map (fun (_, s, _, _, _) -> s) rows);
          values member_type (List.map (fun (_, _, t, _, _) -> t) rows);
          values member (List.map (fun (_, _, _, m, _) -> m) rows);
          values role (List.map (fun (_, _, _, _, ro) -> ro) rows);
        ])
  in
  { nodes; node_tags; way_nodes; way_tags; rel_members; rel_tags }

(* ---- Checks ---- *)

let failures = ref 0

let check name cond =
  if not cond then begin
    incr failures;
    Printf.printf "FAIL %s\n%!" name
  end

let column table e =
  let l = ref [] in
  Q.iter_rows (fun r -> l := Row.get r e :: !l) (Q.scan table);
  List.rev !l

let r = Assemble.run Assemble.in_memory base

let polygon osm_type osm_id =
  let found = ref None in
  Q.scan r.polygons
  |> Q.filter
       E.(Polygons.osm_type = string osm_type && Polygons.osm_id = int osm_id)
  |> Q.iter_rows (fun row -> found := Some row);
  !found

let multi_polygon row =
  Shapes.multi_polygon
    (Row.get row Polygons.lons)
    (Row.get row Polygons.lats)
    (Row.get row Polygons.rings)
    (Row.get row Polygons.polygons)

let square_m2 =
  Measure.ring_area_m2
    (Geom.Coords.of_list
       [ (lon 0, lat 0); (lon 1, lat 0); (lon 1, lat 10); (lon 0, lat 10) ])

let close a b = Float.abs (a -. b) <= 1e-6 *. Float.abs b

let () =
  let line_ids = column r.lines Lines.osm_id in
  let point_ids = column r.points Points.osm_id in
  let poly_keys =
    List.combine
      (column r.polygons Polygons.osm_type)
      (column r.polygons Polygons.osm_id)
  in
  Printf.printf "lines: %s\npolygons: %s\npoints: %s\n"
    (String.concat " " (List.map string_of_int line_ids))
    (String.concat " "
       (List.map (fun (t, i) -> Printf.sprintf "%s/%d" t i) poly_keys))
    (String.concat " " (List.map string_of_int point_ids));
  (* closed building: a polygon, made counter-clockwise, no closing vertex *)
  (match polygon "way" 1 with
  | None -> check "building way 1 is a polygon" false
  | Some row ->
      let m = multi_polygon row in
      check "building: one ring of 4 vertices"
        (Row.get row Polygons.rings = [ 0; 4 ]
        && Row.get row Polygons.polygons = [ 0; 1 ]);
      check "building: counter-clockwise"
        (Predicates.signed_area2
           (Geom.Polygon.ring (Geom.Multi_polygon.polygon m 0) 0)
        > 0);
      check "building: area"
        (close (Measure.multi_polygon_area_m2 m) (Float.abs square_m2));
      check "building: tags" (Row.get row Polygons.tag_keys = [ "building" ]);
      check "building: bbox"
        (Row.get row Polygons.min_lon = lon 0
        && Row.get row Polygons.max_lon = lon 1
        && Row.get row Polygons.min_lat = lat 0
        && Row.get row Polygons.max_lat = lat 10);
      check "building: hilbert"
        (Row.get row Polygons.hilbert
        = Spatial.Hilbert.of_lon_lat ((lon 0 + lon 1) / 2) ((lat 0 + lat 10) / 2)
        ));
  check "building: not a line" (not (List.mem 1 line_ids));
  (* roundabout and area=no stay lines *)
  check "roundabout is a line" (List.mem 2 line_ids && polygon "way" 2 = None);
  check "area=no is a line" (List.mem 3 line_ids && polygon "way" 3 = None);
  (* multipolygon with a hole from ways in mixed directions *)
  (match polygon "relation" 10 with
  | None -> check "r10 is a polygon" false
  | Some row ->
      let m = multi_polygon row in
      let outer =
        Geom.Coords.of_list
          [
            (lon 20, lat 20);
            (lon 26, lat 20);
            (lon 26, lat 80);
            (lon 20, lat 80);
          ]
      in
      let hole =
        Geom.Coords.of_list
          [
            (lon 43, lat 43);
            (lon 44, lat 43);
            (lon 44, lat 53);
            (lon 43, lat 53);
          ]
      in
      check "r10: one polygon, two rings"
        (Geom.Multi_polygon.num_polygons m = 1
        && Row.get row Polygons.rings = [ 0; 4; 8 ]);
      let p = Geom.Multi_polygon.polygon m 0 in
      check "r10: outer CCW, hole CW"
        (Predicates.signed_area2 (Geom.Polygon.ring p 0) > 0
        && Predicates.signed_area2 (Geom.Polygon.ring p 1) < 0);
      check "r10: area"
        (close
           (Measure.multi_polygon_area_m2 m)
           (Measure.ring_area_m2 outer -. Float.abs (Measure.ring_area_m2 hole)));
      check "r10: complete, no diagnostic"
        (Row.get row Polygons.complete && Row.get row Polygons.diagnostics = "");
      check "r10: relation tags"
        (Row.get row Polygons.tag_keys = [ "landuse"; "type" ]));
  check "untagged member ways are not features"
    (not
       (List.exists
          (fun w -> List.mem w line_ids || polygon "way" w <> None)
          [ 11; 12; 21 ]));
  check "tagged inner way is its own polygon" (polygon "way" 13 <> None);
  (* missing member *)
  (match polygon "relation" 20 with
  | None -> check "r20 is a polygon" false
  | Some row -> check "r20: incomplete" (not (Row.get row Polygons.complete)));
  (* dangling node *)
  let road = ref None in
  Q.scan r.lines
  |> Q.filter E.(Lines.osm_id = int 30)
  |> Q.iter_rows (fun row -> road := Some row);
  (match !road with
  | None -> check "road 30 is a line" false
  | Some row ->
      check "road 30: incomplete, the located nodes only"
        ((not (Row.get row Lines.complete))
        && Row.get row Lines.lons = [ lon 8; lon 9 ]
        && Row.get row Lines.first_node = 8
        && Row.get row Lines.last_node = 9));
  (* absorbed and independent member ways *)
  check "r40 is a polygon" (polygon "relation" 40 <> None);
  check "way 41 (relation's tags only) is absorbed" (polygon "way" 41 = None);
  check "way 42 (own name) is emitted" (polygon "way" 42 <> None);
  (* 61 has only the tags of its boundary relation *)
  check "absorbed table"
    (List.sort compare (column r.absorbed Absorbed.way) = [ 41; 51; 61 ]);
  (* old-style multipolygon *)
  (match polygon "relation" 50 with
  | None -> check "r50 (old-style) is a polygon" false
  | Some row ->
      check "r50: lifted tags"
        (Row.get row Polygons.tag_keys = [ "building"; "type" ]
        && Row.get row Polygons.tag_values = [ "yes"; "multipolygon" ]));
  check "way 51 absorbed by its old-style relation" (polygon "way" 51 = None);
  check "r80 gives no polygon" (polygon "relation" 80 = None);
  check "way 81 is not absorbed by r80 (no polygon): a line"
    (List.mem 81 line_ids);
  check "old_style flag"
    (List.combine
       (column r.relations Relations.rel)
       (column r.relations Relations.old_style)
    = [
        (10, false);
        (20, false);
        (40, false);
        (50, true);
        (60, false);
        (80, false);
      ]);
  (* boundary relation, super-relation member ignored *)
  check "r60 (boundary) is a polygon" (polygon "relation" 60 <> None);
  check "r70 (route) is not assembled" (polygon "relation" 70 = None);
  check "relation members ignored"
    (List.length (Q.to_rows (Assemble.relation_members_ignored base)) = 1);
  (* coastline *)
  check "coastline table" (column r.coastlines Coastlines.osm_id = [ 70 ]);
  check "coastline is neither line nor polygon"
    ((not (List.mem 70 line_ids)) && polygon "way" 70 = None);
  check "untagged way 80 is not a line" (not (List.mem 80 line_ids));
  (* sea: without a rectangle, none; with one, the coastline ring 70 (clockwise: water
     enclosed by land, a right triangle of 0.001 degree) is the only water, cut on a grid
     of 0.0005 degree into 3 pieces (the fourth cell only touches it) *)
  check "sea: none without a rectangle"
    (Table.length r.sea = 0
    && column r.sea_assembly Sea_assembly.diagnostics = [ "no-rectangle" ]);
  let rect =
    {
      Clip.xmin = lon 0;
      ymin = lat 0;
      xmax = lon 99 + 10_000;
      ymax = lat 99 + 10_000;
    }
  in
  let rs = Assemble.run ~extract:rect ~sea_cell:5_000 Assemble.in_memory base in
  let pieces = column rs.sea Sea.osm_id in
  let area2 =
    List.fold_left2
      (fun s ((xs, ys), rings) polygons ->
        s + Coastline.area2 (Shapes.multi_polygon xs ys rings polygons))
      0
      (List.combine
         (List.combine (column rs.sea Sea.lons) (column rs.sea Sea.lats))
         (column rs.sea Sea.rings))
      (column rs.sea Sea.polygons)
  in
  check "sea: the lake ring, one piece per grid cell"
    (List.length (List.sort_uniq compare pieces) = 3 && area2 = 10_000 * 10_000);
  check "sea: tags, type, order"
    (List.for_all (( = ) [ "natural" ]) (column rs.sea Sea.tag_keys)
    && List.for_all (( = ) [ "sea" ]) (column rs.sea Sea.tag_values)
    && List.for_all (( = ) "sea") (column rs.sea Sea.osm_type)
    && List.sort compare (column rs.sea Sea.hilbert) = column rs.sea Sea.hilbert
    );
  (* The ring is cut by the cells it crosses (others it only touches); no cell is
     filled with water: the cells without coastline are land, so is the corner. *)
  check "sea: assembly"
    (column rs.sea_assembly Sea_assembly.closed_chains = [ 1 ]
    && List.hd (column rs.sea_assembly Sea_assembly.crossed_cells) >= 3
    && column rs.sea_assembly Sea_assembly.filled = [ 0 ]
    && column rs.sea_assembly Sea_assembly.background = [ "land" ]
    && column rs.sea_assembly Sea_assembly.diagnostics = [ "" ]);
  (* nodes *)
  check "points: tagged nodes with a significant tag"
    (List.sort compare point_ids = [ 2; 4 ]);
  let tags = ref [] in
  Q.scan r.points
  |> Q.filter E.(Points.osm_id = int 2)
  |> Q.iter_rows (fun row ->
      tags :=
        Rules.zip (Row.get row Points.tag_keys) (Row.get row Points.tag_values));
  check "points: discarded keys not stored" (!tags = [ ("amenity", "bench") ]);
  (* feature tables are sorted by hilbert *)
  let sorted l = List.sort compare l = l in
  check "polygons sorted by hilbert"
    (sorted (column r.polygons Polygons.hilbert));
  check "lines sorted by hilbert" (sorted (column r.lines Lines.hilbert));
  check "points sorted by hilbert" (sorted (column r.points Points.hilbert));
  (* the style helper *)
  let landuse = ref [] in
  Q.scan r.polygons
  |> Q.select
       [
         Polygons.osm_id;
         Rules.tag "landuse" Polygons.tag_keys Polygons.tag_values
         |> as_ "landuse";
       ]
  |> Q.iter_rows (fun row ->
      landuse :=
        ( Row.get row Polygons.osm_id,
          Row.get_opt row (col ~ty:Type.string "landuse") )
        :: !landuse);
  check "Rules.tag"
    (List.assoc 10 !landuse = Some "forest" && List.assoc 1 !landuse = None);
  (* rules on their own *)
  check "rules: highway=pedestrian needs area=yes"
    ((not (Rules.is_area [ ("highway", "pedestrian") ]))
    && Rules.is_area [ ("highway", "pedestrian"); ("area", "yes") ]);
  check "rules: tree_row, waterway=river are lines"
    ((not (Rules.is_area [ ("natural", "tree_row") ]))
    && not (Rules.is_area [ ("waterway", "river") ]));
  check "rules: building=no is not an area"
    (not (Rules.is_area [ ("building", "no") ]));
  if !failures > 0 then exit 1 else print_endline "all geometry checks passed"
