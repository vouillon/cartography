open Engine
open Spatial_geom
module F = Feature_tables
module CT = F.Coastlines
module SA = F.Sea_assembly
module CL = Coastline

let default_cell = 500_000

let extract_of_header ~left ~bottom ~right ~top =
  let down v = if v >= 0 then v / 100 else -((-v + 99) / 100) in
  let up v = -down (-v) in
  { Clip.xmin = down left; ymin = down bottom; xmax = up right; ymax = up top }

let background_name = function CL.Walk -> "walk" | Sea -> "sea" | Land -> "land"
let max_messages = 1000

let set_multi_polygon out (mp : Geom.Multi_polygon.t) =
  let xs, ys = Geom.Coords.to_arrays mp.coords in
  Record.set out SA.lons (Array.to_list xs);
  Record.set out SA.lats (Array.to_list ys);
  Record.set out SA.rings (Array.to_list mp.rings);
  Record.set out SA.polygons (Array.to_list mp.polygons)

(* The aggregate: every coastline way of the group (the whole table) into the water of
   the rectangle. *)
let sea_udf extract =
  Agg.udf_record "sea" SA.def
    [ CT.osm_id; CT.first_node; CT.last_node; CT.lons; CT.lats; CT.complete ]
    (fun g out ->
      let column e = Group.column g e in
      let ids = column CT.osm_id and first = column CT.first_node and last = column CT.last_node in
      let lons = column CT.lons and lats = column CT.lats and complete = column CT.complete in
      let n = Group.length g in
      let ways =
        Array.init n (fun i ->
            {
              CL.id = Slice.get ids i;
              first_node = Slice.get first i;
              last_node = Slice.get last i;
              coords = Shapes.coords (Slice.get lons i) (Slice.get lats i);
            })
      in
      Record.set out SA.complete
        (List.for_all (fun i -> Slice.get_opt complete i = Some true) (List.init n Fun.id));
      let stats (s : CL.stats) =
        List.iter
          (fun (c, v) -> Record.set out c v)
          [
            (SA.ways, s.ways); (SA.chains, s.chains); (SA.closed_chains, s.closed);
            (SA.inner_rings, s.rings); (SA.outside_chains, s.outside); (SA.pieces, s.pieces);
            (SA.crossings, s.crossings); (SA.dangling, s.dangling); (SA.walk_rings, s.walk_rings);
            (SA.islands, s.islands); (SA.lakes, s.lakes);
          ];
        Record.set out SA.background (background_name s.background)
      in
      match extract with
      | None ->
          set_multi_polygon out Geom.Multi_polygon.empty;
          stats
            {
              ways = n; chains = 0; closed = 0; rings = 0; outside = 0; pieces = 0; crossings = 0;
              dangling = 0; walk_rings = 0; islands = 0; lakes = 0; background = Land;
            };
          Record.set out SA.diagnostics (if n > 0 then "no-rectangle" else "");
          Record.set out SA.messages []
      | Some (r : Clip.rect) ->
          let res = CL.sea r ways in
          Record.set out SA.min_lon r.xmin;
          Record.set out SA.min_lat r.ymin;
          Record.set out SA.max_lon r.xmax;
          Record.set out SA.max_lat r.ymax;
          set_multi_polygon out res.sea;
          stats res.stats;
          Record.set out SA.diagnostics
            (List.map CL.kind res.diagnostics |> List.sort_uniq compare |> String.concat ",");
          Record.set out SA.messages
            (List.filteri (fun i _ -> i < max_messages) res.diagnostics
            |> List.map (Format.asprintf "%a" CL.pp_diagnostic)))

(* The union of one query only forgets the unique key of the [group_by] (the empty key):
   a stored table with an empty unique key cannot be read back ("manifest: empty key"),
   an engine bug worked around here. *)
let assembly ?extract ~coastlines () =
  Q.union [ Q.scan coastlines |> Q.group_by [] [ sea_udf extract ] ]

(* ---- Pieces ---- *)

(* The pieces before their bounding box and Hilbert key. *)
module Pieces = struct
  let def = Table.define "sea_pieces"
  let osm_type = Table.string def "osm_type"
  let osm_id = Table.int def "osm_id"
  let lons = Table.list def Type.int "lons"
  let lats = Table.list def Type.int "lats"
  let rings = Table.list def Type.int "rings"
  let polygons = Table.list def Type.int "polygons"
  let complete = Table.bool def "complete"
  let diagnostics = Table.string def "diagnostics"
  let tag_keys = Table.list def Type.string "tag_keys"
  let tag_values = Table.list def Type.string "tag_values"
end

let pieces ?(cell = default_cell) ~assembly () =
  let rows = ref [] in
  Q.scan assembly |> Q.iter_rows (fun row -> rows := row :: !rows);
  let parts, complete, diagnostics =
    match !rows with
    | [ row ] ->
        let get e = Row.get row e in
        let mp = Shapes.multi_polygon (get SA.lons) (get SA.lats) (get SA.rings) (get SA.polygons) in
        (List.map snd (CL.split ~cell mp), get SA.complete, get SA.diagnostics)
    | _ -> ([], true, "")
  in
  let each f = List.map f parts in
  let xs (mp : Geom.Multi_polygon.t) = Array.to_list (fst (Geom.Coords.to_arrays mp.coords)) in
  let ys (mp : Geom.Multi_polygon.t) = Array.to_list (snd (Geom.Coords.to_arrays mp.coords)) in
  let t =
    Table.build Pieces.def
      [
        Table.values Pieces.osm_type (each (fun _ -> "sea"));
        Table.values Pieces.osm_id (List.mapi (fun i _ -> i + 1) parts);
        Table.values Pieces.lons (each xs);
        Table.values Pieces.lats (each ys);
        Table.values Pieces.rings (each (fun mp -> Array.to_list mp.Geom.Multi_polygon.rings));
        Table.values Pieces.polygons (each (fun mp -> Array.to_list mp.Geom.Multi_polygon.polygons));
        Table.values Pieces.complete (each (fun _ -> complete));
        Table.values Pieces.diagnostics (each (fun _ -> diagnostics));
        Table.values Pieces.tag_keys (each (fun _ -> [ "natural" ]));
        Table.values Pieces.tag_values (each (fun _ -> [ "sea" ]));
      ]
  in
  Q.scan t
  |> Shapes.with_bbox ~lons:Pieces.lons ~lats:Pieces.lats
  |> Q.select
       [
         Pieces.osm_type; Pieces.osm_id; Pieces.lons; Pieces.lats; Pieces.rings; Pieces.polygons;
         Pieces.complete; Pieces.diagnostics; Pieces.tag_keys; Pieces.tag_values; col "min_lon";
         col "min_lat"; col "max_lon"; col "max_lat"; col "hilbert";
       ]
  |> Q.order_by [ col "hilbert"; Pieces.osm_type; Pieces.osm_id ]
