open Engine
open Spatial_geom
module RA = Ring_assembly

module Assembled = struct
  let def = Table.define "assembled"
  let lons = Table.list def Type.int "lons"
  let lats = Table.list def Type.int "lats"
  let rings = Table.list def Type.int "rings"
  let polygons = Table.list def Type.int "polygons"
  let complete = Table.bool def "complete"
  let diagnostics = Table.string def "diagnostics"
end

let coords lons lats = Geom.Coords.of_arrays (Array.of_list lons) (Array.of_list lats)

let multi_polygon lons lats rings polygons =
  { Geom.Multi_polygon.coords = coords lons lats; rings = Array.of_list rings;
    polygons = Array.of_list polygons }

let diagnostic_kinds diagnostics =
  List.map
    (function
      | RA.Empty_member _ -> "empty-member"
      | Duplicate_member _ -> "duplicate-member"
      | Unclosed_chain _ -> "unclosed"
      | Degenerate_ring _ -> "degenerate"
      | Self_intersecting_ring _ -> "self-intersection"
      | Coincident_rings _ -> "coincident"
      | Role_mismatch _ -> "role-mismatch")
    diagnostics
  |> List.sort_uniq compare |> String.concat ","

let assemble ~way ~role ~first_node ~last_node ~lons ~lats ~complete =
  Agg.udf_record "assemble" Assembled.def
    [ way; role; first_node; last_node; lons; lats; complete ]
    (fun g out ->
      let column e = Group.column g e in
      let way = column way and role = column role in
      let first_node = column first_node and last_node = column last_node in
      let lons = column lons and lats = column lats and complete = column complete in
      let incomplete = ref false in
      let members =
        List.filter_map
          (fun i ->
            match (Slice.get_opt complete i, Slice.get_int_array_opt lons i) with
            | Some true, Some xs when Array.length xs > 0 ->
                Some
                  {
                    RA.way_id = Slice.get way i;
                    first_node = Slice.get first_node i;
                    last_node = Slice.get last_node i;
                    coords = Geom.Coords.of_arrays xs (Slice.get_int_array lats i);
                    role = RA.role_of_string (Option.value ~default:"" (Slice.get_opt role i));
                  }
            | _ ->
                incomplete := true;
                None)
          (List.init (Group.length g) Fun.id)
      in
      let polygons =
        match members with
        | [] -> Geom.Multi_polygon.empty
        | _ ->
            let result = RA.assemble (Array.of_list members) in
            Record.set out Assembled.diagnostics (diagnostic_kinds result.diagnostics);
            result.polygons
      in
      let xs, ys = Geom.Coords.to_arrays polygons.coords in
      Record.set_int_array out Assembled.lons xs;
      Record.set_int_array out Assembled.lats ys;
      Record.set_int_array out Assembled.rings polygons.rings;
      Record.set_int_array out Assembled.polygons polygons.polygons;
      Record.set out Assembled.complete (not !incomplete);
      if members = [] then Record.set out Assembled.diagnostics "")

let assemble_way ~way ~first_node ~last_node ~lons ~lats ~complete q =
  q
  |> Q.flat_map_batch ~at_most_one:true "assemble_way" Assembled.def
       [ way; first_node; last_node; lons; lats; complete ]
       (fun b ->
         let way_c = Batch.column b way in
         let first_c = Batch.column b first_node in
         let last_c = Batch.column b last_node in
         let lons_c = Batch.column b lons in
         let lats_c = Batch.column b lats in
         let complete_c = Batch.column b complete in
         fun row out ->
           Rows.add out (fun o ->
               match (Slice.get_opt complete_c row, Slice.get_int_array_opt lons_c row) with
               | Some true, Some xs when Array.length xs > 0 ->
                   let m =
                     {
                       RA.way_id = Slice.get way_c row;
                       first_node = Slice.get first_c row;
                       last_node = Slice.get last_c row;
                       coords = Geom.Coords.of_arrays xs (Slice.get_int_array lats_c row);
                       role = RA.Outer;
                     }
                   in
                   let result = RA.assemble [| m |] in
                   let polygons = result.polygons in
                   let pxs, pys = Geom.Coords.to_arrays polygons.coords in
                   Record.set_int_array o Assembled.lons pxs;
                   Record.set_int_array o Assembled.lats pys;
                   Record.set_int_array o Assembled.rings polygons.rings;
                   Record.set_int_array o Assembled.polygons polygons.polygons;
                   Record.set o Assembled.complete true;
                   Record.set o Assembled.diagnostics (diagnostic_kinds result.diagnostics)
               | _ ->
                   let polygons = Geom.Multi_polygon.empty in
                   let pxs, pys = Geom.Coords.to_arrays polygons.coords in
                   Record.set_int_array o Assembled.lons pxs;
                   Record.set_int_array o Assembled.lats pys;
                   Record.set_int_array o Assembled.rings polygons.rings;
                   Record.set_int_array o Assembled.polygons polygons.polygons;
                   Record.set o Assembled.complete false;
                   Record.set o Assembled.diagnostics ""))

(* ---- Measures ---- *)

let ints = Type.(list int)

let length_m lons lats =
  E.func2 "length_m" ints ints Type.float
    (fun lons lats -> Measure.length_m (coords lons lats))
    lons lats

let area_m2 lons lats rings polygons =
  E.func "area_m2" Type.float
    [ (ints, lons); (ints, lats); (ints, rings); (ints, polygons) ]
    (fun lons lats rings polygons ->
      Measure.multi_polygon_area_m2 (multi_polygon lons lats rings polygons))

(* ---- Bounding box and Hilbert key ---- *)

module Bbox = struct
  let def = Table.define "bbox"
  let min_lon = Table.int def "min_lon"
  let min_lat = Table.int def "min_lat"
  let max_lon = Table.int def "max_lon"
  let max_lat = Table.int def "max_lat"
  let hilbert = Table.int def "hilbert"
end

let with_bbox ~lons ~lats q =
  q
  |> Q.flat_map_batch ~at_most_one:true "bbox" Bbox.def [ lons; lats ] (fun b ->
         let lons_c = Batch.column b lons and lats_c = Batch.column b lats in
         fun row out ->
           Rows.add out (fun o ->
               match (Slice.int_list_min_max_opt lons_c row, Slice.int_list_min_max_opt lats_c row) with
               | Some (x0, x1), Some (y0, y1) ->
                   Record.set o Bbox.min_lon x0;
                   Record.set o Bbox.min_lat y0;
                   Record.set o Bbox.max_lon x1;
                   Record.set o Bbox.max_lat y1;
                   Record.set o Bbox.hilbert
                     (Spatial.Hilbert.of_lon_lat ((x0 + x1) / 2) ((y0 + y1) / 2))
               | Some (x0, x1), None ->
                   Record.set o Bbox.min_lon x0;
                   Record.set o Bbox.max_lon x1
               | None, Some (y0, y1) ->
                   Record.set o Bbox.min_lat y0;
                   Record.set o Bbox.max_lat y1
               | None, None -> ()))
