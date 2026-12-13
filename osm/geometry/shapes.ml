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

let diagnostic_kinds = function
  | [] -> ""
  | diagnostics ->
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
      |> List.sort_uniq String.compare |> String.concat ","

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
      if List.is_empty members then Record.set out Assembled.diagnostics "")

let empty_ints = [||]
let empty_zero = [| 0 |]
let one_poly = [| 0; 1 |]

let rev_in_place a n =
  let i = ref 0 and j = ref (n - 1) in
  while !i < !j do
    let tmp = Array.unsafe_get a !i in
    Array.unsafe_set a !i (Array.unsafe_get a !j);
    Array.unsafe_set a !j tmp;
    incr i;
    decr j
  done

let assemble_way ~way:_ ~first_node ~last_node ~lons ~lats ~complete q =
  q
  |> Q.flat_map_batch ~at_most_one:true "assemble_way" Assembled.def
       [ first_node; last_node; lons; lats; complete ]
       (fun b ->
         let first_v = Slice.Int.of_slice (Batch.column b first_node) in
         let last_v = Slice.Int.of_slice (Batch.column b last_node) in
         let lons_v = Slice.Int_list.of_slice (Batch.column b lons) in
         let lats_v = Slice.Int_list.of_slice (Batch.column b lats) in
         let lons_c = Batch.column b lons in
         let complete_v = Slice.Bool.of_slice (Batch.column b complete) in
         let xs_buf = ref (Array.make 64 0) and ys_buf = ref (Array.make 64 0) in
         let ring2 = [| 0; 0 |] in
         let emit_empty o ~complete ~diag =
           Record.set_int_array o Assembled.lons empty_ints;
           Record.set_int_array o Assembled.lats empty_ints;
           Record.set_int_array o Assembled.rings empty_zero;
           Record.set_int_array o Assembled.polygons empty_zero;
           Record.set o Assembled.complete complete;
           Record.set o Assembled.diagnostics diag
         in
         fun row out ->
           Rows.add out (fun o ->
               if Slice.Bool.is_null complete_v row || not (Slice.Bool.get complete_v row) || Slice.is_null lons_c row then
                 emit_empty o ~complete:false ~diag:""
               else
                 let lo = Slice.Int_list.row_start lons_v row and hi = Slice.Int_list.row_end lons_v row in
                 let len = hi - lo in
                 if len = 0 then emit_empty o ~complete:false ~diag:""
                 else if len < 2 then emit_empty o ~complete:true ~diag:"empty-member"
                 else if Slice.Int.get first_v row <> Slice.Int.get last_v row then
                   emit_empty o ~complete:true ~diag:"unclosed"
                 else begin
                   (* Single closed way: deduplicate directly from Bigarray into reusable
                      batch scratch arrays with zero per-row array allocations. *)
                   let x0 = Slice.Int_list.elem lons_v lo and y0 = Slice.Int_list.elem lats_v lo in
                   let stop = ref (hi - 1) in
                   while
                     !stop > lo
                     && Slice.Int_list.elem lons_v !stop = x0
                     && Slice.Int_list.elem lats_v !stop = y0
                   do
                     decr stop
                   done;
                   let cap = !stop - lo + 1 in
                   if cap > Array.length !xs_buf then begin
                     let ncap = ref (max 64 (Array.length !xs_buf)) in
                     while !ncap < cap do
                       ncap := 2 * !ncap
                     done;
                     xs_buf := Array.make !ncap 0;
                     ys_buf := Array.make !ncap 0
                   end;
                   let xs = !xs_buf and ys = !ys_buf in
                   Array.unsafe_set xs 0 x0;
                   Array.unsafe_set ys 0 y0;
                   let m = ref 1 in
                   for k = lo + 1 to !stop do
                     let x = Slice.Int_list.elem lons_v k and y = Slice.Int_list.elem lats_v k in
                     let prev = !m - 1 in
                     if x <> Array.unsafe_get xs prev || y <> Array.unsafe_get ys prev then begin
                       Array.unsafe_set xs !m x;
                       Array.unsafe_set ys !m y;
                       incr m
                     end
                   done;
                   let m = !m in
                   let sign = if m < 3 then 0 else Predicates.ring_sign_arrays xs ys m in
                   if sign = 0 then emit_empty o ~complete:true ~diag:"degenerate"
                   else begin
                     let self_int =
                       match Predicates.ring_self_intersects_arrays xs ys m with Some true -> true | _ -> false
                     in
                     if sign < 0 then begin
                       rev_in_place xs m;
                       rev_in_place ys m
                     end;
                     Array.unsafe_set ring2 1 m;
                     Record.set_int_subarray o Assembled.lons xs 0 m;
                     Record.set_int_subarray o Assembled.lats ys 0 m;
                     Record.set_int_subarray o Assembled.rings ring2 0 2;
                     Record.set_int_array o Assembled.polygons one_poly;
                     Record.set o Assembled.complete true;
                     Record.set o Assembled.diagnostics (if self_int then "self-intersection" else "")
                   end
                 end))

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
