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

let coords lons lats =
  Geom.Coords.of_arrays (Array.of_list lons) (Array.of_list lats)

let multi_polygon lons lats rings polygons =
  {
    Geom.Multi_polygon.coords = coords lons lats;
    rings = Array.of_list rings;
    polygons = Array.of_list polygons;
  }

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
      |> List.sort_uniq String.compare
      |> String.concat ","

let assemble ~way ~role ~first_node ~last_node ~lons ~lats ~complete =
  Agg.udf_record "assemble" Assembled.def
    [ way; role; first_node; last_node; lons; lats; complete ] (fun g out ->
      let column e = Group.column g e in
      let way = column way and role = column role in
      let first_node = column first_node and last_node = column last_node in
      let lons = column lons
      and lats = column lats
      and complete = column complete in
      let incomplete = ref false in
      let members =
        List.filter_map
          (fun i ->
            match
              (Slice.get_opt complete i, Slice.get_int_array_opt lons i)
            with
            | Some true, Some xs when Array.length xs > 0 ->
                Some
                  {
                    RA.way_id = Slice.get way i;
                    first_node = Slice.get first_node i;
                    last_node = Slice.get last_node i;
                    coords =
                      Geom.Coords.of_arrays xs (Slice.get_int_array lats i);
                    role =
                      RA.role_of_string
                        (Option.value ~default:"" (Slice.get_opt role i));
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
            Record.set out Assembled.diagnostics
              (diagnostic_kinds result.diagnostics);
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
       [ first_node; last_node; lons; lats; complete ] (fun b out ->
         let first_v = Slice.Int.of_slice (Batch.column b first_node) in
         let last_v = Slice.Int.of_slice (Batch.column b last_node) in
         let lons_v = Slice.Int_list.of_slice (Batch.column b lons) in
         let lats_v = Slice.Int_list.of_slice (Batch.column b lats) in
         let lons_c = Batch.column b lons in
         let complete_v = Slice.Bool.of_slice (Batch.column b complete) in
         let xs_buf = ref (Array.make 64 0)
         and ys_buf = ref (Array.make 64 0) in
         let ring2 = [| 0; 0 |] in
         let emit_empty o ~complete ~diag =
           Record.set_int_array o Assembled.lons empty_ints;
           Record.set_int_array o Assembled.lats empty_ints;
           Record.set_int_array o Assembled.rings empty_zero;
           Record.set_int_array o Assembled.polygons empty_zero;
           Record.set_bool o Assembled.complete complete;
           Record.set_string o Assembled.diagnostics diag
         in
         fun row ->
           let o = Rows.record out in
           if
             Slice.Bool.is_null complete_v row
             || (not (Slice.Bool.get complete_v row))
             || Slice.is_null lons_c row
           then emit_empty o ~complete:false ~diag:""
           else
             let lo = Slice.Int_list.row_start lons_v row
             and hi = Slice.Int_list.row_end lons_v row
             and la_lo = Slice.Int_list.row_start lats_v row in
             let len = hi - lo in
             if len = 0 then emit_empty o ~complete:false ~diag:""
             else if len < 2 then
               emit_empty o ~complete:true ~diag:"empty-member"
             else if Slice.Int.get first_v row <> Slice.Int.get last_v row then
               emit_empty o ~complete:true ~diag:"unclosed"
             else begin
               (* Single closed way: deduplicate directly from Bigarray into reusable
                  batch scratch arrays with zero per-row array allocations. *)
               let x0 = Slice.Int_list.elem lons_v lo
               and y0 = Slice.Int_list.elem lats_v la_lo in
               let stop = ref (hi - 1) in
               while
                 !stop > lo
                 && Slice.Int_list.elem lons_v !stop = x0
                 && Slice.Int_list.elem lats_v (la_lo + (!stop - lo)) = y0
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
                 let x = Slice.Int_list.elem lons_v k
                 and y = Slice.Int_list.elem lats_v (la_lo + (k - lo)) in
                 let prev = !m - 1 in
                 if
                   x <> Array.unsafe_get xs prev
                   || y <> Array.unsafe_get ys prev
                 then begin
                   Array.unsafe_set xs !m x;
                   Array.unsafe_set ys !m y;
                   incr m
                 end
               done;
               let m = !m in
               let sign =
                 if m < 3 then 0 else Predicates.ring_sign_arrays xs ys m
               in
               if sign = 0 then emit_empty o ~complete:true ~diag:"degenerate"
               else begin
                 let self_int =
                   match Predicates.ring_self_intersects_arrays xs ys m with
                   | Some true -> true
                   | _ -> false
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
                 Record.set_bool o Assembled.complete true;
                 Record.set_string o Assembled.diagnostics
                   (if self_int then "self-intersection" else "")
               end
             end;
             Rows.commit out)

module Assembled_polygon = struct
  let def = Table.define "assembled_polygon"
  let lons = Table.list def Type.int "lons"
  let lats = Table.list def Type.int "lats"
  let rings = Table.list def Type.int "rings"
  let polygons = Table.list def Type.int "polygons"
  let complete = Table.bool def "complete"
  let diagnostics = Table.string def "diagnostics"
  let min_lon = Table.int def "min_lon"
  let min_lat = Table.int def "min_lat"
  let max_lon = Table.int def "max_lon"
  let max_lat = Table.int def "max_lat"
  let hilbert = Table.int def "hilbert"
end

let[@inline] ensure_coord_bufs xs_buf ys_buf cap =
  if cap > Array.length !xs_buf then begin
    let ncap = ref (max 64 (Array.length !xs_buf)) in
    while !ncap < cap do
      ncap := 2 * !ncap
    done;
    xs_buf := Array.make !ncap 0;
    ys_buf := Array.make !ncap 0
  end

let assemble_way_row ~first_v ~last_v ~lons_v ~lats_v ~lons_c ~complete_v
    ~xs_buf ~ys_buf ~ring2 out row =
  if
    Slice.Bool.is_null complete_v row
    || (not (Slice.Bool.get complete_v row))
    || Slice.is_null lons_c row
  then ()
  else
    let lo = Slice.Int_list.row_start lons_v row
    and hi = Slice.Int_list.row_end lons_v row in
    let len = hi - lo in
    if len < 3 || Slice.Int.get first_v row <> Slice.Int.get last_v row then ()
    else
      let mn_x = ref 0
      and mx_x = ref 0
      and mn_y = ref 0
      and mx_y = ref 0
      and m = ref 0 in
      (match (Slice.Int_list.elems lons_v, Slice.Int_list.elems lats_v) with
      | Slice.Int_list.I32 xa, Slice.Int_list.I32 ya
        when Slice.Int_list.row_start lats_v row = lo ->
          let x0 = Int32.to_int (Bigarray.Array1.unsafe_get xa lo)
          and y0 = Int32.to_int (Bigarray.Array1.unsafe_get ya lo) in
          let stop = ref (hi - 1) in
          while
            !stop > lo
            && Int32.to_int (Bigarray.Array1.unsafe_get xa !stop) = x0
            && Int32.to_int (Bigarray.Array1.unsafe_get ya !stop) = y0
          do
            decr stop
          done;
          let cap = !stop - lo + 1 in
          ensure_coord_bufs xs_buf ys_buf cap;
          let xs = !xs_buf and ys = !ys_buf in
          Array.unsafe_set xs 0 x0;
          Array.unsafe_set ys 0 y0;
          let bx0 = ref x0 and bx1 = ref x0 and by0 = ref y0 and by1 = ref y0 in
          let w = ref 1 in
          for k = lo + 1 to !stop do
            let x = Int32.to_int (Bigarray.Array1.unsafe_get xa k)
            and y = Int32.to_int (Bigarray.Array1.unsafe_get ya k) in
            let prev = !w - 1 in
            if x <> Array.unsafe_get xs prev || y <> Array.unsafe_get ys prev
            then begin
              Array.unsafe_set xs !w x;
              Array.unsafe_set ys !w y;
              if x < !bx0 then bx0 := x;
              if x > !bx1 then bx1 := x;
              if y < !by0 then by0 := y;
              if y > !by1 then by1 := y;
              incr w
            end
          done;
          mn_x := !bx0;
          mx_x := !bx1;
          mn_y := !by0;
          mx_y := !by1;
          m := !w
      | _ ->
          let la_lo = Slice.Int_list.row_start lats_v row in
          let x0 = Slice.Int_list.elem lons_v lo
          and y0 = Slice.Int_list.elem lats_v la_lo in
          let stop = ref (hi - 1) in
          while
            !stop > lo
            && Slice.Int_list.elem lons_v !stop = x0
            && Slice.Int_list.elem lats_v (la_lo + (!stop - lo)) = y0
          do
            decr stop
          done;
          let cap = !stop - lo + 1 in
          ensure_coord_bufs xs_buf ys_buf cap;
          let xs = !xs_buf and ys = !ys_buf in
          Array.unsafe_set xs 0 x0;
          Array.unsafe_set ys 0 y0;
          let bx0 = ref x0 and bx1 = ref x0 and by0 = ref y0 and by1 = ref y0 in
          let w = ref 1 in
          for k = lo + 1 to !stop do
            let x = Slice.Int_list.elem lons_v k
            and y = Slice.Int_list.elem lats_v (la_lo + (k - lo)) in
            let prev = !w - 1 in
            if x <> Array.unsafe_get xs prev || y <> Array.unsafe_get ys prev
            then begin
              Array.unsafe_set xs !w x;
              Array.unsafe_set ys !w y;
              if x < !bx0 then bx0 := x;
              if x > !bx1 then bx1 := x;
              if y < !by0 then by0 := y;
              if y > !by1 then by1 := y;
              incr w
            end
          done;
          mn_x := !bx0;
          mx_x := !bx1;
          mn_y := !by0;
          mx_y := !by1;
          m := !w);
      let m = !m in
      if m >= 3 then begin
        let xs = !xs_buf and ys = !ys_buf in
        let bx0 = !mn_x and bx1 = !mx_x and by0 = !mn_y and by1 = !mx_y in
        let small_box =
          bx1 - bx0 < 1_000_000_000 && by1 - by0 < 1_000_000_000
        in
        let sign, self_int =
          if m = 3 && small_box then
            let x0 = Array.unsafe_get xs 0 and y0 = Array.unsafe_get ys 0 in
            let c =
              ((Array.unsafe_get xs 1 - x0) * (Array.unsafe_get ys 2 - y0))
              - ((Array.unsafe_get ys 1 - y0) * (Array.unsafe_get xs 2 - x0))
            in
            if c > 0 then (1, false)
            else if c < 0 then (-1, false)
            else (0, false)
          else if m = 4 && small_box then
            let x0 = Array.unsafe_get xs 0
            and y0 = Array.unsafe_get ys 0
            and x1 = Array.unsafe_get xs 1
            and y1 = Array.unsafe_get ys 1
            and x2 = Array.unsafe_get xs 2
            and y2 = Array.unsafe_get ys 2
            and x3 = Array.unsafe_get xs 3
            and y3 = Array.unsafe_get ys 3 in
            let dx0 = x1 - x0 and dy0 = y1 - y0 in
            let dx1 = x2 - x1 and dy1 = y2 - y1 in
            let dx2 = x3 - x2 and dy2 = y3 - y2 in
            let dx3 = x0 - x3 and dy3 = y0 - y3 in
            let c0 = (dx0 * dy1) - (dy0 * dx1) in
            let c1 = (dx1 * dy2) - (dy1 * dx2) in
            let c2 = (dx2 * dy3) - (dy2 * dx3) in
            let c3 = (dx3 * dy0) - (dy3 * dx0) in
            if c0 > 0 && c1 > 0 && c2 > 0 && c3 > 0 then (1, false)
            else if c0 < 0 && c1 < 0 && c2 < 0 && c3 < 0 then (-1, false)
            else
              let s = Predicates.ring_sign_arrays xs ys m in
              if s = 0 then (0, false)
              else
                let si =
                  match Predicates.ring_self_intersects_arrays xs ys m with
                  | Some true -> true
                  | _ -> false
                in
                (s, si)
          else
            let s = Predicates.ring_sign_arrays xs ys m in
            if s = 0 then (0, false)
            else
              let si =
                match Predicates.ring_self_intersects_arrays xs ys m with
                | Some true -> true
                | _ -> false
              in
              (s, si)
        in
        if sign <> 0 then begin
          if sign < 0 then begin
            rev_in_place xs m;
            rev_in_place ys m
          end;
          Array.unsafe_set ring2 1 m;
          let o = Rows.record out in
          Record.set_int_subarray o Assembled_polygon.lons xs 0 m;
          Record.set_int_subarray o Assembled_polygon.lats ys 0 m;
          Record.set_int_subarray o Assembled_polygon.rings ring2 0 2;
          Record.set_int_array o Assembled_polygon.polygons one_poly;
          Record.set_bool o Assembled_polygon.complete true;
          Record.set_string o Assembled_polygon.diagnostics
            (if self_int then "self-intersection" else "");
          Record.set_int o Assembled_polygon.min_lon bx0;
          Record.set_int o Assembled_polygon.min_lat by0;
          Record.set_int o Assembled_polygon.max_lon bx1;
          Record.set_int o Assembled_polygon.max_lat by1;
          Record.set_int o Assembled_polygon.hilbert
            (Spatial.Hilbert.of_lon_lat ((bx0 + bx1) / 2) ((by0 + by1) / 2));
          Rows.commit out
        end
      end

let assemble_way_polygon ~first_node ~last_node ~lons ~lats ~complete q =
  q
  |> Q.flat_map_batch ~at_most_one:true "assemble_way_polygon"
       Assembled_polygon.def [ first_node; last_node; lons; lats; complete ]
       (fun b out ->
         let first_v = Slice.Int.of_slice (Batch.column b first_node) in
         let last_v = Slice.Int.of_slice (Batch.column b last_node) in
         let lons_c = Batch.column b lons in
         let lons_v = Slice.Int_list.of_slice lons_c in
         let lats_v = Slice.Int_list.of_slice (Batch.column b lats) in
         let complete_v = Slice.Bool.of_slice (Batch.column b complete) in
         let xs_buf = ref (Array.make 64 0)
         and ys_buf = ref (Array.make 64 0) in
         let ring2 = [| 0; 0 |] in
         fun row ->
           assemble_way_row ~first_v ~last_v ~lons_v ~lats_v ~lons_c ~complete_v
             ~xs_buf ~ys_buf ~ring2 out row)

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
  |> Q.flat_map_batch ~at_most_one:true "bbox" Bbox.def [ lons; lats ]
       (fun b out ->
         let lons_c = Batch.column b lons and lats_c = Batch.column b lats in
         let lons_v = Slice.Int_list.of_slice lons_c
         and lats_v = Slice.Int_list.of_slice lats_c in
         let lons_e = Slice.Int_list.elems lons_v
         and lats_e = Slice.Int_list.elems lats_v in
         let x0 = ref 0 and x1 = ref 0 and y0 = ref 0 and y1 = ref 0 in
         let[@inline] row_min_max c v e row out_mn out_mx =
           let lo = Slice.Int_list.row_start v row
           and hi = Slice.Int_list.row_end v row in
           let len = hi - lo in
           if len <= 0 then false
           else if len >= 16 then
             match Slice.int_list_min_max_opt c row with
             | Some (mn, mx) ->
                 out_mn := mn;
                 out_mx := mx;
                 true
             | None -> false
           else
             match e with
             | Slice.Int_list.I32 a ->
                 let v0 = Int32.to_int (Bigarray.Array1.unsafe_get a lo) in
                 let mn = ref v0 and mx = ref v0 in
                 for k = lo + 1 to hi - 1 do
                   let x = Int32.to_int (Bigarray.Array1.unsafe_get a k) in
                   if x < !mn then mn := x;
                   if x > !mx then mx := x
                 done;
                 out_mn := !mn;
                 out_mx := !mx;
                 true
             | Slice.Int_list.I64 a ->
                 let v0 = Int64.to_int (Bigarray.Array1.unsafe_get a lo) in
                 let mn = ref v0 and mx = ref v0 in
                 for k = lo + 1 to hi - 1 do
                   let x = Int64.to_int (Bigarray.Array1.unsafe_get a k) in
                   if x < !mn then mn := x;
                   if x > !mx then mx := x
                 done;
                 out_mn := !mn;
                 out_mx := !mx;
                 true
         in
         fun row ->
           let o = Rows.record out in
           let has_x = row_min_max lons_c lons_v lons_e row x0 x1 in
           let has_y = row_min_max lats_c lats_v lats_e row y0 y1 in
           if has_x && has_y then begin
             let mn_x = !x0 and mx_x = !x1 and mn_y = !y0 and mx_y = !y1 in
             Record.set_int o Bbox.min_lon mn_x;
             Record.set_int o Bbox.min_lat mn_y;
             Record.set_int o Bbox.max_lon mx_x;
             Record.set_int o Bbox.max_lat mx_y;
             Record.set_int o Bbox.hilbert
               (Spatial.Hilbert.of_lon_lat
                  ((mn_x + mx_x) / 2)
                  ((mn_y + mx_y) / 2))
           end
           else if has_x then begin
             Record.set_int o Bbox.min_lon !x0;
             Record.set_int o Bbox.max_lon !x1
           end
           else if has_y then begin
             Record.set_int o Bbox.min_lat !y0;
             Record.set_int o Bbox.max_lat !y1
           end;
           Rows.commit out)
