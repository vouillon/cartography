open Engine
open Map_format
module P = Osm_geometry.Feature_tables.Polygons
module String_tbl = Hashtbl.Make (String)

type region = {
  id : int;
  name : string;
  level : int;
  min_lon : float;
  min_lat : float;
  max_lon : float;
  max_lat : float;
  rings : (float * float) array list;
}

let deg_of_e7 v = float v *. 1e-7

(* Iterative Douglas-Peucker simplification on a closed ring in lon/lat degrees
   (scaled by cos(mid_lat) on longitude so distances are roughly isotropic). *)
let simplify_ring ~tol_deg ~cos_lat (pts : (float * float) array) =
  let n = Array.length pts in
  if n <= 4 then pts
  else
    let tol2 = tol_deg *. tol_deg in
    let keep = Array.make n false in
    keep.(0) <- true;
    keep.(n - 1) <- true;
    let run_dp a0 b0 =
      let rec loop = function
        | [] -> ()
        | (a, b) :: rest ->
            if b - a > 1 then begin
              let ax, ay = pts.(a) and bx, by = pts.(b) in
              let dx = (bx -. ax) *. cos_lat and dy = by -. ay in
              let len2 = (dx *. dx) +. (dy *. dy) in
              let best_i = ref (-1) and best_d2 = ref tol2 in
              for i = a + 1 to b - 1 do
                let px, py = pts.(i) in
                let vx = (px -. ax) *. cos_lat and vy = py -. ay in
                let d2 =
                  if len2 <=. 1e-18 then (vx *. vx) +. (vy *. vy)
                  else
                    let t =
                      Float.max 0.
                        (Float.min 1. (((vx *. dx) +. (vy *. dy)) /. len2))
                    in
                    let ex = vx -. (t *. dx) and ey = vy -. (t *. dy) in
                    (ex *. ex) +. (ey *. ey)
                in
                if d2 >. !best_d2 then begin
                  best_d2 := d2;
                  best_i := i
                end
              done;
              if !best_i >= 0 then begin
                keep.(!best_i) <- true;
                loop ((a, !best_i) :: (!best_i, b) :: rest)
              end
              else loop rest
            end
            else loop rest
      in
      loop [ (a0, b0) ]
    in
    (* Split closed ring at the point farthest from pts.(0) so DP works cleanly. *)
    let x0, y0 = pts.(0) in
    let far_i = ref (n / 2) and far_d2 = ref (-1.) in
    for i = 1 to n - 2 do
      let x, y = pts.(i) in
      let dx = (x -. x0) *. cos_lat and dy = y -. y0 in
      let d2 = (dx *. dx) +. (dy *. dy) in
      if d2 >. !far_d2 then begin
        far_d2 := d2;
        far_i := i
      end
    done;
    keep.(!far_i) <- true;
    run_dp 0 !far_i;
    run_dp !far_i (n - 1);
    let out = ref [] in
    for i = 0 to n - 1 do
      if keep.(i) then out := pts.(i) :: !out
    done;
    Array.of_list (List.rev !out)

let extract ~(frame : Map_pack.frame) (t : Build.tables) =
  let f_x0 = frame.min_x and f_y0 = frame.min_y in
  let f_x1 = frame.max_x and f_y1 = frame.max_y in
  let f_ox = frame.origin_x and f_oy = frame.origin_y in
  (* Phase 1: identify admin level 2/4/6 polygons from cached classes or a
     tags-only scan so geometry columns are never decompressed for >99.99% of rows. *)
  let poly_len = Table.length t.polygons in
  let admin_table, owned_mask =
    if poly_len = 0 then (None, None)
    else
      match Build.cached_polygon_classes t.polygons with
      | Some cls_ba ->
          let c_nat = Style.index "admin_national"
          and c_bnd = Style.index "admin_boundary"
          and c_loc = Style.index "admin_local" in
          ( Some
              (fst
                 (Table.with_int8_column t.polygons ~name:"region_admin" cls_ba
                    ~decode:Build.poly_decode_style
                    ~keep:(fun c -> c = c_nat || c = c_bnd || c = c_loc)
                    ())),
            None )
      | None ->
          let mask = Engine_buffer.create Engine_buffer.uint8 poly_len in
          let hits = ref 0 and row_idx = ref 0 in
          Q.scan t.polygons
          |> Q.select [ P.tag_keys; P.tag_values ]
          |> Q.iter_batches (fun b ->
              let n = Batch.length b in
              let kc =
                Slice.String_list_codes.of_slice (Batch.column b P.tag_keys)
              and vc =
                Slice.String_list_codes.of_slice (Batch.column b P.tag_values)
              in
              let k_boundary = Slice.String_list_codes.find_code kc "boundary"
              and k_admin_level =
                Slice.String_list_codes.find_code kc "admin_level"
              and k_name = Slice.String_list_codes.find_code kc "name"
              and v_admin =
                Slice.String_list_codes.find_code vc "administrative"
              in
              if
                k_boundary >= 0 && k_admin_level >= 0 && k_name >= 0
                && v_admin >= 0
              then
                let v_2 = Slice.String_list_codes.find_code vc "2"
                and v_4 = Slice.String_list_codes.find_code vc "4"
                and v_6 = Slice.String_list_codes.find_code vc "6" in
                if v_2 >= 0 || v_4 >= 0 || v_6 >= 0 then
                  for row = 0 to n - 1 do
                    let k0 = Slice.String_list_codes.row_start kc row
                    and k1 = Slice.String_list_codes.row_end kc row
                    and v0 = Slice.String_list_codes.row_start vc row in
                    let is_admin = ref false
                    and ok_lv = ref false
                    and has_name = ref false in
                    for j = 0 to k1 - k0 - 1 do
                      let k = Slice.String_list_codes.code kc (k0 + j) in
                      if k = k_boundary then
                        begin if
                          Slice.String_list_codes.code vc (v0 + j) = v_admin
                        then is_admin := true
                        end
                      else if k = k_admin_level then begin
                        let v = Slice.String_list_codes.code vc (v0 + j) in
                        if
                          (v_2 >= 0 && v = v_2)
                          || (v_4 >= 0 && v = v_4)
                          || (v_6 >= 0 && v = v_6)
                        then ok_lv := true
                      end
                      else if k = k_name then has_name := true
                    done;
                    let keep =
                      if !is_admin && !ok_lv && !has_name then begin
                        incr hits;
                        1
                      end
                      else 0
                    in
                    mask.{!row_idx + row} <- keep
                  done
                else
                  for row = 0 to n - 1 do
                    mask.{!row_idx + row} <- 0
                  done
              else
                for row = 0 to n - 1 do
                  mask.{!row_idx + row} <- 0
                done;
              row_idx := !row_idx + n);
          if !hits = 0 then (
            ignore (Engine_buffer.try_destroy mask);
            (None, None))
          else
            ( Some
                (fst
                   (Table.with_int8_column t.polygons ~name:"region_admin" mask
                      ~decode:Fun.id
                      ~keep:(fun v -> v <> 0)
                      ())),
              Some mask )
  in
  let found = ref [] in
  (match admin_table with
  | None -> ()
  | Some tbl ->
      Q.scan tbl
      |> Q.select
           [
             P.osm_id;
             P.tag_keys;
             P.tag_values;
             P.min_lon;
             P.min_lat;
             P.max_lon;
             P.max_lat;
             P.lons;
             P.lats;
             P.rings;
             P.polygons;
           ]
      |> Q.iter_batches (fun b ->
          let n = Batch.length b in
          let id_c = Slice.Int.of_slice (Batch.column b P.osm_id) in
          let kc =
            Slice.String_list_codes.of_slice (Batch.column b P.tag_keys)
          in
          let vc =
            Slice.String_list_codes.of_slice (Batch.column b P.tag_values)
          in
          let x0_c = Slice.Int.of_slice (Batch.column b P.min_lon)
          and y0_c = Slice.Int.of_slice (Batch.column b P.min_lat)
          and x1_c = Slice.Int.of_slice (Batch.column b P.max_lon)
          and y1_c = Slice.Int.of_slice (Batch.column b P.max_lat) in
          let lons_c = Batch.column b P.lons
          and lats_c = Batch.column b P.lats
          and rings_c = Batch.column b P.rings
          and polys_c = Batch.column b P.polygons in
          let k_boundary = Slice.String_list_codes.find_code kc "boundary"
          and k_admin_level = Slice.String_list_codes.find_code kc "admin_level"
          and k_name = Slice.String_list_codes.find_code kc "name"
          and v_admin = Slice.String_list_codes.find_code vc "administrative" in
          if
            k_boundary >= 0 && k_admin_level >= 0 && k_name >= 0 && v_admin >= 0
          then
            for row = 0 to n - 1 do
              let k0 = Slice.String_list_codes.row_start kc row
              and k1 = Slice.String_list_codes.row_end kc row
              and v0 = Slice.String_list_codes.row_start vc row in
              let is_admin = ref false
              and lv_code = ref (-1)
              and name_code = ref (-1) in
              for j = 0 to k1 - k0 - 1 do
                let k = Slice.String_list_codes.code kc (k0 + j) in
                if k = k_boundary then
                  begin if Slice.String_list_codes.code vc (v0 + j) = v_admin
                  then is_admin := true
                  end
                else if k = k_admin_level then (
                  if !lv_code < 0 then
                    lv_code := Slice.String_list_codes.code vc (v0 + j))
                else if k = k_name then
                  if !name_code < 0 then
                    name_code := Slice.String_list_codes.code vc (v0 + j)
              done;
              if !is_admin && !lv_code >= 0 && !name_code >= 0 then
                let lv_s = Slice.String_list_codes.get_string vc !lv_code in
                match int_of_string_opt lv_s with
                | Some level when level = 2 || level = 4 || level = 6 ->
                    let name =
                      String.trim
                        (Slice.String_list_codes.get_string vc !name_code)
                    in
                    if String.length name > 0 then begin
                      let min_lon = deg_of_e7 (Slice.Int.get x0_c row)
                      and min_lat = deg_of_e7 (Slice.Int.get y0_c row)
                      and max_lon = deg_of_e7 (Slice.Int.get x1_c row)
                      and max_lat = deg_of_e7 (Slice.Int.get y1_c row) in
                      let mx0 = Mercator.x_of_lon min_lon -. f_ox
                      and my0 = Mercator.y_of_lat min_lat -. f_oy
                      and mx1 = Mercator.x_of_lon max_lon -. f_ox
                      and my1 = Mercator.y_of_lat max_lat -. f_oy in
                      let area = Float.max 1. ((mx1 -. mx0) *. (my1 -. my0)) in
                      let ix0 = Float.max mx0 f_x0
                      and iy0 = Float.max my0 f_y0 in
                      let ix1 = Float.min mx1 f_x1
                      and iy1 = Float.min my1 f_y1 in
                      let overlap =
                        if ix1 >. ix0 && iy1 >. iy0 then
                          (ix1 -. ix0) *. (iy1 -. iy0)
                        else 0.
                      in
                      (* Keep regions meaningfully inside this map's extent (exclude clipped
                     neighbouring regions along extract borders). *)
                      if overlap /. area >=. 0.4 then begin
                        let lons = Slice.get_int_array lons_c row
                        and lats = Slice.get_int_array lats_c row
                        and rings = Slice.get_int_array rings_c row
                        and polys = Slice.get_int_array polys_c row in
                        let span =
                          Float.max (max_lon -. min_lon) (max_lat -. min_lat)
                        in
                        let tol_deg = Float.max 0.002 (span *. 0.008) in
                        let cos_lat =
                          Float.max 0.1
                            (Float.cos
                               ((min_lat +. max_lat) *. 0.5 *. Float.pi /. 180.))
                        in
                        let n_polys = max 0 (Array.length polys - 1) in
                        let outer_rings = ref [] in
                        for p = 0 to n_polys - 1 do
                          let r_idx = polys.(p) in
                          if r_idx >= 0 && r_idx + 1 < Array.length rings then begin
                            let v_start = rings.(r_idx)
                            and v_end = rings.(r_idx + 1) in
                            let rlen = v_end - v_start in
                            if rlen >= 4 then begin
                              let pts =
                                Array.init rlen (fun i ->
                                    ( deg_of_e7 lons.(v_start + i),
                                      deg_of_e7 lats.(v_start + i) ))
                              in
                              let rx0 = ref infinity
                              and ry0 = ref infinity
                              and rx1 = ref neg_infinity
                              and ry1 = ref neg_infinity in
                              Array.iter
                                (fun (x, y) ->
                                  if x <. !rx0 then rx0 := x;
                                  if y <. !ry0 then ry0 := y;
                                  if x >. !rx1 then rx1 := x;
                                  if y >. !ry1 then ry1 := y)
                                pts;
                              let r_area = (!rx1 -. !rx0) *. (!ry1 -. !ry0) in
                              let simp = simplify_ring ~tol_deg ~cos_lat pts in
                              if Array.length simp >= 4 then
                                outer_rings := (r_area, simp) :: !outer_rings
                            end
                          end
                        done;
                        let outer_rings =
                          List.sort
                            (fun (a, _) (b, _) -> Float.compare b a)
                            !outer_rings
                        in
                        let max_r_area =
                          match outer_rings with (a, _) :: _ -> a | [] -> 0.
                        in
                        let kept_rings =
                          List.filter_map
                            (fun (a, r) ->
                              if a >=. max_r_area *. 0.02 then Some r else None)
                            outer_rings
                        in
                        if not (List.is_empty kept_rings) then
                          found :=
                            ( area,
                              {
                                id = Slice.Int.get id_c row;
                                name;
                                level;
                                min_lon;
                                min_lat;
                                max_lon;
                                max_lat;
                                rings = kept_rings;
                              } )
                            :: !found
                      end
                    end
                | _ -> ()
            done));
  (* Deduplicate by (level, name), keeping the largest polygon. *)
  Option.iter (fun m -> ignore (Engine_buffer.try_destroy m)) owned_mask;
  let by_key = String_tbl.create 32 in
  List.iter
    (fun (area, r) ->
      let k = Printf.sprintf "%d:%s" r.level r.name in
      match String_tbl.find_opt by_key k with
      | Some (prev_a, _) when prev_a >=. area -> ()
      | _ -> String_tbl.replace by_key k (area, r))
    !found;
  let all =
    String_tbl.fold (fun _ (_, r) acc -> r :: acc) by_key []
    |> List.sort (fun a b ->
        let c = Int.compare a.level b.level in
        if c <> 0 then c else String.compare a.name b.name)
  in
  (* For a single-country extract with finer sub-regions (4 or 6), drop the
     single enclosing level-2 country polygon; for multi-country / continental /
     Planet extracts, keep level-2 countries (and drop level-6 when > 2000
     regions so .regions.json stays compact for the browser). Tiny ones beside a
     large one do not count: enclaves and micro-states in the extract of a country
     (Llivia, given as Spain, and Monaco in that of France). *)
  let n_level2 =
    let size r = (r.max_lon -. r.min_lon) *. (r.max_lat -. r.min_lat) in
    let sizes =
      List.filter_map (fun r -> if r.level = 2 then Some (size r) else None) all
    in
    let largest = List.fold_left Float.max 0. sizes in
    List.length (List.filter (fun a -> a >=. 0.001 *. largest) sizes)
  in
  let has_sub = List.exists (fun r -> r.level = 4 || r.level = 6) all in
  if n_level2 > 1 then
    if List.length all > 2000 then List.filter (fun r -> r.level <> 6) all
    else all
  else if has_sub then List.filter (fun r -> r.level <> 2) all
  else all

let json_escape s =
  let b = Buffer.create (String.length s + 4) in
  String.iter
    (function
      | '"' -> Buffer.add_string b "\\\""
      | '\\' -> Buffer.add_string b "\\\\"
      | '\n' -> Buffer.add_string b "\\n"
      | '\r' -> Buffer.add_string b "\\r"
      | '\t' -> Buffer.add_string b "\\t"
      | c when Char.code c < 32 -> Printf.bprintf b "\\u%04x" (Char.code c)
      | c -> Buffer.add_char b c)
    s;
  Buffer.contents b

let write_json ~frame tables path =
  let rs = extract ~frame tables in
  Out_channel.with_open_bin path (fun oc ->
      let b = Buffer.create 65536 in
      let flush () =
        if Buffer.length b >= 65536 then begin
          Buffer.output_buffer oc b;
          Buffer.clear b
        end
      in
      Buffer.add_string b "{\"version\":1,\"regions\":[";
      List.iteri
        (fun i r ->
          if i > 0 then Buffer.add_char b ',';
          Printf.bprintf b
            "{\"id\":%d,\"name\":\"%s\",\"level\":%d,\"box\":[%.4f,%.4f,%.4f,%.4f],\"rings\":["
            r.id (json_escape r.name) r.level r.min_lon r.min_lat r.max_lon
            r.max_lat;
          List.iteri
            (fun j ring ->
              if j > 0 then Buffer.add_char b ',';
              Buffer.add_char b '[';
              Array.iteri
                (fun k (lon, lat) ->
                  if k > 0 then Buffer.add_char b ',';
                  Printf.bprintf b "[%.4f,%.4f]" lon lat)
                ring;
              Buffer.add_char b ']')
            r.rings;
          Buffer.add_string b "]}";
          flush ())
        rs;
      Buffer.add_string b "]}\n";
      Buffer.output_buffer oc b);
  List.length rs
