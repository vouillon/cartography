open Engine
module F = Osm_geometry.Feature_tables
module P = F.Polygons
module L = F.Lines
module C = Slice.String_list_codes

let def = Table.define "markings"
let cls = Table.int def "cls"
let bucket = Table.int def "bucket"
let osm_type = Table.string def "osm_type"
let osm_id = Table.int def "osm_id"
let lons = Table.list def Type.int "lons"
let lats = Table.list def Type.int "lats"
let parts = Table.list def Type.int "parts"
let polygons = Table.list def Type.int "polygons"
let min_lon = Table.int def "min_lon"
let min_lat = Table.int def "min_lat"
let max_lon = Table.int def "max_lon"
let max_lat = Table.int def "max_lat"
let hilbert = Table.int def "hilbert"

let empty () =
  Table.build def
    [
      Table.values cls [];
      Table.values bucket [];
      Table.values osm_type [];
      Table.values osm_id [];
      Table.values lons [];
      Table.values lats [];
      Table.values parts [];
      Table.values polygons [];
      Table.values min_lon [];
      Table.values min_lat [];
      Table.values max_lon [];
      Table.values max_lat [];
      Table.values hilbert [];
    ]
  |> Q.scan

(* Metres per 1e-7 degree of latitude, and of longitude at a latitude. *)
let lat_m = 0.0111132

let lon_m lat =
  0.01113195
  *. Float.max 1e-4 (Float.cos (float lat *. 1e-7 *. Float.pi /. 180.))

(* ---- Pitches ---- *)

(* The convex hull, counter-clockwise (Andrew's monotone chain). *)
let hull points =
  let p = Array.copy points in
  Array.sort
    (fun (x, y) (x', y') ->
      match Float.compare x x' with 0 -> Float.compare y y' | c -> c)
    p;
  let half p =
    Array.fold_left
      (fun h (x, y) ->
        let rec add = function
          | (x1, y1) :: ((x0, y0) :: _ as rest)
            when ((x1 -. x0) *. (y -. y0)) -. ((y1 -. y0) *. (x -. x0)) <=. 0.
            ->
              add rest
          | h -> (x, y) :: h
        in
        add h)
      [] p
    |> function
    | [] -> []
    | _ :: rest -> List.rev rest
  in
  let n = Array.length p in
  half p @ half (Array.init n (fun i -> p.(n - 1 - i)))

let ring_area p =
  let n = Array.length p in
  let s = ref 0. in
  for i = 0 to n - 1 do
    let x, y = p.(i) and x', y' = p.((i + 1) mod n) in
    s := !s +. ((x *. y') -. (x' *. y))
  done;
  Float.abs !s /. 2.

let rectangle ring =
  match hull ring with
  | [] | [ _ ] | [ _; _ ] -> None
  | first :: _ as h ->
      let rec edges = function
        | a :: (b :: _ as rest) -> (a, b) :: edges rest
        | [ a ] -> [ (a, first) ]
        | [] -> []
      in
      let around ((x0, y0), (x1, y1)) =
        let l = Float.hypot (x1 -. x0) (y1 -. y0) in
        let ux = (x1 -. x0) /. l and uy = (y1 -. y0) /. l in
        let extent f =
          List.fold_left
            (fun (lo, hi) p -> (Float.min lo (f p), Float.max hi (f p)))
            (infinity, neg_infinity) h
        in
        let a0, a1 = extent (fun (x, y) -> (x *. ux) +. (y *. uy))
        and b0, b1 = extent (fun (x, y) -> (y *. ux) -. (x *. uy)) in
        let a = (a0 +. a1) /. 2. and b = (b0 +. b1) /. 2. in
        let centre = ((a *. ux) -. (b *. uy), (a *. uy) +. (b *. ux)) in
        if a1 -. a0 >=. b1 -. b0 then (centre, (ux, uy), a1 -. a0, b1 -. b0)
        else (centre, (-.uy, ux), b1 -. b0, a1 -. a0)
      in
      let area (_, _, l, w) = l *. w in
      let best =
        List.fold_left
          (fun best e ->
            let r = around e in
            match best with
            | Some b when area b <=. area r -> best
            | _ -> Some r)
          None (edges h)
      in
      Option.bind best (fun r ->
          if ring_area ring >=. 0.9 *. area r then Some r else None)

let within lo hi x = x >=. lo && x <=. hi

let box l w =
  let l = l /. 2. and w = w /. 2. in
  [ (-.l, -.w); (l, -.w); (l, w); (-.l, w); (-.l, -.w) ]

(* From the angle [a0] to [a1], radians. *)
let arc (x, y) r a0 a1 =
  let n = max 4 (Float.to_int (Float.abs (a1 -. a0) /. 0.21)) in
  List.init (n + 1) (fun i ->
      let a = a0 +. ((a1 -. a0) *. float i /. float n) in
      (x +. (r *. Float.cos a), y +. (r *. Float.sin a)))

let circle r = arc (0., 0.) r 0. (2. *. Float.pi)
let across x w = [ (x, -.w /. 2.); (x, w /. 2.) ]

(* The same at both ends of the pitch: [line] is drawn for the end at +x. *)
let both lines = lines @ List.map (List.map (fun (x, y) -> (-.x, -.y))) lines

(* An area [depth] by [width] in front of the end line at [x]. *)
let area_at x depth width =
  let w = width /. 2. in
  [ (x, -.w); (x -. depth, -.w); (x -. depth, w); (x, w) ]

let half_pi = Float.pi /. 2.

let tennis =
  [
    box 23.77 10.97;
    [ (-11.885, 4.115); (11.885, 4.115) ];
    [ (-11.885, -4.115); (11.885, -4.115) ];
    across 6.4 8.23;
    across (-6.4) 8.23;
    [ (-6.4, 0.); (6.4, 0.) ];
    across 0. 12.8;
  ]

(* Courts side by side across [w], in one outline. *)
let tennis_courts l w =
  let scale k = List.map (List.map (fun (x, y) -> (x *. k, y *. k))) in
  let n = Float.to_int (Float.round (w /. 17.)) in
  let n = max 1 n in
  let each = w /. float n in
  if within 22. 46. l && within 10. 23. each then
    let k = Float.min 1. (Float.min (l /. 23.77) (each /. 10.97)) in
    Some
      (List.concat
         (List.init n (fun i ->
              let dy = (float i +. 0.5 -. (float n /. 2.)) *. each in
              List.map (List.map (fun (x, y) -> (x, y +. dy))) (scale k tennis))))
  else None

let turned = List.map (List.map (fun (x, y) -> (-.y, x)))

let soccer l w =
  let l = l -. 0.4 and w = w -. 0.4 in
  if within 80. 125. l && within 45. 95. w then
    let e = l /. 2. in
    (* The arc of the penalty area: what of the circle is out of it. *)
    let a = Float.acos (5.5 /. 9.15) in
    Some
      ([ box l w; across 0. w; circle 9.15 ]
      @ both
          [
            area_at e 16.5 (Float.min 40.32 (0.8 *. w));
            area_at e 5.5 18.32;
            arc (e -. 11., 0.) 9.15 (Float.pi -. a) (Float.pi +. a);
          ])
  else if within 25. 80. l && within 12. 60. w && within 1.2 2.6 (l /. w) then
    (* Small sides: no standard, the lines common to all in proportion. *)
    let e = l /. 2. in
    Some
      ([ box l w; across 0. w; circle (Float.min 6. (0.14 *. w)) ]
      @ both [ area_at e (0.15 *. l) (0.55 *. w) ])
  else None

let basketball l w =
  if within 22. 34. l && within 12. 20. w then
    let l' = Float.min 28. (l -. 0.4) and w' = Float.min 15. (w -. 0.4) in
    let e = l' /. 2. in
    let r = Float.min 6.75 ((w' /. 2.) -. 0.5) in
    let hoop = e -. 1.575 in
    Some
      ([ box l' w'; across 0. w'; circle 1.8 ]
      @ both
          [
            area_at e 5.8 4.9;
            arc (e -. 5.8, 0.) 1.8 half_pi (3. *. half_pi);
            ((e, r) :: arc (hoop, 0.) r half_pi (3. *. half_pi)) @ [ (e, -.r) ];
          ])
  else None

let handball l w =
  if within 36. 48. l && within 17. 25. w then
    let l' = Float.min 40. (l -. 0.4) and w' = Float.min 20. (w -. 0.4) in
    let e = l' /. 2. in
    Some
      ([ box l' w'; across 0. w' ]
      @ both
          [
            arc (e, 1.5) 6. half_pi Float.pi
            @ arc (e, -1.5) 6. Float.pi (3. *. half_pi);
          ])
  else None

let rugby l w =
  let l = l -. 0.4 and w = w -. 0.4 in
  if within 95. 146. l && within 50. 78. w then
    let try_line = Float.min (l /. 2.) 50. in
    Some
      ([ box l w; across 0. w ]
      @ both
          (across (try_line -. 22.) w
          :: (if (l /. 2.) -. try_line >. 2. then [ across try_line w ] else [])
          ))
  else None

let volleyball l w =
  if within 15. 28. l && within 7.5 16. w then
    let l' = Float.min 18. (l -. 0.2) and w' = Float.min 9. (w -. 0.2) in
    Some [ box l' w'; across 0. (w' +. 1.); across 3. w'; across (-3.) w' ]
  else None

let beach_volleyball l w =
  if within 15. 28. l && within 7.5 16. w then
    Some [ box (Float.min 16. l) (Float.min 8. w); across 0. (Float.min 9. w) ]
  else None

let padel l w =
  if within 18. 23. l && within 9. 13. w then
    Some
      [
        box (Float.min 20. l) (Float.min 10. w);
        across 0. (Float.min 10. w);
        across 6.95 (Float.min 10. w);
        across (-6.95) (Float.min 10. w);
        [ (-6.95, 0.); (6.95, 0.) ];
      ]
  else None

let court ~sport l w =
  match sport with
  | "tennis" -> (
      (* Courts are side by side, as long as one: two of them make a square, whose
         direction is not known. *)
      match (tennis_courts l w, tennis_courts w l) with
      | (Some _ as c), None -> c
      | None, Some c -> Some (turned c)
      | (Some _ as c), Some _ when w <=. 23. && l >=. 25.5 -> c
      | _ -> None)
  | "soccer" -> soccer l w
  | "basketball" -> basketball l w
  | "handball" | "team_handball" -> handball l w
  | "rugby" | "rugby_union" | "rugby_league" -> rugby l w
  | "volleyball" -> volleyball l w
  | "beachvolleyball" -> beach_volleyball l w
  | "padel" -> padel l w
  | _ -> None

let bounds a =
  Array.fold_left
    (fun ((lo : int), (hi : int)) x ->
      ((if x < lo then x else lo), if x > hi then x else hi))
    (max_int, min_int) a

let set_feature o ~cls:c ~bucket:b ~osm_type:t ~osm_id:id xs ys ps =
  let x0, x1 = bounds xs and y0, y1 = bounds ys in
  Record.set o cls c;
  Record.set o bucket b;
  Record.set o osm_type t;
  Record.set o osm_id id;
  Record.set_int_array o lons xs;
  Record.set_int_array o lats ys;
  Record.set_int_array o parts ps;
  Record.set_int_array o polygons [| 0 |];
  Record.set o min_lon x0;
  Record.set o min_lat y0;
  Record.set o max_lon x1;
  Record.set o max_lat y1;
  Record.set o hilbert
    (Spatial.Hilbert.of_lon_lat ((x0 + x1) / 2) ((y0 + y1) / 2))

(* The markings of the ring [xs], [ys] (1e-7 degree). *)
let pitch ~sport xs ys =
  let n = Array.length xs in
  let ox = xs.(0) and oy = ys.(0) in
  let kx = lon_m oy in
  let ring =
    Array.init n (fun i ->
        (float (xs.(i) - ox) *. kx, float (ys.(i) - oy) *. lat_m))
  in
  Option.bind (rectangle ring) (fun ((cx, cy), (ux, uy), l, w) ->
      Option.map
        (fun lines ->
          let points =
            Array.of_list (List.concat lines)
            |> Array.map (fun (a, b) ->
                (cx +. (a *. ux) -. (b *. uy), cy +. (a *. uy) +. (b *. ux)))
          in
          let at o k v = o + Float.to_int (Float.round (v /. k)) in
          let ends =
            List.fold_left
              (fun acc line -> (List.hd acc + List.length line) :: acc)
              [ 0 ] lines
          in
          ( Array.map (fun (x, _) -> at ox kx x) points,
            Array.map (fun (_, y) -> at oy lat_m y) points,
            Array.of_list (List.rev ends) ))
        (court ~sport l w))

let find kc vc row key =
  let k = C.find_code kc key in
  if k < 0 then None
  else
    let k0 = C.row_start kc row and k1 = C.row_end kc row in
    let v0 = C.row_start vc row in
    let rec go j =
      if j >= k1 then None
      else if C.code kc j = k then
        Some (C.get_string vc (C.code vc (v0 + j - k0)))
      else go (j + 1)
    in
    go k0

let is v = function Some s -> String.equal s v | None -> false

let pitches (t : Build.tables) =
  let sport_cls = Style.index "sport" in
  let marking = Style.index "pitch_marking" in
  let cached = Build.cached_polygon_classes t.polygons in
  let table =
    match cached with
    | Some classes ->
        fst
          (Table.with_int8_column t.polygons ~name:"cls" classes
             ~decode:Build.poly_decode_style
             ~keep:(fun c -> c = sport_cls)
             ())
    | None -> t.polygons
  in
  Q.scan table
  |> Q.flat_map_batch ~at_most_one:true "pitches" def
       [
         P.tag_keys; P.tag_values; P.osm_type; P.osm_id; P.lons; P.lats; P.rings;
       ] (fun b out ->
         let kc = C.of_slice (Batch.column b P.tag_keys)
         and vc = C.of_slice (Batch.column b P.tag_values) in
         let type_c = Batch.column b P.osm_type
         and id_c = Slice.Int.of_slice (Batch.column b P.osm_id)
         and lons_c = Batch.column b P.lons
         and lats_c = Batch.column b P.lats
         and rings_c = Slice.Int_list.of_slice (Batch.column b P.rings) in
         let k_sport = C.find_code kc "sport" in
         let classify =
           match cached with
           | Some _ -> None
           | None -> Some (Style.compile_classifier Area ~keys:kc ~values:vc)
         in
         fun row ->
           if
             k_sport >= 0
             && is "pitch" (find kc vc row "leisure")
             && match classify with Some f -> f row = sport_cls | None -> true
           then
             if
               Slice.Int_list.row_end rings_c row
               - Slice.Int_list.row_start rings_c row
               = 2
             then
               match find kc vc row "sport" with
               | Some sport -> (
                   let xs = Slice.get_int_array lons_c row
                   and ys = Slice.get_int_array lats_c row in
                   match pitch ~sport xs ys with
                   | Some (xs, ys, ps) ->
                       let o = Rows.record out in
                       set_feature o ~cls:marking ~bucket:0
                         ~osm_type:(Slice.get type_c row)
                         ~osm_id:(Slice.Int.get id_c row) xs ys ps;
                       Rows.commit out
                   | None -> ())
               | None -> ())

(* ---- Crossings ---- *)

let striped tags =
  let get k =
    List.find_map
      (fun (k', v) -> if String.equal k k' then Some v else None)
      tags
  in
  is "crossing" (get "highway")
  &&
  match get "crossing:markings" with
  | Some v ->
      List.exists
        (fun v ->
          String.equal v "yes"
          || String.starts_with ~prefix:"zebra" v
          || String.starts_with ~prefix:"ladder" v)
        (String.split_on_char ';' v)
  | None -> (
      is "zebra" (get "crossing_ref")
      ||
      match get "crossing" with
      | Some v ->
          List.exists
            (function
              | "marked" | "uncontrolled" | "zebra" | "traffic_signals" -> true
              | _ -> false)
            (String.split_on_char ';' v)
      | None -> false)

module Int_tbl = Hashtbl.Make (Int)

(* A position as one integer. *)
let place lon lat = ((lon + 0x8000_0000) lsl 31) lxor (lat + 0x4000_0000)

(* A road leaving a crossing: the direction of an arm, of length 10,000. *)
module Arm = struct
  let def = Table.define "crossing_arm"
  let place = Table.int def "place"
  let dx = Table.int def "dx"
  let dy = Table.int def "dy"
  let bucket = Table.int def "bucket"
end

type crossing = {
  id : int;
  lon : int;
  lat : int;
  mutable arms : (float * float) list;
  mutable width : int;
}

(* The direction of the road through a crossing from its arms: from one to the other
   where two meet; none at a junction. *)
let direction = function
  | [ d ] -> Some d
  | [ (x, y); (x', y') ] ->
      let x = x -. x' and y = y -. y' in
      let l = Float.hypot x y in
      (* Turning back on itself: the road has no direction there. *)
      if l <. 1. then None else Some (x /. l, y /. l)
  | _ -> None

(* Half the length of the stroke, metres: the client draws less of it where it would be
   longer than the road is wide. *)
let half_length = 2.

module Crossing_node = struct
  let def = Table.define "crossing_nodes"
  let osm_id = Table.int def "osm_id"
  let lon = Table.int def "lon"
  let lat = Table.int def "lat"
end

let striped_nodes (t : Build.tables) =
  let module N = F.Points in
  let nodes = Int_tbl.create 4096 in
  let pts =
    match Build.point_flags t.points with
    | Some flags ->
        fst
          (Table.with_int8_column t.points ~name:"pt_flg" flags ~decode:Fun.id
             ~keep:(fun f -> f land Build.point_flag_crossing <> 0)
             ())
    | None -> t.points
  in
  Q.scan pts
  |> Q.flat_map_batch ~at_most_one:true "crossing_nodes" Crossing_node.def
       [ N.osm_id; N.lon; N.lat; N.tag_keys; N.tag_values ] (fun b out ->
         let kc = C.of_slice (Batch.column b N.tag_keys)
         and vc = C.of_slice (Batch.column b N.tag_values) in
         let v_crossing = C.find_code vc "crossing"
         and k_highway = C.find_code kc "highway" in
         if v_crossing < 0 || k_highway < 0 then fun _ -> ()
         else
           let id_c = Slice.Int.of_slice (Batch.column b N.osm_id)
           and lon_c = Slice.Int.of_slice (Batch.column b N.lon)
           and lat_c = Slice.Int.of_slice (Batch.column b N.lat) in
           fun row ->
             let k0 = C.row_start kc row and k1 = C.row_end kc row in
             let v0 = C.row_start vc row in
             let rec any j =
               j < k1 - k0
               && (C.code kc (k0 + j) = k_highway
                   && C.code vc (v0 + j) = v_crossing
                  || any (j + 1))
             in
             if any 0 then
               let tags =
                 List.init (k1 - k0) (fun j ->
                     ( C.get_string kc (C.code kc (k0 + j)),
                       C.get_string vc (C.code vc (v0 + j)) ))
               in
               if striped tags then begin
                 let o = Rows.record out in
                 Record.set_int o Crossing_node.osm_id (Slice.Int.get id_c row);
                 Record.set_int o Crossing_node.lon (Slice.Int.get lon_c row);
                 Record.set_int o Crossing_node.lat (Slice.Int.get lat_c row);
                 Rows.commit out
               end)
  |> Q.iter_batches (fun b ->
      let id_c = Slice.Int.of_slice (Batch.column b Crossing_node.osm_id)
      and lon_c = Slice.Int.of_slice (Batch.column b Crossing_node.lon)
      and lat_c = Slice.Int.of_slice (Batch.column b Crossing_node.lat) in
      for row = 0 to Batch.length b - 1 do
        let lon = Slice.Int.get lon_c row and lat = Slice.Int.get lat_c row in
        Int_tbl.replace nodes (place lon lat)
          { id = Slice.Int.get id_c row; lon; lat; arms = []; width = -1 }
      done);
  nodes

let emit_arms nodes out width xs ys row =
  let x0 = Slice.Int_list.row_start xs row
  and x1 = Slice.Int_list.row_end xs row
  and y0 = Slice.Int_list.row_start ys row in
  let n = x1 - x0 in
  for i = 0 to n - 1 do
    let xi = Slice.Int_list.elem xs (x0 + i)
    and yi = Slice.Int_list.elem ys (y0 + i) in
    let p = place xi yi in
    if Int_tbl.mem nodes p then (
      let kx = lon_m yi in
      let arm j =
        if j >= 0 && j < n then
          let dx = float (Slice.Int_list.elem xs (x0 + j) - xi) *. kx
          and dy = float (Slice.Int_list.elem ys (y0 + j) - yi) *. lat_m in
          let l = Float.sqrt ((dx *. dx) +. (dy *. dy)) in
          if l >. 0. then (
            let unit v = Float.to_int (Float.round (v /. l *. 1e4)) in
            let o = Rows.record out in
            Record.set_int o Arm.place p;
            Record.set_int o Arm.dx (unit dx);
            Record.set_int o Arm.dy (unit dy);
            Record.set_int o Arm.bucket width;
            Rows.commit out)
      in
      arm (i - 1);
      arm (i + 1))
  done

let arms ~lines (t : Build.tables) nodes =
  match lines with
  | Some table ->
      let module J = Line_merge.Joined in
      Q.scan table
      |> Q.flat_map_batch "crossing_arms" Arm.def
           [ J.cls; J.bucket; J.lons; J.lats ] (fun b out ->
             let cls_c = Slice.Int.of_slice (Batch.column b J.cls)
             and bucket_c = Slice.Int.of_slice (Batch.column b J.bucket)
             and xs = Slice.Int_list.of_slice (Batch.column b J.lons)
             and ys = Slice.Int_list.of_slice (Batch.column b J.lats) in
             fun row ->
               let c = Slice.Int.get cls_c row in
               let width = Style.crossing_bucket c in
               if width >= 0 && Slice.Int.get bucket_c row land 3 = 0 then
                 emit_arms nodes out width xs ys row)
  | None ->
      Q.scan t.lines
      |> Q.flat_map_batch "crossing_arms" Arm.def
           [ L.tag_keys; L.tag_values; L.lons; L.lats ] (fun b out ->
             let kc = C.of_slice (Batch.column b L.tag_keys)
             and vc = C.of_slice (Batch.column b L.tag_values) in
             let xs = Slice.Int_list.of_slice (Batch.column b L.lons)
             and ys = Slice.Int_list.of_slice (Batch.column b L.lats) in
             let classify = Style.compile_classifier Line ~keys:kc ~values:vc in
             let layering = Layering.compile ~keys:kc ~values:vc in
             fun row ->
               let c = classify row in
               let width = Style.crossing_bucket c in
               if width >= 0 && layering.level_row c row = 0 then
                 emit_arms nodes out width xs ys row)

module Crossing_seed = struct
  let def = Table.define "crossing_seed"
  let chunk = Table.int def "chunk"
end

let clamp lo hi x = if x < lo then lo else if x > hi then hi else x

let crossings ~lines (t : Build.tables) =
  let nodes = striped_nodes t in
  if Int_tbl.length nodes > 0 then
    arms ~lines t nodes
    |> Q.iter_batches (fun b ->
        let get c = Slice.Int.of_slice (Batch.column b c) in
        let place_c = get Arm.place
        and dx_c = get Arm.dx
        and dy_c = get Arm.dy
        and bucket_c = get Arm.bucket in
        for i = 0 to Batch.length b - 1 do
          match Int_tbl.find_opt nodes (Slice.Int.get place_c i) with
          | None -> ()
          | Some n ->
              let d c = float (Slice.Int.get c i) /. 1e4 in
              n.arms <- (d dx_c, d dy_c) :: n.arms;
              n.width <- max n.width (Slice.Int.get bucket_c i)
        done);
  let rows =
    Int_tbl.fold
      (fun _ n l ->
        match direction n.arms with
        | None -> l
        | Some (x, y) ->
            let dx =
              Float.to_int (Float.round (half_length *. x /. lon_m n.lat))
            and dy = Float.to_int (Float.round (half_length *. y /. lat_m)) in
            let x0 = clamp (-1_800_000_000) 1_800_000_000 (n.lon - dx)
            and x1 = clamp (-1_800_000_000) 1_800_000_000 (n.lon + dx)
            and y0 = clamp (-900_000_000) 900_000_000 (n.lat - dy)
            and y1 = clamp (-900_000_000) 900_000_000 (n.lat + dy) in
            (n.id, n.width, x0, x1, y0, y1) :: l)
      nodes []
    |> Array.of_list
  in
  Int_tbl.reset nodes;
  Array.sort (fun (a, _, _, _, _, _) (b, _, _, _, _, _) -> Int.compare a b) rows;
  let n = Array.length rows in
  if n = 0 then empty ()
  else
    let crossing = Style.index "crossing" in
    let chunk_size = 4096 in
    let n_chunks = (n + chunk_size - 1) / chunk_size in
    let seed =
      Table.build Crossing_seed.def
        [ Table.values Crossing_seed.chunk (List.init n_chunks Fun.id) ]
    in
    let parts_arr = [| 0; 2 |] in
    Q.scan seed
    |> Q.flat_map_batch "crossings_out" def [ Crossing_seed.chunk ]
         (fun b out ->
           let chunk_c =
             Slice.Int.of_slice (Batch.column b Crossing_seed.chunk)
           in
           fun row ->
             let c = Slice.Int.get chunk_c row in
             let lo = c * chunk_size in
             let hi = min n (lo + chunk_size) in
             for idx = lo to hi - 1 do
               let id, width, x0, x1, y0, y1 = rows.(idx) in
               let o = Rows.record out in
               set_feature o ~cls:crossing ~bucket:width ~osm_type:"node"
                 ~osm_id:id [| x0; x1 |] [| y0; y1 |] parts_arr;
               Rows.commit out
             done)

(* ---- Dykes ---- *)

let dykes (t : Build.tables) =
  let dyke = Style.index "dyke" in
  Q.scan t.lines
  |> Q.flat_map_batch ~at_most_one:true "dykes" def
       [ L.tag_keys; L.tag_values; L.osm_id; L.lons; L.lats ] (fun b out ->
         let kc = C.of_slice (Batch.column b L.tag_keys)
         and vc = C.of_slice (Batch.column b L.tag_values) in
         let id_c = Slice.Int.of_slice (Batch.column b L.osm_id)
         and lons_c = Batch.column b L.lons
         and lats_c = Batch.column b L.lats in
         let any = C.find_code vc "dyke" >= 0 in
         let classify = Style.compile_classifier Line ~keys:kc ~values:vc in
         fun row ->
           if any && is "dyke" (find kc vc row "man_made") then
             let c = classify row in
             if c >= 0 && c <> dyke then begin
               let xs = Slice.get_int_array lons_c row
               and ys = Slice.get_int_array lats_c row in
               let o = Rows.record out in
               set_feature o ~cls:dyke ~bucket:0 ~osm_type:"way"
                 ~osm_id:(Slice.Int.get id_c row) xs ys
                 [| 0; Array.length xs |];
               Rows.commit out
             end)
