open Engine
module F = Osm_geometry.Feature_tables
module P = F.Polygons
module N = F.Points
module Codes = Slice.String_list_codes
module String_tbl = Hashtbl.Make (String)

type kind = City | Town | Village | Suburb | Station | Hamlet | Neighbourhood

type place = {
  name : string;
  lon : float;
  lat : float;
  kind : kind;
  population : int;
  area : string;
}

let rank = function
  | City -> 0
  | Town -> 1
  | Village -> 2
  | Suburb -> 3
  | Station -> 4
  | Hamlet -> 5
  | Neighbourhood -> 6

(* The value of a key (its code in this batch) in a row's tags. *)
let tag kc vc row key =
  if key < 0 then None
  else
    let k0 = Codes.row_start kc row and k1 = Codes.row_end kc row in
    let rec go k =
      if k >= k1 then None
      else if Codes.code kc k = key then
        Some
          (Codes.get_string vc
             (Codes.code vc (Codes.row_start vc row + k - k0)))
      else go (k + 1)
    in
    go k0

(* ---- Administrative areas ---- *)

let bins = 256

type area = {
  a_name : string;
  level : int;
  x0 : int;
  y0 : int;
  x1 : int;
  y1 : int;
  edges : (int * int * int * int) list array;  (** By band of latitude. *)
}

let band a y = (y - a.y0) * bins / (a.y1 - a.y0 + 1)

let areas (t : Build.tables) =
  let poly_len = Table.length t.polygons in
  let admin_table =
    if poly_len = 0 then None
    else
      match Build.cached_polygon_classes t.polygons with
      | Some cls_ba ->
          let c_bnd = Style.index "admin_boundary" in
          Some
            (fst
               (Table.with_int8_column t.polygons ~name:"place_admin" cls_ba
                  ~decode:Build.poly_decode_style
                  ~keep:(fun c -> c = c_bnd)
                  ()))
      | None ->
          let mask = Engine_buffer.create Engine_buffer.uint8 poly_len in
          let hits = ref 0 and row_idx = ref 0 in
          Q.scan t.polygons
          |> Q.select [ P.tag_keys; P.tag_values ]
          |> Q.iter_batches (fun b ->
              let n = Batch.length b in
              let kc = Codes.of_slice (Batch.column b P.tag_keys)
              and vc = Codes.of_slice (Batch.column b P.tag_values) in
              let k_boundary = Codes.find_code kc "boundary"
              and k_level = Codes.find_code kc "admin_level"
              and k_name = Codes.find_code kc "name"
              and v_admin = Codes.find_code vc "administrative" in
              if
                k_boundary >= 0 && k_level >= 0 && k_name >= 0 && v_admin >= 0
              then
                let v_4 = Codes.find_code vc "4"
                and v_6 = Codes.find_code vc "6" in
                if v_4 >= 0 || v_6 >= 0 then
                  for row = 0 to n - 1 do
                    let k0 = Codes.row_start kc row
                    and k1 = Codes.row_end kc row
                    and v0 = Codes.row_start vc row in
                    let is_admin = ref false
                    and ok_lv = ref false
                    and has_name = ref false in
                    for j = 0 to k1 - k0 - 1 do
                      let k = Codes.code kc (k0 + j) in
                      if k = k_boundary then begin
                        if Codes.code vc (v0 + j) = v_admin then
                          is_admin := true
                      end
                      else if k = k_level then begin
                        let v = Codes.code vc (v0 + j) in
                        if (v_4 >= 0 && v = v_4) || (v_6 >= 0 && v = v_6) then
                          ok_lv := true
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
          if !hits = 0 then None
          else
            Some
              (fst
                 (Table.with_int8_column t.polygons ~name:"place_admin" mask
                    ~decode:Fun.id
                    ~keep:(fun v -> v <> 0)
                    ()))
  in
  let found = ref [] in
  (match admin_table with
  | None -> ()
  | Some tbl ->
      Q.scan tbl
      |> Q.select
           [
             P.tag_keys;
             P.tag_values;
             P.min_lon;
             P.min_lat;
             P.max_lon;
             P.max_lat;
             P.lons;
             P.lats;
             P.rings;
           ]
      |> Q.iter_batches (fun b ->
      let kc = Codes.of_slice (Batch.column b P.tag_keys)
      and vc = Codes.of_slice (Batch.column b P.tag_values) in
      let int c = Slice.Int.of_slice (Batch.column b c) in
      let x0 = int P.min_lon
      and y0 = int P.min_lat
      and x1 = int P.max_lon
      and y1 = int P.max_lat in
      let k_boundary = Codes.find_code kc "boundary"
      and k_level = Codes.find_code kc "admin_level"
      and k_name = Codes.find_code kc "name" in
      if k_boundary >= 0 && k_level >= 0 && k_name >= 0 then
        for row = 0 to Batch.length b - 1 do
          match tag kc vc row k_boundary with
          | Some "administrative" -> (
              match (tag kc vc row k_level, tag kc vc row k_name) with
              | Some (("4" | "6") as level), Some a_name ->
                  let a =
                    {
                      a_name = String.trim a_name;
                      level = int_of_string level;
                      x0 = Slice.Int.get x0 row;
                      y0 = Slice.Int.get y0 row;
                      x1 = Slice.Int.get x1 row;
                      y1 = Slice.Int.get y1 row;
                      edges = Array.make bins [];
                    }
                  in
                  let get c = Slice.get_int_array (Batch.column b c) row in
                  let xs = get P.lons
                  and ys = get P.lats
                  and rings = get P.rings in
                  for r = 0 to Array.length rings - 2 do
                    for i = rings.(r) to rings.(r + 1) - 2 do
                      let xa = xs.(i)
                      and ya = ys.(i)
                      and xb = xs.(i + 1)
                      and yb = ys.(i + 1) in
                      if ya <> yb then
                        for k = band a (min ya yb) to band a (max ya yb) do
                          a.edges.(k) <- (xa, ya, xb, yb) :: a.edges.(k)
                        done
                    done
                  done;
                  found := a :: !found
              | _ -> ())
          | _ -> ()
        done));
  (* The finest first. *)
  List.sort (fun a b -> Int.compare b.level a.level) !found

(* Even-odd over every ring, holes included. *)
let contains a x y =
  x >= a.x0 && x <= a.x1 && y >= a.y0 && y <= a.y1
  && List.fold_left
       (fun inside (xa, ya, xb, yb) ->
         if
           (not (Bool.equal (ya > y) (yb > y)))
           && float (x - xa)
              <. float (xb - xa) *. (float (y - ya) /. float (yb - ya))
         then not inside
         else inside)
       false
       a.edges.(band a y)

(* ---- Places ---- *)

let kind_of ~place ~railway =
  match (place, railway) with
  | Some "city", _ -> Some City
  | Some "town", _ -> Some Town
  | Some "village", _ -> Some Village
  | Some ("suburb" | "borough" | "quarter"), _ -> Some Suburb
  | Some "hamlet", _ -> Some Hamlet
  | Some "neighbourhood", _ -> Some Neighbourhood
  | _, Some ("station" | "halt") -> Some Station
  | _ -> None

(* "2,133,111" and "2 133 111" too. *)
let population = function
  | None -> 0
  | Some s ->
      let digits =
        String.to_seq s
        |> Seq.filter (function '0' .. '9' -> true | _ -> false)
        |> String.of_seq
      in
      if String.length digits > 9 then 0
      else Option.value (int_of_string_opt digits) ~default:0

let extract (t : Build.tables) =
  let areas = areas t in
  let found = ref [] in
  let pts =
    match Build.point_flags t.points with
    | Some flags ->
        fst
          (Table.with_int8_column t.points ~name:"pt_flg" flags ~decode:Fun.id
             ~keep:(fun f -> f land Build.point_flag_search_place <> 0)
             ())
    | None -> t.points
  in
  Q.scan pts
  |> Q.select [ N.lon; N.lat; N.tag_keys; N.tag_values ]
  |> Q.iter_batches (fun b ->
      let kc = Codes.of_slice (Batch.column b N.tag_keys)
      and vc = Codes.of_slice (Batch.column b N.tag_values) in
      let lon = Slice.Int.of_slice (Batch.column b N.lon)
      and lat = Slice.Int.of_slice (Batch.column b N.lat) in
      let k_place = Codes.find_code kc "place"
      and k_railway = Codes.find_code kc "railway"
      and k_name = Codes.find_code kc "name"
      and k_population = Codes.find_code kc "population" in
      if k_name >= 0 && (k_place >= 0 || k_railway >= 0) then
        for row = 0 to Batch.length b - 1 do
          match
            kind_of ~place:(tag kc vc row k_place)
              ~railway:(tag kc vc row k_railway)
          with
          | None -> ()
          | Some kind -> (
              match Option.map String.trim (tag kc vc row k_name) with
              | None | Some "" -> ()
              | Some name ->
                  let x = Slice.Int.get lon row and y = Slice.Int.get lat row in
                  let area =
                    match List.find_opt (fun a -> contains a x y) areas with
                    | Some a -> a.a_name
                    | None -> ""
                  in
                  found :=
                    {
                      name;
                      lon = float x *. 1e-7;
                      lat = float y *. 1e-7;
                      kind;
                      population = population (tag kc vc row k_population);
                      area;
                    }
                    :: !found)
        done);
  let sorted =
    List.sort
      (fun a b ->
        let c = Int.compare (rank a.kind) (rank b.kind) in
        if c <> 0 then c
        else
          let c = Int.compare b.population a.population in
          if c <> 0 then c
          else
            let c = String.compare a.name b.name in
            if c <> 0 then c
            else
              let c = Float.compare a.lon b.lon in
              if c <> 0 then c else Float.compare a.lat b.lat)
      !found
  in
  (* A station often has one node per network, and a place two nodes: one of those
     within about a kilometre is enough. *)
  let seen = String_tbl.create 4096 in
  List.filter
    (fun p ->
      let key = Printf.sprintf "%b:%s" (rank p.kind = rank Station) p.name in
      let others = Option.value (String_tbl.find_opt seen key) ~default:[] in
      let near q =
        Float.abs (p.lat -. q.lat) <. 0.01
        && Float.abs (p.lon -. q.lon) *. Float.cos (p.lat *. Float.pi /. 180.)
           <. 0.01
      in
      if List.exists near others then false
      else begin
        String_tbl.replace seen key (p :: others);
        true
      end)
    sorted

let write_json tables path =
  let places = extract tables in
  let b = Buffer.create 1_000_000 in
  let index = String_tbl.create 128 in
  let names = ref [] in
  List.iter
    (fun p ->
      if (not (String.equal p.area "")) && not (String_tbl.mem index p.area)
      then begin
        String_tbl.replace index p.area (String_tbl.length index);
        names := p.area :: !names
      end)
    places;
  let sep = ref "" in
  let item f =
    Buffer.add_string b !sep;
    sep := ",";
    f ()
  in
  Buffer.add_string b "{\"version\":1,\"areas\":[";
  List.iter
    (fun n ->
      item (fun () -> Printf.bprintf b "\"%s\"" (Regions.json_escape n)))
    (List.rev !names);
  Buffer.add_string b "],\"places\":[";
  sep := "\n";
  List.iter
    (fun p ->
      item (fun () ->
          Printf.bprintf b "[\"%s\",%.4f,%.4f,%d,%d]"
            (Regions.json_escape p.name)
            p.lon p.lat (rank p.kind)
            (Option.value (String_tbl.find_opt index p.area) ~default:(-1))))
    places;
  Buffer.add_string b "]}\n";
  Out_channel.with_open_bin path (fun oc -> Buffer.output_buffer oc b);
  List.length places
