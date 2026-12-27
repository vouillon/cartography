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

let max_bins = 64
let max_edge_span = 8

type area = {
  a_name : string;
  level : int;
  osm_id : int;
  x0 : int;
  y0 : int;
  x1 : int;
  y1 : int;
  xs : Engine_buffer.int32s;
  ys : Engine_buffer.int32s;
  rings : int array;
  n_bins : int;
  (* When n_bins > 0: CSR over [0 .. n_bins] where bin [n_bins] holds edges
     spanning more than [max_edge_span] bands. Each entry is two int32s (i, j). *)
  band_offsets : int array;
  band_edges : Engine_buffer.int32s;
}

let band_of ~y0 ~y1 ~n_bins y =
  if y1 <= y0 || n_bins <= 1 then 0
  else
    let b = (y - y0) * n_bins / (y1 - y0 + 1) in
    if b < 0 then 0 else if b >= n_bins then n_bins - 1 else b

let empty_i32 = Engine_buffer.create Engine_buffer.int32 0

let build_area ~a_name ~level ~osm_id ~x0 ~y0 ~x1 ~y1 xs ys rings =
  let n_verts = Bigarray.Array1.dim xs in
  let n_rings = Array.length rings - 1 in
  let n_bins =
    if n_verts < 128 || y1 <= y0 then 0 else min max_bins (n_verts / 64)
  in
  let band_offsets, band_edges =
    if n_bins = 0 then ([||], empty_i32)
    else begin
      let counts = Array.make (n_bins + 1) 0 in
      let iter_edges f =
        for r = 0 to n_rings - 1 do
          let lo = rings.(r) and hi = rings.(r + 1) - 1 in
          if hi > lo then
            for i = lo to hi do
              let j = if i = hi then lo else i + 1 in
              let ya = Int32.to_int (Bigarray.Array1.unsafe_get ys i)
              and yb = Int32.to_int (Bigarray.Array1.unsafe_get ys j) in
              if ya <> yb then f i j ya yb
            done
        done
      in
      iter_edges (fun _ _ ya yb ->
          let b0 = band_of ~y0 ~y1 ~n_bins (min ya yb)
          and b1 = band_of ~y0 ~y1 ~n_bins (max ya yb) in
          if b1 - b0 >= max_edge_span then
            counts.(n_bins) <- counts.(n_bins) + 1
          else
            for k = b0 to b1 do
              counts.(k) <- counts.(k) + 1
            done);
      let offsets = Array.make (n_bins + 2) 0 in
      for k = 0 to n_bins do
        offsets.(k + 1) <- offsets.(k) + counts.(k)
      done;
      let total = offsets.(n_bins + 1) in
      let edges = Engine_buffer.create Engine_buffer.int32 (2 * total) in
      let cursor = Array.sub offsets 0 (n_bins + 1) in
      let push bin i j =
        let p = cursor.(bin) in
        cursor.(bin) <- p + 1;
        Bigarray.Array1.unsafe_set edges (2 * p) (Int32.of_int i);
        Bigarray.Array1.unsafe_set edges ((2 * p) + 1) (Int32.of_int j)
      in
      iter_edges (fun i j ya yb ->
          let b0 = band_of ~y0 ~y1 ~n_bins (min ya yb)
          and b1 = band_of ~y0 ~y1 ~n_bins (max ya yb) in
          if b1 - b0 >= max_edge_span then push n_bins i j
          else
            for k = b0 to b1 do
              push k i j
            done);
      (offsets, edges)
    end
  in
  {
    a_name;
    level;
    osm_id;
    x0;
    y0;
    x1;
    y1;
    xs;
    ys;
    rings;
    n_bins;
    band_offsets;
    band_edges;
  }

let areas (t : Build.tables) =
  let poly_len = Table.length t.polygons in
  let admin_table, owned_mask =
    if poly_len = 0 then (None, None)
    else
      match Build.cached_polygon_classes t.polygons with
      | Some cls_ba ->
          let c_bnd = Style.index "admin_boundary"
          and c_loc = Style.index "admin_local" in
          ( Some
              (fst
                 (Table.with_int8_column t.polygons ~name:"place_admin" cls_ba
                    ~decode:Build.poly_decode_style
                    ~keep:(fun c -> c = c_bnd || c = c_loc)
                    ())),
            None )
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
              if k_boundary >= 0 && k_level >= 0 && k_name >= 0 && v_admin >= 0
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
                      if k = k_boundary then
                        begin if Codes.code vc (v0 + j) = v_admin then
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
          if !hits = 0 then (
            ignore (Engine_buffer.try_destroy mask);
            (None, None))
          else
            ( Some
                (fst
                   (Table.with_int8_column t.polygons ~name:"place_admin" mask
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
           ]
      |> Q.iter_batches (fun b ->
          let kc = Codes.of_slice (Batch.column b P.tag_keys)
          and vc = Codes.of_slice (Batch.column b P.tag_values) in
          let int c = Slice.Int.of_slice (Batch.column b c) in
          let id_c = int P.osm_id
          and x0_c = int P.min_lon
          and y0_c = int P.min_lat
          and x1_c = int P.max_lon
          and y1_c = int P.max_lat in
          let lons_c = Slice.Int_list.of_slice (Batch.column b P.lons)
          and lats_c = Slice.Int_list.of_slice (Batch.column b P.lats)
          and rings_c = Slice.Int_list.of_slice (Batch.column b P.rings) in
          let k_boundary = Codes.find_code kc "boundary"
          and k_level = Codes.find_code kc "admin_level"
          and k_name = Codes.find_code kc "name" in
          if k_boundary >= 0 && k_level >= 0 && k_name >= 0 then
            for row = 0 to Batch.length b - 1 do
              match tag kc vc row k_boundary with
              | Some "administrative" -> (
                  match (tag kc vc row k_level, tag kc vc row k_name) with
                  | Some (("4" | "6") as level), Some a_name ->
                      let x0 = Slice.Int.get x0_c row
                      and y0 = Slice.Int.get y0_c row
                      and x1 = Slice.Int.get x1_c row
                      and y1 = Slice.Int.get y1_c row in
                      let r0 = Slice.Int_list.row_start rings_c row
                      and r1 = Slice.Int_list.row_end rings_c row in
                      let l0 = Slice.Int_list.row_start lons_c row
                      and l1 = Slice.Int_list.row_end lons_c row
                      and la0 = Slice.Int_list.row_start lats_c row in
                      let n_verts = l1 - l0 in
                      if x0 <= x1 && y0 <= y1 && r1 - r0 >= 2 && n_verts >= 3
                      then begin
                        let xs =
                          Engine_buffer.create Engine_buffer.int32 n_verts
                        and ys =
                          Engine_buffer.create Engine_buffer.int32 n_verts
                        in
                        for i = 0 to n_verts - 1 do
                          Bigarray.Array1.unsafe_set xs i
                            (Int32.of_int (Slice.Int_list.elem lons_c (l0 + i)));
                          Bigarray.Array1.unsafe_set ys i
                            (Int32.of_int
                               (Slice.Int_list.elem lats_c (la0 + i)))
                        done;
                        let rings =
                          Array.init (r1 - r0) (fun i ->
                              Slice.Int_list.elem rings_c (r0 + i))
                        in
                        found :=
                          build_area ~a_name:(String.trim a_name)
                            ~level:(int_of_string level)
                            ~osm_id:(Slice.Int.get id_c row) ~x0 ~y0 ~x1 ~y1 xs
                            ys rings
                          :: !found
                      end
                  | _ -> ())
              | _ -> ()
            done));
  (* Finest admin_level first, then deterministic tie-breaking. *)
  Option.iter (fun m -> ignore (Engine_buffer.try_destroy m)) owned_mask;
  let arr = Array.of_list !found in
  Array.sort
    (fun a b ->
      match Int.compare b.level a.level with
      | 0 -> (
          match String.compare a.a_name b.a_name with
          | 0 -> (
              match Int.compare a.osm_id b.osm_id with
              | 0 -> (
                  match Int.compare a.x0 b.x0 with
                  | 0 -> Int.compare a.y0 b.y0
                  | c -> c)
              | c -> c)
          | c -> c)
      | c -> c)
    arr;
  arr

(* Even-odd over every ring, holes included. *)
let contains a x y =
  x >= a.x0 && x <= a.x1 && y >= a.y0 && y <= a.y1
  &&
  let xs = a.xs and ys = a.ys in
  let inside = ref false in
  let test_edge i j =
    let ya = Int32.to_int (Bigarray.Array1.unsafe_get ys i)
    and yb = Int32.to_int (Bigarray.Array1.unsafe_get ys j) in
    if not (Bool.equal (ya > y) (yb > y)) then
      let xa = Int32.to_int (Bigarray.Array1.unsafe_get xs i)
      and xb = Int32.to_int (Bigarray.Array1.unsafe_get xs j) in
      if float (x - xa) <. float (xb - xa) *. (float (y - ya) /. float (yb - ya))
      then inside := not !inside
  in
  if a.n_bins = 0 then begin
    let rings = a.rings in
    for r = 0 to Array.length rings - 2 do
      let lo = rings.(r) and hi = rings.(r + 1) - 1 in
      if hi > lo then
        for i = lo to hi do
          let j = if i = hi then lo else i + 1 in
          test_edge i j
        done
    done
  end
  else begin
    let check_bin b =
      let off0 = a.band_offsets.(b) and off1 = a.band_offsets.(b + 1) in
      let edges = a.band_edges in
      for p = off0 to off1 - 1 do
        let i = Int32.to_int (Bigarray.Array1.unsafe_get edges (2 * p))
        and j = Int32.to_int (Bigarray.Array1.unsafe_get edges ((2 * p) + 1)) in
        test_edge i j
      done
    in
    check_bin (band_of ~y0:a.y0 ~y1:a.y1 ~n_bins:a.n_bins y);
    check_bin a.n_bins
  end;
  !inside

(* Bounding-volume hierarchy over sorted [areas] for O(log A) point containment. *)
type bvh =
  | Empty
  | Leaf of {
      bx0 : int;
      by0 : int;
      bx1 : int;
      by1 : int;
      min_rank : int;
      items : int array;
    }
  | Branch of {
      bx0 : int;
      by0 : int;
      bx1 : int;
      by1 : int;
      min_rank : int;
      left : bvh;
      right : bvh;
    }

let bvh_min_rank = function
  | Empty -> max_int
  | Leaf n -> n.min_rank
  | Branch n -> n.min_rank

let build_bvh (areas : area array) =
  let n = Array.length areas in
  if n = 0 then Empty
  else
    let idxs = Array.init n Fun.id in
    let rec build lo hi =
      let bx0 = ref max_int
      and by0 = ref max_int
      and bx1 = ref min_int
      and by1 = ref min_int
      and min_rank = ref max_int in
      for k = lo to hi - 1 do
        let r = idxs.(k) in
        let a = areas.(r) in
        if a.x0 < !bx0 then bx0 := a.x0;
        if a.y0 < !by0 then by0 := a.y0;
        if a.x1 > !bx1 then bx1 := a.x1;
        if a.y1 > !by1 then by1 := a.y1;
        if r < !min_rank then min_rank := r
      done;
      let len = hi - lo in
      if len <= 8 then begin
        let items = Array.sub idxs lo len in
        Array.sort Int.compare items;
        Leaf
          {
            bx0 = !bx0;
            by0 = !by0;
            bx1 = !bx1;
            by1 = !by1;
            min_rank = !min_rank;
            items;
          }
      end
      else begin
        let split_x = !bx1 - !bx0 >= !by1 - !by0 in
        let sub = Array.sub idxs lo len in
        Array.sort
          (fun i j ->
            let a = areas.(i) and b = areas.(j) in
            if split_x then Int.compare (a.x0 + a.x1) (b.x0 + b.x1)
            else Int.compare (a.y0 + a.y1) (b.y0 + b.y1))
          sub;
        Array.blit sub 0 idxs lo len;
        let mid = lo + (len / 2) in
        let left = build lo mid and right = build mid hi in
        Branch
          {
            bx0 = !bx0;
            by0 = !by0;
            bx1 = !bx1;
            by1 = !by1;
            min_rank = !min_rank;
            left;
            right;
          }
      end
    in
    build 0 n

let find_area bvh (areas : area array) x y =
  let best = ref max_int in
  let rec go = function
    | Empty -> ()
    | Leaf n ->
        if
          n.min_rank < !best && x >= n.bx0 && x <= n.bx1 && y >= n.by0
          && y <= n.by1
        then begin
          let items = n.items in
          let len = Array.length items in
          let k = ref 0 in
          while !k < len && items.(!k) < !best do
            let r = items.(!k) in
            if contains areas.(r) x y then best := r;
            incr k
          done
        end
    | Branch n ->
        if
          n.min_rank < !best && x >= n.bx0 && x <= n.bx1 && y >= n.by0
          && y <= n.by1
        then
          begin if bvh_min_rank n.left <= bvh_min_rank n.right then begin
            go n.left;
            go n.right
          end
          else begin
            go n.right;
            go n.left
          end
          end
  in
  go bvh;
  if !best < max_int then areas.(!best).a_name else ""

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

(* Parse the leading population integer ("2,133,111", "2 133 111", "500 (2020)" -> 500,
   "100-200" -> 100) without concatenating digits from parenthetical years or ranges. *)
let population = function
  | None -> 0
  | Some s ->
      let s = String.trim s in
      let n = String.length s in
      let i = ref 0 in
      if !i < n && (Char.equal s.[!i] '~' || Char.equal s.[!i] '+') then incr i;
      while !i < n && Char.equal s.[!i] ' ' do
        incr i
      done;
      let is_digit c = Char.compare c '0' >= 0 && Char.compare c '9' <= 0 in
      let is_sep pos =
        if pos >= n then 0
        else
          match s.[pos] with
          | ',' | ' ' | '\'' | '.' -> 1
          | '\xc2' when pos + 1 < n && Char.equal s.[pos + 1] '\xa0' -> 2
          | _ -> 0
      in
      let buf = Buffer.create 12 in
      let stop = ref false in
      while !i < n && not !stop do
        let c = s.[!i] in
        if is_digit c then begin
          Buffer.add_char buf c;
          incr i
        end
        else
          let slen = is_sep !i in
          if
            slen > 0
            && Buffer.length buf > 0
            && !i + slen < n
            && is_digit s.[!i + slen]
          then i := !i + slen
          else stop := true
      done;
      let len = Buffer.length buf in
      if len = 0 || len > 9 then 0
      else Option.value (int_of_string_opt (Buffer.contents buf)) ~default:0

let extract (t : Build.tables) =
  let areas = areas t in
  let bvh = build_bvh areas in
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
                  let area = find_area bvh areas x y in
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
  Out_channel.with_open_bin path (fun oc ->
      let b = Buffer.create 65536 in
      let flush () =
        if Buffer.length b >= 65536 then begin
          Buffer.output_buffer oc b;
          Buffer.clear b
        end
      in
      let sep = ref "" in
      let item f =
        Buffer.add_string b !sep;
        sep := ",";
        f ();
        flush ()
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
      Buffer.output_buffer oc b);
  List.length places
