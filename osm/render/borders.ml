open Engine
module F = Osm_geometry.Feature_tables
module P = F.Polygons
module L = F.Lines
module C = Slice.String_list_codes
module M = Markings
module Int_tbl = Hashtbl.Make (Int)

(* An edge, whichever way it is walked. *)
module Edges = Hashtbl.Make (struct
  type t = int * int

  let equal (a, b) (c, d) = Int.equal a c && Int.equal b d
  let hash (a, b) = Int.hash (a lxor (b * 0x9E3779B1))
end)

type t = {
  ways : unit Int_tbl.t;
  relations : unit Int_tbl.t;
  cut_lines : Table.t option;
}

let none =
  { ways = Int_tbl.create 1; relations = Int_tbl.create 1; cut_lines = None }

let is_empty t = Int_tbl.length t.ways = 0 && Int_tbl.length t.relations = 0
let place (x, y) = ((x + 0x8000_0000) lsl 31) lxor (y + 0x4000_0000)

let edge p q =
  let a = place p and b = place q in
  if a < b then (a, b) else (b, a)

let cls_nat = Style.index "admin_national"
let cls_bnd = Style.index "admin_boundary"
let cls_loc = Style.index "admin_local"
let[@inline] is_border c = c = cls_nat || c = cls_bnd || c = cls_loc

let cut ~at_sea xs ys parts =
  let found = ref false in
  let rx = ref [] and ry = ref [] and n = ref 0 and ends = ref [] in
  let add i =
    rx := xs.(i) :: !rx;
    ry := ys.(i) :: !ry;
    incr n
  in
  for r = 0 to Array.length parts - 2 do
    let a = parts.(r) and e = parts.(r + 1) in
    let e =
      if e - a > 1 && xs.(a) = xs.(e - 1) && ys.(a) = ys.(e - 1) then e - 1
      else e
    in
    let len = e - a in
    let sea =
      Array.init len (fun k ->
          let i = a + k and j = a + ((k + 1) mod len) in
          at_sea (xs.(i), ys.(i)) (xs.(j), ys.(j)))
    in
    if Array.exists Fun.id sea then found := true;
    (* From an edge after one at sea, so that no run is cut at the first vertex. *)
    let start = ref 0 in
    while !start < len && not sea.((!start + len - 1) mod len) do
      incr start
    done;
    let start = if !start = len then 0 else !start in
    let running = ref false in
    let stop () =
      if !running then ends := !n :: !ends;
      running := false
    in
    for k = 0 to len - 1 do
      let k = (start + k) mod len in
      if sea.(k) then stop ()
      else begin
        if not !running then add (a + k);
        running := true;
        add (a + ((k + 1) mod len))
      end
    done;
    stop ()
  done;
  if !found then
    Some
      ( Array.of_list (List.rev !rx),
        Array.of_list (List.rev !ry),
        Array.of_list (0 :: List.rev !ends) )
  else None

module Kept = struct
  let def = Table.define "maritime"
  let kept = Table.bool def "kept"
end

(* The rows of a table with [maritime=yes]. *)
let maritime table ~keys ~values ~lons ~lats ~parts f =
  Q.scan table
  |> Q.flat_map_batch ~at_most_one:true "maritime" Kept.def [ keys; values ]
       (fun b out ->
         let kc = C.of_slice (Batch.column b keys)
         and vc = C.of_slice (Batch.column b values) in
         let key = C.find_code kc "maritime" and yes = C.find_code vc "yes" in
         fun row ->
           if key >= 0 && yes >= 0 then begin
             let k0 = C.row_start kc row and k1 = C.row_end kc row in
             let v0 = C.row_start vc row in
             let rec go j =
               j < k1
               && ((C.code kc j = key && C.code vc (v0 + j - k0) = yes)
                  || go (j + 1))
             in
             if go k0 then begin
               let o = Rows.record out in
               Record.set o Kept.kept true;
               Rows.commit out
             end
           end)
  |> Q.select [ lons |> as_ "lons"; lats |> as_ "lats"; parts |> as_ "parts" ]
  |> Q.iter_batches f

let ints name = col ~ty:Type.(list int) name

let edges_of t =
  let edges = Edges.create 1024 in
  let ex0 = ref max_int
  and ey0 = ref max_int
  and ex1 = ref min_int
  and ey1 = ref min_int in
  let add_pt x y =
    if x < !ex0 then ex0 := x;
    if x > !ex1 then ex1 := x;
    if y < !ey0 then ey0 := y;
    if y > !ey1 then ey1 := y
  in
  let add_seg x0 y0 x1 y1 =
    add_pt x0 y0;
    add_pt x1 y1;
    Edges.replace edges (edge (x0, y0) (x1, y1)) ()
  in
  let lons_col = ints "lons"
  and lats_col = ints "lats"
  and parts_col = ints "parts" in
  maritime t.Build.lines ~keys:L.tag_keys ~values:L.tag_values ~lons:L.lons
    ~lats:L.lats ~parts:L.lons (fun b ->
      let xs = Slice.Int_list.of_slice (Batch.column b lons_col)
      and ys = Slice.Int_list.of_slice (Batch.column b lats_col) in
      for row = 0 to Batch.length b - 1 do
        let a = Slice.Int_list.row_start xs row
        and e = Slice.Int_list.row_end xs row
        and ya = Slice.Int_list.row_start ys row in
        for i = 0 to e - a - 2 do
          add_seg
            (Slice.Int_list.elem xs (a + i))
            (Slice.Int_list.elem ys (ya + i))
            (Slice.Int_list.elem xs (a + i + 1))
            (Slice.Int_list.elem ys (ya + i + 1))
        done
      done);
  (* A closed way is an area. *)
  maritime t.Build.polygons ~keys:P.tag_keys ~values:P.tag_values ~lons:P.lons
    ~lats:P.lats ~parts:P.rings (fun b ->
      let xs = Slice.Int_list.of_slice (Batch.column b lons_col)
      and ys = Slice.Int_list.of_slice (Batch.column b lats_col)
      and ps = Slice.Int_list.of_slice (Batch.column b parts_col) in
      for row = 0 to Batch.length b - 1 do
        let xa = Slice.Int_list.row_start xs row
        and ya = Slice.Int_list.row_start ys row
        and pa = Slice.Int_list.row_start ps row
        and pe = Slice.Int_list.row_end ps row in
        for k = 0 to pe - pa - 2 do
          let a = Slice.Int_list.elem ps (pa + k)
          and e = Slice.Int_list.elem ps (pa + k + 1) in
          if e > a then begin
            for i = a to e - 2 do
              add_seg
                (Slice.Int_list.elem xs (xa + i))
                (Slice.Int_list.elem ys (ya + i))
                (Slice.Int_list.elem xs (xa + i + 1))
                (Slice.Int_list.elem ys (ya + i + 1))
            done;
            add_seg
              (Slice.Int_list.elem xs (xa + a))
              (Slice.Int_list.elem ys (ya + a))
              (Slice.Int_list.elem xs (xa + e - 1))
              (Slice.Int_list.elem ys (ya + e - 1))
          end
        done
      done);
  (edges, (!ex0, !ey0, !ex1, !ey1))

(* The borders, with their class, and what is left of them. *)
let cut_rows edges (ex0, ey0, ex1, ey1) (t : Build.tables) =
  let at_sea p q = Edges.mem edges (edge p q) in
  let emit_row ~type_sc ~way_code ~id_c ~lons_c ~lats_c ~rings_c ~x0_v ~y0_v
      ~x1_v ~y1_v ~cls row out =
    if
      is_border cls
      && Slice.Int.get x0_v row <= ex1
      && Slice.Int.get x1_v row >= ex0
      && Slice.Int.get y0_v row <= ey1
      && Slice.Int.get y1_v row >= ey0
    then
      match
        cut ~at_sea
          (Slice.get_int_array lons_c row)
          (Slice.get_int_array lats_c row)
          (Slice.get_int_array rings_c row)
      with
      | None -> ()
      | Some (xs, ys, ps) ->
          let o = Rows.record out in
          let osm_type =
            if way_code >= 0 && Slice.String_codes.code type_sc row = way_code
            then "way"
            else
              Slice.String_codes.get_string type_sc
                (Slice.String_codes.code type_sc row)
          and osm_id = Slice.Int.get id_c row in
          (* Wholly at sea: a row all the same, for [find]. *)
          if Array.length xs = 0 then
            M.set_feature o ~cls:(-1) ~bucket:0 ~osm_type ~osm_id [| 0 |]
              [| 0 |] [| 0; 0 |]
          else M.set_feature o ~cls ~bucket:0 ~osm_type ~osm_id xs ys ps;
          Rows.commit out
  in
  match Build.cached_polygon_classes t.polygons with
  | Some classes ->
      let table, cls_col =
        Table.with_int8_column t.polygons ~name:"cls" classes
          ~decode:Build.poly_decode_style ~keep:is_border ()
      in
      Q.scan table
      |> Q.flat_map_batch ~at_most_one:true "borders" M.def
           [
             cls_col;
             P.osm_type;
             P.osm_id;
             P.lons;
             P.lats;
             P.rings;
             P.min_lon;
             P.min_lat;
             P.max_lon;
             P.max_lat;
           ] (fun b out ->
             let cls_v = Slice.Int.of_slice (Batch.column b cls_col) in
             let type_sc =
               Slice.String_codes.of_slice (Batch.column b P.osm_type)
             in
             let way_code = Slice.String_codes.find_code type_sc "way" in
             let id_c = Slice.Int.of_slice (Batch.column b P.osm_id)
             and lons_c = Batch.column b P.lons
             and lats_c = Batch.column b P.lats
             and rings_c = Batch.column b P.rings
             and x0_v = Slice.Int.of_slice (Batch.column b P.min_lon)
             and y0_v = Slice.Int.of_slice (Batch.column b P.min_lat)
             and x1_v = Slice.Int.of_slice (Batch.column b P.max_lon)
             and y1_v = Slice.Int.of_slice (Batch.column b P.max_lat) in
             fun row ->
               emit_row ~type_sc ~way_code ~id_c ~lons_c ~lats_c ~rings_c ~x0_v
                 ~y0_v ~x1_v ~y1_v ~cls:(Slice.Int.get cls_v row) row out)
  | None ->
      Q.scan t.polygons
      |> Q.flat_map_batch ~at_most_one:true "borders" M.def
           [
             P.tag_keys;
             P.tag_values;
             P.osm_type;
             P.osm_id;
             P.lons;
             P.lats;
             P.rings;
             P.min_lon;
             P.min_lat;
             P.max_lon;
             P.max_lat;
           ] (fun b out ->
             let kc = C.of_slice (Batch.column b P.tag_keys)
             and vc = C.of_slice (Batch.column b P.tag_values) in
             let type_sc =
               Slice.String_codes.of_slice (Batch.column b P.osm_type)
             in
             let way_code = Slice.String_codes.find_code type_sc "way" in
             let id_c = Slice.Int.of_slice (Batch.column b P.osm_id)
             and lons_c = Batch.column b P.lons
             and lats_c = Batch.column b P.lats
             and rings_c = Batch.column b P.rings
             and x0_v = Slice.Int.of_slice (Batch.column b P.min_lon)
             and y0_v = Slice.Int.of_slice (Batch.column b P.min_lat)
             and x1_v = Slice.Int.of_slice (Batch.column b P.max_lon)
             and y1_v = Slice.Int.of_slice (Batch.column b P.max_lat) in
             let classify = Style.compile_classifier Area ~keys:kc ~values:vc in
             fun row ->
               emit_row ~type_sc ~way_code ~id_c ~lons_c ~lats_c ~rings_c ~x0_v
                 ~y0_v ~x1_v ~y1_v ~cls:(classify row) row out)

let compute (t : Build.tables) =
  let edges, bbox = edges_of t in
  if Edges.length edges = 0 then none
  else begin
    let raw =
      cut_rows edges bbox t
      |> Q.select
           [
             M.cls;
             M.bucket;
             M.osm_type;
             M.osm_id;
             M.lons;
             M.lats;
             M.parts;
             M.polygons;
             M.min_lon;
             M.min_lat;
             M.max_lon;
             M.max_lat;
             M.hilbert;
           ]
      |> Q.to_table ~def:M.def
    in
    let ways = Int_tbl.create 64 and relations = Int_tbl.create 64 in
    Q.scan raw
    |> Q.select [ M.osm_type; M.osm_id ]
    |> Q.iter_batches (fun b ->
        let type_sc = Slice.String_codes.of_slice (Batch.column b M.osm_type) in
        let way_code = Slice.String_codes.find_code type_sc "way" in
        let id_v = Slice.Int.of_slice (Batch.column b M.osm_id) in
        for i = 0 to Batch.length b - 1 do
          let tbl =
            if way_code >= 0 && Slice.String_codes.code type_sc i = way_code
            then ways
            else relations
          in
          Int_tbl.replace tbl (Slice.Int.get id_v i) ()
        done);
    let cut_lines =
      if Int_tbl.length ways = 0 && Int_tbl.length relations = 0 then None
      else
        Some (Q.scan raw |> Q.filter E.(M.cls >= int 0) |> Q.to_table ~def:M.def)
    in
    { ways; relations; cut_lines }
  end

(* Each tier asks for them. *)
let last : (Table.t * t) option Atomic.t = Atomic.make None

let find (t : Build.tables) =
  match Atomic.get last with
  | Some (table, b) when table == t.polygons -> b
  | _ ->
      let b = compute t in
      Atomic.set last (Some (t.polygons, b));
      b

let at_sea t ~cls ~osm_type ~osm_id =
  E.func "border_at_sea" Type.bool
    Type.[ (int, cls); (string, osm_type); (int, osm_id) ]
    (fun cls osm_type osm_id ->
      is_border cls
      && Int_tbl.mem
           (if String.equal osm_type "way" then t.ways else t.relations)
           osm_id)

let empty_lines_table =
  Table.build M.def
    [
      Table.values M.cls [];
      Table.values M.bucket [];
      Table.values M.osm_type [];
      Table.values M.osm_id [];
      Table.values M.lons [];
      Table.values M.lats [];
      Table.values M.parts [];
      Table.values M.polygons [];
      Table.values M.min_lon [];
      Table.values M.min_lat [];
      Table.values M.max_lon [];
      Table.values M.max_lat [];
      Table.values M.hilbert [];
    ]

let lines _tables t =
  match t.cut_lines with
  | Some tbl -> Q.scan tbl
  | None -> Q.scan empty_lines_table
