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
  edges : unit Edges.t;
  ways : unit Int_tbl.t;
  relations : unit Int_tbl.t;
}

let none =
  {
    edges = Edges.create 1;
    ways = Int_tbl.create 1;
    relations = Int_tbl.create 1;
  }

let is_empty t = Int_tbl.length t.ways = 0 && Int_tbl.length t.relations = 0
let place (x, y) = ((x + 0x8000_0000) lsl 31) lxor (y + 0x4000_0000)

let edge p q =
  let a = place p and b = place q in
  if a < b then (a, b) else (b, a)

let borders =
  List.map Style.index [ "admin_national"; "admin_boundary"; "admin_local" ]

let is_border c = List.exists (Int.equal c) borders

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
  |> Q.iter_rows f

let ints name = col ~ty:Type.(list int) name

let edges_of t =
  let edges = Edges.create 1024 in
  let add xs ys a e =
    for i = a to e - 2 do
      Edges.replace edges (edge (xs.(i), ys.(i)) (xs.(i + 1), ys.(i + 1))) ()
    done
  in
  let get r name = Array.of_list (Row.get r (ints name)) in
  maritime t.Build.lines ~keys:L.tag_keys ~values:L.tag_values ~lons:L.lons
    ~lats:L.lats ~parts:L.lons (fun r ->
      let xs = get r "lons" and ys = get r "lats" in
      add xs ys 0 (Array.length xs));
  (* A closed way is an area. *)
  maritime t.Build.polygons ~keys:P.tag_keys ~values:P.tag_values ~lons:P.lons
    ~lats:P.lats ~parts:P.rings (fun r ->
      let xs = get r "lons" and ys = get r "lats" and ps = get r "parts" in
      for k = 0 to Array.length ps - 2 do
        let a = ps.(k) and e = ps.(k + 1) in
        add xs ys a e;
        Edges.replace edges (edge (xs.(a), ys.(a)) (xs.(e - 1), ys.(e - 1))) ()
      done);
  edges

(* The borders, with their class, and what is left of them. *)
let cut_rows edges (t : Build.tables) =
  let at_sea p q = Edges.mem edges (edge p q) in
  let cached = Build.cached_polygon_classes t.polygons in
  let table =
    match cached with
    | Some classes ->
        fst
          (Table.with_int8_column t.polygons ~name:"cls" classes
             ~decode:Build.poly_decode_style ~keep:is_border ())
    | None -> t.polygons
  in
  Q.scan table
  |> Q.flat_map_batch ~at_most_one:true "borders" M.def
       [
         P.tag_keys; P.tag_values; P.osm_type; P.osm_id; P.lons; P.lats; P.rings;
       ] (fun b out ->
         let kc = C.of_slice (Batch.column b P.tag_keys)
         and vc = C.of_slice (Batch.column b P.tag_values) in
         let type_c = Batch.column b P.osm_type
         and id_c = Slice.Int.of_slice (Batch.column b P.osm_id)
         and lons_c = Batch.column b P.lons
         and lats_c = Batch.column b P.lats
         and rings_c = Batch.column b P.rings in
         let classify = Style.compile_classifier Area ~keys:kc ~values:vc in
         fun row ->
           let cls = classify row in
           if is_border cls then
             match
               cut ~at_sea
                 (Slice.get_int_array lons_c row)
                 (Slice.get_int_array lats_c row)
                 (Slice.get_int_array rings_c row)
             with
             | None -> ()
             | Some (xs, ys, ps) ->
                 let o = Rows.record out in
                 let osm_type = Slice.get type_c row
                 and osm_id = Slice.Int.get id_c row in
                 (* Wholly at sea: a row all the same, for [find]. *)
                 if Array.length xs = 0 then
                   M.set_feature o ~cls:(-1) ~bucket:0 ~osm_type ~osm_id [| 0 |]
                     [| 0 |] [| 0; 0 |]
                 else M.set_feature o ~cls ~bucket:0 ~osm_type ~osm_id xs ys ps;
                 Rows.commit out)

let compute (t : Build.tables) =
  let edges = edges_of t in
  if Edges.length edges = 0 then none
  else begin
    let ways = Int_tbl.create 64 and relations = Int_tbl.create 64 in
    cut_rows edges t
    |> Q.select [ M.osm_type; M.osm_id ]
    |> Q.iter_rows (fun r ->
        Int_tbl.replace
          (if String.equal (Row.get r M.osm_type) "way" then ways else relations)
          (Row.get r M.osm_id) ());
    { edges; ways; relations }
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

let lines tables t = cut_rows t.edges tables |> Q.filter E.(M.cls >= int 0)
