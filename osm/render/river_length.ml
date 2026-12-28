open Engine
module L = Osm_geometry.Feature_tables.Lines
module RT = Osm_base.Rel_tags
module RM = Osm_base.Rel_members
module C = Slice.String_list_codes
module Codes = Slice.String_codes
module Int_tbl = Hashtbl.Make (Int)

let least = Style.least_long_river

(* ---- The ways ---- *)

module Way = struct
  let def = Table.define "river_way"
  let way = Table.int def "way"
  let metres = Table.int def "metres"
  let river = Table.bool def "river"
  let name = Table.string def "name"
  let first_node = Table.int def "first_node"
  let last_node = Table.int def "last_node"
end

(* Whole metres: sums do not depend on their order. *)
let metres lons lats =
  let l = ref 0. in
  for i = 1 to Array.length lons - 1 do
    let k = Float.cos (float lats.(i) *. 1e-7 *. Float.pi /. 180.) in
    l :=
      !l
      +. Float.hypot
           (float (lons.(i) - lons.(i - 1)) *. k)
           (float (lats.(i) - lats.(i - 1)))
  done;
  Float.to_int (Float.round (!l *. 0.0111195))

let ways lines =
  Q.scan lines
  |> Q.flat_map_batch ~at_most_one:true "river_ways" Way.def
       [
         L.osm_id;
         L.tag_keys;
         L.tag_values;
         L.lons;
         L.lats;
         L.first_node;
         L.last_node;
       ] (fun b out ->
         let kc = C.of_slice (Batch.column b L.tag_keys)
         and vc = C.of_slice (Batch.column b L.tag_values) in
         let k_waterway = C.find_code kc "waterway"
         and k_name = C.find_code kc "name"
         and v_river = C.find_code vc "river"
         and v_canal = C.find_code vc "canal" in
         if k_waterway < 0 || (v_river < 0 && v_canal < 0) then fun _ -> ()
         else
           let id = Slice.Int.of_slice (Batch.column b L.osm_id)
           and lons = Batch.column b L.lons
           and lats = Batch.column b L.lats
           and first = Slice.Int.of_slice (Batch.column b L.first_node)
           and last = Slice.Int.of_slice (Batch.column b L.last_node) in
           fun row ->
             let k0 = C.row_start kc row and k1 = C.row_end kc row in
             let v0 = C.row_start vc row in
             let rec value k j =
               if j = k1 - k0 then -1
               else if C.code kc (k0 + j) = k then C.code vc (v0 + j)
               else value k (j + 1)
             in
             let v = value k_waterway 0 in
             if v >= 0 && (v = v_river || v = v_canal) then begin
               let n = if k_name < 0 then -1 else value k_name 0 in
               let o = Rows.record out in
               Record.set_int o Way.way (Slice.Int.get id row);
               Record.set_int o Way.metres
                 (metres
                    (Slice.get_int_array lons row)
                    (Slice.get_int_array lats row));
               Record.set_bool o Way.river (v = v_river);
               Record.set_string o Way.name
                 (if n < 0 then "" else C.get_string vc n);
               Record.set_int o Way.first_node (Slice.Int.get first row);
               Record.set_int o Way.last_node (Slice.Int.get last row);
               Rows.commit out
             end)

(* ---- The relations ---- *)

(* The relations of the rivers: [type=waterway], but the canals. Many have
   [waterway=stream] or no such tag. *)
let river_relations db =
  let bits = Int_tbl.create 1024 in
  Q.scan (RT.table db)
  |> Q.select [ RT.rel; RT.key; RT.value ]
  |> Q.iter_batches (fun b ->
      let rel = Slice.Int.of_slice (Batch.column b RT.rel) in
      let kc = Codes.of_slice (Batch.column b RT.key)
      and vc = Codes.of_slice (Batch.column b RT.value) in
      let k_type = Codes.find_code kc "type"
      and k_waterway = Codes.find_code kc "waterway"
      and v_waterway = Codes.find_code vc "waterway" in
      let made =
        List.filter
          (fun c -> c >= 0)
          (List.map (Codes.find_code vc) [ "canal"; "drain"; "ditch" ])
      in
      for i = 0 to Batch.length b - 1 do
        let k = Codes.code kc i in
        let bit =
          if k < 0 then 0
          else if k = k_type then
            if v_waterway >= 0 && Codes.code vc i = v_waterway then 1 else 0
          else if
            k = k_waterway && List.exists (Int.equal (Codes.code vc i)) made
          then 2
          else 0
        in
        if bit <> 0 then
          let r = Slice.Int.get rel i in
          Int_tbl.replace bits r
            (bit lor Option.value (Int_tbl.find_opt bits r) ~default:0)
      done);
  let totals = Int_tbl.create 1024 in
  Int_tbl.iter (fun r b -> if b = 1 then Int_tbl.replace totals r (ref 0)) bits;
  totals

let side_roles =
  [ "side_stream"; "side_channel"; "anabranch"; "tributary"; "distributary" ]

(* [f total ~side way] for the ways of these relations. *)
let iter_members db totals f =
  Q.scan (RM.table db)
  |> Q.select [ RM.rel; RM.member_type; RM.member; RM.role ]
  |> Q.iter_batches (fun b ->
      let rel = Slice.Int.of_slice (Batch.column b RM.rel)
      and member = Slice.Int.of_slice (Batch.column b RM.member) in
      let types = Codes.of_slice (Batch.column b RM.member_type)
      and roles = Codes.of_slice (Batch.column b RM.role) in
      let way = Codes.find_code types "way" in
      let side =
        List.filter
          (fun c -> c >= 0)
          (List.map (Codes.find_code roles) side_roles)
      in
      if way >= 0 then
        for i = 0 to Batch.length b - 1 do
          if Codes.code types i = way then
            match Int_tbl.find_opt totals (Slice.Int.get rel i) with
            | None -> ()
            | Some total ->
                f total
                  ~side:(List.exists (Int.equal (Codes.code roles i)) side)
                  (Slice.Int.get member i)
        done)

(* ---- All together ---- *)

type way = {
  id : int;
  length : int;
  mutable related : bool;
  mutable best : int;  (** Of its rivers. *)
}

module End_tbl = Hashtbl.Make (struct
  type t = int * string

  let equal (a, n) (b, m) = Int.equal a b && String.equal n m
  let hash (a, n) = (Int.hash a * 31) + String.hash n
end)

let compute db ~lines =
  let ways_tbl = Int_tbl.create 1024 in
  let named = ref [] in
  ways lines
  |> Q.iter_batches (fun b ->
      let int c = Slice.Int.of_slice (Batch.column b c) in
      let id = int Way.way
      and length = int Way.metres
      and first = int Way.first_node
      and last = int Way.last_node in
      let river = Slice.Bool.of_slice (Batch.column b Way.river)
      and names = Codes.of_slice (Batch.column b Way.name) in
      for i = 0 to Batch.length b - 1 do
        let w =
          {
            id = Slice.Int.get id i;
            length = Slice.Int.get length i;
            related = false;
            best = 0;
          }
        in
        Int_tbl.replace ways_tbl w.id w;
        let name = Codes.get_string names (Codes.code names i) in
        if Slice.Bool.get river i && String.length name > 0 then
          named :=
            (w, name, Slice.Int.get first i, Slice.Int.get last i) :: !named
      done);
  if Db.mem db RT.path && Db.mem db RM.path && Int_tbl.length ways_tbl > 0 then begin
    let totals = river_relations db in
    iter_members db totals (fun total ~side id ->
        match Int_tbl.find_opt ways_tbl id with
        | None -> ()
        | Some w ->
            w.related <- true;
            if not side then total := !total + w.length);
    iter_members db totals (fun total ~side id ->
        if not side then
          match Int_tbl.find_opt ways_tbl id with
          | None -> ()
          | Some w -> w.best <- Int.max w.best !total)
  end;
  (* The others: groups of ways of one name that share an end (union-find). *)
  let alone =
    Array.of_list (List.filter (fun (w, _, _, _) -> not w.related) !named)
  in
  let parent = Array.init (Array.length alone) Fun.id in
  let rec find i =
    let p = parent.(i) in
    if p = i then i
    else begin
      parent.(i) <- parent.(p);
      find parent.(i)
    end
  in
  let ends = End_tbl.create 1024 in
  Array.iteri
    (fun i (_, name, first, last) ->
      List.iter
        (fun node ->
          match End_tbl.find_opt ends (node, name) with
          | None -> End_tbl.replace ends (node, name) i
          | Some j -> parent.(find i) <- find j)
        [ first; last ])
    alone;
  let sums = Array.make (Array.length alone) 0 in
  Array.iteri
    (fun i (w, _, _, _) ->
      let r = find i in
      sums.(r) <- sums.(r) + w.length)
    alone;
  Array.iteri (fun i (w, _, _, _) -> w.best <- sums.(find i)) alone;
  let long = Int_tbl.create 1024 in
  Int_tbl.iter
    (fun id w -> if w.best >= least then Int_tbl.replace long id w.best)
    ways_tbl;
  long
