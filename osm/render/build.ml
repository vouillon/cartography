open Engine
open Map_format
module F = Osm_geometry.Feature_tables
module P = F.Polygons
module L = F.Lines
module C = F.Coastlines
module Rules = Osm_geometry.Rules
module Geom = Spatial_geom.Geom
module Triangulate = Spatial_geom.Triangulate

type tables = {
  polygons : Table.t;
  lines : Table.t;
  coastlines : Table.t;
  sea : Table.t;
  points : Table.t;
}

module Int_tbl = Hashtbl.Make (Int)

(* Compact read-only open-addressed hash table for int keys (OSM way IDs >= 0):
   golden-ratio multiply-shift hash, linear probing, zero allocation on lookup. *)
module Flat_int_map = struct
  type 'a t = { keys : int array; vals : 'a array; mask : int; default : 'a }

  let of_tbl (tbl : 'a Int_tbl.t) ~default =
    let n = Int_tbl.length tbl in
    if n = 0 then
      { keys = [| min_int |]; vals = [| default |]; mask = 0; default }
    else
      let cap =
        let rec go c = if c >= n * 2 then c else go (c lsl 1) in
        go 16
      in
      let mask = cap - 1 in
      let keys = Array.make cap min_int and vals = Array.make cap default in
      Int_tbl.iter
        (fun k v ->
          let rec ins i =
            if Array.unsafe_get keys i = min_int then begin
              Array.unsafe_set keys i k;
              Array.unsafe_set vals i v
            end
            else ins ((i + 1) land mask)
          in
          ins (((k * 0x4f1bbcdcbfa53e0b) lsr 31) land mask))
        tbl;
      { keys; vals; mask; default }

  let[@inline always] find m k =
    let keys = m.keys and mask = m.mask in
    let rec go i =
      let ck = Array.unsafe_get keys i in
      if ck = k then Array.unsafe_get m.vals i
      else if ck = min_int then m.default
      else go ((i + 1) land mask)
    in
    go (((k * 0x4f1bbcdcbfa53e0b) lsr 31) land mask)
end

(* Domain-safe lazy initialization: avoids [CamlinternalLazy.Undefined] under
   concurrent domain access while remaining lock-free once initialized. *)
type 'a once = { mu : Mutex.t; value : 'a option Atomic.t; f : unit -> 'a }

let once f = { mu = Mutex.create (); value = Atomic.make None; f }

let force o =
  match Atomic.get o.value with
  | Some v -> v
  | None ->
      Mutex.protect o.mu (fun () ->
          match Atomic.get o.value with
          | Some v -> v
          | None ->
              let v = o.f () in
              Atomic.set o.value (Some v);
              v)

(* A marked route: whether a cycle route, its network's rank, and its sign. *)
type route_sign = { cycle : bool; rank : int; sign : string; name : string }

type route_cache = {
  tbl : Table.t;
  db : Db.t;
  data :
    (int Int_tbl.t * (route_sign array * int list Int_tbl.t)) once Atomic.t;
      (** Fused route flags and route signs from a single [Rel_members] scan. *)
  rivers : int Int_tbl.t once Atomic.t;  (** {!River_length.compute}. *)
}

let last_routes : route_cache option Atomic.t = Atomic.make None

(* The flags of a way: bit 0 a cycle route, bit 1 a hiking route, then the rank of the
   widest network of each, on two bits. *)
let rank_shift bit = if bit = 1 then 2 else 4

let join_flags a b =
  let kind bit =
    let rank f = (f lsr rank_shift bit) land 3 in
    match (a land bit <> 0, b land bit <> 0) with
    | false, false -> 0
    | true, false -> bit lor (rank a lsl rank_shift bit)
    | false, true -> bit lor (rank b lsl rank_shift bit)
    | true, true -> bit lor (min (rank a) (rank b) lsl rank_shift bit)
  in
  kind 1 lor kind 2

let network_rank flags ~cycle =
  let bit = if cycle then 1 else 2 in
  if flags land bit = 0 then None else Some ((flags lsr rank_shift bit) land 3)

(* The sign of a route from its tags: a hiking route's waymark ([osmc:symbol]), else its
   number; a cycle route's number, else its waymark. The [ref] of a link of a node network
   is its two ends ("12-34"), not a number painted along the way. *)
let sign_of_tags tags =
  let module S = Route_sign in
  let get k =
    List.find_map
      (fun (k', v) -> if String.equal k k' then Some v else None)
      tags
  in
  let is k v = Option.equal String.equal (get k) (Some v) in
  let cycle = is "route" "bicycle" || is "route" "mtb" in
  if
    not
      ((is "type" "route" || is "type" "superroute")
      && (cycle || is "route" "hiking" || is "route" "foot")
      && not (is "state" "proposed"))
  then None
  else
    let network = S.network (get "network") in
    let waymark () = Option.bind (get "osmc:symbol") S.of_osmc
    and number () =
      if is "network:type" "node_network" then None
      else
        Option.bind (get "ref")
          (S.number (if cycle then Cycle_number network else Hiking_number))
    in
    let first, second =
      if cycle then (number, waymark) else (waymark, number)
    in
    let sign = match first () with Some _ as s -> s | None -> second () in
    Option.map
      (fun s ->
        let ref =
          if is "network:type" "node_network" then None else get "ref"
        in
        let name =
          S.route_name ?name:(get "name") ?ref ?from:(get "from")
            ?to_:(get "to") ()
        in
        { cycle; rank = S.rank network; sign = S.to_string s; name })
      sign

(* Whether two texts of signs are the same number: "GR 1" is also written "1". *)
let same_number a b =
  let squeeze s = String.concat "" (String.split_on_char ' ' s) in
  let a = squeeze a and b = squeeze b in
  let short, long =
    if String.length a <= String.length b then (a, b) else (b, a)
  in
  let digit c = Char.compare c '0' >= 0 && Char.compare c '9' <= 0 in
  let n = String.length short and m = String.length long in
  n > 0
  && (String.equal short long
     || String.for_all digit short
        && String.ends_with ~suffix:short long
        && not (digit long.[m - n - 1]))

(* A long route is mapped in sections, members of a relation with its number and name.
   The one sign of the section [c] and of the route [p] it is part of, or [None] when
   they are two (a GR path that a European path follows). *)
let join_parent c p =
  let module S = Route_sign in
  match (S.of_string c.sign, S.of_string p.sign) with
  | Some cs, Some ps when Bool.equal c.cycle p.cycle -> (
      let whole sign =
        let name = if String.equal p.name "" then c.name else p.name in
        Some { p with rank = Int.min c.rank p.rank; sign; name }
      in
      let blank (s : S.t) = String.equal s.text "" in
      let mark s = S.to_string { s with S.text = "" } in
      let same_text = same_number cs.text ps.text in
      match (cs.ground, ps.ground) with
      | Cycle_number _, Cycle_number _ | Hiking_number, Hiking_number ->
          if same_text then whole p.sign else None
      | Colour _, Colour _ when String.equal (mark cs) (mark ps) ->
          if blank ps && not (blank cs) then whole c.sign
          else if blank cs || same_text then whole p.sign
          else None
      (* The waymark is on the section only. *)
      | Colour _, Hiking_number when c.rank = p.rank ->
          if blank cs then
            whole (S.to_string { cs with text = ps.text; ink = "black" })
          else if same_text then whole c.sign
          else None
      | Hiking_number, Colour _ when same_text -> whole p.sign
      | _ -> None)
  | _ -> None

(* The signs along a section: its own, and those of the routes it is part of, nearest
   first. *)
let with_parents own parents =
  List.fold_left
    (fun acc p ->
      let rec go = function
        | [] -> [ p ]
        | c :: l -> (
            match join_parent c p with Some s -> s :: l | None -> c :: go l)
      in
      go acc)
    (Option.to_list own) parents

(* Fused route flags and signs: scans [Rel_tags] with dictionary codes first so
   strings are decoded only for the ~1% active cycle/hiking routes, then scans
   [Rel_members] once for both parent-rank propagation and way membership. *)
let compute_routes db =
  let way_flags = Int_tbl.create 4096 in
  let way_signs = Int_tbl.create 4096 in
  let module RT = Osm_base.Rel_tags in
  let module RM = Osm_base.Rel_members in
  if not (Db.mem db RT.path && Db.mem db RM.path) then
    (way_flags, ([||], way_signs))
  else begin
    let rel_bits = Int_tbl.create 1024 in
    let ranks = Int_tbl.create 1024 in
    Q.scan (RT.table db)
    |> Q.select [ RT.rel; RT.key; RT.value ]
    |> Q.iter_batches (fun b ->
        let n = Batch.length b in
        let rel_c = Slice.Int.of_slice (Batch.column b RT.rel) in
        let kc = Slice.String_codes.of_slice (Batch.column b RT.key) in
        let vc = Slice.String_codes.of_slice (Batch.column b RT.value) in
        let k_type = Slice.String_codes.find_code kc "type"
        and k_route = Slice.String_codes.find_code kc "route"
        and k_state = Slice.String_codes.find_code kc "state"
        and k_network = Slice.String_codes.find_code kc "network" in
        let v_route = Slice.String_codes.find_code vc "route"
        and v_superroute = Slice.String_codes.find_code vc "superroute"
        and v_bicycle = Slice.String_codes.find_code vc "bicycle"
        and v_mtb = Slice.String_codes.find_code vc "mtb"
        and v_hiking = Slice.String_codes.find_code vc "hiking"
        and v_foot = Slice.String_codes.find_code vc "foot"
        and v_proposed = Slice.String_codes.find_code vc "proposed" in
        for i = 0 to n - 1 do
          let k = Slice.String_codes.code kc i in
          if k >= 0 then begin
            if k = k_network then begin
              let v = Slice.String_codes.(get_string vc (code vc i)) in
              Int_tbl.replace ranks (Slice.Int.get rel_c i)
                Route_sign.(rank (network (Some v)))
            end;
            let bit =
              if k = k_type then
                let v = Slice.String_codes.code vc i in
                if v_route >= 0 && v = v_route then 1
                else if v_superroute >= 0 && v = v_superroute then 16
                else 0
              else if k = k_route then
                let v = Slice.String_codes.code vc i in
                if (v_bicycle >= 0 && v = v_bicycle) || (v_mtb >= 0 && v = v_mtb)
                then 2
                else if
                  (v_hiking >= 0 && v = v_hiking) || (v_foot >= 0 && v = v_foot)
                then 4
                else 0
              else if k = k_state then
                if v_proposed >= 0 && Slice.String_codes.code vc i = v_proposed
                then 8
                else 0
              else 0
            in
            if bit <> 0 then
              let r = Slice.Int.get rel_c i in
              let prev =
                Option.value (Int_tbl.find_opt rel_bits r) ~default:0
              in
              Int_tbl.replace rel_bits r (prev lor bit)
          end
        done);
    let active_bits = Int_tbl.create 512 in
    Int_tbl.iter
      (fun r bits ->
        if bits land 17 <> 0 && bits land 6 <> 0 && bits land 8 = 0 then
          Int_tbl.replace active_bits r bits)
      rel_bits;
    if Int_tbl.length active_bits = 0 then (way_flags, ([||], way_signs))
    else begin
      let tags = Int_tbl.create (Int_tbl.length active_bits) in
      Q.scan (RT.table db)
      |> Q.select [ RT.rel; RT.key; RT.value ]
      |> Q.iter_batches (fun b ->
          let rel_c = Slice.Int.of_slice (Batch.column b RT.rel) in
          let kc = Slice.String_codes.of_slice (Batch.column b RT.key) in
          let vc = Slice.String_codes.of_slice (Batch.column b RT.value) in
          let keys =
            List.filter_map
              (fun k ->
                let c = Slice.String_codes.find_code kc k in
                if c < 0 then None else Some (c, k))
              [
                "type";
                "route";
                "state";
                "network";
                "network:type";
                "ref";
                "osmc:symbol";
                "name";
                "from";
                "to";
              ]
          in
          for i = 0 to Batch.length b - 1 do
            let r = Slice.Int.get rel_c i in
            if Int_tbl.mem active_bits r then
              let c = Slice.String_codes.code kc i in
              match List.find_opt (fun (c', _) -> c = c') keys with
              | None -> ()
              | Some (_, k) ->
                  let v = Slice.String_codes.(get_string vc (code vc i)) in
                  Int_tbl.replace tags r
                    ((k, v)
                    :: Option.value (Int_tbl.find_opt tags r) ~default:[])
          done);
      let bits r = Option.value (Int_tbl.find_opt active_bits r) ~default:0 in
      let rank r = Option.value (Int_tbl.find_opt ranks r) ~default:3 in
      let add tbl k x =
        let l = Option.value (Int_tbl.find_opt tbl k) ~default:[] in
        if not (List.exists (Int.equal x) l) then Int_tbl.replace tbl k (x :: l)
      in
      let parts = ref [] in
      let parents = Int_tbl.create 256 in
      let rel_ways = Int_tbl.create 512 in
      Q.scan (RM.table db)
      |> Q.select [ RM.rel; RM.member_type; RM.member ]
      |> Q.iter_batches (fun b ->
          let rel_c = Slice.Int.of_slice (Batch.column b RM.rel) in
          let mt_c =
            Slice.String_codes.of_slice (Batch.column b RM.member_type)
          in
          let mem_c = Slice.Int.of_slice (Batch.column b RM.member) in
          let v_rel = Slice.String_codes.find_code mt_c "relation"
          and v_way = Slice.String_codes.find_code mt_c "way" in
          for i = 0 to Batch.length b - 1 do
            let r = Slice.Int.get rel_c i in
            let w = bits r in
            if w <> 0 then
              let mt = Slice.String_codes.code mt_c i in
              if v_rel >= 0 && mt = v_rel then begin
                let m = Slice.Int.get mem_c i in
                if w land bits m land 6 <> 0 then begin
                  parts := (r, m) :: !parts;
                  add parents m r
                end
              end
              else if v_way >= 0 && mt = v_way then
                let way = Slice.Int.get mem_c i in
                Int_tbl.replace rel_ways r
                  (way :: Option.value (Int_tbl.find_opt rel_ways r) ~default:[])
          done);
      let rec spread () =
        let changed =
          List.fold_left
            (fun changed (whole, part) ->
              let r = rank whole in
              if r < rank part then begin
                Int_tbl.replace ranks part r;
                true
              end
              else changed)
            false !parts
        in
        if changed then spread ()
      in
      spread ();
      Int_tbl.iter
        (fun r b ->
          let f =
            (if b land 2 <> 0 then 1 lor (rank r lsl rank_shift 1) else 0)
            lor if b land 4 <> 0 then 2 lor (rank r lsl rank_shift 2) else 0
          in
          if f <> 0 then
            match Int_tbl.find_opt rel_ways r with
            | None -> ()
            | Some ws ->
                List.iter
                  (fun w ->
                    let prev =
                      Option.value (Int_tbl.find_opt way_flags w) ~default:0
                    in
                    Int_tbl.replace way_flags w (join_flags prev f))
                  ws)
        active_bits;
      (* Nearest first, each once: a relation may be its own ancestor. *)
      let ancestors r =
        let rec go seen = function
          | [] -> List.rev seen
          | level ->
              let seen, next =
                List.fold_left
                  (fun acc r ->
                    List.fold_left
                      (fun (seen, next) p ->
                        if p = r || List.exists (Int.equal p) seen then
                          (seen, next)
                        else (p :: seen, p :: next))
                      acc
                      (List.sort Int.compare
                         (Option.value (Int_tbl.find_opt parents r) ~default:[])))
                  (seen, []) level
              in
              go seen (List.rev next)
        in
        List.filter (fun p -> p <> r) (go [] [ r ])
      in
      let own_sign = Int_tbl.create (Int_tbl.length active_bits) in
      Int_tbl.iter
        (fun r t -> Option.iter (Int_tbl.replace own_sign r) (sign_of_tags t))
        tags;
      let signs = ref [] and n = ref 0 in
      Int_tbl.iter
        (fun r _ ->
          match
            with_parents
              (Int_tbl.find_opt own_sign r)
              (List.filter_map (Int_tbl.find_opt own_sign) (ancestors r))
          with
          | [] -> ()
          | l -> (
              let idxs =
                List.map
                  (fun s ->
                    signs := s :: !signs;
                    incr n;
                    !n - 1)
                  l
              in
              match Int_tbl.find_opt rel_ways r with
              | None -> ()
              | Some ws ->
                  List.iter (fun w -> List.iter (add way_signs w) idxs) ws))
        active_bits;
      (way_flags, (Array.of_list (List.rev !signs), way_signs))
    end
  end

let clear_routes () =
  match Atomic.get last_routes with
  | Some c ->
      Atomic.set c.data (once (fun () -> compute_routes c.db));
      Atomic.set c.rivers
        (once (fun () -> River_length.compute c.db ~lines:c.tbl))
  | None -> ()

let route_signs (t : tables) =
  match Atomic.get last_routes with
  | Some c when c.tbl == t.lines -> (
      let _, (signs, ways) = force (Atomic.get c.data) in
      if Int_tbl.length ways = 0 then fun _ -> []
      else
        let flat = Flat_int_map.of_tbl ways ~default:[] in
        fun w ->
          match Flat_int_map.find flat w with
          | [] -> []
          | l ->
              (* An order of their own: neighbouring ways join when they have the same
                  signs, whatever the order of the relations. *)
              List.sort_uniq
                (fun a b ->
                  match Int.compare a.rank b.rank with
                  | 0 -> (
                      match String.compare a.sign b.sign with
                      | 0 -> (
                          match String.compare a.name b.name with
                          | 0 -> Bool.compare a.cycle b.cycle
                          | c -> c)
                      | c -> c)
                  | c -> c)
                (List.map (fun i -> signs.(i)) l))
  | _ -> fun _ -> []

let route_networks (t : tables) =
  match Atomic.get last_routes with
  | Some c when c.tbl == t.lines ->
      let tbl, _ = force (Atomic.get c.data) in
      if Int_tbl.length tbl = 0 then fun _ -> 0
      else
        let flat = Flat_int_map.of_tbl tbl ~default:0 in
        fun w -> Flat_int_map.find flat w
  | _ -> fun _ -> 0

let long_river_class (t : tables) =
  match Atomic.get last_routes with
  | Some c when c.tbl == t.lines ->
      let tbl = force (Atomic.get c.rivers) in
      if Int_tbl.length tbl = 0 then fun _ -> -1
      else
        let flat = Flat_int_map.of_tbl tbl ~default:0 in
        fun w -> Style.long_river (Flat_int_map.find flat w)
  | _ -> fun _ -> -1

let route_class flags ~cycle =
  match network_rank flags ~cycle with
  | Some rank -> Style.route_class ~cycle rank
  | None -> -1

let route_flags t =
  let networks = route_networks t in
  fun w -> networks w land 3

let tables_of_db db =
  let sea =
    if Db.mem db F.Sea.path then F.Sea.table db
    else
      Q.to_table ~def:F.Sea.def (Q.scan (P.table db) |> Q.filter (E.bool false))
  in
  let lines = L.table db in
  Atomic.set last_routes
    (Some
       {
         tbl = lines;
         db;
         data = Atomic.make (once (fun () -> compute_routes db));
         rivers = Atomic.make (once (fun () -> River_length.compute db ~lines));
       });
  {
    points = F.Points.table db;
    polygons = P.table db;
    lines;
    coastlines = C.table db;
    sea;
  }

(* ---- Classification ---- *)

let style_class geometry keys values =
  E.func2 "style_class"
    Type.(list string)
    Type.(list string)
    Type.int
    (fun keys values -> Style.classify geometry (Rules.zip keys values))
    keys values

module Style_out = struct
  let def = Table.define "style_out"
  let style_class = Table.int def "style_class"
end

let classify_query geometry ~keys ~values q =
  q
  |> Q.flat_map_batch ~at_most_one:true "classify" Style_out.def
       [ keys; values ] (fun b out ->
         let kc = Slice.String_list_codes.of_slice (Batch.column b keys) in
         let vc = Slice.String_list_codes.of_slice (Batch.column b values) in
         let classify = Style.compile_classifier geometry ~keys:kc ~values:vc in
         fun row ->
           let c = classify row in
           if c >= 0 then begin
             let o = Rows.record out in
             Record.set_int o Style_out.style_class c;
             Rows.commit out
           end)

let classified table geometry ~keys ~values =
  Q.scan table |> classify_query geometry ~keys ~values

let classified_polygons t =
  classified t.polygons Area ~keys:P.tag_keys ~values:P.tag_values

let classified_lines t =
  classified t.lines Line ~keys:L.tag_keys ~values:L.tag_values

let classified_coastlines t =
  classified t.coastlines Line ~keys:C.tag_keys ~values:C.tag_values

let class_has f = E.func1 "class_has" Type.int Type.bool f (col "style_class")

(* ---- Extent and projection ---- *)

(* Single-pass polygon classification cache populated during [extent] and consumed across
   zoom tiers, {!Labels} and {!Pois}: [cls] (1 byte/row: bits 0..6 hold a compact area
   style code with 127 = unclassified, bit 7 = named area label) and [flags] (1 byte/row:
   bit 0 = maybe_poi, bit 1 = unnamed housenumber, bit 2 = non-building/landuse area
   label, bits 3 to 6 = bucket of a building). Keyed by physical identity of [tables.polygons] and capped at 100M rows. *)
type poly_cls_cache = {
  tbl : Table.t;
  cls : Engine_buffer.uint8s;
  flags : Engine_buffer.uint8s;
}

let poly_flag_area_label = 0x80
let poly_flag_maybe_poi = 0x01
let poly_flag_hn_unnamed = 0x02
let poly_flag_poi_labelled = 0x04

(* Bits 3 to 6: the bucket of a building (Building_height). *)
let poly_building_shift = 3
let[@inline] poly_decode_building b = (b lsr poly_building_shift) land 15

(* Bit 7: building:part or building with a modelled roof/glass facade. *)
let poly_flag_building_detail = 0x80
let poly_unclassified_code = 0x7f

let poly_area_code_of_style, poly_style_of_area_code, poly_area_count =
  let to_code = Array.make Style.count poly_unclassified_code in
  let from_code = Array.make 128 (-1) in
  let is_derived_area name =
    Building_height.has_parts name
    || (not (String.equal name "building_part"))
       && List.exists (String.equal name) Building_height.part_classes
  in
  let n = ref 0 in
  for c = 0 to Style.count - 1 do
    match Style.classes.(c).geometry with
    | Style.Area when not (is_derived_area Style.classes.(c).name) ->
        let k = !n in
        if k < poly_unclassified_code then begin
          to_code.(c) <- k;
          from_code.(k) <- c
        end;
        incr n
    | Style.Area | Style.Line -> ()
  done;
  (to_code, from_code, !n)

let[@inline] poly_decode_style b =
  Array.unsafe_get poly_style_of_area_code (b land 0x7f)

let poly_cls_limit () =
  match Config.memory_budget () with
  | None -> 2_000_000_000
  | Some m -> max 100_000_000 (m / 16)

let last_poly_cls : poly_cls_cache option Atomic.t = Atomic.make None

let cached_polygon_classes tbl =
  match Atomic.get last_poly_cls with
  | Some c when c.tbl == tbl -> Some c.cls
  | _ -> None

let cached_polygon_flags tbl =
  match Atomic.get last_poly_cls with
  | Some c when c.tbl == tbl -> Some c.flags
  | _ -> None

let clear_polygon_classes () = Atomic.set last_poly_cls None
let point_flag_crossing = 0x01
let point_flag_place = 0x02
let point_flag_fixed = 0x04
let point_flag_maybe_poi = 0x08
let point_flag_search_place = 0x10

type point_flags_cache = { tbl : Table.t; flags : Engine_buffer.uint8s }

let last_point_flags : point_flags_cache option Atomic.t = Atomic.make None
let point_flags_mu = Mutex.create ()
let clear_point_flags () = Atomic.set last_point_flags None

module Pt_flg = struct
  let def = Table.define "pt_flg"
  let flg = Table.int def "flg"
end

let compute_point_flags tbl =
  let module Pt = F.Points in
  let n = Table.length tbl in
  let out_ba = Engine_buffer.create Engine_buffer.uint8 n in
  let row_idx = ref 0 in
  Q.scan tbl
  |> Q.flat_map_batch ~at_most_one:true "classify_points" Pt_flg.def
       [ Pt.tag_keys; Pt.tag_values ] (fun b out ->
         let kc = Slice.String_list_codes.of_slice (Batch.column b Pt.tag_keys)
         and vc =
           Slice.String_list_codes.of_slice (Batch.column b Pt.tag_values)
         in
         let k_hw = Slice.String_list_codes.find_code kc "highway"
         and k_place = Slice.String_list_codes.find_code kc "place"
         and k_nat = Slice.String_list_codes.find_code kc "natural"
         and k_rw = Slice.String_list_codes.find_code kc "railway"
         and k_name = Slice.String_list_codes.find_code kc "name"
         and k_int_name = Slice.String_list_codes.find_code kc "int_name"
         and k_hn = Slice.String_list_codes.find_code kc "addr:housenumber" in
         let v_crossing = Slice.String_list_codes.find_code vc "crossing"
         and v_mj = Slice.String_list_codes.find_code vc "motorway_junction" in
         let maybe_poi = Poi_style.compile ~keys:kc ~values:vc in
         fun row ->
           let k0 = Slice.String_list_codes.row_start kc row
           and k1 = Slice.String_list_codes.row_end kc row
           and v0 = Slice.String_list_codes.row_start vc row in
           let flg = ref 0 in
           let has_place = ref false
           and has_nat = ref false
           and has_rw = ref false
           and has_name = ref false
           and has_int_name = ref false
           and has_hn = ref false in
           for j = 0 to k1 - k0 - 1 do
             let k = Slice.String_list_codes.code kc (k0 + j) in
             if k = k_hw && k_hw >= 0 then begin
               let v = Slice.String_list_codes.code vc (v0 + j) in
               if v_crossing >= 0 && v = v_crossing then
                 flg := !flg lor point_flag_crossing
               else if v_mj >= 0 && v = v_mj then
                 flg := !flg lor point_flag_fixed
             end
             else if k = k_place && k_place >= 0 then has_place := true
             else if k = k_nat && k_nat >= 0 then has_nat := true
             else if k = k_rw && k_rw >= 0 then has_rw := true
             else if k = k_name && k_name >= 0 then has_name := true
             else if k = k_int_name && k_int_name >= 0 then has_int_name := true
             else if k = k_hn && k_hn >= 0 then has_hn := true
           done;
           if (!has_place || !has_nat) && (!has_name || !has_int_name) then
             flg := !flg lor point_flag_place;
           if !has_hn && not !has_name then flg := !flg lor point_flag_fixed;
           if maybe_poi row then flg := !flg lor point_flag_maybe_poi;
           if (!has_place || !has_rw) && !has_name then
             flg := !flg lor point_flag_search_place;
           let o = Rows.record out in
           Record.set_int o Pt_flg.flg !flg;
           Rows.commit out)
  |> Q.select [ Pt_flg.flg ]
  |> Q.iter_batches (fun b ->
      let fc = Slice.Int.of_slice (Batch.column b Pt_flg.flg) in
      let len = Batch.length b in
      for i = 0 to len - 1 do
        out_ba.{!row_idx + i} <- Slice.Int.get fc i
      done;
      row_idx := !row_idx + len);
  out_ba

let point_flags tbl =
  match Atomic.get last_point_flags with
  | Some c when c.tbl == tbl -> Some c.flags
  | _ ->
      let n = Table.length tbl in
      if n <= 0 || n > poly_cls_limit () then None
      else
        Mutex.protect point_flags_mu (fun () ->
            match Atomic.get last_point_flags with
            | Some c when c.tbl == tbl -> Some c.flags
            | _ ->
                let flags = compute_point_flags tbl in
                Atomic.set last_point_flags (Some { tbl; flags });
                Some flags)

module Cls_centre = struct
  let def = Table.define "cls_centre"
  let cls = Table.int def "cls"
  let lon = Table.int def "lon"
  let lat = Table.int def "lat"
end

(* Classify every polygon once (reading only tags and bounding box, never coordinates).
   Packs low byte = area class (bits 0..6) + [poly_flag_area_label] (bit 7), and high
   byte = [poly_flag_maybe_poi] | [poly_flag_hn_unnamed] | [poly_flag_poi_labelled],
   and the bucket of a building (its height and tone),
   allowing {!Labels.areas}, {!Labels.fixed_point_labels} and {!Pois.areas} to skip
   >90-99% of polygons before decoding geometry or re-classifying tags. *)
let area_label_mask =
  Array.init Style.count (fun c -> Option.is_some (Label_style.area_class c))

let poi_labelled_mask =
  let building_cls = Label_style.index "building" in
  let landuse_cls = Label_style.index "landuse" in
  Array.init Style.count (fun c ->
      match Label_style.area_class c with
      | Some lc -> lc <> building_cls && lc <> landuse_cls
      | None -> false)

let polygon_classes_and_centres t =
  Q.scan t.polygons
  |> Q.flat_map_batch ~at_most_one:true "classify_extent" Cls_centre.def
       [
         P.osm_id;
         P.tag_keys;
         P.tag_values;
         P.min_lon;
         P.max_lon;
         P.min_lat;
         P.max_lat;
       ] (fun b out ->
         let id = Slice.Int.of_slice (Batch.column b P.osm_id) in
         let kc =
           Slice.String_list_codes.of_slice (Batch.column b P.tag_keys)
         in
         let vc =
           Slice.String_list_codes.of_slice (Batch.column b P.tag_values)
         in
         let x0_v = Slice.Int.of_slice (Batch.column b P.min_lon)
         and x1_v = Slice.Int.of_slice (Batch.column b P.max_lon) in
         let y0_v = Slice.Int.of_slice (Batch.column b P.min_lat)
         and y1_v = Slice.Int.of_slice (Batch.column b P.max_lat) in
         let k_name = Slice.String_list_codes.find_code kc "name" in
         let k_hn = Slice.String_list_codes.find_code kc "addr:housenumber" in
         let k_bpart = Slice.String_list_codes.find_code kc "building:part" in
         let k_roof_shape = Slice.String_list_codes.find_code kc "roof:shape" in
         let k_bmat =
           Slice.String_list_codes.find_code kc "building:material"
         in
         let k_fmat =
           Slice.String_list_codes.find_code kc "building:facade:material"
         in
         let v_no = Slice.String_list_codes.find_code vc "no" in
         let v_pyramidal = Slice.String_list_codes.find_code vc "pyramidal" in
         let v_cone = Slice.String_list_codes.find_code vc "cone" in
         let v_dome = Slice.String_list_codes.find_code vc "dome" in
         let v_onion = Slice.String_list_codes.find_code vc "onion" in
         let v_skillion = Slice.String_list_codes.find_code vc "skillion" in
         let v_glass = Slice.String_list_codes.find_code vc "glass" in
         let v_mirror = Slice.String_list_codes.find_code vc "mirror" in
         let any_bp_key =
           k_bpart >= 0 || k_roof_shape >= 0 || k_bmat >= 0 || k_fmat >= 0
         in
         let classify = Style.compile_classifier Area ~keys:kc ~values:vc in
         let maybe_poi = Poi_style.compile ~keys:kc ~values:vc in
         let building = Style.compile_building_bucket ~id ~keys:kc ~values:vc in
         fun row ->
           let c = classify row in
           let code =
             if c < 0 then poly_unclassified_code
             else Array.unsafe_get poly_area_code_of_style c
           in
           let want_area_lbl = c >= 0 && Array.unsafe_get area_label_mask c in
           let cls_byte = ref code in
           let flg_byte = ref 0 in
           let is_bldg = Style.is_building c in
           if (want_area_lbl && k_name >= 0) || k_hn >= 0 || any_bp_key then begin
             let k0 = Slice.String_list_codes.row_start kc row
             and k1 = Slice.String_list_codes.row_end kc row
             and v0 = Slice.String_list_codes.row_start vc row in
             let has_name = ref false
             and has_hn = ref false
             and is_bp = ref false
             and has_bldg_detail = ref false in
             for j = 0 to k1 - k0 - 1 do
               let k = Slice.String_list_codes.code kc (k0 + j) in
               if k = k_name && k_name >= 0 then has_name := true
               else if k = k_hn && k_hn >= 0 then has_hn := true
               else if k = k_bpart && k_bpart >= 0 then begin
                 let v = Slice.String_list_codes.code vc (v0 + j) in
                 if v <> v_no then is_bp := true
               end
               else if is_bldg && k = k_roof_shape && k_roof_shape >= 0 then begin
                 let v = Slice.String_list_codes.code vc (v0 + j) in
                 if
                   (v_pyramidal >= 0 && v = v_pyramidal)
                   || (v_cone >= 0 && v = v_cone)
                   || (v_dome >= 0 && v = v_dome)
                   || (v_onion >= 0 && v = v_onion)
                   || (v_skillion >= 0 && v = v_skillion)
                 then has_bldg_detail := true
               end
               else if
                 is_bldg
                 && ((k = k_bmat && k_bmat >= 0) || (k = k_fmat && k_fmat >= 0))
               then begin
                 let v = Slice.String_list_codes.code vc (v0 + j) in
                 if
                   (v_glass >= 0 && v = v_glass)
                   || (v_mirror >= 0 && v = v_mirror)
                 then has_bldg_detail := true
               end
             done;
             if want_area_lbl && !has_name then
               cls_byte := !cls_byte lor poly_flag_area_label;
             if !has_hn && not !has_name then
               flg_byte := !flg_byte lor poly_flag_hn_unnamed;
             if !is_bp || !has_bldg_detail then
               flg_byte := !flg_byte lor poly_flag_building_detail
           end;
           if maybe_poi row then flg_byte := !flg_byte lor poly_flag_maybe_poi;
           if c >= 0 && Array.unsafe_get poi_labelled_mask c then
             flg_byte := !flg_byte lor poly_flag_poi_labelled;
           if is_bldg then
             flg_byte := !flg_byte lor (building row lsl poly_building_shift);
           let packed = !cls_byte lor (!flg_byte lsl 8) in
           let o = Rows.record out in
           Record.set_int o Cls_centre.cls packed;
           if c >= 0 && Style.has_fill c && not (Slice.Int.is_null x0_v row)
           then begin
             Record.set_int o Cls_centre.lon
               ((Slice.Int.get x0_v row + Slice.Int.get x1_v row) / 2);
             Record.set_int o Cls_centre.lat
               ((Slice.Int.get y0_v row + Slice.Int.get y1_v row) / 2)
           end;
           Rows.commit out)
  |> Q.select [ Cls_centre.cls; Cls_centre.lon; Cls_centre.lat ]

(* The centres of the filled areas (streaming; [geometry/polygons] has one row per
   (osm_type, osm_id)). *)
let centres_from_cache t cls_ba =
  let tbl, _ =
    Table.with_int8_column t.polygons ~name:"style_class" cls_ba
      ~decode:poly_decode_style
      ~keep:(fun c -> c >= 0 && Style.has_fill c)
      ()
  in
  Q.scan tbl
  |> Q.select
       [
         E.((P.min_lon + P.max_lon) / int 2) |> as_ "lon";
         E.((P.min_lat + P.max_lat) / int 2) |> as_ "lat";
       ]

let centres t =
  match cached_polygon_classes t.polygons with
  | Some cls_ba -> centres_from_cache t cls_ba
  | None ->
      classified_polygons t
      |> Q.filter (class_has Style.has_fill)
      |> Q.select
           [
             E.((P.min_lon + P.max_lon) / int 2) |> as_ "lon";
             E.((P.min_lat + P.max_lat) / int 2) |> as_ "lat";
           ]

(* In-place 3-way quickselect on an int32 bigarray: returns the k-th smallest value. *)
let select_i32
    (a : (int32, Bigarray.int32_elt, Bigarray.c_layout) Bigarray.Array1.t) n k =
  let module A = Bigarray.Array1 in
  let swap i j =
    let t = A.unsafe_get a i in
    A.unsafe_set a i (A.unsafe_get a j);
    A.unsafe_set a j t
  in
  let lo = ref 0 and hi = ref (n - 1) in
  let done_ = ref false in
  while (not !done_) && !lo < !hi do
    let l = !lo and r = !hi in
    let m = l + ((r - l) lsr 1) in
    if Int32.compare (A.unsafe_get a m) (A.unsafe_get a l) < 0 then swap l m;
    if Int32.compare (A.unsafe_get a r) (A.unsafe_get a l) < 0 then swap l r;
    if Int32.compare (A.unsafe_get a r) (A.unsafe_get a m) < 0 then swap m r;
    let pivot = A.unsafe_get a m in
    let lt = ref l and i = ref l and gt = ref r in
    while !i <= !gt do
      let c = Int32.compare (A.unsafe_get a !i) pivot in
      if c < 0 then begin
        swap !lt !i;
        incr lt;
        incr i
      end
      else if c > 0 then begin
        swap !i !gt;
        decr gt
      end
      else incr i
    done;
    if k < !lt then hi := !lt - 1
    else if k > !gt then lo := !gt + 1
    else done_ := true
  done;
  Int32.to_int (A.unsafe_get a k)

(* The extent of the bulk of the data: from the 0.1th to the 99.9th percentile of the
   centres of the filled areas, on each axis. Lines, boundaries and the few areas that
   reach far beyond the extract are left out: the Rhine and its banks run from
   Liechtenstein to Lake Constance, the maritime boundary of Monaco would make its
   extent twenty times too large. *)
(* Exact order-statistic selection in bounded memory: buffers up to [in_mem_limit]
   rows in memory (1 pass on regional extracts like IdF), and transparently switches to
   an exact 2-pass 16-bit radix histogram (~1 MB RAM) for France/Planet-scale datasets. *)
let extent t =
  let module A = Bigarray.Array1 in
  let in_mem_limit = 4_000_000 in
  let bucket_of v = (v + 0x8000_0000) lsr 16 in
  let cap = ref 1024 in
  let lons = ref (A.create Bigarray.int32 Bigarray.c_layout !cap) in
  let lats = ref (A.create Bigarray.int32 Bigarray.c_layout !cap) in
  let n = ref 0 in
  let hist_mode = ref false in
  let lon_hist = ref [||] and lat_hist = ref [||] in
  let switch_to_hist () =
    let lh = Array.make 65536 0 and th = Array.make 65536 0 in
    let xs = !lons and ys = !lats in
    for i = 0 to !n - 1 do
      let bx = bucket_of (Int32.to_int (A.unsafe_get xs i)) in
      let by = bucket_of (Int32.to_int (A.unsafe_get ys i)) in
      Array.unsafe_set lh bx (Array.unsafe_get lh bx + 1);
      Array.unsafe_set th by (Array.unsafe_get th by + 1)
    done;
    lon_hist := lh;
    lat_hist := th;
    lons := A.create Bigarray.int32 Bigarray.c_layout 0;
    lats := A.create Bigarray.int32 Bigarray.c_layout 0;
    cap := 0;
    hist_mode := true
  in
  let ensure needed =
    if needed > !cap then begin
      let c = ref (max 1024 !cap) in
      while !c < needed do
        c := 2 * !c
      done;
      let c = min !c in_mem_limit in
      let nl = A.create Bigarray.int32 Bigarray.c_layout c in
      let nt = A.create Bigarray.int32 Bigarray.c_layout c in
      A.blit (A.sub !lons 0 !n) (A.sub nl 0 !n);
      A.blit (A.sub !lats 0 !n) (A.sub nt 0 !n);
      lons := nl;
      lats := nt;
      cap := c
    end
  in
  let poly_len = Table.length t.polygons in
  let cls_ba =
    if
      poly_area_count < poly_unclassified_code
      && poly_len > 0
      && poly_len <= poly_cls_limit ()
    then
      Some
        ( Engine_buffer.create Engine_buffer.uint8 poly_len,
          Engine_buffer.create Engine_buffer.uint8 poly_len )
    else None
  in
  let row_idx = ref 0 in
  let lon_col = col ~ty:Type.int "lon" and lat_col = col ~ty:Type.int "lat" in
  polygon_classes_and_centres t
  |> Q.iter_batches (fun b ->
      let len = Batch.length b in
      if len > 0 then begin
        let cc = Slice.Int.of_slice (Batch.column b Cls_centre.cls) in
        let lc = Slice.Int.of_slice (Batch.column b Cls_centre.lon)
        and tc = Slice.Int.of_slice (Batch.column b Cls_centre.lat) in
        (match cls_ba with
        | Some (ba, fba) ->
            let base = !row_idx in
            for i = 0 to len - 1 do
              let v = Slice.Int.get cc i in
              A.unsafe_set ba (base + i) (v land 0xff);
              A.unsafe_set fba (base + i) ((v lsr 8) land 0xff)
            done
        | None -> ());
        row_idx := !row_idx + len;
        (* Count filled rows in this batch before buffering. *)
        let kept = ref 0 in
        for i = 0 to len - 1 do
          let c = poly_decode_style (Slice.Int.get cc i) in
          if c >= 0 && Style.has_fill c && not (Slice.Int.is_null lc i) then
            incr kept
        done;
        let klen = !kept in
        if klen > 0 then begin
          if (not !hist_mode) && !n + klen > in_mem_limit then switch_to_hist ();
          if !hist_mode then begin
            let lh = !lon_hist and th = !lat_hist in
            for i = 0 to len - 1 do
              let c = poly_decode_style (Slice.Int.get cc i) in
              if c >= 0 && Style.has_fill c && not (Slice.Int.is_null lc i) then begin
                let bx = bucket_of (Slice.Int.get lc i)
                and by = bucket_of (Slice.Int.get tc i) in
                Array.unsafe_set lh bx (Array.unsafe_get lh bx + 1);
                Array.unsafe_set th by (Array.unsafe_get th by + 1)
              end
            done;
            n := !n + klen
          end
          else begin
            ensure (!n + klen);
            let xs = !lons and ys = !lats in
            let w = ref !n in
            for i = 0 to len - 1 do
              let c = poly_decode_style (Slice.Int.get cc i) in
              if c >= 0 && Style.has_fill c && not (Slice.Int.is_null lc i) then begin
                let pos = !w in
                A.unsafe_set xs pos (Int32.of_int (Slice.Int.get lc i));
                A.unsafe_set ys pos (Int32.of_int (Slice.Int.get tc i));
                w := pos + 1
              end
            done;
            n := !w
          end
        end
      end);
  (match cls_ba with
  | Some (ba, fba) when !row_idx = poly_len ->
      Atomic.set last_poly_cls
        (Some { tbl = t.polygons; cls = ba; flags = fba })
  | _ -> ());
  let n = !n in
  if n = 0 then None
  else
    let lo_rank = n / 1000 and hi_rank = n - 1 - (n / 1000) in
    if not !hist_mode then
      let min_lon = select_i32 !lons n lo_rank in
      let max_lon =
        if hi_rank = lo_rank then min_lon else select_i32 !lons n hi_rank
      in
      let min_lat = select_i32 !lats n lo_rank in
      let max_lat =
        if hi_rank = lo_rank then min_lat else select_i32 !lats n hi_rank
      in
      Some (min_lon, min_lat, max_lon, max_lat)
    else begin
      let find_bucket hist rank =
        let rec go b acc =
          let c = Array.unsafe_get hist b in
          if acc + c > rank then (b, rank - acc, c) else go (b + 1) (acc + c)
        in
        go 0 0
      in
      let b_x0, r_x0, c_x0 = find_bucket !lon_hist lo_rank in
      let b_x1, r_x1, c_x1 = find_bucket !lon_hist hi_rank in
      let b_y0, r_y0, c_y0 = find_bucket !lat_hist lo_rank in
      let b_y1, r_y1, c_y1 = find_bucket !lat_hist hi_rank in
      let x0_buf = A.create Bigarray.int32 Bigarray.c_layout c_x0 in
      let x1_buf =
        if b_x1 = b_x0 then x0_buf
        else A.create Bigarray.int32 Bigarray.c_layout c_x1
      in
      let y0_buf = A.create Bigarray.int32 Bigarray.c_layout c_y0 in
      let y1_buf =
        if b_y1 = b_y0 then y0_buf
        else A.create Bigarray.int32 Bigarray.c_layout c_y1
      in
      let ix0 = ref 0 and ix1 = ref 0 and iy0 = ref 0 and iy1 = ref 0 in
      centres t
      |> Q.iter_batches (fun b ->
          let len = Batch.length b in
          if len > 0 then begin
            let lc = Slice.Int.of_slice (Batch.column b lon_col)
            and tc = Slice.Int.of_slice (Batch.column b lat_col) in
            for i = 0 to len - 1 do
              let x = Slice.Int.get lc i in
              let bx = bucket_of x in
              if bx = b_x0 then begin
                A.unsafe_set x0_buf !ix0 (Int32.of_int x);
                incr ix0
              end
              else if bx = b_x1 then begin
                A.unsafe_set x1_buf !ix1 (Int32.of_int x);
                incr ix1
              end;
              let y = Slice.Int.get tc i in
              let by = bucket_of y in
              if by = b_y0 then begin
                A.unsafe_set y0_buf !iy0 (Int32.of_int y);
                incr iy0
              end
              else if by = b_y1 then begin
                A.unsafe_set y1_buf !iy1 (Int32.of_int y);
                incr iy1
              end
            done
          end);
      let min_lon = select_i32 x0_buf !ix0 r_x0 in
      let max_lon =
        if hi_rank = lo_rank then min_lon
        else if b_x1 = b_x0 then select_i32 x0_buf !ix0 r_x1
        else select_i32 x1_buf !ix1 r_x1
      in
      let min_lat = select_i32 y0_buf !iy0 r_y0 in
      let max_lat =
        if hi_rank = lo_rank then min_lat
        else if b_y1 = b_y0 then select_i32 y0_buf !iy0 r_y1
        else select_i32 y1_buf !iy1 r_y1
      in
      Some (min_lon, min_lat, max_lon, max_lat)
    end

let deg x = float x *. 1e-7
let origin_step = 100_000.

let frame_of_extent ?(origin = `Stable) ~min_lon ~min_lat ~max_lon ~max_lat () :
    Map_pack.frame =
  let x0 = Mercator.x_of_lon (deg min_lon)
  and x1 = Mercator.x_of_lon (deg max_lon) in
  let y0 = Mercator.y_of_lat (deg min_lat)
  and y1 = Mercator.y_of_lat (deg max_lat) in
  let mid_x = (x0 +. x1) /. 2. and mid_y = (y0 +. y1) /. 2. in
  let origin_x, origin_y =
    match origin with
    | `Centre -> (Float.round mid_x, Float.round mid_y)
    | `At (x, y) ->
        if not (Float.is_finite x && Float.is_finite y) then
          invalid_arg "Build.frame_of_extent: origin not finite";
        (x, y)
    | `Stable ->
        let snap v = (Float.round (v /. origin_step) *. origin_step) +. 0. in
        (snap mid_x, snap mid_y)
  in
  {
    origin_x;
    origin_y;
    min_x = x0 -. origin_x;
    min_y = y0 -. origin_y;
    max_x = x1 -. origin_x;
    max_y = y1 -. origin_y;
    units_per_metre = Mercator.units_per_metre (Mercator.lat_of_y mid_y);
  }

let project = Map_pack.project

let xs (f : Map_pack.frame) lons =
  E.func1 "mercator_x"
    Type.(list int)
    Type.(list float)
    (List.map (Map_pack.x_of_lon f))
    lons

let ys (f : Map_pack.frame) lats =
  E.func1 "mercator_y"
    Type.(list int)
    Type.(list float)
    (List.map (Map_pack.y_of_lat f))
    lats

(* ---- Fills ---- *)

(* Per-domain reusable scratch buffers for triangulation, avoiding per-polygon
   Bigarray malloc/finalizer and intermediate int array allocations. Oversized
   polygons (> 65536 vertices) use temporary buffers so DLS retention stays <= 512 KB. *)
type tri_scratch = {
  mutable xs : Geom.int32s;
  mutable ys : Geom.int32s;
  out : Geom.Ints.t;
}

let tri_scratch_max_retain = 65536

let tri_dls =
  Domain.DLS.new_key (fun () ->
      {
        xs = Engine_buffer.create Engine_buffer.int32 256;
        ys = Engine_buffer.create Engine_buffer.int32 256;
        out = Geom.Ints.create ~capacity:256 ();
      })

let fits_i32 x = x >= -0x8000_0000 && x <= 0x7fff_ffff

let triangles_general lons lats rings polygons =
  let module A = Bigarray.Array1 in
  let n = List.length lons in
  let sc = Domain.DLS.get tri_dls in
  let xs, ys =
    if n <= tri_scratch_max_retain then begin
      if A.dim sc.xs < n then begin
        let cap = ref (max 256 (A.dim sc.xs)) in
        while !cap < n do
          cap := 2 * !cap
        done;
        let cap = min !cap tri_scratch_max_retain in
        sc.xs <- Engine_buffer.create Engine_buffer.int32 cap;
        sc.ys <- Engine_buffer.create Engine_buffer.int32 cap
      end;
      (sc.xs, sc.ys)
    end
    else
      ( Engine_buffer.create Engine_buffer.int32 n,
        Engine_buffer.create Engine_buffer.int32 n )
  in
  let rec fill i lx ly =
    match (lx, ly) with
    | [], [] -> ()
    | x :: tx, y :: ty ->
        if not (fits_i32 x && fits_i32 y) then
          invalid_arg "Coords.of_arrays: value out of int32 range";
        A.unsafe_set xs i (Int32.of_int x);
        A.unsafe_set ys i (Int32.of_int y);
        fill (i + 1) tx ty
    | _ -> invalid_arg "Coords.of_arrays: lengths differ"
  in
  fill 0 lons lats;
  let out = sc.out in
  Geom.Ints.clear out;
  (match polygons with
  | [ 0; 1 ] -> (
      match rings with
      | [ 0; m ] ->
          Triangulate.polygon_sub ~offset:0 ~xs ~ys ~base:0 ~len:m
            ~rings:[| 0; m |] out
      | _ ->
          let r_arr = Array.of_list rings in
          let nr = Array.length r_arr - 1 in
          if nr > 0 then begin
            let v0 = r_arr.(0) and v1 = r_arr.(nr) in
            let sub_r =
              if v0 = 0 then r_arr
              else Array.init (nr + 1) (fun k -> r_arr.(k) - v0)
            in
            Triangulate.polygon_sub ~offset:v0 ~xs ~ys ~base:v0 ~len:(v1 - v0)
              ~rings:sub_r out
          end)
  | _ ->
      let r_arr = Array.of_list rings and p_arr = Array.of_list polygons in
      for p = 0 to Array.length p_arr - 2 do
        let r0 = p_arr.(p) and r1 = p_arr.(p + 1) in
        let v0 = r_arr.(r0) and v1 = r_arr.(r1) in
        let sub_r = Array.init (r1 - r0 + 1) (fun k -> r_arr.(r0 + k) - v0) in
        Triangulate.polygon_sub ~offset:v0 ~xs ~ys ~base:v0 ~len:(v1 - v0)
          ~rings:sub_r out
      done);
  Geom.Ints.to_list out

(* The triangles of a multipolygon, as indices into its vertices. Triangulation runs on
   the integer coordinates (exact predicates); Mercator is monotone in both axes and
   nearly affine over one polygon, so the triangles stay valid once projected. *)
let triangles lons lats rings polygons =
  match (polygons, rings, lons, lats) with
  | [ 0; 1 ], [ 0; 3 ], [ x0; x1; x2 ], [ y0; y1; y2 ]
    when fits_i32 x0 && fits_i32 x1 && fits_i32 x2 && fits_i32 y0 && fits_i32 y1
         && fits_i32 y2 ->
      let o = Spatial_geom.Predicates.orient x0 y0 x1 y1 x2 y2 in
      if o > 0 then [ 1; 2; 0 ] else if o < 0 then [ 1; 0; 2 ] else []
  | [ 0; 1 ], [ 0; 4 ], [ x0; x1; x2; x3 ], [ y0; y1; y2; y3 ]
    when fits_i32 x0 && fits_i32 x1 && fits_i32 x2 && fits_i32 x3 && fits_i32 y0
         && fits_i32 y1 && fits_i32 y2 && fits_i32 y3 ->
      let module P = Spatial_geom.Predicates in
      let o0 = P.orient x0 y0 x1 y1 x2 y2 in
      let o1 = P.orient x1 y1 x2 y2 x3 y3 in
      let o2 = P.orient x2 y2 x3 y3 x0 y0 in
      let o3 = P.orient x3 y3 x0 y0 x1 y1 in
      if o0 > 0 && o1 > 0 && o2 > 0 && o3 > 0 then [ 2; 3; 0; 0; 1; 2 ]
      else if o0 < 0 && o1 < 0 && o2 < 0 && o3 < 0 then [ 1; 0; 3; 3; 2; 1 ]
      else triangles_general lons lats rings polygons
  | _ -> triangles_general lons lats rings polygons

let triangles_arrays_general (lons : int array) (lats : int array)
    (rings : int array) (polygons : int array) =
  let module A = Bigarray.Array1 in
  let n = Array.length lons in
  if Array.length lats <> n then invalid_arg "Coords.of_arrays: lengths differ";
  let sc = Domain.DLS.get tri_dls in
  let xs, ys =
    if n <= tri_scratch_max_retain then begin
      if A.dim sc.xs < n then begin
        let cap = ref (max 256 (A.dim sc.xs)) in
        while !cap < n do
          cap := 2 * !cap
        done;
        let cap = min !cap tri_scratch_max_retain in
        sc.xs <- Engine_buffer.create Engine_buffer.int32 cap;
        sc.ys <- Engine_buffer.create Engine_buffer.int32 cap
      end;
      (sc.xs, sc.ys)
    end
    else
      ( Engine_buffer.create Engine_buffer.int32 n,
        Engine_buffer.create Engine_buffer.int32 n )
  in
  for i = 0 to n - 1 do
    let x = Array.unsafe_get lons i and y = Array.unsafe_get lats i in
    if not (fits_i32 x && fits_i32 y) then
      invalid_arg "Coords.of_arrays: value out of int32 range";
    A.unsafe_set xs i (Int32.of_int x);
    A.unsafe_set ys i (Int32.of_int y)
  done;
  let out = sc.out in
  Geom.Ints.clear out;
  let np = Array.length polygons - 1 in
  if
    np = 1 && Array.unsafe_get polygons 0 = 0 && Array.unsafe_get polygons 1 = 1
  then begin
    let nr = Array.length rings - 1 in
    if nr = 1 && Array.unsafe_get rings 0 = 0 then
      Triangulate.polygon_sub ~offset:0 ~xs ~ys ~base:0
        ~len:(Array.unsafe_get rings 1) ~rings out
    else if nr > 0 then begin
      let v0 = Array.unsafe_get rings 0 and v1 = Array.unsafe_get rings nr in
      let sub_r =
        if v0 = 0 then rings
        else Array.init (nr + 1) (fun k -> Array.unsafe_get rings k - v0)
      in
      Triangulate.polygon_sub ~offset:v0 ~xs ~ys ~base:v0 ~len:(v1 - v0)
        ~rings:sub_r out
    end
  end
  else
    for p = 0 to np - 1 do
      let r0 = Array.unsafe_get polygons p
      and r1 = Array.unsafe_get polygons (p + 1) in
      let v0 = Array.unsafe_get rings r0 and v1 = Array.unsafe_get rings r1 in
      let sub_r =
        Array.init (r1 - r0 + 1) (fun k -> Array.unsafe_get rings (r0 + k) - v0)
      in
      Triangulate.polygon_sub ~offset:v0 ~xs ~ys ~base:v0 ~len:(v1 - v0)
        ~rings:sub_r out
    done;
  Geom.Ints.to_array out

let triangles_arrays (lons : int array) (lats : int array) (rings : int array)
    (polygons : int array) =
  let n = Array.length lons in
  if
    n = 3
    && Array.length lats = 3
    && Array.length polygons = 2
    && Array.length rings = 2
    && Array.unsafe_get polygons 0 = 0
    && Array.unsafe_get polygons 1 = 1
    && Array.unsafe_get rings 0 = 0
    && Array.unsafe_get rings 1 = 3
  then
    let x0 = Array.unsafe_get lons 0
    and x1 = Array.unsafe_get lons 1
    and x2 = Array.unsafe_get lons 2 in
    let y0 = Array.unsafe_get lats 0
    and y1 = Array.unsafe_get lats 1
    and y2 = Array.unsafe_get lats 2 in
    if
      fits_i32 x0 && fits_i32 x1 && fits_i32 x2 && fits_i32 y0 && fits_i32 y1
      && fits_i32 y2
    then
      let o = Spatial_geom.Predicates.orient x0 y0 x1 y1 x2 y2 in
      if o > 0 then [| 1; 2; 0 |] else if o < 0 then [| 1; 0; 2 |] else [||]
    else triangles_arrays_general lons lats rings polygons
  else if
    n = 4
    && Array.length lats = 4
    && Array.length polygons = 2
    && Array.length rings = 2
    && Array.unsafe_get polygons 0 = 0
    && Array.unsafe_get polygons 1 = 1
    && Array.unsafe_get rings 0 = 0
    && Array.unsafe_get rings 1 = 4
  then
    let x0 = Array.unsafe_get lons 0
    and x1 = Array.unsafe_get lons 1
    and x2 = Array.unsafe_get lons 2
    and x3 = Array.unsafe_get lons 3 in
    let y0 = Array.unsafe_get lats 0
    and y1 = Array.unsafe_get lats 1
    and y2 = Array.unsafe_get lats 2
    and y3 = Array.unsafe_get lats 3 in
    if
      fits_i32 x0 && fits_i32 x1 && fits_i32 x2 && fits_i32 x3 && fits_i32 y0
      && fits_i32 y1 && fits_i32 y2 && fits_i32 y3
    then
      let module P = Spatial_geom.Predicates in
      let o0 = P.orient x0 y0 x1 y1 x2 y2 in
      let o1 = P.orient x1 y1 x2 y2 x3 y3 in
      let o2 = P.orient x2 y2 x3 y3 x0 y0 in
      let o3 = P.orient x3 y3 x0 y0 x1 y1 in
      if o0 > 0 && o1 > 0 && o2 > 0 && o3 > 0 then [| 2; 3; 0; 0; 1; 2 |]
      else if o0 < 0 && o1 < 0 && o2 < 0 && o3 < 0 then [| 1; 0; 3; 3; 2; 1 |]
      else triangles_arrays_general lons lats rings polygons
    else triangles_arrays_general lons lats rings polygons
  else triangles_arrays_general lons lats rings polygons

let ensure_i32_out (out : Engine_buffer.int32s ref) used need =
  let cur = !out in
  let cap = Bigarray.Array1.dim cur in
  if used + need <= cap then cur
  else begin
    let ncap = ref (max 64 cap) in
    while !ncap < used + need do
      ncap := 2 * !ncap
    done;
    let next = Engine_buffer.create Engine_buffer.int32 !ncap in
    if used > 0 then Engine_buffer.unsafe_blit_i32 cur 0 next 0 used;
    ignore (Engine_buffer.try_destroy cur);
    out := next;
    next
  end

let triangles_sub_i32_general ~(lons : Engine_buffer.int32s)
    ~(lats : Engine_buffer.int32s) ~v_off ~(rings : Engine_buffer.int32s) ~r_off
    ~nr_len ~polys ~poly_lo ~poly_hi ~out ~out_len =
  let module A = Bigarray.Array1 in
  let np = poly_hi - poly_lo - 1 in
  if
    np = 1 && nr_len = 2
    && Slice.Int_list.elem polys poly_lo = 0
    && Slice.Int_list.elem polys (poly_lo + 1) = 1
    && Int32.to_int (A.unsafe_get rings r_off) = 0
  then begin
    let len = Int32.to_int (A.unsafe_get rings (r_off + 1)) in
    if len >= 3 then begin
      let base = !out_len in
      let est = (3 * len) + 16 in
      let dst = ensure_i32_out out base est in
      let r =
        Triangulate.single_ring_i32 ~xs:lons ~ys:lats ~base:v_off ~len ~out:dst
          ~pos:base
      in
      if r >= 0 then out_len := base + r
      else begin
        let need = -r in
        let dst2 = ensure_i32_out out base need in
        let written = Triangulate.drain_i32 ~out:dst2 ~pos:base in
        out_len := base + written
      end
    end
  end
  else begin
    let sc = Domain.DLS.get tri_dls in
    let scratch = sc.out in
    Geom.Ints.clear scratch;
    if
      np = 1
      && Slice.Int_list.elem polys poly_lo = 0
      && Slice.Int_list.elem polys (poly_lo + 1) = 1
    then begin
      let nr = nr_len - 1 in
      if nr > 0 then begin
        let v0 = Int32.to_int (A.unsafe_get rings r_off)
        and v1 = Int32.to_int (A.unsafe_get rings (r_off + nr)) in
        let sub_r =
          Array.init (nr + 1) (fun k ->
              Int32.to_int (A.unsafe_get rings (r_off + k)) - v0)
        in
        Triangulate.polygon_sub ~offset:v0 ~xs:lons ~ys:lats ~base:(v_off + v0)
          ~len:(v1 - v0) ~rings:sub_r scratch
      end
    end
    else
      for p = 0 to np - 1 do
        let r0 = Slice.Int_list.elem polys (poly_lo + p)
        and r1 = Slice.Int_list.elem polys (poly_lo + p + 1) in
        let v0 = Int32.to_int (A.unsafe_get rings (r_off + r0))
        and v1 = Int32.to_int (A.unsafe_get rings (r_off + r1)) in
        let sub_r =
          Array.init
            (r1 - r0 + 1)
            (fun k -> Int32.to_int (A.unsafe_get rings (r_off + r0 + k)) - v0)
        in
        Triangulate.polygon_sub ~offset:v0 ~xs:lons ~ys:lats ~base:(v_off + v0)
          ~len:(v1 - v0) ~rings:sub_r scratch
      done;
    let cnt = Geom.Ints.length scratch in
    if cnt > 0 then begin
      let base = !out_len in
      let dst = ensure_i32_out out base cnt in
      let src = Geom.Ints.unsafe_ensure scratch 0 in
      for i = 0 to cnt - 1 do
        A.unsafe_set dst (base + i) (Int32.of_int (Array.unsafe_get src i))
      done;
      out_len := base + cnt
    end
  end

let triangles_sub_i32_into ~(lons : Engine_buffer.int32s)
    ~(lats : Engine_buffer.int32s) ~v_off ~nv ~(rings : Engine_buffer.int32s)
    ~r_off ~nr_len ~polys ~poly_row ~out ~out_len =
  let module A = Bigarray.Array1 in
  let poly_lo = Slice.Int_list.row_start polys poly_row
  and poly_hi = Slice.Int_list.row_end polys poly_row in
  let poly_len = poly_hi - poly_lo in
  if
    nv = 3 && poly_len = 2 && nr_len = 2
    && Slice.Int_list.elem polys poly_lo = 0
    && Slice.Int_list.elem polys (poly_lo + 1) = 1
    && Int32.to_int (A.unsafe_get rings r_off) = 0
    && Int32.to_int (A.unsafe_get rings (r_off + 1)) = 3
  then begin
    let x0 = Int32.to_int (A.unsafe_get lons v_off)
    and x1 = Int32.to_int (A.unsafe_get lons (v_off + 1))
    and x2 = Int32.to_int (A.unsafe_get lons (v_off + 2)) in
    let y0 = Int32.to_int (A.unsafe_get lats v_off)
    and y1 = Int32.to_int (A.unsafe_get lats (v_off + 1))
    and y2 = Int32.to_int (A.unsafe_get lats (v_off + 2)) in
    let o = Spatial_geom.Predicates.orient x0 y0 x1 y1 x2 y2 in
    if o > 0 then begin
      let base = !out_len in
      let d = ensure_i32_out out base 3 in
      A.unsafe_set d base 1l;
      A.unsafe_set d (base + 1) 2l;
      A.unsafe_set d (base + 2) 0l;
      out_len := base + 3
    end
    else if o < 0 then begin
      let base = !out_len in
      let d = ensure_i32_out out base 3 in
      A.unsafe_set d base 1l;
      A.unsafe_set d (base + 1) 0l;
      A.unsafe_set d (base + 2) 2l;
      out_len := base + 3
    end
  end
  else if
    nv = 4 && poly_len = 2 && nr_len = 2
    && Slice.Int_list.elem polys poly_lo = 0
    && Slice.Int_list.elem polys (poly_lo + 1) = 1
    && Int32.to_int (A.unsafe_get rings r_off) = 0
    && Int32.to_int (A.unsafe_get rings (r_off + 1)) = 4
  then begin
    let x0 = Int32.to_int (A.unsafe_get lons v_off)
    and x1 = Int32.to_int (A.unsafe_get lons (v_off + 1))
    and x2 = Int32.to_int (A.unsafe_get lons (v_off + 2))
    and x3 = Int32.to_int (A.unsafe_get lons (v_off + 3)) in
    let y0 = Int32.to_int (A.unsafe_get lats v_off)
    and y1 = Int32.to_int (A.unsafe_get lats (v_off + 1))
    and y2 = Int32.to_int (A.unsafe_get lats (v_off + 2))
    and y3 = Int32.to_int (A.unsafe_get lats (v_off + 3)) in
    let module P = Spatial_geom.Predicates in
    let o0 = P.orient x0 y0 x1 y1 x2 y2 in
    let o1 = P.orient x1 y1 x2 y2 x3 y3 in
    let o2 = P.orient x2 y2 x3 y3 x0 y0 in
    let o3 = P.orient x3 y3 x0 y0 x1 y1 in
    if o0 > 0 && o1 > 0 && o2 > 0 && o3 > 0 then begin
      let base = !out_len in
      let d = ensure_i32_out out base 6 in
      A.unsafe_set d base 2l;
      A.unsafe_set d (base + 1) 3l;
      A.unsafe_set d (base + 2) 0l;
      A.unsafe_set d (base + 3) 0l;
      A.unsafe_set d (base + 4) 1l;
      A.unsafe_set d (base + 5) 2l;
      out_len := base + 6
    end
    else if o0 < 0 && o1 < 0 && o2 < 0 && o3 < 0 then begin
      let base = !out_len in
      let d = ensure_i32_out out base 6 in
      A.unsafe_set d base 1l;
      A.unsafe_set d (base + 1) 0l;
      A.unsafe_set d (base + 2) 3l;
      A.unsafe_set d (base + 3) 3l;
      A.unsafe_set d (base + 4) 2l;
      A.unsafe_set d (base + 5) 1l;
      out_len := base + 6
    end
    else
      triangles_sub_i32_general ~lons ~lats ~v_off ~rings ~r_off ~nr_len ~polys
        ~poly_lo ~poly_hi ~out ~out_len
  end
  else
    triangles_sub_i32_general ~lons ~lats ~v_off ~rings ~r_off ~nr_len ~polys
      ~poly_lo ~poly_hi ~out ~out_len

let triangulate =
  E.func "triangulate"
    Type.(list int)
    [
      (Type.(list int), P.lons);
      (Type.(list int), P.lats);
      (Type.(list int), P.rings);
      (Type.(list int), P.polygons);
    ]
    triangles

let fills t ~frame =
  (* The sea pieces (geometry/sea) have the columns of the polygons. *)
  Q.union [ Q.scan t.polygons; Q.scan t.sea |> Q.bind P.def ]
  |> Q.bind P.def
  |> classify_query Area ~keys:P.tag_keys ~values:P.tag_values
  |> Q.filter (class_has Style.has_fill)
  |> Q.order_by [ col "style_class"; P.hilbert; P.osm_type; P.osm_id ]
  |> Q.select
       [
         col "style_class";
         P.osm_type;
         P.osm_id;
         xs frame P.lons |> as_ "xs";
         ys frame P.lats |> as_ "ys";
         P.rings;
         triangulate |> as_ "triangles";
       ]

(* ---- Strokes ---- *)

let strokes t ~frame =
  let one_part lons =
    E.func1 "one_part" Type.int
      Type.(list int)
      (fun n -> [ 0; n ])
      (E.list_length lons)
  in
  let lines q ~lons ~lats ~hilbert =
    q
    |> Q.select
         [
           col "style_class";
           hilbert |> as_ "hilbert";
           xs frame lons |> as_ "xs";
           ys frame lats |> as_ "ys";
           one_part lons |> as_ "parts";
           E.bool false |> as_ "closed";
         ]
  in
  let rings =
    classified_polygons t
    |> Q.filter (class_has Style.has_stroke)
    |> Q.select
         [
           col "style_class";
           P.hilbert |> as_ "hilbert";
           xs frame P.lons |> as_ "xs";
           ys frame P.lats |> as_ "ys";
           P.rings |> as_ "parts";
           E.bool true |> as_ "closed";
         ]
  in
  Q.union
    [
      rings;
      classified_lines t |> lines ~lons:L.lons ~lats:L.lats ~hilbert:L.hilbert;
      classified_coastlines t
      |> lines ~lons:C.lons ~lats:C.lats ~hilbert:C.hilbert;
    ]
  |> Q.order_by [ col "style_class"; col "hilbert" ]

(* ---- Growable buffers ---- *)

module Grow (K : sig
  type elt
  type kind

  val kind : (elt, kind) Bigarray.kind
end) =
struct
  type t = {
    mutable a : (K.elt, K.kind, Bigarray.c_layout) Bigarray.Array1.t;
    mutable n : int;
  }

  let create () =
    { a = Bigarray.Array1.create K.kind Bigarray.c_layout 1024; n = 0 }

  let add t x =
    let cap = Bigarray.Array1.dim t.a in
    if t.n = cap then begin
      let b = Bigarray.Array1.create K.kind Bigarray.c_layout (2 * cap) in
      Bigarray.Array1.blit t.a (Bigarray.Array1.sub b 0 cap);
      t.a <- b
    end;
    Bigarray.Array1.unsafe_set t.a t.n x;
    t.n <- t.n + 1

  let length t = t.n
  let contents t = Bigarray.Array1.sub t.a 0 t.n
end

module F32 = Grow (struct
  type elt = float
  type kind = Bigarray.float32_elt

  let kind = Bigarray.float32
end)

module I32 = Grow (struct
  type elt = int32
  type kind = Bigarray.int32_elt

  let kind = Bigarray.int32
end)

(* ---- The pack ---- *)

type stats = {
  features : int array;
  fill_vertices : int;
  triangles : int;
  line_points : int;
  segments : int;
  batches : int;
  farthest : float;
}

let ints = Type.(list int)
let floats = Type.(list float)

(* Ranges of the classes in a buffer, filled in class order. *)
let ranges () = Array.make Style.count (0, 0)

let extend r c ~first ~last =
  let f, n = r.(c) in
  r.(c) <- (if n = 0 then (first, last - first) else (f, last - f))

let pack t =
  let frame =
    match extent t with
    | Some (min_lon, min_lat, max_lon, max_lat) ->
        frame_of_extent ~origin:`Centre ~min_lon ~min_lat ~max_lon ~max_lat ()
    | None -> failwith "render-pack: no filled area to draw"
  in
  let features = Array.make Style.count 0 in
  (* Fills: vertices, then the triangles offset by the first vertex of the feature. *)
  let fill_xy = F32.create ()
  and fill_idx = I32.create ()
  and fill_ranges = ranges () in
  Q.iter_rows
    (fun r ->
      let c = Row.get r (col ~ty:Type.int "style_class") in
      let base = F32.length fill_xy / 2 and first = I32.length fill_idx in
      List.iter2
        (fun x y ->
          F32.add fill_xy x;
          F32.add fill_xy y)
        (Row.get r (col ~ty:floats "xs"))
        (Row.get r (col ~ty:floats "ys"));
      List.iter
        (fun i -> I32.add fill_idx (Int32.of_int (base + i)))
        (Row.get r (col ~ty:ints "triangles"));
      features.(c) <- features.(c) + 1;
      extend fill_ranges c ~first ~last:(I32.length fill_idx))
    (fills t ~frame);
  (* Strokes: each part (closed again for rings) followed by a break point. *)
  let line_xy = F32.create () and line_ranges = ranges () in
  let point x y =
    F32.add line_xy x;
    F32.add line_xy y
  in
  Q.iter_rows
    (fun r ->
      let c = Row.get r (col ~ty:Type.int "style_class") in
      let xs = Array.of_list (Row.get r (col ~ty:floats "xs")) in
      let ys = Array.of_list (Row.get r (col ~ty:floats "ys")) in
      let parts = Array.of_list (Row.get r (col ~ty:ints "parts")) in
      let closed = Row.get r (col ~ty:Type.bool "closed") in
      let first = F32.length line_xy / 2 in
      for k = 0 to Array.length parts - 2 do
        let a = parts.(k) and b = parts.(k + 1) in
        if b - a >= 2 then begin
          for i = a to b - 1 do
            point xs.(i) ys.(i)
          done;
          if closed then point xs.(a) ys.(a);
          point Map_pack.break Map_pack.break
        end
      done;
      if not (Style.has_fill c) then features.(c) <- features.(c) + 1;
      extend line_ranges c ~first ~last:(F32.length line_xy / 2))
    (strokes t ~frame);
  let batches =
    Style.classes |> Array.to_list
    |> List.mapi (fun c (cls : Style.style_class) ->
        (* No arrows in a pack: it does not know which lines are one-way. *)
        List.filter_map
          (fun (l : Style.layer) ->
            let batch kind (first, count) =
              Some
                {
                  Map_pack.cls = c;
                  kind;
                  pass = l.pass;
                  z = l.z;
                  first;
                  count;
                  paint = l.paint;
                }
            in
            match l.pass with
            | Fill -> batch Map_pack.Triangles fill_ranges.(c)
            | Outline | Casing | Inline -> batch Segments line_ranges.(c)
            | Arrows -> None)
          (Style.undashed cls.layers))
    |> List.concat
    |> List.stable_sort (fun (a : Map_pack.batch) b -> compare a.z b.z)
    |> Array.of_list
  in
  let p =
    {
      Map_pack.frame;
      background = Style.background;
      classes = Array.map (fun (c : Style.style_class) -> c.name) Style.classes;
      batches;
      fill_xy = F32.contents fill_xy;
      fill_idx = I32.contents fill_idx;
      line_xy = F32.contents line_xy;
    }
  in
  Map_pack.check p;
  ( p,
    {
      features;
      fill_vertices = F32.length fill_xy / 2;
      triangles = I32.length fill_idx / 3;
      line_points = F32.length line_xy / 2;
      segments = Map_pack.segments p;
      batches = Array.length batches;
      farthest =
        List.fold_left
          (fun m a ->
            let r = ref m in
            for i = 0 to Bigarray.Array1.dim a - 1 do
              let v = Float.abs a.{i} in
              if not (Map_pack.is_break v) then r := Float.max !r v
            done;
            !r)
          0. [ p.fill_xy; p.line_xy ];
    } )
