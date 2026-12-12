open Map_format
open Map_pack

type tags = (string * string) list
type geometry = Area | Line
type layer = { pass : Map_pack.pass; z : int; paint : Map_pack.paint }

type style_class = {
  name : string;
  geometry : geometry;
  select : tags -> bool;
  layers : layer list;
}

(* ---- Tag predicates ---- *)

type pred =
  | Is of string * string list
  | Has of string
  | Any of pred list
  | All of pred list
  | Not of pred
  | Int_tag of string * int * int

let rec assoc_str (key : string) = function
  | [] -> None
  | (k, v) :: rest -> if String.equal k key then Some v else assoc_str key rest

let rec mem_str (v : string) = function
  | [] -> false
  | x :: rest -> String.equal x v || mem_str v rest

let rec eval_pred p tags =
  match p with
  | Is (key, values) -> (match assoc_str key tags with Some v -> mem_str v values | None -> false)
  | Has key -> (match assoc_str key tags with Some v -> not (String.equal v "no") | None -> false)
  | Any ps -> List.exists (fun p -> eval_pred p tags) ps
  | All ps -> List.for_all (fun p -> eval_pred p tags) ps
  | Not p -> not (eval_pred p tags)
  | Int_tag (key, low, high) -> (
      match Option.bind (assoc_str key tags) int_of_string_opt with
      | Some n -> low <= n && n <= high
      | None -> false)

let is key values = Is (key, values)
let has key = Has key
let any ps = Any ps
let all ps = All ps
let not_ p = Not p
let int_tag key ~low ~high = Int_tag (key, low, high)

let in_tunnel = is "tunnel" [ "yes"; "culvert" ]

(* ---- Paints ---- *)

let hex ?(a = 1.) c =
  let f k = float ((c lsr k) land 0xff) /. 255. in
  { r = f 16; g = f 8; b = f 0; a }

(* One-way arrows: OSM Carto's blue. *)
let arrow_colour = hex 0x6c70d5

let no_width = { metres = 0.; min_px = 0.; max_px = 0. }

(* [fade]: the zoom at which the layer is fully opaque, fading in from [min_zoom]
   (0: none). *)
let fill ?(min_zoom = 0.) ?(fade = 0.) ~z colour =
  { pass = Fill; z; paint = { colour; width = no_width; extra_px = 0.; min_zoom; fade_zoom = fade } }

let stroke ?(pass = Inline) ?(min_zoom = 0.) ?(fade = 0.) ?(extra_px = 0.) ~z colour width =
  { pass; z; paint = { colour; width; extra_px; min_zoom; fade_zoom = fade } }

let metres ?(max_px = 64.) m ~min_px = { metres = m; min_px; max_px }
let pixels px = { metres = 0.; min_px = px; max_px = px }

let area name pred layers = (pred, { name; geometry = Area; select = eval_pred pred; layers })
let line name pred layers = (pred, { name; geometry = Line; select = eval_pred pred; layers })

(* A road: a casing (darker, 2.5 px wider) under an inline. Every casing (z 60..67) is
   drawn before every inline (z 70..77), so that crossing roads merge; within each, the
   more important roads come later. One-way roads (a layering bucket of their own,
   {!Layering}) also get arrows along them from zoom 16, over their inline (same [z],
   after it), except motorways (one-way by definition: arrows would only clutter). The
   arrows' width is the road's: the client sizes them from it. *)
let road name ~rank ~values ~m ~min_px ?(casing_zoom = 12.) ?(min_zoom = 0.) ?(arrows = true) ~colour ~casing () =
  let width = metres m ~min_px in
  line name
    (all [ is "highway" values; not_ in_tunnel ])
    ([
       stroke ~pass:Casing ~min_zoom:(Float.max min_zoom casing_zoom) ~extra_px:2.5 ~z:(60 + rank) casing width;
       stroke ~min_zoom ~z:(70 + rank) colour width;
     ]
    @ if arrows then [ stroke ~pass:Arrows ~min_zoom:16. ~z:(70 + rank) arrow_colour width ] else [])

let links l = l @ List.map (fun v -> v ^ "_link") l
let vehicle_roads =
  links [ "motorway"; "trunk"; "primary"; "secondary"; "tertiary" ]
  @ [ "residential"; "unclassified"; "living_street"; "road"; "service" ]

let major_roads = links [ "motorway"; "trunk"; "primary"; "secondary" ]
let rails = [ "rail"; "light_rail"; "narrow_gauge"; "tram"; "subway"; "funicular"; "monorail" ]

(* ---- The table ----

   Minimum zooms (M6b) decide the zoom tiers a class is stored in (Tiers): buildings
   from 14 (the last tier, full data), minor classes from 11 to 13, landuse from 10, wood,
   railways and secondary roads from 8, primary roads from 7; motorways, trunks, water,
   rivers, boundaries and the coastline at every zoom.

   Colours mostly follow OSM Carto, some from the old Cairo renderer (osm_display.ml).
   z: landuse 10..18, water 20..25, tunnels 26..29, pedestrian areas 30, buildings 40,
   paths 50, road casings 60, road inlines and arrows 70, rail 80, boundaries 90,
   coastline 95. Buildings fade in over half a zoom level (fill from 14, outline from
   16) instead of popping. *)

let class_defs =
  [|
    (* Areas, most specific first. *)
    area "building"
      (all [ has "building" ])
      [
        fill ~min_zoom:14. ~fade:14.5 ~z:40 (hex 0xd9d0c9);
        stroke ~pass:Outline ~min_zoom:16. ~fade:16.5 ~z:41 (hex 0xb9a99c) (pixels 1.);
      ];
    area "water"
      (any
         [
           is "natural" [ "water" ];
           has "water";
           is "landuse" [ "reservoir"; "basin" ];
           is "leisure" [ "swimming_pool" ];
           is "amenity" [ "fountain" ];
           is "waterway" [ "riverbank"; "dock"; "canal" ];
         ])
      [ fill ~z:20 (hex 0xaad3df) ];
    area "pier" (is "man_made" [ "pier"; "breakwater"; "quay"; "groyne" ]) [ fill ~z:22 (hex 0xe6e1da) ];
    area "pedestrian_area"
      (any
         [
           is "highway" [ "pedestrian"; "footway"; "platform"; "living_street" ];
           has "area:highway";
           is "place" [ "square" ];
           is "railway" [ "platform" ];
           is "public_transport" [ "platform" ];
         ])
      [ fill ~min_zoom:13. ~z:30 (hex 0xdddde8) ];
    area "sport" (is "leisure" [ "pitch"; "track"; "sports_centre"; "stadium" ]) [ fill ~min_zoom:10. ~z:16 (hex 0xaae0cb) ];
    area "parking"
      (is "amenity" [ "parking"; "motorcycle_parking"; "bicycle_parking"; "parking_space" ])
      [ fill ~min_zoom:13. ~z:18 (hex 0xeeeeee) ];
    area "wood" (any [ is "natural" [ "wood"; "scrub" ]; is "landuse" [ "forest" ] ]) [ fill ~min_zoom:8. ~z:14 (hex 0xadd19e) ];
    area "park"
      (any
         [
           is "leisure" [ "park"; "garden"; "playground"; "dog_park"; "golf_course" ];
           is "landuse" [ "recreation_ground"; "cemetery"; "village_green" ];
         ])
      [ fill ~min_zoom:10. ~z:12 (hex 0xc8facc) ];
    area "grass"
      (any [ is "landuse" [ "grass"; "meadow"; "flowerbed" ]; is "natural" [ "grassland"; "heath" ] ])
      [ fill ~min_zoom:10. ~z:12 (hex 0xcdebb0) ];
    area "rock" (is "natural" [ "bare_rock"; "scree"; "shingle" ]) [ fill ~min_zoom:10. ~z:14 (hex 0xe4dcd3) ];
    area "sand" (is "natural" [ "beach"; "sand" ]) [ fill ~min_zoom:10. ~z:14 (hex 0xfff1ba) ];
    area "glacier" (is "natural" [ "glacier" ]) [ fill ~min_zoom:10. ~z:14 (hex 0xddecec) ];
    area "farmland"
      (is "landuse"
         [ "farmland"; "farmyard"; "orchard"; "vineyard"; "allotments"; "greenhouse_horticulture"; "plant_nursery" ])
      [ fill ~min_zoom:10. ~z:10 (hex 0xeef0d5) ];
    area "residential" (is "landuse" [ "residential" ]) [ fill ~min_zoom:10. ~z:10 (hex 0xe0dfdf) ];
    area "commercial" (is "landuse" [ "commercial"; "retail" ]) [ fill ~min_zoom:10. ~z:10 (hex 0xf2dad9) ];
    area "industrial"
      (is "landuse" [ "industrial"; "railway"; "construction"; "brownfield"; "quarry"; "garages" ])
      [ fill ~min_zoom:10. ~z:10 (hex 0xebdbe8) ];
    (* Boundaries are areas (relations) drawn by their rings only: never filled. *)
    area "admin_boundary"
      (all [ is "boundary" [ "administrative" ]; int_tag "admin_level" ~low:2 ~high:4 ])
      [ stroke ~pass:Outline ~z:91 (hex 0xa77ca9) (pixels 2.) ];
    area "admin_local"
      (all [ is "boundary" [ "administrative" ]; int_tag "admin_level" ~low:5 ~high:8 ])
      [ stroke ~pass:Outline ~min_zoom:12. ~z:90 (hex 0xc3a6c4) (pixels 1.) ];
    (* Lines. Vehicle roads in tunnels are drawn faded (a light casing and a pale
       inline), major and minor roads apart, under buildings (z 26 to 29); railways in
       tunnels muted; other tunnels (footways) are not drawn. *)
    line "tunnel_major"
      (all [ in_tunnel; is "highway" major_roads ])
      [
        stroke ~pass:Casing ~min_zoom:12. ~extra_px:2. ~z:26 (hex 0xc9b8ad) (metres 16. ~min_px:1.2);
        stroke ~min_zoom:12. ~z:28 (hex 0xf7ebe1) (metres 16. ~min_px:1.2);
      ];
    line "tunnel_minor"
      (all [ in_tunnel; is "highway" vehicle_roads ])
      [
        stroke ~pass:Casing ~min_zoom:14. ~extra_px:2. ~z:26 (hex 0xc6c3c0) (metres 8. ~min_px:0.8);
        stroke ~min_zoom:14. ~z:27 (hex 0xf6f5f3) (metres 8. ~min_px:0.8);
      ];
    line "tunnel_rail"
      (all [ in_tunnel; is "railway" rails ])
      [ stroke ~min_zoom:13. ~z:29 (hex 0xd2cfcc) (metres 2.5 ~min_px:0.8 ~max_px:5.) ];
    road "motorway" ~rank:7 ~values:(links [ "motorway" ]) ~m:20. ~min_px:1.6 ~arrows:false ~colour:(hex 0xe892a2)
      ~casing:(hex 0xdc2a67) ();
    road "trunk" ~rank:6 ~values:(links [ "trunk" ]) ~m:18. ~min_px:1.5 ~colour:(hex 0xf9b29c)
      ~casing:(hex 0xc84e2f) ();
    road "primary" ~rank:5 ~values:(links [ "primary" ]) ~m:16. ~min_px:1.4 ~min_zoom:7. ~colour:(hex 0xfcd6a4)
      ~casing:(hex 0xa06b00) ();
    road "secondary" ~rank:4 ~values:(links [ "secondary" ]) ~m:14. ~min_px:1.2 ~min_zoom:8.
      ~colour:(hex 0xf7fabf) ~casing:(hex 0x707d05) ();
    road "tertiary" ~rank:3 ~values:(links [ "tertiary" ]) ~m:12. ~min_px:1.0 ~min_zoom:10. ~colour:(hex 0xffffff)
      ~casing:(hex 0x8f8f8f) ();
    road "minor" ~rank:2 ~values:[ "residential"; "unclassified"; "living_street"; "road" ] ~m:9.
      ~min_px:0.8 ~casing_zoom:13. ~min_zoom:11. ~colour:(hex 0xffffff) ~casing:(hex 0xa8a8a8) ();
    road "pedestrian" ~rank:1 ~values:[ "pedestrian" ] ~m:6. ~min_px:0.8 ~casing_zoom:14.
      ~min_zoom:13. ~colour:(hex 0xdddde8) ~casing:(hex 0xa5a5a5) ();
    road "service" ~rank:0 ~values:[ "service" ] ~m:5. ~min_px:0.6 ~casing_zoom:14. ~min_zoom:13.
      ~colour:(hex 0xffffff) ~casing:(hex 0xb5b5b5) ();
    line "footway"
      (all [ is "highway" [ "footway"; "path"; "bridleway"; "corridor" ]; not_ in_tunnel ])
      [ stroke ~min_zoom:14. ~z:50 (hex 0xfa8072) (metres 1.5 ~min_px:0.8 ~max_px:4.) ];
    line "cycleway"
      (all [ is "highway" [ "cycleway" ]; not_ in_tunnel ])
      [ stroke ~min_zoom:13. ~z:51 (hex 0x3355ff) (metres 1.5 ~min_px:0.8 ~max_px:4.) ];
    line "track"
      (all [ is "highway" [ "track" ]; not_ in_tunnel ])
      [ stroke ~min_zoom:13. ~z:52 (hex 0x996600) (metres 2.5 ~min_px:0.8 ~max_px:5.) ];
    line "steps"
      (all [ is "highway" [ "steps" ]; not_ in_tunnel ])
      [ stroke ~min_zoom:15. ~z:53 (hex 0xe0604f) (metres 2. ~min_px:1.5 ~max_px:6.) ];
    line "rail"
      (all [ is "railway" rails; not_ in_tunnel ])
      [ stroke ~min_zoom:8. ~z:80 (hex 0x707070) (metres 2.5 ~min_px:1.2 ~max_px:5.) ];
    line "river"
      (is "waterway" [ "river"; "canal" ])
      [ stroke ~z:24 (hex 0xaad3df) (metres 12. ~min_px:1.2 ~max_px:40.) ];
    line "stream"
      (is "waterway" [ "stream"; "ditch"; "drain" ])
      [ stroke ~min_zoom:12. ~z:25 (hex 0xaad3df) (metres 2. ~min_px:0.7 ~max_px:6.) ];
    line "coastline" (is "natural" [ "coastline" ]) [ stroke ~z:95 (hex 0x4a7fae) (pixels 1.5) ];
    (* The sea pieces of geometry/sea (tagged natural=sea), under everything. *)
    area "sea" (is "natural" [ "sea" ]) [ fill ~z:5 (hex 0xaad3df) ];
  |]

let classes = Array.map snd class_defs
let preds = Array.map fst class_defs
let count = Array.length classes
let name i = classes.(i).name

let geometry_equal a b = match (a, b) with Area, Area | Line, Line -> true | _ -> false

let classify geometry tags =
  let rec go i =
    if i = count then -1
    else
      let c = classes.(i) in
      if geometry_equal c.geometry geometry && c.select tags then i else go (i + 1)
  in
  go 0

module C = Engine.Slice.String_list_codes

let assoc_code kc vc k0 v0 len kcode =
  let rec go j =
    if j = len then -1
    else if C.code kc (k0 + j) = kcode then C.code vc (v0 + j)
    else go (j + 1)
  in
  go 0

let mem_int (x : int) (a : int array) =
  let n = Array.length a in
  let rec go i =
    if i = n then false
    else if Array.unsafe_get a i = x then true
    else go (i + 1)
  in
  go 0

type compiled_pred =
  | C_false
  | C_true
  | C_fn of (C.codes -> C.codes -> int -> int -> int -> bool)

let rec compile_pred kc vc v_no = function
  | Is (key, values) ->
      let kcode = C.find_code kc key in
      if kcode < 0 then C_false
      else
        let vcodes =
          List.filter_map (fun s -> let c = C.find_code vc s in if c >= 0 then Some c else None) values
          |> Array.of_list
        in
        let nv = Array.length vcodes in
        if nv = 0 then C_false
        else if nv = 1 then
          let want = vcodes.(0) in
          C_fn (fun kc vc k0 v0 len -> assoc_code kc vc k0 v0 len kcode = want)
        else
          C_fn
            (fun kc vc k0 v0 len ->
              let v = assoc_code kc vc k0 v0 len kcode in
              v >= 0 && mem_int v vcodes)
  | Has key ->
      let kcode = C.find_code kc key in
      if kcode < 0 then C_false
      else
        C_fn
          (fun kc vc k0 v0 len ->
            let v = assoc_code kc vc k0 v0 len kcode in
            v >= 0 && v <> v_no)
  | Int_tag (key, low, high) ->
      let kcode = C.find_code kc key in
      if kcode < 0 then C_false
      else
        C_fn
          (fun kc vc k0 v0 len ->
            let v = assoc_code kc vc k0 v0 len kcode in
            if v < 0 then false
            else
              match int_of_string_opt (C.get_string vc v) with
              | Some n -> low <= n && n <= high
              | None -> false)
  | Not p -> (
      match compile_pred kc vc v_no p with
      | C_false -> C_true
      | C_true -> C_false
      | C_fn f -> C_fn (fun kc vc k0 v0 len -> not (f kc vc k0 v0 len)))
  | Any ps ->
      let rec go acc = function
        | [] -> (
            match List.rev acc with
            | [] -> C_false
            | [ f ] -> C_fn f
            | fs ->
                let arr = Array.of_list fs in
                let n = Array.length arr in
                C_fn
                  (fun kc vc k0 v0 len ->
                    let rec check i =
                      if i = n then false
                      else if (Array.unsafe_get arr i) kc vc k0 v0 len then true
                      else check (i + 1)
                    in
                    check 0))
        | p :: rest -> (
            match compile_pred kc vc v_no p with
            | C_true -> C_true
            | C_false -> go acc rest
            | C_fn f -> go (f :: acc) rest)
      in
      go [] ps
  | All ps ->
      let rec go acc = function
        | [] -> (
            match List.rev acc with
            | [] -> C_true
            | [ f ] -> C_fn f
            | fs ->
                let arr = Array.of_list fs in
                let n = Array.length arr in
                C_fn
                  (fun kc vc k0 v0 len ->
                    let rec check i =
                      if i = n then true
                      else if (Array.unsafe_get arr i) kc vc k0 v0 len then check (i + 1)
                      else false
                    in
                    check 0))
        | p :: rest -> (
            match compile_pred kc vc v_no p with
            | C_false -> C_false
            | C_true -> go acc rest
            | C_fn f -> go (f :: acc) rest)
      in
      go [] ps

type compiled_table = {
  kc_ref : C.codes;
  k_size : int;
  vc_ref : C.codes;
  v_size : int;
  rules : (int * (C.codes -> C.codes -> int -> int -> int -> bool)) array;
}

let area_cache : compiled_table option Domain.DLS.key = Domain.DLS.new_key (fun () -> None)
let line_cache : compiled_table option Domain.DLS.key = Domain.DLS.new_key (fun () -> None)

let build_compiled geometry kc vc =
  let v_no = C.find_code vc "no" in
  let acc = ref [] in
  for i = 0 to count - 1 do
    if geometry_equal classes.(i).geometry geometry then
      match compile_pred kc vc v_no preds.(i) with
      | C_false -> ()
      | C_true -> acc := (i, fun _ _ _ _ _ -> true) :: !acc
      | C_fn f -> acc := (i, f) :: !acc
  done;
  {
    kc_ref = kc;
    k_size = C.dict_size kc;
    vc_ref = vc;
    v_size = C.dict_size vc;
    rules = Array.of_list (List.rev !acc);
  }

let compile_classifier geometry ~keys:kc ~values:vc =
  let cache = match geometry with Area -> area_cache | Line -> line_cache in
  let tbl =
    match Domain.DLS.get cache with
    | Some t
      when C.same_dict t.kc_ref kc && t.k_size = C.dict_size kc
           && C.same_dict t.vc_ref vc && t.v_size = C.dict_size vc ->
        t
    | _ ->
        let t = build_compiled geometry kc vc in
        Domain.DLS.set cache (Some t);
        t
  in
  let rules = tbl.rules in
  let n = Array.length rules in
  fun row ->
    let k0 = C.row_start kc row and k1 = C.row_end kc row in
    let v0 = C.row_start vc row in
    let len = k1 - k0 in
    let rec go i =
      if i = n then -1
      else
        let cls, f = Array.unsafe_get rules i in
        if f kc vc k0 v0 len then cls else go (i + 1)
    in
    go 0

let has_fill i = List.exists (fun l -> match l.pass with Fill -> true | _ -> false) classes.(i).layers
let has_stroke i = List.exists (fun l -> match l.pass with Fill -> false | _ -> true) classes.(i).layers
let background = hex 0xf2efe9
