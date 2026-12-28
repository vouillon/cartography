open Map_format

type kind = Place | Area | Road | Waterway

type t = {
  style : Map_labels.style;
  kind : kind;
  min_zoom : float;
  floor_zoom : float;
  max_zoom : float;
  base : int;
}

let hex ?(a = 1.) c =
  let f k = float ((c lsr k) land 0xff) /. 255. in
  { Map_pack.r = f 16; g = f 8; b = f 0; a }

let white = hex ~a:0.9 0xffffff

let label ?(bold = false) ?(italic = false) ?(halo = white) ?(halo_px = 1.5)
    ?(repeat_px = 0.) ?(max_angle = 45.) ?(padding_px = 2.) ?(uppercase = false)
    ?(tracking_px = 0.) ?(wrap_chars = 0) ?(offset_px = 0.) ?shield
    ?(max_zoom = infinity) ?floor ~kind ~size ~min_zoom ~base name colour =
  let placement : Map_labels.placement =
    match kind with Road | Waterway -> Line | Place | Area -> Point
  in
  {
    style =
      {
        name;
        placement;
        size_px = size;
        bold;
        italic;
        colour;
        halo;
        halo_px;
        repeat_px;
        max_angle;
        padding_px;
        uppercase;
        tracking_px;
        wrap_chars;
        offset_px;
        shield;
      };
    kind;
    min_zoom;
    floor_zoom = Option.value floor ~default:min_zoom;
    max_zoom;
    base;
  }

let shield ~fill ~border ?(border_px = 1.) ?(pad_x = 4.) ?(pad_y = 1.5)
    ?(radius_px = 3.) () : Map_labels.shield =
  { fill; border; border_px; pad_x; pad_y; radius_px }

let road_shield ?(size = 10.) ?(repeat_px = 360.) ~min_zoom ~base ~text_colour
    ~fill ~border name =
  label name text_colour ~kind:Road ~bold:true ~size ~halo_px:0. ~repeat_px
    ~padding_px:3. ~min_zoom ~base ~shield:(shield ~fill ~border ())

let route_sign ~min_zoom ?max_zoom ~base name =
  label name (hex 0x1a1a1a) ~kind:Road ~bold:true ~size:9. ~halo_px:0.
    ~repeat_px:260. ~padding_px:4. ~min_zoom ?max_zoom ~base
    ~shield:
      (shield ~fill:(hex 0xffffff) ~border:(hex 0x555555) ~pad_x:0. ~pad_y:2.2
         ())

(* Colours: places dark grey (countries and states purple, as the boundaries), water
   blue, parks green, landforms brown, roads dark grey, after OSM Carto. Repeat
   distances: places of the same name (a node and a duplicate) 200 px apart; roads
   every 300 px along a road, rivers every 500. *)
let place = label ~kind:Place ~repeat_px:200.
let area = label ~kind:Area ~repeat_px:200. ~wrap_chars:14
let road ?(size = 11.) = label ~kind:Road ~size ~repeat_px:300. ~halo_px:2.
let dark = hex 0x222222
let pure_white = hex 0xffffff
let water_blue = hex 0x1f5f8b
let landform_brown = hex 0x6f4a1f

let classes =
  [|
    place "country" (hex 0x6d3e6d) ~size:15. ~bold:true ~uppercase:true
      ~tracking_px:2.5 ~min_zoom:3. ~max_zoom:9. ~base:950_000;
    place "ocean" water_blue ~size:14. ~italic:true ~uppercase:true
      ~tracking_px:2.5 ~min_zoom:2. ~max_zoom:7. ~base:920_000;
    place "state" (hex 0x6d3e6d) ~size:13. ~uppercase:true ~tracking_px:2.0
      ~min_zoom:5. ~max_zoom:10. ~base:780_000;
    place "sea" water_blue ~size:13. ~italic:true ~uppercase:true
      ~tracking_px:1.8 ~min_zoom:4. ~max_zoom:10. ~base:830_000;
    place "city" dark ~size:15. ~bold:true ~floor:4. ~min_zoom:6. ~max_zoom:15.
      ~base:850_000;
    place "town" dark ~size:13. ~bold:true ~floor:7. ~min_zoom:9. ~max_zoom:16.
      ~base:700_000;
    place "village" (hex 0x333333) ~size:12. ~wrap_chars:14 ~floor:9.
      ~min_zoom:12. ~max_zoom:18. ~base:500_000;
    place "mountain_range" landform_brown ~size:13. ~italic:true ~uppercase:true
      ~tracking_px:1.5 ~wrap_chars:14 ~floor:7. ~min_zoom:8. ~max_zoom:13.
      ~base:480_000;
    place "suburb" (hex 0x555555) ~size:12. ~wrap_chars:14 ~floor:10.
      ~min_zoom:12. ~max_zoom:17. ~base:450_000;
    place "island" (hex 0x333333) ~size:12. ~italic:true ~wrap_chars:14
      ~floor:9. ~min_zoom:10. ~base:400_000;
    place "bay" water_blue ~size:11.5 ~italic:true ~wrap_chars:14 ~floor:9.
      ~min_zoom:11. ~base:380_000;
    place "hamlet" (hex 0x444444) ~size:11. ~wrap_chars:14 ~floor:12.
      ~min_zoom:14. ~base:300_000;
    place "landform" landform_brown ~size:11. ~italic:true ~wrap_chars:14
      ~floor:11. ~min_zoom:13. ~base:280_000;
    place "neighbourhood" (hex 0x666666) ~size:11. ~wrap_chars:14 ~floor:13.
      ~min_zoom:15. ~base:250_000;
    place "square" (hex 0x444444) ~size:11. ~wrap_chars:14 ~min_zoom:16.
      ~base:240_000;
    place "locality" (hex 0x666666) ~size:11. ~italic:true ~wrap_chars:14
      ~floor:13. ~min_zoom:15. ~base:200_000;
    place "continent" (hex 0x6d3e6d) ~size:16. ~bold:true ~uppercase:true
      ~tracking_px:3.0 ~min_zoom:0. ~max_zoom:4. ~base:980_000;
    place "motorway_junction" dark ~size:10. ~bold:true ~halo_px:0.
      ~padding_px:2.5 ~min_zoom:13. ~base:420_000
      ~shield:
        (shield ~fill:pure_white ~border:(hex 0x555555) ~border_px:1.2
           ~pad_x:3.5 ~pad_y:1.2 ~radius_px:2.5 ());
    label "housenumber" (hex 0x666666) ~kind:Place ~size:9.5 ~repeat_px:0.
      ~min_zoom:17. ~base:100_000;
    road "road_major" (hex 0x333333) ~min_zoom:10. ~base:600_000;
    road "road_primary" (hex 0x333333) ~min_zoom:12. ~base:590_000;
    road "road_secondary" (hex 0x333333) ~min_zoom:13. ~base:580_000;
    road "road_tertiary" (hex 0x333333) ~min_zoom:14. ~base:570_000;
    road "road_minor" (hex 0x333333) ~size:10.5 ~min_zoom:15. ~base:560_000;
    road "road_track" (hex 0x444444) ~size:10.5 ~offset_px:9.5 ~max_angle:30.
      ~min_zoom:15. ~base:555_000;
    road "road_path" (hex 0x444444) ~size:10. ~offset_px:9. ~max_angle:30.
      ~min_zoom:16. ~base:550_000;
    label "river" water_blue ~kind:Waterway ~size:12. ~italic:true
      ~repeat_px:500. ~min_zoom:10. ~base:520_000;
    label "stream" water_blue ~kind:Waterway ~size:10. ~italic:true
      ~offset_px:8.5 ~max_angle:30. ~repeat_px:400. ~min_zoom:15. ~base:510_000;
    area "water" water_blue ~size:12. ~italic:true ~min_zoom:8. ~base:350_000;
    area "protected_area" (hex 0x2f6b2f) ~size:11.5 ~italic:true ~min_zoom:9.
      ~base:340_000;
    area "glacier" water_blue ~size:11.5 ~italic:true ~min_zoom:10.
      ~base:330_000;
    area "park" (hex 0x2f6b2f) ~size:11. ~italic:true ~min_zoom:10.
      ~base:320_000;
    area "pedestrian_area" (hex 0x444444) ~size:11. ~min_zoom:15. ~base:310_000;
    area "beach" landform_brown ~size:11. ~italic:true ~min_zoom:12.
      ~base:290_000;
    area "pier" (hex 0x555555) ~size:10.5 ~min_zoom:15. ~base:270_000;
    area "landuse" (hex 0x666666) ~size:10.5 ~italic:true ~min_zoom:14.
      ~base:260_000;
    area "building" (hex 0x555555) ~size:10. ~min_zoom:17. ~base:180_000;
    road_shield "ref_motorway" ~size:10.5 ~repeat_px:350. ~min_zoom:8.
      ~base:620_000 ~text_colour:pure_white ~fill:(hex 0x2c6bb2)
      ~border:pure_white;
    road_shield "ref_trunk" ~size:10.5 ~repeat_px:350. ~min_zoom:9.
      ~base:615_000 ~text_colour:pure_white ~fill:(hex 0x3b8c4c)
      ~border:pure_white;
    road_shield "ref_primary" ~size:10. ~repeat_px:380. ~min_zoom:11.
      ~base:610_000 ~text_colour:pure_white ~fill:(hex 0xd97d2b)
      ~border:pure_white;
    road_shield "ref_secondary" ~size:10. ~repeat_px:400. ~min_zoom:12.
      ~base:605_000 ~text_colour:dark ~fill:(hex 0xf2d06b)
      ~border:(hex 0x9a7e2c);
    (* The signs of marked routes (Route_sign draws them; these colours are only for a
       client that does not know them). From zoom 14 all those of a way, from 11 those
       of the routes that are not local, from 10 those of the international and national
       ones (in a class of the same name, for the clients that know the others); after the names of the roads, which
       would else be gone from the streets of a town. *)
    route_sign Route_sign.cycling_major ~min_zoom:10. ~max_zoom:11.
      ~base:602_000;
    route_sign Route_sign.hiking_major ~min_zoom:10. ~max_zoom:11. ~base:601_000;
    route_sign Route_sign.cycling_major ~min_zoom:11. ~max_zoom:14.
      ~base:602_000;
    route_sign Route_sign.hiking_major ~min_zoom:11. ~max_zoom:14. ~base:601_000;
    route_sign Route_sign.cycling ~min_zoom:14. ~base:546_000;
    route_sign Route_sign.hiking ~min_zoom:14. ~base:545_000;
  |]

let count = Array.length classes

let index name =
  let rec go i =
    if i = count then raise Not_found
    else if String.equal classes.(i).style.name name then i
    else go (i + 1)
  in
  go 0

let route_signs =
  let at name min_zoom =
    Option.get
      (Array.find_index
         (fun c -> String.equal c.style.name name && c.min_zoom =. min_zoom)
         classes)
  in
  Route_sign.
    [
      (at cycling_major 10., true, 1);
      (at hiking_major 10., false, 1);
      (at cycling_major 11., true, 2);
      (at hiking_major 11., false, 2);
      (at cycling 14., true, 3);
      (at hiking 14., false, 3);
    ]

let styles () = Array.map (fun c -> c.style) classes

let rec assoc_str (key : string) = function
  | [] -> None
  | (k, v) :: rest -> if String.equal k key then Some v else assoc_str key rest

let place_class tags =
  match assoc_str "place" tags with
  | Some
      (( "continent" | "country" | "state" | "city" | "town" | "village"
       | "suburb" | "island" | "hamlet" | "neighbourhood" | "locality" | "ocean"
       | "sea" | "square" ) as p) ->
      Some (index p)
  | Some ("quarter" | "borough") -> Some (index "suburb")
  (* Not "region": mostly historical or natural ones (Gascogne), of any size. *)
  | Some "province" -> Some (index "state")
  | Some ("isolated_dwelling" | "farm") -> Some (index "hamlet")
  | Some "islet" -> Some (index "island")
  | _ -> (
      match assoc_str "natural" tags with
      | Some ("bay" | "strait") -> Some (index "bay")
      | Some "mountain_range" -> Some (index "mountain_range")
      | Some ("valley" | "ridge" | "cape" | "peninsula") ->
          Some (index "landform")
      | _ -> None)

let area_class cls =
  match Style.name cls with
  | "water" | "water_intermittent" | "salt_pond" -> Some (index "water")
  | "glacier" -> Some (index "glacier")
  | "protected_area" -> Some (index "protected_area")
  | "park" | "wood" | "wood_conifer" | "wood_mixed" | "scrub" | "grass"
  | "heath" | "cemetery" | "allotments" ->
      Some (index "park")
  | "pedestrian_area" -> Some (index "pedestrian_area")
  | "sand" -> Some (index "beach")
  | "pier" -> Some (index "pier")
  | "commercial" | "industrial" | "farmland" | "farmyard" | "landfill"
  | "aquaculture" | "rock" | "orchard" | "vineyard" | "quarry" | "brownfield"
  | "scree" | "shingle" ->
      Some (index "landuse")
  | "building" | "building_major" | "building_light" -> Some (index "building")
  | _ -> None

(* A road with cycle lanes (a class of its own, Style) is labelled as the road. *)
let line_class cls =
  match Style.road_of_lanes (Style.name cls) with
  | "motorway" | "motorway_link" | "trunk" | "trunk_link" ->
      Some (index "road_major")
  | "primary" | "primary_link" -> Some (index "road_primary")
  | "secondary" | "secondary_link" -> Some (index "road_secondary")
  | "tertiary" | "tertiary_link" -> Some (index "road_tertiary")
  | "minor" | "minor_unpaved" | "minor_private" | "living_street"
  | "cyclestreet" ->
      Some (index "road_minor")
  | "raceway" | "track" | "track_paved" | "track_private" | "cycleway"
  | "cycle_path" | "ford" | "tunnel_track" | "tunnel_cycleway" ->
      Some (index "road_track")
  | "pedestrian" | "footway" | "alpine_path" | "steps" | "path_private"
  | "steps_private" | "service" | "service_private" | "tunnel_footway" ->
      Some (index "road_path")
  (* Pavements ("sidewalk") are drawn from zoom 18 only, beside a street carrying the
     name: no label. *)
  | "river" | "river_intermittent" -> Some (index "river")
  (* An underground river or canal: named late, as a stream. *)
  | "stream" | "stream_intermittent" | "tunnel_water" -> Some (index "stream")
  | _ -> None

let line_label_of_style =
  Array.init Style.count (fun c ->
      match line_class c with Some l -> l | None -> -1)

(* Roads in tunnels (the {!Style} classes "tunnel_major" and "tunnel_minor", one for
   several kinds of roads) get the label class of the same road outside a tunnel, by
   their [highway] value alone. *)
let style_index name =
  let rec go i =
    if i = Style.count then -1
    else if String.equal (Style.name i) name then i
    else go (i + 1)
  in
  go 0

let tunnel_major_sc = style_index "tunnel_major"
let tunnel_minor_sc = style_index "tunnel_minor"
let is_tunnel_road sc = sc >= 0 && (sc = tunnel_major_sc || sc = tunnel_minor_sc)

(* The label class of each [highway] value of the line classes, outside a tunnel. *)
let highway_classes =
  Style.line_values "highway"
  |> List.filter_map (fun v ->
      let sc = Style.classify Line [ ("highway", v) ] in
      if sc < 0 || is_tunnel_road sc then None
      else Option.map (fun lc -> (v, lc)) (line_class sc))

let line_label_class tags =
  let sc = Style.classify Line tags in
  if sc < 0 then None
  else if is_tunnel_road sc then
    Option.bind (assoc_str "highway" tags) (fun v ->
        assoc_str v highway_classes)
  else line_class sc

let clean s =
  let s = String.trim s in
  if String.equal s "" || not (String.is_valid_utf_8 s) then None else Some s

let first_ref s = match String.split_on_char ';' s with r :: _ -> r | [] -> s
let city_idx = index "city"
let road_major_idx = index "road_major"
let road_primary_idx = index "road_primary"
let road_secondary_idx = index "road_secondary"
let road_tertiary_idx = index "road_tertiary"

let has_ref_fallback cls =
  cls = road_primary_idx || cls = road_secondary_idx || cls = road_tertiary_idx

let motorway_junction_idx = index "motorway_junction"
let housenumber_idx = index "housenumber"

let text ?lang ~cls tags =
  let get k = Option.bind (assoc_str k tags) clean in
  let name () =
    let primary =
      match lang with Some l -> get ("name:" ^ l) | None -> None
    in
    match primary with
    | Some _ as s -> s
    | None -> (
        match get "name" with Some _ as s -> s | None -> get "int_name")
  in
  let ref_ () = Option.bind (Option.map first_ref (get "ref")) clean in
  if cls = housenumber_idx then get "addr:housenumber"
  else if cls = motorway_junction_idx then
    match ref_ () with Some r -> Some r | None -> name ()
  else if cls = road_major_idx then
    let is_mw =
      match assoc_str "highway" tags with
      | Some ("motorway" | "motorway_link") -> true
      | _ -> false
    in
    if is_mw then match ref_ () with Some r -> Some r | None -> name ()
    else match name () with Some n -> Some n | None -> ref_ ()
  else if has_ref_fallback cls then
    match name () with Some n -> Some n | None -> ref_ ()
  else name ()

module C = Engine.Slice.String_list_codes

type text_codes = {
  k_dict : C.dict_key;
  k_size : int;
  v_dict : C.dict_key;
  v_size : int;
  lang : string option;
  k_name : int;
  k_name_lang : int;
  k_int_name : int;
  k_housenumber : int;
  k_ref : int;
  k_highway : int;
  v_motorway : int;
  v_motorway_link : int;
}

let text_cache : text_codes option Domain.DLS.key =
  Domain.DLS.new_key (fun () -> None)

let assoc_code kc vc k0 v0 len kcode =
  if kcode < 0 then -1
  else
    let rec go j =
      if j = len then -1
      else if C.code kc (k0 + j) = kcode then C.code vc (v0 + j)
      else go (j + 1)
    in
    go 0

let compile_text ~lang ~keys:kc ~values:vc =
  let d =
    match Domain.DLS.get text_cache with
    | Some d
      when C.same_dict_key d.k_dict kc
           && d.k_size = C.dict_size kc
           && C.same_dict_key d.v_dict vc
           && d.v_size = C.dict_size vc
           && Option.equal String.equal d.lang lang ->
        d
    | _ ->
        let d =
          {
            k_dict = C.dict_key kc;
            k_size = C.dict_size kc;
            v_dict = C.dict_key vc;
            v_size = C.dict_size vc;
            lang;
            k_name = C.find_code kc "name";
            k_name_lang =
              (match lang with
              | Some l -> C.find_code kc ("name:" ^ l)
              | None -> -1);
            k_int_name = C.find_code kc "int_name";
            k_housenumber = C.find_code kc "addr:housenumber";
            k_ref = C.find_code kc "ref";
            k_highway = C.find_code kc "highway";
            v_motorway = C.find_code vc "motorway";
            v_motorway_link = C.find_code vc "motorway_link";
          }
        in
        Domain.DLS.set text_cache (Some d);
        d
  in
  fun ~cls row ->
    let k0 = C.row_start kc row and k1 = C.row_end kc row in
    let v0 = C.row_start vc row in
    let len = k1 - k0 in
    let get kcode =
      let v = assoc_code kc vc k0 v0 len kcode in
      if v < 0 then None else clean (C.get_string vc v)
    in
    let name () =
      match get d.k_name_lang with
      | Some _ as s -> s
      | None -> (
          match get d.k_name with Some _ as s -> s | None -> get d.k_int_name)
    in
    let ref_ () =
      match get d.k_ref with None -> None | Some s -> clean (first_ref s)
    in
    if cls = housenumber_idx then get d.k_housenumber
    else if cls = motorway_junction_idx then
      match ref_ () with Some r -> Some r | None -> name ()
    else if cls = road_major_idx then
      let hv = assoc_code kc vc k0 v0 len d.k_highway in
      let is_mw = hv >= 0 && (hv = d.v_motorway || hv = d.v_motorway_link) in
      if is_mw then match ref_ () with Some r -> Some r | None -> name ()
      else match name () with Some n -> Some n | None -> ref_ ()
    else if has_ref_fallback cls then
      match name () with Some n -> Some n | None -> ref_ ()
    else name ()

type line_codes = {
  lk_dict : C.dict_key;
  lk_size : int;
  lv_dict : C.dict_key;
  lv_size : int;
  lk_highway : int;
  (* The codes of the values of [highway_classes] present, and their classes. *)
  hw_codes : int array;
  hw_classes : int array;
}

let line_cache : line_codes option Domain.DLS.key =
  Domain.DLS.new_key (fun () -> None)

let compile_line_class ~keys:kc ~values:vc =
  let d =
    match Domain.DLS.get line_cache with
    | Some d
      when C.same_dict_key d.lk_dict kc
           && d.lk_size = C.dict_size kc
           && C.same_dict_key d.lv_dict vc
           && d.lv_size = C.dict_size vc ->
        d
    | _ ->
        let present =
          List.filter_map
            (fun (v, lc) ->
              let code = C.find_code vc v in
              if code < 0 then None else Some (code, lc))
            highway_classes
        in
        let d =
          {
            lk_dict = C.dict_key kc;
            lk_size = C.dict_size kc;
            lv_dict = C.dict_key vc;
            lv_size = C.dict_size vc;
            lk_highway = C.find_code kc "highway";
            hw_codes = Array.of_list (List.map fst present);
            hw_classes = Array.of_list (List.map snd present);
          }
        in
        Domain.DLS.set line_cache (Some d);
        d
  in
  let hw_codes = d.hw_codes and hw_classes = d.hw_classes in
  let n = Array.length hw_codes in
  fun sc row ->
    if sc < 0 || sc >= Style.count then -1
    else if is_tunnel_road sc then
      let k0 = C.row_start kc row and k1 = C.row_end kc row in
      let hv =
        assoc_code kc vc k0 (C.row_start vc row) (k1 - k0) d.lk_highway
      in
      if hv < 0 then -1
      else
        let rec find i =
          if i = n then -1
          else if Array.unsafe_get hw_codes i = hv then
            Array.unsafe_get hw_classes i
          else find (i + 1)
        in
        find 0
    else Array.unsafe_get line_label_of_style sc

let ref_motorway_idx = index "ref_motorway"
let ref_trunk_idx = index "ref_trunk"
let ref_primary_idx = index "ref_primary"
let ref_secondary_idx = index "ref_secondary"

let utf8_length s =
  let n = ref 0 in
  String.iter (fun ch -> if Char.code ch land 0xc0 <> 0x80 then incr n) s;
  !n

let max_shield_chars = 12

let shield_class_of_style sc =
  if sc < 0 || sc >= Style.count then -1
  else
    match Style.road_of_lanes (Style.name sc) with
    | "motorway" -> ref_motorway_idx
    | "trunk" -> ref_trunk_idx
    | "primary" -> ref_primary_idx
    | "secondary" -> ref_secondary_idx
    | _ -> -1

let shield_class_of_highway = function
  | "motorway" | "motorway_link" -> ref_motorway_idx
  | "trunk" | "trunk_link" -> ref_trunk_idx
  | "primary" | "primary_link" -> ref_primary_idx
  | "secondary" | "secondary_link" -> ref_secondary_idx
  | _ -> -1

let shield_label_of_style = Array.init Style.count shield_class_of_style

let shield_class tags =
  let sc = Style.classify Line tags in
  if sc < 0 then None
  else
    let c =
      if is_tunnel_road sc then
        match assoc_str "highway" tags with
        | Some v -> shield_class_of_highway v
        | None -> -1
      else shield_label_of_style.(sc)
    in
    if c >= 0 then Some c else None

let shield_text_of_raw s =
  match clean (first_ref s) with
  | Some r when utf8_length r <= max_shield_chars -> Some r
  | _ -> None

let shield_text tags = Option.bind (assoc_str "ref" tags) shield_text_of_raw

let compile_name ~lang ~keys:kc ~values:vc =
  let k_name = C.find_code kc "name" in
  let k_name_lang =
    match lang with Some l -> C.find_code kc ("name:" ^ l) | None -> -1
  in
  let k_int_name = C.find_code kc "int_name" in
  fun row ->
    let k0 = C.row_start kc row and k1 = C.row_end kc row in
    let v0 = C.row_start vc row in
    let len = k1 - k0 in
    let get kcode =
      let v = assoc_code kc vc k0 v0 len kcode in
      if v < 0 then None else clean (C.get_string vc v)
    in
    match get k_name_lang with
    | Some _ as s -> s
    | None -> (
        match get k_name with Some _ as s -> s | None -> get k_int_name)

let compile_shield ~keys:kc ~values:vc =
  let k_ref = C.find_code kc "ref" in
  let k_hw = C.find_code kc "highway" in
  let hw_pairs =
    List.filter_map
      (fun (v, cls) ->
        let code = C.find_code vc v in
        if code < 0 then None else Some (code, cls))
      [
        ("motorway", ref_motorway_idx);
        ("motorway_link", ref_motorway_idx);
        ("trunk", ref_trunk_idx);
        ("trunk_link", ref_trunk_idx);
        ("primary", ref_primary_idx);
        ("primary_link", ref_primary_idx);
        ("secondary", ref_secondary_idx);
        ("secondary_link", ref_secondary_idx);
      ]
  in
  let hw_codes = Array.of_list (List.map fst hw_pairs)
  and hw_classes = Array.of_list (List.map snd hw_pairs) in
  let nhw = Array.length hw_codes in
  fun sc row ->
    if k_ref < 0 || sc < 0 || sc >= Style.count then None
    else
      let k0 = C.row_start kc row and k1 = C.row_end kc row in
      let v0 = C.row_start vc row in
      let len = k1 - k0 in
      let scls =
        if is_tunnel_road sc then
          let hv = assoc_code kc vc k0 v0 len k_hw in
          if hv < 0 then -1
          else
            let rec find i =
              if i = nhw then -1
              else if Array.unsafe_get hw_codes i = hv then
                Array.unsafe_get hw_classes i
              else find (i + 1)
            in
            find 0
        else Array.unsafe_get shield_label_of_style sc
      in
      if scls < 0 then None
      else
        let rv = assoc_code kc vc k0 v0 len k_ref in
        if rv < 0 then None
        else
          match shield_text_of_raw (C.get_string vc rv) with
          | None -> None
          | Some r -> Some (scls, r)

let is_capital tags =
  match assoc_str "capital" tags with Some ("yes" | "2") -> true | _ -> false

let place_priority ~cls tags =
  let pop =
    match
      Option.bind (assoc_str "population" tags) (fun s ->
          int_of_string_opt (String.trim s))
    with
    | Some p when p > 0 -> p
    | _ -> 0
  in
  let term = int_of_float (Float.log10 (float pop +. 1.) *. 5000.) in
  let capital = if is_capital tags then 50_000 else 0 in
  classes.(cls).base + min 99_999 (term + capital)

let place_min_zoom ~cls tags =
  let c = classes.(cls) in
  if cls = city_idx && is_capital tags then 4. else c.min_zoom

let place_floor_zoom ~cls tags =
  let c = classes.(cls) in
  if cls = city_idx && is_capital tags then 3. else c.floor_zoom

(* Mercator metres per pixel at zoom 0. *)
let pixel0 = 2. *. Float.pi *. Mercator.radius /. 256.

let area_min_zoom ~cls ~area_m2 =
  let z =
    0.5 *. Float.log2 (6400. *. pixel0 *. pixel0 /. Float.max area_m2 1e-9)
  in
  Float.max classes.(cls).min_zoom (Float.round (z *. 10.) /. 10.)

let size_priority ~cls size =
  classes.(cls).base
  + max 0 (min 99_999 (int_of_float (Float.log2 (Float.max 1. size) *. 2000.)))
