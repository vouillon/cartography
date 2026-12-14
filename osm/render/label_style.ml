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
    ?(repeat_px = 0.) ?(max_angle = 45.) ?(padding_px = 2.)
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
      };
    kind;
    min_zoom;
    floor_zoom = Option.value floor ~default:min_zoom;
    max_zoom;
    base;
  }

(* Colours: places dark grey (countries and states purple, as the boundaries), water
   blue, parks green, roads dark grey, after OSM Carto. Repeat distances: places of the
   same name (a node and a duplicate) 200 px apart; roads every 300 px along a road, rivers
   every 500. *)
let place = label ~kind:Place ~repeat_px:200.
let road ?(size = 11.) = label ~kind:Road ~size ~repeat_px:300. ~halo_px:2.
let dark = hex 0x222222

let classes =
  [|
    place "country" (hex 0x6d3e6d) ~size:15. ~bold:true ~min_zoom:3.
      ~max_zoom:9. ~base:950_000;
    place "state" (hex 0x6d3e6d) ~size:13. ~min_zoom:5. ~max_zoom:10.
      ~base:900_000;
    place "city" dark ~size:15. ~bold:true ~floor:4. ~min_zoom:6. ~max_zoom:15.
      ~base:800_000;
    place "town" dark ~size:13. ~bold:true ~floor:7. ~min_zoom:9. ~max_zoom:16.
      ~base:700_000;
    place "village" (hex 0x333333) ~size:12. ~floor:9. ~min_zoom:12.
      ~max_zoom:18. ~base:500_000;
    place "suburb" (hex 0x555555) ~size:12. ~floor:10. ~min_zoom:12.
      ~max_zoom:17. ~base:450_000;
    place "island" (hex 0x333333) ~size:12. ~italic:true ~floor:9. ~min_zoom:10.
      ~base:400_000;
    place "hamlet" (hex 0x444444) ~size:11. ~floor:12. ~min_zoom:14.
      ~base:300_000;
    place "neighbourhood" (hex 0x666666) ~size:11. ~floor:13. ~min_zoom:15.
      ~base:250_000;
    place "locality" (hex 0x666666) ~size:11. ~italic:true ~floor:13.
      ~min_zoom:15. ~base:200_000;
    road "road_major" (hex 0x333333) ~min_zoom:10. ~base:600_000;
    road "road_primary" (hex 0x333333) ~min_zoom:12. ~base:590_000;
    road "road_secondary" (hex 0x333333) ~min_zoom:13. ~base:580_000;
    road "road_tertiary" (hex 0x333333) ~min_zoom:14. ~base:570_000;
    road "road_minor" (hex 0x333333) ~size:10.5 ~min_zoom:15. ~base:560_000;
    road "road_path" (hex 0x444444) ~size:10. ~min_zoom:16. ~base:550_000;
    label "river" (hex 0x1f5f8b) ~kind:Waterway ~size:12. ~italic:true
      ~repeat_px:500. ~min_zoom:9. ~base:520_000;
    label "stream" (hex 0x1f5f8b) ~kind:Waterway ~size:10. ~italic:true
      ~repeat_px:400. ~min_zoom:15. ~base:510_000;
    label "water" (hex 0x1f5f8b) ~kind:Area ~size:12. ~italic:true
      ~repeat_px:200. ~min_zoom:8. ~base:350_000;
    label "park" (hex 0x2f6b2f) ~kind:Area ~size:11. ~italic:true
      ~repeat_px:200. ~min_zoom:10. ~base:320_000;
  |]

let count = Array.length classes

let index name =
  let rec go i =
    if i = count then raise Not_found
    else if String.equal classes.(i).style.name name then i
    else go (i + 1)
  in
  go 0

let styles () = Array.map (fun c -> c.style) classes

let rec assoc_str (key : string) = function
  | [] -> None
  | (k, v) :: rest -> if String.equal k key then Some v else assoc_str key rest

let place_class tags =
  match assoc_str "place" tags with
  | Some
      (( "country" | "state" | "city" | "town" | "village" | "suburb" | "island"
       | "hamlet" | "neighbourhood" | "locality" ) as p) ->
      Some (index p)
  | Some ("quarter" | "borough") -> Some (index "suburb")
  | Some ("province" | "region") -> Some (index "state")
  | Some "isolated_dwelling" -> Some (index "hamlet")
  | Some "islet" -> Some (index "island")
  | _ -> None

let area_class cls =
  match Style.name cls with
  | "water" -> Some (index "water")
  | "park" | "wood" -> Some (index "park")
  | _ -> None

let line_class cls =
  match Style.name cls with
  | "motorway" | "trunk" -> Some (index "road_major")
  | "primary" -> Some (index "road_primary")
  | "secondary" -> Some (index "road_secondary")
  | "tertiary" -> Some (index "road_tertiary")
  | "minor" -> Some (index "road_minor")
  | "pedestrian" -> Some (index "road_path")
  | "river" -> Some (index "river")
  | "stream" -> Some (index "stream")
  | _ -> None

let clean s =
  let s = String.trim s in
  if String.equal s "" || not (String.is_valid_utf_8 s) then None else Some s

let first_ref s = match String.split_on_char ';' s with r :: _ -> r | [] -> s
let road_major_idx = index "road_major"

let text ~cls tags =
  let get k = Option.bind (assoc_str k tags) clean in
  let ref_ () = Option.bind (Option.map first_ref (get "ref")) clean in
  if cls = road_major_idx then
    let is_mw =
      match assoc_str "highway" tags with
      | Some ("motorway" | "motorway_link") -> true
      | _ -> false
    in
    if is_mw then match ref_ () with Some r -> Some r | None -> get "name"
    else match get "name" with Some n -> Some n | None -> ref_ ()
  else get "name"

module C = Engine.Slice.String_list_codes

type text_codes = {
  k_dict : C.dict_key;
  k_size : int;
  v_dict : C.dict_key;
  v_size : int;
  k_name : int;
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

let compile_text ~keys:kc ~values:vc =
  let d =
    match Domain.DLS.get text_cache with
    | Some d
      when C.same_dict_key d.k_dict kc
           && d.k_size = C.dict_size kc
           && C.same_dict_key d.v_dict vc
           && d.v_size = C.dict_size vc ->
        d
    | _ ->
        let d =
          {
            k_dict = C.dict_key kc;
            k_size = C.dict_size kc;
            v_dict = C.dict_key vc;
            v_size = C.dict_size vc;
            k_name = C.find_code kc "name";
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
    let ref_ () =
      match get d.k_ref with None -> None | Some s -> clean (first_ref s)
    in
    if cls = road_major_idx then
      let hv = assoc_code kc vc k0 v0 len d.k_highway in
      let is_mw = hv >= 0 && (hv = d.v_motorway || hv = d.v_motorway_link) in
      if is_mw then match ref_ () with Some r -> Some r | None -> get d.k_name
      else match get d.k_name with Some n -> Some n | None -> ref_ ()
    else get d.k_name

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
  if cls = index "city" && is_capital tags then 4. else c.min_zoom

let place_floor_zoom ~cls tags =
  let c = classes.(cls) in
  if cls = index "city" && is_capital tags then 3. else c.floor_zoom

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
