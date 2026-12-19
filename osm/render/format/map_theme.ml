open Map_pack

type t = General | Outdoor | Cycling

let all = [ General; Outdoor; Cycling ]

let of_string s =
  match String.lowercase_ascii (String.trim s) with
  | "general" | "default" | "" -> Some General
  | "outdoor" | "hiking" | "topo" -> Some Outdoor
  | "cycling" | "bike" | "cycle" -> Some Cycling
  | _ -> None

let to_string = function
  | General -> "general"
  | Outdoor -> "outdoor"
  | Cycling -> "cycling"

let label = function
  | General -> "General"
  | Outdoor -> "Outdoor"
  | Cycling -> "Cycling"

let hex ?(a = 1.) c =
  let f k = float ((c lsr k) land 0xff) /. 255. in
  { r = f 16; g = f 8; b = f 0; a }

let blend (a : colour) (b : colour) t =
  let u = 1. -. t in
  {
    r = (a.r *. u) +. (b.r *. t);
    g = (a.g *. u) +. (b.g *. t);
    b = (a.b *. u) +. (b.b *. t);
    a = a.a;
  }

let desaturate ~amount (c : colour) =
  let l = (0.299 *. c.r) +. (0.587 *. c.g) +. (0.114 *. c.b) in
  blend c { r = l; g = l; b = l; a = c.a } amount

let soften ~toward ~amount c = blend c toward amount

let with_min_zoom z (p : paint) =
  if p.fade_zoom >. 0. then
    let span = Float.max 0. (p.fade_zoom -. p.min_zoom) in
    { p with min_zoom = z; fade_zoom = z +. span }
  else { p with min_zoom = z }

let is_lane_class name =
  String.ends_with ~suffix:"_lanes" name
  || String.ends_with ~suffix:"_lane_left" name
  || String.ends_with ~suffix:"_lane_right" name

let outdoor_paint cls (l : Map_manifest.layer) =
  let p = l.paint in
  let is_fill = match l.pass with Fill -> true | _ -> false in
  let is_outline = match l.pass with Outline -> true | _ -> false in
  let is_casing = match l.pass with Casing -> true | _ -> false in
  let is_inline = match l.pass with Inline -> true | _ -> false in
  let is_pattern = Option.is_some p.pattern in
  let warm_white = hex 0xf5f3ec in
  match cls with
  | "residential" when is_fill -> { p with colour = hex 0xeae8e4 }
  | "commercial" when is_fill -> { p with colour = hex 0xf0e5e4 }
  | "industrial" | "power_substation" when is_fill ->
      { p with colour = hex 0xebe6ec }
  | "brownfield" when is_fill -> { p with colour = hex 0xdad8ce }
  | "institution" when is_fill -> { p with colour = hex 0xf8f6e4 }
  | "parking" when is_fill -> { p with colour = hex 0xf0efec }
  | "pedestrian_area" when is_fill -> { p with colour = hex 0xe6e6ec }
  | "platform" when is_fill -> { p with colour = hex 0xc8c8c8 }
  | "building" when is_fill -> { p with colour = hex 0xe0dad4 }
  | "building_major" when is_fill -> { p with colour = hex 0xd5ccc4 }
  | "building_light" when is_fill -> { p with colour = hex 0xeae5e0 }
  | "building" | "building_major" | "building_light" when is_outline ->
      { p with colour = hex 0xc4b8ae }
  | "wood" when is_fill -> { p with colour = hex 0xc0ddad }
  | "scrub" when is_fill && not is_pattern -> { p with colour = hex 0xd4e0be }
  | "park" when is_fill -> { p with colour = hex 0xd4f4d6 }
  | "grass" when is_fill -> { p with colour = hex 0xd9efc4 }
  | "heath" when is_fill -> { p with colour = hex 0xe0e2b5 }
  | "farmland" when is_fill -> { p with colour = hex 0xf3f4df }
  | "allotments" when is_fill && not is_pattern ->
      { p with colour = hex 0xd6e8ce }
  | "alpine_path" when is_inline ->
      with_min_zoom 12.
        {
          p with
          colour = hex 0xb01515;
          width = { p.width with min_px = 1.4; max_px = 3.4 };
        }
  | "footway" when is_inline ->
      with_min_zoom 12.
        {
          p with
          colour = hex 0xc8422b;
          width = { p.width with min_px = 1.2; max_px = 2.8 };
        }
  | "track_paved" when is_inline ->
      with_min_zoom 12.
        {
          p with
          colour = hex 0x7a4800;
          width = { p.width with min_px = 1.2; max_px = 4.5 };
        }
  | "track" when is_inline ->
      with_min_zoom 12.
        {
          p with
          colour = hex 0x8c5200;
          width = { p.width with min_px = 1.2; max_px = 4.5 };
        }
  | "cycle_path" when is_inline ->
      with_min_zoom 12. { p with colour = hex 0x2648d9 }
  | "steps" when is_inline ->
      with_min_zoom 13. { p with colour = hex 0xc83c28 }
  | "ford" when is_inline ->
      with_min_zoom 12.5 { p with colour = hex 0x2478cc }
  | "cliff" | "embankment" when is_inline ->
      with_min_zoom (Float.min p.min_zoom 12.) { p with colour = hex 0x5c5c5c }
  | "power_line" when is_inline ->
      with_min_zoom 12.5 { p with colour = hex 0x666666 }
  | "protected_area" when is_outline ->
      { p with colour = hex ~a:p.colour.a 0x2d7d34 }
  | "motorway" | "motorway_link" | "trunk" | "trunk_link" | "primary"
  | "primary_link" | "secondary" | "secondary_link"
    when is_inline || is_casing ->
      { p with colour = soften ~toward:warm_white ~amount:0.2 p.colour }
  | _ -> p

let cycling_paint cls (l : Map_manifest.layer) =
  let p = l.paint in
  let is_fill = match l.pass with Fill -> true | _ -> false in
  let is_outline = match l.pass with Outline -> true | _ -> false in
  let is_casing = match l.pass with Casing -> true | _ -> false in
  let is_inline = match l.pass with Inline -> true | _ -> false in
  let is_offset_lane = is_inline && Option.is_some p.offset && is_lane_class cls in
  if is_offset_lane then
    {
      p with
      colour = hex 0x0d47e8;
      width = { metres = 0.; min_px = 2.2; max_px = 2.2 };
      min_zoom = 13.5;
      fade_zoom = 14.;
    }
  else
    match cls with
    | "residential" when is_fill -> { p with colour = hex 0xe8e8e8 }
    | "commercial" when is_fill -> { p with colour = hex 0xede5e5 }
    | "industrial" when is_fill -> { p with colour = hex 0xebe7ec }
    | "building" when is_fill -> { p with colour = hex 0xdddad7 }
    | "building_major" when is_fill -> { p with colour = hex 0xd0cbc6 }
    | "building_light" when is_fill -> { p with colour = hex 0xe8e6e4 }
    | "building" | "building_major" | "building_light" when is_outline ->
        { p with colour = hex 0xc2bcb6 }
    | "motorway" | "motorway_link" when is_inline ->
        { p with colour = hex 0xd8c2c7 }
    | "motorway" | "motorway_link" when is_casing ->
        { p with colour = hex 0xb0949c }
    | "trunk" | "trunk_link" when is_inline -> { p with colour = hex 0xe2cec6 }
    | "trunk" | "trunk_link" when is_casing -> { p with colour = hex 0xb89c92 }
    | "primary" | "primary_link" when is_inline ->
        { p with colour = desaturate ~amount:0.25 p.colour }
    | "cycleway" when is_inline ->
        with_min_zoom 11.5
          {
            p with
            colour = hex 0x1240e6;
            width = { metres = 2.2; min_px = 1.5; max_px = 4. };
          }
    | "cycle_path" when is_inline ->
        with_min_zoom 12.
          {
            p with
            colour = hex 0x1a4be0;
            width = { metres = 2.; min_px = 1.4; max_px = 3.5 };
          }
    | "track_paved" when is_inline ->
        with_min_zoom 12.
          {
            p with
            colour = hex 0x2d8a56;
            width = { p.width with min_px = 1.3; max_px = 4.5 };
          }
    | "track" when is_inline -> { p with colour = hex 0xa87c38 }
    | "living_street" when is_inline ->
        with_min_zoom 12. { p with colour = hex 0xdce6f2 }
    | "living_street" when is_casing -> { p with colour = hex 0x7c94b0 }
    | "pedestrian" when is_inline -> { p with colour = hex 0xdfe2f0 }
    | "pedestrian_area" when is_fill -> { p with colour = hex 0xdfe2f0 }
    | "ford" when is_inline ->
        with_min_zoom 13. { p with colour = hex 0x2478cc }
    | _ -> p

let apply_layers theme classes layers =
  match theme with
  | General -> layers
  | Outdoor ->
      Array.map
        (fun (l : Map_manifest.layer) ->
          let cls =
            if l.cls >= 0 && l.cls < Array.length classes then classes.(l.cls)
            else ""
          in
          { l with paint = outdoor_paint cls l })
        layers
  | Cycling ->
      Array.map
        (fun (l : Map_manifest.layer) ->
          let cls =
            if l.cls >= 0 && l.cls < Array.length classes then classes.(l.cls)
            else ""
          in
          { l with paint = cycling_paint cls l })
        layers

let apply_manifest theme (m : Map_manifest.t) =
  match theme with
  | General -> m
  | Outdoor ->
      {
        m with
        background = hex 0xf5f3ec;
        layers = apply_layers Outdoor m.classes m.layers;
      }
  | Cycling ->
      {
        m with
        background = hex 0xf3f2ef;
        layers = apply_layers Cycling m.classes m.layers;
      }

let label_zoom theme style_name min_zoom =
  match theme with
  | General -> min_zoom
  | Outdoor -> (
      match style_name with
      | "poi_peak" | "poi_alpine_hut" -> Float.min min_zoom 12.5
      | "poi_saddle" | "poi_viewpoint" -> Float.min min_zoom 13.
      | "poi_waterfall" | "poi_camp_site" | "poi_rail_station" ->
          Float.min min_zoom 13.5
      | "poi_shelter" | "poi_spring" | "poi_ford" | "poi_cave" ->
          Float.min min_zoom 14.
      | "poi_information" -> Float.min min_zoom 14.5
      | "poi_picnic_site" -> Float.min min_zoom 15.5
      | "poi_drinking_water" | "poi_power_tower" -> Float.min min_zoom 16.
      | "poi_restaurant" | "poi_cafe" | "poi_fast_food" | "poi_bar"
      | "poi_bakery" | "poi_food_shop" | "poi_supermarket" | "poi_bank"
      | "poi_atm" | "poi_cinema" | "poi_theatre" | "poi_gallery" | "poi_artwork"
      | "poi_car_rental" | "poi_charging_station" | "poi_fitness"
      | "poi_barrier_bollard" ->
          min_zoom +. 1.5
      | _ -> min_zoom)
  | Cycling -> (
      match style_name with
      | "poi_bicycle_shop" | "poi_bicycle_repair" | "poi_rail_station" ->
          Float.min min_zoom 13.5
      | "poi_camp_site" -> Float.min min_zoom 14.
      | "poi_shelter" | "poi_ford" | "poi_supermarket" ->
          Float.min min_zoom 14.5
      | "poi_bicycle_rental" | "poi_bicycle_parking" | "poi_drinking_water"
      | "poi_bakery" | "poi_toilets" ->
          Float.min min_zoom 16.
      | "poi_fuel" | "poi_car_rental" | "poi_charging_station" | "poi_parking"
      | "poi_bank" | "poi_cinema" | "poi_theatre" | "poi_gallery"
      | "poi_artwork" ->
          min_zoom +. 1.5
      | _ -> min_zoom)
