open Map_pack

type t = General | Outdoor | Cycling | Dark | Calm | Calm_dark

let all = [ General; Outdoor; Cycling; Dark; Calm; Calm_dark ]

let is_dark = function
  | Dark | Calm_dark -> true
  | General | Outdoor | Cycling | Calm -> false

let is_calm = function
  | Calm | Calm_dark -> true
  | General | Outdoor | Cycling | Dark -> false

let of_string s =
  match String.lowercase_ascii (String.trim s) with
  | "general" | "default" | "" -> Some General
  | "outdoor" | "hiking" | "topo" -> Some Outdoor
  | "cycling" | "bike" | "cycle" -> Some Cycling
  | "dark" | "night" -> Some Dark
  | "calm" -> Some Calm
  | "calm-dark" -> Some Calm_dark
  | _ -> None

let to_string = function
  | General -> "general"
  | Outdoor -> "outdoor"
  | Cycling -> "cycling"
  | Dark -> "dark"
  | Calm -> "calm"
  | Calm_dark -> "calm-dark"

let label = function
  | General -> "General"
  | Outdoor -> "Outdoor"
  | Cycling -> "Cycling"
  | Dark -> "Dark"
  | Calm -> "Calm"
  | Calm_dark -> "Calm, dark"

let hex = Theme_base.hex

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

(* The lines of the marked routes grow from [min_px] when they appear (as the map says,
   by network: Style); the local ones are lighter. *)
let local_alpha = 0.75

let route_paint name (p : paint) (colour : colour) ~metres ~min_px ~max_px =
  let local = String.ends_with ~suffix:"_local" name in
  {
    p with
    colour =
      (if local then { colour with a = local_alpha *. colour.a } else colour);
    width = { metres; min_px; max_px };
  }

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
  | ("industrial" | "power_substation") when is_fill ->
      { p with colour = hex 0xebe6ec }
  | "brownfield" when is_fill -> { p with colour = hex 0xdad8ce }
  | "institution" when is_fill -> { p with colour = hex 0xf8f6e4 }
  | "parking" when is_fill -> { p with colour = hex 0xf0efec }
  | "pedestrian_area" when is_fill -> { p with colour = hex 0xe6e6ec }
  | "platform" when is_fill -> { p with colour = hex 0xc8c8c8 }
  | "building" when is_fill -> { p with colour = hex 0xe0dad4 }
  | "building_major" when is_fill -> { p with colour = hex 0xd5ccc4 }
  | "building_light" when is_fill -> { p with colour = hex 0xeae5e0 }
  | ("building" | "building_major" | "building_light") when is_outline ->
      { p with colour = hex 0xc4b8ae }
  | "wood" when is_fill -> { p with colour = hex 0xc0ddad }
  | "wood_mixed" when is_fill -> { p with colour = hex 0xbbdaaf }
  | "wood_conifer" when is_fill -> { p with colour = hex 0xb6d7b1 }
  | "scrub" when is_fill && not is_pattern -> { p with colour = hex 0xd4e0be }
  | "park" when is_fill -> { p with colour = hex 0xd4f4d6 }
  | "grass" when is_fill -> { p with colour = hex 0xd9efc4 }
  | "heath" when is_fill -> { p with colour = hex 0xe0e2b5 }
  | "farmland" when is_fill -> { p with colour = hex 0xf3f4df }
  | "farmyard" when is_fill -> { p with colour = hex 0xf4e6d2 }
  | "swamp" when is_fill && not is_pattern -> { p with colour = hex 0xc0ddad }
  | "wet_meadow" when is_fill && not is_pattern ->
      { p with colour = hex 0xd9efc4 }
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
  | ("track" | "tunnel_track") when is_inline ->
      with_min_zoom 12.
        {
          p with
          colour = hex 0x8c5200;
          width = { p.width with min_px = 1.2; max_px = 4.5 };
        }
  | ("cycle_path" | "tunnel_cycleway") when is_inline ->
      with_min_zoom 12. { p with colour = hex 0x2648d9 }
  | "steps" when is_inline -> with_min_zoom 13. { p with colour = hex 0xc83c28 }
  | "ford" when is_inline -> with_min_zoom 12.5 { p with colour = hex 0x2478cc }
  | name when is_inline && Route_sign.is_line ~cycle:false name ->
      route_paint name p (hex ~a:0.82 0xd9381e) ~metres:150. ~min_px:1.4
        ~max_px:2.6
  | name when is_inline && Route_sign.is_line ~cycle:true name ->
      { p with colour = { p.colour with a = 0. } }
  | "embankment" when is_inline && Option.is_none p.offset ->
      with_min_zoom (Float.min p.min_zoom 12.) { p with colour = hex 0x5c5c5c }
  | "embankment" when is_inline -> { p with colour = hex 0x5c5c5c }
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
  let is_arrows = match l.pass with Arrows -> true | _ -> false in
  let is_offset_lane =
    is_inline && Option.is_some p.offset && is_lane_class cls
  in
  if is_offset_lane then
    {
      p with
      colour = hex 0x0d47e8;
      width = { metres = 0.; min_px = 2.2; max_px = 2.2 };
      min_zoom = 13.5;
      fade_zoom = 14.;
    }
  else if is_arrows then { p with colour = hex 0x262930 }
  else
    let base_cls =
      let strip sfx =
        if String.ends_with ~suffix:sfx cls then
          Some (String.sub cls 0 (String.length cls - String.length sfx))
        else None
      in
      match strip "_lanes" with
      | Some s -> s
      | None -> (
          match strip "_lane_right" with
          | Some s -> s
          | None -> ( match strip "_lane_left" with Some s -> s | None -> cls))
    in
    match base_cls with
    | "residential" when is_fill -> { p with colour = hex 0xe8e8e8 }
    | "commercial" when is_fill -> { p with colour = hex 0xede5e5 }
    | "industrial" when is_fill -> { p with colour = hex 0xebe7ec }
    | "building" when is_fill -> { p with colour = hex 0xdddad7 }
    | "building_major" when is_fill -> { p with colour = hex 0xd0cbc6 }
    | "building_light" when is_fill -> { p with colour = hex 0xe8e6e4 }
    | ("building" | "building_major" | "building_light") when is_outline ->
        { p with colour = hex 0xc2bcb6 }
    | ("motorway" | "motorway_link") when is_inline ->
        { p with colour = hex 0xd8c2c7 }
    | ("motorway" | "motorway_link") when is_casing ->
        { p with colour = hex 0xb0949c }
    | ("trunk" | "trunk_link") when is_inline ->
        { p with colour = hex 0xe2cec6 }
    | ("trunk" | "trunk_link") when is_casing ->
        { p with colour = hex 0xb89c92 }
    | ("primary" | "primary_link") when is_inline ->
        { p with colour = desaturate ~amount:0.25 p.colour }
    | ("cycleway" | "tunnel_cycleway") when is_inline ->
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
    | "cyclestreet" when is_inline ->
        with_min_zoom 11.5 { p with colour = hex 0xbcd8ff }
    | "cyclestreet" when is_casing -> { p with colour = hex 0x1240e6 }
    | name when is_inline && Route_sign.is_line ~cycle:true name ->
        route_paint name p (hex ~a:0.72 0x7b2cbf) ~metres:180. ~min_px:1.6
          ~max_px:3.2
    | name when is_inline && Route_sign.is_line ~cycle:false name ->
        { p with colour = { p.colour with a = 0. } }
    | "pedestrian" when is_inline -> { p with colour = hex 0xdfe2f0 }
    | "pedestrian_area" when is_fill -> { p with colour = hex 0xdfe2f0 }
    | "ford" when is_inline ->
        with_min_zoom 13. { p with colour = hex 0x2478cc }
    | _ -> p

let dark_paint cls (l : Map_manifest.layer) =
  let p = l.paint in
  let is_fill = match l.pass with Fill -> true | _ -> false in
  let is_outline = match l.pass with Outline -> true | _ -> false in
  let is_casing = match l.pass with Casing -> true | _ -> false in
  let is_inline = match l.pass with Inline -> true | _ -> false in
  let is_arrows = match l.pass with Arrows -> true | _ -> false in
  let is_pattern = Option.is_some p.pattern in
  let is_offset_lane =
    is_inline && Option.is_some p.offset && is_lane_class cls
  in
  if is_offset_lane then { p with colour = hex 0x4c8bf5 }
  else if is_arrows then { p with colour = hex 0x7a96c2 }
  else if is_pattern then
    match cls with
    | "military" -> { p with colour = hex ~a:0.55 0xc45a64 }
    | "wetland" | "swamp" | "wet_meadow" ->
        { p with colour = hex ~a:0.5 0x4d82a8 }
    | "mud" -> { p with colour = hex ~a:0.5 0x7d6d5c }
    | "cemetery" | "orchard" | "vineyard" | "scrub" | "allotments" ->
        { p with colour = hex ~a:0.45 0x4a6b4e }
    | _ -> { p with colour = hex ~a:0.4 0x5c6675 }
  else
    let base_cls =
      let strip sfx =
        if String.ends_with ~suffix:sfx cls then
          Some (String.sub cls 0 (String.length cls - String.length sfx))
        else None
      in
      match strip "_lanes" with
      | Some s -> s
      | None -> (
          match strip "_lane_right" with
          | Some s -> s
          | None -> ( match strip "_lane_left" with Some s -> s | None -> cls))
    in
    match base_cls with
    (* The rivers as the water they run over; the streams, seldom over any, lighter. *)
    | "sea" | "water" | "river" | "swimming_pool" | "river_200km"
    | "river_100km" | "river_50km" ->
        { p with colour = hex 0x1c3857 }
    | "stream" -> { p with colour = hex 0x2c5a88 }
    | "water_intermittent" -> { p with colour = hex 0x1b2f46 }
    | "river_intermittent" | "stream_intermittent" ->
        { p with colour = hex 0x2c5a88 }
    | "tunnel_water" ->
        { p with colour = (if is_casing then hex 0x3b6998 else hex 0x182636) }
    | "coastline" -> { p with colour = hex 0x3b6998 }
    | "wood" when is_fill -> { p with colour = hex 0x1a3526 }
    | "scrub" when is_fill -> { p with colour = hex 0x263627 }
    | "wood_mixed" when is_fill -> { p with colour = hex 0x193329 }
    | "wood_conifer" when is_fill -> { p with colour = hex 0x17312b }
    | "pitch_marking" -> { p with colour = hex 0x55675b }
    | "crossing" -> { p with colour = hex 0x8b93a1 }
    | "park" when is_fill -> { p with colour = hex 0x29422c }
    | "grass" when is_fill -> { p with colour = hex 0x2d3b27 }
    | "cemetery" when is_fill -> { p with colour = hex 0x2a3a34 }
    | ("orchard" | "vineyard" | "allotments") when is_fill ->
        { p with colour = hex 0x323b25 }
    | "heath" when is_fill -> { p with colour = hex 0x35372a }
    | "glacier" when is_fill -> { p with colour = hex 0x2f4553 }
    | "rock" when is_fill -> { p with colour = hex 0x323136 }
    | "scree" when is_fill -> { p with colour = hex 0x2c2b2d }
    | "shingle" when is_fill -> { p with colour = hex 0x35332f }
    | ("sand" | "shoal") when is_fill -> { p with colour = hex 0x464030 }
    | "military" when is_fill -> { p with colour = hex 0x30252b }
    | "pier" when is_fill -> { p with colour = hex 0x2d323c }
    | "bridge_deck" ->
        { p with colour = hex (if is_fill then 0x2d323c else 0x454c5a) }
    | "wetland" when is_fill -> { p with colour = hex 0x1d2d34 }
    | "swamp" when is_fill -> { p with colour = hex 0x1a3526 }
    | "wet_meadow" when is_fill -> { p with colour = hex 0x2d3b27 }
    | "landfill" when is_fill -> { p with colour = hex 0x2b2a22 }
    | "mud" when is_fill -> { p with colour = hex 0x2d2823 }
    | "farmland" when is_fill -> { p with colour = hex 0x222621 }
    | "farmyard" when is_fill -> { p with colour = hex 0x2c2822 }
    | "salt_pond" when is_fill -> { p with colour = hex 0x20384a }
    | "aquaculture" when is_fill -> { p with colour = hex 0x26343a }
    | ("camp_site" | "sports_centre") when is_fill ->
        { p with colour = hex 0x2d4430 }
    | "sport" when is_fill -> { p with colour = hex 0x2f4f45 }
    | "golf_fairway" when is_fill -> { p with colour = hex 0x2a4230 }
    | "golf_green" when is_fill -> { p with colour = hex 0x345639 }
    | "dam_area" when is_fill -> { p with colour = hex 0x434956 }
    | "residential" when is_fill -> { p with colour = hex 0x21252c }
    | "commercial" when is_fill -> { p with colour = hex 0x2a2329 }
    | ("industrial" | "power_substation" | "brownfield" | "quarry") when is_fill
      ->
        { p with colour = hex 0x26242c }
    | "institution" when is_fill -> { p with colour = hex 0x282722 }
    | ("parking" | "pedestrian_area" | "platform" | "aerodrome" | "apron")
      when is_fill ->
        { p with colour = hex 0x262b33 }
    | "raceway" ->
        { p with colour = hex (if is_casing then 0x7d5a63 else 0x4a363c) }
    | "running_track" | "running_track_line" ->
        { p with colour = hex (if is_casing then 0x4a3d2e else 0x382e24) }
    | "building" when is_fill -> { p with colour = hex 0x323844 }
    | "building_major" when is_fill -> { p with colour = hex 0x3b4251 }
    | "building_light" when is_fill -> { p with colour = hex 0x2b303a }
    | ("building" | "building_major" | "building_light") when is_outline ->
        { p with colour = hex 0x475063 }
    | ("motorway" | "motorway_link") when is_inline ->
        { p with colour = hex 0xc9596f }
    | ("motorway" | "motorway_link") when is_casing ->
        { p with colour = hex 0x4d1e27 }
    | ("trunk" | "trunk_link") when is_inline ->
        { p with colour = hex 0xaa6542 }
    | ("trunk" | "trunk_link") when is_casing ->
        { p with colour = hex 0x4f2c1b }
    | ("primary" | "primary_link") when is_inline ->
        { p with colour = hex 0x836632 }
    | ("primary" | "primary_link") when is_casing ->
        { p with colour = hex 0x4d3a18 }
    | ("secondary" | "secondary_link") when is_inline ->
        { p with colour = hex 0x4c4e30 }
    | ("secondary" | "secondary_link") when is_casing ->
        { p with colour = hex 0x33341a }
    | "cyclestreet" when is_inline -> { p with colour = hex 0x273f5e }
    | "cyclestreet" when is_casing -> { p with colour = hex 0x3c7ae0 }
    | ("tertiary" | "tertiary_link") when is_inline ->
        { p with colour = hex 0x485063 }
    | "tunnel_major" when is_inline -> { p with colour = hex 0x2d2f38 }
    | "tunnel_major" when is_casing -> { p with colour = hex 0x545b6b }
    | "tunnel_minor" when is_inline -> { p with colour = hex 0x262a33 }
    | "tunnel_minor" when is_casing -> { p with colour = hex 0x3f4654 }
    | "minor" | "service_minor" | "minor_unpaved" | "minor_private"
    | "living_street" | "service" | "service_private" | "pedestrian"
    | "construction" | "platform_line"
      when is_inline ->
        { p with colour = hex 0x3b4252 }
    | "tertiary" | "tertiary_link" | "minor" | "service_minor" | "minor_unpaved"
    | "minor_private" | "living_street" | "service" | "service_private"
    | "pedestrian" | "construction" | "platform_line"
      when is_casing ->
        { p with colour = hex 0x20242c }
    | ("cycleway" | "cycle_path" | "tunnel_cycleway") when is_inline ->
        { p with colour = hex 0x4c8bf5 }
    | ("footway" | "sidewalk" | "alpine_path" | "steps" | "tunnel_footway")
      when is_inline ->
        { p with colour = hex 0x9e6052 }
    | ("path_private" | "steps_private") when is_inline ->
        { p with colour = hex 0x5f5654 }
    | "track_private" when is_inline -> { p with colour = hex 0x5a5345 }
    | ("track" | "track_paved" | "tunnel_track") when is_inline ->
        { p with colour = hex 0x826a47 }
    | ("tunnel_cycleway" | "tunnel_track" | "tunnel_footway") when is_casing ->
        {
          p with
          colour =
            (if Option.is_some p.dash then hex 0x5c6675 else hex 0x222730);
        }
    | ("rail" | "rail_service" | "tram" | "subway") when is_inline ->
        let is_tie =
          match p.dash with Some { ornament = true; _ } -> true | _ -> false
        in
        { p with colour = hex (if is_tie then 0x22262e else 0x656c7b) }
    | "tunnel_rail" -> { p with colour = hex 0x4a505d }
    | "runway" | "taxiway" -> { p with colour = hex 0x3b404d }
    | "ferry" -> { p with colour = hex 0x6c7ac4 }
    | "ford" -> { p with colour = hex 0x3b86d1 }
    | name
      when Route_sign.is_line ~cycle:true name
           || Route_sign.is_line ~cycle:false name ->
        { p with colour = { p.colour with a = 0. } }
    | "protected_area" when is_outline ->
        { p with colour = hex ~a:p.colour.a 0x3c8c49 }
    | "admin_national" -> { p with colour = hex ~a:p.colour.a 0x8d6bb8 }
    | "admin_boundary" -> { p with colour = hex ~a:p.colour.a 0x705a90 }
    | "admin_local" -> { p with colour = hex ~a:p.colour.a 0x665582 }
    | "cliff" | "embankment" | "dyke" | "city_wall" | "wall" | "fence" | "power_line"
    | "power_minor" | "aerialway" | "dam" | "pier_line" ->
        { p with colour = hex 0x5c6473 }
    | "hedge" | "tree_row" | "tree_row_conifer" ->
        { p with colour = hex 0x3a5c3e }
    | _ ->
        (* Fallback for lane variants and tunnels: darken light colours smoothly. *)
        let base =
          if is_lane_class cls then
            if is_casing then hex 0x20242c else hex 0x3b4252
          else
            let c = p.colour in
            let lum = (0.299 *. c.r) +. (0.587 *. c.g) +. (0.114 *. c.b) in
            if lum >. 0.5 then
              { r = c.r *. 0.28; g = c.g *. 0.29; b = c.b *. 0.33; a = c.a }
            else c
        in
        { p with colour = base }

let theme_layers theme classes layers =
  let repaint paint =
    Array.map
      (fun (l : Map_manifest.layer) ->
        let cls =
          if l.cls >= 0 && l.cls < Array.length classes then classes.(l.cls)
          else ""
        in
        { l with paint = paint cls l })
      layers
  in
  match theme with
  | General -> layers
  | Outdoor -> repaint outdoor_paint
  | Cycling -> repaint cycling_paint
  | Dark -> repaint dark_paint
  | Calm -> repaint (Theme_calm.paint ~dark:false)
  | Calm_dark ->
      repaint (fun cls l ->
          Theme_calm.paint ~dark:true cls { l with paint = dark_paint cls l })

let shift dr dg db (c : colour) =
  let f x d = Float.max 0. (Float.min 1. (x +. d)) in
  { c with r = f c.r dr; g = f c.g dg; b = f c.b db }

(* The roofs of a block are not all of one colour: from warmer and darker to cooler and
   lighter, by the tone of the building (Building_height), and a little by its height. *)
let roof theme bucket c =
  let level = Building_height.level_of_bucket bucket in
  let t = Building_height.shade_of_bucket bucket in
  let k =
    match theme with
    | General | Outdoor | Cycling -> 1.
    | Dark -> 0.8
    | Calm -> 0.35
    | Calm_dark -> 0.5
  in
  let h = if level = 0 then 0. else 0.003 *. float (4 - level) in
  let d r g b = shift (k *. (r +. h)) (k *. (g +. h)) (k *. (b +. h)) c in
  if t <. 0. then d (0.010 *. t) (0.027 *. t) (0.040 *. t)
  else d (0.016 *. t) (0.018 *. t) (0.018 *. t)

let minor_roads =
  [
    "tertiary";
    "tertiary_link";
    "minor";
    "minor_private";
    "minor_unpaved";
    "living_street";
    "pedestrian";
    "service";
    "service_private";
    "service_minor";
  ]

(* The grey edges of the minor roads warmer, as light as they were. *)
let warm_casing name (c : colour) =
  let base = Theme_base.road_of_lanes name in
  if List.exists (String.equal base) minor_roads && c.r =. c.g && c.g =. c.b
  then shift 0.045 (-0.005) (-0.055) c
  else c

(* The large roads in tunnels are drawn as the roads at the low zooms. *)
let road_of_tunnel cls =
  if String.ends_with ~suffix:"_tunnel" cls then
    String.sub cls 0 (String.length cls - String.length "_tunnel")
  else cls

let apply_layers theme classes layers =
  let part =
    Array.map
      (fun c ->
        Option.is_some (Building_height.part_extent ~cls:c ~bucket:0)
        || String.equal c Building_height.hidden_part)
      classes
  in
  let glass = Array.map Building_height.is_glass classes in
  let metal = Array.map Building_height.metal classes in
  let classes =
    Array.map (fun c -> road_of_tunnel (Building_height.flat_class c)) classes
  in
  theme_layers theme classes layers
  |> Array.map (fun (l : Map_manifest.layer) ->
      let name =
        if l.cls >= 0 && l.cls < Array.length classes then classes.(l.cls)
        else ""
      in
      let recolour f =
        { l with paint = { l.paint with colour = f l.paint.colour } }
      in
      match (name, l.pass) with
      | "building", Fill when glass.(l.cls) ->
          recolour (fun _ -> hex (if is_dark theme then 0x2f4355 else 0xc3d6e0))
      | "building", Fill when Option.is_some metal.(l.cls) ->
          recolour (fun _ ->
              hex
                (match metal.(l.cls) with
                | Some Gold -> if is_dark theme then 0x8c7233 else 0xe6c46a
                | _ -> if is_dark theme then 0x40655a else 0xa9d0c0))
      | ("building" | "building_major" | "building_light"), Fill
        when Option.is_none l.paint.pattern && not part.(l.cls) ->
          recolour (roof theme l.bucket)
      | _, Casing when not (is_dark theme || is_calm theme) ->
          recolour (warm_casing name)
      | _ -> l)

type routes = { cycling : bool option; hiking : bool option }

let theme_routes = { cycling = None; hiking = None }

let shows_routes theme routes =
  ( Option.value routes.cycling ~default:(theme == Cycling),
    Option.value routes.hiking ~default:(theme == Outdoor) )

let switch_routes ~from theme routes =
  let involves t = from == t || theme == t in
  {
    cycling = (if involves Cycling then None else routes.cycling);
    hiking = (if involves Outdoor then None else routes.hiking);
  }

let shows_label (cycling, hiking) name =
  match Route_sign.kind name with
  | None -> true
  | Some `Cycling -> cycling
  | Some `Hiking -> hiking

let apply_routes theme routes classes layers =
  match routes with
  | { cycling = None; hiking = None } -> layers
  | _ ->
      let cycling, hiking = shows_routes theme routes in
      (* The paint of the theme that shows them, lighter on the dark map. *)
      let paint shown th cls dark (l : Map_manifest.layer) =
        let p =
          (apply_layers th [| cls |] [| { l with cls = 0 } |]).(0).paint
        in
        let colour =
          if not shown then { p.colour with a = 0. }
          else if is_dark theme then hex ~a:p.colour.a dark
          else p.colour
        in
        { l with paint = { p with colour } }
      in
      Array.map
        (fun (l : Map_manifest.layer) ->
          if l.cls < 0 || l.cls >= Array.length classes then l
          else
            match (classes.(l.cls), l.pass) with
            | c, Inline when Route_sign.is_line ~cycle:true c ->
                paint cycling Cycling c 0xb794f6 l
            | c, Inline when Route_sign.is_line ~cycle:false c ->
                paint hiking Outdoor c 0xff8a70 l
            | _ -> l)
        layers

let apply_manifest theme (m : Map_manifest.t) =
  match theme with
  | General -> { m with layers = apply_layers General m.classes m.layers }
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
  | Dark ->
      {
        m with
        background = hex 0x1a1e24;
        layers = apply_layers Dark m.classes m.layers;
      }
  | Calm | Calm_dark ->
      {
        m with
        background = Theme_calm.background ~dark:(is_dark theme);
        layers = apply_layers theme m.classes m.layers;
      }

(* At low zooms the roads have no edges ({!Osm_render.Style}: from zoom 12, 13 for the
   minor ones), and their pale colours are lost on the ground under the railways and the
   borders: the roads and rivers are darker there, these two lighter. The colour below
   the first zoom, blending into that of the map at the second. *)
let low_zoom theme cls (l : Map_manifest.layer) =
  let dark = is_dark theme in
  let base = Theme_base.road_of_lanes (road_of_tunnel cls) in
  let edged ?(until = 12.) c =
    let c = hex c in
    (* The hiking routes are red too, as at the other zooms. *)
    let c =
      if theme == Outdoor then soften ~toward:(hex 0xf5f3ec) ~amount:0.3 c
      else c
    in
    Some (c, until -. 0.7, until)
  in
  match (base, l.pass) with
  | _, Inline when is_calm theme -> Theme_calm.low_zoom ~dark base
  | _ when is_calm theme -> None
  (* On the dark map only what is in the way of the large roads, and the rivers. *)
  | ("secondary" | "secondary_link"), Inline when dark -> edged 0x434530
  | ("primary" | "primary_link"), Inline when dark -> edged 0x7a5e30
  | "rail", Inline when dark -> Some (hex 0x474d5a, 10.5, 12.)
  | ("river" | "river_200km" | "river_100km" | "river_50km"), Inline when dark
    ->
      Some (hex 0x2c5a88, 10., 11.5)
  | _ when dark -> None
  (* The large roads are pale on purpose among the cycle routes. *)
  | ("motorway" | "motorway_link" | "trunk" | "trunk_link"), Inline
    when theme == Cycling ->
      None
  | ("motorway" | "motorway_link"), Inline -> edged 0xdd5f7c
  | ("trunk" | "trunk_link"), Inline -> edged 0xef8a68
  | ("primary" | "primary_link"), Inline -> edged 0xecb05c
  | ("secondary" | "secondary_link"), Inline -> edged 0xe8e098
  | ("tertiary" | "tertiary_link"), Inline -> edged 0xc6c0b7
  | ("minor" | "minor_unpaved" | "living_street"), Inline ->
      edged ~until:13. 0xdad5cd
  | "rail", Inline -> Some (hex 0xa39f9b, 10.5, 12.)
  | "admin_boundary", Outline -> Some (hex 0xb28db5, 10., 11.5)
  | ("river" | "river_200km" | "river_100km" | "river_50km"), Inline ->
      Some (hex 0x86bfd5, 10., 11.)
  | _ -> None

let layer_colour theme cls (l : Map_manifest.layer) ~zoom =
  match theme with
  | _ when zoom <. 13. && Option.is_none l.paint.offset -> (
      let own = l.paint.colour in
      match low_zoom theme cls l with
      | Some (low, from, until) when zoom <. until && own.a >=. 1. ->
          blend low own (Float.max 0. ((zoom -. from) /. (until -. from)))
      | _ -> own)
  | _
    when zoom >. 13.
         && (match l.pass with Inline -> true | _ -> false)
         && String.ends_with ~suffix:"_route_local" cls ->
      (* From zoom 14, the ways do not tell the local routes from the others. *)
      let c = l.paint.colour in
      {
        c with
        a =
          Float.min 1.
            (c.a
            *. (1.
               +. (Float.min 1. (zoom -. 13.) *. ((1. /. local_alpha) -. 1.))));
      }
  | Outdoor when zoom >=. 16. -> (
      match (cls, l.pass) with
      | "cliff", Inline -> hex ~a:l.paint.colour.a 0x5c5c5c
      | _ -> l.paint.colour)
  | _ -> l.paint.colour

(* Tint the standard white halo only. Keep the pack's opacity and any
   purpose-made halo, including the one used for contour numbers. *)
let paper_halo name (halo : colour) =
  if halo.r <>. 1. || halo.g <>. 1. || halo.b <>. 1. || halo.a <=. 0. then halo
  else
    match name with
    | "ocean" | "sea" | "bay" | "water" | "river" | "stream" | "glacier" ->
        hex ~a:halo.a 0xdff4fa
    | "park" | "protected_area" -> hex ~a:halo.a 0xe9f6e1
    | "city" | "town" | "village" | "suburb" | "hamlet" | "neighbourhood"
    | "locality" ->
        hex ~a:halo.a 0xfff7e6
    | "road_major" | "road_primary" | "road_secondary" | "road_tertiary"
    | "road_minor" | "road_track" | "road_path" | "square" | "pedestrian_area"
      ->
        hex ~a:halo.a 0xf8f5ef
    | _ -> halo

let label_colours theme style_name ~(colour : colour) ~(halo : colour) =
  match theme with
  | Calm | Calm_dark ->
      Theme_calm.label_colours ~dark:(is_dark theme) style_name ~colour ~halo
  | (General | Outdoor | Cycling) when String.equal style_name "poi_tree" ->
      (* Darker than the crown it is written on. *)
      (hex ~a:colour.a 0x2f6b2f, paper_halo style_name halo)
  | General | Outdoor | Cycling -> (colour, paper_halo style_name halo)
  | Dark ->
      (* Lift dark text/icon inks for crisp contrast on dark basemaps while preserving
         hue (blue water/transit, green parks, red health, amber food, purple admin). *)
      let max_c = Float.max colour.r (Float.max colour.g colour.b) in
      let min_c = Float.min colour.r (Float.min colour.g colour.b) in
      let sat = max_c -. min_c in
      let fg =
        if sat <. 0.08 then
          (* Neutral grey/black ink -> crisp light grey/white *)
          let v = Float.max 0.78 (1.0 -. (colour.r *. 0.3)) in
          { r = v; g = v +. 0.01; b = Float.min 1. (v +. 0.03); a = colour.a }
        else
          (* Coloured ink -> lift brightness while keeping saturation *)
          let scale =
            if max_c >. 0.01 then Float.min 2.4 (0.88 /. max_c) else 1.
          in
          let lift x = Float.min 1. ((x *. scale *. 0.78) +. 0.22) in
          {
            r = lift colour.r;
            g = lift colour.g;
            b = lift colour.b;
            a = colour.a;
          }
      in
      let bg =
        if halo.a <=. 0.01 then halo
        else { r = 0.09; g = 0.11; b = 0.14; a = Float.max halo.a 0.9 }
      in
      (fg, bg)

(* White on the map's orange has a contrast of 2.9 only. In the dark theme, no box is
   lighter than the names. *)
let shield_colours theme style_name ~(text : colour) ~(fill : colour)
    ~(border : colour) =
  match (theme, style_name) with
  | (Dark | Calm_dark), "ref_motorway" ->
      (hex 0xe6ebf2, hex 0x265688, hex 0x7f9cbb)
  | (Dark | Calm_dark), "ref_trunk" -> (hex 0xe6f0e8, hex 0x2b6539, hex 0x7ba586)
  | (Dark | Calm_dark), "ref_primary" ->
      (hex 0xf6e9dc, hex 0x87501f, hex 0xb48a62)
  | (Dark | Calm_dark), "ref_secondary" ->
      (hex 0xf0dc96, hex 0x50451f, hex 0x8f7c3c)
  | (Dark | Calm_dark), "motorway_junction" ->
      (hex 0xe2e5ea, hex 0x2b303a, hex 0x7c8493)
  | (General | Outdoor | Cycling | Calm), "ref_primary" ->
      (text, hex 0xb4611a, border)
  | _ -> (text, fill, border)

(* The house numbers: where the buildings are wide enough for them not to fill the map. *)
let housenumber_zoom = 18.5

let label_zoom theme style_name min_zoom =
  match theme with
  | _ when String.equal style_name "housenumber" ->
      Float.max min_zoom housenumber_zoom
  | General | Dark -> min_zoom
  | Calm | Calm_dark -> Theme_calm.label_zoom style_name min_zoom
  | Outdoor -> (
      match style_name with
      | "poi_peak" | "poi_volcano" | "poi_alpine_hut" -> Float.min min_zoom 12.5
      | "poi_saddle" | "poi_viewpoint" -> Float.min min_zoom 13.
      | "poi_waterfall" | "poi_camp_site" | "poi_rail_station"
      | "poi_aerialway_station" ->
          Float.min min_zoom 13.5
      | "poi_shelter" | "poi_spring" | "poi_hot_spring" | "poi_ford"
      | "poi_cave" | "poi_lighthouse" | "poi_ruins" | "poi_beach" | "poi_marina"
      | "poi_caravan_site" ->
          Float.min min_zoom 14.
      | "poi_information" -> Float.min min_zoom 14.5
      | "poi_picnic_site" | "poi_bbq" | "poi_campfire" | "poi_guidepost"
      | "poi_info_board" | "poi_cairn" | "poi_hunting_stand"
      | "poi_wayside_cross" | "poi_outdoor_shop" ->
          Float.min min_zoom 15.5
      | "poi_drinking_water" | "poi_power_tower" | "poi_barrier_stile"
      | "poi_barrier_cattle_grid" ->
          Float.min min_zoom 16.
      | "poi_restaurant" | "poi_cafe" | "poi_ice_cream" | "poi_fast_food"
      | "poi_bar" | "poi_pub" | "poi_nightclub" | "poi_bakery"
      | "poi_convenience" | "poi_butcher" | "poi_greengrocer"
      | "poi_alcohol_shop" | "poi_confectionery" | "poi_seafood"
      | "poi_food_shop" | "poi_supermarket" | "poi_bookshop" | "poi_clothes"
      | "poi_hardware" | "poi_hairdresser" | "poi_florist" | "poi_optician"
      | "poi_laundry" | "poi_gift" | "poi_bank" | "poi_atm" | "poi_dentist"
      | "poi_veterinary" | "poi_cinema" | "poi_theatre" | "poi_gallery"
      | "poi_artwork" | "poi_car_rental" | "poi_taxi" | "poi_car_repair"
      | "poi_charging_station" | "poi_fitness" | "poi_post_box"
      | "poi_recycling" | "poi_barrier_bollard" ->
          min_zoom +. 1.5
      | _ -> min_zoom)
  | Cycling -> (
      match style_name with
      | "poi_bicycle_shop" | "poi_bicycle_repair" | "poi_rail_station" ->
          Float.min min_zoom 13.5
      | "poi_camp_site" | "poi_caravan_site" -> Float.min min_zoom 14.
      | "poi_shelter" | "poi_ford" | "poi_supermarket" ->
          Float.min min_zoom 14.5
      | "poi_guidepost" | "poi_info_board" -> Float.min min_zoom 15.5
      | "poi_bicycle_rental" | "poi_bicycle_parking" | "poi_drinking_water"
      | "poi_bakery" | "poi_convenience" | "poi_pub" | "poi_ice_cream"
      | "poi_toilets" | "poi_barrier_cycle" | "poi_barrier_cattle_grid" ->
          Float.min min_zoom 16.
      | "poi_fuel" | "poi_car_rental" | "poi_car_repair" | "poi_taxi"
      | "poi_charging_station" | "poi_parking" | "poi_bank" | "poi_cinema"
      | "poi_theatre" | "poi_gallery" | "poi_artwork" | "poi_nightclub"
      | "poi_clothes" | "poi_hardware" | "poi_hairdresser" | "poi_florist"
      | "poi_optician" | "poi_laundry" | "poi_gift" | "poi_bookshop"
      | "poi_dentist" | "poi_veterinary" | "poi_post_box" | "poi_recycling" ->
          min_zoom +. 1.5
      | _ -> min_zoom)
