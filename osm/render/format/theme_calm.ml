open Map_pack
open Theme_base

(* 0xRRGGBB on the light map, on the dark one. *)
let shade ?a ~dark light dk = hex ?a (if dark then dk else light)
let background ~dark = shade ~dark 0xf6f4ef 0x121a2b
let hidden (p : paint) = { p with colour = { p.colour with a = 0. } }

let from z (p : paint) =
  let span = Float.max 0.4 (p.fade_zoom -. p.min_zoom) in
  if p.min_zoom >=. z then p else { p with min_zoom = z; fade_zoom = z +. span }

let area ~dark cls =
  let shade = shade ~dark in
  match cls with
  | "residential" -> Some (shade 0xf2f0ea 0x151d30)
  | "commercial" -> Some (shade 0xf3eee6 0x182034)
  | "industrial" | "power_substation" | "brownfield" | "quarry" | "landfill" ->
      Some (shade 0xebe9e4 0x192135)
  | "institution" -> Some (shade 0xf1ede2 0x182135)
  | "military" -> Some (shade 0xefeae4 0x1b2134)
  | "parking" | "platform" -> Some (shade 0xe9e6df 0x1e273d)
  | "pedestrian_area" -> Some (shade 0xfbfaf7 0x222c44)
  | "building" -> Some (shade 0xe9e4da 0x222c45)
  | "building_major" -> Some (shade 0xddd5c7 0x2d3856)
  | "building_light" -> Some (shade 0xefebe3 0x1e273d)
  | "sea" | "water" | "river" | "swimming_pool" | "river_200km" | "river_100km"
  | "river_50km" ->
      Some (shade 0xb3d3d6 0x0d3a4a)
  | "park" | "camp_site" | "sports_centre" -> Some (shade 0xd6e2bd 0x1d3530)
  | "grass" | "cemetery" | "allotments" | "wet_meadow" | "golf_fairway" ->
      Some (shade 0xe1e9ce 0x1c302f)
  | "wood" | "wood_mixed" | "wood_conifer" | "swamp" | "scrub" | "golf_green" ->
      Some (shade 0xc5d6a6 0x18332c)
  | "sport" -> Some (shade 0xcfdfc0 0x223d38)
  | "farmland" -> Some (shade 0xf5f2e4 0x161f2f)
  | "farmyard" -> Some (shade 0xefe9dc 0x1a2233)
  | "orchard" | "vineyard" | "heath" -> Some (shade 0xe3e6c6 0x1f2f2f)
  | "sand" | "shoal" -> Some (shade 0xf1e6c8 0x33322f)
  | _ -> None

type road = { fill : colour; edge : colour }

let road ~dark cls =
  let shade = shade ~dark in
  match cls with
  | "motorway" | "motorway_link" ->
      Some { fill = shade 0xf2bfa3 0x74503f; edge = shade 0xd18e69 0x43313a }
  | "trunk" | "trunk_link" ->
      Some { fill = shade 0xf7d5c0 0x5f4a47; edge = shade 0xd9ab8e 0x392f3c }
  | "primary" | "primary_link" ->
      Some { fill = shade 0xffffff 0x4b5672; edge = shade 0xbdb3a3 0x232b40 }
  | "secondary" | "secondary_link" ->
      Some { fill = shade 0xffffff 0x414c67; edge = shade 0xcac2b5 0x20283d }
  | "tertiary" | "tertiary_link" ->
      Some { fill = shade 0xffffff 0x39445e; edge = shade 0xd5cec2 0x1d2539 }
  | "minor" | "service_minor" | "minor_unpaved" | "minor_private"
  | "living_street" | "service" | "service_private" | "pedestrian"
  | "construction" | "platform_line" | "cyclestreet" ->
      Some { fill = shade 0xffffff 0x303a53; edge = shade 0xded9cf 0x1a2135 }
  | _ -> None

let paint ~dark cls (l : Map_manifest.layer) =
  let p = l.paint and base = road_of_lanes cls in
  let tint light dk = { p with colour = shade ~dark light dk } in
  let of_a_lane = Option.is_some p.offset && not (String.equal base cls) in
  match (base, l.pass) with
  | _ when of_a_lane -> hidden p
  | _, Arrows -> from 17.3 (tint 0xb4b2ad 0x6b7585)
  | _ when Option.is_some p.pattern -> hidden p
  | ("building" | "building_major" | "building_light"), pass when pass != Fill
    ->
      tint 0xd0c8ba 0x323e5c
  | ("tunnel_major" | "tunnel_minor"), Casing -> tint 0xd9d6cf 0x353c47
  | ("tunnel_major" | "tunnel_minor"), _ -> tint 0xf3f1ea 0x262b33
  | ("footway" | "sidewalk" | "steps" | "alpine_path" | "tunnel_footway"), _ ->
      from 16.6 (tint 0xcbc7bf 0x525b69)
  | ("path_private" | "steps_private" | "track_private"), _ -> hidden p
  | ("track" | "track_paved" | "tunnel_track"), _ ->
      from 14.5 (tint 0xcdc5b4 0x5a554b)
  | ("cycleway" | "cycle_path" | "tunnel_cycleway"), _ ->
      from 16.2 (tint 0xa9c4e4 0x44648c)
  | ("rail" | "rail_service" | "tram" | "subway" | "tunnel_rail"), _ -> (
      match p.dash with
      | Some { ornament = true; _ } -> hidden p
      | _ -> tint 0xc9c9cc 0x4b5361)
  | "ferry", _ -> tint 0x8fc0d8 0x2f5877
  | ("stream" | "coastline" | "tunnel_water" | "water_intermittent"), _ ->
      tint 0xa2c8cd 0x124a5d
  | ( ( "fence" | "wall" | "hedge" | "power_line" | "power_minor" | "embankment"
      | "dyke" | "cliff" | "tree_row" | "tree_row_conifer" | "city_wall" ),
      _ ) ->
      from 17.8 (tint 0xd5d2cb 0x3d4551)
  | ("bridge_deck" | "pier" | "pier_line" | "dam" | "dam_area"), _ ->
      tint 0xe6e4df 0x2d333d
  | ("running_track" | "running_track_line" | "raceway"), _ ->
      tint 0xeed9c8 0x3a332e
  | "pitch_marking", _ -> tint 0xe6f5ea 0x3f5c53
  | "crossing", _ -> from 18. p
  | "admin_national", _ -> tint 0xa79fb4 0x6d6880
  | ("admin_boundary" | "admin_local"), _ -> tint 0xc9c3d3 0x474657
  | _, pass -> (
      match (pass, road ~dark base, area ~dark base) with
      | Casing, Some { edge; _ }, _ -> { p with colour = edge }
      | Inline, Some { fill; _ }, _ -> { p with colour = fill }
      | _, _, Some colour -> { p with colour }
      | _ -> p)

(* The roads seen from afar, without edges: strong enough on the ground, until the zoom
   where they have some. *)
let low_zoom ~dark base =
  let c ?(until = 12.6) light dk =
    Some (shade ~dark light dk, until -. 1., until)
  in
  match base with
  | "motorway" | "motorway_link" -> c 0xdf9f7a 0x7d5748
  | "trunk" | "trunk_link" -> c 0xe6b193 0x64504e
  | "primary" | "primary_link" -> c 0xc3baab 0x4e5975
  | "secondary" | "secondary_link" -> c 0xd2cbbf 0x404b66
  | "tertiary" | "tertiary_link" -> c 0xded9cf 0x2e3850
  | "minor" | "minor_unpaved" | "minor_private" | "living_street"
  | "cyclestreet" ->
      c ~until:13. 0xded9cf 0x2e3850
  | "river" | "river_200km" | "river_100km" | "river_50km" ->
      c 0xa2c8cd 0x124a5d
  | _ -> None

(* ---- Points of interest: a colour for each family ---- *)

type family =
  | Food
  | Sleep
  | Culture
  | Transport
  | Health
  | Shop
  | Leisure
  | Civic

let family = function
  | "poi_restaurant" | "poi_cafe" | "poi_bar" | "poi_pub" | "poi_fast_food"
  | "poi_ice_cream" | "poi_bakery" | "poi_nightclub" | "poi_confectionery" ->
      Food
  | "poi_hotel" | "poi_holiday_rental" | "poi_camp_site" | "poi_caravan_site"
  | "poi_alpine_hut" ->
      Sleep
  | "poi_museum" | "poi_gallery" | "poi_major_gallery" | "poi_theatre"
  | "poi_major_theatre" | "poi_cinema" | "poi_library" | "poi_major_library"
  | "poi_attraction" | "poi_monument" | "poi_memorial" | "poi_major_memorial"
  | "poi_castle" | "poi_manor" | "poi_major_manor" | "poi_artwork" | "poi_tower"
  | "poi_major_tower" | "poi_aquarium" | "poi_zoo" | "poi_archaeological_site"
  | "poi_ruins" ->
      Culture
  | "poi_pharmacy" | "poi_hospital" | "poi_clinic" | "poi_doctor"
  | "poi_dentist" | "poi_veterinary" ->
      Health
  | "poi_supermarket" | "poi_convenience" | "poi_clothes" | "poi_hardware"
  | "poi_florist" | "poi_optician" | "poi_gift" | "poi_bookshop" | "poi_butcher"
  | "poi_greengrocer" | "poi_seafood" | "poi_food_shop" | "poi_alcohol_shop"
  | "poi_hairdresser" | "poi_laundry" | "poi_bicycle_shop" | "poi_outdoor_shop"
    ->
      Shop
  | "poi_playground" | "poi_sports_centre" | "poi_swimming" | "poi_stadium"
  | "poi_golf" | "poi_fitness" | "poi_viewpoint" | "poi_picnic_site"
  | "poi_peak" | "poi_beach" | "poi_tree" ->
      Leisure
  | "poi_rail_station" | "poi_subway_station" | "poi_subway_entrance"
  | "poi_tram_stop" | "poi_bus_stop" | "poi_bus_station" | "poi_airport"
  | "poi_ferry" | "poi_parking" | "poi_bicycle_rental" | "poi_bicycle_parking"
  | "poi_bicycle_repair" | "poi_car_rental" | "poi_taxi" | "poi_fuel"
  | "poi_charging_station" | "poi_aerialway_station" ->
      Transport
  | _ -> Civic

let family_colour ?a ~dark family =
  let shade = shade ?a ~dark in
  match family with
  | Food -> shade 0xc23b2a 0xf08c7e
  | Sleep -> shade 0x8e3b6f 0xd993bf
  | Culture -> shade 0x87492a 0xdba684
  | Transport -> shade 0x1f5fa6 0x86b6ee
  | Health -> shade 0x0f7a5a 0x66c7a6
  | Shop -> shade 0x1b6f78 0x74c0c8
  | Leisure -> shade 0x4b7a2b 0xa0c67f
  | Civic -> shade 0x5b6478 0xa2acc2

let is_poi name = String.starts_with ~prefix:"poi_" name

let label_colours ~dark name ~(colour : colour) ~(halo : colour) =
  let ink = shade ~a:colour.a ~dark
  and halo_of ?(a = 0.95) light dk =
    if halo.a <=. 0. then halo else shade ~a ~dark light dk
  in
  let paper = halo_of 0xffffff 0x121a2b in
  match name with
  | _ when is_poi name -> (family_colour ~a:colour.a ~dark (family name), paper)
  | "city" | "town" | "country" -> (ink 0x14213d 0xf0f3f7, paper)
  | "village" | "suburb" | "state" | "island" -> (ink 0x3d4962 0xc8d0db, paper)
  | "hamlet" | "neighbourhood" | "locality" -> (ink 0x6b7686 0x97a2b1, paper)
  | "ocean" | "sea" | "bay" | "water" | "river" | "stream" ->
      (ink 0x2f7480 0x7cc0cc, halo_of ~a:0.8 0xc9e0e2 0x0d3a4a)
  | "park" | "protected_area" | "wood" -> (ink 0x4b7a2b 0x93bd85, paper)
  | _ -> (ink 0x5e6470 0xa7b0be, paper)

(* What one looks for comes first; the rest waits for the street to be close. *)
let label_zoom name min_zoom =
  match name with
  | "poi_rail_station" | "poi_airport" | "poi_castle" -> min_zoom
  | "poi_museum" | "poi_monument" | "poi_major_theatre" ->
      Float.max min_zoom 14.2
  | "poi_subway_station" | "poi_major_place_of_worship" ->
      Float.max min_zoom 14.8
  | "poi_hospital" | "poi_attraction" | "poi_major_library"
  | "poi_major_gallery" | "poi_major_tower" | "poi_townhall" | "poi_stadium" ->
      Float.max min_zoom 15.3
  | "poi_theatre" | "poi_cinema" | "poi_library" | "poi_supermarket"
  | "poi_hotel" | "poi_tram_stop" | "poi_school" | "poi_university" ->
      Float.max min_zoom 16.2
  | "poi_pharmacy" | "poi_bakery" -> Float.max min_zoom 16.7
  | "poi_restaurant" | "poi_cafe" | "poi_bar" | "poi_pub" | "poi_post_office"
  | "poi_place_of_worship" ->
      Float.max min_zoom 17.2
  | "poi_memorial" | "poi_major_memorial" | "poi_artwork" | "poi_information"
  | "poi_info_board" | "poi_fountain" | "poi_drinking_water" | "poi_toilets"
  | "poi_atm" | "poi_post_box" | "poi_recycling" | "poi_bicycle_parking"
  | "poi_subway_entrance" | "poi_picnic_site" | "poi_viewpoint" | "poi_tree"
  | "poi_holiday_rental" | "poi_barrier_bollard" | "poi_barrier_gate"
  | "poi_barrier_lift_gate" ->
      Float.max min_zoom 18.3
  | _ when is_poi name -> Float.max min_zoom 17.6
  | "road_minor" | "road_path" | "road_track" -> Float.max min_zoom 15.6
  | _ -> min_zoom
