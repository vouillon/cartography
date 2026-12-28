open Map_format

type category = {
  name : string;
  group : int;
  colour : int;
  icon : string;
  unnamed : bool;
  icon_px : float;
  icon_halo_px : float;
}

(* Colours after OSM Carto: transport and accommodation blue, amenities and culture brown,
   health red, food and drink orange, shops purple, leisure green. *)
let transport = 0x0081c2
let brown = 0x734a08
let health = 0xbf0000
let food = 0xb05e00
let shop = 0x9a2f9a
let leisure = 0x0d7a52
let tree_green = 0x5a9e48
let landform = 0x6f4a1f
let grey = 0x4d4d4d
let water = 0x1f5f8b
let icon_px = 15.
let default_icon_halo_px = 1.5

let c ?(unnamed = false) ?(icon_px = icon_px)
    ?(icon_halo_px = default_icon_halo_px) group name colour icon =
  { name; group; colour; icon; unnamed; icon_px; icon_halo_px }

(* In each group, the rank of a category is its order here. In group 2: transport, then
   culture and landmarks, then services and lodging; a station before its entrances. *)
let categories =
  [|
    c 1 "rail_station" transport "rail";
    c 1 "airport" transport "airport";
    c 1 "hospital" health "hospital";
    c 1 "university" brown "college";
    c 1 "museum" brown "museum";
    c 1 "castle" brown "castle";
    (* Places of a more precise kind that are also tagged tourism=attraction (a
       cathedral, an opera house): shown as early as an attraction, with the icon of
       their kind ({!promoted}). *)
    c 1 "major_place_of_worship" grey "place-of-worship";
    c 1 "major_theatre" brown "theatre";
    c 1 "major_library" brown "library";
    c 1 "major_gallery" brown "art-gallery";
    c 1 "major_manor" brown "manor";
    c 1 "major_tower" grey "tower";
    c 1 "major_memorial" brown "memorial";
    c 1 "attraction" brown "attraction";
    c 1 "stadium" leisure "stadium";
    c 1 "peak" landform "mountain";
    c 1 "viewpoint" ~unnamed:true brown "viewpoint";
    c 1 "townhall" brown "town-hall";
    c 1 "monument" brown "monument";
    c 1 "volcano" landform "volcano";
    c 1 "lighthouse" ~unnamed:true brown "lighthouse";
    c 1 "ruins" brown "ruins";
    c 1 "archaeological_site" brown "archaeological-site";
    c 1 "zoo" leisure "zoo";
    c 1 "aquarium" leisure "aquarium";
    c 1 "theme_park" leisure "amusement-park";
    c 1 "observatory" brown "telescope";
    c 1 "beach" landform "beach";
    c 1 "marina" water "harbor";
    c 1 "aerialway_station" transport "aerialway";
    c 2 "subway_station" transport "rail-metro";
    c 2 "tram_stop" transport "rail-light";
    c 2 "bus_station" transport "bus";
    c 2 "ferry" transport "ferry";
    c 2 "theatre" brown "theatre";
    c 2 "cinema" brown "cinema";
    c 2 "library" brown "library";
    c 2 "place_of_worship" grey "place-of-worship";
    c 2 "gallery" brown "art-gallery";
    c 2 "manor" brown "manor";
    c 2 "tower" grey "tower";
    c 2 "school" brown "school";
    c 2 "pharmacy" health "pharmacy";
    c 2 "clinic" health "doctor";
    c 2 "police" brown "police";
    c 2 "fire_station" brown "fire-station";
    c 2 "post_office" brown "post";
    c 2 "supermarket" shop "grocery";
    c 2 "hotel" transport "lodging";
    c 2 "sports_centre" leisure "pitch";
    c 2 "civic" brown "town-hall";
    c 2 "subway_entrance" ~icon_px:11.5 transport "entrance";
    c 2 "memorial" brown "memorial";
    c 2 "fuel" brown "fuel";
    c 2 "bicycle_shop" shop "bicycle";
    c 2 "bicycle_repair" ~unnamed:true ~icon_px:12. transport "bicycle-repair";
    c 2 "alpine_hut" transport "alpine-hut";
    c 2 "camp_site" transport "campsite";
    c 2 "parking" ~unnamed:true ~icon_px:12. transport "parking";
    c 2 "information" ~unnamed:true brown "information";
    c 2 "saddle" landform "saddle";
    c 2 "waterfall" water "waterfall";
    c 2 "spring" ~unnamed:true ~icon_px:11.5 water "spring";
    c 2 "ford" ~unnamed:true ~icon_px:12. water "ford";
    c 2 "cave" ~unnamed:true landform "cave";
    c 2 "shelter" ~unnamed:true ~icon_px:12. brown "shelter";
    c 2 "worship_christian" grey "religious-christian";
    c 2 "worship_muslim" grey "religious-muslim";
    c 2 "worship_jewish" grey "religious-jewish";
    c 2 "worship_buddhist" grey "religious-buddhist";
    c 2 "water_tower" ~unnamed:true ~icon_px:12. grey "water-tower";
    c 2 "windmill" ~unnamed:true brown "windmill";
    c 2 "watermill" brown "watermill";
    c 2 "golf" leisure "golf";
    c 2 "swimming" water "swimming";
    c 2 "courthouse" brown "courthouse";
    c 2 "embassy" brown "embassy";
    c 2 "prison" brown "prison";
    c 2 "wayside_cross" ~unnamed:true ~icon_px:11.5 brown "wayside-cross";
    c 2 "caravan_site" ~unnamed:true transport "caravan-site";
    c 2 "hot_spring" ~unnamed:true water "hot-spring";
    c 2 "slipway" ~unnamed:true ~icon_px:12. water "slipway";
    c 3 "restaurant" food "restaurant";
    c 3 "cafe" food "cafe";
    c 3 "ice_cream" food "ice-cream";
    c 3 "fast_food" food "fast-food";
    c 3 "bar" food "bar";
    c 3 "pub" food "beer";
    c 3 "nightclub" food "nightclub";
    c 3 "bakery" shop "bakery";
    c 3 "convenience" shop "convenience";
    c 3 "butcher" shop "butcher";
    c 3 "greengrocer" shop "greengrocer";
    c 3 "alcohol_shop" shop "alcohol-shop";
    c 3 "confectionery" shop "confectionery";
    c 3 "seafood" shop "seafood";
    c 3 "food_shop" shop "shop";
    c 3 "bookshop" shop "bookshop";
    c 3 "outdoor_shop" shop "outdoor-shop";
    c 3 "sports_shop" shop "sports-shop";
    c 3 "clothes" shop "clothing-store";
    c 3 "hardware" shop "hardware";
    c 3 "hairdresser" shop "hairdresser";
    c 3 "florist" shop "florist";
    c 3 "optician" shop "optician";
    c 3 "laundry" shop "laundry";
    c 3 "gift" shop "gift";
    c 3 "bank" brown "bank";
    c 3 "atm" ~unnamed:true ~icon_px:12. brown "atm";
    c 3 "doctor" health "doctor";
    c 3 "dentist" health "dentist";
    c 3 "veterinary" health "veterinary";
    c 3 "bus_stop" ~icon_px:11.5 transport "bus";
    c 3 "toilets" ~unnamed:true ~icon_px:12. brown "toilet";
    c 3 "drinking_water" ~unnamed:true ~icon_px:12. transport "drinking-water";
    c 3 "kindergarten" brown "school";
    c 3 "bicycle_rental" transport "bicycle-share";
    c 3 "bicycle_parking" ~unnamed:true ~icon_px:11.5 transport
      "bicycle-parking";
    c 3 "car_rental" transport "car-rental";
    c 3 "taxi" ~unnamed:true ~icon_px:12. transport "taxi";
    c 3 "car_repair" brown "car-repair";
    c 3 "charging_station" ~unnamed:true ~icon_px:12. transport
      "charging-station";
    c 3 "holiday_rental" transport "chalet";
    c 3 "fitness" leisure "fitness-centre";
    c 3 "artwork" brown "artwork";
    c 3 "picnic_site" ~unnamed:true ~icon_px:12. leisure "picnic-site";
    c 3 "bbq" ~unnamed:true ~icon_px:12. leisure "bbq";
    c 3 "campfire" ~unnamed:true ~icon_px:12. leisure "campfire";
    c 3 "playground" ~unnamed:true ~icon_px:12. leisure "playground";
    c 3 "fountain" ~unnamed:true ~icon_px:11.5 water "fountain";
    c 3 "guidepost" ~unnamed:true ~icon_px:11. brown "guidepost";
    c 3 "info_board" ~unnamed:true ~icon_px:11. brown "info-board";
    c 3 "cairn" ~unnamed:true ~icon_px:11. landform "cairn";
    c 3 "hunting_stand" ~unnamed:true ~icon_px:11. brown "hunting-stand";
    c 3 "post_box" ~unnamed:true ~icon_px:11. brown "post-box";
    c 3 "recycling" ~unnamed:true ~icon_px:11.5 leisure "recycling";
    c 3 "power_tower" ~unnamed:true ~icon_px:10. grey "power-tower";
    c 3 "barrier_lift_gate" ~unnamed:true ~icon_px:11. grey "lift-gate";
    c 3 "barrier_stile" ~unnamed:true ~icon_px:10.5 grey "stile";
    c 3 "barrier_cycle" ~unnamed:true ~icon_px:11. grey "cycle-barrier";
    c 3 "barrier_cattle_grid" ~unnamed:true ~icon_px:11. grey "cattle-grid";
    c 3 "barrier_gate" ~unnamed:true ~icon_px:11. grey "gate";
    c 3 "barrier_bollard" ~unnamed:true ~icon_px:8.5 grey "bollard";
    c 3 "tree" ~unnamed:true ~icon_px:6.5 ~icon_halo_px:0.5 tree_green "tree";
  |]

let count = Array.length categories

let index name =
  let rec go i =
    if i = count then raise Not_found
    else if String.equal categories.(i).name name then i
    else go (i + 1)
  in
  go 0

(* (key, value, category). *)
let table =
  let t cat pairs = List.map (fun (k, v) -> (k, v, cat)) pairs in
  List.concat
    [
      t "rail_station" [ ("railway", "station"); ("railway", "halt") ];
      t "airport" [ ("aeroway", "aerodrome"); ("aeroway", "terminal") ];
      t "hospital" [ ("amenity", "hospital"); ("healthcare", "hospital") ];
      t "university" [ ("amenity", "university") ];
      t "museum" [ ("tourism", "museum") ];
      t "castle" [ ("historic", "castle") ];
      t "attraction" [ ("tourism", "attraction") ];
      t "zoo" [ ("tourism", "zoo") ];
      t "aquarium" [ ("tourism", "aquarium") ];
      t "theme_park" [ ("tourism", "theme_park") ];
      t "stadium" [ ("leisure", "stadium") ];
      t "peak" [ ("natural", "peak") ];
      t "volcano" [ ("natural", "volcano") ];
      t "viewpoint" [ ("tourism", "viewpoint") ];
      t "townhall" [ ("amenity", "townhall") ];
      t "monument" [ ("historic", "monument") ];
      t "lighthouse" [ ("man_made", "lighthouse") ];
      t "ruins" [ ("historic", "ruins") ];
      t "archaeological_site" [ ("historic", "archaeological_site") ];
      t "observatory" [ ("man_made", "observatory") ];
      t "beach" [ ("natural", "beach") ];
      t "marina" [ ("leisure", "marina") ];
      t "aerialway_station" [ ("aerialway", "station") ];
      t "subway_entrance" [ ("railway", "subway_entrance") ];
      t "tram_stop" [ ("railway", "tram_stop") ];
      t "bus_station" [ ("amenity", "bus_station") ];
      t "ferry" [ ("amenity", "ferry_terminal") ];
      t "school" [ ("amenity", "school"); ("amenity", "college") ];
      t "police" [ ("amenity", "police") ];
      t "fire_station" [ ("amenity", "fire_station") ];
      t "post_office" [ ("amenity", "post_office") ];
      t "pharmacy" [ ("amenity", "pharmacy") ];
      t "clinic" [ ("amenity", "clinic") ];
      t "supermarket"
        [
          ("shop", "supermarket");
          ("shop", "mall");
          ("shop", "department_store");
          ("amenity", "marketplace");
        ];
      t "hotel"
        [
          ("tourism", "hotel");
          ("tourism", "motel");
          ("tourism", "hostel");
          ("tourism", "guest_house");
        ];
      t "library" [ ("amenity", "library") ];
      t "theatre" [ ("amenity", "theatre"); ("amenity", "arts_centre") ];
      t "cinema" [ ("amenity", "cinema") ];
      t "place_of_worship"
        [ ("amenity", "place_of_worship"); ("historic", "church") ];
      t "fuel" [ ("amenity", "fuel") ];
      t "civic" [ ("amenity", "community_centre") ];
      t "courthouse" [ ("amenity", "courthouse") ];
      t "embassy" [ ("amenity", "embassy"); ("office", "diplomatic") ];
      t "prison" [ ("amenity", "prison") ];
      t "alpine_hut"
        [ ("tourism", "alpine_hut"); ("tourism", "wilderness_hut") ];
      t "camp_site" [ ("tourism", "camp_site") ];
      t "caravan_site" [ ("tourism", "caravan_site") ];
      t "sports_centre" [ ("leisure", "sports_centre") ];
      t "golf" [ ("leisure", "golf_course") ];
      t "swimming" [ ("leisure", "swimming_pool"); ("leisure", "water_park") ];
      t "parking" [ ("amenity", "parking") ];
      t "information" [ ("tourism", "information") ];
      t "gallery" [ ("tourism", "gallery") ];
      t "manor" [ ("historic", "manor") ];
      t "memorial" [ ("historic", "memorial"); ("historic", "wayside_shrine") ];
      t "wayside_cross" [ ("historic", "wayside_cross") ];
      t "tower" [ ("man_made", "tower") ];
      t "water_tower" [ ("man_made", "water_tower") ];
      t "windmill" [ ("man_made", "windmill") ];
      t "watermill" [ ("man_made", "watermill") ];
      t "saddle" [ ("natural", "saddle"); ("mountain_pass", "yes") ];
      t "waterfall" [ ("natural", "waterfall"); ("waterway", "waterfall") ];
      t "hot_spring" [ ("natural", "hot_spring") ];
      t "spring" [ ("natural", "spring") ];
      t "ford"
        [ ("ford", "yes"); ("ford", "stepping_stones"); ("highway", "ford") ];
      t "cave" [ ("natural", "cave_entrance") ];
      t "picnic_site" [ ("tourism", "picnic_site") ];
      t "bbq" [ ("amenity", "bbq") ];
      t "campfire" [ ("leisure", "firepit") ];
      t "playground" [ ("leisure", "playground") ];
      t "fountain" [ ("amenity", "fountain") ];
      t "cairn" [ ("man_made", "cairn") ];
      t "hunting_stand" [ ("amenity", "hunting_stand") ];
      t "post_box" [ ("amenity", "post_box") ];
      t "recycling" [ ("amenity", "recycling") ];
      t "slipway" [ ("leisure", "slipway") ];
      t "shelter" [ ("amenity", "shelter") ];
      t "restaurant" [ ("amenity", "restaurant") ];
      t "cafe" [ ("amenity", "cafe") ];
      t "ice_cream" [ ("amenity", "ice_cream") ];
      t "fast_food" [ ("amenity", "fast_food") ];
      t "bar" [ ("amenity", "bar") ];
      t "pub" [ ("amenity", "pub"); ("amenity", "biergarten") ];
      t "nightclub" [ ("amenity", "nightclub") ];
      t "bakery" [ ("shop", "bakery"); ("shop", "pastry") ];
      t "convenience" [ ("shop", "convenience") ];
      t "butcher" [ ("shop", "butcher") ];
      t "greengrocer" [ ("shop", "greengrocer") ];
      t "alcohol_shop" [ ("shop", "alcohol"); ("shop", "wine") ];
      t "confectionery" [ ("shop", "confectionery"); ("shop", "chocolate") ];
      t "seafood" [ ("shop", "seafood") ];
      t "bookshop" [ ("shop", "books") ];
      t "outdoor_shop" [ ("shop", "outdoor") ];
      t "sports_shop" [ ("shop", "sports") ];
      t "clothes" [ ("shop", "clothes"); ("shop", "shoes") ];
      t "hardware" [ ("shop", "hardware"); ("shop", "doityourself") ];
      t "hairdresser" [ ("shop", "hairdresser") ];
      t "florist" [ ("shop", "florist"); ("shop", "garden_centre") ];
      t "optician" [ ("shop", "optician") ];
      t "laundry" [ ("shop", "laundry"); ("shop", "dry_cleaning") ];
      t "gift" [ ("shop", "gift"); ("shop", "souvenir") ];
      t "bicycle_shop" [ ("shop", "bicycle") ];
      t "bank" [ ("amenity", "bank"); ("amenity", "bureau_de_change") ];
      t "atm" [ ("amenity", "atm") ];
      t "doctor" [ ("amenity", "doctors"); ("healthcare", "doctor") ];
      t "dentist" [ ("amenity", "dentist"); ("healthcare", "dentist") ];
      t "veterinary" [ ("amenity", "veterinary") ];
      t "bus_stop" [ ("highway", "bus_stop") ];
      t "toilets" [ ("amenity", "toilets") ];
      t "drinking_water" [ ("amenity", "drinking_water") ];
      t "kindergarten" [ ("amenity", "kindergarten"); ("amenity", "childcare") ];
      t "bicycle_rental" [ ("amenity", "bicycle_rental") ];
      t "bicycle_parking" [ ("amenity", "bicycle_parking") ];
      t "bicycle_repair" [ ("amenity", "bicycle_repair_station") ];
      t "car_rental" [ ("amenity", "car_rental") ];
      t "taxi" [ ("amenity", "taxi") ];
      t "car_repair" [ ("shop", "car_repair"); ("amenity", "car_wash") ];
      t "charging_station" [ ("amenity", "charging_station") ];
      t "holiday_rental" [ ("tourism", "apartment"); ("tourism", "chalet") ];
      t "fitness" [ ("leisure", "fitness_centre") ];
      t "artwork" [ ("tourism", "artwork") ];
      t "power_tower" [ ("power", "tower") ];
      t "barrier_lift_gate" [ ("barrier", "lift_gate") ];
      t "barrier_stile" [ ("barrier", "stile") ];
      t "barrier_cycle" [ ("barrier", "cycle_barrier") ];
      t "barrier_cattle_grid" [ ("barrier", "cattle_grid") ];
      t "barrier_gate"
        [
          ("barrier", "gate");
          ("barrier", "swing_gate");
          ("barrier", "kissing_gate");
        ];
      t "barrier_bollard" [ ("barrier", "bollard") ];
      t "tree" [ ("natural", "tree") ];
    ]
  |> List.map (fun (k, v, cat) -> (k, v, index cat))

(* Remaining food shops sold to take away without a dedicated icon. *)
let food_shops =
  [
    "deli";
    "cheese";
    "beverages";
    "frozen_food";
    "coffee";
    "tea";
    "farm";
    "organic";
    "general";
  ]

let food_shop = index "food_shop"
let information = index "information"
let guidepost = index "guidepost"
let info_board = index "info_board"
let parking = index "parking"
let swimming = index "swimming"
let rail_station = index "rail_station"
let subway_station = index "subway_station"
let place_of_worship = index "place_of_worship"
let worship_christian = index "worship_christian"
let worship_muslim = index "worship_muslim"
let worship_jewish = index "worship_jewish"
let worship_buddhist = index "worship_buddhist"
let peak = index "peak"
let volcano = index "volcano"
let saddle = index "saddle"
let toilets = index "toilets"
let drinking_water = index "drinking_water"
let charging_station = index "charging_station"
let shelter = index "shelter"
let bicycle_parking = index "bicycle_parking"
let bicycle_repair = index "bicycle_repair"
let bbq = index "bbq"
let campfire = index "campfire"
let playground = index "playground"
let fountain = index "fountain"
let recycling = index "recycling"
let slipway = index "slipway"
let caravan_site = index "caravan_site"
let hot_spring = index "hot_spring"
let attraction = index "attraction"
let tree = index "tree"

(* The category of group 1 standing for a category that is also an attraction. *)
let promoted =
  let t = Array.make count (-1) in
  List.iter
    (fun name -> t.(index name) <- index ("major_" ^ name))
    [
      "place_of_worship";
      "theatre";
      "library";
      "gallery";
      "manor";
      "tower";
      "memorial";
    ];
  let major_worship = index "major_place_of_worship" in
  List.iter
    (fun c -> t.(c) <- major_worship)
    [ worship_christian; worship_muslim; worship_jewish; worship_buddhist ];
  t

let private_filtered cat =
  cat = toilets || cat = drinking_water || cat = charging_station
  || cat = shelter || cat = bicycle_parking || cat = bicycle_repair
  || cat = swimming || cat = bbq || cat = campfire || cat = playground
  || cat = fountain || cat = recycling || cat = slipway || cat = caravan_site
  || cat = hot_spring

module Str_pair_tbl = Hashtbl.Make (struct
  type t = string * string

  let equal (k1, v1) (k2, v2) = String.equal k1 k2 && String.equal v1 v2
  let hash (k, v) = String.hash k * 31 lxor String.hash v
end)

module Int_tbl = Hashtbl.Make (Int)

let by_pair : int Str_pair_tbl.t =
  let h = Str_pair_tbl.create 256 in
  List.iter
    (fun (k, v, cat) ->
      if not (Str_pair_tbl.mem h (k, v)) then Str_pair_tbl.add h (k, v) cat)
    table;
  h

let rec assoc (key : string) = function
  | [] -> None
  | (k, v) :: rest -> if String.equal k key then Some v else assoc key rest

let not_public tags =
  match assoc "access" tags with
  | Some ("private" | "customers" | "no" | "permit" | "delivery") -> true
  | _ -> false

let better a b =
  (* The least group, then the least index. *)
  if b < 0 then true
  else
    let ga = categories.(a).group and gb = categories.(b).group in
    ga < gb || (ga = gb && a < b)

let classify ~named tags =
  (* [best]: the best category but [attraction], which only says that a place is worth
     a visit: it stands when nothing more precise is known, and otherwise (but for a tree) promotes the
     precise category to group 1 when it has a twin there. *)
  let best = ref (-1) and is_attraction = ref false in
  List.iter
    (fun (k, v) ->
      let cat =
        match Str_pair_tbl.find_opt by_pair (k, v) with
        | Some cat when cat = information -> (
            match assoc "information" tags with
            | Some ("office" | "visitor_centre") -> cat
            | Some "guidepost" -> guidepost
            | Some ("board" | "map") -> info_board
            | _ -> -1)
        | Some cat when cat = place_of_worship -> (
            match assoc "religion" tags with
            | Some "christian" -> worship_christian
            | Some "muslim" -> worship_muslim
            | Some "jewish" -> worship_jewish
            | Some "buddhist" -> worship_buddhist
            | _ -> cat)
        | Some cat when cat = rail_station -> (
            match assoc "station" tags with
            | Some "subway" -> subway_station
            | _ -> cat)
        | Some cat when cat = shelter -> (
            if not_public tags then -1
            else
              match assoc "shelter_type" tags with
              | Some
                  ( "public_transport" | "shopping_cart" | "cycle_shed"
                  | "bicycle_shelter" ) ->
                  -1
              | _ -> cat)
        | Some cat when private_filtered cat ->
            if not_public tags then -1 else cat
        | Some cat -> cat
        | None ->
            if String.equal k "shop" && List.exists (String.equal v) food_shops
            then food_shop
            else -1
      in
      if cat = attraction then is_attraction := true
      else if cat >= 0 && better cat !best then best := cat)
    tags;
  let cat =
    if not !is_attraction then !best
    else if !best < 0 then attraction
      (* A remarkable tree is still a tree, drawn as the others, with its name. *)
    else if !best = tree then tree
    else if categories.(!best).group = 1 then !best
    else if promoted.(!best) >= 0 then promoted.(!best)
    else attraction
  in
  if cat < 0 || named then cat
  else if not categories.(cat).unnamed then -1
  else if cat = parking && not_public tags then -1
  else cat

module C = Engine.Slice.String_list_codes

(* Compact open-addressing int set for O(1) memory (independent of dictionary size)
   and L1-resident tag checks on every domain. *)
type int_set = { is_keys : int array; is_mask : int }

let empty_int_set = { is_keys = [| -1 |]; is_mask = 0 }

let make_int_set xs =
  let n = List.length xs in
  if n = 0 then empty_int_set
  else
    let cap =
      let rec go c = if c >= max 16 (n * 4) then c else go (c lsl 1) in
      go 16
    in
    let mask = cap - 1 in
    let keys = Array.make cap (-1) in
    List.iter
      (fun k ->
        if k >= 0 then
          let h = (k lxor (k lsr 16) * 0x45d9f3b) lsr 12 in
          let rec ins slot =
            let cur = Array.unsafe_get keys slot in
            if cur = -1 then Array.unsafe_set keys slot k
            else if cur = k then ()
            else ins ((slot + 1) land mask)
          in
          ins (h land mask))
      xs;
    { is_keys = keys; is_mask = mask }

let[@inline always] int_set_mem s k =
  let keys = s.is_keys and mask = s.is_mask in
  let h = (k lxor (k lsr 16) * 0x45d9f3b) lsr 12 in
  let rec go slot =
    let cur = Array.unsafe_get keys slot in
    if cur = k then true
    else if cur = -1 then false
    else go ((slot + 1) land mask)
  in
  go (h land mask)

type compiled_poi = {
  k_dict : C.dict_key;
  k_size : int;
  v_dict : C.dict_key;
  v_size : int;
  k_shop : int;
  key_set : int_set;
  pair_set : int_set;
}

let compile_cache : compiled_poi option Domain.DLS.key =
  Domain.DLS.new_key (fun () -> None)

type int_map = { im_keys : int array; im_vals : int array; im_mask : int }

let empty_int_map = { im_keys = [| -1 |]; im_vals = [| -1 |]; im_mask = 0 }

let make_int_map xs =
  let n = List.length xs in
  if n = 0 then empty_int_map
  else
    let cap =
      let rec go c = if c >= max 16 (n * 4) then c else go (c lsl 1) in
      go 16
    in
    let mask = cap - 1 in
    let keys = Array.make cap (-1) and vals = Array.make cap (-1) in
    List.iter
      (fun (k, v) ->
        if k >= 0 then
          let h = (k lxor (k lsr 16) * 0x45d9f3b) lsr 12 in
          let rec ins slot =
            let cur = Array.unsafe_get keys slot in
            if cur = -1 then begin
              Array.unsafe_set keys slot k;
              Array.unsafe_set vals slot v
            end
            else if cur = k then ()
            else ins ((slot + 1) land mask)
          in
          ins (h land mask))
      xs;
    { im_keys = keys; im_vals = vals; im_mask = mask }

let[@inline always] int_map_find m k =
  let keys = m.im_keys and mask = m.im_mask in
  let h = (k lxor (k lsr 16) * 0x45d9f3b) lsr 12 in
  let rec go slot =
    let cur = Array.unsafe_get keys slot in
    if cur = k then Array.unsafe_get m.im_vals slot
    else if cur = -1 then -1
    else go ((slot + 1) land mask)
  in
  go (h land mask)

type compiled_classifier = {
  cc_k_dict : C.dict_key;
  cc_k_size : int;
  cc_v_dict : C.dict_key;
  cc_v_size : int;
  cc_key_set : int_set;
  cc_pair_map : int_map;
  cc_k_info : int;
  cc_k_religion : int;
  cc_k_station : int;
  cc_k_access : int;
  cc_k_shelter_type : int;
  cc_v_office : int;
  cc_v_visitor_centre : int;
  cc_v_guidepost : int;
  cc_v_board : int;
  cc_v_map : int;
  cc_v_christian : int;
  cc_v_muslim : int;
  cc_v_jewish : int;
  cc_v_buddhist : int;
  cc_v_subway : int;
  cc_v_np_private : int;
  cc_v_np_customers : int;
  cc_v_np_no : int;
  cc_v_np_permit : int;
  cc_v_np_delivery : int;
  cc_v_sh_pt : int;
  cc_v_sh_sc : int;
  cc_v_sh_cs : int;
  cc_v_sh_bs : int;
}

let classifier_cache : compiled_classifier option Domain.DLS.key =
  Domain.DLS.new_key (fun () -> None)

let compile_classifier ~keys:kc ~values:vc =
  let d =
    match Domain.DLS.get classifier_cache with
    | Some d
      when C.same_dict_key d.cc_k_dict kc
           && d.cc_k_size = C.dict_size kc
           && C.same_dict_key d.cc_v_dict vc
           && d.cc_v_size = C.dict_size vc ->
        d
    | _ ->
        let ks = ref [] and ps = ref [] in
        List.iter
          (fun (k, v, cat) ->
            let a = C.find_code kc k and b = C.find_code vc v in
            if a >= 0 && b >= 0 then begin
              ks := a :: !ks;
              ps := ((a lsl 31) lor b, cat) :: !ps
            end)
          table;
        let k_shop = C.find_code kc "shop" in
        if k_shop >= 0 then
          List.iter
            (fun v ->
              let b = C.find_code vc v in
              if b >= 0 then begin
                ks := k_shop :: !ks;
                ps := ((k_shop lsl 31) lor b, food_shop) :: !ps
              end)
            food_shops;
        (* Preserve first-match priority of [table] before [food_shops]. *)
        let ps = List.rev !ps in
        let fk = C.find_code kc and fv = C.find_code vc in
        let d =
          {
            cc_k_dict = C.dict_key kc;
            cc_k_size = C.dict_size kc;
            cc_v_dict = C.dict_key vc;
            cc_v_size = C.dict_size vc;
            cc_key_set = make_int_set !ks;
            cc_pair_map = make_int_map ps;
            cc_k_info = fk "information";
            cc_k_religion = fk "religion";
            cc_k_station = fk "station";
            cc_k_access = fk "access";
            cc_k_shelter_type = fk "shelter_type";
            cc_v_office = fv "office";
            cc_v_visitor_centre = fv "visitor_centre";
            cc_v_guidepost = fv "guidepost";
            cc_v_board = fv "board";
            cc_v_map = fv "map";
            cc_v_christian = fv "christian";
            cc_v_muslim = fv "muslim";
            cc_v_jewish = fv "jewish";
            cc_v_buddhist = fv "buddhist";
            cc_v_subway = fv "subway";
            cc_v_np_private = fv "private";
            cc_v_np_customers = fv "customers";
            cc_v_np_no = fv "no";
            cc_v_np_permit = fv "permit";
            cc_v_np_delivery = fv "delivery";
            cc_v_sh_pt = fv "public_transport";
            cc_v_sh_sc = fv "shopping_cart";
            cc_v_sh_cs = fv "cycle_shed";
            cc_v_sh_bs = fv "bicycle_shelter";
          }
        in
        Domain.DLS.set classifier_cache (Some d);
        d
  in
  let key_set = d.cc_key_set and pair_map = d.cc_pair_map in
  let assoc_first k0 k1 v0 key_code =
    if key_code < 0 then -1
    else
      let rec go j =
        if j >= k1 then -1
        else if C.code kc j = key_code then C.code vc (v0 + (j - k0))
        else go (j + 1)
      in
      go k0
  in
  let is_not_public k0 k1 v0 =
    let v = assoc_first k0 k1 v0 d.cc_k_access in
    v >= 0
    && (v = d.cc_v_np_private || v = d.cc_v_np_customers || v = d.cc_v_np_no
      || v = d.cc_v_np_permit || v = d.cc_v_np_delivery)
  in
  fun ~named row ->
    let k0 = C.row_start kc row
    and k1 = C.row_end kc row
    and v0 = C.row_start vc row in
    let best = ref (-1) and is_attraction = ref false in
    let np_cache = ref (-1) in
    let not_public () =
      let c = !np_cache in
      if c >= 0 then c = 1
      else
        let r = is_not_public k0 k1 v0 in
        np_cache := if r then 1 else 0;
        r
    in
    for j = k0 to k1 - 1 do
      let k = C.code kc j in
      if k >= 0 && int_set_mem key_set k then
        let raw =
          int_map_find pair_map ((k lsl 31) lor C.code vc (v0 + (j - k0)))
        in
        if raw >= 0 then begin
          let cat =
            if raw = information then
              let iv = assoc_first k0 k1 v0 d.cc_k_info in
              if iv < 0 then -1
              else if iv = d.cc_v_office || iv = d.cc_v_visitor_centre then raw
              else if iv = d.cc_v_guidepost then guidepost
              else if iv = d.cc_v_board || iv = d.cc_v_map then info_board
              else -1
            else if raw = place_of_worship then
              let rv = assoc_first k0 k1 v0 d.cc_k_religion in
              if rv < 0 then raw
              else if rv = d.cc_v_christian then worship_christian
              else if rv = d.cc_v_muslim then worship_muslim
              else if rv = d.cc_v_jewish then worship_jewish
              else if rv = d.cc_v_buddhist then worship_buddhist
              else raw
            else if raw = rail_station then
              let sv = assoc_first k0 k1 v0 d.cc_k_station in
              if sv >= 0 && sv = d.cc_v_subway then subway_station else raw
            else if raw = shelter then
              if not_public () then -1
              else
                let sv = assoc_first k0 k1 v0 d.cc_k_shelter_type in
                if
                  sv >= 0
                  && (sv = d.cc_v_sh_pt || sv = d.cc_v_sh_sc
                    || sv = d.cc_v_sh_cs || sv = d.cc_v_sh_bs)
                then -1
                else raw
            else if private_filtered raw then if not_public () then -1 else raw
            else raw
          in
          if cat = attraction then is_attraction := true
          else if cat >= 0 && better cat !best then best := cat
        end
    done;
    let cat_named =
      if not !is_attraction then !best
      else if !best < 0 then attraction
      else if !best = tree then tree
      else if categories.(!best).group = 1 then !best
      else if promoted.(!best) >= 0 then promoted.(!best)
      else attraction
    in
    let cat =
      if cat_named < 0 || named then cat_named
      else if not categories.(cat_named).unnamed then -1
      else if cat_named = parking && not_public () then -1
      else cat_named
    in
    (cat, cat_named)

type compiled_tree_detail = {
  td_k_dict : C.dict_key;
  td_k_size : int;
  td_k_leaf_type : int;
  td_k_genus : int;
  td_k_species : int;
  td_k_crown : int;
  td_k_circ : int;
  td_k_trunk : int;
  td_k_height : int;
}

let tree_detail_cache : compiled_tree_detail option Domain.DLS.key =
  Domain.DLS.new_key (fun () -> None)

let default_tree_detail =
  let kind = Trees.kind ~leaf_type:None ~genus:None ~species:None in
  Trees.code kind
    (Trees.crown ~crown:None ~circumference:None ~trunk:None ~height:None
       ~conifer:false)

let compile_tree_detail ~keys:kc ~values:vc =
  let d =
    match Domain.DLS.get tree_detail_cache with
    | Some d when C.same_dict_key d.td_k_dict kc && d.td_k_size = C.dict_size kc
      ->
        d
    | _ ->
        let fk = C.find_code kc in
        let d =
          {
            td_k_dict = C.dict_key kc;
            td_k_size = C.dict_size kc;
            td_k_leaf_type = fk "leaf_type";
            td_k_genus = fk "genus";
            td_k_species = fk "species";
            td_k_crown = fk "diameter_crown";
            td_k_circ = fk "circumference";
            td_k_trunk = fk "diameter";
            td_k_height = fk "height";
          }
        in
        Domain.DLS.set tree_detail_cache (Some d);
        d
  in
  fun row ->
    let k0 = C.row_start kc row
    and k1 = C.row_end kc row
    and v0 = C.row_start vc row in
    let c_lt = ref (-1)
    and c_gen = ref (-1)
    and c_sp = ref (-1)
    and c_cr = ref (-1)
    and c_ci = ref (-1)
    and c_tr = ref (-1)
    and c_ht = ref (-1) in
    let any = ref false in
    for j = k0 to k1 - 1 do
      let k = C.code kc j in
      if k >= 0 then
        begin if k = d.td_k_leaf_type && !c_lt < 0 then (
          c_lt := C.code vc (v0 + (j - k0));
          any := true)
        else if k = d.td_k_genus && !c_gen < 0 then (
          c_gen := C.code vc (v0 + (j - k0));
          any := true)
        else if k = d.td_k_species && !c_sp < 0 then (
          c_sp := C.code vc (v0 + (j - k0));
          any := true)
        else if k = d.td_k_crown && !c_cr < 0 then (
          c_cr := C.code vc (v0 + (j - k0));
          any := true)
        else if k = d.td_k_circ && !c_ci < 0 then (
          c_ci := C.code vc (v0 + (j - k0));
          any := true)
        else if k = d.td_k_trunk && !c_tr < 0 then (
          c_tr := C.code vc (v0 + (j - k0));
          any := true)
        else if k = d.td_k_height && !c_ht < 0 then (
          c_ht := C.code vc (v0 + (j - k0));
          any := true)
        end
    done;
    if not !any then default_tree_detail
    else
      let opt c = if c < 0 then None else Some (C.get_string vc c) in
      let kind =
        Trees.kind ~leaf_type:(opt !c_lt) ~genus:(opt !c_gen)
          ~species:(opt !c_sp)
      in
      Trees.code kind
        (Trees.crown ~crown:(opt !c_cr) ~circumference:(opt !c_ci)
           ~trunk:(opt !c_tr) ~height:(opt !c_ht)
           ~conifer:
             (match kind with
             | Conifer -> true
             | Unknown | Broadleaved -> false))

let compile ~keys:kc ~values:vc =
  let d =
    match Domain.DLS.get compile_cache with
    | Some d
      when C.same_dict_key d.k_dict kc
           && d.k_size = C.dict_size kc
           && C.same_dict_key d.v_dict vc
           && d.v_size = C.dict_size vc ->
        d
    | _ ->
        let k_size = C.dict_size kc in
        let ks = ref [] and ps = ref [] in
        List.iter
          (fun (k, v, _) ->
            let a = C.find_code kc k and b = C.find_code vc v in
            if a >= 0 && b >= 0 then begin
              ks := a :: !ks;
              ps := ((a lsl 31) lor b) :: !ps
            end)
          table;
        let k_shop = C.find_code kc "shop" in
        let d =
          {
            k_dict = C.dict_key kc;
            k_size;
            v_dict = C.dict_key vc;
            v_size = C.dict_size vc;
            k_shop;
            key_set = make_int_set !ks;
            pair_set = make_int_set !ps;
          }
        in
        Domain.DLS.set compile_cache (Some d);
        d
  in
  let k_shop = d.k_shop and key_set = d.key_set and pair_set = d.pair_set in
  fun row ->
    let k0 = C.row_start kc row
    and k1 = C.row_end kc row
    and v0 = C.row_start vc row in
    let rec go j =
      if j >= k1 then false
      else
        let k = C.code kc j in
        if k = k_shop && k_shop >= 0 then true
        else if
          k >= 0 && int_set_mem key_set k
          && int_set_mem pair_set ((k lsl 31) lor C.code vc (v0 + (j - k0)))
        then true
        else go (j + 1)
    in
    go k0

let unnamed_parking_m2 = 2500.

let large_parking ~area_m2 ~lat =
  let c = Float.cos (float lat *. 1e-7 *. Float.pi /. 180.) in
  area_m2 *. c *. c >=. unnamed_parking_m2

let format_ele tags =
  match
    Option.bind (assoc "ele" tags) (fun s ->
        float_of_string_opt (String.trim s))
  with
  | Some e when Float.is_finite e -> Printf.sprintf "%.0f m" (Float.round e)
  | _ -> ""

let label_text ~cat ~name tags =
  if cat <> peak && cat <> volcano && cat <> saddle then name
  else
    match (name, format_ele tags) with
    | "", e -> e
    | n, "" -> n
    | n, e -> Printf.sprintf "%s (%s)" n e

let group_zoom = function 1 -> 14. | 2 -> 15.5 | _ -> 17.

(* The size term: 1,000 a doubling of the area on the ground from 1,000 square metres,
   at most 6,000 (64,000 square metres). Until December 17, 2026, [16 log2] of the area
   in square Mercator metres, at most 499: within its rank, and a large building came
   after a node of a category ranked before it that it holds (the Opéra Garnier after
   its library-museum, a node inside it). The term lets an area pass up to six ranks of
   its group: from 2,000 square metres, one; 8,000, three; 64,000, six (the Opéra,
   10,200 square metres: 3,350, its library-museum's rank and 350 more). *)
let size_unit = 1000.
let size_from_m2 = 1000.
let size_max = 6000

let cat_rank =
  Array.init count (fun cat ->
      let g = categories.(cat).group in
      let first = ref cat in
      while !first > 0 && categories.(!first - 1).group = g do
        decr first
      done;
      cat - !first)

let priority ~cat ~group ~named ~ground_m2 =
  let rank = Array.unsafe_get cat_rank cat in
  let size =
    if ground_m2 >. size_from_m2 then
      min size_max
        (int_of_float (size_unit *. Float.log2 (ground_m2 /. size_from_m2)))
    else 0
  in
  900_000 - (group * 100_000) - (rank * 1_000)
  + (if named then 500 else 0)
  + size

(* ---- Landmarks ---- *)

let airport = index "airport"

let is_landmark cat =
  cat = peak || cat = volcano || cat = saddle || cat = rail_station
  || cat = airport

let elevation tags =
  match
    Option.bind (assoc "ele" tags) (fun s ->
        float_of_string_opt (String.trim s))
  with
  | Some e when e >. 0. && e <. 9000. -> Some e
  | _ -> None

(* Of a pass and of a main station, above any other of their category. *)
let pass_detail = 250
let main_station = 300
let iata_airport = 300
let icao_airport = 100

(* How much is known of an element: few tags, a small place. *)
let known tags = min 99 (2 * List.length tags)
let has k tags = Option.is_some (assoc k tags)

(* Metres a unit of the detail: 9,000 metres and 5,900 fit. *)
let summit_step = Map_format.Summits.step
let pass_step = 24.

let landmark_detail ~cat tags =
  if cat = peak || cat = volcano then
    match elevation tags with
    | None -> 0
    | Some e -> 1 + int_of_float (e /. summit_step)
  else if cat = saddle then
    let height =
      match elevation tags with
      | None -> 0
      | Some e -> 1 + min 247 (int_of_float (e /. pass_step))
    in
    match assoc "mountain_pass" tags with
    | Some "yes" when height > 0 -> pass_detail + height
    | _ -> height
  else if cat = rail_station then
    match (assoc "railway" tags, assoc "station" tags) with
    | Some "station", (None | Some "train") ->
        known tags + if has "wikidata" tags then main_station else 100
    | _ -> 0
  else if
    not (Option.equal String.equal (assoc "aeroway" tags) (Some "aerodrome"))
  then 0
  else
    known tags
    +
    if has "iata" tags then iata_airport
    else if has "icao" tags then icao_airport
    else 0

let first_landmark_zoom = 10.

let landmark_zooms ~cat ~detail =
  let latest = group_zoom categories.(cat).group in
  (* However isolated, a low hill is no landmark of a whole region. *)
  let by_height z step height =
    let e = float (height - 1) *. step in
    if e >=. 980. then z else if e >=. 480. then z +. 1. else z +. 2.
  in
  let floor =
    if cat = peak || cat = volcano then
      if detail > 0 then by_height 10.5 summit_step detail else latest
    else if cat = saddle then
      if detail > pass_detail then by_height 11. pass_step (detail - pass_detail)
      else if detail > 0 then 13.
      else latest
    else if cat = rail_station then
      if detail >= main_station then 12. else if detail > 0 then 13. else latest
    else if detail >= iata_airport then first_landmark_zoom
    else if detail >= icao_airport then 12.
    else if detail > 0 then 13.
    else latest
  in
  let latest =
    if cat = saddle && detail > pass_detail then 14.
    else if cat = airport && detail >= iata_airport then 12.
    else latest
  in
  (floor, latest)

let detail ~cat tags =
  if is_landmark cat then landmark_detail ~cat tags
  else if cat = tree then
    let v key = Poly.List.assoc_opt key tags in
    let leaf_type = v "leaf_type"
    and genus = v "genus"
    and species = v "species" in
    let kind = Trees.kind ~leaf_type ~genus ~species in
    Trees.code kind
      (Trees.crown ~crown:(v "diameter_crown")
         ~circumference:(v "circumference") ~trunk:(v "diameter")
         ~height:(v "height")
         ~conifer:
           (match kind with Conifer -> true | Unknown | Broadleaved -> false))
  else 0

let set_count = 2
let set_of_zoom z = if z >=. 17. then 1 else 0
let set_bounds = function 0 -> (neg_infinity, 17.) | _ -> (17., infinity)
let set_load_zoom = function 1 -> 16.5 | _ -> 0.
let icons = Poi_icons.icons

let icon_index name =
  let n = Array.length icons in
  let rec go i =
    if i = n then raise Not_found
    else
      let nm, _, _ = icons.(i) in
      if String.equal nm name then i else go (i + 1)
  in
  go 0

let icon_halo_px = default_icon_halo_px
let gap_px = 1.
let class_icons () = Array.map (fun c -> icon_index c.icon) categories

module Str_tbl = Hashtbl.Make (String)

let manifest_icons () =
  let tbl : int Str_tbl.t = Str_tbl.create 64 in
  let out = ref [] in
  let next = ref 0 in
  let class_icon =
    Array.map
      (fun (c : category) ->
        let icon_name =
          if c.icon_px =. icon_px && c.icon_halo_px =. icon_halo_px then c.icon
          else Printf.sprintf "%s_%.0f" c.icon (c.icon_px *. 10.)
        in
        match Str_tbl.find_opt tbl icon_name with
        | Some i -> i
        | None ->
            let i = !next in
            incr next;
            Str_tbl.add tbl icon_name i;
            let _, (x, y, w, h), path = icons.(icon_index c.icon) in
            let entry : Map_manifest.icon =
              {
                icon_name;
                view =
                  {
                    Map_chunk.min_x = x;
                    min_y = y;
                    max_x = x +. w;
                    max_y = y +. h;
                  };
                path;
                icon_px = c.icon_px;
                icon_halo_px = c.icon_halo_px;
              }
            in
            out := entry :: !out;
            i)
      categories
  in
  (Array.of_list (List.rev !out), class_icon)

let hex c =
  let f k = float ((c lsr k) land 0xff) /. 255. in
  { Map_pack.r = f 16; g = f 8; b = f 0; a = 1. }

let size_px = 11.
let halo_px = 1.5
let padding_px = 1.

let styles () =
  Array.map
    (fun c ->
      {
        Map_labels.name = "poi_" ^ c.name;
        placement = Point;
        size_px;
        bold = false;
        italic = false;
        colour = hex c.colour;
        halo = { Map_pack.r = 1.; g = 1.; b = 1.; a = 0.9 };
        halo_px;
        repeat_px = 0.;
        max_angle = 45.;
        padding_px;
        uppercase = false;
        tracking_px = 0.;
        wrap_chars = Label_place.wrap_chars;
        offset_px = 0.;
        shield = None;
      })
    categories

let utf8_length s =
  let len = String.length s in
  let n = ref 0 in
  for i = 0 to len - 1 do
    if Char.code (String.unsafe_get s i) land 0xc0 <> 0x80 then incr n
  done;
  !n

let reach_px ~cat ~text =
  let px =
    if cat >= 0 && cat < count then categories.(cat).icon_px else icon_px
  in
  let halo =
    if cat >= 0 && cat < count then categories.(cat).icon_halo_px
    else icon_halo_px
  in
  let icon = px +. (2. *. halo) in
  let text_w =
    if String.equal text "" then 0.
    else
      gap_px
      +. (0.62 *. size_px *. float (utf8_length text))
      +. (2. *. halo_px) +. 2.
  in
  ( (icon /. 2.) +. text_w +. padding_px +. 2.,
    (Float.max icon ((size_px *. 1.5) +. (2. *. halo_px) +. 2.) /. 2.)
    +. padding_px +. 1. )
