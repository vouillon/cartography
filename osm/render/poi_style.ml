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
    c 1 "major_manor" brown "castle";
    c 1 "major_tower" grey "tower";
    c 1 "major_memorial" brown "monument";
    c 1 "attraction" brown "attraction";
    c 1 "stadium" leisure "stadium";
    c 1 "peak" landform "mountain";
    c 1 "viewpoint" ~unnamed:true brown "viewpoint";
    c 1 "townhall" brown "town-hall";
    c 1 "monument" brown "monument";
    c 2 "subway_station" transport "rail-metro";
    c 2 "tram_stop" transport "rail-light";
    c 2 "bus_station" transport "bus";
    c 2 "ferry" transport "ferry";
    c 2 "theatre" brown "theatre";
    c 2 "cinema" brown "cinema";
    c 2 "library" brown "library";
    c 2 "place_of_worship" grey "place-of-worship";
    c 2 "gallery" brown "art-gallery";
    c 2 "manor" brown "castle";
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
    c 2 "subway_entrance" transport "rail-metro";
    c 2 "memorial" brown "monument";
    c 2 "fuel" brown "fuel";
    c 2 "bicycle_shop" shop "bicycle";
    c 2 "bicycle_repair" ~unnamed:true ~icon_px:12. transport "bicycle";
    c 2 "alpine_hut" transport "alpine-hut";
    c 2 "camp_site" transport "campsite";
    c 2 "parking" ~unnamed:true ~icon_px:12. transport "parking";
    c 2 "information" ~unnamed:true brown "information";
    c 2 "saddle" landform "saddle";
    c 2 "waterfall" water "waterfall";
    c 2 "spring" ~unnamed:true ~icon_px:12. water "water";
    c 2 "ford" ~unnamed:true ~icon_px:11.5 water "water";
    c 2 "cave" ~unnamed:true landform "cave";
    c 2 "shelter" ~unnamed:true ~icon_px:12. brown "shelter";
    c 3 "restaurant" food "restaurant";
    c 3 "cafe" food "cafe";
    c 3 "fast_food" food "fast-food";
    c 3 "bar" food "bar";
    c 3 "bakery" shop "bakery";
    c 3 "food_shop" shop "shop";
    c 3 "bank" brown "bank";
    c 3 "atm" ~unnamed:true ~icon_px:12. brown "atm";
    c 3 "doctor" health "doctor";
    c 3 "bus_stop" ~icon_px:11.5 transport "bus";
    c 3 "toilets" ~unnamed:true ~icon_px:12. brown "toilet";
    c 3 "drinking_water" ~unnamed:true ~icon_px:12. transport "drinking-water";
    c 3 "kindergarten" brown "school";
    c 3 "bicycle_rental" transport "bicycle-share";
    c 3 "bicycle_parking" ~unnamed:true ~icon_px:11.5 transport
      "bicycle-parking";
    c 3 "car_rental" transport "car-rental";
    c 3 "charging_station" ~unnamed:true ~icon_px:12. transport
      "charging-station";
    c 3 "holiday_rental" transport "lodging";
    c 3 "fitness" leisure "pitch";
    c 3 "artwork" brown "art-gallery";
    c 3 "picnic_site" ~unnamed:true ~icon_px:12. leisure "campsite";
    c 3 "power_tower" ~unnamed:true ~icon_px:10. grey "power-tower";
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
      t "attraction"
        [
          ("tourism", "attraction");
          ("tourism", "theme_park");
          ("tourism", "zoo");
        ];
      t "stadium" [ ("leisure", "stadium") ];
      t "peak" [ ("natural", "peak"); ("natural", "volcano") ];
      t "viewpoint" [ ("tourism", "viewpoint") ];
      t "townhall" [ ("amenity", "townhall") ];
      t "monument"
        [
          ("historic", "monument");
          ("historic", "archaeological_site");
          ("historic", "ruins");
          ("man_made", "lighthouse");
        ];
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
      t "civic"
        [
          ("amenity", "courthouse");
          ("amenity", "community_centre");
          ("amenity", "prison");
          ("amenity", "embassy");
          ("office", "diplomatic");
        ];
      t "alpine_hut"
        [ ("tourism", "alpine_hut"); ("tourism", "wilderness_hut") ];
      t "camp_site" [ ("tourism", "camp_site"); ("tourism", "caravan_site") ];
      t "sports_centre"
        [
          ("leisure", "sports_centre");
          ("leisure", "water_park");
          ("leisure", "golf_course");
          ("leisure", "swimming_pool");
        ];
      t "parking" [ ("amenity", "parking") ];
      t "information" [ ("tourism", "information") ];
      t "gallery" [ ("tourism", "gallery") ];
      t "manor" [ ("historic", "manor") ];
      t "memorial"
        [
          ("historic", "memorial");
          ("historic", "wayside_cross");
          ("historic", "wayside_shrine");
        ];
      t "tower"
        [
          ("man_made", "tower");
          ("man_made", "water_tower");
          ("man_made", "windmill");
          ("man_made", "watermill");
        ];
      t "saddle" [ ("natural", "saddle"); ("mountain_pass", "yes") ];
      t "waterfall" [ ("natural", "waterfall"); ("waterway", "waterfall") ];
      t "spring" [ ("natural", "spring") ];
      t "ford"
        [ ("ford", "yes"); ("ford", "stepping_stones"); ("highway", "ford") ];
      t "cave" [ ("natural", "cave_entrance") ];
      t "picnic_site" [ ("tourism", "picnic_site") ];
      t "shelter" [ ("amenity", "shelter") ];
      t "restaurant" [ ("amenity", "restaurant") ];
      t "cafe" [ ("amenity", "cafe"); ("amenity", "ice_cream") ];
      t "fast_food" [ ("amenity", "fast_food") ];
      t "bar"
        [
          ("amenity", "bar");
          ("amenity", "pub");
          ("amenity", "biergarten");
          ("amenity", "nightclub");
        ];
      t "bakery" [ ("shop", "bakery"); ("shop", "pastry") ];
      t "bicycle_shop" [ ("shop", "bicycle") ];
      t "bank" [ ("amenity", "bank"); ("amenity", "bureau_de_change") ];
      t "atm" [ ("amenity", "atm") ];
      t "doctor"
        [
          ("amenity", "doctors");
          ("healthcare", "doctor");
          ("amenity", "dentist");
          ("amenity", "veterinary");
        ];
      t "bus_stop" [ ("highway", "bus_stop") ];
      t "toilets" [ ("amenity", "toilets") ];
      t "drinking_water" [ ("amenity", "drinking_water") ];
      t "kindergarten" [ ("amenity", "kindergarten"); ("amenity", "childcare") ];
      t "bicycle_rental" [ ("amenity", "bicycle_rental") ];
      t "bicycle_parking" [ ("amenity", "bicycle_parking") ];
      t "bicycle_repair" [ ("amenity", "bicycle_repair_station") ];
      t "car_rental" [ ("amenity", "car_rental"); ("amenity", "taxi") ];
      t "charging_station" [ ("amenity", "charging_station") ];
      t "holiday_rental" [ ("tourism", "apartment"); ("tourism", "chalet") ];
      t "fitness" [ ("leisure", "fitness_centre") ];
      t "artwork" [ ("tourism", "artwork") ];
      t "power_tower" [ ("power", "tower") ];
      t "barrier_gate"
        [
          ("barrier", "gate");
          ("barrier", "lift_gate");
          ("barrier", "swing_gate");
          ("barrier", "kissing_gate");
          ("barrier", "stile");
        ];
      t "barrier_bollard" [ ("barrier", "bollard") ];
      t "tree" [ ("natural", "tree") ];
    ]
  |> List.map (fun (k, v, cat) -> (k, v, index cat))

(* Shops of food sold to take away, in the category food_shop (any other shop is not a
   point of interest in this milestone). *)
let food_shops =
  [
    "butcher";
    "convenience";
    "greengrocer";
    "deli";
    "cheese";
    "seafood";
    "alcohol";
    "wine";
    "beverages";
    "chocolate";
    "confectionery";
    "frozen_food";
    "coffee";
    "tea";
    "farm";
    "organic";
    "general";
  ]

let food_shop = index "food_shop"
let information = index "information"
let parking = index "parking"
let sports_centre = index "sports_centre"
let rail_station = index "rail_station"
let subway_station = index "subway_station"
let peak = index "peak"
let saddle = index "saddle"
let toilets = index "toilets"
let drinking_water = index "drinking_water"
let charging_station = index "charging_station"
let shelter = index "shelter"
let bicycle_parking = index "bicycle_parking"
let bicycle_repair = index "bicycle_repair"
let attraction = index "attraction"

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
  t

let private_filtered cat =
  cat = toilets || cat = drinking_water || cat = charging_station
  || cat = shelter || cat = bicycle_parking || cat = bicycle_repair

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
     a visit: it stands when nothing more precise is known, and otherwise promotes the
     precise category to group 1 when it has a twin there. *)
  let best = ref (-1) and is_attraction = ref false in
  List.iter
    (fun (k, v) ->
      let cat =
        match Str_pair_tbl.find_opt by_pair (k, v) with
        | Some cat when cat = information -> (
            (* Boards, guideposts and maps are street furniture. *)
            match assoc "information" tags with
            | Some ("office" | "visitor_centre") -> cat
            | _ -> -1)
        | Some cat
          when cat = sports_centre && String.equal k "leisure"
               && String.equal v "swimming_pool" ->
            if not_public tags then -1 else cat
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
  if cat <> peak && cat <> saddle then name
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

let set_count = 2
let set_of_zoom z = if z >=. 17. then 1 else 0
let set_bounds = function 0 -> (neg_infinity, 17.) | _ -> (17., infinity)
let set_load_zoom = function 0 -> 0. | _ -> 16.5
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
