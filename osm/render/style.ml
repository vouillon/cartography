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
  | Is (key, values) -> (
      match assoc_str key tags with Some v -> mem_str v values | None -> false)
  | Has key -> (
      match assoc_str key tags with
      | Some v -> not (String.equal v "no")
      | None -> false)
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
let in_tunnel = is "tunnel" [ "yes"; "culvert"; "building_passage"; "flooded" ]
let minor_service = is "service" [ "parking_aisle"; "driveway" ]
let rail_service_tag = is "service" [ "spur"; "siding"; "yard"; "crossover" ]

(* The ways closed to all, by the rule of the routing profiles (Osm_base.Access).
   access=no or private often comes with keys that open the way to some all the same: more
   than half of the paths with access=no in France are open on foot. *)
module Access = Osm_base.Access

let closed_to keys tags =
  match Access.decision (fun k -> assoc_str k tags) keys with
  | Some false -> true
  | Some true | None -> false

let closed_path tags =
  closed_to Access.foot tags && closed_to Access.bicycle tags

(* A road closed to the cars only (motor_vehicle=no) is not private. *)
let closed_road tags = closed_to Access.car tags && closed_to [ "access" ] tags

let unpaved_surface_values =
  [
    "unpaved";
    "gravel";
    "dirt";
    "earth";
    "ground";
    "sand";
    "compacted";
    "fine_gravel";
    "pebblestone";
    "grass";
    "mud";
    "woodchips";
    "rock";
    "pebbles";
  ]

let paved_surface_values =
  [
    "asphalt";
    "paved";
    "concrete";
    "concrete:plates";
    "paving_stones";
    "sett";
    "cobblestone";
    "metal";
  ]

let unpaved_surface = is "surface" unpaved_surface_values

let paved_track =
  any [ is "tracktype" [ "grade1" ]; is "surface" paved_surface_values ]

let intermittent = is "intermittent" [ "yes" ]

let alpine_sac_values =
  [
    "demanding_mountain_hiking";
    "alpine_hiking";
    "demanding_alpine_hiking";
    "difficult_alpine_hiking";
  ]

let alpine_sac = is "sac_scale" alpine_sac_values
let bicycle_designated = is "bicycle" [ "designated" ]
let is_ford = is "ford" [ "yes"; "stepping_stones" ]

let ford_highways =
  [
    "residential";
    "unclassified";
    "road";
    "service";
    "track";
    "path";
    "footway";
    "bridleway";
  ]

let platform_pred =
  any
    [
      is "railway" [ "platform" ];
      is "public_transport" [ "platform" ];
      is "highway" [ "platform" ];
    ]

(* Not the outline of a canal in a tunnel, nor a covered basin. *)
let water_pred =
  all
    [
      any
        [
          is "natural" [ "water" ];
          has "water";
          is "landuse" [ "reservoir"; "basin" ];
          is "amenity" [ "fountain" ];
          is "waterway" [ "riverbank"; "dock"; "canal" ];
        ];
      not_ in_tunnel;
    ]

let not_underground =
  all
    [
      not_ (is "location" [ "underground" ]);
      not_ in_tunnel;
      not_ (int_tag "layer" ~low:min_int ~high:(-1));
      not_ (int_tag "level" ~low:min_int ~high:(-1));
      not_ (is "indoor" [ "yes" ]);
    ]

let above_ground pred = all [ pred; not_underground ]

let above_ground_building pred =
  all
    [
      pred;
      not_ (is "location" [ "underground" ]);
      not_ (int_tag "layer" ~low:min_int ~high:(-1));
    ]

(* Often natural=water too, not always: a class of their own either way. *)
let salt_pond = is "landuse" [ "salt_pond" ]

let major_building_values =
  [
    "train_station";
    "transportation";
    "public";
    "civic";
    "cathedral";
    "church";
    "chapel";
    "mosque";
    "synagogue";
    "temple";
    "hospital";
    "university";
    "school";
    "college";
    "stadium";
    "museum";
    "theatre";
    "palace";
  ]

let light_building_values =
  [ "roof"; "greenhouse"; "carport"; "shed"; "glasshouse"; "conservatory" ]

(* Pavements mapped as ways of their own along streets, the crossings joining them and
   the bits of crossings on traffic islands. *)
let pavement = is "footway" [ "sidewalk"; "crossing"; "traffic_island" ]

let is_cyclestreet =
  any [ is "cyclestreet" [ "yes" ]; is "bicycle_road" [ "yes" ] ]

let cyclestreet_highways =
  [
    "tertiary";
    "unclassified";
    "residential";
    "living_street";
    "road";
    "service";
  ]

let woodland = any [ is "natural" [ "wood" ]; is "landuse" [ "forest" ] ]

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
  {
    pass = Fill;
    z;
    paint =
      {
        colour;
        width = no_width;
        extra_px = 0.;
        min_zoom;
        fade_zoom = fade;
        dash = None;
        pattern = None;
        offset = None;
      };
  }

(* [dash]: a dash pattern ({!dashes}). *)
let stroke ?(pass = Inline) ?(min_zoom = 0.) ?(fade = 0.) ?(extra_px = 0.) ?dash
    ?offset ~z colour width =
  {
    pass;
    z;
    paint =
      {
        colour;
        width;
        extra_px;
        min_zoom;
        fade_zoom = fade;
        dash;
        pattern = None;
        offset;
      };
  }

(* Dash patterns, CSS pixels at an integer zoom (Map_format.Dash); [widths]: the least
   dash and gap in widths of the stroke at that zoom (a dash then stays a dash on a
   wide stroke); [ornament]: the layer is drawn only where dashes are (Map_pack.dash). *)
let dashes ?(round = false) ?(ornament = false) ?widths dash_px gap_px =
  let dash_w, gap_w = Option.value widths ~default:(0., 0.) in
  { dash_px; gap_px; dash_w; gap_w; round; ornament }

(* Area patterns (Map_format.Pattern), CSS pixels at an integer zoom: a fill layer of
   their own, marks of [colour] over the fill of their class (the layer before, at the
   same [z]), fading in over half a level from [min_zoom] (below it the areas are
   small, and marks on them noise). *)
let pattern ~min_zoom ~z colour pattern =
  {
    pass = Fill;
    z;
    paint =
      {
        colour;
        width = no_width;
        extra_px = 0.;
        min_zoom;
        fade_zoom = min_zoom +. 0.5;
        dash = None;
        pattern = Some pattern;
        offset = None;
      };
  }

(* Lines [size] thick, [spacing] apart (across them), along [angle] degrees. *)
let hatch ~angle ~spacing size =
  {
    kind = Hatch;
    spacing_px = spacing;
    row_px = 0.;
    size_px = size;
    thickness_px = 0.;
    angle;
    stagger = false;
  }

(* Marks on a grid of [spacing] by [row], odd rows shifted half a column with
   [stagger]. *)
let grid kind ?(stagger = false) ?(angle = 0.) ?(thickness = 0.) ~spacing ~row
    size =
  {
    kind;
    spacing_px = spacing;
    row_px = row;
    size_px = size;
    thickness_px = thickness;
    angle;
    stagger;
  }

let ornament l =
  Option.is_some l.paint.pattern
  || Option.is_some l.paint.offset
  || match l.paint.dash with Some { ornament; _ } -> ornament | None -> false

let undashed layers =
  List.filter_map
    (fun l ->
      if ornament l then None
      else Some { l with paint = { l.paint with dash = None } })
    layers

let metres ?(max_px = 64.) m ~min_px = { metres = m; min_px; max_px }
let pixels px = { metres = 0.; min_px = px; max_px = px }

(* As "river" at its first zoom, where that one takes over. *)
let river_zoom = 10.
let river_colour = hex 0xaad3df

let long_river_layers min_zoom =
  [ stroke ~min_zoom ~z:22 river_colour (pixels 1.2) ]

(* The large roads in tunnels below the zoom of "tunnel_major" ({!low_tunnel}): as the
   roads, or these would have gaps there, but under those of the ground. *)
let tunnel_zoom = 12.
let low_tunnel_roads = [ "motorway"; "trunk"; "primary"; "secondary" ]

let low_tunnels defs =
  let layer road =
    let _, (c : style_class) =
      List.find
        (fun (_, (c : style_class)) -> String.equal c.name road)
        (Array.to_list defs)
    in
    List.find
      (fun l -> match l.pass with Map_pack.Inline -> true | _ -> false)
      c.layers
  in
  Array.of_list
    (List.map
       (fun road ->
         ( any [],
           {
             name = road ^ "_tunnel";
             geometry = Line;
             select = eval_pred (any []);
             layers = [ layer road ];
           } ))
       low_tunnel_roads)

let area name pred layers =
  (pred, { name; geometry = Area; select = eval_pred pred; layers })

let line name pred layers =
  (pred, { name; geometry = Line; select = eval_pred pred; layers })

(* Road widths follow the ground (metres) up to a cap in pixels, about the widths of
   the standard OpenStreetMap style at zoom 19 (27 px for tertiary and above, 17 for
   minor roads, 11 for service roads). The widths in metres, about two thirds of real
   carriageways, are such that the caps are reached at zoom 18 (at 49 degrees north):
   a road at zoom 17 is half as wide as at zoom 18, and constant above 18, where widths
   to scale (30 to 60 px at zoom 19) left little room for the rest.
   A road: a casing (darker, 2.5 px wider) under an inline. Every casing (z 60..67) is
   drawn before every inline (z 70..77), so that crossing roads merge; within each, the
   more important roads come later. One-way roads (a layering bucket of their own,
   {!Layering}) also get arrows along them from zoom 16, over their inline (same [z],
   after it), except motorways (one-way by definition: arrows would only clutter). The
   arrows' width is the road's: the client sizes them from it. *)
(* Cycle lanes (cycleway=lane|track on both sides of a two-way road, on the right of a
   one-way road; cycleway=opposite_lane|opposite_track on the left of a one-way road,
   against its traffic; cycleway:right, :left and :both on that side of the way), as
   seen along the line drawn: a one-way road against its way (oneway=-1) is drawn
   reversed (Line_merge), its :right lanes then on the left. *)
let lane_values = [ "lane"; "track" ]
let left_values = [ "lane"; "track"; "opposite_lane"; "opposite_track" ]

let oneway_tagged =
  any
    [
      is "oneway" [ "yes"; "true"; "1"; "-1"; "reverse" ];
      all
        [
          not_ (is "oneway" [ "no"; "false"; "0" ]);
          is "junction" [ "roundabout"; "circular" ];
        ];
    ]

let backward = is "oneway" [ "-1"; "reverse" ]

let lane_right =
  any
    [
      is "cycleway" lane_values;
      is "cycleway:both" lane_values;
      all [ not_ backward; is "cycleway:right" lane_values ];
      all [ backward; is "cycleway:left" left_values ];
    ]

let lane_left =
  any
    [
      all [ not_ oneway_tagged; is "cycleway" lane_values ];
      is "cycleway" [ "opposite_lane"; "opposite_track" ];
      is "cycleway:both" lane_values;
      all [ not_ backward; is "cycleway:left" left_values ];
      all [ backward; is "cycleway:right" lane_values ];
    ]

let has_lane = any [ lane_right; lane_left ]

type road = {
  r_name : string;
  rank : int;
  values : string list;
  width : Map_pack.width;
  r_casing_zoom : float;
  r_min_zoom : float;
  arrows : bool;
  colour : Map_pack.colour;
  casing : Map_pack.colour;
  lanes : bool;
}

(* [beside]: strokes beside the road (its lanes), after its inline and before its
   arrows, so that the arrows are drawn over the lanes. *)
let road_layers ?(beside = []) r =
  [
    stroke ~pass:Casing
      ~min_zoom:(Float.max r.r_min_zoom r.r_casing_zoom)
      ~extra_px:2.5 ~z:(60 + r.rank) r.casing r.width;
    stroke ~min_zoom:r.r_min_zoom ~z:(70 + r.rank) r.colour r.width;
  ]
  @ beside
  @
  if r.arrows then
    [ stroke ~pass:Arrows ~min_zoom:16. ~z:(70 + r.rank) arrow_colour r.width ]
  else []

let road_pred r = all [ is "highway" r.values; not_ in_tunnel ]

let road name ~rank ~values ~m ~min_px ~max_px ?(casing_zoom = 12.)
    ?(min_zoom = 0.) ?(arrows = true) ?(lanes = false) ~colour ~casing () =
  let r =
    {
      r_name = name;
      rank;
      values;
      width = metres m ~min_px ~max_px;
      r_casing_zoom = casing_zoom;
      r_min_zoom = min_zoom;
      arrows;
      colour;
      casing;
      lanes;
    }
  in
  ( r,
    line name
      (if lanes then all [ road_pred r; not_ has_lane ] else road_pred r)
      (road_layers r) )

(* A cycle lane: a blue line 1.5 px wide inside the road's inline, along its edge (its
   outer side on the inline's edge), fading in from zoom 16 to 16.5 (the road is 6 to
   9 px wide there), over the inline (same [z], after it: the classes with lanes come
   after the roads), under the roads of higher rank crossing it. On a bridge, at the
   bridge's level (Layering). *)
let lane_colour = hex 0x2a6ad4

let lane_stroke r side =
  stroke ~min_zoom:16. ~fade:16.5 ~z:(70 + r.rank)
    ~offset:{ ref_width = r.width; ref_k = 0.5 *. side; px = -0.75 *. side }
    lane_colour (pixels 1.5)

(* The roads of [roads] with lanes on both sides, on the right, on the left: classes
   of their own (appended to the table, so that the classes before keep their ids),
   drawn as the road plus its lanes (under its arrows). The sided ones keep their direction (Layering). *)
let lane_classes roads =
  List.concat_map
    (fun r ->
      if not r.lanes then []
      else
        [
          line (r.r_name ^ "_lanes")
            (all [ road_pred r; lane_right; lane_left ])
            (road_layers ~beside:[ lane_stroke r 1.; lane_stroke r (-1.) ] r);
          line (r.r_name ^ "_lane_right")
            (all [ road_pred r; lane_right; not_ lane_left ])
            (road_layers ~beside:[ lane_stroke r (-1.) ] r);
          line (r.r_name ^ "_lane_left")
            (all [ road_pred r; lane_left; not_ lane_right ])
            (road_layers ~beside:[ lane_stroke r 1. ] r);
        ])
    roads

let links l = l @ List.map (fun v -> v ^ "_link") l

let vehicle_roads =
  links [ "motorway"; "trunk"; "primary"; "secondary"; "tertiary" ]
  @ [ "residential"; "unclassified"; "living_street"; "road"; "service" ]

let major_roads = links [ "motorway"; "trunk"; "primary"; "secondary" ]

let rails =
  [
    "rail";
    "light_rail";
    "narrow_gauge";
    "tram";
    "subway";
    "funicular";
    "monorail";
  ]

(* ---- The table ----

   Minimum zooms (M6b) decide the zoom tiers a class is stored in (Tiers): buildings
   from 14 (the last tier, full data), minor classes from 11 to 13, landuse from 10, wood,
   railways and secondary roads from 8, primary roads from 7; motorways, trunks, water,
   rivers, boundaries and the coastline at every zoom.

   Colours mostly follow OSM Carto, some from the old Cairo renderer (osm_display.ml).
   z: landuse 10..18, water 20..26, tunnels 26..29, pedestrian areas 30, buildings 40,
   paths/aeroways/cliffs 50..55, road casings 60, road inlines and arrows 70, cycleways 77,
   rail/aerialway 80..82, boundaries 140..141, coastline 145. Buildings fade in over half a zoom level
   (fill from 14, outline from 16) instead of popping. *)

(* The roads that may have cycle lanes (classes of their own, {!lane_classes}). *)
(* The primary roads darker than the secondary ones, not only of another hue: the two are
   of one width, and were alike for colour-blind readers. *)
let primary =
  road "primary" ~rank:5 ~values:[ "primary" ] ~m:10.5 ~min_px:1.4 ~max_px:27.
    ~min_zoom:7. ~lanes:true ~colour:(hex 0xfac888) ~casing:(hex 0x8a5200) ()

let secondary =
  road "secondary" ~rank:4 ~values:[ "secondary" ] ~m:9.5 ~min_px:1.2
    ~max_px:27. ~min_zoom:8. ~lanes:true ~colour:(hex 0xfafcd0)
    ~casing:(hex 0x8f9a30) ()

let tertiary =
  road "tertiary" ~rank:3 ~values:[ "tertiary" ] ~m:8.5 ~min_px:1.0 ~max_px:27.
    ~min_zoom:10. ~lanes:true ~colour:(hex 0xffffff) ~casing:(hex 0x8f8f8f) ()

let minor =
  road "minor" ~rank:2
    ~values:[ "residential"; "unclassified"; "road" ]
    ~m:6.5 ~min_px:0.8 ~max_px:17. ~casing_zoom:13. ~min_zoom:11. ~lanes:true
    ~colour:(hex 0xffffff) ~casing:(hex 0xa8a8a8) ()

(* The cycleways over every road of their level (December 29, 2026; at 51 before, with the
   other paths, each road they cross cut them): at the z of the motorways, after them
   (those come first in the table), under the edges of the railway bridges (78,
   {!Layering}) and the pedestrian crossings. *)
let cycleway_z = 77

let tree_row =
  stroke ~min_zoom:16. ~z:43
    ~dash:(dashes ~round:true ~widths:(0., 2.2) 1. 4.5)
    (hex 0x7cb86a)
    (metres 2.5 ~min_px:2. ~max_px:5.)

(* Made by {!Building_parts}: of the buildings drawn by their parts, the layers of their
   class; of the parts, those the client raises from zoom 15.5. No tags select them but
   the first one of the parts. *)
let building_parts buildings =
  let buildings =
    List.map
      (fun (_, (c : style_class)) ->
        (any [], { c with name = Map_format.Building_height.with_parts c.name }))
      buildings
  and parts =
    List.map
      (fun name ->
        area name
          (if String.equal name "building_part" then
             above_ground_building (has "building:part")
           else any [])
          [
            fill ~min_zoom:15.5 ~z:40 (hex 0xd9d0c9);
            (* Not drawn: for the ends of their rings, that the walls need. *)
            stroke ~pass:Outline ~min_zoom:16. ~fade:16.5 ~z:41 (hex 0xb9a99c)
              (pixels 1.);
          ])
      Map_format.Building_height.part_classes
  in
  Array.of_list (buildings @ parts)

let class_defs =
  [|
    (* Areas, most specific first. *)
    area "building_major"
      (above_ground_building (is "building" major_building_values))
      [
        fill ~min_zoom:14. ~fade:14.5 ~z:40 (hex 0xc9bdb4);
        stroke ~pass:Outline ~min_zoom:15.5 ~fade:16. ~z:41 (hex 0x9c8b7e)
          (pixels 1.1);
      ];
    area "building_light"
      (above_ground_building (is "building" light_building_values))
      [
        fill ~min_zoom:15. ~fade:15.5 ~z:40 (hex 0xe5dfd9);
        stroke ~pass:Outline ~min_zoom:16.5 ~fade:17. ~z:41 (hex 0xc8beb5)
          (pixels 0.8);
      ];
    area "building"
      (above_ground_building (has "building"))
      [
        fill ~min_zoom:14. ~fade:14.5 ~z:40 (hex 0xd9d0c9);
        stroke ~pass:Outline ~min_zoom:16. ~fade:16.5 ~z:41 (hex 0xb9a99c)
          (pixels 1.);
      ];
    area "swimming_pool"
      (is "leisure" [ "swimming_pool" ])
      [
        fill ~min_zoom:14. ~z:20 (hex 0xaad3df);
        stroke ~pass:Outline ~min_zoom:16. ~z:20 (hex 0x6fa8c2) (pixels 1.);
      ];
    area "water_intermittent"
      (all [ water_pred; intermittent ])
      [
        fill ~min_zoom:10. ~z:20 (hex 0xcde4ec);
        pattern ~min_zoom:12. ~z:20 (hex ~a:0.65 0x6ba6c4)
          (hatch ~angle:45. ~spacing:7. 1.2);
      ];
    area "water"
      (all [ water_pred; not_ salt_pond ])
      [ fill ~z:20 (hex 0xaad3df) ];
    area "wetland"
      (is "natural" [ "wetland" ])
      [
        fill ~min_zoom:10. ~z:21 (hex 0xc8e4d8);
        (* Marsh: rows of short blue bars, staggered. *)
        pattern ~min_zoom:12. ~z:21 (hex ~a:0.7 0x4d8fb8)
          (grid Bars ~stagger:true ~thickness:1. ~spacing:12. ~row:6. 6.);
      ];
    area "pier"
      (is "man_made" [ "pier"; "breakwater"; "quay"; "groyne" ])
      [ fill ~z:23 (hex 0xe6e1da) ];
    area "bridge_deck"
      (is "man_made" [ "bridge" ])
      [
        fill ~min_zoom:13. ~z:35 (hex 0xb8b8b8);
        stroke ~pass:Outline ~min_zoom:15. ~z:36 (hex 0x777777) (pixels 1.);
      ];
    area "platform"
      (above_ground platform_pred)
      [
        fill ~min_zoom:15. ~z:31 (hex 0xbbbbbb);
        stroke ~pass:Outline ~min_zoom:16. ~z:31 (hex 0x8c8c8c) (pixels 1.);
      ];
    area "pedestrian_area"
      (above_ground
         (any
            [
              is "highway" [ "pedestrian"; "footway"; "living_street" ];
              has "area:highway";
              is "place" [ "square" ];
            ]))
      [ fill ~min_zoom:13. ~z:30 (hex 0xdddde8) ];
    area "running_track" (is "leisure" [ "track" ])
      [
        fill ~min_zoom:14. ~z:16 (hex 0xf2d9b1);
        stroke ~pass:Outline ~min_zoom:15.5 ~z:16 (hex 0xc8a878) (pixels 1.);
      ];
    (* Pitches: what holds them is "sports_centre", below. *)
    area "sport" (is "leisure" [ "pitch" ])
      [
        fill ~min_zoom:10. ~z:16 (hex 0xaae0cb);
        stroke ~pass:Outline ~min_zoom:16. ~z:16 (hex 0x7cb8a1) (pixels 1.);
      ];
    area "parking"
      (is "amenity"
         [ "parking"; "motorcycle_parking"; "bicycle_parking"; "parking_space" ])
      [
        fill ~min_zoom:13. ~z:18 (hex 0xeeeeee);
        stroke ~pass:Outline ~min_zoom:16. ~z:18 (hex 0xc8c8c8) (pixels 1.);
      ];
    area "institution"
      (is "amenity"
         [ "school"; "university"; "college"; "hospital"; "kindergarten" ])
      [
        fill ~min_zoom:12. ~z:13 (hex 0xffffe5);
        stroke ~pass:Outline ~min_zoom:15. ~z:13 (hex 0xc8c4a0) (pixels 1.);
      ];
    area "power_substation"
      (is "power" [ "substation"; "plant" ])
      [
        fill ~min_zoom:14. ~z:13 (hex 0xe2d8e4);
        stroke ~pass:Outline ~min_zoom:15.5 ~z:13 (hex 0xa898ab) (pixels 1.);
      ];
    (* The kind of the trees: a slight change of tint only, the relief shows through
       the forests. *)
    area "wood_conifer"
      (all [ woodland; is "leaf_type" [ "needleleaved" ] ])
      [ fill ~min_zoom:8. ~z:14 (hex 0xa3cba2) ];
    area "wood_mixed"
      (all [ woodland; is "leaf_type" [ "mixed" ] ])
      [ fill ~min_zoom:8. ~z:14 (hex 0xa8cea0) ];
    area "wood" woodland [ fill ~min_zoom:8. ~z:14 (hex 0xadd19e) ];
    area "scrub" (is "natural" [ "scrub" ])
      [
        fill ~min_zoom:10. ~z:14 (hex 0xc8d7ab);
        pattern ~min_zoom:14. ~z:14 (hex ~a:0.55 0x7da05c)
          (grid Dots ~stagger:true ~spacing:10. ~row:9. 2.2);
      ];
    area "park"
      (any
         [
           is "leisure"
             [ "park"; "garden"; "playground"; "dog_park"; "golf_course" ];
           is "landuse" [ "recreation_ground"; "village_green" ];
         ])
      [ fill ~min_zoom:10. ~z:12 (hex 0xc8facc) ];
    area "grass"
      (any
         [
           is "landuse" [ "grass"; "meadow"; "flowerbed" ];
           is "natural" [ "grassland" ];
         ])
      [ fill ~min_zoom:10. ~z:12 (hex 0xcdebb0) ];
    area "heath"
      (is "natural" [ "heath"; "fell" ])
      [ fill ~min_zoom:10. ~z:12 (hex 0xd6d99f) ];
    area "rock"
      (is "natural" [ "bare_rock"; "rock" ])
      [ fill ~min_zoom:10. ~z:14 (hex 0xe4dcd3) ];
    area "sand"
      (any [ is "natural" [ "beach"; "sand" ]; is "golf" [ "bunker" ] ])
      [
        fill ~min_zoom:10. ~z:14 (hex 0xfff1ba);
        (* Stipple: fine dots. *)
        pattern ~min_zoom:14. ~z:14 (hex ~a:0.6 0xc2a25c)
          (grid Dots ~stagger:true ~spacing:6. ~row:5. 1.2);
      ];
    area "glacier"
      (is "natural" [ "glacier" ])
      [
        fill ~min_zoom:10. ~z:14 (hex 0xddecec);
        (* Light blue lines along the slope's contours, as on topographic maps:
           horizontal, untied to the ice's flow. *)
        pattern ~min_zoom:12. ~z:14 (hex ~a:0.5 0x7fb2d4)
          (hatch ~angle:0. ~spacing:7. 1.);
      ];
    area "aerodrome"
      (is "aeroway" [ "aerodrome" ])
      [ fill ~min_zoom:10. ~z:11 (hex 0xe9e7e2) ];
    area "allotments"
      (is "landuse" [ "allotments" ])
      [
        fill ~min_zoom:12. ~z:10 (hex 0xc9e1bf);
        pattern ~min_zoom:15. ~z:10 (hex ~a:0.45 0x7ea672)
          (grid Bars ~stagger:true ~thickness:1. ~spacing:12. ~row:8. 5.);
      ];
    area "farmland"
      (is "landuse" [ "farmland"; "greenhouse_horticulture"; "plant_nursery" ])
      [ fill ~min_zoom:10. ~z:10 (hex 0xeef0d5) ];
    area "residential"
      (is "landuse" [ "residential" ])
      [ fill ~min_zoom:10. ~z:10 (hex 0xe0dfdf) ];
    area "commercial"
      (is "landuse" [ "commercial"; "retail" ])
      [ fill ~min_zoom:10. ~z:10 (hex 0xf2dad9) ];
    area "quarry"
      (is "landuse" [ "quarry" ])
      [
        fill ~min_zoom:10. ~z:10 (hex 0xc5c3c3);
        pattern ~min_zoom:13. ~z:10 (hex ~a:0.5 0x807d7d)
          (grid Dots ~stagger:true ~spacing:11. ~row:9. 2.5);
      ];
    area "brownfield"
      (is "landuse" [ "construction"; "brownfield" ])
      [ fill ~min_zoom:11. ~z:10 (hex 0xc7c7b4) ];
    area "industrial"
      (any
         [
           is "landuse" [ "industrial"; "railway"; "garages" ];
           is "man_made" [ "wastewater_plant" ];
         ])
      [ fill ~min_zoom:10. ~z:10 (hex 0xebdbe8) ];
    area "military"
      (is "landuse" [ "military" ])
      [
        fill ~min_zoom:10. ~z:11 (hex 0xf5d7d7);
        (* Red diagonal hatching, as OSM Carto's: over buildings (z 40..41), under
           ground roads (z 100+). *)
        pattern ~min_zoom:12. ~z:42 (hex ~a:0.45 0xd23c3c)
          (hatch ~angle:45. ~spacing:8. 1.);
      ];
    (* Boundaries are areas (relations) drawn by their rings only: never filled. *)
    area "admin_national"
      (all
         [
           is "boundary" [ "administrative" ];
           int_tag "admin_level" ~low:2 ~high:2;
         ])
      [
        stroke ~pass:Outline ~z:142 (hex ~a:0.25 0xac46ac) (pixels 6.);
        stroke ~pass:Outline ~z:142 (hex 0x8d4a8f) (pixels 2.2);
      ];
    area "admin_boundary"
      (all
         [
           is "boundary" [ "administrative" ];
           int_tag "admin_level" ~low:3 ~high:4;
         ])
      [
        stroke ~pass:Outline ~min_zoom:5. ~z:141 ~dash:(dashes 8. 3.)
          (hex 0xa77ca9) (pixels 1.8);
      ];
    area "admin_local"
      (all
         [
           is "boundary" [ "administrative" ];
           int_tag "admin_level" ~low:5 ~high:8;
         ])
      [
        stroke ~pass:Outline ~min_zoom:12. ~z:140 ~dash:(dashes 4. 3.)
          (hex 0xc3a6c4) (pixels 1.);
      ];
    (* Lines. Vehicle roads in tunnels are drawn faded (a light dashed casing and a
       pale inline), major and minor roads apart, under buildings (z 26 to 29);
       railways in tunnels muted and dashed; other tunnels (footways, culverts) are not
       drawn. *)
    line "tunnel_major"
      (all [ in_tunnel; is "highway" major_roads ])
      [
        stroke ~pass:Casing ~min_zoom:tunnel_zoom ~extra_px:2. ~z:26
          ~dash:(dashes 4. 3.) (hex 0xc9b8ad)
          (metres 10.5 ~min_px:1.2 ~max_px:27.);
        stroke ~min_zoom:tunnel_zoom ~z:28 (hex 0xf7ebe1)
          (metres 10.5 ~min_px:1.2 ~max_px:27.);
      ];
    line "tunnel_minor"
      (all [ in_tunnel; is "highway" vehicle_roads ])
      [
        stroke ~pass:Casing ~min_zoom:14. ~extra_px:2. ~z:26
          ~dash:(dashes 4. 3.) (hex 0xc6c3c0)
          (metres 6.5 ~min_px:0.8 ~max_px:17.);
        stroke ~min_zoom:14. ~z:27 (hex 0xf6f5f3)
          (metres 6.5 ~min_px:0.8 ~max_px:17.);
      ];
    line "tunnel_rail"
      (all [ in_tunnel; is "railway" rails ])
      [
        stroke ~min_zoom:13. ~z:29 ~dash:(dashes 4. 3.) (hex 0xd2cfcc)
          (metres 2.5 ~min_px:0.8 ~max_px:5.);
      ];
    snd
    @@ road "motorway" ~rank:7 ~values:[ "motorway" ] ~m:13. ~min_px:1.6
         ~max_px:27. ~arrows:false ~colour:(hex 0xe892a2) ~casing:(hex 0xdc2a67)
         ();
    snd
    @@ road "motorway_link" ~rank:6 ~values:[ "motorway_link" ] ~m:8.5
         ~min_px:1.1 ~max_px:19. ~min_zoom:7. ~arrows:false
         ~colour:(hex 0xe892a2) ~casing:(hex 0xdc2a67) ();
    snd
    @@ road "trunk" ~rank:6 ~values:[ "trunk" ] ~m:12. ~min_px:1.5 ~max_px:27.
         ~colour:(hex 0xf9b29c) ~casing:(hex 0xc84e2f) ();
    snd
    @@ road "trunk_link" ~rank:5 ~values:[ "trunk_link" ] ~m:8. ~min_px:1.0
         ~max_px:18. ~min_zoom:8. ~colour:(hex 0xf9b29c) ~casing:(hex 0xc84e2f)
         ();
    snd primary;
    snd
    @@ road "primary_link" ~rank:4 ~values:[ "primary_link" ] ~m:7. ~min_px:1.0
         ~max_px:18. ~min_zoom:9. ~colour:(hex 0xfac888) ~casing:(hex 0x8a5200)
         ();
    snd secondary;
    snd
    @@ road "secondary_link" ~rank:3 ~values:[ "secondary_link" ] ~m:6.5
         ~min_px:0.9 ~max_px:18. ~min_zoom:10. ~colour:(hex 0xfafcd0)
         ~casing:(hex 0x8f9a30) ();
    line "cyclestreet"
      (all
         [ is "highway" cyclestreet_highways; is_cyclestreet; not_ in_tunnel ])
      (road_layers
         {
           r_name = "cyclestreet";
           rank = 2;
           values = [];
           width = metres 6.5 ~min_px:0.9 ~max_px:18.;
           r_casing_zoom = 13.;
           r_min_zoom = 11.;
           arrows = true;
           colour = hex 0xdcebf8;
           casing = hex 0x3b78d8;
           lanes = false;
         });
    snd tertiary;
    snd
    @@ road "tertiary_link" ~rank:2 ~values:[ "tertiary_link" ] ~m:6.
         ~min_px:0.8 ~max_px:17. ~min_zoom:11. ~colour:(hex 0xffffff)
         ~casing:(hex 0x8f8f8f) ();
    line "ford"
      (all [ is "highway" ford_highways; is_ford; not_ in_tunnel ])
      [
        stroke ~min_zoom:14. ~z:52 ~dash:(dashes 3. 2.) (hex 0x4a90d9)
          (metres 3. ~min_px:1.5 ~max_px:6.);
      ];
    line "minor_unpaved"
      (all
         [
           is "highway" [ "residential"; "unclassified"; "road" ];
           unpaved_surface;
           not_ in_tunnel;
         ])
      [
        stroke ~pass:Casing ~min_zoom:13. ~extra_px:2.5 ~z:62
          ~dash:(dashes 4. 3.) (hex 0x9e8c72)
          (metres 6.5 ~min_px:0.8 ~max_px:17.);
        stroke ~min_zoom:11. ~z:72 (hex 0xe8dfc8)
          (metres 6.5 ~min_px:0.8 ~max_px:17.);
        stroke ~pass:Arrows ~min_zoom:16. ~z:72 arrow_colour
          (metres 6.5 ~min_px:0.8 ~max_px:17.);
      ];
    line "minor_private"
      (* No tags select it, nor "service_private": {!private_kinds}. *)
      (any [])
      [
        stroke ~pass:Casing ~min_zoom:13. ~extra_px:2.5 ~z:62 (hex 0xb0b0b0)
          (metres 6.5 ~min_px:0.8 ~max_px:17.);
        stroke ~min_zoom:12. ~z:72 (hex 0xe8e8e8)
          (metres 6.5 ~min_px:0.8 ~max_px:17.);
        stroke ~pass:Arrows ~min_zoom:16. ~z:72 arrow_colour
          (metres 6.5 ~min_px:0.8 ~max_px:17.);
      ];
    snd
    @@ road "living_street" ~rank:2 ~values:[ "living_street" ] ~m:5.5
         ~min_px:0.8 ~max_px:15. ~casing_zoom:13. ~min_zoom:12.
         ~colour:(hex 0xededed) ~casing:(hex 0xa8a8a8) ();
    snd minor;
    snd
    @@ road "pedestrian" ~rank:1 ~values:[ "pedestrian" ] ~m:5. ~min_px:0.8
         ~max_px:17. ~casing_zoom:14. ~min_zoom:13. ~colour:(hex 0xdddde8)
         ~casing:(hex 0xa5a5a5) ();
    line "construction"
      (all [ is "highway" [ "construction" ]; not_ in_tunnel ])
      [
        stroke ~pass:Casing ~min_zoom:14. ~extra_px:1.5 ~z:61 (hex 0xb8b8b8)
          (metres 5. ~min_px:1. ~max_px:12.);
        stroke ~min_zoom:13. ~z:71 (hex 0xf4f4f4)
          (metres 5. ~min_px:1. ~max_px:12.);
        stroke ~min_zoom:13. ~z:71
          ~dash:(dashes ~ornament:true 6. 6.)
          (hex 0xc2b29b)
          (metres 5. ~min_px:1. ~max_px:12.);
      ];
    line "service_minor"
      (all [ is "highway" [ "service" ]; minor_service; not_ in_tunnel ])
      [
        stroke ~pass:Casing ~min_zoom:15. ~extra_px:2. ~z:60 (hex 0xb5b5b5)
          (metres 2.75 ~min_px:0.6 ~max_px:7.);
        stroke ~min_zoom:15. ~z:70 (hex 0xffffff)
          (metres 2.75 ~min_px:0.6 ~max_px:7.);
      ];
    line "service_private" (any [])
      [
        stroke ~pass:Casing ~min_zoom:15. ~extra_px:2. ~z:60 (hex 0xb5b5b5)
          (metres 3.5 ~min_px:0.6 ~max_px:9.);
        stroke ~min_zoom:14. ~z:70 (hex 0xe8e8e8)
          (metres 3.5 ~min_px:0.6 ~max_px:9.);
      ];
    snd
    @@ road "service" ~rank:0 ~values:[ "service" ] ~m:4. ~min_px:0.6
         ~max_px:11. ~casing_zoom:14. ~min_zoom:13. ~colour:(hex 0xffffff)
         ~casing:(hex 0xb5b5b5) ();
    (* Paths: to scale (metres) up to a few pixels, capped from zoom 17.2 to 18 next to
       the capped roads (the standard style's paths are 1.3 to 1.6 px there). Their
       dashes keep their pixel lengths on thin lines and are at least 3.5 widths long
       (with gaps of 2 or 1.5 widths) on wider ones, so that they read as dashes rather
       than squares or dots (Map_format.Dash). *)
    (* Pavements and crossings (footway=sidewalk, crossing, traffic_island): in dense
       cities every street has two, so at zoom 17 they covered central Paris with
       dashes along every street. Drawn as footways, but from zoom 18; no label
       (Label_style). Not faded in (from 17.5 to 18, as buildings): a dashed stroke at
       partial opacity draws a darker bead at every bend, where the round joins of
       consecutive segments overlap. *)
    line "sidewalk"
      (all [ is "highway" [ "footway"; "path" ]; pavement; not_ in_tunnel ])
      [
        stroke ~min_zoom:18. ~z:50
          ~dash:(dashes ~widths:(3.5, 2.) 3. 2.)
          (hex 0xfa8072)
          (metres 1.5 ~min_px:0.8 ~max_px:2.2);
      ];
    line "alpine_path"
      (all
         [
           any
             [
               is "highway" [ "via_ferrata" ];
               all [ is "highway" [ "path"; "footway" ]; alpine_sac ];
             ];
           not_ in_tunnel;
         ])
      [
        stroke ~min_zoom:13. ~z:50
          ~dash:(dashes ~round:true ~widths:(0.5, 2.2) 1.5 3.5)
          (hex 0xa82424)
          (metres 1.6 ~min_px:1. ~max_px:2.6);
      ];
    line "cycle_path"
      (all
         [
           is "highway" [ "path"; "footway" ];
           bicycle_designated;
           not_ in_tunnel;
         ])
      [
        stroke ~min_zoom:13. ~z:cycleway_z
          ~dash:(dashes ~widths:(3., 1.8) 4. 2.5)
          (hex 0x3355ff)
          (metres 1.6 ~min_px:0.9 ~max_px:2.5);
      ];
    line "footway"
      (all
         [
           is "highway" [ "footway"; "path"; "bridleway"; "corridor" ];
           not_ in_tunnel;
         ])
      [
        stroke ~min_zoom:14. ~z:50
          ~dash:(dashes ~widths:(3.5, 2.) 3. 2.)
          (hex 0xfa8072)
          (metres 1.5 ~min_px:0.8 ~max_px:2.2);
      ];
    line "cycleway"
      (all [ is "highway" [ "cycleway" ]; not_ in_tunnel ])
      [
        stroke ~min_zoom:13. ~z:cycleway_z (hex 0x3355ff)
          (metres 1.5 ~min_px:0.8 ~max_px:2.2);
      ];
    line "track_paved"
      (all [ is "highway" [ "track" ]; paved_track; not_ in_tunnel ])
      [
        stroke ~min_zoom:13. ~z:52 (hex 0x996600)
          (metres 2.5 ~min_px:0.8 ~max_px:4.);
      ];
    line "track"
      (all [ is "highway" [ "track" ]; not_ in_tunnel ])
      [
        stroke ~min_zoom:13. ~z:52
          ~dash:(dashes ~widths:(3.5, 1.5) 6. 3.)
          (hex 0x996600)
          (metres 2.5 ~min_px:0.8 ~max_px:4.);
      ];
    line "steps"
      (all [ is "highway" [ "steps" ]; not_ in_tunnel ])
      [
        stroke ~min_zoom:15. ~z:53 ~dash:(dashes 2. 1.5) (hex 0xe0604f)
          (metres 2. ~min_px:1.5 ~max_px:6.);
      ];
    line "platform_line"
      (above_ground platform_pred)
      [
        stroke ~pass:Casing ~min_zoom:15. ~extra_px:1.6 ~z:52 (hex 0x8c8c8c)
          (metres 2.5 ~min_px:1.4 ~max_px:7.);
        stroke ~min_zoom:15. ~z:53 (hex 0xbbbbbb)
          (metres 2.5 ~min_px:1.4 ~max_px:7.);
      ];
    line "rail_service"
      (all
         [
           is "railway" [ "rail"; "narrow_gauge" ];
           rail_service_tag;
           not_ in_tunnel;
         ])
      [
        stroke ~min_zoom:13. ~z:80 (hex 0x888888)
          (metres 1.6 ~min_px:0.8 ~max_px:3.);
      ];
    line "rail"
      (all
         [
           is "railway" [ "rail"; "narrow_gauge"; "funicular" ]; not_ in_tunnel;
         ])
      [
        stroke ~min_zoom:8. ~z:80 (hex 0x6e6e6e)
          (metres 2.6 ~min_px:1.2 ~max_px:5.);
        (* Ties: light dashes inside the grey line, once it is 3 pixels wide. *)
        stroke ~min_zoom:16.5 ~z:80 ~extra_px:(-1.6)
          ~dash:(dashes ~ornament:true 6. 6.)
          (hex 0xeeeeee)
          (metres 2.6 ~min_px:1.2 ~max_px:5.);
      ];
    line "tram"
      (all [ is "railway" [ "tram"; "light_rail" ]; not_ in_tunnel ])
      [
        stroke ~min_zoom:12.5 ~z:81 (hex 0x444444)
          (metres 1.2 ~min_px:0.8 ~max_px:2.2);
      ];
    line "subway"
      (all [ is "railway" [ "subway"; "monorail" ]; not_ in_tunnel ])
      [
        stroke ~min_zoom:13. ~z:80 (hex 0x808080)
          (metres 1.8 ~min_px:0.9 ~max_px:3.2);
        stroke ~min_zoom:16. ~z:80 ~extra_px:(-1.)
          ~dash:(dashes ~ornament:true 3. 5.)
          (hex 0xdddddd)
          (metres 1.8 ~min_px:0.9 ~max_px:3.2);
      ];
    (* Rivers and streams (one colour, one z) under what crosses or stands in water:
       piers (areas and lines), ferries, dams, aerialways. *)
    line "river_intermittent"
      (all [ is "waterway" [ "river"; "canal" ]; intermittent; not_ in_tunnel ])
      [
        stroke ~min_zoom:10. ~z:22
          ~dash:(dashes ~widths:(4., 2.5) 8. 4.)
          (hex 0x8ec3d6)
          (metres 10. ~min_px:1.2 ~max_px:32.);
      ];
    line "river"
      (all [ is "waterway" [ "river"; "canal" ]; not_ in_tunnel ])
      [
        stroke ~min_zoom:river_zoom ~z:22 river_colour
          (metres 12. ~min_px:1.2 ~max_px:40.);
      ];
    line "stream_intermittent"
      (all
         [
           is "waterway" [ "stream"; "ditch"; "drain" ];
           intermittent;
           not_ in_tunnel;
         ])
      [
        stroke ~min_zoom:12. ~z:22
          ~dash:(dashes ~widths:(3., 2.) 5. 3.)
          (hex 0x8ec3d6)
          (metres 2. ~min_px:0.7 ~max_px:5.);
      ];
    line "stream"
      (all [ is "waterway" [ "stream"; "ditch"; "drain" ]; not_ in_tunnel ])
      [
        stroke ~min_zoom:12. ~z:22 (hex 0xaad3df)
          (metres 2. ~min_px:0.7 ~max_px:6.);
      ];
    line "dam"
      (is "waterway" [ "dam"; "weir" ])
      [
        stroke ~min_zoom:13. ~z:26 (hex 0x888888)
          (metres 3. ~min_px:1. ~max_px:6.);
      ];
    line "runway"
      (is "aeroway" [ "runway" ])
      [
        stroke ~min_zoom:10. ~z:55 (hex 0xbbbbcc)
          (metres 45. ~min_px:2. ~max_px:40.);
      ];
    line "taxiway"
      (is "aeroway" [ "taxiway" ])
      [
        stroke ~min_zoom:12. ~z:54 (hex 0xbbbbcc)
          (metres 15. ~min_px:1. ~max_px:20.);
      ];
    line "aerialway"
      (is "aerialway"
         [
           "cable_car";
           "gondola";
           "chair_lift";
           "mixed_lift";
           "drag_lift";
           "platter";
           "t-bar";
           "j-bar";
           "rope_tow";
         ])
      (* Over everything on the ground and on bridges: layered classes (roads, rail)
         are drawn at their z + 50 on the ground and up to + 150 on bridges
         ({!Layering}), so up to 231. *)
      [
        stroke ~min_zoom:12. ~z:240 (hex 0x555555) (pixels 1.2);
        (* Ticks across the cable (the pylons' rhythm), with it. *)
        stroke ~min_zoom:14. ~z:240
          ~dash:(dashes ~ornament:true 1. 15.)
          (hex 0x555555) (pixels 6.);
      ];
    line "pier_line"
      (is "man_made" [ "pier"; "breakwater"; "groyne" ])
      [
        stroke ~min_zoom:13. ~z:24 (hex 0xe6e1da)
          (metres 3. ~min_px:1. ~max_px:8.);
      ];
    line "embankment"
      (is "man_made" [ "embankment" ])
      [
        stroke ~min_zoom:14. ~z:54 (hex 0x888888) (pixels 1.);
        stroke ~min_zoom:15. ~z:54
          ~dash:(dashes ~ornament:true 1.2 4.)
          ~offset:{ ref_width = no_width; ref_k = 0.; px = -2.2 }
          (hex 0x888888) (pixels 3.);
      ];
    line "ferry" (is "route" [ "ferry" ])
      [
        stroke ~min_zoom:10. ~z:25 ~dash:(dashes 6. 4.) (hex 0x6666aa)
          (pixels 1.2);
      ];
    (* The foot of a cliff is on the right of its way: ticks there, from zoom 15,
       square dashes 3.5 px long across the line, beside it (a sided class: its lines
       keep their direction, Layering). *)
    line "cliff" (is "natural" [ "cliff" ])
      [
        stroke ~min_zoom:13. ~z:54 (hex 0x888888) (pixels 1.5);
        stroke ~min_zoom:15. ~z:54
          ~dash:(dashes ~ornament:true 1.5 3.5)
          ~offset:{ ref_width = no_width; ref_k = 0.; px = -2.5 }
          (hex 0x888888) (pixels 3.5);
      ];
    line "coastline"
      (is "natural" [ "coastline" ])
      [ stroke ~z:145 (hex 0x4a7fae) (pixels 1.5) ];
    line Trees.conifer_row_class
      (all
         [
           is "natural" [ "tree_row" ];
           any
             [
               is "leaf_type" [ "needleleaved" ];
               all [ not_ (has "leaf_type"); is "genus" Trees.conifer_genera ];
             ];
         ])
      [ tree_row ];
    line Trees.row_class (is "natural" [ "tree_row" ]) [ tree_row ];
    line "city_wall"
      (is "barrier" [ "city_wall" ])
      [
        stroke ~min_zoom:14. ~z:44 (hex 0x666666)
          (metres 1.8 ~min_px:1.5 ~max_px:4.);
      ];
    line "wall"
      (is "barrier" [ "wall"; "retaining_wall" ])
      [ stroke ~min_zoom:16. ~z:43 (hex 0x777777) (pixels 1.2) ];
    line "fence" (is "barrier" [ "fence" ])
      [ stroke ~min_zoom:17. ~z:42 (hex 0x999999) (pixels 0.8) ];
    line "hedge" (is "barrier" [ "hedge" ])
      [
        stroke ~min_zoom:16. ~z:43 (hex 0x9ec98d)
          (metres 2. ~min_px:1.5 ~max_px:4.5);
      ];
    line "power_line" (is "power" [ "line" ])
      [ stroke ~min_zoom:14. ~z:235 (hex 0x808080) (pixels 1.) ];
    line "power_minor"
      (is "power" [ "minor_line" ])
      [ stroke ~min_zoom:15. ~z:234 (hex 0x999999) (pixels 0.7) ];
    line "running_track_line" (is "leisure" [ "track" ])
      [
        stroke ~pass:Casing ~min_zoom:15. ~extra_px:1.6 ~z:17 (hex 0xc8a878)
          (metres 4. ~min_px:1.5 ~max_px:10.);
        stroke ~min_zoom:14. ~z:17 (hex 0xf2d9b1)
          (metres 4. ~min_px:1.5 ~max_px:10.);
      ];
    (* The sea pieces of geometry/sea (tagged natural=sea), under everything. *)
    area "sea" (is "natural" [ "sea" ]) [ fill ~z:5 (hex 0xaad3df) ];
    (* Areas with a pattern of their own, once parts of "park" and "farmland" (December
       16, 2026): at the end of the table, so that the class ids before them, hence the
       chunks of the areas they do not hold, do not change, and so that at an equal z
       they are drawn over the classes they came from (a cemetery in a park, an orchard
       in farmland). Colours of OSM Carto. *)
    area "cemetery"
      (any [ is "landuse" [ "cemetery" ]; is "amenity" [ "grave_yard" ] ])
      [
        fill ~min_zoom:10. ~z:12 (hex 0xaacbaf);
        (* Small crosses, staggered. *)
        pattern ~min_zoom:15. ~z:12 (hex ~a:0.55 0x52705a)
          (grid Crosses ~stagger:true ~thickness:1.2 ~spacing:16. ~row:14. 7.);
      ];
    area "orchard"
      (is "landuse" [ "orchard" ])
      [
        fill ~min_zoom:10. ~z:10 (hex 0xaedfa3);
        (* Trees in a quincunx. *)
        pattern ~min_zoom:14. ~z:10 (hex ~a:0.6 0x5e9a52)
          (grid Dots ~stagger:true ~spacing:12. ~row:10. 3.5);
      ];
    area "vineyard"
      (is "landuse" [ "vineyard" ])
      [
        fill ~min_zoom:10. ~z:10 (hex 0xaedfa3);
        (* Vines: small dots in close rows. *)
        pattern ~min_zoom:14. ~z:10 (hex ~a:0.6 0x5e9a52)
          (grid Dots ~spacing:5. ~row:8. 2.);
      ];
    (* Nature reserves and national parks (December 2026): a translucent green band
       inside their boundary (the rings' inside is on their left: outer rings
       counter-clockwise, holes clockwise), from zoom 8, without a fill. Width scales
       with zoom (1.5 px at z8-10, ~3 px at z12, 6 px from z13) with offset = width/2
       so small reserves stay crisp at low zoom. Not boundary=protected_area alone:
       it also marks cultural heritage (protect_class 22: the old town of Luxembourg),
       and the fast area classifier cannot exclude values of a second key. *)
    (let w = { Map_pack.metres = 120.; min_px = 1.5; max_px = 6. } in
     area "protected_area"
       (any
          [
            is "boundary" [ "national_park" ]; is "leisure" [ "nature_reserve" ];
          ])
       [
         stroke ~pass:Outline ~min_zoom:8. ~z:139
           ~offset:{ ref_width = w; ref_k = 0.5; px = 0. }
           (hex ~a:0.3 0x3f8f45) w;
       ]);
    (* Marked cycle and hiking route relations (emitted by Line_merge from
       base/rel_tags + base/rel_members). Drawn at z=232 (above layered roads
       and bridges, which reach z=231, and below power lines/aerialways).
       Hidden by default in General/Dark (alpha 0) and highlighted in
       Cycling / Outdoor themes. *)
    (* By network (Route_sign.line_class), the widest first on the map and drawn last:
       the many local routes would hide the long ones. From zoom 14 the ways have two
       bits instead, and all the routes are drawn as the first class. *)
    line "bicycle_route_local"
      (is "__route_rel" [ "bicycle_local" ])
      [ stroke ~min_zoom:11.5 ~z:232 (hex ~a:0. 0x6b28d9) (pixels 3.2) ];
    line "hiking_route_local"
      (is "__route_rel" [ "hiking_local" ])
      [
        stroke ~min_zoom:12.5 ~z:232 ~dash:(dashes 7. 4.) (hex ~a:0. 0xd9381e)
          (pixels 2.6);
      ];
    line "bicycle_route_regional"
      (is "__route_rel" [ "bicycle_regional" ])
      [ stroke ~min_zoom:9. ~z:232 (hex ~a:0. 0x6b28d9) (pixels 3.2) ];
    line "hiking_route_regional"
      (is "__route_rel" [ "hiking_regional" ])
      [
        stroke ~min_zoom:10. ~z:232 ~dash:(dashes 7. 4.) (hex ~a:0. 0xd9381e)
          (pixels 2.6);
      ];
    line "bicycle_route"
      (is "__route_rel" [ "bicycle" ])
      [ stroke ~min_zoom:7. ~z:232 (hex ~a:0. 0x6b28d9) (pixels 3.2) ];
    line "hiking_route"
      (is "__route_rel" [ "hiking" ])
      [
        stroke ~min_zoom:8. ~z:232 ~dash:(dashes 7. 4.) (hex ~a:0. 0xd9381e)
          (pixels 2.6);
      ];
    (* From zoom 14: mostly short culverts, and hydroelectric galleries kilometres long
       that were as visible as rivers in the mountains. *)
    line "tunnel_water"
      (all
         [
           in_tunnel;
           is "waterway" [ "river"; "canal" ];
           (* The outline of the tunnel, beside the line of the water. *)
           not_ (is "man_made" [ "tunnel" ]);
           not_ (is "disused" [ "yes" ]);
           not_ (is "abandoned" [ "yes" ]);
         ])
      [
        stroke ~pass:Casing ~min_zoom:14. ~extra_px:2. ~z:21
          ~dash:(dashes 4. 3.) (hex 0x8ec3d6)
          (metres 10. ~min_px:1.2 ~max_px:24.);
        stroke ~min_zoom:14. ~z:22 (hex 0xf0f7fa)
          (metres 10. ~min_px:1.2 ~max_px:24.);
      ];
    line "tunnel_cycleway"
      (all
         [
           in_tunnel;
           any
             [
               is "highway" [ "cycleway" ];
               all [ is "highway" [ "path"; "footway" ]; bicycle_designated ];
             ];
         ])
      [
        stroke ~pass:Casing ~min_zoom:13. ~extra_px:3.4 ~z:26
          ~dash:(dashes 3. 2.) (hex 0x888888)
          (metres 1.6 ~min_px:0.9 ~max_px:2.5);
        stroke ~pass:Casing ~min_zoom:13. ~extra_px:1.8 ~z:27 (hex 0xf8f8f8)
          (metres 1.6 ~min_px:0.9 ~max_px:2.5);
        stroke ~min_zoom:13. ~z:28 (hex 0x4d6ef5)
          (metres 1.6 ~min_px:0.9 ~max_px:2.5);
      ];
    line "tunnel_track"
      (all [ in_tunnel; is "highway" [ "track" ] ])
      [
        stroke ~pass:Casing ~min_zoom:13. ~extra_px:3.4 ~z:26
          ~dash:(dashes 3. 2.) (hex 0x888888)
          (metres 2.5 ~min_px:0.8 ~max_px:4.);
        stroke ~pass:Casing ~min_zoom:13. ~extra_px:1.8 ~z:27 (hex 0xf8f8f8)
          (metres 2.5 ~min_px:0.8 ~max_px:4.);
        stroke ~min_zoom:13. ~z:28
          ~dash:(dashes ~widths:(3.5, 1.5) 6. 3.)
          (hex 0xa3741c)
          (metres 2.5 ~min_px:0.8 ~max_px:4.);
      ];
    line "tunnel_footway"
      (all
         [
           in_tunnel;
           is "highway"
             [ "pedestrian"; "footway"; "path"; "bridleway"; "steps" ];
           not_ pavement;
         ])
      [
        stroke ~pass:Casing ~min_zoom:14. ~extra_px:3. ~z:26
          ~dash:(dashes 3. 2.) (hex 0x999999)
          (metres 1.5 ~min_px:0.8 ~max_px:2.2);
        stroke ~pass:Casing ~min_zoom:14. ~extra_px:1.6 ~z:27 (hex 0xf8f8f8)
          (metres 1.5 ~min_px:0.8 ~max_px:2.2);
        stroke ~min_zoom:14. ~z:28
          ~dash:(dashes ~widths:(3.5, 2.) 3. 2.)
          (hex 0xf29589)
          (metres 1.5 ~min_px:0.8 ~max_px:2.2);
      ];
  |]
  (* Roads with cycle lanes: classes of their own. *)
  |> Fun.flip Array.append
       (Array.of_list
          (lane_classes [ fst primary; fst secondary; fst tertiary; fst minor ]))
  (* Split out of rock. Append to preserve existing class ids. *)
  |> Fun.flip Array.append
       [|
         area "scree"
           (is "natural" [ "scree"; "blockfield" ])
           [ fill ~min_zoom:10. ~z:14 (hex 0xe7e4df) ];
         area "shingle"
           (is "natural" [ "shingle" ])
           [ fill ~min_zoom:10. ~z:14 (hex 0xe8dfc9) ];
         (* Made by {!Markings}: no tags select them. Over the pitch, under the
            buildings. *)
         line "pitch_marking" (any [])
           [
             stroke ~min_zoom:16.5 ~fade:17. ~z:17 (hex 0xf6fbf8)
               (metres 0.12 ~min_px:0.8 ~max_px:1.6);
           ];
         (* Over the roads of the ground level and their arrows (Layering), under the
            bridges. Its width is that of the road, by bucket ({!crossing_widths}). *)
         line "crossing" (any [])
           [
             stroke ~min_zoom:17.5 ~fade:18. ~z:(78 + 50) (hex 0xffffff)
               (metres 6.5 ~min_px:0.8 ~max_px:17.);
           ];
       |]
  |> fun defs ->
  Array.append defs
    (building_parts
       (List.filter
          (fun (_, (c : style_class)) ->
            List.exists (String.equal c.name)
              [ "building"; "building_major"; "building_light" ])
          (Array.to_list defs)))
  (* Split out of wetland. Append to preserve existing class ids. *)
  |> Fun.flip Array.append
       [|
         area "mud" (is "natural" [ "mud" ])
           [
             fill ~min_zoom:10. ~z:21 (hex 0xe0d3c3);
             (* Bare and wet: sparse dots, no tufts. *)
             pattern ~min_zoom:12. ~z:21 (hex ~a:0.6 0x8f7b66)
               (grid Dots ~stagger:true ~spacing:10. ~row:7. 1.6);
           ];
         (* As sand, but over the water. *)
         area "shoal" (is "natural" [ "shoal" ])
           [
             fill ~min_zoom:10. ~z:21 (hex 0xfff1ba);
             pattern ~min_zoom:14. ~z:21 (hex ~a:0.6 0xc2a25c)
               (grid Dots ~stagger:true ~spacing:6. ~row:5. 1.2);
           ];
         (* Shallow: paler than the water. The outline tells the pans apart. *)
         area "salt_pond" salt_pond
           [
             fill ~min_zoom:10. ~z:20 (hex 0xcbe5ea);
             stroke ~pass:Outline ~min_zoom:14.5 ~z:20 (hex 0x8fbccb)
               (pixels 0.8);
           ];
         (* Oyster beds and the like, on the mud or in the sea. *)
         area "aquaculture"
           (is "landuse" [ "aquaculture" ])
           [
             fill ~min_zoom:11. ~z:21 (hex 0xbfd3d6);
             pattern ~min_zoom:14. ~z:21 (hex ~a:0.6 0x5a8794)
               (hatch ~angle:90. ~spacing:6. 1.);
           ];
         (* Under the pitches, over the trees. *)
         area "sports_centre"
           (is "leisure" [ "sports_centre"; "stadium" ])
           [
             fill ~min_zoom:10. ~z:15 (hex 0xdffce2);
             stroke ~pass:Outline ~min_zoom:16. ~z:15 (hex 0x9ccfae) (pixels 1.);
           ];
         area "apron"
           (is "aeroway" [ "apron"; "helipad" ])
           [ fill ~min_zoom:11. ~z:15 (hex 0xd3d3dd) ];
         area "farmyard"
           (is "landuse" [ "farmyard" ])
           [ fill ~min_zoom:11. ~z:10 (hex 0xf0dcc0) ];
         area "golf_fairway"
           (is "golf" [ "fairway"; "driving_range" ])
           [ fill ~min_zoom:12. ~z:13 (hex 0xb4eab0) ];
         area "golf_green"
           (is "golf" [ "green"; "tee" ])
           [
             fill ~min_zoom:13. ~z:13 (hex 0x8fdc97);
             stroke ~pass:Outline ~min_zoom:16. ~z:13 (hex 0x6dbb78) (pixels 1.);
           ];
         area "camp_site"
           (is "tourism" [ "camp_site"; "caravan_site" ])
           [
             fill ~min_zoom:12. ~z:13 (hex 0xdef6c0);
             stroke ~pass:Outline ~min_zoom:14. ~z:15 (hex 0x9cc06a) (pixels 1.);
           ];
         area "dam_area" (is "waterway" [ "dam" ])
           [ fill ~min_zoom:13. ~z:26 (hex 0xb5b5b5) ];
         area "landfill"
           (is "landuse" [ "landfill" ])
           [
             fill ~min_zoom:10. ~z:10 (hex 0xbdb59a);
             pattern ~min_zoom:13. ~z:10 (hex ~a:0.5 0x7d745c)
               (grid Dots ~stagger:true ~spacing:11. ~row:9. 2.5);
           ];
         (* The ways closed to all ({!private_kinds}): no tags select them. Greyed, with
            longer gaps, a zoom level later than the others. *)
         line "path_private" (any [])
           [
             stroke ~min_zoom:15. ~z:50
               ~dash:(dashes ~widths:(2., 2.5) 2.5 3.5)
               (hex 0x8c7773)
               (metres 1.5 ~min_px:0.8 ~max_px:2.2);
           ];
         line "track_private" (any [])
           [
             stroke ~min_zoom:14. ~z:52
               ~dash:(dashes ~widths:(2.5, 2.5) 4. 5.)
               (hex 0x8d7f62)
               (metres 2.5 ~min_px:0.8 ~max_px:4.);
           ];
         line "steps_private" (any [])
           [
             stroke ~min_zoom:16. ~z:53 ~dash:(dashes 2. 1.5) (hex 0x95827e)
               (metres 2. ~min_px:1.5 ~max_px:6.);
           ];
         (* Kinds of wetland ({!wetland_kinds}): no tags select them. The ground of a
            wood or of a meadow under the bars of the marshes. *)
         area "swamp" (any [])
           [
             fill ~min_zoom:10. ~z:21 (hex 0xadd19e);
             pattern ~min_zoom:12. ~z:21 (hex ~a:0.7 0x4d8fb8)
               (grid Bars ~stagger:true ~thickness:1. ~spacing:12. ~row:6. 6.);
           ];
         area "wet_meadow" (any [])
           [
             fill ~min_zoom:10. ~z:21 (hex 0xcdebb0);
             pattern ~min_zoom:12. ~z:21 (hex ~a:0.7 0x4d8fb8)
               (grid Bars ~stagger:true ~thickness:1. ~spacing:12. ~row:6. 6.);
           ];
         (* The long rivers below the zoom of "river" ({!long_river}): no tags select
            them, and no tier from that zoom has them. Longest first. *)
         line "river_200km" (any []) (long_river_layers 6.);
         line "river_100km" (any []) (long_river_layers 8.);
         line "river_50km" (any []) (long_river_layers 9.);
         (* The circuits, karting and motocross tracks: under the roads. *)
         line "raceway"
           (all [ is "highway" [ "raceway" ]; not_ in_tunnel ])
           [
             stroke ~pass:Casing ~min_zoom:13. ~extra_px:1.6 ~z:56
               (hex 0xb07f8a)
               (metres 7. ~min_px:1.2 ~max_px:12.);
             stroke ~min_zoom:12.5 ~z:57 (hex 0xf3c3cd)
               (metres 7. ~min_px:1.2 ~max_px:12.);
           ];
         (* Ticks on both sides, from the edge of the road that runs on most dykes
            ({!Markings.dykes}). *)
         line "dyke" (is "man_made" [ "dyke" ])
           (let ticks side =
              stroke ~min_zoom:14. ~z:54
                ~dash:(dashes ~ornament:true 1.2 4.)
                ~offset:
                  {
                    ref_width = metres 9.5 ~min_px:1.2 ~max_px:27.;
                    ref_k = 0.5 *. side;
                    px = 2.8 *. side;
                  }
                (hex 0x8d8672) (pixels 3.)
            in
            [
              stroke ~min_zoom:14. ~z:54 (hex 0x8d8672) (pixels 1.);
              ticks 1.;
              ticks (-1.);
            ]);
       |]
  |> fun defs -> Array.append defs (low_tunnels defs)

let classes = Array.map snd class_defs

let road_of_lanes name =
  let rec strip = function
    | [] -> name
    | suffix :: rest ->
        if String.ends_with ~suffix name then
          String.sub name 0 (String.length name - String.length suffix)
        else strip rest
  in
  strip [ "_lanes"; "_lane_right"; "_lane_left" ]

let preds = Array.map fst class_defs

let vocabulary =
  let rec words acc = function
    | Is (k, vs) -> List.fold_left (fun acc v -> (k, v) :: acc) acc vs
    | Has k -> (k, "yes") :: (k, "no") :: acc
    | Any ps | All ps -> List.fold_left words acc ps
    | Not p -> words acc p
    | Int_tag (k, low, high) ->
        let near = [ low - 1; low; high; high + 1 ] in
        let near = List.filter (fun n -> -100 < n && n < 100) near in
        List.fold_left (fun acc n -> (k, string_of_int n) :: acc) acc near
  in
  Array.fold_left words [] preds
  |> List.sort_uniq (fun (k, v) (k', v') ->
      match String.compare k k' with 0 -> String.compare v v' | c -> c)

let count = Array.length classes
let name i = classes.(i).name

let geometry_equal a b =
  match (a, b) with Area, Area | Line, Line -> true | _ -> false

let class_named name =
  Option.get (Array.find_index (fun c -> String.equal c.name name) classes)

(* The classes of some kinds of wetland, by the value of the key "wetland": looked at
   once the class is "wetland", so that a wet meadow that is landuse=meadow too stays
   one, though its class is at the end of the table. *)
let wetland = class_named "wetland"

let wetland_kinds =
  [
    ("tidalflat", class_named "mud");
    ("swamp", class_named "swamp");
    ("wet_meadow", class_named "wet_meadow");
  ]

(* The class of a way that is private, by the class it would have had: also looked at
   once that one is known, whatever it was told by (its surface, its bicycles). *)
let private_kinds =
  let to_ name is_private from =
    let cls = Some (class_named name) in
    List.map (fun n -> (class_named n, (is_private, cls))) from
  in
  let with_lanes n = [ n; n ^ "_lanes"; n ^ "_lane_right"; n ^ "_lane_left" ] in
  let kinds = Array.make (Array.length classes) ((fun _ -> false), None) in
  to_ "path_private" closed_path
    [ "footway"; "cycle_path"; "cycleway"; "alpine_path" ]
  @ to_ "track_private" closed_path [ "track"; "track_paved" ]
  @ to_ "steps_private" (closed_to Access.foot) [ "steps" ]
  @ to_ "service_private" closed_path [ "pedestrian" ]
  @ to_ "service_private" closed_road [ "service" ]
  @ to_ "minor_private" closed_road
      ([ "minor_unpaved"; "living_street"; "tertiary_link" ]
      @ with_lanes "minor" @ with_lanes "tertiary")
  |> List.iter (fun (i, k) -> kinds.(i) <- k);
  kinds

let classify geometry tags =
  let rec go i =
    if i = count then -1
    else
      let c = classes.(i) in
      if geometry_equal c.geometry geometry && c.select tags then
        if i = wetland then
          Option.value ~default:i
            (Option.bind (assoc_str "wetland" tags) (fun v ->
                 assoc_str v wetland_kinds))
        else
          match private_kinds.(i) with
          | is_private, Some cls when is_private tags -> cls
          | _ -> i
      else go (i + 1)
  in
  go 0

(* The track laid in a road mapped as one way with it (highway=tertiary and
   railway=tram): the way has the class of the road, first in the table, and its track
   is a line of its own, of the class it would have without the road. *)
let track_names = [ "tram"; "rail"; "rail_service"; "subway"; "tunnel_rail" ]

let is_track =
  Array.map (fun c -> List.exists (String.equal c.name) track_names) classes

let track_class tags cls =
  let has k = Option.is_some (assoc_str k tags) in
  if cls < 0 || is_track.(cls) || not (has "highway" && has "railway") then -1
  else
    let c =
      classify Line
        (List.filter (fun (k, _) -> not (String.equal k "highway")) tags)
    in
    if c >= 0 && is_track.(c) then c else -1

module C = Engine.Slice.String_list_codes

(* Compact open-addressed int -> int table (power-of-two capacity, -1 = empty key). *)
type int_map = { keys : int array; vals : int array; mask : int }

let empty_int_map = { keys = [| -1 |]; vals = [| -1 |]; mask = 0 }

let make_int_map pairs =
  let n = List.length pairs in
  if n = 0 then empty_int_map
  else
    let cap =
      let rec go c = if c >= max 8 (n * 4) then c else go (c lsl 1) in
      go 8
    in
    let mask = cap - 1 in
    let keys = Array.make cap (-1) and vals = Array.make cap (-1) in
    List.iter
      (fun (k, v) ->
        if k >= 0 then
          let rec ins slot =
            let cur = Array.unsafe_get keys slot in
            if cur = -1 then begin
              Array.unsafe_set keys slot k;
              Array.unsafe_set vals slot v
            end
            else if cur = k then ()
            else ins ((slot + 1) land mask)
          in
          ins (((k * 0x9e3779b9) lsr 20) land mask))
      pairs;
    { keys; vals; mask }

let[@inline always] map_find m k =
  let keys = m.keys and mask = m.mask in
  let rec go slot =
    let cur = Array.unsafe_get keys slot in
    if cur = k then Array.unsafe_get m.vals slot
    else if cur = -1 then -1
    else go ((slot + 1) land mask)
  in
  go (((k * 0x9e3779b9) lsr 20) land mask)

module String_tbl = Hashtbl.Make (String)
module Int_tbl = Hashtbl.Make (Int)

(* Collect all string values mentioned for a given key across [preds] of a geometry. *)
let collect_values geometry key =
  let seen = String_tbl.create 32 in
  let rec walk = function
    | Is (k, vs) when String.equal k key ->
        List.iter (fun v -> String_tbl.replace seen v ()) vs
    | Any ps | All ps -> List.iter walk ps
    | Not p -> walk p
    | Is _ | Has _ | Int_tag _ -> ()
  in
  for i = 0 to count - 1 do
    if geometry_equal classes.(i).geometry geometry then walk preds.(i)
  done;
  String_tbl.fold (fun v () acc -> v :: acc) seen []

let line_values key = collect_values Line key

let build_line_classifier kc vc =
  let k_hw = C.find_code kc "highway" in
  let k_rw = C.find_code kc "railway" in
  let k_pt = C.find_code kc "public_transport" in
  let k_ww = C.find_code kc "waterway" in
  let k_aero = C.find_code kc "aeroway" in
  let k_aerial = C.find_code kc "aerialway" in
  let k_mm = C.find_code kc "man_made" in
  let k_route = C.find_code kc "route" in
  let k_nat = C.find_code kc "natural" in
  let k_bar = C.find_code kc "barrier" in
  let k_pow = C.find_code kc "power" in
  let k_leis = C.find_code kc "leisure" in
  let k_tun = C.find_code kc "tunnel" in
  let k_svc = C.find_code kc "service" in
  let k_fw = C.find_code kc "footway" in
  let k_acc = C.find_code kc "access" in
  let k_foot = C.find_code kc "foot" in
  let k_surf = C.find_code kc "surface" in
  let k_tt = C.find_code kc "tracktype" in
  let k_int = C.find_code kc "intermittent" in
  let k_sac = C.find_code kc "sac_scale" in
  let k_bic = C.find_code kc "bicycle" in
  let k_ford = C.find_code kc "ford" in
  let k_cs = C.find_code kc "cyclestreet" in
  let k_br = C.find_code kc "bicycle_road" in
  let k_loc = C.find_code kc "location" in
  let k_layer = C.find_code kc "layer" in
  let k_level = C.find_code kc "level" in
  let k_indoor = C.find_code kc "indoor" in
  let k_disused = C.find_code kc "disused" in
  let k_abandoned = C.find_code kc "abandoned" in
  let k_leaf = C.find_code kc "leaf_type" in
  let k_genus = C.find_code kc "genus" in
  let v_yes = C.find_code vc "yes" in
  let v_tree_row = C.find_code vc "tree_row" in
  let v_platform = C.find_code vc "platform" in
  let v_underground = C.find_code vc "underground" in
  let v_designated = C.find_code vc "designated" in
  let v_stepping_stones = C.find_code vc "stepping_stones" in
  let v_culvert = C.find_code vc "culvert" in
  let v_bldg_pass = C.find_code vc "building_passage" in
  let v_flooded = C.find_code vc "flooded" in
  let v_parking_aisle = C.find_code vc "parking_aisle" in
  let v_driveway = C.find_code vc "driveway" in
  let v_spur = C.find_code vc "spur" in
  let v_siding = C.find_code vc "siding" in
  let v_yard = C.find_code vc "yard" in
  let v_crossover = C.find_code vc "crossover" in
  let v_sidewalk = C.find_code vc "sidewalk" in
  let v_crossing = C.find_code vc "crossing" in
  let v_island = C.find_code vc "traffic_island" in
  let v_grade1 = C.find_code vc "grade1" in
  let v_track = C.find_code vc "track" in
  let make_code_set vs =
    List.filter_map
      (fun v ->
        let c = C.find_code vc v in
        if c < 0 then None else Some (c, 1))
      vs
    |> make_int_map
  in
  let unpaved_surf = make_code_set unpaved_surface_values in
  let paved_surf = make_code_set paved_surface_values in
  let alpine_sac_set = make_code_set alpine_sac_values in
  let denied = make_code_set Access.denied_values in
  let make_val_map key extra =
    let vals = collect_values Line key in
    let pairs =
      List.filter_map
        (fun v ->
          let vc_code = C.find_code vc v in
          if vc_code < 0 then None
          else
            let cls = classify Line ((key, v) :: extra) in
            if cls < 0 then None else Some (vc_code, cls))
        vals
    in
    make_int_map pairs
  in
  let hw_normal = make_val_map "highway" [] in
  let hw_service_minor =
    make_val_map "highway" [ ("service", "parking_aisle") ]
  in
  let hw_tunnel = make_val_map "highway" [ ("tunnel", "yes") ] in
  let hw_tunnel_pavement =
    make_val_map "highway" [ ("tunnel", "yes"); ("footway", "sidewalk") ]
  in
  let hw_pavement = make_val_map "highway" [ ("footway", "sidewalk") ] in
  let hw_pavement_service_minor =
    make_val_map "highway"
      [ ("footway", "sidewalk"); ("service", "parking_aisle") ]
  in
  let rw_normal = make_val_map "railway" [] in
  let rw_tunnel = make_val_map "railway" [ ("tunnel", "yes") ] in
  let pt_normal = make_val_map "public_transport" [] in
  let ww_normal = make_val_map "waterway" [] in
  let ww_tunnel = make_val_map "waterway" [ ("tunnel", "yes") ] in
  let aero_map = make_val_map "aeroway" [] in
  let aerial_map = make_val_map "aerialway" [] in
  let mm_map = make_val_map "man_made" [] in
  let route_map = make_val_map "route" [] in
  let nat_map = make_val_map "natural" [] in
  let bar_map = make_val_map "barrier" [] in
  let pow_map = make_val_map "power" [] in
  let leis_map = make_val_map "leisure" [] in
  (* Roads that may have cycle lanes ({!lane_classes}): with a cycleway key, their class
     depends on more tags (the lanes' sides, oneway): the whole predicate, on the
     row's tags. *)
  let k_cycle =
    List.map (C.find_code kc)
      [ "cycleway"; "cycleway:left"; "cycleway:right"; "cycleway:both" ]
    |> List.filter (fun k -> k >= 0)
    |> Array.of_list
  in
  let line_key_map =
    let pairs = ref [] in
    let add k slot = if k >= 0 then pairs := (k, slot) :: !pairs in
    add k_hw 0;
    add k_tun 1;
    add k_svc 2;
    add k_fw 3;
    add k_rw 4;
    add k_pt 5;
    add k_ww 6;
    add k_aero 7;
    add k_aerial 8;
    add k_mm 9;
    add k_route 10;
    add k_nat 11;
    add k_bar 12;
    add k_pow 13;
    add k_leis 14;
    add k_acc 15;
    add k_surf 16;
    add k_tt 17;
    add k_int 18;
    add k_sac 19;
    add k_bic 20;
    add k_ford 21;
    add k_cs 22;
    add k_br 23;
    add k_loc 24;
    add k_indoor 25;
    add k_layer 26;
    add k_level 26;
    Array.iter (fun k -> add k 27) k_cycle;
    add k_disused 28;
    add k_abandoned 28;
    add k_leaf 29;
    add k_genus 29;
    add k_foot 30;
    make_int_map !pairs
  in
  let lane_base =
    Array.map
      (fun (cl : style_class) ->
        Array.exists
          (fun (cl' : style_class) ->
            String.equal cl'.name (cl.name ^ "_lanes"))
          classes)
      classes
  in
  let row_tags kc vc k0 v0 len =
    List.init len (fun j ->
        ( C.get_string kc (C.code kc (k0 + j)),
          C.get_string vc (C.code vc (v0 + j)) ))
  in
  fun kc vc k0 v0 len ->
    let v_hw = ref (-1) and v_rw = ref (-1) and v_pt = ref (-1) in
    let v_ww = ref (-1) and cycle = ref false in
    let v_aero = ref (-1) and v_aerial = ref (-1) and v_mm = ref (-1) in
    let v_route = ref (-1) and v_nat = ref (-1) and v_bar = ref (-1) in
    let v_pow = ref (-1) and v_leis = ref (-1) and v_tun = ref (-1) in
    let v_svc = ref (-1) and v_fw = ref (-1) in
    let v_acc = ref (-1) and v_surf = ref (-1) and v_tt = ref (-1) in
    let v_int = ref (-1) and v_sac = ref (-1) and v_bic = ref (-1) in
    let v_ford = ref (-1) and v_cs = ref (-1) and v_br = ref (-1) in
    let has_subsurface = ref false
    and has_disused = ref false
    and has_tree_tag = ref false
    and foot_denied = ref false in
    for j = 0 to len - 1 do
      let k = C.code kc (k0 + j) in
      if k = k_hw then (if !v_hw < 0 then v_hw := C.code vc (v0 + j))
      else
        let slot = map_find line_key_map k in
        if slot >= 0 then
          match slot with
          | 1 -> if !v_tun < 0 then v_tun := C.code vc (v0 + j)
          | 2 -> if !v_svc < 0 then v_svc := C.code vc (v0 + j)
          | 3 -> if !v_fw < 0 then v_fw := C.code vc (v0 + j)
          | 4 -> if !v_rw < 0 then v_rw := C.code vc (v0 + j)
          | 5 -> if !v_pt < 0 then v_pt := C.code vc (v0 + j)
          | 6 -> if !v_ww < 0 then v_ww := C.code vc (v0 + j)
          | 7 -> if !v_aero < 0 then v_aero := C.code vc (v0 + j)
          | 8 -> if !v_aerial < 0 then v_aerial := C.code vc (v0 + j)
          | 9 -> if !v_mm < 0 then v_mm := C.code vc (v0 + j)
          | 10 -> if !v_route < 0 then v_route := C.code vc (v0 + j)
          | 11 -> if !v_nat < 0 then v_nat := C.code vc (v0 + j)
          | 12 -> if !v_bar < 0 then v_bar := C.code vc (v0 + j)
          | 13 -> if !v_pow < 0 then v_pow := C.code vc (v0 + j)
          | 14 -> if !v_leis < 0 then v_leis := C.code vc (v0 + j)
          | 15 -> if !v_acc < 0 then v_acc := C.code vc (v0 + j)
          | 16 -> if !v_surf < 0 then v_surf := C.code vc (v0 + j)
          | 17 -> if !v_tt < 0 then v_tt := C.code vc (v0 + j)
          | 18 -> if !v_int < 0 then v_int := C.code vc (v0 + j)
          | 19 -> if !v_sac < 0 then v_sac := C.code vc (v0 + j)
          | 20 -> if !v_bic < 0 then v_bic := C.code vc (v0 + j)
          | 21 -> if !v_ford < 0 then v_ford := C.code vc (v0 + j)
          | 22 -> if !v_cs < 0 then v_cs := C.code vc (v0 + j)
          | 23 -> if !v_br < 0 then v_br := C.code vc (v0 + j)
          | 24 ->
              if C.code vc (v0 + j) = v_underground then has_subsurface := true
          | 25 -> if C.code vc (v0 + j) = v_yes then has_subsurface := true
          | 26 -> has_subsurface := true
          | 27 -> cycle := true
          | 28 -> if C.code vc (v0 + j) = v_yes then has_disused := true
          | 29 -> has_tree_tag := true
          | 30 ->
              if map_find denied (C.code vc (v0 + j)) >= 0 then
                foot_denied := true
          | _ -> ()
    done;
    let is_platform_cand =
      (!v_pt >= 0 && !v_pt = v_platform)
      || (!v_rw >= 0 && !v_rw = v_platform)
      || (!v_hw >= 0 && !v_hw = v_platform)
    in
    let needs_slow =
      !foot_denied
      || (!v_acc >= 0 && map_find denied !v_acc >= 0)
      || (!has_subsurface && is_platform_cand)
      || !v_surf >= 0
         && (map_find unpaved_surf !v_surf >= 0
            || !v_hw >= 0 && !v_hw = v_track
               && map_find paved_surf !v_surf >= 0)
      || (!v_tt >= 0 && !v_tt = v_grade1)
      || (!v_int >= 0 && !v_int = v_yes)
      || (!v_sac >= 0 && map_find alpine_sac_set !v_sac >= 0)
      || (!v_bic >= 0 && !v_bic = v_designated)
      || (!v_ford >= 0 && (!v_ford = v_yes || !v_ford = v_stepping_stones))
      || (!v_cs >= 0 && !v_cs = v_yes)
      || (!v_br >= 0 && !v_br = v_yes)
      || !v_rw >= 0 && !v_svc >= 0
         && (!v_svc = v_spur || !v_svc = v_siding || !v_svc = v_yard
           || !v_svc = v_crossover)
      || (!v_hw >= 0 && !v_rw >= 0)
      || (!v_hw >= 0 && !v_pt >= 0)
      || (!v_rw >= 0 && !v_pt >= 0)
      || (!v_hw >= 0 && !v_ww >= 0)
      || ((!has_disused || !v_mm >= 0) && !v_ww >= 0)
      || (!has_tree_tag && !v_nat >= 0 && !v_nat = v_tree_row)
    in
    if needs_slow then classify Line (row_tags kc vc k0 v0 len)
    else
      let tun =
        !v_tun >= 0
        && (!v_tun = v_yes || !v_tun = v_culvert || !v_tun = v_bldg_pass
          || !v_tun = v_flooded)
      in
      let r =
        if !v_hw >= 0 then
          let tbl =
            let pavement =
              !v_fw >= 0
              && (!v_fw = v_sidewalk || !v_fw = v_crossing || !v_fw = v_island)
            in
            if tun then if pavement then hw_tunnel_pavement else hw_tunnel
            else
              let svc_minor =
                !v_svc >= 0 && (!v_svc = v_parking_aisle || !v_svc = v_driveway)
              in
              if svc_minor && pavement then hw_pavement_service_minor
              else if svc_minor then hw_service_minor
              else if pavement then hw_pavement
              else hw_normal
          in
          map_find tbl !v_hw
        else -1
      in
      let r =
        if r >= 0 && !cycle && lane_base.(r) then
          classify Line (row_tags kc vc k0 v0 len)
        else r
      in
      (* The first class in the order of the table, whichever the key. *)
      let[@inline] or_ r map v =
        if v < 0 then r
        else
          let c = map_find map v in
          if c >= 0 && (r < 0 || c < r) then c else r
      in
      let r = or_ r (if tun then rw_tunnel else rw_normal) !v_rw in
      let r = if tun then r else or_ r pt_normal !v_pt in
      let r = or_ r (if tun then ww_tunnel else ww_normal) !v_ww in
      let r = or_ r aero_map !v_aero in
      let r = or_ r aerial_map !v_aerial in
      let r = or_ r mm_map !v_mm in
      let r = or_ r route_map !v_route in
      let r = or_ r nat_map !v_nat in
      let r = or_ r bar_map !v_bar in
      let r = or_ r pow_map !v_pow in
      or_ r leis_map !v_leis

let build_area_classifier kc vc =
  let v_no = C.find_code vc "no" in
  let v_yes = C.find_code vc "yes" in
  let k_building = C.find_code kc "building" in
  let k_location = C.find_code kc "location" in
  let v_underground = C.find_code vc "underground" in
  let k_layer = C.find_code kc "layer" in
  let k_level = C.find_code kc "level" in
  let k_tunnel = C.find_code kc "tunnel" in
  let v_culvert = C.find_code vc "culvert" in
  let v_bldg_pass = C.find_code vc "building_passage" in
  let v_flooded = C.find_code vc "flooded" in
  let k_indoor = C.find_code kc "indoor" in
  let k_intermittent = C.find_code kc "intermittent" in
  let v_admin = C.find_code vc "administrative" in
  let k_leaf = C.find_code kc "leaf_type" in
  let v_needle = C.find_code vc "needleleaved" in
  let v_mixed = C.find_code vc "mixed" in
  let k_wetland = C.find_code kc "wetland" in
  let wetland_kinds =
    make_int_map
      (List.map (fun (v, cls) -> (C.find_code vc v, cls)) wetland_kinds)
  in
  let v_salt_pond = C.find_code vc "salt_pond" in
  let wood = class_named "wood"
  and wood_conifer = class_named "wood_conifer"
  and wood_mixed = class_named "wood_mixed" in
  let key_info : (int ref * int Int_tbl.t) String_tbl.t =
    String_tbl.create 32
  in
  let get_key k =
    match String_tbl.find_opt key_info k with
    | Some e -> e
    | None ->
        let e = (ref max_int, Int_tbl.create 16) in
        String_tbl.add key_info k e;
        e
  in
  let admin_rules = ref [] in
  let cls_admin_min = ref max_int in
  let rec register cls = function
    | Has k ->
        let has_cls, _ = get_key k in
        if cls < !has_cls then has_cls := cls
    | Is (k, vs) ->
        let _, vtbl = get_key k in
        List.iter
          (fun v ->
            let vc_code = C.find_code vc v in
            if vc_code >= 0 then
              match Int_tbl.find_opt vtbl vc_code with
              | Some prev when prev <= cls -> ()
              | _ -> Int_tbl.replace vtbl vc_code cls)
          vs
    | Any ps -> List.iter (register cls) ps
    | All [ p ] -> register cls p
    | All
        [
          Is ("boundary", [ "administrative" ]);
          Int_tag ("admin_level", low, high);
        ] ->
        admin_rules := (cls, low, high) :: !admin_rules;
        if cls < !cls_admin_min then cls_admin_min := cls
    | All
        [
          Has (("building" | "building:part") as k);
          Not (Is ("location", [ "underground" ]));
          Not (Int_tag ("layer", _, -1));
        ] ->
        register cls (Has k)
    | All
        [
          Is ("building", vs);
          Not (Is ("location", [ "underground" ]));
          Not (Int_tag ("layer", _, -1));
        ] ->
        register cls (Is ("building", vs))
    | All
        [
          p;
          All
            [
              Not (Is ("location", [ "underground" ]));
              Not (Is ("tunnel", _));
              Not (Int_tag ("layer", _, -1));
              Not (Int_tag ("level", _, -1));
              Not (Is ("indoor", [ "yes" ]));
            ];
        ] ->
        register cls p
    | All [ p; Not (Is ("tunnel", _)) ] ->
        (* Exact fallback for the rows in a tunnel. *)
        register cls p
    | All [ p; Not (Is ("landuse", [ "salt_pond" ])) ] ->
        (* Exact fallback for the salt ponds. *)
        register cls p
    | All [ _; Is ("leaf_type", _) ] ->
        (* The kinds of wood: after the class, below. *)
        ()
    | All [ _; Is ("intermittent", [ "yes" ]) ] ->
        (* Handled via exact fallback whenever intermittent=yes is present. *)
        ()
    | _ ->
        invalid_arg
          "Style.build_area_classifier: unsupported area predicate shape"
  in
  for i = 0 to count - 1 do
    if geometry_equal classes.(i).geometry Area then register i preds.(i)
  done;
  let admin_rules = Array.of_list (List.rev !admin_rules) in
  let cls_admin_min = !cls_admin_min in
  (* Assign compact slot indices: slot 0 is reserved for "building". *)
  let slots_has = ref [ 0 ] in
  let slots_vmaps = ref [ empty_int_map ] in
  let key_pairs = ref [] in
  let next_slot = ref 1 in
  let slot_boundary = ref (-1) in
  String_tbl.iter
    (fun k (has_cls, vtbl) ->
      if not (String.equal k "building") then
        let kcode = C.find_code kc k in
        if kcode >= 0 then begin
          let slot = !next_slot in
          incr next_slot;
          if String.equal k "boundary" then slot_boundary := slot;
          key_pairs := (kcode, slot) :: !key_pairs;
          slots_has := !has_cls :: !slots_has;
          let vpairs =
            Int_tbl.fold (fun vc_c cls acc -> (vc_c, cls) :: acc) vtbl []
          in
          slots_vmaps := make_int_map vpairs :: !slots_vmaps
        end)
    key_info;
  let slot_boundary =
    if !slot_boundary >= 0 then !slot_boundary
    else
      let kcode = C.find_code kc "boundary" in
      if kcode >= 0 && v_admin >= 0 && Array.length admin_rules > 0 then begin
        let slot = !next_slot in
        incr next_slot;
        key_pairs := (kcode, slot) :: !key_pairs;
        slots_has := max_int :: !slots_has;
        slots_vmaps := empty_int_map :: !slots_vmaps;
        slot
      end
      else -1
  in
  let slot_admin_level =
    let kcode = C.find_code kc "admin_level" in
    if kcode >= 0 && slot_boundary >= 0 then begin
      let slot = !next_slot in
      incr next_slot;
      key_pairs := (kcode, slot) :: !key_pairs;
      slots_has := max_int :: !slots_has;
      slots_vmaps := empty_int_map :: !slots_vmaps;
      slot
    end
    else -1
  in
  assert (!next_slot < 30);
  let key_map = make_int_map !key_pairs in
  let slot_has_cls = Array.of_list (List.rev !slots_has) in
  let slot_val_maps = Array.of_list (List.rev !slots_vmaps) in
  let has_building_cls, building_val_map =
    match String_tbl.find_opt key_info "building" with
    | Some (r, vtbl) ->
        let vpairs =
          Int_tbl.fold (fun vc_c cls acc -> (vc_c, cls) :: acc) vtbl []
        in
        (!r, make_int_map vpairs)
    | None -> (max_int, empty_int_map)
  in
  let row_tags kc vc k0 v0 len =
    List.init len (fun j ->
        ( C.get_string kc (C.code kc (k0 + j)),
          C.get_string vc (C.code vc (v0 + j)) ))
  in
  fun kc vc k0 v0 len ->
    let best = ref max_int in
    let seen = ref 0 in
    let building_val = ref (-1) in
    let underground = ref false in
    let layer_code = ref (-1) in
    let has_subsurface = ref false in
    let has_intermittent = ref false in
    let has_admin = ref false in
    let admin_lv_code = ref (-1) in
    let leaf = ref (-1) in
    let wetland_kind = ref (-1) and salt_pond = ref false in
    for idx = 0 to len - 1 do
      let k = C.code kc (k0 + idx) in
      if k = k_building then
        begin if !seen land 1 = 0 then begin
          seen := !seen lor 1;
          let v = C.code vc (v0 + idx) in
          if v <> v_no then building_val := v
        end
        end
      else if k = k_location then
        begin if C.code vc (v0 + idx) = v_underground then begin
          underground := true;
          has_subsurface := true
        end
        end
      else if k = k_layer then
        begin if !layer_code < 0 then layer_code := C.code vc (v0 + idx)
        end
      else if k = k_level then has_subsurface := true
      else if k = k_leaf then leaf := C.code vc (v0 + idx)
      else if k = k_wetland then
        wetland_kind := map_find wetland_kinds (C.code vc (v0 + idx))
      else if k = k_tunnel then begin
        let v = C.code vc (v0 + idx) in
        if v = v_yes || v = v_culvert || v = v_bldg_pass || v = v_flooded then
          has_subsurface := true
      end
      else if k = k_indoor then
        begin if C.code vc (v0 + idx) = v_yes then has_subsurface := true
        end
      else if k = k_intermittent then
        begin if C.code vc (v0 + idx) = v_yes then has_intermittent := true
        end
      else begin
        let slot = map_find key_map k in
        if slot >= 0 then begin
          let bit = 1 lsl slot in
          if !seen land bit = 0 then begin
            seen := !seen lor bit;
            let v = C.code vc (v0 + idx) in
            if v = v_salt_pond then salt_pond := true;
            if slot = slot_admin_level then admin_lv_code := v
            else begin
              if slot = slot_boundary && v = v_admin then has_admin := true;
              let hc = Array.unsafe_get slot_has_cls slot in
              if hc < !best && v <> v_no then best := hc;
              let vm = Array.unsafe_get slot_val_maps slot in
              if vm.mask > 0 then
                let c = map_find vm v in
                if c >= 0 && c < !best then best := c
            end
          end
        end
      end
    done;
    if
      !has_intermittent || !has_subsurface || !salt_pond
      || !layer_code >= 0
         && (!building_val < 0 || !best < max_int || !has_admin)
    then classify Area (row_tags kc vc k0 v0 len)
    else begin
      (if !building_val >= 0 && not !underground then
         let bcls =
           let vc_cls =
             if building_val_map.mask > 0 then
               map_find building_val_map !building_val
             else -1
           in
           if vc_cls >= 0 && vc_cls < has_building_cls then vc_cls
           else has_building_cls
         in
         if bcls < !best then
           let ok =
             if !layer_code < 0 then true
             else
               match int_of_string_opt (C.get_string vc !layer_code) with
               | Some l -> l >= 0
               | None -> true
           in
           if ok then best := bcls);
      (if !has_admin && !admin_lv_code >= 0 && !best > cls_admin_min then
         match int_of_string_opt (C.get_string vc !admin_lv_code) with
         | Some n ->
             for r = 0 to Array.length admin_rules - 1 do
               let cls, low, high = Array.unsafe_get admin_rules r in
               if cls < !best && low <= n && n <= high then best := cls
             done
         | None -> ());
      if !best = max_int then -1
      else if !best = wood && !leaf >= 0 then
        if !leaf = v_needle then wood_conifer
        else if !leaf = v_mixed then wood_mixed
        else wood
      else if !best = wetland && !wetland_kind >= 0 then !wetland_kind
      else !best
    end

type compiled_table = {
  k_dict : C.dict_key;
  k_size : int;
  v_dict : C.dict_key;
  v_size : int;
  run : C.codes -> C.codes -> int -> int -> int -> int;
}

let area_cache : compiled_table option Domain.DLS.key =
  Domain.DLS.new_key (fun () -> None)

let line_cache : compiled_table option Domain.DLS.key =
  Domain.DLS.new_key (fun () -> None)

let build_compiled geometry kc vc =
  let run =
    match geometry with
    | Line -> build_line_classifier kc vc
    | Area -> build_area_classifier kc vc
  in
  {
    k_dict = C.dict_key kc;
    k_size = C.dict_size kc;
    v_dict = C.dict_key vc;
    v_size = C.dict_size vc;
    run;
  }

let compile_classifier geometry ~keys:kc ~values:vc =
  let cache = match geometry with Area -> area_cache | Line -> line_cache in
  let tbl =
    match Domain.DLS.get cache with
    | Some t
      when C.same_dict_key t.k_dict kc
           && t.k_size = C.dict_size kc
           && C.same_dict_key t.v_dict vc
           && t.v_size = C.dict_size vc ->
        t
    | _ ->
        let t = build_compiled geometry kc vc in
        Domain.DLS.set cache (Some t);
        t
  in
  let run = tbl.run in
  fun row ->
    let k0 = C.row_start kc row and k1 = C.row_end kc row in
    let v0 = C.row_start vc row in
    run kc vc k0 v0 (k1 - k0)

let compile_track_class ~keys:kc ~values:vc =
  let k_hw = C.find_code kc "highway" and k_rw = C.find_code kc "railway" in
  if k_hw < 0 || k_rw < 0 then fun _ _ -> -1
  else fun row cls ->
    let k0 = C.row_start kc row and k1 = C.row_end kc row in
    let hw = ref false and rw = ref false in
    for k = k0 to k1 - 1 do
      let c = C.code kc k in
      if c = k_hw then hw := true else if c = k_rw then rw := true
    done;
    if !hw && !rw then
      let v0 = C.row_start vc row in
      track_class
        (List.init (k1 - k0) (fun j ->
             ( C.get_string kc (C.code kc (k0 + j)),
               C.get_string vc (C.code vc (v0 + j)) )))
        cls
    else -1

let long_rivers =
  [|
    (200_000, class_named "river_200km");
    (100_000, class_named "river_100km");
    (50_000, class_named "river_50km");
  |]

let least_long_river =
  Array.fold_left (fun m (l, _) -> Int.min m l) max_int long_rivers

let long_river metres =
  match Array.find_opt (fun (least, _) -> metres >= least) long_rivers with
  | Some (_, c) -> c
  | None -> -1

let low_tunnel_classes =
  List.map (fun road -> (road, class_named (road ^ "_tunnel"))) low_tunnel_roads

let low_tunnel tags c =
  if c <> class_named "tunnel_major" then -1
  else
    Option.value ~default:(-1)
      (Option.bind (assoc_str "highway" tags) (fun v ->
           assoc_str v low_tunnel_classes))

let compile_low_tunnel ~keys:kc ~values:vc =
  let major = class_named "tunnel_major" in
  let k_hw = C.find_code kc "highway" in
  fun row cls ->
    if cls <> major || k_hw < 0 then -1
    else
      let k0 = C.row_start kc row and k1 = C.row_end kc row in
      let v0 = C.row_start vc row in
      let rec go k =
        if k >= k1 then -1
        else if C.code kc k = k_hw then
          low_tunnel
            [ ("highway", C.get_string vc (C.code vc (v0 + k - k0))) ]
            cls
        else go (k + 1)
      in
      go k0

let is_low_tunnel c = List.exists (fun (_, t) -> t = c) low_tunnel_classes
let is_long_river c = Array.exists (fun (_, r) -> r = c) long_rivers

let route_class =
  let classes cycle =
    Array.init 4 (fun rank ->
        let name = Route_sign.line_class ~cycle (Route_sign.of_rank rank) in
        Option.value ~default:(-1)
          (Array.find_index (fun c -> String.equal c.name name) classes))
  in
  let cycling = classes true and hiking = classes false in
  fun ~cycle rank -> (if cycle then cycling else hiking).(rank)

let has_fill_arr =
  Array.init count (fun i ->
      List.exists
        (fun l -> match l.pass with Fill -> true | _ -> false)
        classes.(i).layers)

let has_stroke_arr =
  Array.init count (fun i ->
      List.exists
        (fun l -> match l.pass with Fill -> false | _ -> true)
        classes.(i).layers)

let[@inline] has_fill i = Array.unsafe_get has_fill_arr i
let[@inline] has_stroke i = Array.unsafe_get has_stroke_arr i

let index name =
  match Array.find_index (fun c -> String.equal c.name name) classes with
  | Some i -> i
  | None -> invalid_arg ("Style.index: " ^ name)

(* The width of the roads that may have a pedestrian crossing: the classes with a
   casing among the vehicle roads. *)
let crossing_width c =
  let find pass =
    List.find_map
      (fun l -> if pass l.pass then Some l.paint.width else None)
      c.layers
  in
  match
    (road_of_lanes c.name, find (function Casing -> true | _ -> false))
  with
  | ( ( "trunk" | "trunk_link" | "primary" | "primary_link" | "secondary"
      | "secondary_link" | "tertiary" | "tertiary_link" | "cyclestreet"
      | "minor" | "minor_unpaved" | "minor_private" | "living_street"
      | "service" | "service_minor" | "service_private" ),
      Some _ ) ->
      find (function Inline -> true | _ -> false)
  | _ -> None

let same_width (a : Map_pack.width) (b : Map_pack.width) =
  a.metres =. b.metres && a.max_px =. b.max_px

let crossing_widths =
  Array.to_list classes
  |> List.filter_map crossing_width
  |> List.fold_left
       (fun l w -> if List.exists (same_width w) l then l else w :: l)
       []
  |> List.sort (fun (a : Map_pack.width) (b : Map_pack.width) ->
      match Float.compare a.metres b.metres with
      | 0 -> Float.compare a.max_px b.max_px
      | c -> c)
  |> Array.of_list

let crossing_bucket =
  let bucket =
    Array.map
      (fun c ->
        match crossing_width c with
        | None -> -1
        | Some w -> Option.get (Array.find_index (same_width w) crossing_widths))
      classes
  in
  fun c -> if c < 0 then -1 else bucket.(c)

let is_building =
  let t =
    Array.map
      (fun c ->
        match c.name with
        | "building" | "building_major" | "building_light" -> true
        | n ->
            Building_height.has_parts n
            || List.exists (String.equal n) Building_height.part_classes)
      classes
  in
  fun c -> c >= 0 && t.(c)

(* The buildings of a street often have consecutive ids: their bits are mixed. *)
let roof_tone id =
  let h = id * 0x9E3779B1 in
  let h = h lxor (h lsr 15) * 0x85EBCA6B in
  (h lsr 13) land 3

let compile_building_bucket ~id ~keys:kc ~values:vc =
  let k_height = C.find_code kc "height"
  and k_storeys = C.find_code kc "building:levels" in
  let bucket row level =
    Building_height.bucket ~level
      ~tone:(roof_tone (Engine.Slice.Int.get id row))
  in
  if k_height < 0 && k_storeys < 0 then fun row -> bucket row 0
  else fun row ->
    let k0 = C.row_start kc row and k1 = C.row_end kc row in
    let v0 = C.row_start vc row in
    let ch = ref (-1) and cs = ref (-1) in
    for j = k0 to k1 - 1 do
      let k = C.code kc j in
      if k = k_height && k_height >= 0 && !ch < 0 then
        ch := C.code vc (v0 + j - k0)
      else if k = k_storeys && k_storeys >= 0 && !cs < 0 then
        cs := C.code vc (v0 + j - k0)
    done;
    let level =
      if !ch < 0 && !cs < 0 then 0
      else
        let height = if !ch < 0 then None else Some (C.get_string vc !ch)
        and storeys = if !cs < 0 then None else Some (C.get_string vc !cs) in
        Building_height.of_tags ~height ~storeys
    in
    bucket row level

let background = hex 0xf2efe9
