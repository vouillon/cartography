let min (a : int) (b : int) = if a <= b then a else b
let levels = 4
let underpass_level = 3
let oneway_bit = 4
let contraflow_bit = 8
let buckets = 16
let step = 50

let layered_names =
  [
    "motorway";
    "motorway_link";
    "trunk";
    "trunk_link";
    "primary";
    "primary_link";
    "secondary";
    "secondary_link";
    "tertiary";
    "tertiary_link";
    "minor";
    "minor_unpaved";
    "minor_private";
    "living_street";
    "cyclestreet";
    "pedestrian";
    "construction";
    "service";
    "service_minor";
    "service_private";
    "sidewalk";
    "alpine_path";
    "cycle_path";
    "footway";
    "cycleway";
    "track";
    "track_paved";
    "ford";
    "steps";
    "path_private";
    "track_private";
    "steps_private";
    "platform_line";
    "rail";
    "rail_service";
    "tram";
    "subway";
  ]

let directed_names =
  [
    "motorway";
    "motorway_link";
    "trunk";
    "trunk_link";
    "primary";
    "primary_link";
    "secondary";
    "secondary_link";
    "tertiary";
    "tertiary_link";
    "minor";
    "minor_unpaved";
    "minor_private";
    "living_street";
    "cyclestreet";
    "pedestrian";
    "service";
    "service_private";
  ]

(* Line classes drawn with a stroke beside their line on one side (Map_pack.offset):
   their lines keep their direction (the sided bit in every tier, joined head to tail
   only). A class whose strokes beside it are symmetric (the same at the opposite
   offset: lanes on both sides of a road) is not sided: its lines reversed draw alike. *)
let beside_table =
  Array.init Style.count (fun c ->
      List.exists
        (fun (l : Style.layer) ->
          match l.paint.offset with
          | Some o -> o.ref_k <>. 0. || o.px <>. 0.
          | None -> false)
        Style.classes.(c).layers
      && match Style.classes.(c).geometry with Line -> true | Area -> false)

let sided_table =
  Array.init Style.count (fun c ->
      let offsets =
        List.filter_map
          (fun (l : Style.layer) ->
            match l.paint.offset with
            | Some o when o.ref_k <>. 0. || o.px <>. 0. -> Some (l, o)
            | _ -> None)
          Style.classes.(c).layers
      in
      let mirrored ((l : Style.layer), (o : Map_format.Map_pack.offset)) =
        List.exists
          (fun ((l' : Style.layer), (o' : Map_format.Map_pack.offset)) ->
            Poly.( = ) l'.pass l.pass && l'.z = l.z
            && Poly.( = ) o'.ref_width o.ref_width
            && o'.ref_k =. -.o.ref_k && o'.px =. -.o.px
            && Poly.( = )
                 { l'.paint with offset = None }
                 { l.paint with offset = None })
          offsets
      in
      (not (List.is_empty offsets))
      && (not (List.for_all mirrored offsets))
      && match Style.classes.(c).geometry with Line -> true | Area -> false)

let layered_table =
  Array.init Style.count (fun c ->
      List.exists
        (String.equal (Style.road_of_lanes (Style.name c)))
        layered_names)

let directed_table =
  Array.init Style.count (fun c ->
      List.exists
        (String.equal (Style.road_of_lanes (Style.name c)))
        directed_names)

let arrows_table =
  Array.init Style.count (fun c ->
      directed_table.(c)
      && List.exists
           (fun (l : Style.layer) ->
             match l.pass with Arrows -> true | _ -> false)
           Style.classes.(c).layers)

let layered c = c >= 0 && c < Style.count && layered_table.(c)
let directed c = c >= 0 && c < Style.count && directed_table.(c)
let has_arrows c = c >= 0 && c < Style.count && arrows_table.(c)
let sided c = c >= 0 && c < Style.count && sided_table.(c)
let beside c = c >= 0 && c < Style.count && beside_table.(c)

let rec assoc_str (key : string) = function
  | [] -> None
  | (k, v) :: rest -> if String.equal k key then Some v else assoc_str key rest

let oneway c tags =
  if not (directed c) then 0
  else
    let get k = assoc_str k tags in
    match get "oneway" with
    | Some ("yes" | "true" | "1") -> 1
    | Some ("-1" | "reverse") -> -1
    | Some ("no" | "false" | "0" | "reversible" | "alternating") -> 0
    | _ -> (
        match (get "junction", get "highway") with
        | Some ("roundabout" | "circular"), _ -> 1
        | _, Some ("motorway" | "motorway_link") -> 1
        | _ -> 0)

let is_opposite_cycleway = function
  | Some
      ("opposite" | "opposite_lane" | "opposite_track" | "opposite_share_busway")
    ->
      true
  | _ -> false

let is_contraflow_oneway = function
  | Some ("-1" | "reverse" | "no" | "false" | "0") -> true
  | _ -> false

let bicycle_contraflow c tags =
  if not (has_arrows c) then false
  else if oneway c tags = 0 then false
  else
    let get k = assoc_str k tags in
    match get "oneway:bicycle" with
    | Some ("yes" | "true" | "1" | "-1" | "reverse") -> false
    | Some ("no" | "false" | "0") -> true
    | _ ->
        is_opposite_cycleway (get "cycleway")
        || is_opposite_cycleway (get "cycleway:left")
        || is_opposite_cycleway (get "cycleway:right")
        || is_contraflow_oneway (get "cycleway:left:oneway")
        || is_contraflow_oneway (get "cycleway:right:oneway")

let level c tags =
  if not (layered c) then 0
  else
    let layer = Option.bind (assoc_str "layer" tags) int_of_string_opt in
    let bridge =
      match assoc_str "bridge" tags with
      | Some v -> not (String.equal v "no")
      | None -> false
    in
    let l = match layer with Some l -> l | None -> if bridge then 1 else 0 in
    if l < 0 then underpass_level else min 2 l

let bucket c tags =
  let ow = oneway c tags <> 0 in
  level c tags
  + (if ow then oneway_bit else 0)
  + if ow && bicycle_contraflow c tags then contraflow_bit else 0

module C = Engine.Slice.String_list_codes

type compiled = {
  oneway_row : int -> int -> int;
  contraflow_row : int -> int -> bool;
  level_row : int -> int -> int;
  bucket_row : int -> int -> int;
  line_meta_row : directed:bool -> int -> int -> int;
}

let parse_int_opt s =
  let n = String.length s in
  if n = 0 then None
  else
    let c0 = Char.code (String.unsafe_get s 0) in
    let neg, start =
      if c0 = 45 (* '-' *) then (true, 1)
      else if c0 = 43 (* '+' *) then (false, 1)
      else (false, 0)
    in
    if start >= n then None
    else if n - start > 15 then int_of_string_opt s
    else
      let rec go i acc =
        if i = n then Some (if neg then -acc else acc)
        else
          let ch = Char.code (String.unsafe_get s i) in
          if ch >= 48 && ch <= 57 then go (i + 1) ((acc * 10) + (ch - 48))
          else if
            ch = 95 (* '_' *) || ch = 120
            (* 'x' *) || ch = 88 (* 'X' *)
            || ch = 111 (* 'o' *) || ch = 79
            (* 'O' *) || ch = 98 (* 'b' *)
            || ch = 66 (* 'B' *) || ch = 117
            (* 'u' *) || ch = 85 (* 'U' *)
          then int_of_string_opt s
          else None
      in
      go start 0

type cached_codes = {
  k_dict : C.dict_key;
  k_size : int;
  v_dict : C.dict_key;
  v_size : int;
  k_oneway : int;
  k_oneway_bicycle : int;
  k_cycleway : int;
  k_cycleway_left : int;
  k_cycleway_right : int;
  k_cycleway_left_ow : int;
  k_cycleway_right_ow : int;
  k_junction : int;
  k_highway : int;
  k_layer : int;
  k_bridge : int;
  k_tunnel : int;
  v_yes : int;
  v_true : int;
  v_1 : int;
  v_m1 : int;
  v_reverse : int;
  v_no : int;
  v_false : int;
  v_0 : int;
  v_reversible : int;
  v_alternating : int;
  v_roundabout : int;
  v_circular : int;
  v_motorway : int;
  v_motorway_link : int;
  v_opposite : int;
  v_opposite_lane : int;
  v_opposite_track : int;
  v_opposite_share_busway : int;
}

let layering_cache : cached_codes option Domain.DLS.key =
  Domain.DLS.new_key (fun () -> None)

let compile ~keys:kc ~values:vc =
  let d =
    match Domain.DLS.get layering_cache with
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
            k_oneway = C.find_code kc "oneway";
            k_oneway_bicycle = C.find_code kc "oneway:bicycle";
            k_cycleway = C.find_code kc "cycleway";
            k_cycleway_left = C.find_code kc "cycleway:left";
            k_cycleway_right = C.find_code kc "cycleway:right";
            k_cycleway_left_ow = C.find_code kc "cycleway:left:oneway";
            k_cycleway_right_ow = C.find_code kc "cycleway:right:oneway";
            k_junction = C.find_code kc "junction";
            k_highway = C.find_code kc "highway";
            k_layer = C.find_code kc "layer";
            k_bridge = C.find_code kc "bridge";
            k_tunnel = C.find_code kc "tunnel";
            v_yes = C.find_code vc "yes";
            v_true = C.find_code vc "true";
            v_1 = C.find_code vc "1";
            v_m1 = C.find_code vc "-1";
            v_reverse = C.find_code vc "reverse";
            v_no = C.find_code vc "no";
            v_false = C.find_code vc "false";
            v_0 = C.find_code vc "0";
            v_reversible = C.find_code vc "reversible";
            v_alternating = C.find_code vc "alternating";
            v_roundabout = C.find_code vc "roundabout";
            v_circular = C.find_code vc "circular";
            v_motorway = C.find_code vc "motorway";
            v_motorway_link = C.find_code vc "motorway_link";
            v_opposite = C.find_code vc "opposite";
            v_opposite_lane = C.find_code vc "opposite_lane";
            v_opposite_track = C.find_code vc "opposite_track";
            v_opposite_share_busway = C.find_code vc "opposite_share_busway";
          }
        in
        Domain.DLS.set layering_cache (Some d);
        d
  in
  let oneway_row c row =
    if not (directed c) then 0
    else
      let k0 = C.row_start kc row and k1 = C.row_end kc row in
      let v0 = C.row_start vc row in
      let len = k1 - k0 in
      let ow = ref (-1) and jv = ref (-1) and hv = ref (-1) in
      for j = 0 to len - 1 do
        let k = C.code kc (k0 + j) in
        if k = d.k_oneway then (if !ow < 0 then ow := C.code vc (v0 + j))
        else if k = d.k_junction then (if !jv < 0 then jv := C.code vc (v0 + j))
        else if k = d.k_highway then if !hv < 0 then hv := C.code vc (v0 + j)
      done;
      let ow = !ow in
      if ow >= 0 then
        if ow = d.v_yes || ow = d.v_true || ow = d.v_1 then 1
        else if ow = d.v_m1 || ow = d.v_reverse then -1
        else if
          ow = d.v_no || ow = d.v_false || ow = d.v_0 || ow = d.v_reversible
          || ow = d.v_alternating
        then 0
        else if !jv >= 0 && (!jv = d.v_roundabout || !jv = d.v_circular) then 1
        else if !hv >= 0 && (!hv = d.v_motorway || !hv = d.v_motorway_link) then
          1
        else 0
      else if !jv >= 0 && (!jv = d.v_roundabout || !jv = d.v_circular) then 1
      else if !hv >= 0 && (!hv = d.v_motorway || !hv = d.v_motorway_link) then 1
      else 0
  in
  let level_row c row =
    if not (layered c) then 0
    else
      let k0 = C.row_start kc row and k1 = C.row_end kc row in
      let v0 = C.row_start vc row in
      let len = k1 - k0 in
      let lv = ref (-1) and bv = ref (-1) in
      for j = 0 to len - 1 do
        let k = C.code kc (k0 + j) in
        if k = d.k_layer then (if !lv < 0 then lv := C.code vc (v0 + j))
        else if k = d.k_bridge then if !bv < 0 then bv := C.code vc (v0 + j)
      done;
      let layer =
        if !lv >= 0 then parse_int_opt (C.get_string vc !lv) else None
      in
      let l =
        match layer with
        | Some l -> l
        | None -> if !bv >= 0 && !bv <> d.v_no then 1 else 0
      in
      if l < 0 then underpass_level else min 2 l
  in
  let is_opp v =
    v >= 0
    && (v = d.v_opposite || v = d.v_opposite_lane || v = d.v_opposite_track
       || v = d.v_opposite_share_busway)
  in
  let is_cf_ow v =
    v >= 0
    && (v = d.v_m1 || v = d.v_reverse || v = d.v_no || v = d.v_false
      || v = d.v_0)
  in
  let contraflow_row c row =
    if not (has_arrows c) then false
    else
      let k0 = C.row_start kc row and k1 = C.row_end kc row in
      let v0 = C.row_start vc row in
      let len = k1 - k0 in
      let owb = ref (-1)
      and cw = ref (-1)
      and cwl = ref (-1)
      and cwr = ref (-1)
      and cwlo = ref (-1)
      and cwro = ref (-1) in
      for j = 0 to len - 1 do
        let k = C.code kc (k0 + j) in
        if k = d.k_oneway_bicycle then (
          if !owb < 0 then owb := C.code vc (v0 + j))
        else if k = d.k_cycleway then (if !cw < 0 then cw := C.code vc (v0 + j))
        else if k = d.k_cycleway_left then (
          if !cwl < 0 then cwl := C.code vc (v0 + j))
        else if k = d.k_cycleway_right then (
          if !cwr < 0 then cwr := C.code vc (v0 + j))
        else if k = d.k_cycleway_left_ow then (
          if !cwlo < 0 then cwlo := C.code vc (v0 + j))
        else if k = d.k_cycleway_right_ow then
          if !cwro < 0 then cwro := C.code vc (v0 + j)
      done;
      let owb = !owb in
      if owb >= 0 then
        if
          owb = d.v_yes || owb = d.v_true || owb = d.v_1 || owb = d.v_m1
          || owb = d.v_reverse
        then false
        else if owb = d.v_no || owb = d.v_false || owb = d.v_0 then true
        else
          is_opp !cw || is_opp !cwl || is_opp !cwr || is_cf_ow !cwlo
          || is_cf_ow !cwro
      else
        is_opp !cw || is_opp !cwl || is_opp !cwr || is_cf_ow !cwlo
        || is_cf_ow !cwro
  in
  let bucket_row c row =
    let ow = oneway_row c row <> 0 in
    level_row c row
    + (if ow then oneway_bit else 0)
    + if ow && contraflow_row c row then contraflow_bit else 0
  in
  let line_meta_row ~directed:dir c row =
    let want_ow = directed c in
    let want_lv = layered c in
    let want_cf = dir && want_ow && has_arrows c in
    let k0 = C.row_start kc row and k1 = C.row_end kc row in
    let v0 = C.row_start vc row in
    let len = k1 - k0 in
    let ow_v = ref (-1)
    and jv = ref (-1)
    and hv = ref (-1)
    and lv = ref (-1)
    and bv = ref (-1)
    and tv = ref (-1)
    and owb = ref (-1)
    and cw = ref (-1)
    and cwl = ref (-1)
    and cwr = ref (-1)
    and cwlo = ref (-1)
    and cwro = ref (-1) in
    for j = 0 to len - 1 do
      let k = C.code kc (k0 + j) in
      if k = d.k_layer then (if !lv < 0 then lv := C.code vc (v0 + j))
      else if k = d.k_bridge then (if !bv < 0 then bv := C.code vc (v0 + j))
      else if k = d.k_tunnel then (if !tv < 0 then tv := C.code vc (v0 + j))
      else if want_ow then
        begin if k = d.k_oneway then (
          if !ow_v < 0 then ow_v := C.code vc (v0 + j))
        else if k = d.k_junction then (if !jv < 0 then jv := C.code vc (v0 + j))
        else if k = d.k_highway then (if !hv < 0 then hv := C.code vc (v0 + j))
        else if want_cf then
          begin if k = d.k_oneway_bicycle then (
            if !owb < 0 then owb := C.code vc (v0 + j))
          else if k = d.k_cycleway then (
            if !cw < 0 then cw := C.code vc (v0 + j))
          else if k = d.k_cycleway_left then (
            if !cwl < 0 then cwl := C.code vc (v0 + j))
          else if k = d.k_cycleway_right then (
            if !cwr < 0 then cwr := C.code vc (v0 + j))
          else if k = d.k_cycleway_left_ow then (
            if !cwlo < 0 then cwlo := C.code vc (v0 + j))
          else if k = d.k_cycleway_right_ow then
            if !cwro < 0 then cwro := C.code vc (v0 + j)
          end
        end
    done;
    let ow =
      if not want_ow then 0
      else
        let ov = !ow_v in
        if ov >= 0 then
          if ov = d.v_yes || ov = d.v_true || ov = d.v_1 then 1
          else if ov = d.v_m1 || ov = d.v_reverse then -1
          else if
            ov = d.v_no || ov = d.v_false || ov = d.v_0 || ov = d.v_reversible
            || ov = d.v_alternating
          then 0
          else if !jv >= 0 && (!jv = d.v_roundabout || !jv = d.v_circular) then
            1
          else if !hv >= 0 && (!hv = d.v_motorway || !hv = d.v_motorway_link)
          then 1
          else 0
        else if !jv >= 0 && (!jv = d.v_roundabout || !jv = d.v_circular) then 1
        else if !hv >= 0 && (!hv = d.v_motorway || !hv = d.v_motorway_link) then
          1
        else 0
    in
    let layer_opt =
      if !lv >= 0 then parse_int_opt (C.get_string vc !lv) else None
    in
    let bridge = !bv >= 0 && !bv <> d.v_no in
    let tunnel = !tv >= 0 && !tv <> d.v_no in
    let level =
      if not want_lv then 0
      else
        let l =
          match layer_opt with Some l -> l | None -> if bridge then 1 else 0
        in
        if l < 0 then underpass_level else min 2 l
    in
    let cf =
      if want_cf && ow <> 0 then
        let owb = !owb in
        if owb >= 0 then
          if
            owb = d.v_yes || owb = d.v_true || owb = d.v_1 || owb = d.v_m1
            || owb = d.v_reverse
          then false
          else if owb = d.v_no || owb = d.v_false || owb = d.v_0 then true
          else
            is_opp !cw || is_opp !cwl || is_opp !cwr || is_cf_ow !cwlo
            || is_cf_ow !cwro
        else
          is_opp !cw || is_opp !cwl || is_opp !cwr || is_cf_ow !cwlo
          || is_cf_ow !cwro
      else false
    in
    let bucket =
      level
      + (if dir && ow <> 0 then oneway_bit else 0)
      + if cf then contraflow_bit else 0
    in
    let state_layer =
      match layer_opt with Some l -> max (-100) (min 100 l) | None -> 0
    in
    let state =
      ((state_layer + 100) * 4) + (2 * Bool.to_int bridge) + Bool.to_int tunnel
    in
    (state lsl 6) lor (bucket lsl 2) lor (ow + 1)
  in
  { oneway_row; contraflow_row; level_row; bucket_row; line_meta_row }

(* The least zooms of the arrows and of the casings of layered classes: below them, a
   tier needs neither the one-way bit nor the levels (see the mli). *)
let least_zoom f =
  Array.to_list Style.classes
  |> List.mapi (fun c (cls : Style.style_class) ->
      List.filter_map
        (fun (l : Style.layer) -> if f c l then Some l.paint.min_zoom else None)
        cls.layers)
  |> List.concat
  |> List.fold_left Float.min infinity

let arrow_zoom =
  least_zoom (fun c (l : Style.layer) ->
      directed c && match l.pass with Arrows -> true | _ -> false)

let casing_zoom =
  least_zoom (fun c (l : Style.layer) ->
      layered c && match l.pass with Casing -> true | _ -> false)

let stack_zoom = 14.

let tier_bucket ~max_zoom b =
  let oneway =
    if max_zoom >. arrow_zoom then b land (oneway_bit lor contraflow_bit) else 0
  in
  let level = b land 3 in
  let level =
    if max_zoom <=. casing_zoom then 0
    else if max_zoom <=. stack_zoom then
      if level = underpass_level then 0 else min level 1
    else level
  in
  oneway lor level

(* Bridges: a darker casing, as OSM Carto's (its bridges have a black one). For
   layered classes without a casing of their own (paths, tracks, rails), synthesize
   a dark bridge edge and a light deck under the inline at level > 0.

   The edge and the deck go just below the decade of the inline's z: at 10 * (z / 10)
   - 2 and - 1 (paths, z 50 to 53: 48 and 49; rails, z 80: 78 and 79; the cycleways, z 77, with the
   paths: 48 and 49), plus the level's offset. So the edges of all the path classes of a
   level come first, then all their decks, then all their inlines: bridges of different paths meeting merge, with no
   edge drawn across the junction (as the casings and inlines of roads). No layer of a
   layered class is in these two z's.

   Levels: a layer of a layered class at [z] in the style is drawn at
   [z + (level + 1) * step] (level -1 for underpasses). The z of these layers (the
   synthesized ones included) span 48 to 80, less than [step]: every layer of a level
   comes after every layer of the levels below. *)
let darker (k : Map_format.Map_pack.colour) =
  { k with r = k.r *. 0.55; g = k.g *. 0.55; b = k.b *. 0.55 }

let bridge_casing : Map_format.Map_pack.colour =
  { r = 0.27; g = 0.27; b = 0.27; a = 1. }

let bridge_deck : Map_format.Map_pack.colour =
  { r = 0.94; g = 0.94; b = 0.94; a = 1. }

let crossing = Style.index "crossing"

let layers ?(dashes = true) () =
  Style.classes |> Array.to_list
  |> List.mapi (fun c (cls : Style.style_class) ->
      let cls_layers =
        if dashes then cls.layers else Style.undashed cls.layers
      in
      let has_casing =
        List.exists
          (fun (l : Style.layer) ->
            match l.pass with Casing -> true | _ -> false)
          cls_layers
      in
      let bs =
        let ls = if layered c then List.init levels Fun.id else [ 0 ] in
        if Style.is_building c then
          List.init Map_format.Building_height.buckets Fun.id
        else if c = crossing then
          List.init (Array.length Style.crossing_widths) Fun.id
        else if directed c then
          let ow = List.map (fun l -> l + oneway_bit) ls in
          if has_arrows c then
            ls @ ow @ List.map (fun l -> l + oneway_bit + contraflow_bit) ls
          else ls @ ow
        else ls
      in
      List.concat_map
        (fun b ->
          let level = b land 3
          and oneway = directed c && b land oneway_bit <> 0 in
          let signed_level =
            if not (layered c) then 0
            else if level = underpass_level then -1
            else level
          in
          let is_bridge = signed_level > 0 in
          let z_offset = if layered c then (signed_level + 1) * step else 0 in
          List.concat_map
            (fun (l : Style.layer) ->
              if (match l.pass with Arrows -> true | _ -> false) && not oneway
              then []
              else
                let make ~pass ~z ~paint =
                  {
                    Map_format.Map_manifest.cls = c;
                    bucket = b;
                    kind =
                      (match pass with
                      | Map_format.Map_pack.Fill -> Triangles
                      | _ -> Segments);
                    pass;
                    z;
                    paint;
                  }
                in
                let z = l.z + z_offset in
                match l.pass with
                | Inline
                  when is_bridge && (not has_casing) && not (Style.ornament l)
                  ->
                    let min_zoom = Float.max 13. l.paint.min_zoom in
                    let casing =
                      {
                        l.paint with
                        colour = bridge_casing;
                        extra_px = l.paint.extra_px +. 3.5;
                        min_zoom;
                        dash = None;
                      }
                    in
                    let deck =
                      {
                        l.paint with
                        colour = bridge_deck;
                        extra_px = l.paint.extra_px +. 1.5;
                        min_zoom;
                        dash = None;
                      }
                    in
                    let decade =
                      if l.z = Style.cycleway_z then 50 else l.z - (l.z mod 10)
                    in
                    let edge_z = decade - 2 + z_offset in
                    [
                      make ~pass:Casing ~z:edge_z ~paint:casing;
                      make ~pass:Casing ~z:(edge_z + 1) ~paint:deck;
                      make ~pass:Inline ~z ~paint:l.paint;
                    ]
                | Casing when is_bridge ->
                    let paint =
                      { l.paint with colour = darker l.paint.colour }
                    in
                    [ make ~pass:Casing ~z ~paint ]
                | pass ->
                    let paint =
                      if c = crossing then
                        { l.paint with width = Style.crossing_widths.(b) }
                      else l.paint
                    in
                    [ make ~pass ~z ~paint ])
            cls_layers)
        bs)
  |> List.concat
  |> List.stable_sort (fun (a : Map_format.Map_manifest.layer) b ->
      Int.compare a.z b.z)
  |> Array.of_list
