let levels = 3
let oneway_bit = 4
let buckets = 8
let step = 50

let layered_names =
  [
    "motorway"; "trunk"; "primary"; "secondary"; "tertiary"; "minor"; "pedestrian"; "service"; "footway"; "cycleway";
    "track"; "steps"; "rail";
  ]

let directed_names = [ "motorway"; "trunk"; "primary"; "secondary"; "tertiary"; "minor"; "pedestrian"; "service" ]
let layered_table = Array.init Style.count (fun c -> List.mem (Style.name c) layered_names)
let directed_table = Array.init Style.count (fun c -> List.mem (Style.name c) directed_names)
let layered c = c >= 0 && c < Style.count && layered_table.(c)
let directed c = c >= 0 && c < Style.count && directed_table.(c)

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

let level c tags =
  if not (layered c) then 0
  else
    let layer = Option.bind (assoc_str "layer" tags) int_of_string_opt in
    let bridge = match assoc_str "bridge" tags with Some v -> not (String.equal v "no") | None -> false in
    let l = match layer with Some l -> l | None -> if bridge then 1 else 0 in
    max 0 (min (levels - 1) l)

let bucket c tags = level c tags + if oneway c tags <> 0 then oneway_bit else 0

(* The least zooms of the arrows and of the casings of layered classes: below them, a
   tier needs neither the one-way bit nor the levels (see the mli). *)
let least_zoom f =
  Array.to_list Style.classes
  |> List.mapi (fun c (cls : Style.style_class) ->
      List.filter_map (fun (l : Style.layer) -> if f c l then Some l.paint.min_zoom else None) cls.layers)
  |> List.concat |> List.fold_left Float.min infinity

let arrow_zoom = least_zoom (fun c (l : Style.layer) -> directed c && l.pass = Arrows)
let casing_zoom = least_zoom (fun c (l : Style.layer) -> layered c && l.pass = Casing)

let stack_zoom = 14.

let tier_bucket ~max_zoom b =
  let oneway = if max_zoom > arrow_zoom then b land oneway_bit else 0 in
  let level = b land 3 in
  let level = if max_zoom <= casing_zoom then 0 else if max_zoom <= stack_zoom then min level 1 else level in
  oneway lor level

(* Bridges: a darker casing, as OSM Carto's (its bridges have a black one). *)
let darker (k : Map_format.Map_pack.colour) = { k with r = k.r *. 0.55; g = k.g *. 0.55; b = k.b *. 0.55 }

let layers () =
  Style.classes |> Array.to_list
  |> List.mapi (fun c (cls : Style.style_class) ->
      let bs =
        if not (layered c) then [ 0 ]
        else
          List.init levels Fun.id
          @ if directed c then List.init levels (fun l -> l + oneway_bit) else []
      in
      List.concat_map
        (fun b ->
          List.filter_map
            (fun (l : Style.layer) ->
              let level = b land 3 and oneway = b land oneway_bit <> 0 in
              if l.pass = Arrows && not oneway then None
              else
                let paint = if l.pass = Casing && level > 0 then { l.paint with colour = darker l.paint.colour } else l.paint in
                Some
                  {
                    Map_format.Map_manifest.cls = c;
                    bucket = b;
                    kind = (match l.pass with Fill -> Triangles | _ -> Segments);
                    pass = l.pass;
                    z = l.z + (level * step);
                    paint;
                  })
            cls.layers)
        bs)
  |> List.concat
  |> List.stable_sort (fun (a : Map_format.Map_manifest.layer) b -> compare a.z b.z)
  |> Array.of_list
