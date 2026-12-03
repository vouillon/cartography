let buckets = 3
let step = 50

let layered_names =
  [
    "motorway"; "trunk"; "primary"; "secondary"; "tertiary"; "minor"; "pedestrian"; "service"; "footway"; "cycleway";
    "track"; "steps"; "rail";
  ]

let layered_table = Array.init Style.count (fun c -> List.mem (Style.name c) layered_names)
let layered c = c >= 0 && c < Style.count && layered_table.(c)

let bucket c tags =
  if not (layered c) then 0
  else
    let layer = Option.bind (List.assoc_opt "layer" tags) int_of_string_opt in
    let bridge = match List.assoc_opt "bridge" tags with Some v -> v <> "no" | None -> false in
    let l = match layer with Some l -> l | None -> if bridge then 1 else 0 in
    max 0 (min (buckets - 1) l)

let layers () =
  Style.classes |> Array.to_list
  |> List.mapi (fun c (cls : Style.style_class) ->
      List.concat_map
        (fun b ->
          List.map
            (fun (l : Style.layer) ->
              {
                Map_format.Map_manifest.cls = c;
                bucket = b;
                kind = (match l.pass with Fill -> Triangles | _ -> Segments);
                pass = l.pass;
                z = l.z + (b * step);
                paint = l.paint;
              })
            cls.layers)
        (if layered c then List.init buckets Fun.id else [ 0 ]))
  |> List.concat
  |> List.stable_sort (fun (a : Map_format.Map_manifest.layer) b -> compare a.z b.z)
  |> Array.of_list
