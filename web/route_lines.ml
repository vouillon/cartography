open Map_format

type colours = { inline : Map_pack.colour; casing : Map_pack.colour }
type batches = (Map_pack.colour * float * Overlay.style) list

(* Colours absent from the style table (osm/render/style.ml), so that the tests can
   find the route's pixels. *)
let route_colours =
  { inline = Theme_base.hex 0x8a2be2; casing = Theme_base.hex 0x3c0a5a }

(* A grey that no road has, readable on the light and dark maps. *)
let alternative_colours =
  { inline = Theme_base.hex 0x969ca8; casing = Theme_base.hex 0x545a68 }

let shadow : Map_pack.colour = { r = 0.06; g = 0.02; b = 0.14; a = 0.28 }
let chevron : Map_pack.colour = { r = 1.; g = 1.; b = 1.; a = 0.90 }

let route { inline; casing } : batches =
  [
    (shadow, 9., Shadow 3.5);
    (casing, 9., Stroke);
    (inline, 5.5, Ramp);
    (chevron, 5.8, Chevrons 72.);
  ]

let alternative { inline; casing } : batches =
  [ (casing, 7.5, Stroke); (inline, 5., Stroke) ]

let on_route cam route p =
  Polyline.nearest route (Camera.of_screen cam p)
    ~within:(7. /. Camera.pixels_per_unit cam)

let alternative_at cam ~touch ~route alternatives p =
  if List.is_empty alternatives || Option.is_some (on_route cam route p) then
    None
  else
    let within = (if touch then 16. else 10.) /. Camera.pixels_per_unit cam in
    let p = Camera.of_screen cam p in
    List.fold_left
      (fun best (key, line) ->
        let within = Option.fold ~none:within ~some:snd best in
        match Polyline.nearest line p ~within with
        | Some (_, distance) -> Some (key, distance)
        | None -> best)
      None alternatives
    |> Option.map fst
