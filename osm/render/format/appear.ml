type t = {
  data : float array;
      (** By class: the least zoom of the first tier it is in. *)
  inline : float array;  (** By class: where its inline starts. *)
}

let span = 0.5
let fades (p : Map_pack.paint) = p.fade_zoom >. p.min_zoom

(* Around the zoom where it appeared at once, as far as the class is there before; a
   fade of the style's own is only moved to where the class is. *)
let start data (l : Map_manifest.layer) =
  let p = l.paint in
  if p.min_zoom <=. 0. then 0.
  else
    Float.max data.(l.cls)
      (if fades p then p.min_zoom else p.min_zoom -. (span /. 2.))

let create (m : Map_manifest.t) layers =
  let n = Array.length m.classes in
  let least = Array.make n infinity in
  Array.iter
    (fun (l : Map_manifest.layer) ->
      least.(l.cls) <- Float.min least.(l.cls) l.paint.min_zoom)
    m.layers;
  let data =
    Array.map
      (fun z ->
        let k = Chunk_policy.tier_for_zoom m.tiers ~zoom:z in
        if k = 0 then neg_infinity else m.tiers.(k).min_zoom)
      least
  in
  let inline = Array.make n infinity in
  Array.iter
    (fun (l : Map_manifest.layer) ->
      match l.pass with
      | Inline -> inline.(l.cls) <- Float.min inline.(l.cls) (start data l)
      | _ -> ())
    layers;
  { data; inline }

let layers t layers =
  Array.map
    (fun (l : Map_manifest.layer) ->
      let p = l.paint in
      let min_zoom = start t.data l in
      let fade_zoom =
        if fades p then min_zoom +. p.fade_zoom -. p.min_zoom
        else
          match l.pass with
          | Fill when min_zoom >. 0. -> min_zoom +. span
          | _ -> p.fade_zoom
      in
      (* No fade: at most [min_zoom], as it was. *)
      let fade_zoom = if fades p || l.pass == Fill then fade_zoom else 0. in
      { l with paint = { p with min_zoom; fade_zoom } })
    layers

let growth ~zoom start =
  if start <=. 0. then 1.
  else Float.max 0. (Float.min 1. ((zoom -. start) /. span))

let width_px t frame (l : Map_manifest.layer) ~zoom =
  let p = l.paint in
  if zoom <. p.min_zoom then 0.
  else
    let full = Map_pack.width_px frame p ~zoom in
    if fades p then full
    else
      let k = growth ~zoom p.min_zoom in
      if k >=. 1. then full
      else
        match l.pass with
        | Casing ->
            (* The road's own width, and the edges, from a little inside it. *)
            let road = growth ~zoom (Float.min p.min_zoom t.inline.(l.cls)) in
            Float.max 0.
              (((full -. p.extra_px) *. road) -. 1. +. (k *. (p.extra_px +. 1.)))
        | _ -> k *. full
