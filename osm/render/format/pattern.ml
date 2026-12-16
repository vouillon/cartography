let default_band = 0.1

let smoothstep e0 e1 x =
  let t = Float.min 1. (Float.max 0. ((x -. e0) /. (e1 -. e0))) in
  t *. t *. (3. -. (2. *. t))

let steps ?(band = default_band) zoom =
  let k = Float.floor zoom in
  let f = zoom -. k in
  if band >. 0. && Float.abs (f -. 0.5) <. band then
    let w = smoothstep (0.5 -. band) (0.5 +. band) f in
    [ (k, 1. -. w); (k +. 1., w) ]
  else [ (Dash.step_zoom zoom, 1.) ]

(* The floor modulo: in [0, m). *)
let fmod x m = x -. (m *. Float.floor (x /. m))
let deg = Float.pi /. 180.

(* The unit normal of the lines of a hatch, and the direction of bars. *)
let normal (p : Map_pack.pattern) =
  let a = p.angle *. deg in
  (-.Float.sin a, Float.cos a)

let phase (p : Map_pack.pattern) ~ppu ~x ~y =
  match p.kind with
  | Hatch ->
      let nx, ny = normal p in
      let phi = fmod (((nx *. x) +. (ny *. y)) *. ppu) p.spacing_px in
      (phi *. nx, phi *. ny)
  | Dots | Bars | Crosses ->
      (fmod (x *. ppu) p.spacing_px, fmod (y *. ppu) (2. *. p.row_px))

let clamp01 x = Float.min 1. (Float.max 0. x)

(* A pixel's box filter across a band of half-width [h] at distance [d] from its
   centre line, in device pixels; a band thinner than a pixel is fainter. *)
let band_cover ~h d = clamp01 (h +. 0.5 -. d) -. clamp01 (0.5 -. h -. d)

let coverage (p : Map_pack.pattern) ~k (qx, qy) =
  match p.kind with
  | Hatch ->
      let nx, ny = normal p in
      let v = (nx *. qx) +. (ny *. qy) in
      let s = p.spacing_px in
      let d = Float.abs (v -. (s *. Float.floor ((v /. s) +. 0.5))) in
      band_cover ~h:(0.5 *. p.size_px *. k) (d *. k)
  | Dots | Bars | Crosses -> (
      let s = p.spacing_px and r = p.row_px in
      let j = Float.floor ((qy /. r) +. 0.5) in
      let odd = p.stagger && fmod j 2. >=. 1. in
      let x = if odd then qx -. (0.5 *. s) else qx in
      let lx = x -. (s *. Float.floor ((x /. s) +. 0.5)) in
      let ly = qy -. (j *. r) in
      let box hu hv u v =
        band_cover ~h:(hu *. k) (Float.abs u *. k)
        *. band_cover ~h:(hv *. k) (Float.abs v *. k)
      in
      match p.kind with
      | Dots ->
          band_cover
            ~h:(0.5 *. p.size_px *. k)
            (Float.sqrt ((lx *. lx) +. (ly *. ly)) *. k)
      | Bars ->
          let a = p.angle *. deg in
          let c = Float.cos a and sn = Float.sin a in
          let u = (c *. lx) +. (sn *. ly) and v = (c *. ly) -. (sn *. lx) in
          box (0.5 *. p.size_px) (0.5 *. p.thickness_px) u v
      | _ ->
          (* A Latin cross: the upright [size] tall, the arm two thirds of it,
             a sixth above the centre. *)
          let l = p.size_px and t = 0.5 *. p.thickness_px in
          Float.max
            (box t (0.5 *. l) lx ly)
            (box (l /. 3.) t lx (ly -. (l /. 6.))))

let at ?band (p : Map_pack.pattern) ~dpr ~zoom ~x ~y (fx, fy) =
  List.fold_left
    (fun acc (step, w) ->
      if w <=. 0. then acc
      else
        let k = dpr *. Float.pow 2. (zoom -. step) in
        let ppu = Mercator.pixels_per_unit ~zoom:step in
        let ax, ay = phase p ~ppu ~x ~y in
        acc +. (w *. coverage p ~k ((fx /. k) +. ax, (fy /. k) +. ay)))
    0. (steps ?band zoom)
