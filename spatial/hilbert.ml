(* The classic iterative conversion between (x, y) and the distance along
   the curve, rotating the quadrant at each level. *)

let rotate n x y rx ry =
  if ry = 0 then begin
    let x, y = if rx = 1 then (n - 1 - x, n - 1 - y) else (x, y) in
    (y, x)
  end
  else (x, y)

let key_reference ~order x y =
  if order < 1 || order > 31 then invalid_arg "Hilbert.key: order";
  let n = 1 lsl order in
  if x < 0 || x >= n || y < 0 || y >= n then
    invalid_arg "Hilbert.key: coordinates";
  let rec go s x y d =
    if s = 0 then d
    else
      let rx = if x land s <> 0 then 1 else 0
      and ry = if y land s <> 0 then 1 else 0 in
      let x, y = rotate n x y rx ry in
      go (s / 2) x y (d + (s * s * (3 * rx lxor ry)))
  in
  go (n / 2) x y 0

let key ~order x y = Engine_kernels.Active.hilbert_key ~order x y

let coords ~order d =
  let n = 1 lsl order in
  let rec go s t x y =
    if s >= n then (x, y)
    else
      let rx = 1 land (t / 2) in
      let ry = 1 land (t lxor rx) in
      let x, y = rotate s x y rx ry in
      go (s * 2) (t / 4) (x + (s * rx)) (y + (s * ry))
  in
  go 1 d 0 0

(* Longitude in [-1.8e9, 1.8e9] is halved to fit 31 bits; latitude in
   [-9e8, 9e8] already does once shifted. *)
let of_lon_lat = Engine_kernels.Active.hilbert_of_lon_lat

(* The square world of Web Mercator, [-pi R, pi R] on both axes (R = 6,378,137 m), on a
   curve of order 31: cells of 1.9 cm. Coordinates outside it (latitudes beyond
   +-85.0511 degrees) are clamped to its edge. *)
let mercator_half = Float.pi *. 6_378_137.

let of_mercator x y =
  let n = 1 lsl 31 in
  (* Clamped as floats: Float.to_int of an infinity is not specified. *)
  let cell v =
    let t = (v +. mercator_half) /. (2. *. mercator_half) *. float n in
    if not (Float.compare t 0. > 0) then 0
    else if Float.compare t (float n) >= 0 then n - 1
    else Float.to_int t
  in
  key ~order:31 (cell x) (cell y)

let expr x y =
  Engine.E.func2 "hilbert" Engine.Type.int Engine.Type.int Engine.Type.int
    of_lon_lat x y
