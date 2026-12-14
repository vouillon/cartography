let radius = 6_378_137.
let deg = Float.pi /. 180.

let max_lat =
  ((2. *. Float.atan (Float.exp Float.pi)) -. (Float.pi /. 2.)) /. deg

let clamp_lat lat =
  if lat >. max_lat then max_lat
  else if lat <. -.max_lat then -.max_lat
  else lat

let x_of_lon lon = radius *. lon *. deg

let y_of_lat lat =
  let lat = clamp_lat lat in
  radius *. Float.log (Float.tan ((Float.pi /. 4.) +. (lat *. deg /. 2.)))

let lon_of_x x = x /. radius /. deg

let lat_of_y y =
  ((2. *. Float.atan (Float.exp (y /. radius))) -. (Float.pi /. 2.)) /. deg

let units_per_metre lat = 1. /. Float.cos (clamp_lat lat *. deg)
let world = 2. *. Float.pi *. radius
let pixels_per_unit ~zoom = 256. *. Float.pow 2. zoom /. world
let zoom_of_pixels_per_unit p = Float.log2 (p *. world /. 256.)
