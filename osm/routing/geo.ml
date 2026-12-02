let distance_m lon1 lat1 lon2 lat2 =
  let r = 6371008.8 in
  let rad x = float_of_int x *. 1e-7 *. Float.pi /. 180. in
  let p1 = rad lat1 and p2 = rad lat2 in
  let dp = p2 -. p1 and dl = rad lon2 -. rad lon1 in
  let s1 = sin (dp /. 2.) and s2 = sin (dl /. 2.) in
  let a = (s1 *. s1) +. (cos p1 *. cos p2 *. s2 *. s2) in
  2. *. r *. asin (sqrt a)

let length_dm lons lats =
  let rec go acc = function
    | (x1, y1) :: ((x2, y2) :: _ as rest) -> go (acc +. distance_m x1 y1 x2 y2) rest
    | _ -> acc
  in
  Float.to_int (Float.round (go 0. (List.combine lons lats) *. 10.))
