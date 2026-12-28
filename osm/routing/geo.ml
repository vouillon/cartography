let distance_m lon1 lat1 lon2 lat2 =
  let r = 6371008.8 in
  let rad x = float_of_int x *. 1e-7 *. Float.pi /. 180. in
  let p1 = rad lat1 and p2 = rad lat2 in
  let dp = p2 -. p1 and dl = rad lon2 -. rad lon1 in
  let s1 = sin (dp /. 2.) and s2 = sin (dl /. 2.) in
  let a =
    Float.min 1. (Float.max 0. ((s1 *. s1) +. (cos p1 *. cos p2 *. s2 *. s2)))
  in
  2. *. r *. asin (sqrt a)

let length_dm lons lats =
  let rec go acc = function
    | (x1, y1) :: ((x2, y2) :: _ as rest) ->
        go (acc +. distance_m x1 y1 x2 y2) rest
    | _ -> acc
  in
  Float.to_int (Float.round (go 0. (List.combine lons lats) *. 10.))

let length_dm_sub lons lats ~len =
  if len < 0 || len > Array.length lons || len > Array.length lats then
    invalid_arg "Geo.length_dm_sub";
  if len < 2 then 0
  else begin
    let r = 6371008.8 in
    let[@inline always] rad x = float_of_int x *. 1e-7 *. Float.pi /. 180. in
    let l1 = ref (rad (Array.unsafe_get lons 0)) in
    let p1 = ref (rad (Array.unsafe_get lats 0)) in
    let cp1 = ref (cos !p1) in
    let acc = ref 0. in
    for i = 1 to len - 1 do
      let l2 = rad (Array.unsafe_get lons i) in
      let p2 = rad (Array.unsafe_get lats i) in
      let cp2 = cos p2 in
      let dp = p2 -. !p1 and dl = l2 -. !l1 in
      let s1 = sin (dp /. 2.) and s2 = sin (dl /. 2.) in
      let a =
        Float.min 1. (Float.max 0. ((s1 *. s1) +. (!cp1 *. cp2 *. s2 *. s2)))
      in
      acc := !acc +. (2. *. r *. asin (sqrt a));
      l1 := l2;
      p1 := p2;
      cp1 := cp2
    done;
    Float.to_int (Float.round (!acc *. 10.))
  end

let length_dm_arrays lons lats =
  length_dm_sub lons lats ~len:(min (Array.length lons) (Array.length lats))
