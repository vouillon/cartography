let hex ?(a = 1.) c : Map_pack.colour =
  let f k = float ((c lsr k) land 0xff) /. 255. in
  { r = f 16; g = f 8; b = f 0; a }

let road_of_lanes name =
  List.fold_left
    (fun n suffix ->
      if String.ends_with ~suffix n then
        String.sub n 0 (String.length n - String.length suffix)
      else n)
    name
    [ "_lanes"; "_lane_left"; "_lane_right" ]
