(* The least height of the levels from 2, metres. *)
let bounds = [| 5.; 10.; 16.; 23.; 33.; 60. |]
let lengths = [| 0.; 0.4; 1.; 1.6; 2.3; 3.1; 4.4; 6.5 |]
let levels = Array.length lengths

let level h =
  Array.fold_left (fun l bound -> if h >=. bound then l + 1 else l) 1 bounds

let shadow l = lengths.(l)

(* The height a building is drawn with in 3D, by level from 1. *)
let drawn = [| 0.; 3.; 7.; 13.; 19.; 27.; 38.; 60. |]
let metres level = drawn.(min level (levels - 1))
let buckets = 16

(* 0 to 7: a level, the first tone; 8 to 10: an unknown height, the other tones; 11 to
   15: the levels 1 to 5, the second tone. *)
let bucket ~level ~tone =
  if level = 0 then if tone = 0 then 0 else 7 + tone
  else if level <= 5 && tone land 1 = 1 then 10 + level
  else level

let level_of_bucket b = if b < 8 then b else if b < 11 then 0 else b - 10

let shade_of_bucket b =
  match b with
  | 0 -> 1. /. 3.
  | 8 -> -1.
  | 9 -> -1. /. 3.
  | 10 -> 1.
  | 6 | 7 -> 0.
  | _ -> if b < 8 then 0.6 else -0.6

(* The number at the start of [s]. *)
let number s =
  let s = String.trim s in
  let n = String.length s in
  let rec stop i =
    if i < n && match s.[i] with '0' .. '9' | '.' -> true | _ -> false then
      stop (i + 1)
    else i
  in
  let v = float_of_string_opt (String.sub s 0 (stop 0)) in
  match v with Some v when v >. 0. && v <. 1000. -> Some v | _ -> None

let of_tags ~height ~storeys =
  match Option.bind height number with
  | Some h ->
      let feet =
        match height with
        | Some s ->
            let s = String.trim s in
            String.contains s '\'' || String.ends_with ~suffix:"ft" s
        | None -> false
      in
      level (if feet then 0.3048 *. h else h)
  | None -> (
      match Option.bind storeys number with
      | Some n when n <. 200. -> level ((3. *. n) +. 1.)
      | _ -> 0)

let suffix = "_with_parts"
let with_parts c = c ^ suffix
let has_parts c = String.ends_with ~suffix c

(* The bases and the tops of the parts, metres: the same, that a part stands on the one
   that carries it. *)
let heights =
  [|
    0.;
    3.;
    6.;
    9.;
    12.;
    15.;
    18.;
    22.;
    26.;
    30.;
    36.;
    43.;
    51.;
    60.;
    72.;
    86.;
    100.;
    115.;
    135.;
    158.;
    185.;
    215.;
    245.;
    276.;
    330.;
  |]

let last = Array.length heights - 1

(* The bucket is the number of levels above that of the class, less one; two classes for
   those from the ground: the second one 8 levels higher. *)
let high = 8

let part_class = function
  | 0 -> "building_part"
  | -1 -> "building_part_high"
  | i -> Printf.sprintf "building_part_%.0f" heights.(i)

let part_codes = -1 :: List.init last Fun.id

module By_name = Hashtbl.Make (String)

let part_code =
  let codes = By_name.create 64 in
  List.iter (fun i -> By_name.replace codes (part_class i) i) part_codes;
  fun cls -> By_name.find_opt codes cls

(* Not drawn: a part that is all slopes. *)
let hidden_part = "building_part_hidden"

(* The pieces of the roofs that are not flat, in classes by the part of a level they are:
   all of it, its halves, its quarters, and what fills the inside of a slope; two classes
   each, as from the ground. *)
let pieces =
  [|
    (0., 1.);
    (0., 0.5);
    (0.5, 1.);
    (0., 0.25);
    (0.25, 0.5);
    (0.5, 0.75);
    (0.75, 1.);
    (0., 1.);
  |]

let filling = Array.length pieces - 1

(* The piece [i] of [n] in a level. *)
let piece ~n i = n - 1 + i

let slope_class ~piece ~upper =
  Printf.sprintf "building_slope_%d%s" piece (if upper then "_high" else "")

let slope ~piece ~level =
  if level <= 16 then (slope_class ~piece ~upper:false, level - 1)
  else (slope_class ~piece ~upper:true, level - 1 - high)

let slope_prefix = "building_slope_"

(* A slope with nothing under it, always of a whole level. *)
let open_class ~upper =
  slope_class ~piece:0 ~upper:false ^ "_open" ^ if upper then "_high" else ""

let open_slope ~level =
  let cls, bucket = slope ~piece:0 ~level in
  (open_class ~upper:(String.ends_with ~suffix:"_high" cls), bucket)

let is_open c =
  String.equal c (open_class ~upper:false)
  || String.equal c (open_class ~upper:true)

let slope_piece cls =
  let plen = String.length slope_prefix in
  let clen = String.length cls in
  if clen > plen && String.starts_with ~prefix:slope_prefix cls then
    let d = Char.code cls.[plen] - Char.code '0' in
    if
      d >= 0
      && d < Array.length pieces
      && (clen = plen + 1 || Char.equal cls.[plen + 1] '_')
    then Some d
    else None
  else None

(* Of glass: the same classes, but from every second level only, for their number is
   limited. *)
let glass_suffix = "_glass"
let glass c = c ^ glass_suffix
let is_glass c = String.ends_with ~suffix:glass_suffix c

type metal = Gold | Copper

let metal_suffix = function Gold -> "_gold" | Copper -> "_copper"

let metal c =
  List.find_opt
    (fun m -> String.ends_with ~suffix:(metal_suffix m) c)
    [ Gold; Copper ]

(* The roofs only, that are not flat, and up to the level of the first classes: 115 m. *)
let of_metal m c =
  if
    String.starts_with ~prefix:slope_prefix c
    && not (String.ends_with ~suffix:"_high" c)
  then c ^ metal_suffix m
  else c

let without_material c =
  let without suffix =
    String.sub c 0 (String.length c - String.length suffix)
  in
  if is_glass c then without glass_suffix
  else match metal c with Some m -> without (metal_suffix m) | None -> c

let glass_part_of_levels part_of_levels (b, t) =
  let b = b land lnot 1 in
  (* At most 16 levels, from an even one. *)
  let b = if b = 0 && t > 16 then 0 else max b ((t - 15) land lnot 1) in
  let cls, bucket = part_of_levels (b, t) in
  (glass cls, bucket)

let part_classes =
  let slopes =
    List.concat
      (List.init (Array.length pieces) (fun piece ->
           [ slope_class ~piece ~upper:false; slope_class ~piece ~upper:true ]))
  in
  List.map part_class part_codes
  @ (hidden_part :: slopes)
  @ List.map glass
      (List.filter_map
         (fun i -> if i <= 0 || i land 1 = 0 then Some (part_class i) else None)
         part_codes
      @ slopes)
  @ List.concat_map
      (fun m ->
        List.init (Array.length pieces) (fun piece ->
            of_metal m (slope_class ~piece ~upper:false)))
      [ Gold; Copper ]
  @ [ open_class ~upper:false; open_class ~upper:true ]

(* The nearest, in proportion, from 1. *)
let nearest h =
  let far i = Float.abs (Float.log (Float.max 1. h /. heights.(i))) in
  let n = ref 1 in
  for i = 2 to last do
    if far i <. far !n then n := i
  done;
  !n

let part_levels ~base ~top =
  let t = nearest top in
  (* One level at least from the one to the other. *)
  let b =
    if base <. 1.5 || base >=. top then 0 else min (t - 1) (nearest base)
  in
  (b, t)

let plain_part_of_levels (b, t) =
  if b = 0 && t > 16 then (part_class (-1), t - 1 - high)
  else
    let b = max b (t - 16) in
    (part_class b, t - 1 - b)

let part_of_levels ?glass:(g = false) levels =
  if g then glass_part_of_levels plain_part_of_levels levels
  else plain_part_of_levels levels

let part_extent ~cls ~bucket =
  let cls = without_material cls in
  match slope_piece cls with
  | Some piece ->
      let level =
        (bucket land 15) + 1
        + if String.ends_with ~suffix:"_high" cls then high else 0
      in
      let base = heights.(level - 1) and top = heights.(min last level) in
      let from, upto = pieces.(piece) in
      Some (base +. (from *. (top -. base)), base +. (upto *. (top -. base)))
  | None ->
      if String.starts_with ~prefix:"building_part" cls then
        part_code cls
        |> Option.map (fun i ->
            let bucket = bucket land 15 in
            if i < 0 then (0., heights.(min last (high + 1 + bucket)))
            else (heights.(i), heights.(min last (i + 1 + bucket))))
      else None

let flat_class c =
  if has_parts c then String.sub c 0 (String.length c - String.length suffix)
  else if
    String.starts_with ~prefix:"building_part" c
    || Option.is_some (slope_piece c)
  then "building"
  else c
