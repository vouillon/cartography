(* The least height of the levels from 2, metres. *)
let bounds = [| 5.; 10.; 16.; 23.; 33.; 60. |]
let lengths = [| 0.; 0.4; 1.; 1.6; 2.3; 3.1; 4.4; 6.5 |]
let levels = Array.length lengths

let level h =
  Array.fold_left (fun l bound -> if h >=. bound then l + 1 else l) 1 bounds

let shadow l = lengths.(l)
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
        | Some s -> String.contains s '\'' || String.ends_with ~suffix:"ft" s
        | None -> false
      in
      level (if feet then 0.3048 *. h else h)
  | None -> (
      match Option.bind storeys number with
      | Some n when n <. 200. -> level ((3. *. n) +. 1.)
      | _ -> 0)
