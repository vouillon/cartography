type t =
  | Null
  | Int of int
  | Float of float
  | Bool of bool
  | String of string
  | List of t list

let rec of_typed : type a. a Type.t -> a -> t =
 fun ty v ->
  match ty with
  | Type.Int -> Int v
  | Type.Float -> Float v
  | Type.Bool -> Bool v
  | Type.String -> String v
  | Type.List ty -> List (List.map (of_typed ty) v)

let rank = function
  | Null -> 0
  | Int _ -> 1
  | Float _ -> 2
  | Bool _ -> 3
  | String _ -> 4
  | List _ -> 5

let rec compare a b =
  match (a, b) with
  | Null, Null -> 0
  | Int a, Int b -> Int.compare a b
  | Float a, Float b -> Float.compare a b
  | Bool a, Bool b -> Bool.compare a b
  | String a, String b -> String.compare a b
  | List a, List b -> List.compare compare a b
  | _ -> Int.compare (rank a) (rank b)

let rec to_string = function
  | Null -> "null"
  | Int i -> string_of_int i
  | Float f -> Printf.sprintf "%g" f
  | Bool b -> string_of_bool b
  | String s -> s
  | List l ->
      let elt = function
        | String s -> Printf.sprintf "%S" s
        | v -> to_string v
      in
      "[" ^ String.concat "; " (List.map elt l) ^ "]"
