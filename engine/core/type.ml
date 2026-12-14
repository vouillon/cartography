type _ t =
  | Int : int t
  | Float : float t
  | Bool : bool t
  | String : string t
  | List : 'a t -> 'a list t

type any = Any : 'a t -> any
type ('a, 'b) eq = ('a, 'b) Stdlib.Type.eq = Equal : ('a, 'a) eq

let rec equal : type a b. a t -> b t -> (a, b) eq option =
 fun a b ->
  match (a, b) with
  | Int, Int -> Some Equal
  | Float, Float -> Some Equal
  | Bool, Bool -> Some Equal
  | String, String -> Some Equal
  | List a, List b -> (
      match equal a b with Some Equal -> Some Equal | None -> None)
  | _ -> None

let rec to_string : type a. a t -> string = function
  | Int -> "int"
  | Float -> "float"
  | Bool -> "bool"
  | String -> "string"
  | List t -> to_string t ^ " list"

let rec compare : type a. a t -> a -> a -> int =
 fun ty x y ->
  match ty with
  | Int -> Int.compare x y
  | Float -> Float.compare x y
  | Bool -> Bool.compare x y
  | String -> String.compare x y
  | List t -> List.compare (compare t) x y
