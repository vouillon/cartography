type t = [] : t | ( :: ) : ('a Expr.t * 'a Expr.t) * t -> t
type pair = Pair : 'a Expr.t * 'a Expr.t -> pair

let to_list (l : t) : pair Stdlib.List.t =
  let rec go acc (l : t) =
    match l with
    | [] -> Stdlib.List.rev acc
    | (a, b) :: r -> go (Stdlib.List.cons (Pair (a, b)) acc) r
  in
  go Stdlib.List.[] l

let of_list (l : pair Stdlib.List.t) : t =
  Stdlib.List.fold_right
    (fun (Pair (a, b)) (acc : t) -> ((a, b) :: acc : t))
    l []
