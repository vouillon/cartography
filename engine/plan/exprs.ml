type t = [] : t | ( :: ) : 'a Expr.t * t -> t

let to_list (l : t) : Expr.any Stdlib.List.t =
  let rec go acc (l : t) =
    match l with
    | [] -> Stdlib.List.rev acc
    | e :: r -> go (Stdlib.List.cons (Expr.Any e) acc) r
  in
  go Stdlib.List.[] l

let of_list (l : Expr.any Stdlib.List.t) : t =
  Stdlib.List.fold_right (fun (Expr.Any e) (acc : t) -> (e :: acc : t)) l []
