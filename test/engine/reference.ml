(* The oracle: naive implementations of the operators over lists of rows,
   a row being a list of values. Column arguments are positions. The
   semantics mirror the engine's documentation: nulls sort first, null keys
   never join, nulls group together, aggregates skip nulls except
   first/last. *)

open Engine

type row = Value.t list

let get (r : row) i = List.nth r i
let project (r : row) keys = List.map (get r) keys

let compare_on keys (a : row) (b : row) =
  List.compare Value.compare (project a keys) (project b keys)

let compare_rows (a : row) (b : row) = List.compare Value.compare a b
let sort_by keys rows = List.stable_sort (compare_on keys) rows
let sort_rows rows = List.sort compare_rows rows

let has_null_key (r : row) keys =
  List.exists (fun k -> get r k = Value.Null) keys

let matches lkeys rkeys (l : row) (r : row) =
  (not (has_null_key l lkeys))
  && (not (has_null_key r rkeys))
  && List.compare Value.compare (project l lkeys) (project r rkeys) = 0

type join_kind = Inner | Left | Semi | Anti

let join kind ~lkeys ~rkeys ~right_width left right =
  List.concat_map
    (fun l ->
      let ms = List.filter (matches lkeys rkeys l) right in
      match (kind, ms) with
      | Inner, _ -> List.map (fun r -> l @ r) ms
      | Left, [] -> [ l @ List.init right_width (fun _ -> Value.Null) ]
      | Left, _ -> List.map (fun r -> l @ r) ms
      | Semi, [] -> []
      | Semi, _ -> [ l ]
      | Anti, [] -> [ l ]
      | Anti, _ -> [])
    left

(* Groups in input order of their first row, each with its rows in input
   order. *)
let groups keys rows =
  let rec add groups r =
    match groups with
    | [] -> [ (project r keys, [ r ]) ]
    | (k, rs) :: gs ->
        if List.compare Value.compare k (project r keys) = 0 then
          (k, r :: rs) :: gs
        else (k, rs) :: add gs r
  in
  List.fold_left add [] rows |> List.map (fun (k, rs) -> (k, List.rev rs))

(* An aggregate: from the rows of a group to a value. *)
type agg = row list -> Value.t

let group_by keys (aggs : agg list) rows =
  let gs = groups keys rows in
  let gs = if keys = [] && gs = [] then [ ([], []) ] else gs in
  List.map (fun (k, rs) -> k @ List.map (fun a -> a rs) aggs) gs

let non_null col rows =
  List.filter (fun v -> v <> Value.Null) (List.map (fun r -> get r col) rows)

let count : agg = fun rs -> Value.Int (List.length rs)

let sum col : agg =
 fun rs ->
  match non_null col rs with
  | [] -> Value.Null
  | vs ->
      Value.Int
        (List.fold_left
           (fun s v -> match v with Value.Int i -> s + i | _ -> assert false)
           0 vs)

let sum_float col : agg =
 fun rs ->
  match non_null col rs with
  | [] -> Value.Null
  | vs ->
      Value.Float
        (List.fold_left
           (fun s v ->
             match v with Value.Float x -> s +. x | _ -> assert false)
           0. vs)

let extremum pick col : agg =
 fun rs ->
  match non_null col rs with
  | [] -> Value.Null
  | v :: vs ->
      List.fold_left (fun a x -> if pick (Value.compare x a) then x else a) v vs

let min = extremum (fun c -> c < 0)
let max = extremum (fun c -> c > 0)
let first col : agg = function [] -> Value.Null | r :: _ -> get r col

let last col : agg =
 fun rs -> match List.rev rs with [] -> Value.Null | r :: _ -> get r col

let list col : agg = fun rs -> Value.List (non_null col rs)
let distinct rows = List.sort_uniq compare_rows rows

(* Window functions: rows sorted by [within @ order], partitions are runs of
   equal [within] values, each row extended with one value per function. *)
type win =
  | Index
  | Is_first
  | Is_last
  | Running_sum of { exclusive : bool; col : int }
  | Running_count of { exclusive : bool; cond : row -> bool option }
  | Lag of int
  | Lead of int

let partitions within rows =
  let rec go acc current = function
    | [] -> List.rev (match current with [] -> acc | c -> List.rev c :: acc)
    | r :: rs -> (
        match current with
        | c :: _ when compare_on within c r = 0 -> go acc (r :: current) rs
        | [] -> go acc [ r ] rs
        | c -> go (List.rev c :: acc) [ r ] rs)
  in
  go [] [] rows

let window ~within ~order funcs rows =
  let rows = sort_by (within @ order) rows in
  List.concat_map
    (fun part ->
      let a = Array.of_list part in
      let n = Array.length a in
      let prefix_sum upto f =
        let s = ref 0 in
        for j = 0 to upto do
          s := !s + f a.(j)
        done;
        !s
      in
      List.init n (fun i ->
          a.(i)
          @ List.map
              (function
                | Index -> Value.Int i
                | Is_first -> Value.Bool (i = 0)
                | Is_last -> Value.Bool (i = n - 1)
                | Running_sum { exclusive; col } ->
                    Value.Int
                      (prefix_sum
                         (if exclusive then i - 1 else i)
                         (fun r ->
                           match get r col with Value.Int x -> x | _ -> 0))
                | Running_count { exclusive; cond } ->
                    Value.Int
                      (prefix_sum
                         (if exclusive then i - 1 else i)
                         (fun r -> if cond r = Some true then 1 else 0))
                | Lag col -> if i = 0 then Value.Null else get a.(i - 1) col
                | Lead col ->
                    if i = n - 1 then Value.Null else get a.(i + 1) col)
              funcs))
    (partitions within rows)
