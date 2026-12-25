let of_cars = [ "motorcar"; "motor_vehicle"; "vehicle" ]

let kind_keys =
  List.map (fun v -> "restriction:" ^ v) of_cars @ [ "restriction" ]

let tag_keys = Array.of_list ("type" :: "except" :: kind_keys)

let kind_of_tags tag =
  let excepted v =
    String.split_on_char ';' v
    |> List.concat_map (String.split_on_char ',')
    |> List.exists (fun v -> List.exists (String.equal (String.trim v)) of_cars)
  in
  match (tag "type", List.find_map tag kind_keys) with
  | Some "restriction", Some kind
    when not (Option.fold ~none:false ~some:excepted (tag "except")) ->
      if String.starts_with ~prefix:"no_" kind then Some false
      else if String.starts_with ~prefix:"only_" kind then Some true
      else None
  | _ -> None

type role = From | To | Via_node | Via_way

let role_of ~member_type ~role =
  match (member_type, role) with
  | "way", "from" -> Some From
  | "way", "to" -> Some To
  | "node", "via" -> Some Via_node
  | "way", "via" -> Some Via_way
  | _ -> None

let same_role a b =
  match (a, b) with
  | From, From | To, To | Via_node, Via_node | Via_way, Via_way -> true
  | _ -> false

type edge = {
  way : int;
  piece : int;
  source : int;
  target : int;
  forward : bool;
  backward : bool;
}

type step = { edge : edge; reversed : bool }

let start s = if s.reversed then s.edge.target else s.edge.source
let finish s = if s.reversed then s.edge.source else s.edge.target
let back s = { s with reversed = not s.reversed }
let is_open s = if s.reversed then s.edge.backward else s.edge.forward

let same a b =
  a.edge.way = b.edge.way
  && a.edge.piece = b.edge.piece
  && Bool.equal a.reversed b.reversed

let compare_steps a b =
  match Int.compare a.edge.way b.edge.way with
  | 0 -> (
      match Int.compare a.edge.piece b.edge.piece with
      | 0 -> Bool.compare a.reversed b.reversed
      | c -> c)
  | c -> c

module Int_set = Set.Make (Int)
module Int_map = Map.Make (Int)

let sequences ~members ~edges =
  let in_order role =
    List.filter_map
      (fun (r, id) -> if same_role r role then Some id else None)
      members
  in
  let from = List.sort_uniq Int.compare (in_order From)
  and to_ = List.sort_uniq Int.compare (in_order To)
  and via_nodes = in_order Via_node
  and via_ways = in_order Via_way in
  (* The edges of a way, both ways. *)
  let steps =
    List.fold_left
      (fun m e ->
        let old = Option.value (Int_map.find_opt e.way m) ~default:[] in
        Int_map.add e.way
          ({ edge = e; reversed = false }
          :: { edge = e; reversed = true }
          :: old)
          m)
      Int_map.empty edges
    |> Int_map.map (List.sort compare_steps)
  in
  let steps_of way = Option.value (Int_map.find_opt way steps) ~default:[] in
  let leaving way node = List.filter (fun s -> start s = node) (steps_of way) in
  let pairs f = List.concat_map (fun a -> List.concat_map (f a) to_) from in
  let known way = Int_map.mem way steps in
  let ends way = List.map start (steps_of way) |> Int_set.of_list in
  if
    not
      (List.for_all known from && List.for_all known to_
      && List.for_all known via_ways)
  then []
  else
    (match (via_ways, via_nodes) with
      | [], [] -> []
      | [], node :: _ ->
          pairs (fun f t ->
              (* Seen from the junction. *)
              let before = leaving f node and after = leaving t node in
              let turns_round =
                f = t && List.compare_length_with before 1 > 0
              in
              List.concat_map
                (fun a ->
                  List.filter (fun c -> (not turns_round) || same a c) after
                  |> List.map (fun c -> [ back a; c ]))
                before)
      | first :: _, _ ->
          let last = List.nth via_ways (List.length via_ways - 1) in
          let vias = List.sort_uniq Int.compare via_ways in
          (* The shortest paths of the edges of the [via] ways from a node, reversed. *)
          let paths node =
            let rec next found = function
              | [] -> found
              | nodes ->
                  let found, reached =
                    List.fold_left
                      (fun (found, reached) (node, path) ->
                        List.concat_map (fun way -> leaving way node) vias
                        |> List.filter is_open
                        |> List.fold_left
                             (fun (found, reached) s ->
                               let node = finish s in
                               if Int_map.mem node found then (found, reached)
                               else
                                 let path = s :: path in
                                 ( Int_map.add node path found,
                                   (node, path) :: reached ))
                             (found, reached))
                      (found, []) nodes
                  in
                  next found (List.rev reached)
            in
            next (Int_map.singleton node []) [ (node, []) ]
          in
          pairs (fun f t ->
              Int_set.inter (ends f) (ends first)
              |> Int_set.elements
              |> List.concat_map (fun s ->
                  let paths = paths s in
                  Int_set.inter (ends t) (ends last)
                  |> Int_set.elements
                  |> List.concat_map (fun g ->
                      match Int_map.find_opt g paths with
                      | None | Some [] -> []
                      | Some path ->
                          List.concat_map
                            (fun a ->
                              List.map
                                (fun c -> (back a :: List.rev path) @ [ c ])
                                (leaving t g))
                            (leaving f s)))))
    |> List.filter (List.for_all is_open)
