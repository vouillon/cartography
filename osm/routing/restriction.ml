let of_cars = [ "motorcar"; "motor_vehicle"; "vehicle" ]

let kind_keys =
  List.map (fun v -> "restriction:" ^ v) of_cars @ [ "restriction" ]

let tag_keys = Array.of_list ("type" :: "except" :: kind_keys)

type kind = { only : bool; u_turn : bool }

let kind_of_tags tag =
  let excepted v =
    String.split_on_char ';' v
    |> List.concat_map (String.split_on_char ',')
    |> List.exists (fun v -> List.exists (String.equal (String.trim v)) of_cars)
  in
  match (tag "type", List.find_map tag kind_keys) with
  | Some "restriction", Some kind
    when not (Option.fold ~none:false ~some:excepted (tag "except")) ->
      let u_turn = String.ends_with ~suffix:"_u_turn" kind in
      if String.starts_with ~prefix:"no_" kind then
        Some { only = false; u_turn }
      else if String.starts_with ~prefix:"only_" kind then
        Some { only = true; u_turn }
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
module Int_tbl = Hashtbl.Make (Int)

(* Guard against malformed OSM relations with hundreds of members or
   combinatorial via-way fan-outs. *)
let max_role_members = 64
let max_bfs_nodes = 256
let max_sequences = 256

let sequences ~u_turn ~members ~edges =
  let in_order role =
    List.filter_map
      (fun (r, id) -> if same_role r role then Some id else None)
      members
  in
  let from = List.sort_uniq Int.compare (in_order From)
  and to_ = List.sort_uniq Int.compare (in_order To)
  and via_nodes = in_order Via_node
  and via_ways = in_order Via_way in
  if
    List.compare_length_with from max_role_members > 0
    || List.compare_length_with to_ max_role_members > 0
    || List.compare_length_with via_ways max_role_members > 0
  then []
  else begin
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
    let leaving way node =
      List.filter (fun s -> start s = node) (steps_of way)
    in
    let known way = Int_map.mem way steps in
    let ends way = List.map start (steps_of way) |> Int_set.of_list in
    if
      not
        (List.for_all known from && List.for_all known to_
        && List.for_all known via_ways)
    then []
    else
      let acc = ref [] and emitted = ref 0 and overflow = ref false in
      let emit seq =
        if List.for_all is_open seq then
          if !emitted < max_sequences then begin
            acc := seq :: !acc;
            incr emitted
          end
          else overflow := true
      in
      (match (via_ways, via_nodes) with
      | [], [ node ] ->
          List.iter
            (fun f ->
              let before = leaving f node in
              List.iter
                (fun t ->
                  let after = leaving t node in
                  let same_way_through =
                    f = t && List.compare_length_with before 1 > 0
                  in
                  List.iter
                    (fun a ->
                      List.iter
                        (fun c ->
                          let keep =
                            if not same_way_through then true
                            else if u_turn then same a c
                            else not (same a c)
                          in
                          if keep then emit [ back a; c ])
                        after)
                    before)
                to_)
            from
      | first :: _, [] ->
          let last = List.nth via_ways (List.length via_ways - 1) in
          let vias = List.sort_uniq Int.compare via_ways in
          (* Pre-index open via-way outgoing steps by start node, preserving the
             exact [vias] then [compare_steps] iteration order. *)
          let via_out =
            List.fold_left
              (fun m way ->
                List.fold_left
                  (fun m s ->
                    if is_open s then
                      let u = start s in
                      let prev =
                        Option.value (Int_map.find_opt u m) ~default:[]
                      in
                      Int_map.add u (s :: prev) m
                    else m)
                  m (steps_of way))
              Int_map.empty vias
            |> Int_map.map List.rev
          in
          let via_leaving node =
            Option.value (Int_map.find_opt node via_out) ~default:[]
          in
          (* The shortest paths of the edges of the [via] ways from a node, reversed,
             memoized by start node across all [(from, to)] pairs. *)
          let paths_cache = Int_tbl.create 8 in
          let paths node =
            match Int_tbl.find_opt paths_cache node with
            | Some p -> p
            | None ->
                let rec next found visited = function
                  | [] -> found
                  | nodes ->
                      let found, visited, reached =
                        List.fold_left
                          (fun (found, visited, reached) (node, path) ->
                            List.fold_left
                              (fun (found, visited, reached) s ->
                                let node = finish s in
                                if Int_map.mem node found then
                                  (found, visited, reached)
                                else if visited >= max_bfs_nodes then begin
                                  overflow := true;
                                  (found, visited, reached)
                                end
                                else
                                  let path = s :: path in
                                  ( Int_map.add node path found,
                                    visited + 1,
                                    (node, path) :: reached ))
                              (found, visited, reached) (via_leaving node))
                          (found, visited, []) nodes
                      in
                      next found visited (List.rev reached)
                in
                let p = next (Int_map.singleton node []) 1 [ (node, []) ] in
                Int_tbl.replace paths_cache node p;
                p
          in
          let first_ends = ends first and last_ends = ends last in
          let via_ends =
            List.fold_left
              (fun s w -> Int_set.union s (ends w))
              Int_set.empty vias
          in
          List.iter
            (fun f ->
              let ef = ends f in
              let ordered_start = Int_set.inter ef first_ends in
              let start_nodes =
                (if Int_set.is_empty ordered_start then
                   Int_set.inter ef via_ends
                 else ordered_start)
                |> Int_set.elements
              in
              List.iter
                (fun t ->
                  let et = ends t in
                  let ordered_goal = Int_set.inter et last_ends in
                  let goal_nodes =
                    (if Int_set.is_empty ordered_goal then
                       Int_set.inter et via_ends
                     else ordered_goal)
                    |> Int_set.elements
                  in
                  List.iter
                    (fun s ->
                      let p = paths s in
                      let from_s = leaving f s in
                      List.iter
                        (fun g ->
                          match Int_map.find_opt g p with
                          | None | Some [] -> ()
                          | Some path ->
                              let mid = List.rev path in
                              let to_g = leaving t g in
                              List.iter
                                (fun a ->
                                  List.iter
                                    (fun c -> emit ((back a :: mid) @ [ c ]))
                                    to_g)
                                from_s)
                        goal_nodes)
                    start_nodes)
                to_)
            from
      | _ -> ());
      if !overflow then [] else List.rev !acc
  end
