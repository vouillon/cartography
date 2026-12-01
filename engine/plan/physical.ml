type props = { sorted_by : int list; unique : int list list }

type op =
  | Scan of Table.t
  | Filter of bool Rexpr.t
  | Project of Rexpr.any array
  | Sort of int list
  | Merge_join of {
      kind : Logical.join_kind;
      left_keys : int list;
      right_keys : int list;
    }
  | Group_by of { keys : int list; aggs : Rexpr.any_agg array }
  | Distinct

type t = { op : op; schema : Schema.t; props : props; inputs : t list }

(* ---- Properties ---- *)

let dedupe l =
  List.rev (List.fold_left (fun acc x -> if List.mem x acc then acc else x :: acc) [] l)

let subset a b = List.for_all (fun x -> List.mem x b) a

(* Some unique key lies within these columns: no two rows agree on them. *)
let rows_distinct_on props ids = List.exists (fun u -> subset u ids) props.unique

let satisfies props required =
  let rec go seen sorted = function
    | [] -> true
    | r :: rs -> (
        rows_distinct_on props seen
        || match sorted with s :: ss when s = r -> go (r :: seen) ss rs | _ -> false)
  in
  go [] props.sorted_by (dedupe required)

(* An order of [keys] (taken as a set) that the input may already have: the
   longest prefix of [sorted_by] made of keys, then the other keys. *)
let order_for props keys =
  let rec prefix = function s :: ss when List.mem s keys -> s :: prefix ss | _ -> [] in
  let p = dedupe (prefix props.sorted_by) in
  p @ List.filter (fun k -> not (List.mem k p)) (dedupe keys)

let ids_of schema positions = List.map (fun i -> schema.(i).Schema.id) positions
let positions_of schema ids = List.map (Schema.position_of_id schema) ids

(* ---- Nodes ---- *)

let scan table schema =
  let ids = ids_of schema in
  {
    op = Scan table;
    schema;
    props =
      {
        sorted_by = ids (Table.sorted_by table);
        unique = List.map ids (Table.unique table);
      };
    inputs = [];
  }

let sort keys input =
  let key_ids = ids_of input.schema keys in
  {
    op = Sort keys;
    schema = input.schema;
    props = { input.props with sorted_by = dedupe (key_ids @ input.props.sorted_by) };
    inputs = [ input ];
  }

(* [input] sorted by the column ids [ids], adding a sort if needed. *)
let ensure_sorted input ids =
  if satisfies input.props ids then input else sort (positions_of input.schema ids) input

let project exprs schema input =
  let out = Schema.ids schema in
  let rec prefix = function s :: ss when List.mem s out -> s :: prefix ss | _ -> [] in
  {
    op = Project exprs;
    schema;
    props =
      {
        sorted_by = prefix input.props.sorted_by;
        unique = List.filter (fun u -> subset u out) input.props.unique;
      };
    inputs = [ input ];
  }

let merge_join kind keys schema left right =
  let pairs =
    List.map (fun (l, r) -> (left.schema.(l).Schema.id, right.schema.(r).Schema.id)) keys
  in
  (* Candidate key orders, as permutations of the pairs: the one the left
     input may have, the one the right input may have. Keep the one that
     needs fewest sorts. *)
  let from_side side_ids props =
    let order = order_for props (List.map side_ids pairs) in
    let rec pick order remaining =
      match order with
      | [] -> remaining
      | id :: rest ->
          let matching, others = List.partition (fun p -> side_ids p = id) remaining in
          matching @ pick rest others
    in
    pick order pairs
  in
  let cost perm =
    (if satisfies left.props (List.map fst perm) then 0 else 1)
    + if satisfies right.props (List.map snd perm) then 0 else 1
  in
  let candidates = [ from_side fst left.props; from_side snd right.props ] in
  let perm =
    List.fold_left
      (fun best c -> if cost c < cost best then c else best)
      (List.hd candidates) candidates
  in
  let left = ensure_sorted left (List.map fst perm) in
  let right = ensure_sorted right (List.map snd perm) in
  let unique =
    match kind with
    | Logical.Semi | Logical.Anti -> left.props.unique
    | Logical.Inner | Logical.Left ->
        if rows_distinct_on right.props (List.map snd perm) then left.props.unique else []
  in
  {
    op =
      Merge_join
        {
          kind;
          left_keys = positions_of left.schema (List.map fst perm);
          right_keys = positions_of right.schema (List.map snd perm);
        };
    schema;
    props = { sorted_by = left.props.sorted_by; unique };
    inputs = [ left; right ];
  }

let group_by keys aggs schema input =
  let key_ids = ids_of input.schema keys in
  let order = order_for input.props key_ids in
  let input, sorted_by =
    if satisfies input.props order then (input, order)
    else if rows_distinct_on input.props key_ids then
      (* Every row is its own group: no need for adjacency. *)
      let rec prefix = function
        | s :: ss when List.mem s key_ids -> s :: prefix ss
        | _ -> []
      in
      (input, prefix input.props.sorted_by)
    else (sort (positions_of input.schema order) input, order)
  in
  {
    op = Group_by { keys; aggs };
    schema;
    props = { sorted_by; unique = [ dedupe key_ids ] };
    inputs = [ input ];
  }

let distinct input =
  if input.props.unique <> [] then input
  else
    let all = dedupe (Schema.ids input.schema) in
    let order = order_for input.props all in
    let input = ensure_sorted input order in
    {
      op = Distinct;
      schema = input.schema;
      props = { input.props with unique = [ all ] };
      inputs = [ input ];
    }

let rec plan (q : Logical.t) =
  let p =
    match q.node with
    | Logical.Scan table -> scan table q.schema
    | Logical.Filter (pred, input) ->
        let input = plan input in
        { op = Filter pred; schema = q.schema; props = input.props; inputs = [ input ] }
    | Logical.Project (exprs, input) -> project exprs q.schema (plan input)
    | Logical.Join { kind; keys; left; right } ->
        merge_join kind keys q.schema (plan left) (plan right)
    | Logical.Order_by (keys, input) ->
        let input = plan input in
        ensure_sorted input (ids_of input.schema keys)
    | Logical.Group_by { keys; aggs; input } -> group_by keys aggs q.schema (plan input)
    | Logical.Distinct input -> distinct (plan input)
  in
  (* Same columns and ids; [q.schema] may carry other labels (alias). *)
  { p with schema = q.schema }

let sorted_by_positions p = positions_of p.schema p.props.sorted_by
let unique_positions p = List.map (positions_of p.schema) p.props.unique

(* ---- Explain ---- *)

let names schema ids =
  String.concat ", "
    (List.map (fun id -> Schema.display schema.(Schema.position_of_id schema id)) ids)

let props_to_string p =
  let sorted =
    if p.props.sorted_by = [] then []
    else [ "sorted_by: " ^ names p.schema p.props.sorted_by ]
  in
  let unique =
    if p.props.unique = [] then []
    else
      [
        "unique: "
        ^ String.concat " "
            (List.map (fun u -> "(" ^ names p.schema u ^ ")") p.props.unique);
      ]
  in
  match sorted @ unique with [] -> "" | l -> "  [" ^ String.concat "; " l ^ "]"

let op_to_string p =
  let input_name i = Schema.display (List.hd p.inputs).schema.(i) in
  let keys schema l =
    String.concat ", " (List.map (fun i -> Schema.display schema.(i)) l)
  in
  match p.op with
  | Scan table -> "scan " ^ Table.name table
  | Filter pred -> "filter " ^ Rexpr.to_string input_name pred
  | Project exprs ->
      "project "
      ^ String.concat ", "
          (Array.to_list
             (Array.mapi
                (fun j (Rexpr.Any e) ->
                  let out = Schema.display p.schema.(j) in
                  let e = Rexpr.to_string input_name e in
                  if e = out then out else p.schema.(j).name ^ " = " ^ e)
                exprs))
  | Sort ks -> "sort by " ^ keys (List.hd p.inputs).schema ks
  | Merge_join { kind; left_keys; right_keys } ->
      let l = List.nth p.inputs 0 and r = List.nth p.inputs 1 in
      Printf.sprintf "merge %s on %s" (Logical.join_kind_name kind)
        (String.concat ", "
           (List.map2
              (fun a b ->
                Schema.display l.schema.(a) ^ " = " ^ Schema.display r.schema.(b))
              left_keys right_keys))
  | Group_by { keys = ks; aggs } ->
      let nk = List.length ks in
      Printf.sprintf "group_by %s: %s"
        (keys (List.hd p.inputs).schema ks)
        (String.concat ", "
           (Array.to_list
              (Array.mapi
                 (fun j (Rexpr.Any_agg a) ->
                   p.schema.(nk + j).name ^ " = " ^ Rexpr.agg_to_string input_name a)
                 aggs)))
  | Distinct -> "distinct"

let to_string p =
  let b = Buffer.create 256 in
  let rec go indent p =
    Buffer.add_string b (String.make indent ' ');
    Buffer.add_string b (op_to_string p);
    Buffer.add_string b (props_to_string p);
    Buffer.add_char b '\n';
    List.iter (go (indent + 2)) p.inputs
  in
  go 0 p;
  Buffer.contents b
