type props = {
  sorted_by : int list;
  unique : int list list;
  monotone : int list;
}

type op =
  | Scan of { table : Table.t; columns : int list }
  | Filter of bool Rexpr.t
  | Project of Rexpr.any array
  | Sort of int list
  | Merge_join of {
      kind : Logical.join_kind;
      left_keys : int list;
      right_keys : int list;
    }
  | Lookup_join of {
      kind : Logical.join_kind;
      left_key : int;
      right_key : int;
      out_left : int array;
      out_right : int array;
    }
  | Group_by of { keys : int list; aggs : Rexpr.any_agg array }
  | Distinct
  | Window of {
      within : int list;
      order_by : string list;
      funcs : Rexpr.any_win array;
    }
  | Limit of int
  | Union
  | Merge_union of int list
  | Flat_map of {
      name : string;
      inputs : Rexpr.any array;
      passthrough : int list;
      outputs : (string * Type.any) array;
      origin : Expr.table_id;
      kept : int list;
      ordinal : bool;
      f : Logical.row_fn;
    }

type t = { op : op; schema : Schema.t; props : props; inputs : t list }

(* ---- Properties ---- *)

let mem_int (x : int) l = List.exists (fun y -> y = x) l

let dedupe l =
  List.rev
    (List.fold_left (fun acc x -> if mem_int x acc then acc else x :: acc) [] l)

let subset a b = List.for_all (fun x -> mem_int x b) a

(* Some unique key lies within these columns: no two rows agree on them. *)
let rows_distinct_on props ids =
  List.exists (fun u -> subset u ids) props.unique

let satisfies props required =
  let rec go seen sorted = function
    | [] -> true
    | r :: rs -> (
        rows_distinct_on props seen
        ||
        match sorted with
        | s :: ss when s = r -> go (r :: seen) ss rs
        | s :: ss when mem_int s props.monotone -> go seen ss (r :: rs)
        | _ -> false)
  in
  go [] props.sorted_by (dedupe required)

(* An order of [keys] (taken as a set) that the input may already have: the
   longest prefix of [sorted_by] made of keys, then the other keys. *)
let order_for props keys =
  let rec prefix = function
    | s :: ss when mem_int s keys -> s :: prefix ss
    | _ -> []
  in
  let p = dedupe (prefix props.sorted_by) in
  p @ List.filter (fun k -> not (mem_int k p)) (dedupe keys)

(* The properties that still hold on a subset of the columns: the longest
   prefix of [sorted_by] still present (a missing monotone column may be
   skipped), the unique keys still present. *)
let restrict props present =
  let rec prefix = function
    | s :: ss when mem_int s present -> s :: prefix ss
    | s :: ss when mem_int s props.monotone -> prefix ss
    | _ -> []
  in
  let sorted_by = prefix props.sorted_by in
  {
    sorted_by;
    unique = List.filter (fun u -> subset u present) props.unique;
    monotone = List.filter (fun m -> mem_int m sorted_by) props.monotone;
  }

let ids_of schema positions = List.map (fun i -> schema.(i).Schema.id) positions
let positions_of schema ids = List.map (Schema.position_of_id schema) ids

let names schema ids =
  String.concat ", "
    (List.map
       (fun id -> Schema.display schema.(Schema.position_of_id schema id))
       ids)

let lookup_joins = Atomic.make true
let set_lookup_joins b = Atomic.set lookup_joins b

(* ---- Nodes ---- *)

let scan table schema =
  let ids = ids_of schema in
  {
    op = Scan { table; columns = List.init (Array.length schema) Fun.id };
    schema;
    props =
      {
        sorted_by = ids (Table.sorted_by table);
        unique = List.map ids (Table.unique table);
        monotone = [];
      };
    inputs = [];
  }

let rec sort keys input =
  let key_ids = ids_of input.schema keys in
  let make_merge_union u_keys u_schema u_inputs =
    let sorted_inputs =
      List.map (fun b -> ensure_sorted b (ids_of b.schema u_keys)) u_inputs
    in
    {
      op = Merge_union u_keys;
      schema = u_schema;
      props = { sorted_by = ids_of u_schema u_keys; unique = []; monotone = [] };
      inputs = sorted_inputs;
    }
  in
  let any_sorted u_keys u_inputs =
    List.length u_inputs >= 2
    && List.exists
         (fun b -> satisfies b.props (ids_of b.schema u_keys))
         u_inputs
  in
  let default () =
    {
      op = Sort keys;
      schema = input.schema;
      props =
        {
          input.props with
          sorted_by = dedupe (key_ids @ input.props.sorted_by);
          monotone = [];
        };
      inputs = [ input ];
    }
  in
  match (input.op, input.inputs) with
  | Union, u_inputs when any_sorted keys u_inputs ->
      make_merge_union keys input.schema u_inputs
  | Project exprs, [ { op = Union; inputs = u_inputs; schema = u_schema; _ } ]
    when Array.for_all
           (function Rexpr.Any (Rexpr.Input _) -> true | _ -> false)
           exprs ->
      let src_of j =
        match exprs.(j) with
        | Rexpr.Any (Rexpr.Input (_, src)) -> src
        | _ -> assert false
      in
      let u_keys = List.map src_of keys in
      if any_sorted u_keys u_inputs then
        let u' = make_merge_union u_keys u_schema u_inputs in
        {
          op = Project exprs;
          schema = input.schema;
          props = restrict u'.props (Schema.ids input.schema);
          inputs = [ u' ];
        }
      else default ()
  | _ -> default ()

(* [input] sorted by the column ids [ids], adding a sort if needed. *)
and ensure_sorted input ids =
  if satisfies input.props ids then input
  else sort (positions_of input.schema ids) input

let project exprs schema input =
  {
    op = Project exprs;
    schema;
    props = restrict input.props (Schema.ids schema);
    inputs = [ input ];
  }

let merge_join kind keys schema left right =
  let pairs =
    List.map
      (fun (l, r) -> (left.schema.(l).Schema.id, right.schema.(r).Schema.id))
      keys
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
          let matching, others =
            List.partition (fun p -> side_ids p = id) remaining
          in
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
  (* The lookup join rule: one int key, a right side unique on it (or a semi or anti
     join, which only asks whether a key exists), and a merge join that would need a
     sort. Then the right side is indexed and the left side streams in its own order. *)
  let lookup =
    Atomic.get lookup_joins
    &&
    match (keys, perm) with
    | [ (l, _) ], [ (_, r) ] -> (
        (match left.schema.(l).Schema.ty with
          | Type.Any Type.Int -> true
          | _ -> false)
        && cost perm > 0
        &&
        match kind with
        | Logical.Inner | Logical.Left -> rows_distinct_on right.props [ r ]
        | Logical.Semi | Logical.Anti -> true)
    | _ -> false
  in
  if lookup then
    let l, r = List.hd keys in
    let out_left = Array.init (Array.length left.schema) Fun.id in
    let out_right =
      match kind with
      | Logical.Semi | Logical.Anti -> [||]
      | Logical.Inner | Logical.Left ->
          Array.init (Array.length right.schema) Fun.id
    in
    {
      op =
        Lookup_join { kind; left_key = l; right_key = r; out_left; out_right };
      schema;
      props = left.props;
      inputs = [ left; right ];
    }
  else
    let left = ensure_sorted left (List.map fst perm) in
    let right = ensure_sorted right (List.map snd perm) in
    let unique =
      match kind with
      | Logical.Semi | Logical.Anti -> left.props.unique
      | Logical.Inner | Logical.Left ->
          if rows_distinct_on right.props (List.map snd perm) then
            left.props.unique
          else []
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
      props =
        {
          sorted_by = left.props.sorted_by;
          unique;
          monotone = left.props.monotone;
        };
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
        | s :: ss when mem_int s key_ids -> s :: prefix ss
        | _ -> []
      in
      (input, prefix input.props.sorted_by)
    else (sort (positions_of input.schema order) input, order)
  in
  {
    op = Group_by { keys; aggs };
    schema;
    props = { sorted_by; unique = [ dedupe key_ids ]; monotone = [] };
    inputs = [ input ];
  }

let distinct input =
  if not (List.is_empty input.props.unique) then input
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

let is_order_independent (Rexpr.Any_win w) =
  match w with Rexpr.Has_peers -> true | _ -> false

(* The input is sorted by the partition keys (in an order it may already
   have), then the order keys. That order must be total unless every window
   function is order-independent (e.g. [Win.has_peers]), so that the result
   never depends on the order rows happened to arrive in. *)
let window ~within ~order_by funcs schema input =
  let w_ids = dedupe (ids_of input.schema within) in
  let w_order = order_for input.props w_ids in
  let o_ids =
    List.filter
      (fun i -> not (mem_int i w_ids))
      (dedupe (ids_of input.schema order_by))
  in
  let order_independent =
    List.is_empty o_ids && Array.for_all is_order_independent funcs
  in
  let required = w_order @ o_ids in
  let input = ensure_sorted input required in
  if (not order_independent) && not (rows_distinct_on input.props required) then
    Error.fail
      "Q.window: the order within partitions is not total: the rows are not \
       known to be unique on (%s). Add order keys that make it so (e.g. a \
       unique id). Known unique keys: %s"
      (names input.schema required)
      (match input.props.unique with
      | [] -> "none"
      | l ->
          String.concat " "
            (List.map (fun u -> "(" ^ names input.schema u ^ ")") l));
  let width = Array.length input.schema in
  let func_id k = schema.(width + k).Schema.id in
  let counter =
    let rec find k =
      if k >= Array.length funcs then None
      else
        let (Rexpr.Any_win w) = funcs.(k) in
        if Rexpr.is_counter w then Some (func_id k) else find (k + 1)
    in
    find 0
  in
  let index_keys =
    List.concat
      (List.mapi
         (fun k (Rexpr.Any_win w) ->
           match w with Rexpr.Index -> [ w_ids @ [ func_id k ] ] | _ -> [])
         (Array.to_list funcs))
  in
  let sorted_by, monotone =
    match counter with
    | Some c -> (w_order @ [ c ] @ o_ids, [ c ])
    | None -> (required, [])
  in
  {
    op =
      Window
        {
          within;
          order_by =
            List.map
              (fun id ->
                Schema.display
                  input.schema.(Schema.position_of_id input.schema id))
              o_ids;
          funcs;
        };
    schema;
    props = { sorted_by; unique = input.props.unique @ index_keys; monotone };
    inputs = [ input ];
  }

(* The rows of the input, each repeated for the rows the function emits from it, then the
   ordinal: the input's order and keys still hold on the passthrough columns (keys only
   with the ordinal appended); with the ordinal, the order extends with it when no two
   input rows agree on that order. *)
let flat_props props present ~at_most_one ord =
  let r = restrict props present in
  match ord with
  | None -> if at_most_one then r else { r with unique = [] }
  | Some o ->
      let distinct = rows_distinct_on props r.sorted_by in
      {
        sorted_by = (if distinct then r.sorted_by @ [ o ] else r.sorted_by);
        unique =
          (if at_most_one then r.unique
           else List.map (fun u -> u @ [ o ]) r.unique);
        monotone = (if distinct then [] else r.monotone);
      }

(* The rows of each input in turn: in general no order and no unique key. Except when a
   column is a constant in each input, the constants increasing strictly from one input
   to the next (a tag such as ["relation"] then ["way"]): the output is then sorted by
   that column, then by the columns every input is sorted by (the longest common prefix,
   by position), and unique on it with any key unique in every input. A union of sorted
   tables, each tagged, so needs no sort to be joined or grouped on the tag and key. *)
type constant = Constant : 'a Type.t * 'a -> constant

let union_props schema (inputs : t list) =
  let none = { sorted_by = []; unique = []; monotone = [] } in
  let rec const k (p : t) =
    match (p.op, p.inputs) with
    | Project exprs, _ when k < Array.length exprs -> (
        match exprs.(k) with
        | Rexpr.Any (Rexpr.Const (ty, v)) -> Some (Constant (ty, v))
        | _ -> None)
    | Filter _, [ input ] -> const k input
    | _ -> None
  in
  let increasing k =
    let rec go = function
      | Some (Constant (ta, a)) :: (Some (Constant (tb, b)) :: _ as rest) -> (
          match Type.equal ta tb with
          | Some Equal -> Type.compare ta a b < 0 && go rest
          | None -> false)
      | [ Some _ ] -> true
      | _ -> false
    in
    go (List.map (const k) inputs)
  in
  match List.find_opt increasing (List.init (Array.length schema) Fun.id) with
  | None -> none
  | Some k ->
      let positions (p : t) l =
        List.filter (fun i -> i <> k) (positions_of p.schema l)
      in
      let rec common a b =
        match (a, b) with
        | x :: a, y :: b when x = y -> x :: common a b
        | _ -> []
      in
      let sorted =
        match List.map (fun p -> positions p p.props.sorted_by) inputs with
        | [] -> []
        | s :: rest -> List.fold_left common s rest
      in
      (* Keys (as positions) unique in input 0 within which every input has a unique key. *)
      let unique =
        match inputs with
        | [] -> []
        | p0 :: _ ->
            List.filter
              (fun u ->
                List.for_all
                  (fun p ->
                    List.exists
                      (fun v -> subset v u)
                      (List.map (positions p) p.props.unique))
                  inputs)
              (List.map (positions p0) p0.props.unique)
      in
      {
        sorted_by = ids_of schema (k :: sorted);
        unique = List.map (fun u -> ids_of schema (k :: u)) unique;
        monotone = [];
      }

let rec const_eq_cols (e : bool Rexpr.t) =
  match e with
  | Rexpr.And (a, b) -> const_eq_cols a @ const_eq_cols b
  | Rexpr.Compare (Expr.Eq, Rexpr.Input (_, j), Rexpr.Const _)
  | Rexpr.Compare (Expr.Eq, Rexpr.Const _, Rexpr.Input (_, j)) ->
      [ j ]
  | _ -> []

(* Columns constrained to a constant by [pred] have only one value in the filtered output:
   they may be skipped in [sorted_by] ([monotone]) and dropped from [unique] keys. *)
let filter_props schema props pred =
  match const_eq_cols pred with
  | [] -> props
  | cols ->
      let const_ids = ids_of schema cols in
      let monotone =
        dedupe
          (props.monotone
          @ List.filter (fun id -> mem_int id props.sorted_by) const_ids)
      in
      let unique =
        List.map
          (fun u -> List.filter (fun id -> not (mem_int id const_ids)) u)
          props.unique
      in
      { props with monotone; unique }

let rec push_filter pred (p : t) =
  match (p.op, p.inputs) with
  | Union, inputs ->
      let pushed = List.map (push_filter pred) inputs in
      {
        p with
        op = Union;
        inputs = pushed;
        props = union_props p.schema pushed;
      }
  | Merge_union keys, inputs ->
      let pushed = List.map (push_filter pred) inputs in
      { p with op = Merge_union keys; inputs = pushed }
  | Project exprs, [ input ] ->
      let refs = Rexpr.inputs pred in
      let all_passthrough =
        List.for_all
          (fun j ->
            match exprs.(j) with
            | Rexpr.Any (Rexpr.Input _) -> true
            | _ -> false)
          refs
      in
      if all_passthrough then
        let pred' =
          Rexpr.map_inputs
            (fun j ->
              match exprs.(j) with
              | Rexpr.Any (Rexpr.Input (_, src)) -> src
              | _ -> assert false)
            pred
        in
        let input' = push_filter pred' input in
        {
          p with
          inputs = [ input' ];
          props = restrict input'.props (Schema.ids p.schema);
        }
      else
        {
          op = Filter pred;
          schema = p.schema;
          props = filter_props p.schema p.props pred;
          inputs = [ p ];
        }
  | _ ->
      {
        op = Filter pred;
        schema = p.schema;
        props = filter_props p.schema p.props pred;
        inputs = [ p ];
      }

let rec plan_node (q : Logical.t) =
  let p =
    match q.node with
    | Logical.Scan table -> scan table q.schema
    | Logical.Filter (pred, input) -> push_filter pred (plan_node input)
    | Logical.Project (exprs, input) -> project exprs q.schema (plan_node input)
    | Logical.Join { kind; keys; left; right } ->
        merge_join kind keys q.schema (plan_node left) (plan_node right)
    | Logical.Order_by (keys, input) ->
        let input = plan_node input in
        ensure_sorted input (ids_of input.schema keys)
    | Logical.Group_by { keys; aggs; input } ->
        group_by keys aggs q.schema (plan_node input)
    | Logical.Distinct input -> distinct (plan_node input)
    | Logical.Window { within; order_by; funcs; input } ->
        window ~within ~order_by funcs q.schema (plan_node input)
    | Logical.Limit (n, input) ->
        let input = plan_node input in
        {
          op = Limit n;
          schema = q.schema;
          props = input.props;
          inputs = [ input ];
        }
    | Logical.Union inputs ->
        let inputs = List.map plan_node inputs in
        {
          op = Union;
          schema = q.schema;
          props = union_props q.schema inputs;
          inputs;
        }
    | Logical.Flat_map
        { name; inputs; outputs; origin; ordinal; at_most_one; f; input } ->
        let input = plan_node input in
        let w = Array.length input.schema in
        let ord =
          if ordinal then Some q.schema.(Array.length q.schema - 1).Schema.id
          else None
        in
        {
          op =
            Flat_map
              {
                name;
                inputs;
                passthrough = List.init w Fun.id;
                outputs;
                origin;
                kept = List.init (Array.length outputs) Fun.id;
                ordinal;
                f;
              };
          schema = q.schema;
          props =
            flat_props input.props (Schema.ids input.schema) ~at_most_one ord;
          inputs = [ input ];
        }
  in
  (* Same columns and ids; [q.schema] may carry other labels (alias). *)
  { p with schema = q.schema }

(* ---- Column pruning ----

   [prune p needed] keeps, of the output columns of [p], at least those at the
   positions [needed], and drops the others where it can, down to the scans.
   The result's schema is [p.schema] restricted to the kept positions, in the
   same order; the returned array maps each old position to its new one (-1
   when dropped). Row order and properties are unchanged, apart from
   properties mentioning dropped columns. *)

let kept_of m =
  List.filter (fun i -> m.(i) >= 0) (List.init (Array.length m) Fun.id)

let rec prune p needed =
  let width = Array.length p.schema in
  let node op inputs kept =
    let kept = List.sort_uniq compare kept in
    let schema = Array.of_list (List.map (fun i -> p.schema.(i)) kept) in
    let m = Array.make width (-1) in
    List.iteri (fun j i -> m.(i) <- j) kept;
    ({ op; schema; props = restrict p.props (Schema.ids schema); inputs }, m)
  in
  let remap m l = List.map (fun i -> m.(i)) l in
  let remap_expr m e = Rexpr.map_inputs (fun i -> m.(i)) e in
  match (p.op, p.inputs) with
  | Scan { table; columns }, [] ->
      let kept = List.sort_uniq compare needed in
      (* At least one column, which carries the row count. *)
      let kept = if List.is_empty kept && width > 0 then [ 0 ] else kept in
      let columns = Array.of_list columns in
      node
        (Scan { table; columns = List.map (fun i -> columns.(i)) kept })
        [] kept
  | Filter pred, [ input ] ->
      let input, m = prune input (needed @ Rexpr.inputs pred) in
      node (Filter (remap_expr m pred)) [ input ] (kept_of m)
  | Project exprs, [ input ] ->
      let kept = List.sort_uniq compare needed in
      let used =
        List.concat_map
          (fun j ->
            let (Rexpr.Any e) = exprs.(j) in
            Rexpr.inputs e)
          kept
      in
      let input, m = prune input used in
      let exprs =
        List.map
          (fun j ->
            let (Rexpr.Any e) = exprs.(j) in
            Rexpr.Any (remap_expr m e))
          kept
      in
      node (Project (Array.of_list exprs)) [ input ] kept
  | Sort keys, [ input ] ->
      let input, m = prune input (needed @ keys) in
      node (Sort (remap m keys)) [ input ] (kept_of m)
  | Merge_join { kind; left_keys; right_keys }, [ left; right ] -> (
      let wl = Array.length left.schema in
      let join ml mr left right kept =
        node
          (Merge_join
             {
               kind;
               left_keys = remap ml left_keys;
               right_keys = remap mr right_keys;
             })
          [ left; right ] kept
      in
      match kind with
      | Logical.Semi | Logical.Anti ->
          let left, ml = prune left (needed @ left_keys) in
          let right, mr = prune right right_keys in
          join ml mr left right (kept_of ml)
      | Logical.Inner | Logical.Left ->
          let ln = List.filter (fun i -> i < wl) needed in
          let rn =
            List.filter_map
              (fun i -> if i >= wl then Some (i - wl) else None)
              needed
          in
          let left, ml = prune left (ln @ left_keys) in
          let right, mr = prune right (rn @ right_keys) in
          join ml mr left right
            (kept_of ml @ List.map (fun i -> i + wl) (kept_of mr)))
  | Lookup_join { kind; left_key; right_key; _ }, [ left; right ] -> (
      let wl = Array.length left.schema in
      let needed = List.sort_uniq compare needed in
      let needed =
        if List.is_empty needed && width > 0 then [ 0 ] else needed
      in
      match kind with
      | Logical.Semi | Logical.Anti ->
          let left, ml = prune left (left_key :: needed) in
          let right, mr = prune right [ right_key ] in
          let out_left = Array.of_list (List.map (fun i -> ml.(i)) needed) in
          node
            (Lookup_join
               {
                 kind;
                 left_key = ml.(left_key);
                 right_key = mr.(right_key);
                 out_left;
                 out_right = [||];
               })
            [ left; right ] needed
      | Logical.Inner | Logical.Left ->
          let ln = List.filter (fun i -> i < wl) needed in
          let rn =
            List.filter_map
              (fun i -> if i >= wl then Some (i - wl) else None)
              needed
          in
          let left, ml = prune left (left_key :: ln) in
          let right, mr = prune right (right_key :: rn) in
          let out_left = Array.of_list (List.map (fun i -> ml.(i)) ln) in
          let out_right = Array.of_list (List.map (fun i -> mr.(i)) rn) in
          node
            (Lookup_join
               {
                 kind;
                 left_key = ml.(left_key);
                 right_key = mr.(right_key);
                 out_left;
                 out_right;
               })
            [ left; right ] needed)
  | Group_by { keys; aggs }, [ input ] ->
      let nk = List.length keys in
      let kept_aggs =
        List.filter
          (fun j -> mem_int (nk + j) needed)
          (List.init (Array.length aggs) Fun.id)
      in
      let used =
        keys
        @ List.concat_map
            (fun j ->
              let (Rexpr.Any_agg a) = aggs.(j) in
              Rexpr.agg_inputs a)
            kept_aggs
      in
      let input, m = prune input used in
      let aggs =
        List.map
          (fun j ->
            let (Rexpr.Any_agg a) = aggs.(j) in
            Rexpr.Any_agg (Rexpr.map_agg_inputs (fun i -> m.(i)) a))
          kept_aggs
      in
      node
        (Group_by { keys = remap m keys; aggs = Array.of_list aggs })
        [ input ]
        (List.init nk Fun.id @ List.map (fun j -> nk + j) kept_aggs)
  | Distinct, [ input ] ->
      let input, m = prune input (List.init width Fun.id) in
      node Distinct [ input ] (kept_of m)
  | Window { within; order_by; funcs }, [ input ] ->
      let wi = Array.length input.schema in
      let kept_funcs =
        List.filter
          (fun j -> mem_int (wi + j) needed)
          (List.init (Array.length funcs) Fun.id)
      in
      let used =
        List.filter (fun i -> i < wi) needed
        @ within
        @ List.concat_map
            (fun j ->
              let (Rexpr.Any_win w) = funcs.(j) in
              Rexpr.win_inputs w)
            kept_funcs
      in
      let input, m = prune input used in
      let funcs =
        List.map
          (fun j ->
            let (Rexpr.Any_win w) = funcs.(j) in
            Rexpr.Any_win (Rexpr.map_win_inputs (fun i -> m.(i)) w))
          kept_funcs
      in
      node
        (Window
           { within = remap m within; order_by; funcs = Array.of_list funcs })
        [ input ]
        (kept_of m @ List.map (fun j -> wi + j) kept_funcs)
  | Limit n, [ input ] ->
      let input, m = prune input needed in
      node (Limit n) [ input ] (kept_of m)
  | Union, inputs ->
      (* Every input must give exactly the kept columns, in the same positions: pruning
         may keep more, which a projection then drops. *)
      let kept = List.sort_uniq compare needed in
      let exactly input =
        let input, m = prune input kept in
        if
          List.equal Int.equal (kept_of m) kept
          && Array.length input.schema = List.length kept
        then input
        else
          let exprs =
            List.map
              (fun i ->
                let (Type.Any ty) = input.schema.(m.(i)).Schema.ty in
                Rexpr.Any (Rexpr.Input (ty, m.(i))))
              kept
          in
          let schema =
            Array.of_list (List.map (fun i -> input.schema.(m.(i))) kept)
          in
          {
            op = Project (Array.of_list exprs);
            schema;
            props = restrict input.props (Schema.ids schema);
            inputs = [ input ];
          }
      in
      node Union (List.map exactly inputs) kept
  | Merge_union keys, inputs ->
      let kept = List.sort_uniq compare (keys @ needed) in
      let exactly input =
        let input, m = prune input kept in
        if
          List.equal Int.equal (kept_of m) kept
          && Array.length input.schema = List.length kept
        then input
        else
          let exprs =
            List.map
              (fun i ->
                let (Type.Any ty) = input.schema.(m.(i)).Schema.ty in
                Rexpr.Any (Rexpr.Input (ty, m.(i))))
              kept
          in
          let schema =
            Array.of_list (List.map (fun i -> input.schema.(m.(i))) kept)
          in
          {
            op = Project (Array.of_list exprs);
            schema;
            props = restrict input.props (Schema.ids schema);
            inputs = [ input ];
          }
      in
      let m = Array.make width (-1) in
      List.iteri (fun j i -> m.(i) <- j) kept;
      node (Merge_union (remap m keys)) (List.map exactly inputs) kept
  | ( Flat_map { name; inputs; passthrough; outputs; origin; kept; ordinal; f },
      [ input ] ) ->
      let np = List.length passthrough and nk = List.length kept in
      let pass = Array.of_list passthrough and kept_a = Array.of_list kept in
      let needed = List.sort_uniq compare needed in
      let need_pass = List.filter (fun j -> j < np) needed in
      let need_out = List.filter (fun j -> j >= np && j < np + nk) needed in
      let need_ord = ordinal && mem_int (np + nk) needed in
      let used =
        List.map (fun j -> pass.(j)) need_pass
        @ List.concat_map
            (fun (Rexpr.Any e) -> Rexpr.inputs e)
            (Array.to_list inputs)
      in
      let input, m = prune input used in
      node
        (Flat_map
           {
             name;
             inputs =
               Array.map
                 (fun (Rexpr.Any e) -> Rexpr.Any (remap_expr m e))
                 inputs;
             passthrough = List.map (fun j -> m.(pass.(j))) need_pass;
             outputs;
             origin;
             kept = List.map (fun j -> kept_a.(j - np)) need_out;
             ordinal = need_ord;
             f;
           })
        [ input ]
        (need_pass @ need_out @ if need_ord then [ np + nk ] else [])
  | _ -> invalid_arg "Physical.prune: malformed plan"

let plan q =
  let p = plan_node q in
  fst (prune p (List.init (Array.length p.schema) Fun.id))

let sorted_by_positions p = positions_of p.schema p.props.sorted_by
let unique_positions p = List.map (positions_of p.schema) p.props.unique
let monotone_positions p = positions_of p.schema p.props.monotone

(* ---- Explain ---- *)

let props_to_string p =
  let sorted =
    if List.is_empty p.props.sorted_by then []
    else [ "sorted_by: " ^ names p.schema p.props.sorted_by ]
  in
  let unique =
    if List.is_empty p.props.unique then []
    else
      [
        "unique: "
        ^ String.concat " "
            (List.map
               (fun u ->
                 if List.is_empty u then "(at most one row)"
                 else "(" ^ names p.schema u ^ ")")
               p.props.unique);
      ]
  in
  match sorted @ unique with
  | [] -> ""
  | l -> "  [" ^ String.concat "; " l ^ "]"

let op_to_string p =
  let input_name i = Schema.display (List.hd p.inputs).schema.(i) in
  let keys schema l =
    String.concat ", " (List.map (fun i -> Schema.display schema.(i)) l)
  in
  let outputs first f items =
    String.concat ", "
      (List.mapi (fun j x -> p.schema.(first + j).name ^ " = " ^ f x) items)
  in
  match p.op with
  | Scan { table; columns } ->
      let all = Table.column_names table in
      if List.length columns = List.length all then "scan " ^ Table.name table
      else
        Printf.sprintf "scan %s (%s)" (Table.name table)
          (String.concat ", " (List.map (List.nth all) columns))
  | Filter pred -> "filter " ^ Rexpr.to_string input_name pred
  | Project exprs ->
      "project "
      ^ String.concat ", "
          (Array.to_list
             (Array.mapi
                (fun j (Rexpr.Any e) ->
                  let out = Schema.display p.schema.(j) in
                  let e = Rexpr.to_string input_name e in
                  if String.equal e out then out
                  else p.schema.(j).name ^ " = " ^ e)
                exprs))
  | Sort ks -> "sort by " ^ keys (List.hd p.inputs).schema ks
  | Merge_join { kind; left_keys; right_keys } ->
      let l = List.nth p.inputs 0 and r = List.nth p.inputs 1 in
      Printf.sprintf "merge %s on %s"
        (Logical.join_kind_name kind)
        (String.concat ", "
           (List.map2
              (fun a b ->
                Schema.display l.schema.(a)
                ^ " = "
                ^ Schema.display r.schema.(b))
              left_keys right_keys))
  | Lookup_join { kind; left_key; right_key; _ } ->
      let l = List.nth p.inputs 0 and r = List.nth p.inputs 1 in
      Printf.sprintf "lookup %s on %s = %s"
        (Logical.join_kind_name kind)
        (Schema.display l.schema.(left_key))
        (Schema.display r.schema.(right_key))
  | Group_by { keys = ks; aggs } ->
      Printf.sprintf "group_by %s: %s"
        (keys (List.hd p.inputs).schema ks)
        (outputs (List.length ks)
           (let seen = ref [] in
            fun (Rexpr.Any_agg a) ->
              match a with
              | Rexpr.Field { record; index; _ } when mem_int record.uid !seen
                ->
                  (* The inputs were shown with the first output of the record. *)
                  Printf.sprintf "%s(...).%s" record.name
                    (fst record.outputs.(index))
              | Rexpr.Field { record; _ } ->
                  seen := record.uid :: !seen;
                  Rexpr.agg_to_string input_name a
              | _ -> Rexpr.agg_to_string input_name a)
           (Array.to_list aggs))
  | Distinct -> "distinct"
  | Window { within; order_by; funcs } ->
      let input = List.hd p.inputs in
      Printf.sprintf "window%s%s: %s"
        (if List.is_empty within then ""
         else " within " ^ keys input.schema within)
        (if List.is_empty order_by then ""
         else " order_by " ^ String.concat ", " order_by)
        (outputs
           (Array.length input.schema)
           (fun (Rexpr.Any_win w) -> Rexpr.win_to_string input_name w)
           (Array.to_list funcs))
  | Limit n -> Printf.sprintf "limit %d" n
  | Union -> "union"
  | Merge_union ks -> "merge_union by " ^ keys p.schema ks
  | Flat_map { name; inputs; outputs; kept; ordinal; _ } ->
      Printf.sprintf "flat_map %s(%s) -> %s%s" name
        (String.concat ", "
           (Array.to_list
              (Array.map
                 (fun (Rexpr.Any e) -> Rexpr.to_string input_name e)
                 inputs)))
        (String.concat ", " (List.map (fun k -> fst outputs.(k)) kept))
        (if ordinal then " + " ^ p.schema.(Array.length p.schema - 1).name
         else "")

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
