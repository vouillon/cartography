type join_kind = Inner | Left | Semi | Anti

type t = { node : node; schema : Schema.t }

and node =
  | Scan of Table.t
  | Filter of bool Rexpr.t * t
  | Project of Rexpr.any array * t
  | Join of { kind : join_kind; keys : (int * int) list; left : t; right : t }
  | Order_by of int list * t
  | Group_by of { keys : int list; aggs : Rexpr.any_agg array; input : t }
  | Distinct of t

let join_kind_name = function
  | Inner -> "join"
  | Left -> "left_join"
  | Semi -> "semi_join"
  | Anti -> "anti_join"

let scan table = { node = Scan table; schema = Schema.of_table table }

let filter e q =
  let pred = Typecheck.check ~context:"Q.filter" q.schema Type.Bool e in
  { node = Filter (pred, q); schema = q.schema }

let check_new_name ~context name =
  if name = "" then Error.fail "%s: empty column name" context;
  if String.contains name '.' then
    Error.fail "%s: column name %S contains a dot (reserved for alias.name)" context name

(* Plain names, not qualified ones: the output of a select or a group_by
   must be usable with [col "name"] and storable as a table. *)
let check_distinct_names ~context (schema : Schema.t) =
  let seen = Hashtbl.create 16 in
  Array.iter
    (fun (e : Schema.entry) ->
      (match Hashtbl.find_opt seen e.name with
      | Some other ->
          Error.fail
            "%s: two output columns are named %s (%s and %s); rename one with as_" context
            e.name (Schema.display other) (Schema.display e)
      | None -> ());
      Hashtbl.add seen e.name e)
    schema

(* The output column of a select item. A plain reference keeps everything
   (id, origin, alias); a renamed reference keeps the id only; a computed
   expression gets a fresh id. *)
let output_entry ~context (input : Schema.t) (Expr.Any e) =
  let (Rexpr.Any r) = Typecheck.expr ~context input e in
  let name =
    match Expr.default_name e with
    | Some n -> n
    | None ->
        Error.fail "%s: the computed column %s needs a name: add |> as_ \"name\"" context
          (Expr.describe e)
  in
  check_new_name ~context name;
  let entry : Schema.entry =
    match (r, e) with
    | Rexpr.Input (_, i), Expr.As _ ->
        { (input.(i)) with name; origin = None; alias = None }
    | Rexpr.Input (_, i), _ -> input.(i)
    | _ ->
        {
          id = Schema.fresh_id ();
          name;
          ty = Type.Any (Rexpr.ty r);
          origin = None;
          alias = None;
        }
  in
  (Rexpr.Any r, entry)

let select items q =
  let context = "Q.select" in
  let items = List.map (output_entry ~context q.schema) (Exprs.to_list items) in
  let schema = Array.of_list (List.map snd items) in
  check_distinct_names ~context schema;
  { node = Project (Array.of_list (List.map fst items), q); schema }

let with_column name e q =
  let context = Printf.sprintf "Q.with_column %S" name in
  check_new_name ~context name;
  if Array.exists (fun (en : Schema.entry) -> en.name = name) q.schema then
    Error.fail "%s: a column named %s already exists. Available columns: %s" context name
      (Schema.describe q.schema);
  let (Rexpr.Any r) = Typecheck.expr ~context q.schema e in
  let passthrough =
    Array.mapi
      (fun i (en : Schema.entry) ->
        let (Type.Any ty) = en.ty in
        Rexpr.Any (Rexpr.Input (ty, i)))
      q.schema
  in
  let entry : Schema.entry =
    match r with
    | Rexpr.Input (_, i) -> { (q.schema.(i)) with name; origin = None; alias = None }
    | _ ->
        {
          id = Schema.fresh_id ();
          name;
          ty = Type.Any (Rexpr.ty r);
          origin = None;
          alias = None;
        }
  in
  {
    node = Project (Array.append passthrough [| Rexpr.Any r |], q);
    schema = Array.append q.schema [| entry |];
  }

let join kind ~on right left =
  let context = "Q." ^ join_kind_name kind in
  let pairs = On.to_list on in
  if pairs = [] then Error.fail "%s: ~on is empty" context;
  let keys =
    List.map
      (fun (On.Pair (l, r)) ->
        let li =
          Schema.resolve ~context:(context ^ " (left side of ~on)") left.schema l
        in
        let ri =
          Schema.resolve ~context:(context ^ " (right side of ~on)") right.schema r
        in
        let (Type.Any lt) = left.schema.(li).ty in
        let (Type.Any rt) = right.schema.(ri).ty in
        (match Type.equal lt rt with
        | Some Equal -> ()
        | None ->
            Error.fail "%s: cannot join %s (%s) with %s (%s)" context
              (Schema.display left.schema.(li))
              (Type.to_string lt)
              (Schema.display right.schema.(ri))
              (Type.to_string rt));
        (li, ri))
      pairs
  in
  let schema =
    match kind with
    | Semi | Anti -> left.schema
    | Inner | Left ->
        (* The right columns get fresh ids: the same subplan may be on both
           sides, and the right columns of a left join hold nulls. *)
        Array.append left.schema
          (Array.map
             (fun (en : Schema.entry) -> { en with id = Schema.fresh_id () })
             right.schema)
  in
  { node = Join { kind; keys; left; right }; schema }

let key_positions ~context q keys =
  List.map (fun (Expr.Any e) -> Schema.resolve ~context q.schema e) (Exprs.to_list keys)

let order_by keys q =
  let positions = key_positions ~context:"Q.order_by" q keys in
  { node = Order_by (positions, q); schema = q.schema }

let group_by keys aggs q =
  let context = "Q.group_by" in
  let keys = key_positions ~context q keys in
  let aggs = Exprs.to_list aggs in
  let agg_entries =
    List.map
      (fun (Expr.Any e) ->
        let name =
          match Expr.default_name e with
          | Some n -> n
          | None ->
              Error.fail "%s: the aggregate %s needs a name: add |> as_ \"name\"" context
                (Expr.describe e)
        in
        check_new_name ~context name;
        let (Rexpr.Any_agg a) = Typecheck.agg ~context q.schema e in
        ( Rexpr.Any_agg a,
          {
            Schema.id = Schema.fresh_id ();
            name;
            ty = Type.Any (Rexpr.agg_ty a);
            origin = None;
            alias = None;
          } ))
      aggs
  in
  let schema =
    Array.of_list (List.map (fun i -> q.schema.(i)) keys @ List.map snd agg_entries)
  in
  check_distinct_names ~context schema;
  {
    node = Group_by { keys; aggs = Array.of_list (List.map fst agg_entries); input = q };
    schema;
  }

let distinct q = { node = Distinct q; schema = q.schema }

let alias name q =
  check_new_name ~context:"Q.alias" name;
  {
    q with
    schema = Array.map (fun (en : Schema.entry) -> { en with alias = Some name }) q.schema;
  }
