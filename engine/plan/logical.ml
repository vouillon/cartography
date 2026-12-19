type join_kind = Inner | Left | Semi | Anti
type row_emitter = {
  record : Expr.record_out;
  commit : unit -> unit;
}

type row_fn = Batch.t -> int -> row_emitter -> unit

type t = { node : node; schema : Schema.t }

and node =
  | Scan of Table.t
  | Filter of bool Rexpr.t * t
  | Project of Rexpr.any array * t
  | Join of { kind : join_kind; keys : (int * int) list; left : t; right : t }
  | Order_by of int list * t
  | Group_by of { keys : int list; aggs : Rexpr.any_agg array; input : t }
  | Distinct of t
  | Window of {
      within : int list;
      order_by : int list;
      funcs : Rexpr.any_win array;
      input : t;
    }
  | Limit of int * t
  | Union of t list
  | Flat_map of {
      name : string;
      inputs : Rexpr.any array;
      outputs : (string * Type.any) array;
      origin : Expr.table_id;
      ordinal : bool;
      at_most_one : bool;
      f : row_fn;
      input : t;
    }

let join_kind_name = function
  | Inner -> "join"
  | Left -> "left_join"
  | Semi -> "semi_join"
  | Anti -> "anti_join"

let scan table = { node = Scan table; schema = Schema.of_table table }

let filter e q =
  let pred = Typecheck.check ~context:"Q.filter" q.schema Type.Bool e in
  { node = Filter (pred, q); schema = q.schema }

module String_tbl = Hashtbl.Make (String)

let check_new_name ~context name =
  if String.equal name "" then Error.fail "%s: empty column name" context;
  if String.contains name '.' then
    Error.fail "%s: column name %S contains a dot (reserved for alias.name)"
      context name

(* Plain names, not qualified ones: the output of a select or a group_by
   must be usable with [col "name"] and storable as a table. *)
let check_distinct_names ~context (schema : Schema.t) =
  let seen = String_tbl.create 16 in
  Array.iter
    (fun (e : Schema.entry) ->
      (match String_tbl.find_opt seen e.name with
      | Some other ->
          Error.fail
            "%s: two output columns are named %s (%s and %s); rename one with \
             as_"
            context e.name (Schema.display other) (Schema.display e)
      | None -> ());
      String_tbl.add seen e.name e)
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
        Error.fail
          "%s: the computed column %s needs a name: add |> as_ \"name\"" context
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
  if
    Array.exists (fun (en : Schema.entry) -> String.equal en.name name) q.schema
  then
    Error.fail "%s: a column named %s already exists. Available columns: %s"
      context name (Schema.describe q.schema);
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
    | Rexpr.Input (_, i) ->
        { (q.schema.(i)) with name; origin = None; alias = None }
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
  if List.is_empty pairs then Error.fail "%s: ~on is empty" context;
  let keys =
    List.map
      (fun (On.Pair (l, r)) ->
        let li =
          Schema.resolve
            ~context:(context ^ " (left side of ~on)")
            left.schema l
        in
        let ri =
          Schema.resolve
            ~context:(context ^ " (right side of ~on)")
            right.schema r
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
  List.map
    (fun (Expr.Any e) -> Schema.resolve ~context q.schema e)
    (Exprs.to_list keys)

let order_by keys q =
  let positions = key_positions ~context:"Q.order_by" q keys in
  { node = Order_by (positions, q); schema = q.schema }

let group_by keys aggs q =
  let context = "Q.group_by" in
  let keys = key_positions ~context q keys in
  let aggs = Exprs.to_list aggs in
  (* An aggregate of a column is named like the column, unless that name is taken
     by a key or by another aggregate: then it is prefixed by the aggregate's name
     ([min_v], [max_v]). Explicit [as_] names are never changed. *)
  let defaults = List.map (fun (Expr.Any e) -> Expr.default_name e) aggs in
  let key_names = List.map (fun i -> q.schema.(i).Schema.name) keys in
  let taken name k =
    List.exists (String.equal name) key_names
    || List.exists
         (fun (j, d) -> j <> k && Option.equal String.equal d (Some name))
         (List.mapi (fun j d -> (j, d)) defaults)
  in
  let agg_entries =
    List.concat
      (List.mapi
         (fun k (Expr.Any e) ->
           match Typecheck.aggs ~context q.schema e with
           | `Record fields ->
               (* One column per output, named and bound like the columns of the
                  output declaration. *)
               let origin =
                 match e with
                 | Expr.Agg (Expr.Udf_record { origin; _ }) -> Some origin
                 | _ -> None
               in
               List.map
                 (fun (name, ty, agg) ->
                   ( agg,
                     {
                       Schema.id = Schema.fresh_id ();
                       name;
                       ty;
                       origin;
                       alias = None;
                     } ))
                 fields
           | `Single (Rexpr.Any_agg a) ->
               let name =
                 match (Expr.default_name e, Expr.agg_prefixed_name e) with
                 | Some n, Some prefixed when taken n k -> prefixed
                 | Some n, _ -> n
                 | None, _ ->
                     Error.fail
                       "%s: the aggregate %s needs a name: add |> as_ \"name\""
                       context (Expr.describe e)
               in
               check_new_name ~context name;
               [
                 ( Rexpr.Any_agg a,
                   {
                     Schema.id = Schema.fresh_id ();
                     name;
                     ty = Type.Any (Rexpr.agg_ty a);
                     origin = None;
                     alias = None;
                   } );
               ])
         aggs)
  in
  let schema =
    Array.of_list
      (List.map (fun i -> q.schema.(i)) keys @ List.map snd agg_entries)
  in
  check_distinct_names ~context schema;
  {
    node =
      Group_by
        { keys; aggs = Array.of_list (List.map fst agg_entries); input = q };
    schema;
  }

let distinct q = { node = Distinct q; schema = q.schema }

let flat_map ~name ?ordinal ?(at_most_one = false) ~origin ~outputs inputs make
    q =
  let context = "Q.flat_map " ^ name in
  let items =
    List.map (output_entry ~context q.schema) (Exprs.to_list inputs)
  in
  let input_schema = Array.of_list (List.map snd items) in
  check_distinct_names ~context:(context ^ " (inputs)") input_schema;
  let outputs = Array.of_list outputs in
  let out_entries =
    Array.map
      (fun (name, ty) ->
        {
          Schema.id = Schema.fresh_id ();
          name;
          ty;
          origin = Some origin;
          alias = None;
        })
      outputs
  in
  let ord_entries =
    match ordinal with
    | None -> [||]
    | Some name ->
        check_new_name ~context name;
        if
          Array.exists
            (fun (en : Schema.entry) -> String.equal en.name name)
            q.schema
        then
          Error.fail
            "%s: a column named %s already exists. Available columns: %s"
            context name (Schema.describe q.schema);
        [|
          {
            Schema.id = Schema.fresh_id ();
            name;
            ty = Type.Any Type.Int;
            origin = None;
            alias = None;
          };
        |]
  in
  check_distinct_names ~context (Array.append out_entries ord_entries);
  {
    node =
      Flat_map
        {
          name;
          inputs = Array.of_list (List.map fst items);
          outputs;
          origin;
          ordinal = Option.is_some ordinal;
          at_most_one;
          f = make input_schema;
          input = q;
        };
    schema = Array.concat [ q.schema; out_entries; ord_entries ];
  }

let window ~within ~order_by funcs q =
  let context = "Q.window" in
  let within = key_positions ~context:(context ^ " ~within") q within in
  let order_by = key_positions ~context:(context ^ " ~order_by") q order_by in
  let funcs =
    List.map
      (fun (Expr.Any e) ->
        let name =
          match Expr.default_name e with
          | Some n -> n
          | None ->
              Error.fail
                "%s: the window function %s needs a name: add |> as_ \"name\""
                context (Expr.describe e)
        in
        check_new_name ~context name;
        if
          Array.exists
            (fun (en : Schema.entry) -> String.equal en.name name)
            q.schema
        then
          Error.fail
            "%s: a column named %s already exists. Available columns: %s"
            context name (Schema.describe q.schema);
        let (Rexpr.Any_win w) = Typecheck.win ~context q.schema e in
        ( Rexpr.Any_win w,
          {
            Schema.id = Schema.fresh_id ();
            name;
            ty = Type.Any (Rexpr.win_ty w);
            origin = None;
            alias = None;
          } ))
      (Exprs.to_list funcs)
  in
  let schema = Array.append q.schema (Array.of_list (List.map snd funcs)) in
  check_distinct_names ~context (Array.of_list (List.map snd funcs));
  {
    node =
      Window
        {
          within;
          order_by;
          funcs = Array.of_list (List.map fst funcs);
          input = q;
        };
    schema;
  }

let limit n q =
  if n < 0 then Error.fail "Q.limit: negative count %d" n;
  { node = Limit (n, q); schema = q.schema }

let union qs =
  let context = "Q.union" in
  match qs with
  | [] -> Error.fail "%s: no input" context
  | first :: rest ->
      let width = Array.length first.schema in
      List.iteri
        (fun k q ->
          let differ () =
            Error.fail "%s: input %d has columns (%s), input 0 has (%s)" context
              (k + 1) (Schema.describe q.schema)
              (Schema.describe first.schema)
          in
          if Array.length q.schema <> width then differ ();
          Array.iteri
            (fun i (e : Schema.entry) ->
              let (Type.Any a) = e.ty in
              let (Type.Any b) = first.schema.(i).ty in
              if
                (not (String.equal e.name first.schema.(i).name))
                || Option.is_none (Type.equal a b)
              then differ ())
            q.schema)
        rest;
      let schema =
        Array.mapi
          (fun i (e : Schema.entry) ->
            let origin =
              if
                List.for_all
                  (fun q ->
                    Option.equal
                      (fun (a : Expr.table_id) (b : Expr.table_id) ->
                        a.id = b.id && String.equal a.table b.table)
                      q.schema.(i).Schema.origin e.origin)
                  rest
              then e.origin
              else None
            in
            { e with id = Schema.fresh_id (); origin; alias = None })
          first.schema
      in
      { node = Union qs; schema }

let alias name q =
  check_new_name ~context:"Q.alias" name;
  {
    q with
    schema =
      Array.map
        (fun (en : Schema.entry) -> { en with alias = Some name })
        q.schema;
  }

let bind def q =
  let context = "Q.bind " ^ Table.def_name def in
  let declared = Table.declared def in
  let describe_decl () =
    String.concat ", "
      (List.map
         (fun (n, Type.Any ty) -> n ^ " : " ^ Type.to_string ty)
         declared)
  in
  if List.length declared <> Array.length q.schema then
    Error.fail "%s: the query has columns (%s), the declaration (%s)" context
      (Schema.describe q.schema) (describe_decl ());
  let position (name, Type.Any ty) =
    match
      List.filter
        (fun i -> String.equal q.schema.(i).Schema.name name)
        (List.init (Array.length q.schema) Fun.id)
    with
    | [ i ] ->
        let (Type.Any found) = q.schema.(i).ty in
        if Option.is_none (Type.equal found ty) then
          Error.fail "%s: column %s has type %s, declared %s" context name
            (Type.to_string found) (Type.to_string ty);
        i
    | [] ->
        Error.fail "%s: no output column %s. Available columns: %s" context name
          (Schema.describe q.schema)
    | _ -> Error.fail "%s: several output columns are named %s" context name
  in
  let positions = List.map position declared in
  {
    node =
      Project
        ( Array.of_list
            (List.map
               (fun i ->
                 let (Type.Any ty) = q.schema.(i).ty in
                 Rexpr.Any (Rexpr.Input (ty, i)))
               positions),
          q );
    schema =
      Array.of_list
        (List.map
           (fun i ->
             {
               (q.schema.(i)) with
               origin = Some (Table.def_id def);
               alias = None;
             })
           positions);
  }

let reorder positions q =
  {
    node =
      Project
        ( Array.of_list
            (List.map
               (fun i ->
                 let (Type.Any ty) = q.schema.(i).Schema.ty in
                 Rexpr.Any (Rexpr.Input (ty, i)))
               positions),
          q );
    schema = Array.of_list (List.map (fun i -> q.schema.(i)) positions);
  }
