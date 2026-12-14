open Rexpr

let mismatch ~context e (found : _ Type.t) (expected : _ Type.t) =
  Error.fail "%s: %s has type %s but is used as %s" context (Expr.describe e)
    (Type.to_string found) (Type.to_string expected)

let rec expr : type a. context:string -> Schema.t -> a Expr.t -> Rexpr.any =
 fun ~context s e ->
  let check ty e = check ~context s ty e in
  match e with
  | Expr.Const (ty, v) -> Any (Const (ty, v))
  | Expr.Null ty -> Any (Null ty)
  | Expr.Column _ | Expr.Name _ -> (
      let i = Schema.resolve ~context s e in
      let (Type.Any ty) = s.(i).ty in
      match Expr.static_type e with
      | Some expected -> (
          match Type.equal ty expected with
          | Some Equal -> Any (Input (ty, i))
          | None -> mismatch ~context e ty expected)
      | None -> Any (Input (ty, i)))
  | Expr.As (_, e) -> expr ~context s e
  | Expr.Int_op (op, a, b) ->
      Any (Int_op (op, check Type.Int a, check Type.Int b))
  | Expr.Float_op (op, a, b) ->
      Any (Float_op (op, check Type.Float a, check Type.Float b))
  | Expr.Compare (op, a, b) ->
      let (Any ra) = expr ~context s a in
      Any (Compare (op, ra, same_type ~context ~what:"comparison" s a ra b))
  | Expr.And (a, b) -> Any (And (check Type.Bool a, check Type.Bool b))
  | Expr.Or (a, b) -> Any (Or (check Type.Bool a, check Type.Bool b))
  | Expr.Not a -> Any (Not (check Type.Bool a))
  | Expr.Is_null a ->
      let (Any ra) = expr ~context s a in
      Any (Is_null ra)
  | Expr.Coalesce (a, b) ->
      let (Any ra) = expr ~context s a in
      Any (Coalesce (ra, same_type ~context ~what:"coalesce" s a ra b))
  | Expr.If (c, a, b) ->
      let (Any ra) = expr ~context s a in
      Any (If (check Type.Bool c, ra, same_type ~context ~what:"if_" s a ra b))
  | Expr.Float_of_int a -> Any (Float_of_int (check Type.Int a))
  | Expr.Int_of_bool a -> Any (Int_of_bool (check Type.Bool a))
  | Expr.List_length l -> (
      let (Any rl) = expr ~context s l in
      match Rexpr.ty rl with
      | Type.List _ -> Any (List_length rl)
      | ty ->
          Error.fail "%s: list_length of %s, which has type %s" context
            (Expr.describe l) (Type.to_string ty))
  | Expr.List_min l -> (
      let (Any rl) = expr ~context s l in
      match Rexpr.ty rl with
      | Type.List _ -> Any (List_min rl)
      | ty ->
          Error.fail "%s: list_min of %s, which has type %s" context
            (Expr.describe l) (Type.to_string ty))
  | Expr.List_max l -> (
      let (Any rl) = expr ~context s l in
      match Rexpr.ty rl with
      | Type.List _ -> Any (List_max rl)
      | ty ->
          Error.fail "%s: list_max of %s, which has type %s" context
            (Expr.describe l) (Type.to_string ty))
  | Expr.List_append (l, x) -> (
      let (Any rl) = expr ~context s l in
      match Rexpr.ty rl with
      | Type.List ty -> Any (List_append (rl, check ty x))
      | ty ->
          Error.fail "%s: list_append to %s, which has type %s" context
            (Expr.describe l) (Type.to_string ty))
  | Expr.Func { name; ret; args; f } ->
      Any (Func { name; ret; args = check_args ~context s args; f })
  | Expr.Agg _ ->
      Error.fail
        "%s: %s is an aggregate; aggregates are only allowed in the aggregate \
         list of Q.group_by"
        context (Expr.describe e)
  | Expr.Win _ ->
      Error.fail
        "%s: %s is a window function; window functions are only allowed in the \
         list of Q.window"
        context (Expr.describe e)

(* [b] must have the type of [a], already resolved as [ra]. *)
and same_type : type a b c.
    context:string ->
    what:string ->
    Schema.t ->
    a Expr.t ->
    c Rexpr.t ->
    b Expr.t ->
    c Rexpr.t =
 fun ~context ~what s a ra b ->
  let (Any rb) = expr ~context s b in
  match Type.equal (Rexpr.ty rb) (Rexpr.ty ra) with
  | Some Equal -> rb
  | None ->
      Error.fail "%s: %s of %s, of type %s, with %s, of type %s" context what
        (Expr.describe a)
        (Type.to_string (Rexpr.ty ra))
        (Expr.describe b)
        (Type.to_string (Rexpr.ty rb))

and check : type a b.
    context:string -> Schema.t -> a Type.t -> b Expr.t -> a Rexpr.t =
 fun ~context s expected e ->
  let (Any r) = expr ~context s e in
  match Type.equal (Rexpr.ty r) expected with
  | Some Equal -> r
  | None -> mismatch ~context e (Rexpr.ty r) expected

and check_args : type f r.
    context:string -> Schema.t -> (f, r) Expr.args -> (f, r) Rexpr.args =
 fun ~context s -> function
  | Expr.Nil -> Rexpr.Nil
  | Expr.Arg (ty, x, rest) ->
      Rexpr.Arg (check ~context s ty x, check_args ~context s rest)

let rec agg : type a. context:string -> Schema.t -> a Expr.t -> Rexpr.any_agg =
 fun ~context s e ->
  match e with
  | Expr.As (_, e) -> agg ~context s e
  | Expr.Agg a -> (
      match a with
      | Expr.Count -> Any_agg Count
      | Expr.Sum x -> Any_agg (Sum (check ~context s Type.Int x))
      | Expr.Xor x -> Any_agg (Xor (check ~context s Type.Int x))
      | Expr.Sum_float x -> Any_agg (Sum_float (check ~context s Type.Float x))
      | Expr.Min x ->
          let (Any r) = expr ~context s x in
          Any_agg (Min r)
      | Expr.Max x ->
          let (Any r) = expr ~context s x in
          Any_agg (Max r)
      | Expr.First x ->
          let (Any r) = expr ~context s x in
          Any_agg (First r)
      | Expr.Last x ->
          let (Any r) = expr ~context s x in
          Any_agg (Last r)
      | Expr.List x ->
          let (Any r) = expr ~context s x in
          Any_agg (List r)
      | Expr.Udf { name; ret; inputs; f } ->
          let inputs =
            List.map
              (fun (Expr.Any x) -> (Expr.Any x, expr ~context s x))
              inputs
          in
          Any_agg (Udf { name; ret; inputs; f })
      | Expr.Udf_record { r_name; _ } ->
          Error.fail
            "%s: the multi-output aggregate %s is only allowed directly in the \
             aggregate list of Q.group_by (its outputs are named after its \
             declaration, without as_)"
            context r_name)
  | _ ->
      Error.fail
        "%s: %s is not an aggregate; the aggregate list of Q.group_by takes \
         Agg.count, Agg.sum, Agg.list, ..."
        context (Expr.describe e)

let record_uid = ref 0

let aggs : type a.
    context:string ->
    Schema.t ->
    a Expr.t ->
    [ `Single of Rexpr.any_agg
    | `Record of (string * Type.any * Rexpr.any_agg) list ] =
 fun ~context s e ->
  match e with
  | Expr.Agg (Expr.Udf_record ({ r_name; outputs; r_inputs; _ } as udf)) ->
      incr record_uid;
      let record =
        {
          Rexpr.uid = !record_uid;
          name = r_name;
          inputs =
            List.map
              (fun (Expr.Any x) -> (Expr.Any x, expr ~context s x))
              r_inputs;
          outputs = Array.of_list outputs;
          udf;
        }
      in
      `Record
        (List.mapi
           (fun index (name, Type.Any ty) ->
             ( name,
               Type.Any ty,
               Rexpr.Any_agg (Rexpr.Field { record; index; ty }) ))
           outputs)
  | e -> `Single (agg ~context s e)

let rec win : type a. context:string -> Schema.t -> a Expr.t -> Rexpr.any_win =
 fun ~context s e ->
  match e with
  | Expr.As (_, e) -> win ~context s e
  | Expr.Win w -> (
      match w with
      | Expr.Index -> Any_win Index
      | Expr.Is_first -> Any_win Is_first
      | Expr.Is_last -> Any_win Is_last
      | Expr.Has_peers -> Any_win Has_peers
      | Expr.Running_sum { exclusive; x } ->
          Any_win (Running_sum { exclusive; x = check ~context s Type.Int x })
      | Expr.Running_count { exclusive; cond } ->
          Any_win
            (Running_count { exclusive; cond = check ~context s Type.Bool cond })
      | Expr.Lag x ->
          let (Any r) = expr ~context s x in
          Any_win (Lag r)
      | Expr.Lead x ->
          let (Any r) = expr ~context s x in
          Any_win (Lead r))
  | _ ->
      Error.fail
        "%s: %s is not a window function; the list of Q.window takes \
         Win.index, Win.running_sum, Win.lag, ..."
        context (Expr.describe e)
