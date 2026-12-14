type entry = {
  id : int;
  name : string;
  ty : Type.any;
  origin : Expr.table_id option;
  alias : string option;
}

type t = entry array

let next_id = ref 0

let fresh_id () =
  incr next_id;
  !next_id

let of_table table =
  Array.map
    (fun (name, ty) ->
      {
        id = fresh_id ();
        name;
        ty;
        origin = Some (Table.id table);
        alias = None;
      })
    (Table.schema table)

let display e =
  match (e.alias, e.origin) with
  | Some a, _ -> a ^ "." ^ e.name
  | None, Some o -> o.table ^ "." ^ e.name
  | None, None -> e.name

let describe s =
  if Array.length s = 0 then "(no columns)"
  else
    String.concat ", "
      (Array.to_list
         (Array.map
            (fun e ->
              let (Type.Any ty) = e.ty in
              display e ^ " : " ^ Type.to_string ty)
            s))

let rec strip : type a. a Expr.t -> Expr.any = function
  | Expr.As (_, e) -> strip e
  | e -> Expr.Any e

let is_ref e =
  match strip e with
  | Expr.Any (Expr.Column _ | Expr.Name _) -> true
  | _ -> false

let resolve ~context s e =
  let n = Array.length s in
  let fast_find pred =
    let found = ref (-1) in
    let i = ref 0 in
    while !i < n do
      if pred (Array.unsafe_get s !i) then
        if !found < 0 then found := !i
        else begin
          found := -2;
          i := n
        end;
      incr i
    done;
    !found
  in
  let fast_idx =
    match strip e with
    | Expr.Any (Expr.Column c) ->
        let tid = c.table.id and cname = c.name in
        fast_find (fun en ->
            (match en.origin with Some o -> o.id = tid | None -> false)
            && (en.name == cname || String.equal en.name cname))
    | Expr.Any (Expr.Name (name, _)) -> (
        match String.index_opt name '.' with
        | None ->
            fast_find (fun en -> en.name == name || String.equal en.name name)
        | Some i ->
            let q = String.sub name 0 i
            and c = String.sub name (i + 1) (String.length name - i - 1) in
            fast_find (fun en ->
                String.equal en.name c
                &&
                match (en.alias, en.origin) with
                | Some a, _ -> String.equal a q
                | None, Some o -> String.equal o.table q
                | None, None -> false))
    | Expr.Any _ -> -3
  in
  if fast_idx >= 0 then fast_idx
  else
    let candidates p = List.filter (fun i -> p s.(i)) (List.init n Fun.id) in
    let what, matches =
      match strip e with
      | Expr.Any (Expr.Column c) ->
          ( Expr.describe (Expr.Column c),
            candidates (fun en ->
                String.equal en.name c.name
                &&
                match en.origin with
                | Some o -> o.id = c.table.id
                | None -> false) )
      | Expr.Any (Expr.Name (n, _)) ->
          ( Printf.sprintf "col %S" n,
            match String.index_opt n '.' with
            | None -> candidates (fun en -> String.equal en.name n)
            | Some i ->
                let q = String.sub n 0 i
                and c = String.sub n (i + 1) (String.length n - i - 1) in
                candidates (fun en ->
                    String.equal en.name c
                    &&
                    match (en.alias, en.origin) with
                    | Some a, _ -> String.equal a q
                    | None, Some o -> String.equal o.table q
                    | None, None -> false) )
      | Expr.Any e ->
          Error.fail
            "%s: %s is not a column reference (a table column or col \"name\")"
            context (Expr.describe e)
    in
    let matches =
      match matches with
      | [] | [ _ ] -> matches
      | _ -> (
          match List.filter (fun i -> Option.is_none s.(i).alias) matches with
          | [] -> matches
          | unaliased -> unaliased)
    in
    match matches with
    | [ i ] -> i
    | [] ->
        let hint =
          match strip e with
          | Expr.Any (Expr.Column c)
            when Array.exists
                   (fun en ->
                     String.equal en.name c.name && Option.is_none en.origin)
                   s ->
              Printf.sprintf
                " (a computed or renamed column %s exists: refer to it as col \
                 %S)"
                c.name c.name
          | _ -> ""
        in
        Error.fail "%s: unknown column %s%s. Available columns: %s" context what
          hint (describe s)
    | l ->
        Error.fail
          "%s: ambiguous column %s, it may be any of %s. Use Q.alias on one \
           input and col \"alias.name\"."
          context what
          (String.concat ", " (List.map (fun i -> display s.(i)) l))

let ids s = Array.to_list (Array.map (fun e -> e.id) s)

let position_of_id s id =
  let rec go i =
    if i >= Array.length s then invalid_arg "Schema.position_of_id"
    else if s.(i).id = id then i
    else go (i + 1)
  in
  go 0
