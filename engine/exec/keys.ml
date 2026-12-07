module A = Bigarray.Array1

let equal_on (a : Column.any array) (b : Column.any array) positions =
  match positions with
  | [] -> fun _ _ -> true
  | [ k ] ->
      let (Column.Any x) = a.(k) in
      Column.equality x (Column.cast (Column.ty x) b.(k))
  | _ ->
      let eqs =
        List.map
          (fun k ->
            let (Column.Any x) = a.(k) in
            Column.equality x (Column.cast (Column.ty x) b.(k)))
          positions
      in
      fun i j -> List.for_all (fun eq -> eq i j) eqs

let compare_pairs (a : Column.any array) a_keys (b : Column.any array) b_keys =
  let cmps =
    List.map2
      (fun ka kb ->
        let (Column.Any x) = a.(ka) in
        Column.comparator x (Column.cast (Column.ty x) b.(kb)))
      a_keys b_keys
  in
  match cmps with
  | [] -> fun _ _ -> 0
  | [ c ] -> c
  | _ ->
      fun i j ->
        let rec go = function
          | [] -> 0
          | c :: cs ->
              let r = c i j in
              if r <> 0 then r else go cs
        in
        go cmps

let compare_on a b positions = compare_pairs a positions b positions

(* Starts of the runs of rows equal on [positions] among rows [0, n): a typed loop for one
   non-null int column, equality closures otherwise. *)
let run_starts (cols : Column.any array) positions n =
  let starts = Array.make (max n 1) 0 in
  let count = ref 0 in
  let add i =
    starts.(!count) <- i;
    incr count
  in
  if n > 0 then begin
    add 0;
    match positions with
    | [ k ] -> (
        let (Column.Any c) = cols.(k) in
        match (Column.data c, Column.validity c) with
        | Column.Ints x, None ->
            for i = 1 to n - 1 do
              if not (Int64.equal (A.unsafe_get x (i - 1)) (A.unsafe_get x i)) then add i
            done
        | Column.Ints32 x, None ->
            for i = 1 to n - 1 do
              if not (Int32.equal (A.unsafe_get x (i - 1)) (A.unsafe_get x i)) then add i
            done
        | _ ->
            let eq = Column.equality c c in
            for i = 1 to n - 1 do
              if not (eq (i - 1) i) then add i
            done)
    | _ ->
        let eq = equal_on cols cols positions in
        for i = 1 to n - 1 do
          if not (eq (i - 1) i) then add i
        done
  end;
  Array.sub starts 0 !count

let compact (b : Batch.t) =
  match b.selection with
  | None -> b
  | Some _ ->
      let rows = Array.init (Batch.rows b) (Batch.row b) in
      {
        Batch.length = Array.length rows;
        columns =
          Array.map
            (fun (Column.Any c) -> Column.Any (Column.gather_unchecked ~missing:false c rows))
            b.columns;
        selection = None;
      }
