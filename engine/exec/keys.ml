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
let run_starts_into (cols : Column.any array) positions n (starts : int array) =
  if n <= 0 then 0
  else
    match positions with
    | [ k ] -> (
        let (Column.Any c) = cols.(k) in
        match (Column.data c, Column.validity c) with
        | Column.Ints x, None ->
            Engine_kernels.Active.run_starts_i64 ~src:x ~len:n ~out:starts
        | Column.Ints32 x, None ->
            Engine_kernels.Active.run_starts_i32 ~src:x ~len:n ~out:starts
        | _ ->
            Array.unsafe_set starts 0 0;
            let count = ref 1 in
            let eq = Column.equality c c in
            for i = 1 to n - 1 do
              if not (eq (i - 1) i) then begin
                Array.unsafe_set starts !count i;
                incr count
              end
            done;
            !count)
    | _ ->
        Array.unsafe_set starts 0 0;
        let count = ref 1 in
        let eq = equal_on cols cols positions in
        for i = 1 to n - 1 do
          if not (eq (i - 1) i) then begin
            Array.unsafe_set starts !count i;
            incr count
          end
        done;
        !count

let run_starts (cols : Column.any array) positions n =
  if n <= 0 then [||]
  else
    let starts = Array.make n 0 in
    let count = run_starts_into cols positions n starts in
    if count = n then starts else Array.sub starts 0 count

let last_run_start (cols : Column.any array) positions n =
  if n <= 1 then 0
  else
    match positions with
    | [ k ] -> (
        let (Column.Any c) = cols.(k) in
        match (Column.data c, Column.validity c) with
        | Column.Ints x, None ->
            let last = A.unsafe_get x (n - 1) in
            let i = ref (n - 1) in
            while !i > 0 && Int64.equal (A.unsafe_get x (!i - 1)) last do
              decr i
            done;
            !i
        | Column.Ints32 x, None ->
            let last = A.unsafe_get x (n - 1) in
            let i = ref (n - 1) in
            while !i > 0 && Int32.equal (A.unsafe_get x (!i - 1)) last do
              decr i
            done;
            !i
        | _ ->
            let eq = Column.equality c c in
            let i = ref (n - 1) in
            while !i > 0 && eq (!i - 1) (n - 1) do
              decr i
            done;
            !i)
    | _ ->
        let eq = equal_on cols cols positions in
        let i = ref (n - 1) in
        while !i > 0 && eq (!i - 1) (n - 1) do
          decr i
        done;
        !i

let compact_buf_key : int array ref Domain.DLS.key =
  Domain.DLS.new_key (fun () -> ref [||])

let compact (b : Batch.t) =
  match b.selection with
  | None -> b
  | Some sel ->
      let n = A.dim sel in
      let buf_r = Domain.DLS.get compact_buf_key in
      let rows =
        if Array.length !buf_r < n then begin
          let a = Array.make n 0 in
          buf_r := a;
          a
        end
        else !buf_r
      in
      for i = 0 to n - 1 do
        Array.unsafe_set rows i (Int32.to_int (A.unsafe_get sel i))
      done;
      {
        Batch.length = n;
        columns =
          Array.map
            (fun (Column.Any c) ->
              Column.Any (Column.gather_unchecked ~missing:false ~len:n c rows))
            b.columns;
        selection = None;
      }
