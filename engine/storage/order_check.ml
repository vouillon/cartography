(* Keys of the rest columns, when they are all ints and the row has no null: hashed as
   ints rather than as values (see [int_rest]). *)
module Ints_tbl = Hashtbl.Make (struct
  type t = int array

  let equal (a : t) (b : t) =
    let n = Array.length a in
    n = Array.length b
    &&
    let rec go i =
      if i = n then true
      else if Array.unsafe_get a i = Array.unsafe_get b i then go (i + 1)
      else false
    in
    go 0
  let hash (a : t) = Array.fold_left (fun h x -> (h * 1_000_003) lxor x) 17 a land max_int
end)

let fail = Storage_error.fail

type key_check = {
  key : int list;
  prefix : int list;  (** Sort columns grouping the rows; the run is checked as a unit. *)
  rest : int list;  (** Key columns outside the prefix. *)
  seen : (Value.t list, int) Hashtbl.t;  (** Rest values in the current run -> row. *)
  ints : int Ints_tbl.t;  (** The same, for chunks whose rest columns are ints without nulls. *)
}

type t = {
  table : string;
  names : string array;
  sorted_by : int list;
  keys : key_check list;
  mutable previous : (Column.any array * int) option;
  mutable row : int;  (** Rows seen before the current chunk. *)
}

(* The longest prefix of the sort order made of key columns. *)
let key_prefix sorted_by key =
  let rec prefix = function s :: ss when List.mem s key -> s :: prefix ss | _ -> [] in
  prefix sorted_by

let checked_in_order ~sorted_by key =
  let prefix = key_prefix sorted_by key in
  List.for_all (fun k -> List.mem k prefix) key

let create ~table ~names ~sorted_by ~unique =
  let keys =
    List.map
      (fun key ->
        let prefix = key_prefix sorted_by key in
        {
          key;
          prefix;
          rest = List.filter (fun k -> not (List.mem k prefix)) key;
          seen = Hashtbl.create 16;
          ints = Ints_tbl.create 16;
        })
      unique
  in
  { table; names; sorted_by; keys; previous = None; row = 0 }

let names t ks = String.concat ", " (List.map (fun k -> t.names.(k)) ks)

let show t (cols : Column.any array) ks i =
  "("
  ^ String.concat ", "
      (List.map
         (fun k ->
           let (Column.Any c) = cols.(k) in
           t.names.(k) ^ "=" ^ Value.to_string (Column.value c i))
         ks)
  ^ ")"

let values (cols : Column.any array) ks i =
  List.map
    (fun k ->
      let (Column.Any c) = cols.(k) in
      Column.value c i)
    ks

let duplicate t kc cols i other row =
  if kc.key = [] then
    fail "table %s has at most one row (unique on the empty key), but has a row %d" t.table row;
  fail "table %s is declared unique on (%s), but rows %d and %d are both %s" t.table
    (names t kc.key) other row (show t cols kc.key i)

(* Typed comparisons between rows of two chunks, built once per chunk. *)
let comparator positions (a : Column.any array) (b : Column.any array) =
  let cmps =
    List.map
      (fun k ->
        let (Column.Any x) = a.(k) in
        Column.comparator x (Column.cast (Column.ty x) b.(k)))
      positions
  in
  fun i j ->
    let rec go = function
      | [] -> 0
      | c :: cs ->
          let r = c i j in
          if r <> 0 then r else go cs
    in
    go cmps

module Ints = Ints_tbl

(* For rest columns that are all ints: the key of a row as ints, or [None] if one is
   null (rows with nulls use the value table: a row with a null can only be equal to
   another with a null in the same column). *)
let int_rest (cols : Column.any array) rest =
  let columns =
    List.map
      (fun k ->
        match cols.(k) with
        | Column.Any c -> (
            match Column.data c with
            | Column.Ints x -> Some (`I64 x, Column.validity c)
            | Column.Ints32 x -> Some (`I32 x, Column.validity c)
            | _ -> None))
      rest
  in
  if List.for_all Option.is_some columns then
    let xs = Array.of_list (List.map Option.get columns) in
    Some
      (fun i ->
        if
          Array.exists
            (fun (_, v) -> match v with Some v -> Bigarray.Array1.get v i = 0 | None -> false)
            xs
        then None
        else
          Some
            (Array.map
               (fun (b, _) ->
                 match b with
                 | `I64 x -> Int64.to_int (Bigarray.Array1.get x i)
                 | `I32 x -> Int32.to_int (Bigarray.Array1.get x i))
               xs))
  else None

type int_col = I64 of Engine_buffer.int64s | I32 of Engine_buffer.int32s

let non_null_ints (cols : Column.any array) k =
  let (Column.Any c) = cols.(k) in
  match (Column.data c, Column.validity c) with
  | Column.Ints x, None -> Some (I64 x)
  | Column.Ints32 x, None -> Some (I32 x)
  | _ -> None

let add t (cols : Column.any array) =
  let n =
    if Array.length cols = 0 then 0
    else
      let (Column.Any c) = cols.(0) in
      Column.length c
  in
  if n > 0 then begin
    let check_boundary is_unique =
      match t.previous with
      | None -> ()
      | Some (pc, pi) ->
          let c = comparator t.sorted_by pc cols pi 0 in
          if c > 0 then
            fail "table %s is declared sorted by (%s), but row %d %s comes after row %d %s"
              t.table (names t t.sorted_by) t.row (show t cols t.sorted_by 0) (t.row - 1)
              (show t pc t.sorted_by pi);
          if is_unique && c = 0 then duplicate t (List.hd t.keys) cols 0 (t.row - 1) t.row
    in
    let fail_order i =
      fail "table %s is declared sorted by (%s), but row %d %s comes after row %d %s"
        t.table (names t t.sorted_by) (t.row + i) (show t cols t.sorted_by i)
        (t.row + i - 1) (show t cols t.sorted_by (i - 1))
    in
    let fast_handled =
      match (t.sorted_by, t.keys) with
      | [ k0 ], ([] | [ { key = [ _ ]; rest = []; _ } ])
        when t.keys = [] || (List.hd t.keys).key = [ k0 ] -> (
          match non_null_ints cols k0 with
          | None -> false
          | Some col0 ->
              let is_unique = t.keys <> [] in
              check_boundary is_unique;
              (match col0 with
              | I64 x ->
                  let prev = ref (Bigarray.Array1.unsafe_get x 0) in
                  if is_unique then begin
                    let kc = List.hd t.keys in
                    for i = 1 to n - 1 do
                      let cur = Bigarray.Array1.unsafe_get x i in
                      let c = Int64.compare !prev cur in
                      if c > 0 then fail_order i
                      else if c = 0 then duplicate t kc cols i (t.row + i - 1) (t.row + i);
                      prev := cur
                    done
                  end
                  else
                    for i = 1 to n - 1 do
                      let cur = Bigarray.Array1.unsafe_get x i in
                      if Int64.compare !prev cur > 0 then fail_order i;
                      prev := cur
                    done
              | I32 x ->
                  let prev = ref (Bigarray.Array1.unsafe_get x 0) in
                  if is_unique then begin
                    let kc = List.hd t.keys in
                    for i = 1 to n - 1 do
                      let cur = Bigarray.Array1.unsafe_get x i in
                      let c = Int32.compare !prev cur in
                      if c > 0 then fail_order i
                      else if c = 0 then duplicate t kc cols i (t.row + i - 1) (t.row + i);
                      prev := cur
                    done
                  end
                  else
                    for i = 1 to n - 1 do
                      let cur = Bigarray.Array1.unsafe_get x i in
                      if Int32.compare !prev cur > 0 then fail_order i;
                      prev := cur
                    done);
              true)
      | [ k0; k1 ], ([] | [ { key = [ _; _ ]; rest = []; _ } ])
        when t.keys = [] || (List.hd t.keys).key = [ k0; k1 ] -> (
          match (non_null_ints cols k0, non_null_ints cols k1) with
          | Some (I64 x0), Some (I64 x1) ->
              let is_unique = t.keys <> [] in
              check_boundary is_unique;
              let p0 = ref (Bigarray.Array1.unsafe_get x0 0)
              and p1 = ref (Bigarray.Array1.unsafe_get x1 0) in
              if is_unique then begin
                let kc = List.hd t.keys in
                for i = 1 to n - 1 do
                  let c0 = Bigarray.Array1.unsafe_get x0 i
                  and c1 = Bigarray.Array1.unsafe_get x1 i in
                  let cmp0 = Int64.compare !p0 c0 in
                  let c = if cmp0 <> 0 then cmp0 else Int64.compare !p1 c1 in
                  if c > 0 then fail_order i
                  else if c = 0 then duplicate t kc cols i (t.row + i - 1) (t.row + i);
                  p0 := c0;
                  p1 := c1
                done
              end
              else
                for i = 1 to n - 1 do
                  let c0 = Bigarray.Array1.unsafe_get x0 i
                  and c1 = Bigarray.Array1.unsafe_get x1 i in
                  let cmp0 = Int64.compare !p0 c0 in
                  if cmp0 > 0 || (cmp0 = 0 && Int64.compare !p1 c1 > 0) then fail_order i;
                  p0 := c0;
                  p1 := c1
                done;
              true
          | Some (I64 x0), Some (I32 x1) ->
              let is_unique = t.keys <> [] in
              check_boundary is_unique;
              let p0 = ref (Bigarray.Array1.unsafe_get x0 0)
              and p1 = ref (Bigarray.Array1.unsafe_get x1 0) in
              if is_unique then begin
                let kc = List.hd t.keys in
                for i = 1 to n - 1 do
                  let c0 = Bigarray.Array1.unsafe_get x0 i
                  and c1 = Bigarray.Array1.unsafe_get x1 i in
                  let cmp0 = Int64.compare !p0 c0 in
                  let c = if cmp0 <> 0 then cmp0 else Int32.compare !p1 c1 in
                  if c > 0 then fail_order i
                  else if c = 0 then duplicate t kc cols i (t.row + i - 1) (t.row + i);
                  p0 := c0;
                  p1 := c1
                done
              end
              else
                for i = 1 to n - 1 do
                  let c0 = Bigarray.Array1.unsafe_get x0 i
                  and c1 = Bigarray.Array1.unsafe_get x1 i in
                  let cmp0 = Int64.compare !p0 c0 in
                  if cmp0 > 0 || (cmp0 = 0 && Int32.compare !p1 c1 > 0) then fail_order i;
                  p0 := c0;
                  p1 := c1
                done;
              true
          | Some (I32 x0), Some (I32 x1) ->
              let is_unique = t.keys <> [] in
              check_boundary is_unique;
              let p0 = ref (Bigarray.Array1.unsafe_get x0 0)
              and p1 = ref (Bigarray.Array1.unsafe_get x1 0) in
              if is_unique then begin
                let kc = List.hd t.keys in
                for i = 1 to n - 1 do
                  let c0 = Bigarray.Array1.unsafe_get x0 i
                  and c1 = Bigarray.Array1.unsafe_get x1 i in
                  let cmp0 = Int32.compare !p0 c0 in
                  let c = if cmp0 <> 0 then cmp0 else Int32.compare !p1 c1 in
                  if c > 0 then fail_order i
                  else if c = 0 then duplicate t kc cols i (t.row + i - 1) (t.row + i);
                  p0 := c0;
                  p1 := c1
                done
              end
              else
                for i = 1 to n - 1 do
                  let c0 = Bigarray.Array1.unsafe_get x0 i
                  and c1 = Bigarray.Array1.unsafe_get x1 i in
                  let cmp0 = Int32.compare !p0 c0 in
                  if cmp0 > 0 || (cmp0 = 0 && Int32.compare !p1 c1 > 0) then fail_order i;
                  p0 := c0;
                  p1 := c1
                done;
              true
          | _ -> false)
      | [], [] -> true
      | _ -> false
    in
    if not fast_handled then begin
      (* Comparisons with the previous row: within the chunk, or the last of the previous
         chunk for the first row. *)
      let within_sorted = comparator t.sorted_by cols cols in
      let across_sorted =
        match t.previous with Some (pc, _) -> comparator t.sorted_by pc cols | None -> fun _ _ -> 0
      in
      let prefixes =
        List.map
          (fun kc ->
            ( comparator kc.prefix cols cols,
              (match t.previous with
              | Some (pc, _) -> comparator kc.prefix pc cols
              | None -> fun _ _ -> 0),
              if kc.rest = [] then None else int_rest cols kc.rest ))
          t.keys
      in
      let check_rest i row =
        List.iter2
          (fun kc (_, _, ints) ->
            if kc.rest <> [] then
              match Option.bind ints (fun key -> key i) with
              | Some v -> (
                  match Ints.find_opt kc.ints v with
                  | Some other -> duplicate t kc cols i other row
                  | None -> Ints.add kc.ints v row)
              | None -> (
                  let v = values cols kc.rest i in
                  match Hashtbl.find_opt kc.seen v with
                  | Some other -> duplicate t kc cols i other row
                  | None -> Hashtbl.add kc.seen v row))
          t.keys prefixes
      in
      (* Row 0 vs previous chunk *)
      (match t.previous with
      | None -> ()
      | Some (pc, pi) ->
          let c = across_sorted pi 0 in
          if t.sorted_by <> [] && c > 0 then
            fail "table %s is declared sorted by (%s), but row %d %s comes after row %d %s"
              t.table (names t t.sorted_by) t.row (show t cols t.sorted_by 0) (t.row - 1)
              (show t pc t.sorted_by pi);
          List.iter2
            (fun kc (_, across, _) ->
              let same = across pi 0 = 0 in
              if not same then begin
                if kc.rest <> [] then begin
                  Hashtbl.reset kc.seen;
                  Ints.reset kc.ints
                end
              end
              else if kc.rest = [] then duplicate t kc cols 0 (t.row - 1) t.row)
            t.keys prefixes);
      check_rest 0 t.row;
      (* Rows 1 .. n - 1 within the chunk *)
      for i = 1 to n - 1 do
        let row = t.row + i in
        let c = within_sorted (i - 1) i in
        if t.sorted_by <> [] && c > 0 then
          fail "table %s is declared sorted by (%s), but row %d %s comes after row %d %s"
            t.table (names t t.sorted_by) row (show t cols t.sorted_by i) (row - 1)
            (show t cols t.sorted_by (i - 1));
        List.iter2
          (fun kc (within, _, _) ->
            let same = within (i - 1) i = 0 in
            if not same then begin
              if kc.rest <> [] then begin
                Hashtbl.reset kc.seen;
                Ints.reset kc.ints
              end
            end
            else if kc.rest = [] then duplicate t kc cols i (row - 1) row)
          t.keys prefixes;
        check_rest i row
      done
    end;
    t.previous <- Some (cols, n - 1);
    t.row <- t.row + n
  end
