let fail = Storage_error.fail

type key_check = {
  key : int list;
  prefix : int list;  (** Sort columns grouping the rows; the run is checked as a unit. *)
  rest : int list;  (** Key columns outside the prefix. *)
  seen : (Value.t list, int) Hashtbl.t;  (** Rest values in the current run -> row. *)
}

type t = {
  table : string;
  names : string array;
  sorted_by : int list;
  keys : key_check list;
  mutable previous : (Column.any array * int) option;
  mutable row : int;  (** Rows seen before the current chunk. *)
}

let create ~table ~names ~sorted_by ~unique =
  let keys =
    List.map
      (fun key ->
        let rec prefix = function
          | s :: ss when List.mem s key -> s :: prefix ss
          | _ -> []
        in
        let prefix = prefix sorted_by in
        {
          key;
          prefix;
          rest = List.filter (fun k -> not (List.mem k prefix)) key;
          seen = Hashtbl.create 16;
        })
      unique
  in
  { table; names; sorted_by; keys; previous = None; row = 0 }

let compare_on positions (a : Column.any array) i (b : Column.any array) j =
  let rec go = function
    | [] -> 0
    | k :: ks ->
        let (Column.Any x) = a.(k) in
        let c = Column.compare_at x i (Column.cast (Column.ty x) b.(k)) j in
        if c <> 0 then c else go ks
  in
  go positions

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
  fail "table %s is declared unique on (%s), but rows %d and %d are both %s" t.table
    (names t kc.key) other row (show t cols kc.key i)

let add t (cols : Column.any array) =
  let n =
    if Array.length cols = 0 then 0
    else
      let (Column.Any c) = cols.(0) in
      Column.length c
  in
  for i = 0 to n - 1 do
    let row = t.row + i in
    (match t.previous with
    | None -> ()
    | Some (pc, pi) ->
        if t.sorted_by <> [] && compare_on t.sorted_by pc pi cols i > 0 then
          fail "table %s is declared sorted by (%s), but row %d %s comes after row %d %s"
            t.table (names t t.sorted_by) row (show t cols t.sorted_by i) (row - 1)
            (show t pc t.sorted_by pi);
        List.iter
          (fun kc ->
            if compare_on kc.prefix pc pi cols i <> 0 then
              begin if kc.rest <> [] then Hashtbl.reset kc.seen
              end
            else if kc.rest = [] then duplicate t kc cols i (row - 1) row)
          t.keys);
    List.iter
      (fun kc ->
        if kc.rest <> [] then
          let v = values cols kc.rest i in
          match Hashtbl.find_opt kc.seen v with
          | Some other -> duplicate t kc cols i other row
          | None -> Hashtbl.add kc.seen v row)
      t.keys;
    t.previous <- Some (cols, i)
  done;
  t.row <- t.row + n
