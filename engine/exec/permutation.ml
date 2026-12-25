module A = Bigarray.Array1
module B = Engine_buffer

(* ---- Order-preserving integer keys ----

   A key column becomes unsigned integers of [width] bits whose order is the column's
   order (nulls first, as 0): ints as [v - min (+ 1)], booleans as 0/1 (+ 1), strings as
   the rank of their code among the codes present, by string order. Floats and lists
   have no such key here and take the comparison sort. *)

type normalized = { values : B.int64s; width : int }

(* Bits of [x] read as unsigned. *)
let bit_width x =
  let rec go x n =
    if Int64.equal x 0L then n else go (Int64.shift_right_logical x 1) (n + 1)
  in
  go x 0

let normalize_ints n (x : B.int64s) (validity : B.uint8s option) =
  let out = B.create B.int64 n in
  let width =
    Engine_kernels.Active.normalize_i64 ~src:x ~valid:validity ~len:n ~dst:out
  in
  { values = out; width }

let normalize_bools n (x : B.uint8s) (validity : B.uint8s option) =
  let out = B.create B.int64 n in
  let nulls = if Option.is_none validity then 0 else 1 in
  for i = 0 to n - 1 do
    let valid =
      match validity with None -> true | Some v -> A.unsafe_get v i <> 0
    in
    A.unsafe_set out i
      (if valid then
         Int64.of_int ((if A.unsafe_get x i <> 0 then 1 else 0) + nulls)
       else 0L)
  done;
  { values = out; width = 1 + nulls }

(* Ranks of the codes present, in string order. Direct lookup is capped at 65,536 slots
   so low-cardinality columns sharing a huge DB dictionary (e.g. osm_type with 2 values
   against 150M DB strings) never allocate O(|Dict|) arrays per concurrent sort run.
   For larger dictionaries, an off-heap [int32s] open-addressed table avoids pinning
   millions of OCaml-heap hash buckets during Planet string sorts. *)
let normalize_strings n (codes : B.int32s) dict (validity : B.uint8s option) =
  let valid i =
    match validity with None -> true | Some v -> A.unsafe_get v i <> 0
  in
  let size = Dict.size dict in
  let direct = size <= min 65_536 ((4 * n) + 1024) in
  let nulls = if Option.is_none validity then 0 else 1 in
  if direct then begin
    let seen = Array.make size (-1) in
    let count = ref 0 in
    let last_c = ref (-1) in
    for i = 0 to n - 1 do
      if valid i then begin
        let c = Int32.to_int (A.unsafe_get codes i) in
        if c <> !last_c then begin
          last_c := c;
          if Array.unsafe_get seen c < 0 then begin
            Array.unsafe_set seen c 0;
            incr count
          end
        end
      end
    done;
    let sorted = Array.make !count 0 in
    let pos = ref 0 in
    for c = 0 to size - 1 do
      if Array.unsafe_get seen c >= 0 then begin
        Array.unsafe_set sorted !pos c;
        incr pos
      end
    done;
    Array.sort (fun a b -> Dict.compare dict a dict b) sorted;
    for r = 0 to !count - 1 do
      Array.unsafe_set seen (Array.unsafe_get sorted r) (r + nulls)
    done;
    let out = B.create B.int64 n in
    let mru_c = ref (-1) and mru_r = ref 0L in
    for i = 0 to n - 1 do
      A.unsafe_set out i
        (if valid i then
           let c = Int32.to_int (A.unsafe_get codes i) in
           if c = !mru_c then !mru_r
           else begin
             let r = Int64.of_int (Array.unsafe_get seen c) in
             mru_c := c;
             mru_r := r;
             r
           end
         else 0L)
    done;
    { values = out; width = bit_width (Int64.of_int (!count - 1 + nulls)) }
  end
  else begin
    let[@inline] hash_code c mask =
      let h = c lxor (c lsr 16) * 0x45d9f3b in
      h lxor (h lsr 16) land mask
    in
    let cap = ref 256 in
    let ht_keys = ref (B.create B.int32 !cap) in
    A.fill !ht_keys (-1l);
    let count = ref 0 in
    let grow () =
      let old_k = !ht_keys in
      let old_cap = !cap in
      let new_cap = 2 * old_cap in
      let new_k = B.create B.int32 new_cap in
      A.fill new_k (-1l);
      let mask = new_cap - 1 in
      for i = 0 to old_cap - 1 do
        let k = A.unsafe_get old_k i in
        if not (Int32.equal k (-1l)) then begin
          let rec put s =
            if Int32.equal (A.unsafe_get new_k s) (-1l) then
              A.unsafe_set new_k s k
            else put ((s + 1) land mask)
          in
          put (hash_code (Int32.to_int k) mask)
        end
      done;
      ignore (B.try_destroy old_k : bool);
      ht_keys := new_k;
      cap := new_cap
    in
    let ht_vals = ref (B.create B.int32 0) in
    Fun.protect
      ~finally:(fun () ->
        ignore (B.try_destroy !ht_keys : bool);
        ignore (B.try_destroy !ht_vals : bool))
      (fun () ->
        let last_c = ref (-1) in
        for i = 0 to n - 1 do
          if valid i then begin
            let c = Int32.to_int (A.unsafe_get codes i) in
            if c <> !last_c then begin
              last_c := c;
              if 2 * (!count + 1) > !cap then grow ();
              let ks = !ht_keys in
              let mask = !cap - 1 in
              let c32 = Int32.of_int c in
              let rec probe s =
                let k = A.unsafe_get ks s in
                if Int32.equal k c32 then ()
                else if Int32.equal k (-1l) then begin
                  A.unsafe_set ks s c32;
                  incr count
                end
                else probe ((s + 1) land mask)
              in
              probe (hash_code c mask)
            end
          end
        done;
        let ks = !ht_keys in
        let cur_cap = !cap in
        let mask = cur_cap - 1 in
        let sorted = Array.make !count 0 in
        let pos = ref 0 in
        for i = 0 to cur_cap - 1 do
          let k = A.unsafe_get ks i in
          if not (Int32.equal k (-1l)) then begin
            Array.unsafe_set sorted !pos (Int32.to_int k);
            incr pos
          end
        done;
        Array.sort (fun a b -> Dict.compare dict a dict b) sorted;
        let vs = B.create B.int32 cur_cap in
        ht_vals := vs;
        for r = 0 to !count - 1 do
          let c = Array.unsafe_get sorted r in
          let c32 = Int32.of_int c in
          let rec set s =
            if Int32.equal (A.unsafe_get ks s) c32 then
              A.unsafe_set vs s (Int32.of_int (r + nulls))
            else set ((s + 1) land mask)
          in
          set (hash_code c mask)
        done;
        let out = B.create B.int64 n in
        let mru_c = ref (-1) and mru_r = ref 0L in
        for i = 0 to n - 1 do
          A.unsafe_set out i
            (if valid i then
               let c = Int32.to_int (A.unsafe_get codes i) in
               if c = !mru_c then !mru_r
               else begin
                 let c32 = Int32.of_int c in
                 let rec find s =
                   if Int32.equal (A.unsafe_get ks s) c32 then
                     Int64.of_int (Int32.to_int (A.unsafe_get vs s))
                   else find ((s + 1) land mask)
                 in
                 let r = find (hash_code c mask) in
                 mru_c := c;
                 mru_r := r;
                 r
               end
             else 0L)
        done;
        { values = out; width = bit_width (Int64.of_int (!count - 1 + nulls)) })
  end

let normalize_ints32 n (x : B.int32s) (validity : B.uint8s option) =
  let out = B.create B.int64 n in
  let width =
    Engine_kernels.Active.normalize_i32 ~src:x ~valid:validity ~len:n ~dst:out
  in
  { values = out; width }

let normalize (type a) (c : a Column.t) : normalized option =
  let n = Column.length c and validity = Column.validity c in
  match Column.data c with
  | Column.Ints x -> Some (normalize_ints n x validity)
  | Column.Ints32 x -> Some (normalize_ints32 n x validity)
  | Column.Bools x -> Some (normalize_bools n x validity)
  | Column.Strings { codes; dict } ->
      Some (normalize_strings n codes dict validity)
  | Column.Floats _ | Column.Lists _ -> None

(* ---- Packing into 64-bit words ---- *)

(* Fields from the least significant key; a new word starts when one is full. Returns
   the words, least significant first. *)
let pack n (fields : normalized list) =
  let words = ref [] in
  let current = ref None and used = ref 0 in
  let close () =
    Option.iter (fun w -> words := (w, !used) :: !words) !current;
    current := None;
    used := 0
  in
  List.iter
    (fun f ->
      if f.width > 0 then begin
        if !used + f.width > 64 then close ();
        match !current with
        | None ->
            current := Some (B.sub f.values ~pos:0 ~len:n);
            used := f.width
        | Some w ->
            let shift = !used in
            for i = 0 to n - 1 do
              A.unsafe_set w i
                (Int64.logor (A.unsafe_get w i)
                   (Int64.shift_left (A.unsafe_get f.values i) shift))
            done;
            used := !used + f.width
      end)
    (List.rev fields);
  close ();
  List.rev !words

(* ---- Permutations ---- *)

let identity n = Array.init n Fun.id

(* Rows in order on these words (most significant first)? *)
let words_sorted n (words : (B.int64s * int) list) =
  let most = List.rev_map fst words in
  let rec ok i =
    if i >= n then true
    else
      let rec cmp = function
        | [] -> 0
        | (w : B.int64s) :: ws ->
            let c =
              Int64.unsigned_compare (A.unsafe_get w (i - 1)) (A.unsafe_get w i)
            in
            if c <> 0 then c else cmp ws
      in
      cmp most <= 0 && ok (i + 1)
  in
  ok 1

type order = Identity of int | I32 of Engine_buffer.int32s | Arr of int array

type radix_scratch = {
  mutable keys : B.int64s;
  mutable tk : B.int64s;
  mutable ti : B.int32s;
}

let radix_scratch_cap = 131_072

let radix_dls =
  Domain.DLS.new_key (fun () ->
      {
        keys = B.create B.int64 0;
        tk = B.create B.int64 0;
        ti = B.create B.int32 0;
      })

let acquire_radix_scratch n =
  if n > radix_scratch_cap then
    (B.create B.int64 n, B.create B.int64 n, B.create B.int32 n)
  else
    let sc = Domain.DLS.get radix_dls in
    if A.dim sc.keys < n then begin
      let cap = min radix_scratch_cap (max n (max 1024 (2 * A.dim sc.keys))) in
      sc.keys <- B.create B.int64 cap;
      sc.tk <- B.create B.int64 cap;
      sc.ti <- B.create B.int32 cap
    end;
    (sc.keys, sc.tk, sc.ti)

let radix_i32 n (words : (B.int64s * int) list) =
  let idx = B.create B.int32 n in
  let keys, tk, ti = acquire_radix_scratch n in
  for i = 0 to n - 1 do
    A.unsafe_set idx i (Int32.of_int i)
  done;
  List.iter
    (fun ((w : B.int64s), bits) ->
      for j = 0 to n - 1 do
        A.unsafe_set keys j (A.unsafe_get w (Int32.to_int (A.unsafe_get idx j)))
      done;
      Engine_kernels.Active.radix_sort keys idx tk ti ~len:n ~bits)
    words;
  idx

let comparison (columns : Column.any array) keys n =
  let cmp = Keys.compare_on columns columns keys in
  let sorted = ref true in
  for i = 1 to n - 1 do
    if !sorted && cmp (i - 1) i > 0 then sorted := false
  done;
  if !sorted then Identity n
  else begin
    let order = identity n in
    Array.stable_sort cmp order;
    Arr order
  end

let length (columns : Column.any array) =
  if Array.length columns = 0 then 0
  else
    let (Column.Any c) = columns.(0) in
    Column.length c

let max_radix_rows = Int32.to_int Int32.max_int

let sort_order (columns : Column.any array) keys =
  let n = length columns in
  let fields =
    List.map
      (fun k ->
        let (Column.Any c) = columns.(k) in
        normalize c)
      keys
  in
  if n <= 1 then Identity n
  else if n > max_radix_rows || List.exists Option.is_none fields then
    comparison columns keys n
  else
    let words = pack n (List.map Option.get fields) in
    if words_sorted n words then Identity n else I32 (radix_i32 n words)

let to_array = function
  | Identity n -> identity n
  | I32 idx ->
      let n = A.dim idx in
      Array.init n (fun j -> Int32.to_int (A.unsafe_get idx j))
  | Arr a -> a

let sort (columns : Column.any array) keys = to_array (sort_order columns keys)

let sort_by_comparison (columns : Column.any array) keys =
  to_array (comparison columns keys (length columns))
