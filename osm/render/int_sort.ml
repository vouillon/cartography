(* Specialized in-place integer sorts: insertion sort for n <= 24,
   median-of-three introsort (Hoare partition + heapsort fallback) above.
   Avoids Stdlib.Array.sort's heapsort overhead and indirect comparator calls. *)

let insertion_threshold = 24

let max_depth n =
  let d = ref 0 and m = ref n in
  while !m > 1 do
    m := !m lsr 1;
    incr d
  done;
  2 * !d

(* ---- Direct int array sort ---- *)

let insertion_sort_range (a : int array) lo hi =
  for i = lo + 1 to hi - 1 do
    let v = Array.unsafe_get a i in
    let j = ref (i - 1) in
    while !j >= lo && Array.unsafe_get a !j > v do
      Array.unsafe_set a (!j + 1) (Array.unsafe_get a !j);
      decr j
    done;
    Array.unsafe_set a (!j + 1) v
  done

let sift_down_range (a : int array) lo len start =
  let root = ref start in
  let v = Array.unsafe_get a (lo + start) in
  let continue = ref true in
  while !continue do
    let child = (2 * !root) + 1 in
    if child >= len then continue := false
    else begin
      let c = ref child in
      let cv = ref (Array.unsafe_get a (lo + child)) in
      if child + 1 < len then begin
        let rv = Array.unsafe_get a (lo + child + 1) in
        if rv > !cv then begin
          c := child + 1;
          cv := rv
        end
      end;
      if !cv > v then begin
        Array.unsafe_set a (lo + !root) !cv;
        root := !c
      end
      else continue := false
    end
  done;
  Array.unsafe_set a (lo + !root) v

let heapsort_range (a : int array) lo len =
  for i = (len lsr 1) - 1 downto 0 do
    sift_down_range a lo len i
  done;
  for last = len - 1 downto 1 do
    let top = Array.unsafe_get a lo in
    Array.unsafe_set a lo (Array.unsafe_get a (lo + last));
    Array.unsafe_set a (lo + last) top;
    sift_down_range a lo last 0
  done

let rec introsort_range (a : int array) lo hi depth =
  let n = hi - lo in
  if n <= insertion_threshold then insertion_sort_range a lo hi
  else if depth = 0 then heapsort_range a lo n
  else begin
    let mid = lo + (n lsr 1) in
    let last = hi - 1 in
    let v_lo = Array.unsafe_get a lo
    and v_mid = Array.unsafe_get a mid
    and v_hi = Array.unsafe_get a last in
    let pivot =
      if v_lo < v_mid then
        if v_mid < v_hi then v_mid else if v_lo < v_hi then v_hi else v_lo
      else if v_lo < v_hi then v_lo
      else if v_mid < v_hi then v_hi
      else v_mid
    in
    let i = ref (lo - 1) and j = ref hi in
    let continue = ref true in
    while !continue do
      incr i;
      while Array.unsafe_get a !i < pivot do
        incr i
      done;
      decr j;
      while Array.unsafe_get a !j > pivot do
        decr j
      done;
      if !i >= !j then continue := false
      else begin
        let tmp = Array.unsafe_get a !i in
        Array.unsafe_set a !i (Array.unsafe_get a !j);
        Array.unsafe_set a !j tmp
      end
    done;
    let split = !j + 1 in
    if split - lo < hi - split then begin
      introsort_range a lo split (depth - 1);
      introsort_range a split hi (depth - 1)
    end
    else begin
      introsort_range a split hi (depth - 1);
      introsort_range a lo split (depth - 1)
    end
  end

let sort_range (a : int array) lo hi =
  let len = Array.length a in
  if lo < 0 || hi < lo || hi > len then invalid_arg "Int_sort.sort_range";
  let n = hi - lo in
  if n > 1 then
    if n <= insertion_threshold then insertion_sort_range a lo hi
    else introsort_range a lo hi (max_depth n)

let sort (a : int array) = sort_range a 0 (Array.length a)

(* ---- Indirect index sort by single int key array ---- *)

let insertion_sort_by_key (order : int array) (keys : int array) lo hi =
  for i = lo + 1 to hi - 1 do
    let idx = Array.unsafe_get order i in
    let kv = Array.unsafe_get keys idx in
    let j = ref (i - 1) in
    while !j >= lo && Array.unsafe_get keys (Array.unsafe_get order !j) > kv do
      Array.unsafe_set order (!j + 1) (Array.unsafe_get order !j);
      decr j
    done;
    Array.unsafe_set order (!j + 1) idx
  done

let sift_down_by_key (order : int array) (keys : int array) lo len start =
  let root = ref start in
  let idx = Array.unsafe_get order (lo + start) in
  let kv = Array.unsafe_get keys idx in
  let continue = ref true in
  while !continue do
    let child = (2 * !root) + 1 in
    if child >= len then continue := false
    else begin
      let c = ref child in
      let cidx = ref (Array.unsafe_get order (lo + child)) in
      let cv = ref (Array.unsafe_get keys !cidx) in
      if child + 1 < len then begin
        let ridx = Array.unsafe_get order (lo + child + 1) in
        let rv = Array.unsafe_get keys ridx in
        if rv > !cv then begin
          c := child + 1;
          cidx := ridx;
          cv := rv
        end
      end;
      if !cv > kv then begin
        Array.unsafe_set order (lo + !root) !cidx;
        root := !c
      end
      else continue := false
    end
  done;
  Array.unsafe_set order (lo + !root) idx

let heapsort_by_key (order : int array) (keys : int array) lo len =
  for i = (len lsr 1) - 1 downto 0 do
    sift_down_by_key order keys lo len i
  done;
  for last = len - 1 downto 1 do
    let top = Array.unsafe_get order lo in
    Array.unsafe_set order lo (Array.unsafe_get order (lo + last));
    Array.unsafe_set order (lo + last) top;
    sift_down_by_key order keys lo last 0
  done

let rec introsort_by_key (order : int array) (keys : int array) lo hi depth =
  let n = hi - lo in
  if n <= insertion_threshold then insertion_sort_by_key order keys lo hi
  else if depth = 0 then heapsort_by_key order keys lo n
  else begin
    let mid = lo + (n lsr 1) in
    let last = hi - 1 in
    let v_lo = Array.unsafe_get keys (Array.unsafe_get order lo)
    and v_mid = Array.unsafe_get keys (Array.unsafe_get order mid)
    and v_hi = Array.unsafe_get keys (Array.unsafe_get order last) in
    let pivot =
      if v_lo < v_mid then
        if v_mid < v_hi then v_mid else if v_lo < v_hi then v_hi else v_lo
      else if v_lo < v_hi then v_lo
      else if v_mid < v_hi then v_hi
      else v_mid
    in
    let i = ref (lo - 1) and j = ref hi in
    let continue = ref true in
    while !continue do
      incr i;
      while Array.unsafe_get keys (Array.unsafe_get order !i) < pivot do
        incr i
      done;
      decr j;
      while Array.unsafe_get keys (Array.unsafe_get order !j) > pivot do
        decr j
      done;
      if !i >= !j then continue := false
      else begin
        let tmp = Array.unsafe_get order !i in
        Array.unsafe_set order !i (Array.unsafe_get order !j);
        Array.unsafe_set order !j tmp
      end
    done;
    let split = !j + 1 in
    if split - lo < hi - split then begin
      introsort_by_key order keys lo split (depth - 1);
      introsort_by_key order keys split hi (depth - 1)
    end
    else begin
      introsort_by_key order keys split hi (depth - 1);
      introsort_by_key order keys lo split (depth - 1)
    end
  end

let sort_by_key (order : int array) (keys : int array) n =
  if n < 0 || n > Array.length order then invalid_arg "Int_sort.sort_by_key";
  if n > 1 then
    if n <= insertion_threshold then insertion_sort_by_key order keys 0 n
    else introsort_by_key order keys 0 n (max_depth n)

(* ---- Indirect index sort by two int key arrays (k1, k2) ---- *)

let[@inline always] lt2 k1 k2 a b =
  let a1 = Array.unsafe_get k1 a and b1 = Array.unsafe_get k1 b in
  a1 < b1 || (a1 = b1 && Array.unsafe_get k2 a < Array.unsafe_get k2 b)

let insertion_sort_by_key2 (order : int array) (k1 : int array) (k2 : int array)
    lo hi =
  for i = lo + 1 to hi - 1 do
    let idx = Array.unsafe_get order i in
    let v1 = Array.unsafe_get k1 idx and v2 = Array.unsafe_get k2 idx in
    let j = ref (i - 1) in
    while
      !j >= lo
      &&
      let oj = Array.unsafe_get order !j in
      let o1 = Array.unsafe_get k1 oj in
      o1 > v1 || (o1 = v1 && Array.unsafe_get k2 oj > v2)
    do
      Array.unsafe_set order (!j + 1) (Array.unsafe_get order !j);
      decr j
    done;
    Array.unsafe_set order (!j + 1) idx
  done

let sift_down_by_key2 (order : int array) (k1 : int array) (k2 : int array) lo
    len start =
  let root = ref start in
  let idx = Array.unsafe_get order (lo + start) in
  let continue = ref true in
  while !continue do
    let child = (2 * !root) + 1 in
    if child >= len then continue := false
    else begin
      let c = ref child in
      let cidx = ref (Array.unsafe_get order (lo + child)) in
      if child + 1 < len then begin
        let ridx = Array.unsafe_get order (lo + child + 1) in
        if lt2 k1 k2 !cidx ridx then begin
          c := child + 1;
          cidx := ridx
        end
      end;
      if lt2 k1 k2 idx !cidx then begin
        Array.unsafe_set order (lo + !root) !cidx;
        root := !c
      end
      else continue := false
    end
  done;
  Array.unsafe_set order (lo + !root) idx

let heapsort_by_key2 (order : int array) (k1 : int array) (k2 : int array) lo
    len =
  for i = (len lsr 1) - 1 downto 0 do
    sift_down_by_key2 order k1 k2 lo len i
  done;
  for last = len - 1 downto 1 do
    let top = Array.unsafe_get order lo in
    Array.unsafe_set order lo (Array.unsafe_get order (lo + last));
    Array.unsafe_set order (lo + last) top;
    sift_down_by_key2 order k1 k2 lo last 0
  done

let rec introsort_by_key2 (order : int array) (k1 : int array) (k2 : int array)
    lo hi depth =
  let n = hi - lo in
  if n <= insertion_threshold then insertion_sort_by_key2 order k1 k2 lo hi
  else if depth = 0 then heapsort_by_key2 order k1 k2 lo n
  else begin
    let mid = lo + (n lsr 1) in
    let last = hi - 1 in
    let i_lo = Array.unsafe_get order lo
    and i_mid = Array.unsafe_get order mid
    and i_hi = Array.unsafe_get order last in
    let pidx =
      if lt2 k1 k2 i_lo i_mid then
        if lt2 k1 k2 i_mid i_hi then i_mid
        else if lt2 k1 k2 i_lo i_hi then i_hi
        else i_lo
      else if lt2 k1 k2 i_lo i_hi then i_lo
      else if lt2 k1 k2 i_mid i_hi then i_hi
      else i_mid
    in
    let p1 = Array.unsafe_get k1 pidx and p2 = Array.unsafe_get k2 pidx in
    let i = ref (lo - 1) and j = ref hi in
    let continue = ref true in
    while !continue do
      incr i;
      while
        let oi = Array.unsafe_get order !i in
        let o1 = Array.unsafe_get k1 oi in
        o1 < p1 || (o1 = p1 && Array.unsafe_get k2 oi < p2)
      do
        incr i
      done;
      decr j;
      while
        let oj = Array.unsafe_get order !j in
        let o1 = Array.unsafe_get k1 oj in
        o1 > p1 || (o1 = p1 && Array.unsafe_get k2 oj > p2)
      do
        decr j
      done;
      if !i >= !j then continue := false
      else begin
        let tmp = Array.unsafe_get order !i in
        Array.unsafe_set order !i (Array.unsafe_get order !j);
        Array.unsafe_set order !j tmp
      end
    done;
    let split = !j + 1 in
    if split - lo < hi - split then begin
      introsort_by_key2 order k1 k2 lo split (depth - 1);
      introsort_by_key2 order k1 k2 split hi (depth - 1)
    end
    else begin
      introsort_by_key2 order k1 k2 split hi (depth - 1);
      introsort_by_key2 order k1 k2 lo split (depth - 1)
    end
  end

let sort_by_key2 (order : int array) (k1 : int array) (k2 : int array) n =
  if n < 0 || n > Array.length order then invalid_arg "Int_sort.sort_by_key2";
  if n > 1 then
    if n <= insertion_threshold then insertion_sort_by_key2 order k1 k2 0 n
    else introsort_by_key2 order k1 k2 0 n (max_depth n)
