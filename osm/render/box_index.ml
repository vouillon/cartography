open Bigarray

type box = { x0 : int; y0 : int; x1 : int; y1 : int }
type int32s = (int32, int32_elt, c_layout) Array1.t

let nothing = { x0 = max_int; y0 = max_int; x1 = min_int; y1 = min_int }
let is_empty b = b.x0 > b.x1

let distance a b =
  if is_empty a || is_empty b then
    if is_empty a && is_empty b then 0 else max_int
  else
    abs (a.x0 - b.x0) + abs (a.y0 - b.y0) + abs (a.x1 - b.x1) + abs (a.y1 - b.y1)

(* ---- The best so far ---- *)

(* At most [n], by cost, then item. *)
type best = {
  n : int;
  costs : int array;
  items : int array;
  mutable count : int;
}

let best n =
  { n; costs = Array.make n max_int; items = Array.make n max_int; count = 0 }

(* Whether an item [i], or a greater one, at a cost [c] or more would be kept. *)
let accepts b c i =
  b.count < b.n
  || c < b.costs.(b.n - 1)
  || (c = b.costs.(b.n - 1) && i < b.items.(b.n - 1))

let offer b c i =
  if accepts b c i then begin
    let k = ref (min b.count (b.n - 1)) in
    while
      !k > 0
      && (c < b.costs.(!k - 1) || (c = b.costs.(!k - 1) && i < b.items.(!k - 1)))
    do
      b.costs.(!k) <- b.costs.(!k - 1);
      b.items.(!k) <- b.items.(!k - 1);
      decr k
    done;
    b.costs.(!k) <- c;
    b.items.(!k) <- i;
    if b.count < b.n then b.count <- b.count + 1
  end

let found b = Array.to_list (Array.sub b.items 0 b.count)

(* ---- The tree ---- *)

(* The boxes that are not empty are rows of [rows]: the four coordinates, then the item.
   A node is a range of rows, cut in its middle until it has at most [leaf]: the first
   half before the second on the coordinate where they spread most. Node [k] has the
   children [2k + 1] and [2k + 2]; its row of [nodes]: the least and the greatest of each
   coordinate, then its least item. *)
type t = {
  all : int array;
  empty : int array;
  count : int;
  rows : int32s;
  nodes : int32s;
  boxes : box array;
}

let leaf = 16
let row = 5
let node = 9
let get (a : int32s) i = Int32.to_int (Array1.unsafe_get a i)
let set (a : int32s) i v = Array1.unsafe_set a i (Int32.of_int v)

let swap (a : int32s) i j =
  for c = 0 to row - 1 do
    let x = Array1.unsafe_get a ((row * i) + c) in
    Array1.unsafe_set a ((row * i) + c) (Array1.unsafe_get a ((row * j) + c));
    Array1.unsafe_set a ((row * j) + c) x
  done

(* Puts the row of rank [k] on coordinate [c], then the item, at its place, the lesser
   ones before. The pivots do not depend on the data: no order of the boxes is slow. *)
let select rows c lo hi k =
  let seed = ref 1 in
  let lo = ref lo and hi = ref (hi - 1) in
  while !lo < !hi do
    seed := ((!seed * 1103515245) + 12345) land 0x3fffffff;
    let p = !lo + (!seed mod (!hi - !lo + 1)) in
    let v = get rows ((row * p) + c) and item = get rows ((row * p) + 4) in
    let i = ref !lo and j = ref !hi in
    while !i <= !j do
      while
        let x = get rows ((row * !i) + c) in
        x < v || (x = v && get rows ((row * !i) + 4) < item)
      do
        incr i
      done;
      while
        let x = get rows ((row * !j) + c) in
        x > v || (x = v && get rows ((row * !j) + 4) > item)
      do
        decr j
      done;
      if !i <= !j then begin
        swap rows !i !j;
        incr i;
        decr j
      end
    done;
    if k <= !j then hi := !j
    else if k >= !i then lo := !i
    else begin
      lo := k;
      hi := k
    end
  done

let rec build rows nodes k lo hi =
  for c = 0 to 3 do
    let least = ref max_int and most = ref min_int in
    for i = lo to hi - 1 do
      let v = get rows ((row * i) + c) in
      if v < !least then least := v;
      if v > !most then most := v
    done;
    set nodes ((node * k) + (2 * c)) !least;
    set nodes ((node * k) + (2 * c) + 1) !most
  done;
  let first = ref max_int in
  for i = lo to hi - 1 do
    first := min !first (get rows ((row * i) + 4))
  done;
  set nodes ((node * k) + 8) !first;
  if hi - lo > leaf then begin
    let spread c =
      get nodes ((node * k) + (2 * c) + 1) - get nodes ((node * k) + (2 * c))
    in
    let widest = ref 0 in
    for c = 1 to 3 do
      if spread c > spread !widest then widest := c
    done;
    let mid = (lo + hi) / 2 in
    select rows !widest lo hi mid;
    build rows nodes ((2 * k) + 1) lo mid;
    build rows nodes ((2 * k) + 2) mid hi
  end

let create boxes items =
  let fits v = v >= -0x8000_0000 && v <= 0x7fff_ffff in
  Array.iteri
    (fun k i ->
      if (k > 0 && items.(k - 1) >= i) || not (fits i) then
        invalid_arg "Box_index.create: items")
    items;
  let count = ref 0 in
  Array.iter (fun i -> if not (is_empty boxes.(i)) then incr count) items;
  let count = !count in
  let empty = Array.make (Array.length items - count) 0 in
  let rows = Array1.create int32 c_layout (row * count) in
  let r = ref 0 and e = ref 0 in
  Array.iter
    (fun i ->
      let b = boxes.(i) in
      if is_empty b then begin
        empty.(!e) <- i;
        incr e
      end
      else begin
        if not (fits b.x0 && fits b.y0 && fits b.x1 && fits b.y1) then
          invalid_arg "Box_index.create: box";
        List.iteri
          (fun c v -> set rows ((row * !r) + c) v)
          [ b.x0; b.y0; b.x1; b.y1; i ];
        incr r
      end)
    items;
  (* The nodes of the levels until the largest range, rounded up, is a leaf. *)
  let rec size n nodes level =
    if n <= leaf then nodes
    else size ((n + 1) / 2) (nodes + (2 * level)) (2 * level)
  in
  let nodes = Array1.create int32 c_layout (node * size count 1 1) in
  Array1.fill nodes 0l;
  if count > 0 then build rows nodes 0 0 count;
  { all = items; empty; count; rows; nodes; boxes }

(* At least the distance from [q] to every row of node [k]. *)
let bound (nodes : int32s) k q =
  let at c v =
    let least = get nodes ((node * k) + (2 * c))
    and most = get nodes ((node * k) + (2 * c) + 1) in
    if v < least then least - v else if v > most then v - most else 0
  in
  at 0 q.x0 + at 1 q.y0 + at 2 q.x1 + at 3 q.y1

let nearest t n q =
  let b = best (max n 1) in
  if n < 1 then []
  else if is_empty q then begin
    (* The empty ones, then the others: no more of [all] is read than what is kept and
       the empty ones among them, which are kept already. *)
    let k = ref 0 in
    while b.count < n && !k < Array.length t.empty do
      offer b 0 t.empty.(!k);
      incr k
    done;
    let k = ref 0 in
    while b.count < n && !k < Array.length t.all do
      if not (is_empty t.boxes.(t.all.(!k))) then offer b max_int t.all.(!k);
      incr k
    done;
    found b
  end
  else begin
    let rec visit k lo hi least =
      if accepts b least (get t.nodes ((node * k) + 8)) then
        if hi - lo <= leaf then
          for i = lo to hi - 1 do
            let v c = get t.rows ((row * i) + c) in
            offer b
              (abs (v 0 - q.x0)
              + abs (v 1 - q.y0)
              + abs (v 2 - q.x1)
              + abs (v 3 - q.y1))
              (v 4)
          done
        else begin
          let mid = (lo + hi) / 2 in
          let left = bound t.nodes ((2 * k) + 1) q
          and right = bound t.nodes ((2 * k) + 2) q in
          if left <= right then begin
            visit ((2 * k) + 1) lo mid left;
            visit ((2 * k) + 2) mid hi right
          end
          else begin
            visit ((2 * k) + 2) mid hi right;
            visit ((2 * k) + 1) lo mid left
          end
        end
    in
    if t.count > 0 then visit 0 0 t.count 0;
    let k = ref 0 in
    while b.count < n && !k < Array.length t.empty do
      offer b max_int t.empty.(!k);
      incr k
    done;
    found b
  end
