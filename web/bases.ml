open Map_format

type kind = Whole | Standing | Raised | Face
type group = { first : int; count : int; kind : kind }

let unit_ = 0.25

(* Of the grid where the parts are looked up; the points are a few metres apart. *)
let cell_size = 32.

module Cells = Hashtbl.Make (Int)

let cell x y =
  let i v = Float.to_int (Float.floor (v /. cell_size)) in
  i x * 73856093 lxor (i y * 19349663) land max_int

let corner x y =
  let i v = Float.to_int (Float.round (v *. 128.)) in
  i x * 73856093 lxor (i y * 19349663) land max_int

(* [decode_worker.js] does the same. *)
type ring = {
  at : int;  (** Its first point, group after group. *)
  n : int;
  get_at : int;  (** The same, in the chunk. *)
  k : kind;
  area : float;  (** Signed. *)
  x : float;  (** Its centroid. *)
  y : float;
  min_x : float;
  min_y : float;
  max_x : float;
  max_y : float;
}

let ring ~get k ~at ~first n =
  let px i = get (2 * (first + i)) and py i = get ((2 * (first + i)) + 1) in
  let x0 = px 0 and y0 = py 0 in
  let area = ref 0. and sx = ref 0. and sy = ref 0. in
  let min_x = ref x0 and max_x = ref x0 and min_y = ref y0 and max_y = ref y0 in
  for i = 1 to n - 1 do
    let x = px i and y = py i in
    min_x := Float.min !min_x x;
    max_x := Float.max !max_x x;
    min_y := Float.min !min_y y;
    max_y := Float.max !max_y y;
    if i > 1 then begin
      let ax = px (i - 1) -. x0 and ay = py (i - 1) -. y0 in
      let bx = x -. x0 and by = y -. y0 in
      let c = (ax *. by) -. (bx *. ay) in
      area := !area +. c;
      sx := !sx +. (c *. (ax +. bx));
      sy := !sy +. (c *. (ay +. by))
    end
  done;
  let x, y =
    if Float.abs !area >. 0.01 then
      (x0 +. (!sx /. (3. *. !area)), y0 +. (!sy /. (3. *. !area)))
    else (0.5 *. (!min_x +. !max_x), 0.5 *. (!min_y +. !max_y))
  in
  {
    at;
    n;
    get_at = first;
    k;
    area = 0.5 *. !area;
    x;
    y;
    min_x = !min_x;
    min_y = !min_y;
    max_x = !max_x;
    max_y = !max_y;
  }

let inside ~get r x y =
  x >=. r.min_x && x <=. r.max_x && y >=. r.min_y && y <=. r.max_y
  &&
  let px i = get (2 * (r.get_at + i))
  and py i = get ((2 * (r.get_at + i)) + 1) in
  let c = ref false and j = ref (r.n - 1) in
  for i = 0 to r.n - 1 do
    let yi = py i and yj = py !j in
    if not (Bool.equal (yi >. y) (yj >. y)) then begin
      let xi = px i in
      if x <. xi +. ((y -. yi) /. (yj -. yi) *. (px !j -. xi)) then c := not !c
    end;
    j := i
  done;
  !c

let places ~get groups =
  let total = List.fold_left (fun n g -> n + g.count) 0 groups in
  let rings = ref [] and at = ref 0 in
  List.iter
    (fun g ->
      let start = ref 0 in
      let finish i =
        if i > !start then
          rings :=
            ring ~get g.kind ~at:(!at + !start) ~first:(g.first + !start)
              (i - !start)
            :: !rings;
        start := i + 1
      in
      for i = 0 to g.count - 1 do
        if Map_pack.is_break (get (2 * (g.first + i))) then finish i
      done;
      finish g.count;
      at := !at + g.count)
    groups;
  let rings = Array.of_list (List.rev !rings) in
  let n = Array.length rings in
  let parent = Array.init n Fun.id in
  let rec root i =
    let p = parent.(i) in
    if p = i then i
    else begin
      parent.(i) <- parent.(p);
      root parent.(i)
    end
  in
  let join i j =
    let i = root i and j = root j in
    if i < j then parent.(j) <- i else if j < i then parent.(i) <- j
  in
  (* A courtyard is with what is around it, that comes before and turns the other way. *)
  let hole = Array.make n false in
  let outer = ref 0 in
  for i = 1 to n - 1 do
    let r = rings.(i) and o = rings.(!outer) in
    if
      r.k == o.k
      && r.area *. o.area <. 0.
      && r.min_x >=. o.min_x && r.max_x <=. o.max_x && r.min_y >=. o.min_y
      && r.max_y <=. o.max_y
    then begin
      hole.(i) <- true;
      join !outer i
    end
    else outer := i
  done;
  (* A part above the ground is with those under its middle; else with one it touches. *)
  let raised r = r.k == Raised || r.k == Face in
  if Array.exists raised rings then begin
    let cells = Cells.create 256 and corners = Cells.create 1024 in
    let add t c i =
      match Cells.find_opt t c with
      | Some (j :: _) when j = i -> ()
      | l -> Cells.replace t c (i :: Option.value ~default:[] l)
    in
    let each_corner r f =
      for i = r.get_at to r.get_at + r.n - 1 do
        f (corner (get (2 * i)) (get ((2 * i) + 1)))
      done
    in
    Array.iteri
      (fun i r ->
        if r.k != Whole && not hole.(i) then begin
          each_corner r (fun c -> add corners c i);
          if r.k != Face then
            let lo v = Float.to_int (Float.floor (v /. cell_size)) in
            for cx = lo r.min_x to lo r.max_x do
              for cy = lo r.min_y to lo r.max_y do
                add cells
                  (cell
                     ((float cx +. 0.5) *. cell_size)
                     ((float cy +. 0.5) *. cell_size))
                  i
              done
            done
        end)
      rings;
    Array.iteri
      (fun i r ->
        if raised r && not hole.(i) then begin
          let found = ref false in
          List.iter
            (fun j ->
              if j <> i && inside ~get rings.(j) r.x r.y then begin
                found := true;
                join i j
              end)
            (Option.value ~default:[] (Cells.find_opt cells (cell r.x r.y)));
          if not !found then
            each_corner r (fun c ->
                List.iter (join i)
                  (Option.value ~default:[] (Cells.find_opt corners c)))
        end)
      rings
  end;
  (* The middle of what stands on the ground, or of the rest without any. *)
  let w = Array.make n 0. and x = Array.make n 0. and y = Array.make n 0. in
  let sum among =
    Array.iteri
      (fun i r ->
        let j = root i in
        if (not hole.(i)) && among r j then begin
          let a = Float.max 0.01 (Float.abs r.area) in
          w.(j) <- w.(j) +. a;
          x.(j) <- x.(j) +. (a *. r.x);
          y.(j) <- y.(j) +. (a *. r.y)
        end)
      rings
  in
  sum (fun r _ -> not (raised r));
  let standing = Array.map (fun w -> w >. 0.) w in
  sum (fun _ j -> not standing.(j));
  let out = Bytes.make (4 * total) '\000' in
  let short v =
    max (-32768) (min 32767 (Float.to_int (Float.round (v /. unit_))))
  in
  Array.iteri
    (fun i r ->
      let j = root i in
      let px = short (x.(j) /. w.(j)) and py = short (y.(j) /. w.(j)) in
      for k = r.at to r.at + r.n - 1 do
        Bytes.set_int16_le out (4 * k) px;
        Bytes.set_int16_le out ((4 * k) + 2) py
      done)
    rings;
  out
