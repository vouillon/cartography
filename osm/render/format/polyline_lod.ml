type level = {
  tolerance : float;
  points : int array;  (** In the source; -1: a break. *)
  first : int;  (** Of [points] among all those written. *)
  starts : int array;  (** Per block, in [points]. *)
  stops : int array;
      (** Its last point, the first of the next one of the line. *)
}

type t = {
  source : Map_pack.float32s;
  arcs : Map_pack.float32s;
  boxes : float array;  (** Per block: min x, min y, max x, max y. *)
  levels : level list;  (** The simplest first. *)
  size : int;
  length : float;
}

let get (a : Map_pack.float32s) i = Bigarray.Array1.get a i

(* The segments of a block. What a view shows is chosen by block, and a line is
   simplified within them (their ends are kept): the time stays about linear. *)
let block = 256

(* Douglas-Peucker for all the tolerances at once: a point is kept under a tolerance
   smaller than its value. *)
let rec weigh xy values a b limit =
  if b - a >= 2 then begin
    let ax = get xy (2 * a) and ay = get xy ((2 * a) + 1) in
    let dx = get xy (2 * b) -. ax and dy = get xy ((2 * b) + 1) -. ay in
    let d2 = (dx *. dx) +. (dy *. dy) in
    let far = ref (a + 1) and most = ref (-1.) in
    for i = a + 1 to b - 1 do
      let px = get xy (2 * i) -. ax and py = get xy ((2 * i) + 1) -. ay in
      let q =
        if d2 >. 0. then
          Float.max 0. (Float.min 1. (((px *. dx) +. (py *. dy)) /. d2))
        else 0.
      in
      let ex = px -. (q *. dx) and ey = py -. (q *. dy) in
      let e = (ex *. ex) +. (ey *. ey) in
      if e >. !most then begin
        most := e;
        far := i
      end
    done;
    let value = Float.min limit (sqrt !most) in
    values.(!far) <- value;
    weigh xy values a !far value;
    weigh xy values !far b value
  end

let create source ~points:n =
  let arcs =
    Bigarray.Array1.create Bigarray.float32 Bigarray.c_layout (2 * n)
  in
  Dash.arc_lengths source ~first:0 ~count:n arcs ~pos:0;
  let values = Array.make n 0. in
  let blocks = ref [] and length = ref 0. in
  let line a b =
    if b > a then begin
      length := Float.max !length (get arcs ((2 * a) + 1));
      let p = ref a in
      while !p < b do
        let q = min b (!p + block) in
        values.(!p) <- infinity;
        values.(q) <- infinity;
        weigh source values !p q infinity;
        blocks := (!p, q) :: !blocks;
        p := q
      done
    end
  in
  let start = ref 0 in
  for i = 0 to n do
    if i = n || Map_pack.is_break (get source (2 * i)) then begin
      line !start (i - 1);
      start := i + 1
    end
  done;
  let blocks = Array.of_list (List.rev !blocks) in
  let boxes = Array.make (4 * Array.length blocks) 0. in
  Array.iteri
    (fun k (a, b) ->
      let x0 = ref infinity and y0 = ref infinity in
      let x1 = ref neg_infinity and y1 = ref neg_infinity in
      for i = a to b do
        let x = get source (2 * i) and y = get source ((2 * i) + 1) in
        x0 := Float.min !x0 x;
        x1 := Float.max !x1 x;
        y0 := Float.min !y0 y;
        y1 := Float.max !y1 y
      done;
      boxes.(4 * k) <- !x0;
      boxes.((4 * k) + 1) <- !y0;
      boxes.((4 * k) + 2) <- !x1;
      boxes.((4 * k) + 3) <- !y1)
    blocks;
  let level tolerance first =
    let out = ref [] and count = ref 0 in
    let push i =
      out := i :: !out;
      incr count
    in
    let last = ref (-1) in
    let ends =
      Array.map
        (fun (a, b) ->
          if a <> !last then begin
            if !count > 0 then push (-1);
            push a
          end;
          let start = !count - 1 in
          for i = a + 1 to b do
            if tolerance =. 0. || values.(i) >. tolerance then push i
          done;
          last := b;
          (start, !count - 1))
        blocks
    in
    {
      tolerance;
      points = Array.of_list (List.rev !out);
      first;
      starts = Array.map fst ends;
      stops = Array.map snd ends;
    }
  in
  (* Tolerances doubling, but for versions hardly shorter than the one before. *)
  let rec simplify levels size tolerance =
    let previous = List.hd levels in
    let before = Array.length previous.points in
    if before <= 2 * Array.length blocks || tolerance >. 1e6 then (levels, size)
    else
      let l = level tolerance size in
      let count = Array.length l.points in
      if 10 * count > 8 * before then simplify levels size (2. *. tolerance)
      else simplify (l :: levels) (size + count + 1) (2. *. tolerance)
  in
  let whole = level 0. 0 in
  let levels, size =
    if Array.length blocks = 0 then ([], 0)
    else simplify [ whole ] (Array.length whole.points + 1) 0.25
  in
  { source; arcs; boxes; levels; size; length = !length }

let size t = t.size
let length t = t.length

let write t ~(xy : Map_pack.float32s) ~(distances : Map_pack.float32s) ~first =
  let set (a : Map_pack.float32s) i v = Bigarray.Array1.set a i v in
  let cut i =
    set xy (2 * i) Map_pack.break;
    set xy ((2 * i) + 1) Map_pack.break;
    set distances (2 * i) 0.;
    set distances ((2 * i) + 1) 0.
  in
  List.iter
    (fun l ->
      let base = first + l.first in
      Array.iteri
        (fun k p ->
          let i = base + k in
          if p < 0 then cut i
          else begin
            set xy (2 * i) (get t.source (2 * p));
            set xy ((2 * i) + 1) (get t.source ((2 * p) + 1));
            set distances (2 * i) (get t.arcs (2 * p));
            set distances ((2 * i) + 1) (get t.arcs ((2 * p) + 1))
          end)
        l.points;
      cut (base + Array.length l.points))
    t.levels

(* Blocks out of the view are drawn between others in it rather than split a run. *)
let max_gap = 3

let runs t ~min_x ~min_y ~max_x ~max_y ~tolerance =
  match List.find_opt (fun l -> l.tolerance <=. tolerance) t.levels with
  | None -> []
  | Some l ->
      let out = ref [] and from = ref (-1) and upto = ref (-1) in
      let flush () =
        if !from >= 0 then begin
          let a = l.starts.(!from) and b = l.stops.(!upto) in
          out := (l.first + a, b - a + 1) :: !out
        end
      in
      for k = 0 to Array.length l.starts - 1 do
        if
          t.boxes.(4 * k) <=. max_x
          && t.boxes.((4 * k) + 1) <=. max_y
          && t.boxes.((4 * k) + 2) >=. min_x
          && t.boxes.((4 * k) + 3) >=. min_y
        then begin
          if !from < 0 || k - !upto > max_gap + 1 then begin
            flush ();
            from := k
          end;
          upto := k
        end
      done;
      flush ();
      List.rev !out
