type level = {
  tolerance : float;
  source : Map_pack.float32s;
  arcs : Map_pack.float32s;
  points : int array;  (** In the source; -1: a break. *)
  first : int;  (** Of [points] among all those written. *)
  starts : int array;  (** Per block, in [points]. *)
  stops : int array;
      (** Its last point, the first of the next one of the line. *)
  boxes : float array;  (** Per block: min x, min y, max x, max y. *)
}

type t = {
  levels : level list;
      (** The simplest first, written in this order: the whole line, that
          {!with_whole} replaces, is the last. *)
  length : float;
}

let get (a : Map_pack.float32s) i = Bigarray.Array1.get a i

(* The segments of a block. What a view shows is chosen by block, and a line is
   simplified within them (their ends are kept): the time stays about linear. *)
let block = 256

(* The coordinates: faster to read, compiled to WebAssembly, than from an array of
   JavaScript. *)
let coordinates source ~points =
  ( Array.init points (fun i -> get source (2 * i)),
    Array.init points (fun i -> get source ((2 * i) + 1)) )

(* Douglas-Peucker for all the tolerances at once: a point is kept under a tolerance
   smaller than its value. No version tells apart those under [finest]. *)
let rec weigh ((xs, ys) as xy) values ~finest a b limit =
  if b - a >= 2 then begin
    let ax = xs.(a) and ay = ys.(a) in
    let dx = xs.(b) -. ax and dy = ys.(b) -. ay in
    let d2 = (dx *. dx) +. (dy *. dy) in
    let far = ref (a + 1) and most = ref (-1.) in
    for i = a + 1 to b - 1 do
      let px = xs.(i) -. ax and py = ys.(i) -. ay in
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
    if value >. finest then begin
      weigh xy values ~finest a !far value;
      weigh xy values ~finest !far b value
    end
  end

(* The blocks (first and last point) of the lines, and their boxes. *)
let cut (xs, ys) ~points:n =
  let blocks = ref [] in
  let line a b =
    let p = ref a in
    while !p < b do
      let q = min b (!p + block) in
      blocks := (!p, q) :: !blocks;
      p := q
    done
  in
  let start = ref 0 in
  for i = 0 to n do
    if i = n || Map_pack.is_break xs.(i) then begin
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
        let x = xs.(i) and y = ys.(i) in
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
  (blocks, boxes)

(* Its place among those written: see [stack]. *)
let level source arcs (blocks, boxes) ~tolerance ~keep =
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
          if keep i then push i
        done;
        last := b;
        (start, !count - 1))
      blocks
  in
  {
    tolerance;
    source;
    arcs;
    points = Array.of_list (List.rev !out);
    first = 0;
    starts = Array.map fst ends;
    stops = Array.map snd ends;
    boxes;
  }

let whole source arcs cuts =
  level source arcs cuts ~tolerance:0. ~keep:(fun _ -> true)

let stop l = l.first + Array.length l.points + 1

(* One after the other. *)
let stack levels =
  List.rev
    (List.fold_left
       (fun placed l ->
         let first = match placed with [] -> 0 | p :: _ -> stop p in
         { l with first } :: placed)
       [] levels)

let create ?(finest = 0.25) ?arcs source ~points =
  let arcs =
    match arcs with
    | Some arcs -> arcs
    | None ->
        let arcs =
          Bigarray.Array1.create Bigarray.float32 Bigarray.c_layout (2 * points)
        in
        Dash.arc_lengths source ~first:0 ~count:points arcs ~pos:0;
        arcs
  in
  let xy = coordinates source ~points in
  let ((blocks, _) as cuts) = cut xy ~points in
  let values = Array.make points 0. in
  let length = ref 0. in
  Array.iter
    (fun (a, b) ->
      length := Float.max !length (get arcs ((2 * a) + 1));
      values.(a) <- infinity;
      values.(b) <- infinity;
      weigh xy values ~finest a b infinity)
    blocks;
  (* Tolerances doubling, but for versions hardly shorter than the one before. *)
  let rec simplify levels tolerance =
    let before = Array.length (List.hd levels).points in
    if before <= 2 * Array.length blocks || tolerance >. 1e6 then levels
    else
      let l =
        level source arcs cuts ~tolerance ~keep:(fun i ->
            values.(i) >. tolerance)
      in
      if 10 * Array.length l.points > 8 * before then
        simplify levels (2. *. tolerance)
      else simplify (l :: levels) (2. *. tolerance)
  in
  let levels =
    if Array.length blocks = 0 then []
    else simplify [ whole source arcs cuts ] finest
  in
  { levels = stack levels; length = !length }

let with_whole t source ~arcs ~points =
  let line = whole source arcs (cut (coordinates source ~points) ~points) in
  let simplified = List.filter (fun l -> l.tolerance >. 0.) t.levels in
  { t with levels = stack (simplified @ [ line ]) }

let size t = List.fold_left (fun _ l -> stop l) 0 t.levels
let length t = t.length

let write t ~(xy : Map_pack.float32s) ~(distances : Map_pack.float32s) ~first =
  let set (a : Map_pack.float32s) i v = Bigarray.Array1.set a i v in
  let cut i =
    set xy (2 * i) Map_pack.break;
    set xy ((2 * i) + 1) Map_pack.break;
    set distances (2 * i) 0.;
    set distances ((2 * i) + 1) 0.
  in
  let copy src p dst i n =
    let part (a : Map_pack.float32s) i =
      Bigarray.Array1.sub a (2 * i) (2 * n)
    in
    Bigarray.Array1.blit (part src p) (part dst i)
  in
  List.iter
    (fun l ->
      let base = first + l.first and count = Array.length l.points in
      let k = ref 0 in
      while !k < count do
        let i = base + !k and p = l.points.(!k) in
        let n = ref 1 in
        if p < 0 then cut i
        else begin
          (* Points that follow each other are copied together: the whole line is. *)
          while !k + !n < count && l.points.(!k + !n) = p + !n do
            incr n
          done;
          if !n > 8 then begin
            copy l.source p xy i !n;
            copy l.arcs p distances i !n
          end
          else
            for j = 0 to !n - 1 do
              let i = 2 * (i + j) and p = 2 * (p + j) in
              set xy i (get l.source p);
              set xy (i + 1) (get l.source (p + 1));
              set distances i (get l.arcs p);
              set distances (i + 1) (get l.arcs (p + 1))
            done
        end;
        k := !k + !n
      done;
      cut (base + count))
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
          l.boxes.(4 * k) <=. max_x
          && l.boxes.((4 * k) + 1) <=. max_y
          && l.boxes.((4 * k) + 2) >=. min_x
          && l.boxes.((4 * k) + 3) >=. min_y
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
