(* ---- The identity of a row ---- *)

(* A multiply-and-shift mixer; the low bits of a product depend on few bits of its
   factors, so the high ones are folded back each time. *)
let mix h =
  let h = h lxor (h lsr 31) * 0x2127599BF4325C37 in
  let h = h lxor (h lsr 29) * 0x1CE4E5B9BF58476D in
  h lxor (h lsr 32)

let row_hash ~osm_type ~id ~piece = mix (mix ((id lsl 2) lor osm_type) + piece)

(* ---- Jumps ---- *)

let jump_factor = 2.
let[@inline always] fmin (a : float) (b : float) = if a <. b then a else b
let[@inline always] fmax (a : float) (b : float) = if a >. b then a else b

let[@inline always] jump_coords ~margin x0 y0 x1 y1 a0 b0 a1 b1 =
  let area x0 y0 x1 y1 = (x1 -. x0 +. margin) *. (y1 -. y0 +. margin) in
  area (fmin x0 a1) (fmin y0 b1) (fmax x1 a0) (fmax y1 b0)
  >. jump_factor *. area x0 y0 x1 y1

(* ---- The cutter ---- *)

(* The rows in flat arrays, not records: a build cuts every row of every tier. Boxes are
   four floats of a float array. *)
type t = {
  low : int;
  high : int;
  max_points : int;
  margin : float option;
  cut : rows:int -> jump:bool -> float array -> unit;
  (* The rows from [start] on are in no chunk yet. *)
  mutable start : int;
  mutable count : int;
  mutable sizes : int array;
  mutable points : int array;
  mutable hashes : int array;
  mutable near : float array;  (** The boxes jumps are judged on. *)
  mutable boxes : float array;
  (* The chunk from [start] to the row being scanned. *)
  mutable bytes : int;
  mutable n_points : int;
  bounds : float array;
  (* The best place to cut it found so far ([-1]: none), and its bounds there. *)
  mutable best : int;
  mutable best_hash : int;
  best_bounds : float array;
}

let low_of target = target * 3 / 4
let high_of target = target * 6 / 5
let first_capacity = 64

let create ?margin ?(max_points = max_int) ~low ~high cut =
  if low < 0 || high < low then invalid_arg "Content_cuts.create";
  let ints () = Array.make first_capacity 0
  and floats () = Array.make (4 * first_capacity) 0. in
  {
    low;
    high;
    max_points;
    margin;
    cut;
    start = 0;
    count = 0;
    sizes = ints ();
    points = ints ();
    hashes = ints ();
    near = floats ();
    boxes = floats ();
    bytes = 0;
    n_points = 0;
    bounds = Array.make 4 0.;
    best = -1;
    best_hash = 0;
    best_bounds = Array.make 4 0.;
  }

let begin_at t i =
  t.start <- i;
  t.best <- -1;
  t.bytes <- t.sizes.(i);
  t.n_points <- t.points.(i);
  Array.blit t.boxes (4 * i) t.bounds 0 4

(* Row [i] is a jump away from the chunk of the rows before it. *)
let far t i =
  match t.margin with
  | None -> false
  | Some margin ->
      let b = t.bounds and r = t.near and o = 4 * i in
      jump_coords ~margin b.(0) b.(1) b.(2) b.(3) r.(o)
        r.(o + 1)
        r.(o + 2)
        r.(o + 3)

(* Row [i] after the rows scanned before it. *)
let rec scan t i =
  if i = t.start then begin_at t i
  else if far t i then begin
    t.cut ~rows:(i - t.start) ~jump:true t.bounds;
    begin_at t i
  end
  else begin
    let size = t.sizes.(i) and points = t.points.(i) and hash = t.hashes.(i) in
    if t.bytes >= t.low && (t.best < 0 || hash < t.best_hash) then begin
      t.best <- i;
      t.best_hash <- hash;
      Array.blit t.bounds 0 t.best_bounds 0 4
    end;
    if t.bytes + size > t.high || t.n_points + points > t.max_points then
      if t.best < 0 then begin
        t.cut ~rows:(i - t.start) ~jump:false t.bounds;
        begin_at t i
      end
      else begin
        let from = t.best in
        t.cut ~rows:(from - t.start) ~jump:false t.best_bounds;
        begin_at t from;
        for k = from + 1 to i do
          scan t k
        done
      end
    else begin
      t.bytes <- t.bytes + size;
      t.n_points <- t.n_points + points;
      let b = t.bounds and r = t.boxes and o = 4 * i in
      b.(0) <- fmin b.(0) r.(o);
      b.(1) <- fmin b.(1) r.(o + 1);
      b.(2) <- fmax b.(2) r.(o + 2);
      b.(3) <- fmax b.(3) r.(o + 3)
    end
  end

(* Room for a row: the rows cut are dropped, the arrays doubled when that frees less than
   half of them. *)
let make_room t =
  let cap = Array.length t.sizes and left = t.count - t.start in
  let grow = 2 * left > cap in
  let move width zero a =
    let b = if grow then Array.make (2 * Array.length a) zero else a in
    Array.blit a (width * t.start) b 0 (width * left);
    b
  in
  t.sizes <- move 1 0 t.sizes;
  t.points <- move 1 0 t.points;
  t.hashes <- move 1 0 t.hashes;
  t.near <- move 4 0. t.near;
  t.boxes <- move 4 0. t.boxes;
  if t.best >= 0 then t.best <- t.best - t.start;
  t.start <- 0;
  t.count <- left

let add t ?near ?box ~size ~points ~hash () =
  if t.count = Array.length t.sizes then make_room t;
  let i = t.count in
  t.sizes.(i) <- size;
  t.points.(i) <- points;
  t.hashes.(i) <- hash;
  (match box with
  | None -> ()
  | Some box ->
      Array.blit box 0 t.boxes (4 * i) 4;
      Array.blit (Option.value near ~default:box) 0 t.near (4 * i) 4);
  t.count <- i + 1;
  scan t i

let finish t =
  if t.count > t.start then t.cut ~rows:(t.count - t.start) ~jump:false t.bounds;
  t.start <- 0;
  t.count <- 0;
  t.best <- -1
