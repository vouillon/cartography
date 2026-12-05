type candidate = {
  priority : int;
  osm_type : int;
  id : float;
  piece : int;
  cls : int;
  text : string;
  line : bool;
  width : float;
  height : float;
  padding : float;
  repeat : float;
  max_angle : float;
  xs : float array;
  ys : float array;
}

type placed = {
  cand : int;
  x : float;
  y : float;
  s : float;
  reversed : bool;
  boxes : (float * float * float * float) list;
}

type strip = { px : float; py : float; nx : float; ny : float; u : float }

let compare_candidates a b =
  let c = Int.compare b.priority a.priority in
  if c <> 0 then c
  else
    let c = Int.compare a.osm_type b.osm_type in
    if c <> 0 then c
    else
      let c = Float.compare a.id b.id in
      if c <> 0 then c
      else
        let c = Int.compare a.piece b.piece in
        if c <> 0 then c
        else
          let c = Int.compare a.cls b.cls in
          if c <> 0 then c else String.compare a.text b.text

(* ---- Paths ---- *)

(* Cumulative arc lengths of a path. *)
let cumulative xs ys =
  let n = Array.length xs in
  let c = Array.make n 0. in
  for i = 1 to n - 1 do
    c.(i) <- c.(i - 1) +. Float.hypot (xs.(i) -. xs.(i - 1)) (ys.(i) -. ys.(i - 1))
  done;
  c

(* The segment holding arc length [d] (clamped to the first and last), and the point
   there: beyond the ends, the end segments extended. *)
let segment cum d =
  let n = Array.length cum in
  (* Largest i in [1, n - 1] with cum.(i - 1) <= d, by bisection. *)
  let lo = ref 1 and hi = ref (n - 1) in
  while !lo < !hi do
    let mid = (!lo + !hi + 1) / 2 in
    if cum.(mid - 1) <= d then lo := mid else hi := mid - 1
  done;
  !lo

let point_at xs ys cum d =
  let i = segment cum d in
  let l = cum.(i) -. cum.(i - 1) in
  let t = if l > 0. then (d -. cum.(i - 1)) /. l else 0. in
  (xs.(i - 1) +. (t *. (xs.(i) -. xs.(i - 1))), ys.(i - 1) +. (t *. (ys.(i) -. ys.(i - 1))))

let turns_with cum xs ys =
  let n = Array.length xs in
  let out = ref [] in
  for i = 1 to n - 2 do
    let ax = xs.(i) -. xs.(i - 1) and ay = ys.(i) -. ys.(i - 1) in
    let bx = xs.(i + 1) -. xs.(i) and by = ys.(i + 1) -. ys.(i) in
    if Float.hypot ax ay > 0. && Float.hypot bx by > 0. then
      let a = Float.atan2 ((ax *. by) -. (ay *. bx)) ((ax *. bx) +. (ay *. by)) in
      out := (cum.(i), Float.abs a *. 180. /. Float.pi) :: !out
  done;
  List.rev !out

let path_turns xs ys = turns_with (cumulative xs ys) xs ys

(* The geometry of a line candidate in frame metres, computed once and scaled to each
   zoom's pixels (turn angles do not depend on the scale): a placement at another zoom
   costs no path walk. The client measured these walks as the bulk of a placement. *)
type geom = { cum : float array; turns : (float * float) list }

let geom c =
  let cum = cumulative c.xs c.ys in
  { cum; turns = turns_with cum c.xs c.ys }

(* ---- The collision grid ---- *)

let cell = 64.

module Int_tbl = Hashtbl.Make (Int)

module Grid = struct
  (* Cells keyed by one integer (two would allocate a tuple per probe); keys of distinct
     cells may collide, which only costs a few more box tests. *)
  type t = (float * float * float * float) list Int_tbl.t

  let create () : t = Int_tbl.create 1024
  let key i j = (i lsl 24) lxor (j land 0xffffff)

  let hits (g : t) (x0, y0, x1, y1) =
    let i0 = int_of_float (Float.floor (x0 /. cell)) and i1 = int_of_float (Float.floor (x1 /. cell)) in
    let j0 = int_of_float (Float.floor (y0 /. cell)) and j1 = int_of_float (Float.floor (y1 /. cell)) in
    let rec cells i j =
      if i > i1 then false
      else if j > j1 then cells (i + 1) j0
      else
        match Int_tbl.find_opt g (key i j) with
        | Some l when List.exists (fun (a0, b0, a1, b1) -> a0 < x1 && x0 < a1 && b0 < y1 && y0 < b1) l -> true
        | _ -> cells i (j + 1)
    in
    cells i0 j0

  let add (g : t) ((x0, y0, x1, y1) as b) =
    for i = int_of_float (Float.floor (x0 /. cell)) to int_of_float (Float.floor (x1 /. cell)) do
      for j = int_of_float (Float.floor (y0 /. cell)) to int_of_float (Float.floor (y1 /. cell)) do
        let k = key i j in
        Int_tbl.replace g k (b :: Option.value (Int_tbl.find_opt g k) ~default:[])
      done
    done
end

(* ---- Placement ---- *)

(* A placement in progress: candidates are tried one at a time, in [order], so that the
   work can be cut anywhere and resumed (an attempt is never cut). *)
type run = {
  ppu : float;
  cands : candidate array;
  geoms : geom option array;  (** Shared with the chain: filled on first use. *)
  order : int array;
  mutable next : int;
  grid : Grid.t;
  same : (int * string, (float * float) list) Hashtbl.t;
  mutable out : placed list;
  prior : (int, float list) Hashtbl.t;
      (** Line labels: the positions (arc length, metres) they had at the step below,
          tried before the others. *)
}

let start ?(prior = Hashtbl.create 1) ~ppu cands geoms order =
  { ppu; cands; geoms; order; next = 0; grid = Grid.create (); same = Hashtbl.create 256; out = []; prior }

let too_close r c x y =
  c.repeat > 0.
  &&
  match Hashtbl.find_opt r.same (c.cls, c.text) with
  | None -> false
  | Some l -> List.exists (fun (a, b) -> Float.hypot (a -. x) (b -. y) < c.repeat) l

let take r i c ~x ~y ~s ~reversed boxes =
  List.iter (Grid.add r.grid) boxes;
  let k = (c.cls, c.text) in
  Hashtbl.replace r.same k ((x *. r.ppu, -.y *. r.ppu) :: Option.value (Hashtbl.find_opt r.same k) ~default:[]);
  r.out <- { cand = i; x; y; s; reversed; boxes } :: r.out

let attempt r i =
  let c = r.cands.(i) and ppu = r.ppu in
  let n = Array.length c.xs in
  if n = 0 || Array.length c.ys <> n || not (c.width > 0. && c.height > 0.) then ()
  else if not c.line || n < 2 then begin
    let x = c.xs.(0) *. ppu and y = -.c.ys.(0) *. ppu in
    let hw = (c.width /. 2.) +. c.padding and hh = (c.height /. 2.) +. c.padding in
    let b = (x -. hw, y -. hh, x +. hw, y +. hh) in
    if (not (Grid.hits r.grid b)) && not (too_close r c x y) then take r i c ~x:c.xs.(0) ~y:c.ys.(0) ~s:0. ~reversed:false [ b ]
  end
  else begin
    let g =
      match r.geoms.(i) with
      | Some g -> g
      | None ->
          let g = geom c in
          r.geoms.(i) <- Some g;
          g
    in
    (* Arc lengths in world pixels; points in metres, then pixels ([y] down). *)
    let at d =
      let x, y = point_at c.xs c.ys g.cum (d /. ppu) in
      (x *. ppu, -.y *. ppu)
    in
    let total = g.cum.(n - 1) *. ppu in
    let w = c.width +. (2. *. c.padding) in
    if total >= w then begin
      let mid = total /. 2. in
      let before = List.map (fun s -> s *. ppu) (Option.value (Hashtbl.find_opt r.prior i) ~default:[]) in
      (* One place only (no repeat, or a path too short to repeat): the first that
         works, a former one if any. *)
      let single = c.repeat <= 0. || total < 2. *. c.repeat in
      let anchors =
        before
        @
        if single then [ mid ]
        else begin
          let k = int_of_float (Float.floor ((mid -. (w /. 2.)) /. c.repeat)) in
          List.concat (List.init (k + 1) (fun j -> if j = 0 then [ mid ] else [ mid -. (float j *. c.repeat); mid +. (float j *. c.repeat) ]))
        end
      in
      let placed = ref false in
      List.iter
        (fun s ->
          let a = s -. (w /. 2.) and b = s +. (w /. 2.) in
          if a >= 0. && b <= total && not (single && !placed) then begin
            let inside =
              List.filter_map (fun (d, x) -> let d = d *. ppu in if d > a && d < b then Some (d, x) else None) g.turns
            in
            let total_turn = List.fold_left (fun t (_, x) -> t +. x) 0. inside in
            let window_ok =
              List.for_all
                (fun (d, _) ->
                  List.fold_left (fun t (e, x) -> if e >= d && e <= d +. c.height then t +. x else t) 0. inside
                  <= c.max_angle)
                inside
            in
            if window_ok && total_turn <= 2. *. c.max_angle then begin
              (* Boxes: squares of the text's height, every half height along it. *)
              let h = c.height +. (2. *. c.padding) in
              let m = max 1 (int_of_float (Float.ceil ((b -. a) /. (h /. 2.)))) in
              let boxes =
                List.init (m + 1) (fun k ->
                    let d = a +. ((b -. a) *. float k /. float m) in
                    let x, y = at d in
                    (x -. (h /. 2.), y -. (h /. 2.), x +. (h /. 2.), y +. (h /. 2.)))
              in
              let cx, cy = at s in
              if (not (List.exists (Grid.hits r.grid) boxes)) && not (too_close r c cx cy) then begin
                let x0, y0 = at a and x1, y1 = at b in
                let reversed = x1 < x0 || (x1 = x0 && y1 < y0) in
                placed := true;
                take r i c ~x:(cx /. ppu) ~y:(-.cy /. ppu) ~s:(s /. ppu) ~reversed boxes
              end
            end
          end)
        anchors
    end
  end

(* Runs until done or [continue ()] is false (asked after every attempt, never before
   the first, so that every call makes progress; asked every 16 attempts, slices of 4 ms
   ran to 8 to 14 in the pan benchmark, to 4 after); [true] when done. *)
let resume r ~continue =
  let n = Array.length r.order in
  let rec go () =
    if r.next >= n then true
    else begin
      attempt r r.order.(r.next);
      r.next <- r.next + 1;
      if r.next < n && not (continue ()) then false else go ()
    end
  in
  go ()

let result r = Array.of_list (List.rev r.out)

let sorted cands =
  let order = Array.init (Array.length cands) Fun.id in
  Array.stable_sort (fun i j -> compare_candidates cands.(i) cands.(j)) order;
  order

let place ~ppu cands =
  let r = start ~ppu cands (Array.make (Array.length cands) None) (sorted cands) in
  ignore (resume r ~continue:(fun () -> true) : bool);
  result r

(* ---- The chain ---- *)

let step = 0.25

type chain = {
  base : float;
  all : candidate array;
  zooms : (float * float) array;
  by_rank : int array;
  shared : geom option array;
  steps : (int, placed array) Hashtbl.t;  (** Steps [0 .. length - 1], boxes dropped. *)
  mutable current : run option;  (** Step [length steps], in progress. *)
}

let chain ~base cands zooms =
  if Array.length zooms <> Array.length cands then invalid_arg "Label_place.chain";
  {
    base;
    all = cands;
    zooms;
    by_rank = sorted cands;
    shared = Array.make (Array.length cands) None;
    steps = Hashtbl.create 16;
    current = None;
  }

let level ~base zoom = max 0 (int_of_float (Float.floor (((zoom -. base) /. step) +. 1e-9)))
let step_zoom ~base k = base +. (float k *. step)

(* Step [k]'s candidates, in the order they are tried: the point labels placed at step
   [k - 1] (by priority), then all the others by priority. Kept points first, because
   they surely fit again (their anchors only move apart). Kept line labels are not
   ahead of the rest: a place becoming eligible must not lose to a road name placed
   before it was (a village at its latest zoom hidden by a street at every step
   above). A line label tries first the places it had (their arc lengths in metres),
   then the usual ones: zooming in, it stays where it was unless a label of higher
   priority now needs the room. *)
let step_order c k =
  let z = step_zoom ~base:c.base k in
  let eligible i =
    let lo, hi = c.zooms.(i) in
    lo < z +. step && hi > z
  in
  let before = Array.make (Array.length c.all) false in
  let prior = Hashtbl.create 256 in
  if k > 0 then
    Array.iter
      (fun (p : placed) ->
        before.(p.cand) <- true;
        if c.all.(p.cand).line then
          Hashtbl.replace prior p.cand (p.s :: Option.value (Hashtbl.find_opt prior p.cand) ~default:[]))
      (Hashtbl.find c.steps (k - 1));
  (* In placement order (the list was built backwards). *)
  Hashtbl.filter_map_inplace (fun _ l -> Some (List.rev l)) prior;
  let ranked = Array.to_list c.by_rank in
  let group f = List.filter (fun i -> f i && eligible i) ranked in
  let points = group (fun i -> before.(i) && not c.all.(i).line)
  and rest = group (fun i -> not (before.(i) && not c.all.(i).line)) in
  (Array.of_list (points @ rest), prior)

let advance c k ~continue =
  (* [continue] is also asked before a step is begun once another was finished by this
     call: otherwise a call past its deadline went on through every step to [k], each
     with its candidates' order to sort out and a candidate tried. *)
  let finished = ref false in
  let rec go () =
    match Hashtbl.find_opt c.steps k with
    | Some p -> Some p
    | None when !finished && Option.is_none c.current && not (continue ()) -> None
    | None ->
        let d = Hashtbl.length c.steps in
        let r =
          match c.current with
          | Some r -> r
          | None ->
              let ppu = Mercator.pixels_per_unit ~zoom:(step_zoom ~base:c.base d) in
              let order, prior = step_order c d in
              let r = start ~prior ~ppu c.all c.shared order in
              c.current <- Some r;
              r
        in
        if resume r ~continue then begin
          Hashtbl.replace c.steps d (Array.map (fun (p : placed) -> { p with boxes = [] }) (result r));
          c.current <- None;
          finished := true;
          go ()
        end
        else None
  in
  if k < 0 then invalid_arg "Label_place.advance" else go ()

let computed c = Hashtbl.length c.steps

(* ---- Layout ---- *)

let ribbon ~ppu c p ~step =
  let n = Array.length c.xs in
  let wx = Array.map (fun x -> x *. ppu) c.xs and wy = Array.map (fun y -> -.y *. ppu) c.ys in
  let cum = cumulative wx wy in
  let s = p.s *. ppu and w = c.width and h = c.height in
  let tangent d =
    let x0, y0 = point_at wx wy cum (d -. (h /. 2.)) and x1, y1 = point_at wx wy cum (d +. (h /. 2.)) in
    let dx = x1 -. x0 and dy = y1 -. y0 in
    let l = Float.hypot dx dy in
    if l > 0. then (dx /. l, dy /. l)
    else
      let i = segment cum d in
      let dx = wx.(i) -. wx.(i - 1) and dy = wy.(i) -. wy.(i - 1) in
      let l = Float.max 1e-9 (Float.hypot dx dy) in
      (dx /. l, dy /. l)
  in
  ignore n;
  let k = max 1 (int_of_float (Float.ceil (w /. step))) in
  Array.init (k + 1) (fun j ->
      let t = w *. float j /. float k in
      let d = if p.reversed then s +. (w /. 2.) -. t else s -. (w /. 2.) +. t in
      let x, y = point_at wx wy cum d in
      let tx, ty = tangent d in
      let tx, ty = if p.reversed then (-.tx, -.ty) else (tx, ty) in
      { px = x /. ppu; py = -.y /. ppu; nx = -.ty; ny = tx; u = t /. w })
