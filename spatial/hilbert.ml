(* The classic iterative conversion between (x, y) and the distance along
   the curve, rotating the quadrant at each level. *)

let rotate n x y rx ry =
  if ry = 0 then begin
    let x, y = if rx = 1 then (n - 1 - x, n - 1 - y) else (x, y) in
    (y, x)
  end
  else (x, y)

let key_reference ~order x y =
  if order < 1 || order > 31 then invalid_arg "Hilbert.key: order";
  let n = 1 lsl order in
  if x < 0 || x >= n || y < 0 || y >= n then invalid_arg "Hilbert.key: coordinates";
  let rec go s x y d =
    if s = 0 then d
    else
      let rx = if x land s <> 0 then 1 else 0 and ry = if y land s <> 0 then 1 else 0 in
      let x, y = rotate n x y rx ry in
      go (s / 2) x y (d + (s * s * (3 * rx lxor ry)))
  in
  go (n / 2) x y 0

(* The same, a few bits at a time. The rotations of [key_reference] only ever swap the
   coordinates and complement them (all their bits: only the lower ones matter
   afterwards), so the coordinates seen at a level are the input's, transformed by one of
   four states: bit 0 swapped, bit 1 complemented (the two commute). [step state bx by]:
   the digit of input bits [bx], [by] at a level, and the next state. *)
let step state bx by =
  let bx, by = if state land 2 <> 0 then (bx lxor 1, by lxor 1) else (bx, by) in
  let cx, cy = if state land 1 <> 0 then (by, bx) else (bx, by) in
  let digit = (3 * cx) lxor cy in
  (* [rotate]: swapped when [cy] is 0, also complemented when [cx] is 1. *)
  let h = if cy = 1 then 0 else if cx = 1 then 3 else 1 in
  (digit, state lxor h)

(* For 4 levels at once: [table.((state lsl 8) lor (x4 lsl 4) lor y4)] holds the 8 bits
   of digits (high level first) shifted left by 2, and the next state. *)
let table =
  Array.init 1024 (fun i ->
      let state = i lsr 8 and x4 = (i lsr 4) land 15 and y4 = i land 15 in
      let rec go level state d =
        if level < 0 then (d lsl 2) lor state
        else
          let digit, state = step state ((x4 lsr level) land 1) ((y4 lsr level) land 1) in
          go (level - 1) state ((d lsl 2) lor digit)
      in
      go 3 state 0)

let key ~order x y =
  if order < 1 || order > 31 then invalid_arg "Hilbert.key: order";
  let n = 1 lsl order in
  if x < 0 || x >= n || y < 0 || y >= n then invalid_arg "Hilbert.key: coordinates";
  (* The top [order mod 4] levels one at a time, then 4 at a time. *)
  let d = ref 0 and state = ref 0 and level = ref (order - 1) in
  while (!level + 1) land 3 <> 0 do
    let digit, s = step !state ((x lsr !level) land 1) ((y lsr !level) land 1) in
    d := (!d lsl 2) lor digit;
    state := s;
    decr level
  done;
  while !level >= 0 do
    let shift = !level - 3 in
    let e =
      Array.unsafe_get table
        ((!state lsl 8) lor (((x lsr shift) land 15) lsl 4) lor ((y lsr shift) land 15))
    in
    d := (!d lsl 8) lor (e lsr 2);
    state := e land 3;
    level := !level - 4
  done;
  !d

let coords ~order d =
  let n = 1 lsl order in
  let rec go s t x y =
    if s >= n then (x, y)
    else
      let rx = 1 land (t / 2) in
      let ry = 1 land (t lxor rx) in
      let x, y = rotate s x y rx ry in
      go (s * 2) (t / 4) (x + (s * rx)) (y + (s * ry))
  in
  go 1 d 0 0

(* Longitude in [-1.8e9, 1.8e9] is halved to fit 31 bits; latitude in
   [-9e8, 9e8] already does once shifted. *)
let of_lon_lat lon lat = key ~order:31 ((lon + 1_800_000_000) / 2) (lat + 900_000_000)

let expr x y =
  Engine.E.func2 "hilbert" Engine.Type.int Engine.Type.int Engine.Type.int of_lon_lat x y
