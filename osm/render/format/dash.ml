open Bigarray

let arc_lengths (xy : Map_pack.float32s) ~first ~count (out : Map_pack.float32s)
    ~pos =
  if
    first < 0 || count < 0 || pos < 0
    || 2 * (first + count) > Array1.dim xy
    || 2 * (pos + count) > Array1.dim out
  then invalid_arg "Dash.arc_lengths";
  (* [start]: the first point of the current polyline (relative to [first]); [s] its
     length so far. *)
  let start = ref 0 and s = ref 0. and px = ref 0. and py = ref 0. in
  let close stop =
    let l = !s in
    for i = !start to stop - 1 do
      Array1.unsafe_set out ((2 * (pos + i)) + 1) l
    done
  in
  for i = 0 to count - 1 do
    let x = Array1.unsafe_get xy (2 * (first + i))
    and y = Array1.unsafe_get xy ((2 * (first + i)) + 1) in
    if Map_pack.is_break x then begin
      close i;
      Array1.unsafe_set out (2 * (pos + i)) 0.;
      Array1.unsafe_set out ((2 * (pos + i)) + 1) 0.;
      start := i + 1;
      s := 0.
    end
    else begin
      if i > !start then begin
        let dx = x -. !px and dy = y -. !py in
        s := !s +. Float.sqrt ((dx *. dx) +. (dy *. dy))
      end;
      Array1.unsafe_set out (2 * (pos + i)) !s;
      px := x;
      py := y
    end
  done;
  close count

let step_zoom zoom = Float.round zoom
let scale ~zoom = Float.pow 2. (zoom -. step_zoom zoom)

let lengths (d : Map_pack.dash) ~width =
  ( Float.max d.dash_px (d.dash_w *. width),
    Float.max d.gap_px (d.gap_w *. width) )

let pattern (d : Map_pack.dash) ~width ~dpr ~zoom =
  let dash, gap =
    if d.dash_w =. 0. && d.gap_w =. 0. then (d.dash_px, d.gap_px)
    else lengths d ~width:(width (step_zoom zoom))
  in
  ((dash +. gap) *. dpr *. scale ~zoom, dash /. (dash +. gap))

(* As the shader: floor (x + 0.5) for the rounding. *)
let fitted ~period ~length =
  if length <. 1e-3 then period
  else length /. Float.max 1. (Float.floor ((length /. period) +. 0.5))

let clamp01 x = Float.min 1. (Float.max 0. x)

let coverage ~period ~fraction ~round ~half_width u =
  let k = Float.abs (u -. (period *. Float.floor ((u /. period) +. 0.5))) in
  let hd = 0.5 *. fraction *. period in
  if round then clamp01 (half_width +. 0.5 -. Float.max 0. (k -. hd))
  else clamp01 (hd -. k +. 0.5)
