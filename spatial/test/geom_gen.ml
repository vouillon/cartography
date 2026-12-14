(* Random geometry for the property tests. Generators are plain functions of
   a [Random.State.t], so they are also QCheck generators. *)

let pi = Float.pi
let int_in st lo hi = lo + Random.State.full_int st (hi - lo + 1)

(* A star-shaped ring around (cx, cy): n vertices at increasing angles (each
   jittered within 40% of the angular step) and radii in [rmin, rmax], CCW.
   Angular gaps stay below 1.4 * 2pi/n < pi, so the ring is simple, and for
   n >= 8 it contains the disk of radius 0.8 * rmin around the centre. *)
let star st ~cx ~cy ~rmin ~rmax ~n =
  let step = 2. *. pi /. float_of_int n in
  let pts =
    List.init n (fun i ->
        let a = (float_of_int i +. (0.4 *. Random.State.float st 1.)) *. step in
        let r = float_of_int (int_in st rmin rmax) in
        ( cx + Float.to_int (Float.round (r *. cos a)),
          cy + Float.to_int (Float.round (r *. sin a)) ))
  in
  (* Rounding may create duplicates for tiny radii: remove them. *)
  let rec dedup = function
    | a :: (b :: _ as rest) -> if a = b then dedup rest else a :: dedup rest
    | l -> l
  in
  let pts = dedup pts in
  match (pts, List.rev pts) with
  | first :: _, last :: rest_rev when first = last -> List.rev rest_rev
  | _ -> pts

(* A large, locally smooth ring (like a coastline or a lake): a circle with
   low-frequency bumps and a little noise, CCW. Simple as long as the noise
   is small against the vertex spacing; angles are strictly increasing. *)
let wobbly st ~cx ~cy ~r ~n =
  let step = 2. *. pi /. float_of_int n in
  let phase = Random.State.float st 6. in
  List.init n (fun i ->
      let a = float_of_int i *. step in
      let rr =
        float_of_int r
        *. (1.
           +. (0.2 *. sin ((5. *. a) +. phase))
           +. (0.05 *. sin (37. *. a))
           +. (0.2 *. step *. (Random.State.float st 1. -. 0.5)))
      in
      ( cx + Float.to_int (Float.round (rr *. cos a)),
        cy + Float.to_int (Float.round (rr *. sin a)) ))

(* A polygon (outer CCW, holes CW): a star outer ring plus holes, each a
   star inside its own cell of a grid inscribed in the safe disk, so holes
   are disjoint and inside the outer ring. Also returns, for each hole, its
   centre and inner safe radius (to put islands in). *)
let polygon_with_holes st ~cx ~cy ~size ~max_holes =
  let n = int_in st 8 40 in
  let rmin = size / 2 and rmax = size in
  let outer = star st ~cx ~cy ~rmin ~rmax ~n in
  let safe = 0.8 *. float_of_int rmin *. 0.98 in
  let side = safe *. sqrt 2. in
  let g = int_in st 1 3 in
  let cell = side /. float_of_int g in
  let holes = ref [] in
  if max_holes > 0 then
    for i = 0 to g - 1 do
      for j = 0 to g - 1 do
        if List.length !holes < max_holes && Random.State.bool st then begin
          let hx =
            cx
            + Float.to_int ((-.side /. 2.) +. ((float_of_int i +. 0.5) *. cell))
          in
          let hy =
            cy
            + Float.to_int ((-.side /. 2.) +. ((float_of_int j +. 0.5) *. cell))
          in
          let hr = Float.to_int (cell *. 0.4) in
          if hr >= 20 then begin
            let hn = int_in st 8 16 in
            let h = star st ~cx:hx ~cy:hy ~rmin:(hr / 2) ~rmax:hr ~n:hn in
            holes := (List.rev h, (hx, hy, hr / 2)) :: !holes
          end
        end
      done
    done;
  (outer, List.rev !holes)

let simple_polygon st ~size ~max_holes =
  let outer, holes =
    polygon_with_holes st ~cx:(int_in st (-1000) 1000)
      ~cy:(int_in st (-1000) 1000) ~size ~max_holes
  in
  outer :: List.map fst holes

(* A random polyline: a random walk. *)
let walk st ~n ~step ~x0 ~y0 =
  let x = ref x0 and y = ref y0 in
  List.init n (fun _ ->
      x := !x + int_in st (-step) step;
      y := !y + int_in st (-step) step;
      (!x, !y))

let shuffle st a =
  for i = Array.length a - 1 downto 1 do
    let j = Random.State.int st (i + 1) in
    let t = a.(i) in
    a.(i) <- a.(j);
    a.(j) <- t
  done

(* Canonical form of a ring up to rotation: start at the smallest vertex. *)
let canon_ring r =
  let a = Array.of_list r in
  let n = Array.length a in
  if n = 0 then []
  else begin
    let m = ref 0 in
    Array.iteri (fun i p -> if compare p a.(!m) < 0 then m := i) a;
    List.init n (fun i -> a.((!m + i) mod n))
  end

let canon_polygon = function
  | [] -> []
  | outer :: holes ->
      canon_ring outer :: List.sort compare (List.map canon_ring holes)

let canon_polygons ps = List.sort compare (List.map canon_polygon ps)
