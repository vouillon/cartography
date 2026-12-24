open Map_format

type group = {
  first : int;
  count : int;
  base : float;
  top : float;
  flat : bool;
}

(* The faces around a corner are lit as one round surface when they look about the same way
   from above, as those of a cone of 9 sides or more, whatever their slopes: those of a
   dome differ from a ring to the next. The sides of a square or an octagon do not. *)
let round_from = Float.cos (42. *. Float.pi /. 180.)

let round (x, y) (x', y') =
  let a = Float.hypot x y and b = Float.hypot x' y' in
  a *. b >. 0. && (x *. x') +. (y *. y') >=. round_from *. a *. b

module Corner = Hashtbl.Make (struct
  type t = float * float

  let equal (x, y) (x', y') = Float.equal x x' && Float.equal y y'

  let hash (x, y) =
    (* Under a centimetre. *)
    let i v = Float.to_int (Float.round (v *. 128.)) in
    i x * 73856093 lxor (i y * 19349663) land max_int
end)

let corners ~get ~ground groups =
  let total = List.fold_left (fun n g -> n + g.count) 0 groups in
  let rise = Array.make total 1. in
  let nx = Array.make total 0. and ny = Array.make total 0. in
  let nz = Array.make total 1. in
  let around = Corner.create (max 16 total) in
  let ring g at lo hi =
    (* Points [lo] to [hi - 1] of the chunk; [at]: where its first point goes. *)
    if hi - lo >= 3 && not g.flat then begin
      let x i = get (2 * i) and y i = get ((2 * i) + 1) in
      let x0 = x lo and y0 = y lo in
      let dx = x (lo + 1) -. x0 and dy = y (lo + 1) -. y0 in
      let l = Float.hypot dx dy in
      if l >. 0. then begin
        let ux = -.dy /. l and uy = dx /. l in
        let h i = ((x i -. x0) *. ux) +. ((y i -. y0) *. uy) in
        let low = ref infinity and high = ref neg_infinity in
        for i = lo to hi - 1 do
          low := Float.min !low (h i);
          high := Float.max !high (h i)
        done;
        (* Whichever way around the ring goes. *)
        let side = if -. !low >. !high then -1. else 1. in
        let ux = side *. ux and uy = side *. uy in
        let h i = side *. h i in
        let low = if side >. 0. then !low else -. !high
        and high = if side >. 0. then !high else -. !low in
        let run = Float.max 1e-3 (high -. low) in
        let k = (g.top -. g.base) /. (run *. ground) in
        let n = Float.sqrt (1. +. (k *. k)) in
        let fx = -.k *. ux /. n and fy = -.k *. uy /. n and fz = 1. /. n in
        for i = lo to hi - 1 do
          let o = at + i - g.first in
          rise.(o) <- (h i -. low) /. run;
          nx.(o) <- fx;
          ny.(o) <- fy;
          nz.(o) <- fz;
          let key = (x i, y i) in
          Corner.replace around key
            ((fx, fy, fz)
            :: Option.value (Corner.find_opt around key) ~default:[])
        done
      end
    end
  in
  let each_ring f =
    ignore
      (List.fold_left
         (fun at g ->
           let start = ref g.first in
           for i = g.first to g.first + g.count do
             if i = g.first + g.count || Map_pack.is_break (get (2 * i)) then begin
               f g at !start i;
               start := i + 1
             end
           done;
           at + g.count)
         0 groups)
  in
  each_ring ring;
  let out = Bytes.make (4 * total) (Char.chr 255) in
  let byte o v =
    Bytes.set out o
      (Char.chr (max 0 (min 255 (Float.to_int (Float.round (255. *. v))))))
  in
  each_ring (fun g at lo hi ->
      for i = lo to hi - 1 do
        let o = at + i - g.first in
        let x = nx.(o) and y = ny.(o) and z = nz.(o) in
        let sx, sy, sz =
          match Corner.find_opt around (get (2 * i), get ((2 * i) + 1)) with
          | Some l when not g.flat ->
              List.fold_left
                (fun (sx, sy, sz) (x', y', z') ->
                  if round (x, y) (x', y') then (sx +. x', sy +. y', sz +. z')
                  else (sx, sy, sz))
                (0., 0., 0.) l
          | _ -> (x, y, z)
        in
        let n =
          Float.max 1e-6 (Float.sqrt ((sx *. sx) +. (sy *. sy) +. (sz *. sz)))
        in
        byte (4 * o) rise.(o);
        byte ((4 * o) + 1) (0.5 +. (0.5 *. sx /. n));
        byte ((4 * o) + 2) (0.5 +. (0.5 *. sy /. n));
        byte ((4 * o) + 3) (0.5 +. (0.5 *. sz /. n))
      done);
  out
