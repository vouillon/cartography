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

(* The points are rounded to 0.1 unit, but the faces at the foot of a dome are hardly wider
   seen from above: what this may change in the distance of a corner to the first edge. *)
let rounding = 0.3

(* [Float.hypot] is a call to JavaScript. *)
let length x y = Float.sqrt ((x *. x) +. (y *. y))

(* Under a centimetre. *)
let cell v = Float.to_int (Float.round (v *. 128.))
let hash x y = cell x * 73856093 lxor (cell y * 19349663) land max_int

(* The points are numbered from 0, group after group ([o] below). Plain arrays, and lists
   of points chained by number: at a dense place, a chunk has thousands of corners. *)
let corners ~get ~ground groups =
  let total = List.fold_left (fun n g -> n + g.count) 0 groups in
  let xs = Array.make total 0. and ys = Array.make total 0. in
  let rise = Array.make total 1. in
  let nx = Array.make total 0. and ny = Array.make total 0. in
  let nz = Array.make total 1. in
  (* Of a face completed by the wall under one of its sides ([both] below). *)
  let completed = Bytes.make total '\000' in
  (* The length of [nx, ny], the same for a face. *)
  let across = Array.make total 0. in
  let rec power n = if n >= total then n else power (2 * n) in
  let mask = power 16 - 1 in
  (* The last corner with this hash, and before each the previous one, or -1. *)
  let last = Array.make (mask + 1) (-1) and before = Array.make total (-1) in
  let ring g lo hi =
    if hi - lo >= 3 && not g.flat then begin
      let x0 = xs.(lo) and y0 = ys.(lo) in
      let dx = xs.(lo + 1) -. x0 and dy = ys.(lo + 1) -. y0 in
      let l = length dx dy in
      if l >. 0. then begin
        let ux = -.dy /. l and uy = dx /. l in
        let low = ref infinity and high = ref neg_infinity in
        for o = lo to hi - 1 do
          let h = ((xs.(o) -. x0) *. ux) +. ((ys.(o) -. y0) *. uy) in
          if h <. !low then low := h;
          if h >. !high then high := h
        done;
        (* Whichever way around the ring goes. *)
        let turned = -. !low >. !high in
        let side = if turned then -1. else 1. in
        let from = if turned then -. !high else !low
        and upto = if turned then -. !low else !high in
        let run = Float.max 1e-3 (upto -. from) in
        let k = (g.top -. g.base) /. (run *. ground) in
        let n = Float.sqrt (1. +. (k *. k)) in
        let fx = -.k *. (side *. ux) /. n
        and fy = -.k *. (side *. uy) /. n
        and fz = 1. /. n in
        let f = length fx fy in
        let height o =
          side *. (((xs.(o) -. x0) *. ux) +. ((ys.(o) -. y0) *. uy))
        in
        (* The first corners at the top, up to the last one, or -1: those of a face of a
           dome are level, or it would leave a hole below the next ones. The last point
           is the first one again. *)
        let upper =
          if
            hi - lo = 5
            && Float.abs (height (lo + 2) -. height (lo + 3)) <=. rounding
          then lo + 2
          else -1
        in
        (* Of a face so narrow that a corner was rounded to the one below, the corner that
           stands for both: at the top, for the wall under its side closes the rest. *)
        let both =
          if hi - lo = 4 && run <=. rounding then begin
            let far o =
              length (xs.(o) -. xs.(lo + 2)) (ys.(o) -. ys.(lo + 2))
            in
            let d = far (lo + 1) -. far lo in
            if d >. 0.5 *. l then lo + 1 else if d <. -0.5 *. l then lo else -1
          end
          else -1
        in
        (* Those about as low as the foot are at the foot, and so at the top: the next
           piece of the slope starts there. *)
        let close = Float.min rounding (0.25 *. run) in
        let level h =
          if h -. from <=. close then 0.
          else if upto -. h <=. close then 1.
          else (h -. from) /. run
        in
        if both >= 0 then Bytes.fill completed lo (hi - lo) '\001';
        for o = lo to hi - 1 do
          let x = xs.(o) and y = ys.(o) in
          (* The last point is the first one. *)
          let c = if o = hi - 1 && o > lo + 2 then lo else o in
          rise.(o) <-
            (if c = both || (both >= 0 && c = lo + 2) then 1.
             else if upper < 0 then level (height o)
             else if c < upper then 0.
             else 1.);
          nx.(o) <- fx;
          ny.(o) <- fy;
          nz.(o) <- fz;
          across.(o) <- f;
          let c = hash x y land mask in
          before.(o) <- last.(c);
          last.(c) <- o
        done
      end
    end
  in
  ignore
    (List.fold_left
       (fun at g ->
         let start = ref at in
         for o = at to at + g.count do
           let ends =
             o = at + g.count
             ||
             let i = 2 * (g.first + o - at) in
             let x = get i in
             xs.(o) <- x;
             ys.(o) <- get (i + 1);
             Map_pack.is_break x
           in
           if ends then begin
             ring g !start o;
             start := o + 1
           end
         done;
         at + g.count)
       0 groups);
  let out = Bytes.make (4 * total) (Char.chr 255) in
  let byte o v =
    Bytes.unsafe_set out o
      (Char.unsafe_chr
         (max 0 (min 255 (Float.to_int (Float.round (255. *. v))))))
  in
  ignore
    (List.fold_left
       (fun at g ->
         for o = at to at + g.count - 1 do
           let px = xs.(o) and py = ys.(o) in
           if not (Map_pack.is_break px) then begin
             let x = nx.(o) and y = ny.(o) in
             let sx = ref 0. and sy = ref 0. and sz = ref 0. in
             let found = ref false in
             if not g.flat then begin
               let a = across.(o) in
               let i = ref last.(hash px py land mask) in
               while !i >= 0 do
                 let j = !i in
                 if xs.(j) =. px && ys.(j) =. py then begin
                   let x' = nx.(j) and y' = ny.(j) in
                   let b = across.(j) in
                   if
                     a *. b >. 0.
                     && (x *. x') +. (y *. y') >=. round_from *. a *. b
                   then begin
                     found := true;
                     sx := !sx +. x';
                     sy := !sy +. y';
                     sz := !sz +. nz.(j)
                   end
                 end;
                 i := before.(j)
               done
             end;
             if not !found then begin
               sx := x;
               sy := y;
               sz := nz.(o)
             end;
             let n =
               Float.max 1e-6
                 (Float.sqrt ((!sx *. !sx) +. (!sy *. !sy) +. (!sz *. !sz)))
             in
             byte (4 * o) rise.(o);
             byte ((4 * o) + 1) (0.5 +. (0.5 *. !sx /. n));
             byte ((4 * o) + 2) (0.5 +. (0.5 *. !sy /. n));
             (* Below the middle, for the light of that wall. *)
             byte
               ((4 * o) + 3)
               (if Char.equal (Bytes.get completed o) '\001' then
                  Float.min (127. /. 255.) (0.5 -. (0.5 *. !sz /. n))
                else 0.5 +. (0.5 *. !sz /. n))
           end
         done;
         at + g.count)
       0 groups);
  out
