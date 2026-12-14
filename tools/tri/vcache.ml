let fifo_misses ~cache ~nverts tris =
  (* [stamp.(v)]: the miss count before [v] was last fetched; it is still in the cache
     while fewer than [cache] fetches have followed. *)
  let stamp = Array.make nverts (-1) in
  let misses = ref 0 in
  Array.iter
    (fun v ->
      if stamp.(v) < 0 || !misses - stamp.(v) > cache then begin
        stamp.(v) <- !misses;
        incr misses
      end)
    tris;
  !misses

let last_tri_score = 0.75
let decay_power = 1.5
let valence_scale = 2.0
let valence_power = 0.5

let forsyth ?(cache = 32) ~nverts tris =
  if cache < 4 then invalid_arg "Vcache.forsyth: cache below 4";
  let nt = Array.length tris / 3 in
  (* Triangles of each vertex (CSR); the first [live.(v)] of its range are not drawn yet. *)
  let start = Array.make (nverts + 1) 0 in
  Array.iter (fun v -> start.(v + 1) <- start.(v + 1) + 1) tris;
  for v = 0 to nverts - 1 do
    start.(v + 1) <- start.(v + 1) + start.(v)
  done;
  let adj = Array.make (3 * nt) 0 and fill = Array.sub start 0 nverts in
  for t = 0 to nt - 1 do
    for i = 0 to 2 do
      let v = tris.((3 * t) + i) in
      adj.(fill.(v)) <- t;
      fill.(v) <- fill.(v) + 1
    done
  done;
  let live = Array.init nverts (fun v -> start.(v + 1) - start.(v)) in
  let pos = Array.make nverts (-1) in
  let score v =
    if live.(v) = 0 then -1.
    else begin
      let p = pos.(v) in
      let s =
        if p < 0 then 0.
        else if p < 3 then last_tri_score
        else (1. -. (float (p - 3) /. float (cache - 3))) ** decay_power
      in
      s +. (valence_scale *. (float live.(v) ** -.valence_power))
    end
  in
  let vs = Array.init nverts score in
  let tscore t =
    vs.(tris.(3 * t)) +. vs.(tris.((3 * t) + 1)) +. vs.(tris.((3 * t) + 2))
  in
  let ts = Array.init nt tscore in
  let drawn = Array.make nt false in
  let out = Array.make (3 * nt) 0 in
  let lru = Array.make (cache + 3) 0 and lru_n = ref 0 in
  let next = Array.make (cache + 3) 0 in
  let best_remaining () =
    let b = ref (-1) in
    for t = 0 to nt - 1 do
      if (not drawn.(t)) && (!b < 0 || ts.(t) > ts.(!b)) then b := t
    done;
    !b
  in
  let best = ref (if nt > 0 then best_remaining () else -1) in
  for k = 0 to nt - 1 do
    if !best < 0 then best := best_remaining ();
    let t = !best in
    drawn.(t) <- true;
    Array.blit tris (3 * t) out (3 * k) 3;
    (* The triangle off its vertices' live lists. *)
    for i = 0 to 2 do
      let v = tris.((3 * t) + i) in
      let s = start.(v) in
      let last = s + live.(v) - 1 in
      (* Within the live range: a degenerate triangle holds [v] twice, and is listed
         twice. *)
      let j = ref s in
      while adj.(!j) <> t do
        incr j
      done;
      adj.(!j) <- adj.(last);
      adj.(last) <- t;
      live.(v) <- live.(v) - 1
    done;
    (* The LRU model: the triangle's vertices first, then the others in order. *)
    let m = ref 0 in
    let add v =
      let seen = ref false in
      for i = 0 to !m - 1 do
        if next.(i) = v then seen := true
      done;
      if not !seen then begin
        next.(!m) <- v;
        incr m
      end
    in
    for i = 0 to 2 do
      add tris.((3 * t) + i)
    done;
    for i = 0 to !lru_n - 1 do
      if !m < cache + 3 then add lru.(i)
    done;
    (* Evicted: the old entries beyond [cache] in the new order, or not in it at all. *)
    for i = 0 to !lru_n - 1 do
      let v = lru.(i) in
      pos.(v) <- -1
    done;
    let kept = min !m cache in
    for i = 0 to kept - 1 do
      pos.(next.(i)) <- i
    done;
    let touched = Array.sub lru 0 !lru_n in
    Array.blit next 0 lru 0 kept;
    lru_n := kept;
    Array.iter (fun v -> vs.(v) <- score v) touched;
    for i = 0 to kept - 1 do
      let v = lru.(i) in
      vs.(v) <- score v
    done;
    (* Scores of the triangles of the vertices whose score changed; the best among those
       of the cached vertices. *)
    let update v =
      for j = start.(v) to start.(v) + live.(v) - 1 do
        let u = adj.(j) in
        ts.(u) <- tscore u
      done
    in
    Array.iter update touched;
    for i = 0 to kept - 1 do
      update lru.(i)
    done;
    best := -1;
    for i = 0 to kept - 1 do
      let v = lru.(i) in
      for j = start.(v) to start.(v) + live.(v) - 1 do
        let u = adj.(j) in
        if !best < 0 || ts.(u) > ts.(!best) then best := u
      done
    done
  done;
  out
