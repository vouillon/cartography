type piece = { metres : float; slope : float }

let kind_code = function Profile.Ground -> 0 | Bridge -> 1 | Level -> 2
let kind_of_code = function 0 -> Profile.Ground | 1 -> Bridge | _ -> Level
let step_m = 20.
let along_m = 60.

(* Beyond, the ground is not that of a road or a path: the edge of a cliff, a wall. *)
let steepest = 0.4

(* ---- The profile of an edge ---- *)

(* Per-domain scratch buffers for [sample] and [average] to avoid per-edge allocations. *)
type scratch = {
  mutable at : floatarray;
  mutable heights : floatarray;
  mutable off : floatarray;
  mutable ext : floatarray;
  mutable weights : floatarray;
}

let scratch_key =
  Domain.DLS.new_key (fun () ->
      {
        at = Float.Array.make 64 0.;
        heights = Float.Array.make 64 0.;
        off = Float.Array.make 64 0.;
        ext = Float.Array.make 128 0.;
        weights = Float.Array.make 32 0.;
      })

let ensure_fa (a : floatarray) need =
  if Float.Array.length a >= need then a
  else
    let cap = ref (max 64 (Float.Array.length a)) in
    while !cap < need do
      cap := !cap * 2
    done;
    Float.Array.make !cap 0.

(* The heights from [a] to [b] averaged along the edge, with a Gaussian. Both ends keep
   theirs, and so does a constant slope: what is averaged is the distance to the straight
   line between the ends, continued beyond them with the opposite sign. *)
let average (sc : scratch) (heights : floatarray) a b ~step =
  let n = b - a in
  if n > 1 then begin
    let ha = Float.Array.unsafe_get heights a in
    let dh = Float.Array.unsafe_get heights b -. ha in
    let inv_n = 1. /. float n in
    let off = ensure_fa sc.off (n + 1) in
    sc.off <- off;
    for i = 0 to n do
      Float.Array.unsafe_set off i
        (Float.Array.unsafe_get heights (a + i)
        -. (ha +. (float i *. inv_n *. dh)))
    done;
    let r = Float.to_int (Float.ceil (3. *. along_m /. step)) in
    let weights = ensure_fa sc.weights (r + 1) in
    sc.weights <- weights;
    let scale = step /. along_m in
    let sum_w = ref 0. in
    for k = 0 to r do
      let x = float k *. scale in
      let w = exp (-0.5 *. (x *. x)) in
      Float.Array.unsafe_set weights k w;
      sum_w := !sum_w +. w
    done;
    let total = (2. *. !sum_w) -. Float.Array.unsafe_get weights 0 in
    let inv_total = 1. /. total in
    let period = 2 * n in
    let at i =
      let i = ((i mod period) + period) mod period in
      if i <= n then Float.Array.unsafe_get off i
      else -.Float.Array.unsafe_get off (period - i)
    in
    (* Pre-pad [ext] with [r] reflected samples on each side so the O(n*r)
       convolution loop needs zero [mod] divisions or bounds checks. *)
    let ext = ensure_fa sc.ext (n + (2 * r) + 1) in
    sc.ext <- ext;
    for i = 0 to n do
      Float.Array.unsafe_set ext (r + i) (Float.Array.unsafe_get off i)
    done;
    for k = 1 to r do
      Float.Array.unsafe_set ext (r - k) (at (-k));
      Float.Array.unsafe_set ext (r + n + k) (at (n + k))
    done;
    for i = 1 to n - 1 do
      let c = r + i in
      let sum = ref (Float.Array.unsafe_get ext c) in
      for k = 1 to r do
        sum :=
          !sum
          +. Float.Array.unsafe_get weights k
             *. (Float.Array.unsafe_get ext (c - k)
                +. Float.Array.unsafe_get ext (c + k))
      done;
      Float.Array.unsafe_set heights (a + i)
        (ha +. (float i *. inv_n *. dh) +. (!sum *. inv_total))
    done
  end

let sample_into (sc : scratch) ~height ~lons ~lats ~source ~target ~count =
  let len = Array.length lons in
  let at = ensure_fa sc.at len in
  sc.at <- at;
  Float.Array.unsafe_set at 0 0.;
  for i = 1 to len - 1 do
    Float.Array.unsafe_set at i
      (Float.Array.unsafe_get at (i - 1)
      +. Geo.distance_m
           (Array.unsafe_get lons (i - 1))
           (Array.unsafe_get lats (i - 1))
           (Array.unsafe_get lons i) (Array.unsafe_get lats i))
  done;
  let total_d = Float.Array.unsafe_get at (len - 1) in
  let heights = ensure_fa sc.heights (count + 1) in
  sc.heights <- heights;
  Float.Array.unsafe_set heights 0 source;
  Float.Array.unsafe_set heights count target;
  let inv_count = 1. /. float count in
  let k = ref 0 in
  for i = 1 to count - 1 do
    let d = total_d *. float i *. inv_count in
    while !k < len - 2 && Float.Array.unsafe_get at (!k + 1) <. d do
      incr k
    done;
    let a = !k in
    let at_a = Float.Array.unsafe_get at a in
    let seg = Float.Array.unsafe_get at (a + 1) -. at_a in
    let q = if seg <=. 0. then 0. else (d -. at_a) /. seg in
    let la = Array.unsafe_get lons a in
    let dlon = Array.unsafe_get lons (a + 1) - la in
    let dlon =
      if dlon > 1_800_000_000 then dlon - 3_600_000_000
      else if dlon < -1_800_000_000 then dlon + 3_600_000_000
      else dlon
    in
    let lon = la + Float.to_int (Float.round (q *. float dlon)) in
    let lon =
      if lon > 1_800_000_000 then lon - 3_600_000_000
      else if lon < -1_800_000_000 then lon + 3_600_000_000
      else lon
    in
    let lat_a = Array.unsafe_get lats a in
    let lat =
      lat_a
      + Float.to_int
          (Float.round (q *. float (Array.unsafe_get lats (a + 1) - lat_a)))
    in
    Float.Array.unsafe_set heights i (height ~lon ~lat)
  done;
  heights

type profile = { metres : float; slopes : floatarray }

let empty_profile = { metres = 0.; slopes = Float.Array.make 0 0. }

let profile_of_edge ~height (kind : Profile.slope) ~length_dm ~lons ~lats
    ~source ~target =
  let length = float length_dm /. 10. in
  let count =
    match kind with
    | Profile.Level -> 0
    | Bridge -> 1
    | Ground -> Float.to_int (Float.ceil (length /. step_m))
  in
  if length_dm = 0 || count = 0 then empty_profile
  else begin
    let sc = Domain.DLS.get scratch_key in
    let heights = sample_into sc ~height ~lons ~lats ~source ~target ~count in
    let known i = not (Float.is_nan (Float.Array.unsafe_get heights i)) in
    let metres = length /. float count in
    let a = ref 0 in
    while !a < count do
      let b = ref (!a + 1) in
      if known !a && known !b then begin
        while !b < count && known (!b + 1) do
          incr b
        done;
        average sc heights !a !b ~step:metres;
        a := !b
      end
      else incr a
    done;
    let slopes = Float.Array.make count 0. in
    for i = 0 to count - 1 do
      let h0 = Float.Array.unsafe_get heights i
      and h1 = Float.Array.unsafe_get heights (i + 1) in
      if (not (Float.is_nan h0)) && not (Float.is_nan h1) then begin
        let s = (h1 -. h0) /. metres in
        Float.Array.unsafe_set slopes i
          (Float.max (-.steepest) (Float.min steepest s))
      end
    done;
    { metres; slopes }
  end

let pieces ~height kind ~length_dm ~lons ~lats ~source ~target =
  let { metres; slopes } =
    profile_of_edge ~height kind ~length_dm ~lons ~lats ~source ~target
  in
  List.init (Float.Array.length slopes) (fun i ->
      { metres; slope = Float.Array.unsafe_get slopes i })

(* ---- On foot ---- *)

(* The minutes per kilometre of the Swiss hiking network (Schweizer Wanderwege, the time on
   its signposts; map.geo.admin.ch has the same), a polynomial of the slope in tenths,
   valid up to 40%. Only its shape is used, as the flat has its own speed, 4.5 km/h
   rather than 4.2. At 10, 20 and 30% up it takes 1.40, 2.27 and 3.42 times as long;
   Tobler's function 1.42, 2.01 and 2.86, but it lets one climb 530 m an hour, against
   440 here and 300 for DIN 33466 (1.83, 3.17 and 4.50), made for long walks in
   mountains. *)
let swiss =
  Float.Array.of_list
    [
      14.271;
      3.6992;
      2.5922;
      -1.4384;
      0.32105;
      0.81542;
      -0.090261;
      -0.20757;
      0.010192;
      0.028588;
      -0.00057466;
      -0.0021842;
      1.5176e-5;
      8.6894e-5;
      -1.3584e-7;
      -1.4026e-6;
    ]

let[@inline always] foot_factor slope =
  let s = 10. *. slope in
  let acc = ref 0. in
  for i = 15 downto 0 do
    acc := (!acc *. s) +. Float.Array.unsafe_get swiss i
  done;
  !acc /. Float.Array.unsafe_get swiss 0

(* 4.5 km/h: speeds are in tenths of km/h. *)
let walk = 45

(* Of steps, rough ground and paths by their sac_scale, which are slower already because
   they are steep: the slower of the two, not both. *)
let foot_pace ~speed slope =
  let pace = 36. /. float walk *. foot_factor slope in
  if speed >= walk then pace *. float walk /. float speed
  else Float.max pace (36. /. float speed)

(* ---- By bicycle ---- *)

(* An ordinary rider: 85 kg with the bicycle, 75 W at the wheel on the flat and 160 from
   4% up, as one pushes harder there (Parkin and Rotheram, 2010: some 150 W on the flat and 250
   uphill for people riding to work); coasting from 3% down. Air: density 1.2, drag area 0.55 m2 (upright).
   BRouter has 90 kg, 100 W everywhere and 0.225 m2 (RoutingContext.java). *)
let weight = 85. *. 9.81
let flat_watts = 75.
let climb_watts = 160.
let air = 0.5 *. 1.2 *. 0.55

let watts slope =
  if slope >=. 0. then
    flat_watts +. ((climb_watts -. flat_watts) *. Float.min 1. (slope /. 0.04))
  else flat_watts *. Float.max 0. (1. +. (slope /. 0.03))

(* The speed at which the power balances the climb, the ground and the air. *)
let balance ~rolling slope =
  let force = weight *. (Float.sin (Float.atan slope) +. rolling) in
  let p = watts slope in
  let lo = ref 0. and hi = ref 40. in
  for _ = 1 to 50 do
    let v = (!lo +. !hi) /. 2. in
    if v *. (force +. (air *. v *. v)) >. p then hi := v else lo := v
  done;
  !lo

let push_kmh = 4.

let bicycle_speed flat slope =
  (* What the ground takes, so that the power gives the speed on the flat: 0.8% of the
     weight at 18 km/h, 2.3% at 12. *)
  let rolling = ((flat_watts /. flat) -. (air *. flat *. flat)) /. weight in
  let ride = balance ~rolling slope in
  let push = Float.min flat (push_kmh /. 3.6) /. foot_factor slope in
  if slope >=. 0. then Float.max push (Float.min flat ride)
  else
    (* One brakes: at half more than on the flat on a good road (27 km/h), at no more than
       on the flat where it is 6 km/h or less; from 10% down, more and more, to push the
       bicycle at 30%. *)
    let kmh = 3.6 *. flat in
    let faster = Float.max 0. (Float.min 1. ((kmh -. 6.) /. 12.)) in
    let cap = flat *. (1. +. (0.5 *. faster)) in
    let steep = Float.max 0. (Float.min 1. ((-.slope -. 0.1) /. 0.2)) in
    let push = Float.min flat (push_kmh /. 3.6 /. foot_factor slope) in
    let cap = cap +. (steep *. (push -. cap)) in
    Float.min cap (Float.max flat ride)

(* Paces at every percent of slope, by speed on the flat in km/h: those by bicycle are
   whole. *)
let bicycle_paces =
  Array.init 31 (fun kmh ->
      Float.Array.init 81 (fun i ->
          if kmh = 0 then infinity
          else 1. /. bicycle_speed (float kmh /. 3.6) (float (i - 40) /. 100.)))

let[@inline always] bicycle_pace ~speed slope =
  let paces = Array.unsafe_get bicycle_paces (max 1 (min 30 (speed / 10))) in
  let x = (100. *. slope) +. 40. in
  let i = max 0 (min 79 (Float.to_int x)) in
  let q = x -. float i in
  let p0 = Float.Array.unsafe_get paces i in
  p0 +. (q *. (Float.Array.unsafe_get paces (i + 1) -. p0))

(* ---- Times ---- *)

let time_ds pace ~backward ~speed ~time pieces =
  let flat = pace ~speed 0. in
  let extra =
    List.fold_left
      (fun acc p ->
        let slope = if backward then -.p.slope else p.slope in
        acc +. (p.metres *. (pace ~speed slope -. flat)))
      0. pieces
  in
  (* Descents at the capped speed often give an exact half: always up, whatever the errors
     of the sum. *)
  max (min 1 time) (time + Float.to_int (Float.round ((10. *. extra) +. 1e-6)))

let time_ds_of_profile pace ~backward ~speed ~time { metres; slopes } =
  let count = Float.Array.length slopes in
  if count = 0 then max (min 1 time) time
  else begin
    let flat = pace ~speed 0. in
    let extra = ref 0. in
    for i = 0 to count - 1 do
      let s = Float.Array.unsafe_get slopes i in
      let slope = if backward then -.s else s in
      extra := !extra +. (metres *. (pace ~speed slope -. flat))
    done;
    max (min 1 time)
      (time + Float.to_int (Float.round ((10. *. !extra) +. 1e-6)))
  end

let foot_time_ds_of_profile ~backward ~speed ~time { metres; slopes } =
  let count = Float.Array.length slopes in
  if count = 0 then max (min 1 time) time
  else begin
    let flat = foot_pace ~speed 0. in
    let base_walk = 36. /. float walk in
    let inv_speed = 36. /. float speed in
    let scale = float walk /. float speed in
    let fast = speed >= walk in
    let extra = ref 0. in
    for i = 0 to count - 1 do
      let s = Float.Array.unsafe_get slopes i in
      let slope = if backward then -.s else s in
      let pace = base_walk *. foot_factor slope in
      let p = if fast then pace *. scale else Float.max pace inv_speed in
      extra := !extra +. (metres *. (p -. flat))
    done;
    max (min 1 time)
      (time + Float.to_int (Float.round ((10. *. !extra) +. 1e-6)))
  end

let bicycle_time_ds_of_profile ~backward ~speed ~time { metres; slopes } =
  let count = Float.Array.length slopes in
  if count = 0 then max (min 1 time) time
  else begin
    let paces = Array.unsafe_get bicycle_paces (max 1 (min 30 (speed / 10))) in
    let flat = Float.Array.unsafe_get paces 40 in
    let extra = ref 0. in
    for i = 0 to count - 1 do
      let s = Float.Array.unsafe_get slopes i in
      let slope = if backward then -.s else s in
      let x = (100. *. slope) +. 40. in
      let idx = max 0 (min 79 (Float.to_int x)) in
      let q = x -. float idx in
      let p0 = Float.Array.unsafe_get paces idx in
      let p = p0 +. (q *. (Float.Array.unsafe_get paces (idx + 1) -. p0)) in
      extra := !extra +. (metres *. (p -. flat))
    done;
    max (min 1 time)
      (time + Float.to_int (Float.round ((10. *. !extra) +. 1e-6)))
  end

(* ---- Bridges ---- *)

type bridge = { way : int; source : int; target : int; length_dm : int }

module Int_tbl = Hashtbl.Make (Int)

(* Dense LDL^T solver for a small symmetric positive-definite core system. *)
let solve_dense_spd m (a : float array array) (b : float array) =
  let l = Array.init m (fun _ -> Array.make m 0.) in
  let d = Array.make m 0. in
  for j = 0 to m - 1 do
    let s = ref a.(j).(j) in
    for k = 0 to j - 1 do
      let ljk = l.(j).(k) in
      s := !s -. (ljk *. ljk *. d.(k))
    done;
    d.(j) <- !s;
    l.(j).(j) <- 1.;
    if !s >. 0. then
      for i = j + 1 to m - 1 do
        let s = ref a.(i).(j) in
        for k = 0 to j - 1 do
          s := !s -. (l.(i).(k) *. l.(j).(k) *. d.(k))
        done;
        l.(i).(j) <- !s /. d.(j)
      done
  done;
  (* Forward solve L y = b *)
  let y = Array.copy b in
  for i = 0 to m - 1 do
    let s = ref y.(i) in
    for k = 0 to i - 1 do
      s := !s -. (l.(i).(k) *. y.(k))
    done;
    y.(i) <- !s
  done;
  (* Diagonal solve D z = y *)
  for i = 0 to m - 1 do
    y.(i) <- (if d.(i) >. 0. then y.(i) /. d.(i) else 0.)
  done;
  (* Backward solve L^T x = z *)
  for i = m - 1 downto 0 do
    let s = ref y.(i) in
    for k = i + 1 to m - 1 do
      s := !s -. (l.(k).(i) *. y.(k))
    done;
    y.(i) <- !s
  done;
  y

(* Jacobi-preconditioned conjugate gradients for a very large (>256) degree>=3
   bridge core, initialized at [x0] (weighted mean anchor height). *)
let solve_pcg a diag b x0 =
  let n = Array.length b in
  let dot u v =
    let s = ref 0. in
    for i = 0 to n - 1 do
      s := !s +. (u.(i) *. v.(i))
    done;
    !s
  in
  let inv_d =
    Array.init n (fun i -> if diag.(i) >. 0. then 1. /. diag.(i) else 0.)
  in
  let x = Array.make n x0 in
  let ax0 = a x in
  let r = Array.init n (fun i -> b.(i) -. ax0.(i)) in
  let z = Array.init n (fun i -> inv_d.(i) *. r.(i)) in
  let p = Array.copy z in
  let tol = 1e-18 *. Float.max 1. (dot b b) in
  let rec go k rz =
    if k > 0 && dot r r >. tol then begin
      let ap = a p in
      let pap = dot p ap in
      if pap >. 0. then begin
        let alpha = rz /. pap in
        for i = 0 to n - 1 do
          x.(i) <- x.(i) +. (alpha *. p.(i));
          r.(i) <- r.(i) -. (alpha *. ap.(i));
          z.(i) <- inv_d.(i) *. r.(i)
        done;
        let rz' = dot r z in
        if rz >. 0. then begin
          let beta = rz' /. rz in
          for i = 0 to n - 1 do
            p.(i) <- z.(i) +. (beta *. p.(i))
          done;
          go (k - 1) rz'
        end
      end
    end
  in
  go ((4 * n) + 20) (dot r z);
  x

type elim =
  | Elim0 of int * float * float
  | Elim1 of int * int * float * float * float
  | Elim2 of int * int * float * int * float * float * float

let between_ends bridges ~on_ground ~ground =
  let around = Int_tbl.create 64 in
  let edges node = Option.value (Int_tbl.find_opt around node) ~default:[] in
  let add node edge = Int_tbl.replace around node (edge :: edges node) in
  List.iter
    (fun b ->
      if b.source <> b.target then begin
        let near = 10. /. float (max 1 b.length_dm) in
        add b.source (b.way, b.target, near);
        add b.target (b.way, b.source, near)
      end)
    bridges;
  let is_inside node =
    let rec passes = function
      | [] -> false
      | (way, _, _) :: rest ->
          List.exists (fun (way', _, _) -> way' = way) rest || passes rest
    in
    passes (edges node) || not (on_ground node)
  in
  let inside = Int_tbl.create 64 in
  Int_tbl.iter
    (fun node _ -> if is_inside node then Int_tbl.replace inside node ())
    around;
  let seen = Int_tbl.create 64 in
  let rec visit acc = function
    | [] -> acc
    | node :: rest when Int_tbl.mem seen node || not (Int_tbl.mem inside node)
      ->
        visit acc rest
    | node :: rest ->
        Int_tbl.replace seen node ();
        let next = List.map (fun (_, other, _) -> other) (edges node) in
        visit (node :: acc) (List.rev_append next rest)
  in
  (* Exact series-parallel elimination of degree <= 2 interior bridge vertices
     (solving all 1D viaduct chains and trees in O(n) to machine precision
     regardless of edge-length ratios), followed by direct LDL^T (or Jacobi PCG
     for >256 core nodes) on the reduced degree >= 3 core. *)
  let heights first =
    let nodes = visit [] [ first ] |> List.sort Int.compare |> Array.of_list in
    let index = Int_tbl.create 16 in
    Array.iteri (fun i node -> Int_tbl.replace index node i) nodes;
    let n = Array.length nodes in
    let anchor_w = Array.make n 0. and rhs = Array.make n 0. in
    let anchored = ref false in
    let adj = Array.make n [] in
    let add_edge u v w =
      let rec upd = function
        | [] -> [ (v, w) ]
        | (x, old) :: rest when x = v -> (x, old +. w) :: rest
        | e :: rest -> e :: upd rest
      in
      adj.(u) <- upd adj.(u)
    in
    let remove_edge u v =
      adj.(u) <- List.filter (fun (x, _) -> x <> v) adj.(u)
    in
    Array.iteri
      (fun i node ->
        List.iter
          (fun (_, other, near) ->
            match Int_tbl.find_opt index other with
            | Some j -> if j <> i then add_edge i j near
            | None ->
                let h = ground other in
                if not (Float.is_nan h) then begin
                  anchored := true;
                  anchor_w.(i) <- anchor_w.(i) +. near;
                  rhs.(i) <- rhs.(i) +. (near *. h)
                end)
          (edges node))
      nodes;
    if not !anchored then List.init n (fun i -> (nodes.(i), nan))
    else begin
      let active = Array.make n true in
      let q = Queue.create () in
      let in_q = Array.make n false in
      let maybe_push i =
        if
          active.(i)
          && (not in_q.(i))
          && List.compare_length_with adj.(i) 2 <= 0
        then begin
          in_q.(i) <- true;
          Queue.push i q
        end
      in
      for i = 0 to n - 1 do
        maybe_push i
      done;
      let stack = ref [] in
      while not (Queue.is_empty q) do
        let i = Queue.pop q in
        in_q.(i) <- false;
        if active.(i) then
          match adj.(i) with
          | [] ->
              active.(i) <- false;
              stack := Elim0 (i, rhs.(i), anchor_w.(i)) :: !stack
          | [ (j, w) ] ->
              active.(i) <- false;
              adj.(i) <- [];
              remove_edge j i;
              let total = anchor_w.(i) +. w in
              if total >. 0. then begin
                let q = w /. total in
                anchor_w.(j) <- anchor_w.(j) +. (q *. anchor_w.(i));
                rhs.(j) <- rhs.(j) +. (q *. rhs.(i))
              end;
              stack := Elim1 (i, j, w, rhs.(i), total) :: !stack;
              maybe_push j
          | [ (j, wj); (k, wk) ] ->
              active.(i) <- false;
              adj.(i) <- [];
              remove_edge j i;
              remove_edge k i;
              let total = anchor_w.(i) +. wj +. wk in
              if total >. 0. then begin
                let wjk = wj *. wk /. total in
                add_edge j k wjk;
                add_edge k j wjk;
                let qj = wj /. total and qk = wk /. total in
                anchor_w.(j) <- anchor_w.(j) +. (qj *. anchor_w.(i));
                rhs.(j) <- rhs.(j) +. (qj *. rhs.(i));
                anchor_w.(k) <- anchor_w.(k) +. (qk *. anchor_w.(i));
                rhs.(k) <- rhs.(k) +. (qk *. rhs.(i))
              end;
              stack := Elim2 (i, j, wj, k, wk, rhs.(i), total) :: !stack;
              maybe_push j;
              maybe_push k
          | _ -> ()
      done;
      let x = Array.make n 0. in
      let core = ref [] in
      for i = n - 1 downto 0 do
        if active.(i) then core := i :: !core
      done;
      let core = Array.of_list !core in
      let m = Array.length core in
      if m > 0 then begin
        let core_idx = Array.make n (-1) in
        Array.iteri (fun ci i -> core_idx.(i) <- ci) core;
        let diag = Array.make m 0. and b = Array.make m 0. in
        let sum_aw = ref 0. and sum_rhs = ref 0. in
        for ci = 0 to m - 1 do
          let i = core.(ci) in
          let t =
            List.fold_left (fun acc (_, w) -> acc +. w) anchor_w.(i) adj.(i)
          in
          diag.(ci) <- t;
          b.(ci) <- rhs.(i);
          sum_aw := !sum_aw +. anchor_w.(i);
          sum_rhs := !sum_rhs +. rhs.(i)
        done;
        let sol =
          if m <= 256 then begin
            let mat = Array.init m (fun _ -> Array.make m 0.) in
            for ci = 0 to m - 1 do
              mat.(ci).(ci) <- diag.(ci);
              List.iter
                (fun (j, w) ->
                  let cj = core_idx.(j) in
                  if cj >= 0 then mat.(ci).(cj) <- mat.(ci).(cj) -. w)
                adj.(core.(ci))
            done;
            solve_dense_spd m mat b
          end
          else
            let links =
              Array.init m (fun ci ->
                  List.filter_map
                    (fun (j, w) ->
                      let cj = core_idx.(j) in
                      if cj >= 0 then Some (cj, w) else None)
                    adj.(core.(ci)))
            in
            let multiply v =
              Array.init m (fun ci ->
                  List.fold_left
                    (fun acc (cj, w) -> acc -. (w *. v.(cj)))
                    (diag.(ci) *. v.(ci))
                    links.(ci))
            in
            let x0 = if !sum_aw >. 0. then !sum_rhs /. !sum_aw else 0. in
            solve_pcg multiply diag b x0
        in
        for ci = 0 to m - 1 do
          x.(core.(ci)) <- sol.(ci)
        done
      end;
      List.iter
        (function
          | Elim0 (i, r, aw) -> x.(i) <- (if aw >. 0. then r /. aw else 0.)
          | Elim1 (i, j, w, r, total) ->
              x.(i) <-
                (if total >. 0. then (r +. (w *. x.(j))) /. total else 0.)
          | Elim2 (i, j, wj, k, wk, r, total) ->
              x.(i) <-
                (if total >. 0. then
                   (r +. (wj *. x.(j)) +. (wk *. x.(k))) /. total
                 else 0.))
        !stack;
      List.combine (Array.to_list nodes) (Array.to_list x)
    end
  in
  Int_tbl.fold (fun node () acc -> node :: acc) inside []
  |> List.sort Int.compare
  |> List.concat_map (fun node ->
      if Int_tbl.mem seen node then [] else heights node)
