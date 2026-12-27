type piece = { metres : float; slope : float }

let kind_code = function Profile.Ground -> 0 | Bridge -> 1 | Level -> 2
let kind_of_code = function 0 -> Profile.Ground | 1 -> Bridge | _ -> Level
let step_m = 20.
let along_m = 60.

(* Beyond, the ground is not that of a road or a path: the edge of a cliff, a wall. *)
let steepest = 0.4

(* ---- The profile of an edge ---- *)

(* The heights from [a] to [b] averaged along the edge, with a Gaussian. Both ends keep
   theirs, and so does a constant slope: what is averaged is the distance to the straight
   line between the ends, continued beyond them with the opposite sign. *)
let average (heights : floatarray) a b ~step =
  let n = b - a in
  if n > 1 then begin
    let ha = Float.Array.unsafe_get heights a in
    let dh = Float.Array.unsafe_get heights b -. ha in
    let inv_n = 1. /. float n in
    let off =
      Float.Array.init (n + 1) (fun i ->
          Float.Array.unsafe_get heights (a + i)
          -. (ha +. (float i *. inv_n *. dh)))
    in
    let r = Float.to_int (Float.ceil (3. *. along_m /. step)) in
    let weights =
      Float.Array.init (r + 1) (fun k ->
          exp (-0.5 *. ((float k *. step /. along_m) ** 2.)))
    in
    let sum_w = ref 0. in
    for k = 0 to r do
      sum_w := !sum_w +. Float.Array.unsafe_get weights k
    done;
    let total = (2. *. !sum_w) -. Float.Array.unsafe_get weights 0 in
    let inv_total = 1. /. total in
    let period = 2 * n in
    let at i =
      let i = ((i mod period) + period) mod period in
      if i <= n then Float.Array.unsafe_get off i
      else -.Float.Array.unsafe_get off (period - i)
    in
    for i = 1 to n - 1 do
      let sum = ref (at i) in
      for k = 1 to r do
        sum :=
          !sum
          +. (Float.Array.unsafe_get weights k *. (at (i - k) +. at (i + k)))
      done;
      Float.Array.unsafe_set heights (a + i)
        (ha +. (float i *. inv_n *. dh) +. (!sum *. inv_total))
    done
  end

let sample ~height ~lons ~lats ~source ~target ~count =
  let len = Array.length lons in
  let at = Float.Array.make len 0. in
  for i = 1 to len - 1 do
    Float.Array.unsafe_set at i
      (Float.Array.unsafe_get at (i - 1)
      +. Geo.distance_m lons.(i - 1) lats.(i - 1) lons.(i) lats.(i))
  done;
  let total_d = Float.Array.unsafe_get at (len - 1) in
  let k = ref 0 in
  Float.Array.init (count + 1) (fun i ->
      if i = 0 then source
      else if i = count then target
      else begin
        let d = total_d *. float i /. float count in
        while !k < len - 2 && Float.Array.unsafe_get at (!k + 1) <. d do
          incr k
        done;
        let a = !k in
        let seg =
          Float.Array.unsafe_get at (a + 1) -. Float.Array.unsafe_get at a
        in
        let q =
          if seg <=. 0. then 0. else (d -. Float.Array.unsafe_get at a) /. seg
        in
        let dlon = lons.(a + 1) - lons.(a) in
        let dlon =
          if dlon > 1_800_000_000 then dlon - 3_600_000_000
          else if dlon < -1_800_000_000 then dlon + 3_600_000_000
          else dlon
        in
        let lon = lons.(a) + Float.to_int (Float.round (q *. float dlon)) in
        let lon =
          if lon > 1_800_000_000 then lon - 3_600_000_000
          else if lon < -1_800_000_000 then lon + 3_600_000_000
          else lon
        in
        let lat =
          lats.(a)
          + Float.to_int (Float.round (q *. float (lats.(a + 1) - lats.(a))))
        in
        height ~lon ~lat
      end)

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
    let heights = sample ~height ~lons ~lats ~source ~target ~count in
    let known i = not (Float.is_nan (Float.Array.unsafe_get heights i)) in
    let metres = length /. float count in
    let a = ref 0 in
    while !a < count do
      let b = ref (!a + 1) in
      if known !a && known !b then begin
        while !b < count && known (!b + 1) do
          incr b
        done;
        average heights !a !b ~step:metres;
        a := !b
      end
      else incr a
    done;
    let slopes = Float.Array.make count 0. in
    for i = 0 to count - 1 do
      if known i && known (i + 1) then begin
        let s =
          (Float.Array.unsafe_get heights (i + 1)
          -. Float.Array.unsafe_get heights i)
          /. metres
        in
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
  [|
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
  |]

let foot_factor slope =
  let s = 10. *. slope in
  Array.fold_right (fun c acc -> (acc *. s) +. c) swiss 0. /. swiss.(0)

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
      Array.init 81 (fun i ->
          if kmh = 0 then infinity
          else 1. /. bicycle_speed (float kmh /. 3.6) (float (i - 40) /. 100.)))

let bicycle_pace ~speed slope =
  let paces = bicycle_paces.(min 30 (speed / 10)) in
  let x = (100. *. slope) +. 40. in
  let i = max 0 (min 79 (Float.to_int x)) in
  let q = x -. float i in
  paces.(i) +. (q *. (paces.(i + 1) -. paces.(i)))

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

(* ---- Bridges ---- *)

type bridge = { way : int; source : int; target : int; length_dm : int }

module Int_tbl = Hashtbl.Make (Int)

(* Solves [a x = b] by conjugate gradients, [a] symmetric and positive definite, given as
   the function that multiplies by it. *)
let solve a b =
  let n = Array.length b in
  let dot u v =
    let s = ref 0. in
    Array.iteri (fun i x -> s := !s +. (x *. v.(i))) u;
    !s
  in
  let x = Array.make n 0. and r = Array.copy b and p = Array.copy b in
  let rec go k rr =
    if k > 0 && rr >. 1e-18 then begin
      let ap = a p in
      let alpha = rr /. dot p ap in
      for i = 0 to n - 1 do
        x.(i) <- x.(i) +. (alpha *. p.(i));
        r.(i) <- r.(i) -. (alpha *. ap.(i))
      done;
      let rr' = dot r r in
      for i = 0 to n - 1 do
        p.(i) <- r.(i) +. (rr' /. rr *. p.(i))
      done;
      go (k - 1) rr'
    end
  in
  go ((3 * n) + 10) (dot r r);
  x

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
  (* The vertices inside one bridge: each is at the mean of its neighbours, the nearer the
     heavier. Between two ends, that is the straight line. *)
  let heights first =
    let nodes = visit [] [ first ] |> List.sort Int.compare |> Array.of_list in
    let index = Int_tbl.create 16 in
    Array.iteri (fun i node -> Int_tbl.replace index node i) nodes;
    let n = Array.length nodes in
    let total = Array.make n 0. and b = Array.make n 0. in
    let anchored = ref false in
    let links =
      Array.mapi
        (fun i node ->
          List.filter_map
            (fun (_, other, near) ->
              match Int_tbl.find_opt index other with
              | Some j ->
                  total.(i) <- total.(i) +. near;
                  Some (j, near)
              | None ->
                  let h = ground other in
                  if not (Float.is_nan h) then begin
                    anchored := true;
                    total.(i) <- total.(i) +. near;
                    b.(i) <- b.(i) +. (near *. h)
                  end;
                  None)
            (edges node))
        nodes
    in
    let multiply x =
      Array.mapi
        (fun i links ->
          List.fold_left
            (fun acc (j, near) -> acc -. (near *. x.(j)))
            (total.(i) *. x.(i))
            links)
        links
    in
    let x = if !anchored then solve multiply b else Array.make n nan in
    List.combine (Array.to_list nodes) (Array.to_list x)
  in
  Int_tbl.fold (fun node () acc -> node :: acc) inside []
  |> List.sort Int.compare
  |> List.concat_map (fun node ->
      if Int_tbl.mem seen node then [] else heights node)
