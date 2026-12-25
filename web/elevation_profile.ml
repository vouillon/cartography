open Js_of_ocaml
open Map_format

type t = {
  cam : Camera.t;
  id : int;  (** Of the gradient of its chart. *)
  root : Dom_html.divElement Js.t;
  text : Dom_html.divElement Js.t;
  chart : Dom_html.divElement Js.t;
  legend : Dom_html.divElement Js.t;
  dot : Dom_html.divElement Js.t;  (** On the map. *)
  mutable key : (int * int * float) option;
  mutable xs : float array;  (** Frame coordinates. *)
  mutable ys : float array;
  mutable heights : float array;  (** nan: unknown. *)
  mutable levels : int array;
  mutable length_m : float;
  mutable fresh : bool;  (** Heights given with the line, not drawn yet. *)
  mutable scale : float array;
      (** The slopes the levels start from, in %; empty: no colours. *)
  mutable climbs : int array;
      (** The level of each sample; empty: not shown. *)
  mutable climb : (float * float) option;
  mutable span : (float * float) option;  (** The lowest and highest. *)
  mutable at : int option;  (** The sample pointed at. *)
}

let document = Dom_html.document
let height = 76.
let top = 6.

(** Of the plot; the distances are written below. *)
let bottom = 60.

let left = 38.
let element t = t.root
let climb t = t.climb
let count t = Array.length t.xs

(* The samples are at equal steps, the last one apart. *)
let distance t i =
  if count t < 2 then 0. else t.length_m *. float i /. float (count t - 1)

let width t =
  let w = float t.chart##.clientWidth in
  if w >. 0. then w else 296.

let x_of t w i =
  left +. ((w -. left -. 6.) *. float i /. float (max 1 (count t - 1)))

let format_distance m =
  if m <. 1000. then Printf.sprintf "%.0f m" m
  else if m <. 100_000. then Tr.num (Printf.sprintf "%.1f km" (m /. 1000.))
  else Printf.sprintf "%.0f km" (m /. 1000.)

(* The scale: at least 40 m, so that a flat route looks flat. *)
let scale (lo, hi) =
  let extra = Float.max 0. ((40. -. (hi -. lo)) /. 2.) in
  let lo = lo -. extra and hi = hi +. extra in
  let y h = bottom -. ((h -. lo) /. (hi -. lo) *. (bottom -. top)) in
  (lo, hi, y)

(* Percent, over 100 m each way or the nearest samples. *)
let slope t i =
  let n = count t in
  let step = t.length_m /. float (max 1 (n - 1)) in
  let k = max 1 (int_of_float (Float.round (100. /. Float.max 0.1 step))) in
  let a = max 0 (i - k) and b = min (n - 1) (i + k) in
  let d = float (b - a) *. step and dh = t.heights.(b) -. t.heights.(a) in
  if d >. 1. && Float.is_finite dh then Some (100. *. dh /. d) else None

(* From yellow to crimson, darker as it is steeper: told apart without seeing the hues,
   and lighter than the edge of the route. *)
let climb_colours = [| (255, 214, 10); (250, 95, 35); (200, 10, 50) |]

let level_of t s =
  Array.fold_left (fun n from -> if s >=. from then n + 1 else n) 0 t.scale

(* What is a hard climb by bike is hardly felt on foot, where paths often rise by 15%. *)
let climb_scale ~profile =
  match profile with
  | "car" -> [||]
  | "foot" -> [| 10.; 20.; 30. |]
  | _ -> [| 3.; 6.; 10. |]

let climb_colour level =
  if level <= 0 then None else Some climb_colours.(level - 1)

(* A stretch of samples [first] to [last]; [slope] is nan where heights are unknown. *)
type stretch = { first : int; last : int; slope : float }

(* The climbs in blocks: stretches of one level, the shortest merged with its neighbour
   of the closest slope until none is too short to be seen as such. The level of a block
   is that of its slope from end to end. *)
let find_climbs t =
  let n = count t in
  let step = t.length_m /. float (max 1 (n - 1)) in
  let mean first last =
    let a = max 0 (first - 1) in
    let d = float (last - a) *. step in
    if d >. 0. then 100. *. (t.heights.(last) -. t.heights.(a)) /. d else nan
  in
  let make first last known =
    { first; last; slope = (if known then mean first last else nan) }
  in
  let known i = Option.is_some (slope t i) in
  let level i = match slope t i with Some s -> level_of t s | None -> -1 in
  let runs =
    let acc = ref [] and first = ref 0 in
    for i = 1 to n do
      if i = n || level i <> level !first then begin
        acc := make !first (i - 1) (known !first) :: !acc;
        first := i
      end
    done;
    ref (Array.of_list (List.rev !acc))
  in
  let least =
    let m = Float.max 250. (Float.min 1000. (t.length_m /. 40.)) in
    int_of_float (Float.ceil (m /. Float.max 0.1 step))
  in
  let size r = r.last - r.first + 1 in
  let rec merge () =
    let a = !runs in
    let far i k =
      if k < 0 || k >= Array.length a || Float.is_nan a.(k).slope then infinity
      else Float.abs (a.(k).slope -. a.(i).slope)
    in
    let best = ref (-1) in
    Array.iteri
      (fun i r ->
        if
          size r < least
          && Float.is_finite (Float.min (far i (i - 1)) (far i (i + 1)))
          && (!best < 0 || size r < size a.(!best))
        then best := i)
      a;
    if !best >= 0 then begin
      let i = !best in
      let k = if far i (i - 1) <=. far i (i + 1) then i - 1 else i in
      let one = make a.(k).first a.(k + 1).last true in
      runs :=
        Array.concat
          [
            Array.sub a 0 k;
            [| one |];
            Array.sub a (k + 2) (Array.length a - k - 2);
          ];
      merge ()
    end
  in
  merge ();
  let levels = Array.make n 0 in
  Array.iter
    (fun r ->
      if Float.is_finite r.slope then
        Array.fill levels r.first (size r) (level_of t r.slope))
    !runs;
  levels

let climbs t = t.climbs

let place_dot t ~visible =
  let hide () = t.dot##.style##.display := Js.string "none" in
  match t.at with
  | Some i when visible && i < count t ->
      let x, y = Camera.to_screen t.cam (t.xs.(i), t.ys.(i)) in
      if
        x <. -10. || y <. -10.
        || x >. t.cam.width +. 10.
        || y >. t.cam.height +. 10.
      then hide ()
      else begin
        Frame_clock.page_moves ();
        t.dot##.style##.display := Js.string "block";
        Js.Unsafe.set t.dot##.style (Js.string "transform")
          (Js.string (Printf.sprintf "translate(%.1fpx,%.1fpx)" x y))
      end
  | _ -> hide ()

let update t ~visible = place_dot t ~visible
let set_attr el k v = el##setAttribute (Js.string k) (Js.string v)

(* The line under the title: the place pointed at, else the whole route. *)
let show_text t =
  let s =
    match (t.at, t.span) with
    | Some i, Some _ ->
        let h = t.heights.(i) in
        String.concat " · "
          (format_distance (distance t i)
           ::
           (if Float.is_finite h then [ Printf.sprintf "%.0f m" h ]
            else [ Tr.s "height unknown" ])
          @
          match slope t i with
          | Some p when Float.is_finite h ->
              [
                (let p = Float.round p in
                 if p =. 0. then Tr.s "flat"
                 else Tr.f "slope %s%%" [ Printf.sprintf "%+.0f" p ]);
              ]
          | _ -> [])
    | None, Some (lo, hi) ->
        Tr.f "Elevation %s to %s m"
          [ Printf.sprintf "%.0f" lo; Printf.sprintf "%.0f" hi ]
    | _, None ->
        Tr.s
          "Elevation is known for part of the way only. Show it whole to load \
           the rest."
  in
  t.text##.textContent := Js.some (Js.string s);
  set_attr t.chart "aria-valuenow"
    (string_of_int (Option.value ~default:0 t.at));
  set_attr t.chart "aria-valuetext" s

let show_cursor t =
  (match t.chart##querySelector (Js.string ".cursor") |> Js.Opt.to_option with
  | None -> ()
  | Some g -> (
      match (t.at, t.span) with
      | Some i, Some span when Float.is_finite t.heights.(i) ->
          let _, _, y = scale span in
          let x = x_of t (width t) i in
          g##.innerHTML :=
            Js.string
              (Printf.sprintf
                 {|<line x1="%.1f" x2="%.1f" y1="%.0f" y2="%.0f"/><circle cx="%.1f" cy="%.1f" r="4"/>|}
                 x x top bottom x
                 (y t.heights.(i)))
      | _ -> g##.innerHTML := Js.string ""));
  show_text t

let point t at =
  if not (Option.equal Int.equal t.at at) then begin
    t.at <- at;
    show_cursor t;
    place_dot t ~visible:true
  end

(* Round heights, two or three of them. *)
let ticks lo hi =
  let step =
    let raw = (hi -. lo) /. 2.5 in
    let p = Float.pow 10. (Float.floor (Float.log10 raw)) in
    let m = raw /. p in
    p
    *.
    if m <. 1.5 then 1.
    else if m <. 3.5 then 2.
    else if m <. 7.5 then 5.
    else 10.
  in
  let rec from v acc =
    if v >. hi then List.rev acc else from (v +. step) (v :: acc)
  in
  from (Float.ceil (lo /. step) *. step) []

let css_colour level =
  match climb_colour level with
  | Some (r, g, b) -> Printf.sprintf "rgb(%d,%d,%d)" r g b
  | None -> "var(--ui-accent)"

(* What the colours of the climbs mean, when there are some. *)
let show_key t =
  let some = Array.exists (fun l -> l > 0) t.climbs in
  t.legend##.style##.display := Js.string (if some then "" else "none");
  if some then begin
    let n = Array.length t.scale in
    let entry i from =
      let percent s = Tr.f "%s%%" [ s ] in
      let from = Printf.sprintf "%.0f" from in
      Printf.sprintf {|<span><i style="background:%s"></i>%s</span>|}
        (css_colour (i + 1))
        (if i = n - 1 then percent (from ^ "+")
         else percent (Printf.sprintf "%s–%.0f" from t.scale.(i + 1)))
    in
    t.legend##.innerHTML :=
      Js.string
        (Printf.sprintf "<span>%s</span>%s" (Tr.s "Climbs")
           (String.concat "" (Array.to_list (Array.mapi entry t.scale))))
  end

let draw t =
  show_key t;
  match t.span with
  | None ->
      t.chart##.style##.display := Js.string "none";
      t.chart##.innerHTML := Js.string ""
  | Some span ->
      t.chart##.style##.display := Js.string "";
      let w = width t and n = count t in
      let lo, hi, y = scale span in
      let b = Buffer.create 4096 in
      let add fmt = Printf.bprintf b fmt in
      add {|<svg viewBox="0 0 %.0f %.0f" aria-hidden="true">|} w height;
      List.iter
        (fun h ->
          add
            {|<line class="grid" x1="%.0f" x2="%.0f" y1="%.1f" y2="%.1f"/><text x="%.0f" y="%.1f" text-anchor="end">%.0f</text>|}
            left (w -. 6.) (y h) (y h) (left -. 5.)
            (y h +. 3.5)
            h)
        (ticks lo hi);
      (* A point per pixel at most: the mean of its samples. A run of known heights
         is one line, its area closed on the bottom. *)
      let columns = min n (int_of_float (w -. left)) in
      let line = Buffer.create 4096 and area = Buffer.create 4096 in
      let run = ref None in
      let stop () =
        Option.iter (fun x -> Printf.bprintf area "L%.1f %.0fZ" x bottom) !run;
        run := None
      in
      for c = 0 to columns - 1 do
        let i0 = c * n / columns and i1 = ((c + 1) * n / columns) - 1 in
        let sum = ref 0. and k = ref 0 in
        for i = i0 to i1 do
          if Float.is_finite t.heights.(i) then begin
            sum := !sum +. t.heights.(i);
            incr k
          end
        done;
        if !k = 0 then stop ()
        else begin
          let x =
            left +. ((w -. left -. 6.) *. float c /. float (max 1 (columns - 1)))
          and h = y (!sum /. float !k) in
          if Option.is_none !run then begin
            Printf.bprintf line "M%.1f %.1f" x h;
            Printf.bprintf area "M%.1f %.0fL%.1f %.1f" x bottom x h
          end
          else begin
            Printf.bprintf line "L%.1f %.1f" x h;
            Printf.bprintf area "L%.1f %.1f" x h
          end;
          run := Some x
        end
      done;
      stop ();
      (* The line in the colours of the climbs: a stop on each side of a change. *)
      let coloured = Array.length t.climbs = n in
      if coloured then begin
        add
          {|<defs><linearGradient id="climbs%d" gradientUnits="userSpaceOnUse" x1="%.0f" y1="0" x2="%.0f" y2="0">|}
          t.id left (w -. 6.);
        let stop i level =
          add {|<stop offset="%.4f" style="stop-color:%s"/>|}
            (float i /. float (max 1 (n - 1)))
            (css_colour level)
        in
        Array.iteri
          (fun i level ->
            if i = 0 || i = n - 1 then stop i level
            else if level <> t.climbs.(i - 1) then begin
              stop i t.climbs.(i - 1);
              stop i level
            end)
          t.climbs;
        add "</linearGradient></defs>"
      end;
      add {|<path class="area" d="%s"/><path class="line" %s d="%s"/>|}
        (Buffer.contents area)
        (if coloured then Printf.sprintf {|style="stroke:url(#climbs%d)"|} t.id
         else "")
        (Buffer.contents line);
      add
        {|<text x="%.0f" y="%.0f">0</text><text x="%.0f" y="%.0f" text-anchor="end">%s</text><g class="cursor"></g></svg>|}
        left (height -. 3.) (w -. 6.) (height -. 3.)
        (format_distance t.length_m);
      t.chart##.innerHTML := Js.string (Buffer.contents b);
      set_attr t.chart "aria-valuemax" (string_of_int (max 0 (n - 1)))

let forget t =
  t.climbs <- [||];
  t.climb <- None;
  t.span <- None;
  t.at <- None;
  t.dot##.style##.display := Js.string "none";
  t.root##.style##.display := Js.string "none"

let clear t =
  if Option.is_some t.key then begin
    t.key <- None;
    t.xs <- [||];
    t.ys <- [||];
    t.heights <- [||];
    t.levels <- [||];
    forget t
  end

let resample n point =
  let segments f =
    for i = 1 to n - 1 do
      let ((x0, y0, _) as a) = point (i - 1) and ((x1, y1, _) as b) = point i in
      if not (Map_pack.is_break x0 || Map_pack.is_break x1) then begin
        let d = Float.hypot (x1 -. x0) (y1 -. y0) in
        if Float.is_finite d && d >. 0. then f a b d
      end
    done
  in
  let total = ref 0. in
  segments (fun _ _ d -> total := !total +. d);
  if !total <=. 0. then []
  else begin
    let count = max 1 (min 4000 (int_of_float (Float.ceil (!total /. 30.)))) in
    let step = !total /. float count in
    let acc = ref [] and k = ref 0 and start = ref 0. in
    let last = ref (0., 0., nan) in
    segments (fun ((x0, y0, h0) as a) ((x1, y1, h1) as b) d ->
        while !k < count && (float !k *. step) -. !start <=. d do
          let q = ((float !k *. step) -. !start) /. d in
          let p =
            if q <=. 0. then a
            else
              ( x0 +. (q *. (x1 -. x0)),
                y0 +. (q *. (y1 -. y0)),
                h0 +. (q *. (h1 -. h0)) )
          in
          acc := p :: !acc;
          incr k
        done;
        start := !start +. d;
        last := b);
    List.rev (!last :: !acc)
  end

let set_route ?(scale = [||]) t ~key ~length_m points =
  if
    not
      (Array.length scale = Array.length t.scale
      && Array.for_all2 ( =. ) scale t.scale)
  then begin
    t.scale <- scale;
    t.fresh <- true
  end;
  let same (a, b, c) (a', b', c') = a = a' && b = b' && c =. c' in
  if not (Option.equal same t.key (Some key)) then begin
    let pts = Array.of_list (points ()) in
    t.key <- Some key;
    t.xs <- Array.map (fun (x, _, _) -> x) pts;
    t.ys <- Array.map (fun (_, y, _) -> y) pts;
    t.heights <- Array.map (fun (_, _, h) -> h) pts;
    t.levels <-
      Array.map (fun h -> if Float.is_finite h then max_int else -1) t.heights;
    t.fresh <- true;
    t.length_m <- length_m;
    forget t
  end

let measure t =
  let known = ref 0 in
  let lo = ref infinity and hi = ref neg_infinity in
  let ascent = ref 0. and descent = ref 0. and anchor = ref nan in
  Array.iter
    (fun h ->
      if Float.is_finite h then begin
        incr known;
        lo := Float.min !lo h;
        hi := Float.max !hi h;
        let dh = h -. !anchor in
        if Float.is_nan !anchor then anchor := h
        else if dh >=. 3. then begin
          ascent := !ascent +. dh;
          anchor := h
        end
        else if dh <=. -3. then begin
          descent := !descent -. dh;
          anchor := h
        end
      end)
    t.heights;
  let enough = count t >= 2 && !known * 4 >= count t * 3 in
  t.climb <- (if enough then Some (!ascent, !descent) else None);
  t.span <- (if enough then Some (!lo, !hi) else None);
  !known

let sample t lookup =
  let changed = ref t.fresh in
  t.fresh <- false;
  Array.iteri
    (fun i fx ->
      if t.levels.(i) < max_int then
        match lookup ~fx ~fy:t.ys.(i) with
        | Some (h, level) when level > t.levels.(i) && Float.is_finite h ->
            t.heights.(i) <- h;
            t.levels.(i) <- level;
            changed := true
        | _ -> ())
    t.xs;
  if !changed then begin
    let known = measure t in
    t.climbs <-
      (if Array.length t.scale > 0 && count t > 1 then find_climbs t else [||]);
    if Option.is_none t.span then t.at <- None;
    t.root##.style##.display := Js.string (if known > 0 then "" else "none");
    draw t;
    show_cursor t
  end;
  !changed

let redraw t =
  if Option.is_some t.span then begin
    draw t;
    show_cursor t
  end

let created = ref 0

let create cam =
  incr created;
  let div cls =
    let d = Dom_html.createDiv document in
    d##.className := Js.string cls;
    d
  in
  let root = div "route-elevation"
  and text = div "elevation-text"
  and chart = div "elevation-chart"
  and legend = div "elevation-key"
  and dot = Dom_html.createDiv document in
  dot##.className := Js.string "elevation-dot";
  root##.style##.display := Js.string "none";
  List.iter
    (fun (k, v) -> set_attr chart k v)
    [
      ("role", "slider");
      ("tabindex", "0");
      ("aria-valuemin", "0");
      ("aria-label", Tr.s "Elevation along the way");
    ];
  Dom.appendChild root text;
  Dom.appendChild root chart;
  Dom.appendChild root legend;
  Dom.appendChild document##.body dot;
  let t =
    {
      cam;
      id = !created;
      root;
      text;
      chart;
      legend;
      dot;
      key = None;
      xs = [||];
      ys = [||];
      heights = [||];
      levels = [||];
      length_m = 0.;
      fresh = false;
      scale = [||];
      climbs = [||];
      climb = None;
      span = None;
      at = None;
    }
  in
  let on typ f =
    ignore (Dom_html.addEventListener chart typ (Dom_html.handler f) Js._false)
  in
  let follow (e : Dom_html.pointerEvent Js.t) =
    let r = chart##getBoundingClientRect in
    let w = Js.to_float r##.right -. Js.to_float r##.left and n = count t in
    if n >= 2 && Option.is_some t.span && w >. 0. then begin
      let x = Js.to_float e##.clientX -. Js.to_float r##.left in
      let q = (x -. left) /. (w -. left -. 6.) *. float (n - 1) in
      let q = Float.max 0. (Float.min (float (n - 1)) q) in
      point t (Some (int_of_float (Float.round q)))
    end;
    Js._true
  in
  on Dom_html.Event.pointerdown follow;
  on Dom_html.Event.pointermove follow;
  on (Dom_html.Event.make "pointerleave") (fun _ ->
      point t None;
      Js._true);
  on Dom_html.Event.blur (fun _ ->
      point t None;
      Js._true);
  on Dom_html.Event.keydown (fun e ->
      let n = count t in
      let move d =
        let i =
          match t.at with
          | None -> if d > 0 then 0 else n - 1
          | Some i -> max 0 (min (n - 1) (i + d))
        in
        if n >= 2 then point t (Some i);
        Js._false
      in
      let step = max 1 (n / 50) in
      match e##.keyCode with
      | 37 | 40 -> move (-step)
      | 38 | 39 -> move step
      | 36 -> move (-n)
      | 35 -> move n
      | _ -> Js._true);
  t
