open Js_of_ocaml
open Map_format

type line = { first : int; count : int; colour : Map_pack.colour }
type badge = { fx : float; fy : float; image : Marks.image }
type state = Idle | Loading | Ready

type t = {
  cam : Camera.t;
  frame : Map_pack.frame;
  overlays : Overlay.t;
  url : string;
  request : unit -> unit;
  toast : string -> unit;
  layer : Overlay.layer;
  mutable state : state;
  mutable visible : bool;
  mutable lines : line list;
  mutable badges : badge list;
  mutable width : float;  (** Of the lines as last drawn; 0: hidden. *)
}

let document = Dom_html.document
let visible t = t.visible
let get o k = Js.Unsafe.get o (Js.string k)

(* The file checked in full: a wrong type would be a wasm trap. *)
let check =
  Js.Unsafe.pure_js_expr
    {|(function (d) {
        var ints = function (a, n) {
          return Array.isArray(a) && a.length >= n && a.length % 2 === 0 && a.every(Number.isInteger);
        };
        return d && Array.isArray(d.lines) ? d.lines.filter(function (l) {
          return l && typeof l.ref === 'string' && typeof l.colour === 'string' &&
            ints(l.ends, 0) && Array.isArray(l.paths) &&
            l.paths.every(function (p) { return ints(p, 4); });
        }) : [];
      })|}

let default_colour = (0x55, 0x66, 0x88)

let parse_colour s =
  try Scanf.sscanf s "#%2x%2x%2x%!" (fun r g b -> (r, g, b))
  with _ -> default_colour

let ints (a : Js.number Js.t Js.js_array Js.t) =
  Array.map (fun v -> int_of_float (Js.float_of_number v)) (Js.to_array a)

let position t lon lat =
  ( Mercator.x_of_lon (float lon *. 1e-5) -. t.frame.origin_x,
    Mercator.y_of_lat (float lat *. 1e-5) -. t.frame.origin_y )

let badge t text (r, g, b) =
  let label = Js.string text
  and font = Js.string "700 11px ui-sans-serif, system-ui, sans-serif" in
  let width =
    let c = (Dom_html.createCanvas document)##getContext Dom_html._2d_ in
    c##.font := font;
    Float.max 20. (Js.to_float (c##measureText label)##.width +. 11.)
  in
  let hw = width /. 2. in
  let image =
    Marks.image ~left:(-.hw -. 4.) ~top:(-13.) ~right:(hw +. 4.) ~bottom:15.
      (fun c ~dpr ->
        let pill inset colour =
          let r = 9. -. inset in
          let x = hw -. 9. in
          let quarter = Float.pi /. 2. in
          c##beginPath;
          c##arc (Js.float (-.x)) (Js.float 0.) (Js.float r) (Js.float quarter)
            (Js.float (3. *. quarter))
            Js._false;
          c##arc (Js.float x) (Js.float 0.) (Js.float r) (Js.float (-.quarter))
            (Js.float quarter) Js._false;
          c##.fillStyle := Js.string colour;
          c##fill
        in
        Marks.shadow c ~dpr ~dy:1. ~sigma:1. 0.4;
        pill 0. "#fff";
        Marks.shadow c ~dpr ~dy:0. ~sigma:0. 0.;
        pill 1.5 (Printf.sprintf "rgb(%d,%d,%d)" r g b);
        let luma =
          (0.299 *. float r) +. (0.587 *. float g) +. (0.114 *. float b)
        in
        c##.fillStyle := Js.string (if luma >. 150. then "#111" else "#fff");
        c##.font := font;
        c##.textAlign := Js.string "center";
        c##.textBaseline := Js.string "alphabetic";
        (* The capitals in the middle. *)
        c##fillText label (Js.float 0.) (Js.float 4.))
  in
  fun lon lat ->
    let fx, fy = position t lon lat in
    { fx; fy; image }

let fill t (raw : Js.Unsafe.any) =
  let lines : Js.Unsafe.any Js.js_array Js.t =
    Js.Unsafe.fun_call check [| raw |]
  in
  let lines =
    Js.to_array lines |> Array.to_list
    |> List.map (fun l ->
        let paths : Js.number Js.t Js.js_array Js.t Js.js_array Js.t =
          get l "paths"
        in
        ( Js.to_string (get l "ref"),
          parse_colour (Js.to_string (get l "colour")),
          ints (get l "ends"),
          Array.map ints (Js.to_array paths) ))
  in
  let points =
    List.fold_left
      (fun n (_, _, _, paths) ->
        Array.fold_left (fun n p -> n + (Array.length p / 2) + 1) n paths)
      0 lines
  in
  let xy = new%js Typed_array.float32Array (2 * max 1 points) in
  let i = ref 0 in
  let push x y =
    Typed_array.set xy (2 * !i) (Js.number_of_float x);
    Typed_array.set xy ((2 * !i) + 1) (Js.number_of_float y);
    incr i
  in
  t.lines <-
    List.map
      (fun (_, (r, g, b), _, paths) ->
        let first = !i in
        Array.iter
          (fun p ->
            let lon = ref 0 and lat = ref 0 in
            for k = 0 to (Array.length p / 2) - 1 do
              lon := !lon + p.(2 * k);
              lat := !lat + p.((2 * k) + 1);
              let x, y = position t !lon !lat in
              push x y
            done;
            push Map_pack.break Map_pack.break)
          paths;
        {
          first;
          count = !i - first;
          colour =
            {
              Map_pack.r = float r /. 255.;
              g = float g /. 255.;
              b = float b /. 255.;
              a = 1.;
            };
        })
      lines;
  Overlay.set_points t.overlays t.layer xy ~points;
  List.iter (fun b -> Marks.free b.image) t.badges;
  t.badges <-
    List.concat_map
      (fun (text, colour, ends, _) ->
        let n = (Js.string text)##.length in
        if n = 0 || n > 8 then []
        else
          let badge = badge t text colour in
          List.init
            (Array.length ends / 2)
            (fun k -> badge ends.(2 * k) ends.((2 * k) + 1)))
      lines

let load t =
  t.state <- Loading;
  let failed () =
    t.state <- Idle;
    if t.visible then t.toast (Tr.s "Metro lines could not be loaded")
  in
  ignore
    (Fetch.fetch (Js.string t.url)
     |> Promise.then_ (fun (r : Fetch.response Js.t) ->
         if Js.to_bool r##.ok then begin
           (* For the next visit without a network. *)
           Offline.add_shell_urls
             (Js.Unsafe.inject
                (Js.array [| Js.Unsafe.get r (Js.string "url") |]));
           (Js.Unsafe.meth_call r "json" [||] : Js.Unsafe.any Promise.t)
           |> Promise.map (fun raw ->
               fill t raw;
               t.state <- Ready;
               t.width <- 0.;
               t.request ())
         end
         else begin
           failed ();
           Promise.resolve ()
         end)
     |> Promise.catch (fun _ ->
         failed ();
         Promise.resolve ())
      : unit Promise.t)

let set_visible t v =
  t.visible <- v;
  if v && t.state == Idle then load t;
  t.request ()

let when_available t f = Sidecar.probe t.url f
let white = { Map_pack.r = 1.; g = 1.; b = 1.; a = 0.9 }

(* In steps, so that the batches are not rebuilt at each frame of a zoom. *)
let width_at zoom =
  if zoom <. 9. then 0.
  else
    let w = 2. +. ((zoom -. 9.) *. 0.45) in
    Float.round (Float.min 5. w *. 4.) /. 4.

let update t marks =
  let width =
    if t.visible && t.state == Ready then width_at t.cam.zoom else 0.
  in
  if width <>. t.width then begin
    t.width <- width;
    Overlay.set_batches t.layer
      (if width =. 0. then []
       else
         List.concat_map
           (fun l ->
             let batch colour width_px : Overlay.batch =
               {
                 first = l.first;
                 count = l.count;
                 colour;
                 width_px;
                 style = Stroke;
               }
             in
             [ batch white (width +. 2.); batch l.colour width ])
           t.lines)
  end;
  let shown = width >. 0. && t.cam.zoom >=. 10.5 in
  if shown then begin
    (* Lines often end at the same place: their numbers go side by side. *)
    let placed = ref [] in
    List.iter
      (fun b ->
        let x, y = Camera.to_screen t.cam (b.fx, b.fy) in
        let on =
          x >. -40. && y >. -20.
          && x <. t.cam.width +. 40.
          && y <. t.cam.height +. 20.
        in
        if on then begin
          let rec free x n =
            if
              n > 0
              && List.exists
                   (fun (u, v) ->
                     Float.abs (u -. x) <. 25. && Float.abs (v -. y) <. 19.)
                   !placed
            then free (x +. 26.) (n - 1)
            else x
          in
          let x = free x 12 in
          placed := (x, y) :: !placed;
          Marks.put marks b.image ~x ~y ()
        end)
      t.badges
  end

let create ~cam ~frame ~overlays ~map_url ~request ~toast =
  {
    cam;
    frame;
    overlays;
    url = Sidecar.url ~map_url "transit";
    request;
    toast;
    layer = Overlay.layer overlays ~capacity:1024;
    state = Idle;
    visible = false;
    lines = [];
    badges = [];
    width = 0.;
  }
