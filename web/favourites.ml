open Js_of_ocaml
open Map_format

type place = { name : string; lon : float; lat : float }

type star = {
  place : place;
  fx : float;
  fy : float;
  el : Dom_html.divElement Js.t;
}

type t = {
  cam : Camera.t;
  frame : Map_pack.frame;
  layer : Dom_html.divElement Js.t;
  backdrop : Dom_html.divElement Js.t;
  drawer : Dom_html.divElement Js.t;
  body : Dom_html.divElement Js.t;
  on_open : place -> unit;
  on_change : unit -> unit;
  mutable stars : star list;  (** In the order saved. *)
  mutable drawer_open : bool;
}

let document = Dom_html.document
let storage_key = "osm-ng:favourites"
let max_name = 200

(* Stored as JSON: [[name, lon, lat], ...]. Anything else in it is skipped. *)
let read () =
  let a : Js.Unsafe.any Js.js_array Js.t =
    Js.Unsafe.fun_call
      (Js.Unsafe.js_expr
         {|(function (k) {
             try {
               return JSON.parse(localStorage.getItem(k) || '[]').filter(function (p) {
                 return Array.isArray(p) && typeof p[0] === 'string' &&
                   Number.isFinite(p[1]) && Number.isFinite(p[2]);
               });
             } catch (e) { return []; }
           })|})
      [| Js.Unsafe.inject (Js.string storage_key) |]
  in
  Array.to_list (Js.to_array a)
  |> List.map (fun p ->
      let num i = Js.float_of_number (Js.Unsafe.get p i) in
      { name = Js.to_string (Js.Unsafe.get p 0); lon = num 1; lat = num 2 })

let write places =
  let row p =
    Js.Unsafe.inject
      (Js.array
         [|
           Js.Unsafe.inject (Js.string p.name);
           Js.Unsafe.inject (Js.number_of_float p.lon);
           Js.Unsafe.inject (Js.number_of_float p.lat);
         |])
  in
  Js.to_bool
    (Js.Unsafe.fun_call
       (Js.Unsafe.js_expr
          "(function(k,v){ try { localStorage.setItem(k, JSON.stringify(v)); \
           return true; } catch(e){ return false; } })")
       [|
         Js.Unsafe.inject (Js.string storage_key);
         Js.Unsafe.inject (Js.array (Array.of_list (List.map row places)));
       |])

let key ~lon ~lat = Printf.sprintf "%.5f,%.5f" lon lat
let same ~lon ~lat p = String.equal (key ~lon ~lat) (key ~lon:p.lon ~lat:p.lat)
let is_empty t = List.is_empty t.stars

let find t ~lon ~lat =
  List.find_map
    (fun s -> if same ~lon ~lat s.place then Some s.place else None)
    t.stars

let update t =
  List.iter
    (fun s ->
      let x, y = Camera.to_screen t.cam (s.fx, s.fy) in
      let shown =
        x >. -15. && y >. -15.
        && x <. t.cam.width +. 15.
        && y <. t.cam.height +. 15.
      in
      s.el##.style##.display := Js.string (if shown then "block" else "none");
      if shown then begin
        Frame_clock.page_moves ();
        Js.Unsafe.set s.el##.style (Js.string "transform")
          (Js.string (Printf.sprintf "translate(%.1fpx,%.1fpx)" x y))
      end)
    t.stars

let pick t (px, py) =
  List.fold_left
    (fun best s ->
      let x, y = Camera.to_screen t.cam (s.fx, s.fy) in
      let d = Float.hypot (x -. px) (y -. py) in
      match best with
      | Some (_, d0) when d0 <=. d -> best
      | _ -> if d <=. 16. then Some (s.place, d) else best)
    None t.stars
  |> Option.map fst

let svg_star =
  {|<svg viewBox="0 0 24 24" width="22" height="22"><path d="M12 2.2l3 6.3 6.8.9-5 4.8 1.3 6.8L12 17.6 5.9 21l1.3-6.8-5-4.8 6.8-.9z" fill="#f5b301" stroke="#fff" stroke-width="1.4" stroke-linejoin="round" paint-order="stroke"/></svg>|}

let button label f =
  let b = Dom_html.createButton document in
  b##.textContent := Js.some (Js.string label);
  b##.onclick :=
    Dom_html.handler (fun _ ->
        f ();
        Js._false);
  b

let rec set_drawer_class t =
  let c = Js.string (if t.drawer_open then "open" else "") in
  Back.set "favourites" t.drawer_open (fun () -> close t);
  t.backdrop##.className := c;
  t.drawer##.className := c

and close t =
  t.drawer_open <- false;
  set_drawer_class t

let rec reload t =
  t.layer##.innerHTML := Js.string "";
  t.stars <-
    List.map
      (fun place ->
        let el = Dom_html.createDiv document in
        el##.className := Js.string "fav-star";
        el##.innerHTML := Js.string svg_star;
        Dom.appendChild t.layer el;
        let lat = Float.min 85.05112878 (Float.max (-85.05112878) place.lat) in
        {
          place;
          fx = Mercator.x_of_lon place.lon -. t.frame.origin_x;
          fy = Mercator.y_of_lat lat -. t.frame.origin_y;
          el;
        })
      (read ());
  update t;
  if t.drawer_open then fill t;
  t.on_change ()

(* From what is stored now, not what this tab last read: another may have changed it. *)
and change t f =
  let ok = write (f (read ())) in
  if ok then reload t;
  ok

and save t p =
  let p =
    {
      p with
      name =
        Js.to_string ((Js.string (String.trim p.name))##substring 0 max_name);
    }
  in
  change t (fun l ->
      if List.exists (same ~lon:p.lon ~lat:p.lat) l then
        List.map (fun q -> if same ~lon:p.lon ~lat:p.lat q then p else q) l
      else l @ [ p ])

and remove t ~lon ~lat =
  change t (List.filter (fun p -> not (same ~lon ~lat p)))

and fill t =
  t.body##.innerHTML := Js.string "";
  let div cls =
    let d = Dom_html.createDiv document in
    d##.className := Js.string cls;
    d
  in
  if is_empty t then begin
    let e = div "drawer-empty" in
    e##.textContent :=
      Js.some
        (Js.string
           (Tr.s "No favourite places yet. Tap a place on the map, then Save."));
    Dom.appendChild t.body e
  end
  else
    List.iter
      (fun { place = p; _ } ->
        let row = div "region-row" and acts = div "region-actions" in
        let go =
          button p.name (fun () ->
              close t;
              t.on_open p)
        in
        go##.className := Js.string "fav-name";
        Dom.appendChild acts
          (button (Tr.s "Rename") (fun () ->
               Js.Opt.iter
                 (Dom_html.window##prompt
                    (Js.string (Tr.s "Name of the place"))
                    (Js.string p.name))
                 (fun s ->
                   let name = String.trim (Js.to_string s) in
                   if not (String.equal name "") then
                     ignore (save t { p with name } : bool))));
        let del =
          button (Tr.s "Delete") (fun () ->
              ignore (remove t ~lon:p.lon ~lat:p.lat : bool))
        in
        del##.className := Js.string "danger";
        Dom.appendChild acts del;
        Dom.appendChild row go;
        Dom.appendChild row acts;
        Dom.appendChild t.body row)
      t.stars

let toggle_drawer t =
  t.drawer_open <- not t.drawer_open;
  if t.drawer_open then fill t;
  set_drawer_class t

let create ~cam ~frame ~on_open ~on_change =
  let div id =
    let d = Dom_html.createDiv document in
    d##.id := Js.string id;
    d
  in
  let layer = div "favourites"
  and backdrop = div "fav-backdrop"
  and drawer = div "fav-drawer" in
  let head = Dom_html.createDiv document
  and title = Dom_html.createDiv document
  and body = Dom_html.createDiv document in
  head##.className := Js.string "drawer-head";
  title##.className := Js.string "drawer-title";
  title##.textContent := Js.some (Js.string (Tr.s "Favourite places"));
  body##.className := Js.string "drawer-body";
  let t =
    {
      cam;
      frame;
      layer;
      backdrop;
      drawer;
      body;
      on_open;
      on_change;
      stars = [];
      drawer_open = false;
    }
  in
  let x = button "×" (fun () -> close t) in
  x##.className := Js.string "drawer-close";
  x##setAttribute (Js.string "aria-label") (Js.string (Tr.s "Close"));
  Dom.appendChild head title;
  Dom.appendChild head x;
  Dom.appendChild drawer head;
  Dom.appendChild drawer body;
  List.iter
    (fun e -> Dom.appendChild document##.body e)
    [ layer; backdrop; drawer ];
  let on target typ f =
    ignore
      (Dom_html.addEventListener target typ
         (Dom_html.handler (fun e ->
              f e;
              Js._true))
         Js._false)
  in
  on backdrop Dom_html.Event.click (fun _ -> close t);
  on document Dom_html.Event.keydown (fun e ->
      if t.drawer_open && e##.keyCode = 27 then close t);
  on Dom_html.window (Dom_html.Event.make "storage") (fun _ -> reload t);
  reload t;
  t
