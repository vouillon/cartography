open Js_of_ocaml

type t = {
  panel : Dom_html.divElement Js.t;
  handle : Dom_html.buttonElement Js.t;
}

let document = Dom_html.document

let on_phone () =
  Js.to_bool (Js.Unsafe.js_expr "matchMedia('(max-width: 639px)').matches")

let attribute = Js.string "data-collapsed"
let is_collapsed t = Js.to_bool (t.panel##hasAttribute attribute)

let collapse t v =
  if v then t.panel##setAttribute attribute (Js.string "")
  else t.panel##removeAttribute attribute;
  t.handle##setAttribute
    (Js.string "aria-expanded")
    (Js.string (if v then "false" else "true"))

(* The space taken by the panels at the bottom. *)
let panels : Dom_html.divElement Js.t list ref = ref []

let measure () =
  let h =
    if on_phone () then
      List.fold_left (fun h p -> max h p##.offsetHeight) 0 !panels
    else 0
  in
  ignore
    (Js.Unsafe.meth_call
       (Js.Unsafe.get document##.body "style")
       "setProperty"
       [|
         Js.Unsafe.inject (Js.string "--sheet");
         Js.Unsafe.inject (Js.string (Printf.sprintf "%dpx" h));
       |]
      : Js.Unsafe.any)

let observer =
  lazy
    (Js.Unsafe.fun_call
       (Js.Unsafe.js_expr
          "(function (f) { addEventListener('resize', f); return new \
           ResizeObserver(f); })")
       [| Js.Unsafe.inject (Js.wrap_callback (fun _ -> measure ())) |]
      : Js.Unsafe.any)

(* The handle gives the height while it is dragged, between those of the two states. *)
let set_drag t ~close =
  let height v =
    t.panel##.style##.height
    := Js.string
         (match v with Some h -> Printf.sprintf "%.0fpx" h | None -> "")
  in
  let natural v =
    let was = is_collapsed t in
    height None;
    collapse t v;
    let h = float t.panel##.offsetHeight in
    collapse t was;
    h
  in
  let drag = ref None in
  let on typ f =
    ignore
      (Dom_html.addEventListener t.handle (Dom_html.Event.make typ)
         (Dom_html.handler (fun (e : Dom_html.event Js.t) ->
              f (Js.Unsafe.coerce e : Dom_html.pointerEvent Js.t);
              Js._true))
         Js._false)
  in
  let y (e : Dom_html.pointerEvent Js.t) = Js.to_float e##.clientY in
  on "pointerdown" (fun e ->
      let from = float t.panel##.offsetHeight in
      let low = natural true and high = natural false in
      ignore
        (Js.Unsafe.meth_call t.handle "setPointerCapture"
           [| Js.Unsafe.inject e##.pointerId |]
          : Js.Unsafe.any);
      drag := Some (y e, from, low, high, ref false));
  on "pointermove" (fun e ->
      Option.iter
        (fun (y0, from, low, high, moved) ->
          let dy = y e -. y0 in
          if Float.abs dy >. 4. then moved := true;
          if !moved then begin
            t.panel##.classList##add (Js.string "dragged");
            (* Its whole contents, cut at the height given. *)
            collapse t false;
            height (Some (Float.max low (Float.min high (from -. dy))))
          end)
        !drag);
  let stop ~cancelled e =
    Option.iter
      (fun (y0, from, low, high, moved) ->
        drag := None;
        t.panel##.classList##remove (Js.string "dragged");
        height None;
        let dy = y e -. y0 in
        if cancelled then collapse t (from <. (low +. high) /. 2.)
        else if not !moved then
          (* A press. *)
          collapse t (not (is_collapsed t))
        else if from -. dy <. low -. 50. then begin
          collapse t false;
          close ()
        end
        else if Float.abs dy <. 24. then collapse t (from <. (low +. high) /. 2.)
        else collapse t (dy >. 0.))
      !drag
  in
  on "pointerup" (stop ~cancelled:false);
  on "pointercancel" (stop ~cancelled:true);
  (* From the keyboard; presses are above. *)
  ignore
    (Dom_html.addEventListener t.handle Dom_html.Event.keydown
       (Dom_html.handler (fun e ->
            if e##.keyCode = 13 || e##.keyCode = 32 then begin
              collapse t (not (is_collapsed t));
              Js._false
            end
            else Js._true))
       Js._false)

let attach panel ~close =
  let handle = Dom_html.createButton document in
  handle##.className := Js.string "sheet-handle";
  handle##setAttribute (Js.string "aria-label")
    (Js.string (Tr.s "Show more or less"));
  Dom.insertBefore panel handle panel##.firstChild;
  let t = { panel; handle } in
  collapse t false;
  set_drag t ~close;
  panels := panel :: !panels;
  ignore
    (Js.Unsafe.meth_call (Lazy.force observer) "observe"
       [| Js.Unsafe.inject panel |]
      : Js.Unsafe.any);
  t
