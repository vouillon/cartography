open Js_of_ocaml

type t = {
  button : Dom_html.buttonElement Js.t;
  list : Dom_html.divElement Js.t;
  mutable is_open : bool;
}

let document = Dom_html.document

let icon =
  {|<svg viewBox="0 0 24 24" fill="none" stroke="currentColor" stroke-width="2" stroke-linecap="round"><path d="M4 6.5h16M4 12h16M4 17.5h16"/></svg>|}

let set_open t v =
  t.is_open <- v;
  t.list##.className := Js.string (if v then "open" else "");
  t.button##setAttribute
    (Js.string "aria-expanded")
    (Js.string (if v then "true" else "false"))

let item t ~id ~icon ~label f =
  let b = Dom_html.createButton document in
  b##.id := Js.string id;
  b##.className := Js.string "menu-item";
  b##.innerHTML := Js.string icon;
  let text = Dom_html.createSpan document in
  text##.textContent := Js.some (Js.string label);
  Dom.appendChild b text;
  b##.onclick :=
    Dom_html.handler (fun _ ->
        set_open t false;
        f ();
        Js._false);
  Dom.appendChild t.list b;
  b

let create () =
  let root = Dom_html.createDiv document in
  root##.id := Js.string "menu";
  let button = Dom_html.createButton document in
  button##.id := Js.string "btn-menu";
  button##.className := Js.string "map-btn";
  button##.innerHTML := Js.string icon;
  button##.title := Js.string "Menu";
  button##setAttribute (Js.string "aria-label") (Js.string "Menu");
  let list = Dom_html.createDiv document in
  list##.id := Js.string "menu-list";
  let t = { button; list; is_open = false } in
  set_open t false;
  Dom.appendChild root button;
  Dom.appendChild root list;
  Dom.appendChild document##.body root;
  button##.onclick :=
    Dom_html.handler (fun _ ->
        set_open t (not t.is_open);
        Js._false);
  let on target typ f =
    ignore
      (Dom_html.addEventListener target typ
         (Dom_html.handler (fun e ->
              f e;
              Js._true))
         Js._false)
  in
  on root Dom_html.Event.pointerdown Dom_html.stopPropagation;
  on document Dom_html.Event.pointerdown (fun _ ->
      if t.is_open then set_open t false);
  on document Dom_html.Event.keydown (fun e ->
      if t.is_open && e##.keyCode = 27 then set_open t false);
  t
