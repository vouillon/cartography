open Js_of_ocaml

type t = {
  backdrop : Dom_html.divElement Js.t;
  root : Dom_html.divElement Js.t;
  body : Dom_html.divElement Js.t;
  close_btn : Dom_html.buttonElement Js.t;
  on_close : unit -> unit;
  mutable is_open : bool;
}

let document = Dom_html.document
let body t = t.body
let is_open t = t.is_open

let set_open t v =
  t.is_open <- v;
  let cls base = Js.string (if v then base ^ " open" else base) in
  t.backdrop##.className := cls "drawer-backdrop";
  t.root##.className := cls "drawer"

let close t =
  if t.is_open then begin
    set_open t false;
    Back.set (Js.to_string t.root##.id) false ignore;
    t.on_close ()
  end

let show t =
  set_open t true;
  Back.set (Js.to_string t.root##.id) true (fun () -> close t);
  t.close_btn##focus

let create ?(on_close = ignore) ~id ~title () =
  let div cls =
    let d = Dom_html.createDiv document in
    d##.className := Js.string cls;
    d
  in
  let head = div "drawer-head" and name = div "drawer-title" in
  name##.textContent := Js.some (Js.string title);
  let close_btn = Dom_html.createButton document in
  close_btn##.className := Js.string "drawer-close";
  close_btn##.textContent := Js.some (Js.string "×");
  close_btn##setAttribute (Js.string "aria-label") (Js.string (Tr.s "Close"));
  let t =
    {
      backdrop = div "";
      root = div "";
      body = div "drawer-body";
      close_btn;
      on_close;
      is_open = false;
    }
  in
  t.root##.id := Js.string id;
  t.root##setAttribute (Js.string "role") (Js.string "dialog");
  t.root##setAttribute (Js.string "aria-label") (Js.string title);
  Dom.appendChild head name;
  Dom.appendChild head close_btn;
  Dom.appendChild t.root head;
  Dom.appendChild t.root t.body;
  Dom.appendChild document##.body t.backdrop;
  Dom.appendChild document##.body t.root;
  set_open t false;
  let on target typ f =
    ignore (Dom_html.addEventListener target typ (Dom_html.handler f) Js._false)
  in
  let closes _ =
    close t;
    Js._false
  in
  on close_btn Dom_html.Event.click closes;
  on t.backdrop Dom_html.Event.click closes;
  on document Dom_html.Event.keydown (fun e ->
      if t.is_open && e##.keyCode = 27 then begin
        (* Not also what is under it. *)
        Dom_html.stopPropagation e;
        close t
      end;
      Js._true);
  t
