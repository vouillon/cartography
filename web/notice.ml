open Js_of_ocaml

let document = Dom_html.document
let before_reload = ref ignore

let reload () =
  !before_reload ();
  Back.stop ();
  Dom_html.window##.location##reload

(* The notice shown, and whether the user can close it. *)
let shown = ref None

let button cls label f =
  let b = Dom_html.createButton document in
  b##.className := Js.string cls;
  b##.textContent := Js.some (Js.string label);
  b##.onclick :=
    Dom_html.handler (fun _ ->
        f ();
        Js._false);
  b

let show ?(dismissable = true) ?(on_dismiss = ignore) message =
  let free =
    match !shown with
    | Some (el, true) when not dismissable ->
        Dom.removeChild document##.body el;
        true
    | Some _ -> false
    | None -> true
  in
  if free then begin
    let el = Dom_html.createDiv document in
    shown := Some (el, dismissable);
    el##.id := Js.string "notice";
    if not dismissable then el##.className := Js.string "alone";
    el##setAttribute (Js.string "role") (Js.string "status");
    let text = Dom_html.createSpan document in
    text##.textContent := Js.some (Js.string message);
    Dom.appendChild el text;
    Dom.appendChild el (button "notice-reload" (Tr.s "Reload") reload);
    if dismissable then begin
      let x =
        button "notice-close" "×" (fun () ->
            shown := None;
            Dom.removeChild document##.body el;
            on_dismiss ())
      in
      x##setAttribute (Js.string "aria-label") (Js.string (Tr.s "Later"));
      Dom.appendChild el x
    end;
    Dom.appendChild document##.body el
  end
