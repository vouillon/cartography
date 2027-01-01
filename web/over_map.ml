open Js_of_ocaml

(* A finger that taps moves a little. *)
let drag_px = 8.

(* The gestures capture the pointer: what follows goes to the canvas by itself. *)
let give (canvas : Dom_html.canvasElement Js.t) (event : #Dom_html.event Js.t) =
  let copy : Dom_html.event Js.t =
    Js.Unsafe.new_obj
      (Js.Unsafe.get event "constructor")
      [| Js.Unsafe.inject event##._type; Js.Unsafe.inject event |]
  in
  (* That of the copy is now, and would change the speed of a fling. *)
  let time =
    object%js
      val value = event##.timeStamp
    end
  in
  ignore
    (Js.Unsafe.global##._Object##defineProperty
       copy (Js.string "timeStamp") time);
  ignore (canvas##dispatchEvent copy)

let distance (a : Dom_html.pointerEvent Js.t) (b : Dom_html.pointerEvent Js.t) =
  Float.hypot
    (Js.to_float b##.clientX -. Js.to_float a##.clientX)
    (Js.to_float b##.clientY -. Js.to_float a##.clientY)

let install (layer : Dom_html.divElement Js.t) ~canvas ~motion =
  let on target event f =
    ignore
      (Dom_html.addEventListener target event
         (Dom_html.handler (fun e ->
              f e;
              Js._true))
         Js._true)
  in
  (* The press on an element that may still be a click. *)
  let held : Dom_html.pointerEvent Js.t option ref = ref None
  (* The last press was for the map: its click is none. *)
  and taken = ref false in
  let take press =
    held := None;
    taken := true;
    give canvas press
  in
  on Dom_html.window Dom_html.Event.pointerdown (fun e ->
      (* A second finger makes no click. *)
      if Js.to_bool e##.isPrimary then held := None else Option.iter take !held);
  on layer Dom_html.Event.pointerdown (fun e ->
      if e##.button = 0 then
        (* A press that stops a fling is no click either. *)
        if Js.to_bool e##.isPrimary && not (Motion.flinging motion) then begin
          held := Some e;
          taken := false
        end
        else take e);
  on Dom_html.window Dom_html.Event.pointermove (fun e ->
      match !held with
      | Some press when press##.pointerId = e##.pointerId ->
          if e##.buttons = 0 then held := None
          else if distance press e >. drag_px then begin
            take press;
            Dom_html.stopPropagation e;
            give canvas e
          end
      | Some _ | None -> ());
  let release _ = held := None in
  on Dom_html.window Dom_html.Event.pointerup release;
  on Dom_html.window Dom_html.Event.pointercancel release;
  on layer Dom_html.Event.click (fun e ->
      let by_keyboard = (Js.Unsafe.coerce e)##.detail = 0 in
      if !taken && not by_keyboard then begin
        Dom.preventDefault e;
        Dom_html.stopPropagation e
      end);
  ignore
    (Dom_html.addEventListenerWithOptions layer Dom_html.Event.wheel
       ~passive:Js._false
       (Dom_html.handler (fun e ->
            give canvas e;
            Js._false)));
  (* The browser would drag a link or select a text instead. *)
  on layer Dom_html.Event.dragstart Dom.preventDefault;
  on layer (Dom_html.Event.make "selectstart") Dom.preventDefault
