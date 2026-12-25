open Js_of_ocaml

type shape = (float * float) array list

type t = {
  svg : Dom.element Js.t;
  group : Dom.element Js.t;  (** In frame coordinates. *)
  fills : Dom.element Js.t;
  lines : Dom.element Js.t;
  mutable empty : bool;
  mutable shown : bool;
  mutable last : string;  (** The transform and opacity set. *)
}

let fade_to = 9.5
let opacity zoom = Float.min 1. (Float.max 0. (fade_to -. zoom))

let el tag attrs =
  let e : Dom.element Js.t =
    Js.Unsafe.meth_call Dom_html.document "createElementNS"
      [|
        Js.Unsafe.inject (Js.string "http://www.w3.org/2000/svg");
        Js.Unsafe.inject (Js.string tag);
      |]
  in
  List.iter (fun (k, v) -> e##setAttribute (Js.string k) (Js.string v)) attrs;
  e

let create () =
  let svg =
    el "svg"
      [ ("id", "region-overlay"); ("aria-hidden", "true"); ("display", "none") ]
  in
  let group = el "g" [] in
  (* The opacity is the group's: regions that overlap (a department and its region)
     are not tinted twice. *)
  let fills = el "g" [ ("class", "fills") ]
  and lines = el "g" [ ("class", "lines") ] in
  Dom.appendChild group fills;
  Dom.appendChild group lines;
  Dom.appendChild svg group;
  Dom.appendChild Dom_html.document##.body svg;
  { svg; group; fills; lines; empty = true; shown = false; last = "" }

let path (shape : shape) =
  let b = Buffer.create 1024 in
  List.iter
    (fun ring ->
      Array.iteri
        (fun i (x, y) ->
          Buffer.add_string b
            (Printf.sprintf "%c%.0f %.0f" (if i = 0 then 'M' else 'L') x y))
        ring;
      Buffer.add_char b 'Z')
    shape;
  Buffer.contents b

let set_regions t shapes =
  List.iter
    (fun (g : Dom.element Js.t) ->
      Js.Unsafe.set g (Js.string "textContent") (Js.string ""))
    [ t.fills; t.lines ];
  List.iter
    (fun s ->
      let d = path s in
      Dom.appendChild t.fills (el "path" [ ("d", d) ]);
      Dom.appendChild t.lines (el "path" [ ("d", d) ]))
    shapes;
  t.empty <- List.is_empty shapes

let update t (cam : Camera.t) =
  let show = (not t.empty) && cam.zoom <. fade_to in
  if not (Bool.equal show t.shown) then begin
    t.shown <- show;
    if show then t.svg##removeAttribute (Js.string "display")
    else t.svg##setAttribute (Js.string "display") (Js.string "none")
  end;
  if show then begin
    Frame_clock.page_moves ();
    let s = Camera.pixels_per_unit cam in
    let x, y = Camera.to_screen cam (0., 0.) in
    let c = s *. cam.cos and d = s *. cam.sin in
    let transform =
      Printf.sprintf "matrix(%.9g %.9g %.9g %.9g %.2f %.2f)" c (-.d) (-.d) (-.c)
        x y
    and opacity = Printf.sprintf "%.2f" (opacity cam.zoom) in
    let key = transform ^ opacity in
    if not (String.equal key t.last) then begin
      t.last <- key;
      t.group##setAttribute (Js.string "transform") (Js.string transform);
      t.svg##setAttribute (Js.string "opacity") (Js.string opacity)
    end
  end
