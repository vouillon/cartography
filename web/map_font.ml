open Js_of_ocaml
open Map_format

type t = {
  regular : Typed_array.arrayBuffer Js.t list;
  bold : Typed_array.arrayBuffer Js.t list;
}

(* Not that of a font of the page, which may have other files. *)
let family = "Cartography"

let css (s : Map_labels.style) ~dpr =
  Printf.sprintf
    {|%s%s%.2fpx %s, "Noto Sans", "DejaVu Sans", Roboto, "Helvetica Neue", Arial, sans-serif|}
    (if s.italic then "italic " else "")
    (if s.bold then "bold " else "")
    (s.size_px *. dpr) family

let loaded_fonts () : FontFace.fontFaceSet Js.t =
  let global = Js.Unsafe.global in
  if Js.Optdef.test global##.document then Dom_html.document##.fonts
  else global##.fonts (* of a worker *)

let load { regular; bold } =
  let load_face weight contents =
    let face = FontFace.create_from_buffer (Js.string family) contents in
    face##.weight := Js.string weight;
    face##load
  in
  List.map (load_face "400") regular @ List.map (load_face "700") bold
  |> Promise.all
  |> Promise.map (fun faces ->
      let fonts = loaded_fonts () in
      List.iter (fun face -> ignore (fonts##add face)) faces)

class type message = object
  method regular :
    Typed_array.arrayBuffer Js.t Js.js_array Js.t Js.readonly_prop

  method bold : Typed_array.arrayBuffer Js.t Js.js_array Js.t Js.readonly_prop
end

let to_message { regular; bold } =
  let message : message Js.t =
    object%js
      val regular = Js.array (Array.of_list regular)
      val bold = Js.array (Array.of_list bold)
    end
  in
  Js.Unsafe.inject message

let of_message message =
  let message : message Js.t = Js.Unsafe.coerce message in
  let list files = Array.to_list (Js.to_array files) in
  { regular = list message##.regular; bold = list message##.bold }
