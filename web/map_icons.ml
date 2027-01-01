open Js_of_ocaml
open Map_format

type t = { url : string; drawings : string }

let first_delay_ms = 2000.
let longest_delay_ms = 60_000.

let load m ~url =
  if not (Map_manifest.has_icons_file m) then Promise.resolve None
  else
    let url = Filename.concat (Filename.dirname url) m.extras.icons_file in
    let rec attempt delay =
      Fetching.text url
      |> Promise.map (fun drawings -> Some { url; drawings })
      |> Promise.catch (fun _ ->
          Store.after delay
          |> Promise.then_ (fun () ->
              attempt (Float.min longest_delay_ms (2. *. delay))))
    in
    attempt first_delay_ms

let fill { drawings; _ } labels =
  match Label_layer.set_icon_paths labels drawings with
  | () -> true
  | exception Container.Format_error e ->
      Gl.report e;
      false
