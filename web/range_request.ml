open Js_of_ocaml

let fetch ?signal ?(browser_cache = false) url ~first ~last =
  let init : Fetch.requestInit Js.t = Js.Unsafe.obj [||] in
  init##.headers :=
    Fetch.headers_of_list
      [ ("Range", Printf.sprintf "bytes=%.0f-%.0f" first last) ];
  if not browser_cache then init##.cache := Js.string "no-store";
  Option.iter (fun s -> Js.Unsafe.set init (Js.string "signal") s) signal;
  Fetch.fetch_with_init (Js.string url) init
