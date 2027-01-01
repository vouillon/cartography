open Js_of_ocaml

let error msg =
  Promise.error_of_any
    (Js.Unsafe.inject (new%js Js.error_constr (Js.string msg)))

let reject msg = Promise.reject (error msg)

let fetch url =
  Fetch.fetch (Js.string url)
  |> Promise.then_ (fun (r : Fetch.response Js.t) ->
      if Js.to_bool r##.ok then Promise.resolve r
      else reject (Printf.sprintf "%s: HTTP %d" url r##.status))

let buffer url =
  fetch url |> Promise.then_ (fun (r : Fetch.response Js.t) -> r##arrayBuffer)

let text url =
  fetch url
  |> Promise.then_ (fun (r : Fetch.response Js.t) -> r##text)
  |> Promise.map Js.to_string

let reading f =
  try f () with Map_format.Container.Format_error m | Failure m -> reject m

let both a b =
  Promise.all [ Promise.map ignore a; Promise.map ignore b ]
  |> Promise.then_ (fun _ ->
      a |> Promise.then_ (fun a -> Promise.map (fun b -> (a, b)) b))
