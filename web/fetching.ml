open Js_of_ocaml

let error msg =
  Promise.error_of_any
    (Js.Unsafe.inject (new%js Js.error_constr (Js.string msg)))

let reject msg = Promise.reject (error msg)

let buffer url =
  Fetch.fetch (Js.string url)
  |> Promise.then_ (fun (r : Fetch.response Js.t) ->
      if not (Js.to_bool r##.ok) then
        reject (Printf.sprintf "%s: HTTP %d" url r##.status)
      else r##arrayBuffer)

let both a b =
  Promise.all [ Promise.map ignore a; Promise.map ignore b ]
  |> Promise.then_ (fun _ ->
      a |> Promise.then_ (fun a -> Promise.map (fun b -> (a, b)) b))
