exception Error of string

let () =
  Printexc.register_printer (function
    | Error msg -> Some ("Engine error: " ^ msg)
    | _ -> None)

let fail fmt = Printf.ksprintf (fun msg -> raise (Error msg)) fmt
