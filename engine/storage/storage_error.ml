exception Error of string

let fail fmt = Printf.ksprintf (fun s -> raise (Error s)) fmt
