type impl = Ocaml | Rust

let impl =
  ref (match Sys.getenv_opt "OSMNG_KERNELS" with Some "rust" -> Rust | _ -> Ocaml)

let set i = impl := i
let current () = !impl

let radix_sort keys idx tmp_keys tmp_idx ~len ~bits =
  match !impl with
  | Ocaml -> Reference.radix_sort keys idx tmp_keys tmp_idx ~len ~bits
  | Rust -> Rust.radix_sort keys idx tmp_keys tmp_idx ~len ~bits
