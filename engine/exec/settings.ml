let memory = Atomic.make None

let set_memory m =
  (match m with
  | Some b when b < 1 -> invalid_arg "Settings.set_memory"
  | _ -> ());
  Atomic.set memory m

let set_domains = Engine_pool.Pool.set_domains
let memory () = Atomic.get memory
let domains = Engine_pool.Pool.domains

let parse_size s =
  let s = String.trim s in
  let n = String.length s in
  if n = 0 then None
  else
    let unit, digits =
      match Char.lowercase_ascii s.[n - 1] with
      | 'k' -> (1 lsl 10, String.sub s 0 (n - 1))
      | 'm' -> (1 lsl 20, String.sub s 0 (n - 1))
      | 'g' -> (1 lsl 30, String.sub s 0 (n - 1))
      | _ -> (1, s)
    in
    match int_of_string_opt (String.trim digits) with
    | Some v when v > 0 -> Some (v * unit)
    | _ -> None

let chunk_rows = Atomic.make 65_536

let set_chunk_rows n =
  if n < 1 then invalid_arg "Settings.set_chunk_rows";
  Atomic.set chunk_rows n

let chunk_rows () = Atomic.get chunk_rows
