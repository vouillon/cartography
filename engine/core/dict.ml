type t = {
  mutable strings : string array;
  mutable size : int;
  index : (string, int) Hashtbl.t;
}

let create () = { strings = Array.make 16 ""; size = 0; index = Hashtbl.create 16 }
let find d s = Hashtbl.find_opt d.index s

let add d s =
  match find d s with
  | Some code -> code
  | None ->
      if d.size = Array.length d.strings then begin
        let strings = Array.make (2 * d.size) "" in
        Array.blit d.strings 0 strings 0 d.size;
        d.strings <- strings
      end;
      let code = d.size in
      d.strings.(code) <- s;
      d.size <- code + 1;
      Hashtbl.add d.index s code;
      code

let get d code =
  if code < 0 || code >= d.size then invalid_arg "Dict.get";
  d.strings.(code)

let size d = d.size
