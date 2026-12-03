module A = Bigarray.Array1

type chars = (char, Bigarray.int8_unsigned_elt, Bigarray.c_layout) A.t

type t = {
  data : chars;  (** Base strings, concatenated. *)
  ends : Engine_buffer.int64s;  (** End offset of each base string. *)
  base : int;
  mutable tail : string array;  (** Strings added after the base. *)
  mutable tail_size : int;
  mutable index : (string, int) Hashtbl.t option;
  lock : Mutex.t;  (** For [index], [find] and [add]: queries run on several domains. *)
  mutable cache : (int * string) array;
      (** Base strings read recently, direct-mapped by code (allocated on first use):
          reading the same string again does not copy it again. Each slot holds an
          immutable pair, so that domains racing on a slot see a consistent one. *)
  mutable persistent : bool;
}

let cache_size = 1 lsl 16
let no_entry = (-1, "")

let empty_chars = A.create Bigarray.char Bigarray.c_layout 0

let create () =
  {
    data = empty_chars;
    ends = Engine_buffer.create Engine_buffer.int64 0;
    base = 0;
    tail = Array.make 16 "";
    tail_size = 0;
    index = None;
    lock = Mutex.create ();
    cache = [||];
    persistent = false;
  }

let of_buffers ~data ~ends =
  let n = A.dim ends in
  let prev = ref 0L in
  for i = 0 to n - 1 do
    let e = A.get ends i in
    if Int64.compare e !prev < 0 || Int64.compare e (Int64.of_int (A.dim data)) > 0 then
      invalid_arg "Dict.of_buffers: string ends are not increasing within the data";
    prev := e
  done;
  {
    data;
    ends;
    base = n;
    tail = Array.make 16 "";
    tail_size = 0;
    index = None;
    lock = Mutex.create ();
    cache = [||];
    persistent = false;
  }

let size d = d.base + d.tail_size
let base_size d = d.base
let start d i = if i = 0 then 0 else Int64.to_int (A.unsafe_get d.ends (i - 1))
let stop d i = Int64.to_int (A.unsafe_get d.ends i)

let get d code =
  if code < 0 || code >= size d then invalid_arg "Dict.get";
  if code >= d.base then d.tail.(code - d.base)
  else begin
    if Array.length d.cache = 0 then d.cache <- Array.make cache_size no_entry;
    let slot = code land (cache_size - 1) in
    match Array.unsafe_get d.cache slot with
    | c, str when c = code -> str
    | _ ->
        let s = start d code in
        let str = String.init (stop d code - s) (fun k -> A.unsafe_get d.data (s + k)) in
        Array.unsafe_set d.cache slot (code, str);
        str
  end

let index d =
  match d.index with
  | Some h -> h
  | None ->
      let h = Hashtbl.create (max 16 (size d)) in
      for code = 0 to size d - 1 do
        let s = get d code in
        if Hashtbl.mem h s then
          invalid_arg (Printf.sprintf "Dict: string %S appears twice in the dictionary" s);
        Hashtbl.add h s code
      done;
      d.index <- Some h;
      h

let find d s = Mutex.protect d.lock (fun () -> Hashtbl.find_opt (index d) s)

let add d s =
  Mutex.protect d.lock @@ fun () ->
  let h = index d in
  match Hashtbl.find_opt h s with
  | Some code -> code
  | None ->
      if d.tail_size = Array.length d.tail then begin
        let tail = Array.make (2 * d.tail_size) "" in
        Array.blit d.tail 0 tail 0 d.tail_size;
        d.tail <- tail
      end;
      let code = size d in
      d.tail.(d.tail_size) <- s;
      d.tail_size <- d.tail_size + 1;
      Hashtbl.add h s code;
      code

(* Byte [k] of a string: base strings are read in place. *)
let compare d1 c1 d2 c2 =
  if c1 < 0 || c1 >= size d1 || c2 < 0 || c2 >= size d2 then invalid_arg "Dict.compare";
  match (c1 >= d1.base, c2 >= d2.base) with
  | true, true -> String.compare d1.tail.(c1 - d1.base) d2.tail.(c2 - d2.base)
  | _ ->
      let char_of d c =
        if c >= d.base then
          let s = d.tail.(c - d.base) in
          ((fun k -> String.unsafe_get s k), String.length s)
        else
          let o = start d c in
          ((fun k -> A.unsafe_get d.data (o + k)), stop d c - o)
      in
      let g1, n1 = char_of d1 c1 and g2, n2 = char_of d2 c2 in
      let n = min n1 n2 in
      let rec go k =
        if k = n then Int.compare n1 n2
        else
          let a = g1 k and b = g2 k in
          if a = b then go (k + 1) else Char.compare a b
      in
      go 0

let set_persistent d = d.persistent <- true
let persistent d = d.persistent
