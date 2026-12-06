module A = Bigarray.Array1

type chars = (char, Bigarray.int8_unsigned_elt, Bigarray.c_layout) A.t

(* See [index] below. *)
type index = { mutable slots : Engine_buffer.int32s; mutable count : int }

type t = {
  data : chars;  (** Base strings, concatenated. *)
  ends : Engine_buffer.int64s;  (** End offset of each base string. *)
  base : int;
  mutable tail : string array;  (** Strings added after the base. *)
  mutable tail_size : int;
  mutable index : index option;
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

(* ---- The index: string to code, for [find] and [add] ----

   Open addressing with linear probing, in an off-heap array of codes (-1: empty slot),
   hashing the bytes of a string where they are (base strings in [data], read in place).
   A [Hashtbl] of OCaml strings took about 80 bytes per string in the OCaml heap, all of
   it live for as long as the dictionary: a database's (France: 8.9 million strings) is
   built by any stage writing a string column, and the major GC then marked about 1 GB
   more on every cycle (2.5 GB of heap, a quarter of the CPU time in marking). Here it is
   4 to 8 bytes per string, which the GC does not scan. *)

let empty_slot = -1l

(* FNV-1a over the bytes (on 63-bit ints, so the offset basis loses its top bit), made non-negative. *)
let hash_string s =
  let h = ref 0x4bf29ce484222325 in
  for k = 0 to String.length s - 1 do
    h := (!h lxor Char.code (String.unsafe_get s k)) * 0x100000001b3
  done;
  !h land max_int

let hash_base (data : chars) o n =
  let h = ref 0x4bf29ce484222325 in
  for k = 0 to n - 1 do
    h := (!h lxor Char.code (A.unsafe_get data (o + k))) * 0x100000001b3
  done;
  !h land max_int

let hash_code d code =
  if code >= d.base then hash_string d.tail.(code - d.base)
  else
    let o = start d code in
    hash_base d.data o (stop d code - o)

(* String [code] of [d] equals [s]. *)
let equal_code d code s =
  if code >= d.base then String.equal d.tail.(code - d.base) s
  else
    let o = start d code in
    let n = String.length s in
    stop d code - o = n
    &&
    let rec go k = k = n || (A.unsafe_get d.data (o + k) = String.unsafe_get s k && go (k + 1)) in
    go 0

(* Strings [a] and [b] of [d] (base strings: no copy) are equal. *)
let equal_codes d a b =
  if b >= d.base then equal_code d a d.tail.(b - d.base)
  else if a >= d.base then equal_code d b d.tail.(a - d.base)
  else
    let oa = start d a and ob = start d b in
    let n = stop d a - oa in
    stop d b - ob = n
    &&
    let rec go k = k = n || (A.unsafe_get d.data (oa + k) = A.unsafe_get d.data (ob + k) && go (k + 1)) in
    go 0

(* The index has at least twice as many slots as codes. *)
let capacity_for n =
  let c = ref 16 in
  while !c < 2 * n do
    c := 2 * !c
  done;
  !c

let new_slots n =
  let slots = Engine_buffer.create Engine_buffer.int32 (capacity_for n) in
  A.fill slots empty_slot;
  slots

(* The slot of [s] (hash [h]): where its code is, or the empty slot where it goes. *)
let probe d slots h s =
  let mask = A.dim slots - 1 in
  let rec go i =
    let c = A.unsafe_get slots i in
    if c = empty_slot || equal_code d (Int32.to_int c) s then i else go ((i + 1) land mask)
  in
  go (h land mask)

(* Puts [code] in a free slot (it is not in the index). *)
let insert_new slots h code =
  let mask = A.dim slots - 1 in
  let rec go i = if A.unsafe_get slots i = empty_slot then A.unsafe_set slots i (Int32.of_int code) else go ((i + 1) land mask) in
  go (h land mask)

let index d =
  match d.index with
  | Some ix -> ix
  | None ->
      let n = size d in
      let slots = new_slots n in
      for code = 0 to n - 1 do
        let h = hash_code d code in
        let mask = A.dim slots - 1 in
        (* As [insert_new], checking that the string is not there yet. *)
        let rec go i =
          let c = A.unsafe_get slots i in
          if c = empty_slot then A.unsafe_set slots i (Int32.of_int code)
          else if equal_codes d (Int32.to_int c) code then
            invalid_arg (Printf.sprintf "Dict: string %S appears twice in the dictionary" (get d code))
          else go ((i + 1) land mask)
        in
        go (h land mask)
      done;
      let ix = { slots; count = n } in
      d.index <- Some ix;
      ix

let find_code d ix s =
  let i = probe d ix.slots (hash_string s) s in
  let c = A.unsafe_get ix.slots i in
  if c = empty_slot then None else Some (Int32.to_int c)

let find d s = Mutex.protect d.lock (fun () -> find_code d (index d) s)

let add_unlocked d ix s =
  match find_code d ix s with
  | Some code -> code
  | None ->
      if d.tail_size = Array.length d.tail then begin
        let tail = Array.make (2 * d.tail_size) "" in
        Array.blit d.tail 0 tail 0 d.tail_size;
        d.tail <- tail
      end;
      let code = size d in
      if code > Int32.to_int Int32.max_int then failwith "Dict.add: too many strings";
      d.tail.(d.tail_size) <- s;
      d.tail_size <- d.tail_size + 1;
      if 2 * (ix.count + 1) > A.dim ix.slots then begin
        (* Rehashed into twice the slots. *)
        let slots = new_slots (2 * (ix.count + 1)) in
        for c = 0 to code - 1 do
          insert_new slots (hash_code d c) c
        done;
        ix.slots <- slots
      end;
      insert_new ix.slots (hash_string s) code;
      ix.count <- ix.count + 1;
      code

let add d s =
  Mutex.protect d.lock @@ fun () ->
  add_unlocked d (index d) s

let remap_codes ~dst ~src ~src_codes ~pos ~dst_codes ~dpos ~len ?validity () =
  if len > 0 then
    Mutex.protect dst.lock @@ fun () ->
    let ix = index dst in
    let src_sz = size src in
    if src_sz <= max 4096 (len * 2) then begin
      let remap = Array.make src_sz (-1l) in
      match validity with
      | None ->
          for k = 0 to len - 1 do
            let sc = Int32.to_int (A.unsafe_get src_codes (pos + k)) in
            let dc = Array.unsafe_get remap sc in
            let dc =
              if dc <> -1l then dc
              else begin
                let c = Int32.of_int (add_unlocked dst ix (get src sc)) in
                Array.unsafe_set remap sc c;
                c
              end
            in
            A.unsafe_set dst_codes (dpos + k) dc
          done
      | Some v ->
          for k = 0 to len - 1 do
            if A.unsafe_get v (pos + k) = 0 then A.unsafe_set dst_codes (dpos + k) 0l
            else begin
              let sc = Int32.to_int (A.unsafe_get src_codes (pos + k)) in
              let dc = Array.unsafe_get remap sc in
              let dc =
                if dc <> -1l then dc
                else begin
                  let c = Int32.of_int (add_unlocked dst ix (get src sc)) in
                  Array.unsafe_set remap sc c;
                  c
                end
              in
              A.unsafe_set dst_codes (dpos + k) dc
            end
          done
    end
    else
      match validity with
      | None ->
          for k = 0 to len - 1 do
            let sc = Int32.to_int (A.unsafe_get src_codes (pos + k)) in
            A.unsafe_set dst_codes (dpos + k) (Int32.of_int (add_unlocked dst ix (get src sc)))
          done
      | Some v ->
          for k = 0 to len - 1 do
            if A.unsafe_get v (pos + k) = 0 then A.unsafe_set dst_codes (dpos + k) 0l
            else
              let sc = Int32.to_int (A.unsafe_get src_codes (pos + k)) in
              A.unsafe_set dst_codes (dpos + k) (Int32.of_int (add_unlocked dst ix (get src sc)))
          done

(* Byte [k] of a string: base strings are read in place without allocating closures. *)
let compare_base_str (data : chars) o n1 s =
  let n2 = String.length s in
  let n = min n1 n2 in
  let rec go k =
    if k = n then Int.compare n1 n2
    else
      let a = A.unsafe_get data (o + k) and b = String.unsafe_get s k in
      if a = b then go (k + 1) else Char.compare a b
  in
  go 0

let compare d1 c1 d2 c2 =
  if c1 < 0 || c1 >= size d1 || c2 < 0 || c2 >= size d2 then invalid_arg "Dict.compare";
  match (c1 >= d1.base, c2 >= d2.base) with
  | true, true -> String.compare d1.tail.(c1 - d1.base) d2.tail.(c2 - d2.base)
  | false, false ->
      let o1 = start d1 c1 and o2 = start d2 c2 in
      let n1 = stop d1 c1 - o1 and n2 = stop d2 c2 - o2 in
      let n = min n1 n2 in
      let rec go k =
        if k = n then Int.compare n1 n2
        else
          let a = A.unsafe_get d1.data (o1 + k) and b = A.unsafe_get d2.data (o2 + k) in
          if a = b then go (k + 1) else Char.compare a b
      in
      go 0
  | false, true ->
      let o1 = start d1 c1 in
      compare_base_str d1.data o1 (stop d1 c1 - o1) d2.tail.(c2 - d2.base)
  | true, false ->
      let o2 = start d2 c2 in
      -(compare_base_str d2.data o2 (stop d2 c2 - o2) d1.tail.(c1 - d1.base))

let set_persistent d = d.persistent <- true
let persistent d = d.persistent
