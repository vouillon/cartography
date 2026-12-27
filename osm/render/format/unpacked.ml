type reader = { s : string; mutable pos : int }

let fail fmt = Printf.ksprintf (fun s -> raise (Container.Format_error s)) fmt
let reader s = { s; pos = 0 }
let left r = String.length r.s - r.pos
let pos r = r.pos

let byte r =
  if left r < 1 then fail "unpacked chunk: truncated";
  let c = Char.code (String.unsafe_get r.s r.pos) in
  r.pos <- r.pos + 1;
  c

(* Mostly of a byte. *)
let get r =
  let c = byte r in
  if c < 128 then c
  else begin
    let pos = ref (r.pos - 1) in
    let v =
      try Bp32.get_uleb_int r.s ~pos
      with Bp32.Format_error msg -> fail "unpacked chunk: %s" msg
    in
    r.pos <- !pos;
    v
  end

let get64 r =
  let c = byte r in
  if c < 128 then Int64.of_int c
  else begin
    let pos = ref (r.pos - 1) in
    let v =
      try Bp32.get_uleb128 r.s ~pos
      with Bp32.Format_error msg -> fail "unpacked chunk: %s" msg
    in
    r.pos <- !pos;
    v
  end

let min_int64 = Int64.of_int min_int
let max_int64 = Int64.of_int max_int

let signed64 r =
  let c = byte r in
  if c < 128 then Int64.of_int (Bp32.unzigzag32 c)
  else begin
    let pos = ref (r.pos - 1) in
    let u =
      try Bp32.get_uleb128 r.s ~pos
      with Bp32.Format_error msg -> fail "unpacked chunk: %s" msg
    in
    r.pos <- !pos;
    Bp32.unzigzag64 u
  end

let signed r =
  let v = signed64 r in
  if Int64.compare v min_int64 < 0 || Int64.compare v max_int64 > 0 then
    fail "unpacked chunk: signed value %Ld out of range" v;
  Int64.to_int v

let values r n f =
  if n < 0 || n > left r then
    fail "unpacked chunk: %d values, %d bytes" n (left r);
  Array.init n (fun _ -> f r)

let bytes r n =
  if n < 0 || n > left r then
    fail "unpacked chunk: %d bytes, %d left" n (left r);
  let s = String.sub r.s r.pos n in
  r.pos <- r.pos + n;
  s

let finish r =
  if left r <> 0 then fail "unpacked chunk: %d bytes too many" (left r)
