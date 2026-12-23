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
    let v = Bp32.get_uleb_int r.s ~pos in
    r.pos <- !pos;
    v
  end

let signed r = Bp32.unzigzag32 (get r)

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
