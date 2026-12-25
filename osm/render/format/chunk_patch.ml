let fail fmt = Printf.ksprintf (fun s -> raise (Container.Format_error s)) fmt
let max_size = 1 lsl 24

type header = { size : int; payload : int; ops : int; pos : int }

let get s ~pos =
  try Bp32.get_uleb_int s ~pos with Bp32.Format_error e -> fail "patch: %s" e

let header s =
  let pos = ref 0 in
  let size = get s ~pos in
  let payload = get s ~pos in
  let ops = get s ~pos in
  let deflated = String.length s - !pos in
  if size > max_size || payload > max_size then
    fail "patch: %d bytes from %d" size payload;
  (* The largest ratio of deflate. *)
  if payload / 1032 > deflated then
    fail "patch: %d bytes from %d deflated" payload deflated;
  if ops > payload then fail "patch: %d bytes of operations of %d" ops payload;
  { size; payload; ops; pos = !pos }

let apply h ~references ~payload =
  if String.length payload <> h.payload || h.ops > h.payload then
    fail "patch: a payload of %d bytes, not %d" (String.length payload)
      h.payload;
  let from =
    match references with [ r ] -> r | _ -> String.concat "" references
  in
  let out = Bytes.create h.size in
  let at = ref 0 and literal = ref h.ops in
  let copy src pos len =
    if pos < 0 || len > String.length src - pos || len > h.size - !at then
      fail "patch: a copy of %d bytes at %d" len pos;
    Bytes.blit_string src pos out !at len;
    at := !at + len
  in
  let pos = ref 0 and last = ref false and end_ = ref 0 in
  let get_op () =
    if !pos >= h.ops then fail "patch: truncated operations";
    let v = get payload ~pos in
    if !pos > h.ops then fail "patch: truncated operations";
    v
  in
  while not !last do
    let n = get_op () in
    copy payload !literal n;
    literal := !literal + n;
    last := !pos = h.ops;
    if not !last then begin
      let move = Bp32.unzigzag32 (get_op ()) in
      let start = !end_ + move in
      let length = get_op () in
      copy from start length;
      end_ := start + length
    end
  done;
  if !at <> h.size || !literal <> h.payload then
    fail "patch: %d bytes made of %d, %d literals left" !at h.size
      (h.payload - !literal);
  Bytes.unsafe_to_string out

let to_string ~size ~ops ~literals ~deflate =
  let payload = ops ^ literals in
  if size > max_size || String.length payload > max_size then
    invalid_arg "Chunk_patch.to_string: too large";
  let b = Buffer.create 1024 in
  Bp32.put_uleb_int b size;
  Bp32.put_uleb_int b (String.length payload);
  Bp32.put_uleb_int b (String.length ops);
  Buffer.add_string b (deflate payload);
  Buffer.contents b
