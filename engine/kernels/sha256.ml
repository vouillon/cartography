(* The stub neither allocates nor raises; the digest is written into [out]. *)
external sha256_unsafe :
  string ->
  (int[@untagged]) ->
  (int[@untagged]) ->
  bytes ->
  (int[@untagged]) ->
  unit = "caml_osmk_sha256_byte" "caml_osmk_sha256"
[@@noalloc]

let digest ~accel s ~pos ~len =
  if pos < 0 || len < 0 || pos > String.length s - len then
    invalid_arg "Sha256.substring";
  let out = Bytes.create 32 in
  sha256_unsafe s pos len out (if accel then 1 else 0);
  Bytes.unsafe_to_string out

let substring s ~pos ~len = digest ~accel:true s ~pos ~len
let substring_portable s ~pos ~len = digest ~accel:false s ~pos ~len
let string s = substring s ~pos:0 ~len:(String.length s)
