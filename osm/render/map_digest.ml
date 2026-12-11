module M = Map_format.Map_manifest

let substring (kind : M.content_hash) s ~pos ~len =
  match kind with
  | Blake2b_128 -> Digest.BLAKE128.substring s pos len
  | Sha256_128 -> String.sub (Engine_kernels.Sha256.substring s ~pos ~len) 0 16

let digest kind s = substring kind s ~pos:0 ~len:(String.length s)
