(* The content hashes of a chunked map's chunks at build time: BLAKE2b-128 (OCaml's
   Digest.BLAKE128, C) against SHA-256 (Rust, kernels-rs: with the SHA extensions when
   the CPU has them, and portable), one domain, on the chunks of a map as the build hashes
   them (prefix and tail apart). Prints MB/s (MB = 10^6 bytes) per function.

     bench_hash MAP.map [PASSES]

   The data file is read chunk by chunk (memory: the largest chunk). *)

module M = Map_format.Map_manifest
module C = Map_format.Container

let () =
  let map = Sys.argv.(1) in
  let passes =
    if Array.length Sys.argv > 2 then int_of_string Sys.argv.(2) else 3
  in
  let m =
    M.read
      (C.source_of_string (In_channel.with_open_bin map In_channel.input_all))
  in
  if m.paging.index <> "" then
    M.load_index ~digest:Osm_render.Map_digest.digest m
      (C.source_of_string
         (In_channel.with_open_bin
            (Filename.concat (Filename.dirname map) m.paging.index)
            In_channel.input_all));
  let ic = open_in_bin (Filename.concat (Filename.dirname map) m.data) in
  let fns =
    [
      ( "BLAKE2b-128 (OCaml Digest, C)",
        fun s ~pos ~len -> Digest.BLAKE128.substring s pos len );
      ("SHA-256 (Rust, SHA extensions if any)", Engine_kernels.Sha256.substring);
      ("SHA-256 (Rust, portable)", Engine_kernels.Sha256.substring_portable);
    ]
  in
  let times = Array.make (List.length fns) 0.
  and bytes = ref 0
  and sizes = ref [] in
  Array.iter
    (fun (c : M.chunk) ->
      LargeFile.seek_in ic (Int64.of_float c.offset);
      let s = really_input_string ic c.length in
      bytes := !bytes + c.length;
      sizes := c.length :: !sizes;
      List.iteri
        (fun k (_, f) ->
          let t0 = Unix.gettimeofday () in
          for _ = 1 to passes do
            ignore (Sys.opaque_identity (f s ~pos:0 ~len:c.prefix));
            ignore
              (Sys.opaque_identity
                 (f s ~pos:c.prefix ~len:(c.length - c.prefix)))
          done;
          times.(k) <- times.(k) +. (Unix.gettimeofday () -. t0))
        fns)
    m.chunks;
  close_in ic;
  let a = Array.of_list !sizes in
  Array.sort compare a;
  let n = Array.length a in
  Printf.printf
    "%s: %d chunks, %.1f MB (median chunk %d bytes, max %d), %d passes, %s\n"
    map n
    (float !bytes /. 1e6)
    (if n > 0 then a.(n / 2) else 0)
    (if n > 0 then a.(n - 1) else 0)
    passes
    (M.content_hash_name m.content_hash);
  List.iteri
    (fun k (name, _) ->
      Printf.printf "  %-40s %8.0f MB/s  (%.3f s per pass)\n" name
        (float (passes * !bytes) /. 1e6 /. times.(k))
        (times.(k) /. float passes))
    fns
