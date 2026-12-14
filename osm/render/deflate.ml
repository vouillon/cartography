let deflate_raw ~level s =
  let zs = Zlib.deflate_init level false in
  Fun.protect
    ~finally:(fun () -> Zlib.deflate_end zs)
    (fun () ->
      let out = Buffer.create ((String.length s / 2) + 64) in
      let buf = Bytes.create 65536 in
      let rec go pos =
        let finished, used_in, used_out =
          Zlib.deflate_string zs s pos
            (String.length s - pos)
            buf 0 (Bytes.length buf) Zlib.Z_FINISH
        in
        Buffer.add_subbytes out buf 0 used_out;
        if not finished then go (pos + used_in)
      in
      go 0;
      Buffer.contents out)

let fail fmt =
  Printf.ksprintf (fun s -> raise (Map_format.Container.Format_error s)) fmt

let inflate_raw ~length s =
  let zs = Zlib.inflate_init false in
  Fun.protect
    ~finally:(fun () -> try Zlib.inflate_end zs with Zlib.Error _ -> ())
    (fun () ->
      (* One byte more than expected: a stream inflating to more is seen. *)
      let out = Bytes.create (length + 1) in
      let finished, used_in, used_out =
        try
          Zlib.inflate_string zs s 0 (String.length s) out 0 (length + 1)
            Zlib.Z_FINISH
        with Zlib.Error (f, msg) -> fail "deflate: %s: %s" f msg
      in
      if not finished then
        fail "deflate: the stream does not end within %d bytes" length;
      if used_out <> length then
        fail "deflate: %d bytes, expected %d" used_out length;
      if used_in <> String.length s then
        fail "deflate: %d bytes after the stream" (String.length s - used_in);
      Bytes.sub_string out 0 length)
