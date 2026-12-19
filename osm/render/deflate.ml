external deflate_raw_c : int -> string -> string = "caml_osm_render_deflate_raw"

let deflate_raw ~level s = deflate_raw_c level s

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
