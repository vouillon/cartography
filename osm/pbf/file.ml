type blob = { kind : string; offset : int; data : string }

let max_header_size = 64 * 1024
let max_blob_size = 32 * 1024 * 1024

let really_read ic n what =
  match In_channel.really_input_string ic n with
  | Some s -> s
  | None -> Wire.malformed "truncated file (in %s)" what

let read_blob ic =
  let offset = Int64.to_int (In_channel.pos ic) in
  match In_channel.input_char ic with
  | None -> None
  | Some c0 ->
      let rest = really_read ic 3 "blob header length" in
      let len =
        (Char.code c0 lsl 24)
        lor (Char.code rest.[0] lsl 16)
        lor (Char.code rest.[1] lsl 8)
        lor Char.code rest.[2]
      in
      if len > max_header_size then
        Wire.malformed "blob header at offset %d: size %d exceeds %d" offset len
          max_header_size;
      let header = really_read ic len "blob header" in
      let c = Wire.cursor header in
      let kind = ref None and datasize = ref None in
      while not (Wire.at_end c) do
        let k = Wire.key c in
        match Wire.field_number k with
        | 1 ->
            Wire.expect k Wire.wt_length_delimited;
            kind := Some (Wire.string c)
        | 3 ->
            Wire.expect k Wire.wt_varint;
            datasize := Some (Wire.varint c)
        | _ -> Wire.skip c k
      done;
      let kind, datasize =
        match (!kind, !datasize) with
        | Some t, Some d -> (t, d)
        | _ ->
            Wire.malformed "blob header at offset %d: missing type or datasize"
              offset
      in
      if datasize < 0 || datasize > max_blob_size then
        Wire.malformed "blob at offset %d: size %d exceeds %d" offset datasize
          max_blob_size;
      let data = really_read ic datasize "blob" in
      Some { kind; offset; data }

let inflate s ~pos ~len ~raw_size =
  let zs = Zlib.inflate_init true in
  Fun.protect
    ~finally:(fun () -> try Zlib.inflate_end zs with Zlib.Error _ -> ())
    (fun () ->
      let out = Bytes.create raw_size in
      let finished, used_in, used_out =
        try Zlib.inflate_string zs s pos len out 0 raw_size Zlib.Z_FINISH
        with Zlib.Error (f, msg) -> Wire.malformed "zlib: %s: %s" f msg
      in
      if not finished then
        Wire.malformed "zlib: data does not inflate to raw_size %d" raw_size;
      if used_out <> raw_size then
        Wire.malformed "zlib: inflated to %d bytes, raw_size is %d" used_out
          raw_size;
      if used_in <> len then
        Wire.malformed "zlib: %d trailing bytes after the stream" (len - used_in);
      Bytes.unsafe_to_string out)

let decompress s =
  let c = Wire.cursor s in
  let raw_size = ref None and data = ref None in
  while not (Wire.at_end c) do
    let k = Wire.key c in
    let field = Wire.field_number k in
    match field with
    | 2 ->
        Wire.expect k Wire.wt_varint;
        raw_size := Some (Wire.varint c)
    | 1 | 3 | 4 | 5 | 6 | 7 ->
        Wire.expect k Wire.wt_length_delimited;
        let pos = Wire.length_delimited c in
        data := Some (field, pos, c.pos - pos)
    | _ -> Wire.skip c k
  done;
  match !data with
  | None -> Wire.malformed "blob without data"
  | Some (1, pos, len) -> String.sub s pos len
  | Some (3, pos, len) -> (
      match !raw_size with
      | None -> Wire.malformed "zlib blob without raw_size"
      | Some n when n < 0 || n > max_blob_size ->
          Wire.malformed "blob raw_size %d exceeds %d" n max_blob_size
      | Some raw_size -> inflate s ~pos ~len ~raw_size)
  | Some (field, _, _) ->
      let name =
        match field with
        | 4 -> "lzma"
        | 5 -> "bzip2"
        | 6 -> "lz4"
        | 7 -> "zstd"
        | _ -> assert false
      in
      Wire.unsupported "%s-compressed blobs are not supported (only raw and zlib)" name

let read_header ic =
  match read_blob ic with
  | None -> Wire.malformed "empty file"
  | Some { kind = "OSMHeader"; data; _ } -> Header.decode (decompress data)
  | Some { kind; _ } ->
      Wire.malformed "first blob has type %S, expected \"OSMHeader\"" kind
