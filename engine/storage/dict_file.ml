module A = Bigarray.Array1

let fail = Storage_error.fail

type t = { dir : string; dict : Dict.t; mutable persisted : int }

let data_path dir = Filename.concat dir "data"
let ends_path dir = Filename.concat dir "ends"
let file_size path = try (Unix.stat path).st_size with Unix.Unix_error _ -> 0

let map path kind n =
  if n = 0 then A.create kind Bigarray.c_layout 0
  else
    let fd = Unix.openfile path [ Unix.O_RDONLY ] 0 in
    Fun.protect
      ~finally:(fun () -> Unix.close fd)
      (fun () ->
        Bigarray.array1_of_genarray
          (Unix.map_file fd kind Bigarray.c_layout false [| n |]))

let open_ dir =
  if Sys.big_endian then fail "%s: dictionary files are little-endian" dir;
  (try if not (Sys.is_directory dir) then fail "%s is not a directory" dir
   with Sys_error _ -> Unix.mkdir dir 0o755);
  List.iter
    (fun p ->
      if not (Sys.file_exists p) then Out_channel.with_open_bin p ignore)
    [ data_path dir; ends_path dir ];
  let count = file_size (ends_path dir) / 8 in
  let size = file_size (data_path dir) in
  let ends = map (ends_path dir) Bigarray.int64 count in
  let data = map (data_path dir) Bigarray.char size in
  let dict =
    try Dict.of_buffers ~data ~ends
    with Invalid_argument _ ->
      fail
        "%s: the dictionary is corrupted (string ends out of order or past the \
         data)"
        dir
  in
  Dict.set_persistent dict;
  { dir; dict; persisted = count }

let dict t = t.dict
let persisted t = t.persisted
let bytes t = file_size (data_path t.dir) + file_size (ends_path t.dir)

let persist t =
  let n = Dict.size t.dict in
  if n > t.persisted then begin
    (* Another handle may have appended strings since this one was opened: the
       codes given here would then be wrong. *)
    if file_size (ends_path t.dir) / 8 <> t.persisted then
      fail
        "%s: the dictionary was extended by another writer since the database \
         was opened (one writer at a time)"
        t.dir;
    let data_fd =
      Unix.openfile (data_path t.dir) [ Unix.O_WRONLY; Unix.O_APPEND ] 0o644
    in
    let ends_fd = Unix.openfile (ends_path t.dir) [ Unix.O_WRONLY ] 0o644 in
    Fun.protect
      ~finally:(fun () ->
        Unix.close data_fd;
        Unix.close ends_fd)
      (fun () ->
        let write_all fd buf len =
          let rec go pos =
            if pos < len then go (pos + Unix.write fd buf pos (len - pos))
          in
          go 0
        in
        (* Drop a partial word left by an interrupted append before streaming new ends. *)
        ignore (Unix.lseek ends_fd (8 * t.persisted) Unix.SEEK_SET : int);
        Unix.ftruncate ends_fd (8 * t.persisted);
        let chunk_bytes = 4 * 1024 * 1024 in
        let data_buf = ref (Bytes.create chunk_bytes) in
        let data_len = ref 0 in
        let ends_buf = Bytes.create chunk_bytes in
        let ends_len = ref 0 in
        let flush_data () =
          if !data_len > 0 then begin
            write_all data_fd !data_buf !data_len;
            data_len := 0
          end
        in
        let flush_ends () =
          if !ends_len > 0 then begin
            flush_data ();
            write_all ends_fd ends_buf !ends_len;
            ends_len := 0
          end
        in
        let offset = ref (Unix.fstat data_fd).st_size in
        for code = t.persisted to n - 1 do
          let slen = Dict.byte_length t.dict code in
          if !data_len + slen > Bytes.length !data_buf then begin
            flush_data ();
            if slen > Bytes.length !data_buf then data_buf := Bytes.create slen
          end;
          Dict.blit_bytes t.dict code !data_buf !data_len;
          data_len := !data_len + slen;
          offset := !offset + slen;
          if !ends_len + 8 > chunk_bytes then flush_ends ();
          Bytes.set_int64_le ends_buf !ends_len (Int64.of_int !offset);
          ends_len := !ends_len + 8
        done;
        flush_data ();
        Unix.fsync data_fd;
        flush_ends ();
        Unix.fsync ends_fd);
    t.persisted <- n
  end
