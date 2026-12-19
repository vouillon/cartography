module A = Bigarray.Array1
module B = Engine_buffer

let fail = Storage_error.fail
let version_v1 = 1
let version = 2
let magic = Int64.of_string "0x4c4f43474e4d534f" (* "OSMNGCOL" little-endian *)

let magic_end =
  Int64.of_string "0x2e534e4d554c4f43" (* "COLUMNS." little-endian *)

let header_words = 2
let entry_words = 8
let trailer_words = 3

type entry = {
  offset : int;
  words : int;
  rows : int;
  nulls : int;
  zone : (int64 * int64) option;
  checksum : int;
}

(* ---- Writing ---- *)

type writer = {
  oc : Out_channel.t;
  scratch : Words.t;
  fast : bool;
  mutable written : int;  (** Words. *)
  mutable entries : entry list;  (** In reverse. *)
}

let create ?(scratch = false) path =
  let oc = Out_channel.open_bin path in
  let w =
    { oc; scratch = Words.create (); fast = scratch; written = 0; entries = [] }
  in
  Words.push w.scratch magic;
  Words.push w.scratch (Int64.of_int version);
  Words.output oc w.scratch;
  w.written <- header_words;
  w

type encoded_page = {
  words : Words.t;
  rows : int;
  nulls : int;
  zone : (int64 * int64) option;
  checksum : int;
}

let i32_zone = Some (Int64.of_int32 Int32.min_int, Int64.of_int32 Int32.max_int)

let fast_zone (type a) (c : a Column.t) =
  match Column.data c with Column.Ints32 _ -> i32_zone | _ -> None

let encode_page ?(scratch = false) ?buf c =
  let words =
    match buf with
    | Some w ->
        Words.clear w;
        w
    | None -> Words.create ()
  in
  let nulls, zone = Page.encode_with_stats ~fast:scratch words c in
  let n = Words.length words in
  {
    words;
    rows = Column.length c;
    nulls;
    zone = (if scratch then fast_zone c else zone);
    checksum =
      (if scratch then 0
       else Codec.checksum_v2 (Words.buffer words) ~pos:0 ~len:n);
  }

let write_encoded w p =
  let n = Words.length p.words in
  let entry =
    {
      offset = w.written;
      words = n;
      rows = p.rows;
      nulls = p.nulls;
      zone = p.zone;
      checksum = p.checksum;
    }
  in
  Words.output w.oc p.words;
  w.written <- w.written + n;
  w.entries <- entry :: w.entries

let add w c =
  Words.clear w.scratch;
  let nulls, zone = Page.encode_with_stats ~fast:w.fast w.scratch c in
  let n = Words.length w.scratch in
  let entry =
    {
      offset = w.written;
      words = n;
      rows = Column.length c;
      nulls;
      zone = (if w.fast then fast_zone c else zone);
      checksum =
        (if w.fast then 0
         else Codec.checksum_v2 (Words.buffer w.scratch) ~pos:0 ~len:n);
    }
  in
  Words.output w.oc w.scratch;
  w.written <- w.written + n;
  w.entries <- entry :: w.entries

let close w =
  Words.clear w.scratch;
  let push = Words.push w.scratch in
  let entries = List.rev w.entries in
  List.iter
    (fun e ->
      push (Int64.of_int e.offset);
      push (Int64.of_int e.words);
      push (Int64.of_int e.rows);
      push (Int64.of_int e.nulls);
      let has, mn, mx =
        match e.zone with None -> (0L, 0L, 0L) | Some (a, b) -> (1L, a, b)
      in
      push has;
      push mn;
      push mx;
      push (Int64.of_int e.checksum))
    entries;
  push (Int64.of_int (List.length entries));
  push (Int64.of_int w.written);
  push magic_end;
  Words.output w.oc w.scratch;
  Out_channel.close w.oc

let abort w = Out_channel.close_noerr w.oc

(* ---- Reading ---- *)

type t = {
  path : string;
  words : B.int64s;
  entries : entry array;
  verify : bool;
  checksum_v2 : bool;
}

let map path =
  if Sys.big_endian then fail "%s: column files are little-endian" path;
  let fd =
    try Unix.openfile path [ Unix.O_RDONLY ] 0
    with Unix.Unix_error (e, _, _) ->
      fail "%s: %s" path (Unix.error_message e)
  in
  Fun.protect
    ~finally:(fun () -> Unix.close fd)
    (fun () ->
      let size = (Unix.fstat fd).st_size in
      if size mod 8 <> 0 then
        fail "%s: size %d is not a whole number of words" path size;
      if size < 8 * (header_words + trailer_words) then
        fail "%s: truncated (%d bytes)" path size;
      let words =
        Bigarray.array1_of_genarray
          (Unix.map_file fd Bigarray.int64 Bigarray.c_layout false
             [| size / 8 |])
      in
      B.madvise_sequential words;
      words)

let open_ ?(scratch = false) path =
  let words = map path in
  let n = A.dim words in
  let get i = A.get words i in
  if not (Int64.equal (get 0) magic) then fail "%s: not a column file" path;
  let file_ver = get 1 in
  let checksum_v2 =
    if Int64.equal file_ver (Int64.of_int version) then true
    else if Int64.equal file_ver (Int64.of_int version_v1) then false
    else fail "%s: format version %Ld, expected %d" path file_ver version
  in
  if not (Int64.equal (get (n - 1)) magic_end) then
    fail "%s: truncated (no trailer)" path;
  let count = get (n - 3) and dir = get (n - 2) in
  let max_count = (n - header_words - trailer_words) / entry_words in
  if
    Int64.compare count 0L < 0
    || Int64.compare count (Int64.of_int max_count) > 0
  then fail "%s: invalid row group count %Ld" path count;
  let count = Int64.to_int count in
  if
    not
      (Int64.equal dir
         (Int64.of_int (n - trailer_words - (count * entry_words))))
  then fail "%s: directory offset %Ld does not match the file size" path dir;
  let dir = Int64.to_int dir in
  let entries =
    Array.init count (fun i ->
        let e k = get (dir + (i * entry_words) + k) in
        let int k what =
          let v = e k in
          if Int64.compare v 0L < 0 || Int64.compare v (Int64.of_int n) > 0 then
            fail "%s: row group %d: invalid %s %Ld" path i what v;
          Int64.to_int v
        in
        let offset = int 0 "offset" and words = int 1 "length" in
        if offset < header_words || offset + words > dir then
          fail "%s: row group %d: page out of the data section" path i;
        let rows = Int64.to_int (e 2) in
        if Int64.compare (e 2) 0L < 0 then
          fail "%s: row group %d: invalid row count" path i;
        let nulls = Int64.to_int (e 3) in
        if Int64.compare (e 3) 0L < 0 || nulls > rows then
          fail "%s: row group %d: invalid null count" path i;
        let zone = if Int64.equal (e 4) 0L then None else Some (e 5, e 6) in
        { offset; words; rows; nulls; zone; checksum = Int64.to_int (e 7) })
  in
  { path; words; entries; verify = not scratch; checksum_v2 }

let row_groups t = Array.length t.entries

let entry t i =
  if i < 0 || i >= Array.length t.entries then
    invalid_arg
      (Printf.sprintf "Column_file: row group %d of %d" i
         (Array.length t.entries));
  t.entries.(i)

let rows t i = (entry t i).rows
let null_count t i = (entry t i).nulls
let zone t i = (entry t i).zone

let advise_willneed t i =
  if i >= 0 && i < Array.length t.entries then begin
    let e = Array.unsafe_get t.entries i in
    if e.words >= 8192 then
      B.madvise_willneed t.words (e.offset lsl 3) (e.words lsl 3)
  end

let release t =
  let n = A.dim t.words in
  if n > 0 then begin
    B.madvise_dontneed t.words 0 (n lsl 3);
    ignore (B.try_destroy t.words : bool)
  end

let read t ty ~dict i =
  let e = entry t i in
  if t.verify then begin
    let got =
      if t.checksum_v2 then Codec.checksum_v2 t.words ~pos:e.offset ~len:e.words
      else Codec.checksum t.words ~pos:e.offset ~len:e.words
    in
    if got <> e.checksum then
      fail "%s: row group %d: checksum mismatch (corrupted data)" t.path i
  end;
  try
    Page.decode ?zone:e.zone ty ~dict t.words ~pos:e.offset ~len:e.words
      ~rows:e.rows
  with Storage_error.Error msg -> fail "%s: row group %d: %s" t.path i msg
