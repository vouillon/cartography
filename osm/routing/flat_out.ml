open Bigarray

type section = { name : string; dtype : int; count : int; write : Out_channel.t -> unit }

let header_len = 32
let entry_len = 48
let align x = (x + 63) / 64 * 64

let dtype_size = function
  | 1 -> 1
  | 2 -> 2
  | 4 | 5 | 6 -> 4
  | 7 -> 8
  | d -> invalid_arg (Printf.sprintf "Flat_out: unknown dtype %d" d)

let write oc ~magic ~version sections =
  if String.length magic <> 8 then invalid_arg "Flat_out.write: magic must be 8 bytes";
  List.iter
    (fun s ->
      if String.length s.name = 0 || String.length s.name > 24 then
        invalid_arg ("Flat_out.write: bad section name " ^ s.name))
    sections;
  let names = List.map (fun s -> s.name) sections in
  if List.length (List.sort_uniq String.compare names) <> List.length names then
    invalid_arg "Flat_out.write: duplicate section names";
  let table_end = header_len + (entry_len * List.length sections) in
  let placed, file_len =
    List.fold_left
      (fun (acc, end_) s ->
        let off = align end_ in
        ((s, off) :: acc, off + (s.count * dtype_size s.dtype)))
      ([], table_end) sections
  in
  let placed = List.rev placed in
  let h = Bytes.make table_end '\000' in
  Bytes.blit_string magic 0 h 0 8;
  Bytes.set_int32_le h 8 (Int32.of_int version);
  Bytes.set_int32_le h 12 (Int32.of_int (List.length sections));
  Bytes.set_int64_le h 16 (Int64.of_int file_len);
  List.iteri
    (fun k (s, off) ->
      let e = header_len + (entry_len * k) in
      Bytes.blit_string s.name 0 h e (String.length s.name);
      Bytes.set_int32_le h (e + 24) (Int32.of_int s.dtype);
      Bytes.set_int64_le h (e + 32) (Int64.of_int off);
      Bytes.set_int64_le h (e + 40) (Int64.of_int s.count))
    placed;
  Out_channel.output_bytes oc h;
  let pos = ref table_end in
  List.iter
    (fun (s, off) ->
      Out_channel.output_string oc (String.make (off - !pos) '\000');
      let start = Out_channel.pos oc in
      s.write oc;
      let len = s.count * dtype_size s.dtype in
      if Int64.to_int (Out_channel.pos oc) - Int64.to_int start <> len then
        invalid_arg (Printf.sprintf "Flat_out.write: section %s: wrong payload length" s.name);
      pos := off + len)
    placed;
  file_len

(* Elements go through a block buffer: one channel call per 64 KiB, not per value. *)
let block = 65536

let encoded n ~size set oc =
  let b = Bytes.create block in
  let per = block / size in
  let i = ref 0 in
  while !i < n do
    let k = min per (n - !i) in
    for j = 0 to k - 1 do
      set b (j * size) (!i + j)
    done;
    Out_channel.output oc b 0 (k * size);
    i := !i + k
  done

let ints_u32 a oc =
  encoded (Array.length a) ~size:4 (fun b o i -> Bytes.set_int32_le b o (Int32.of_int (Array.unsafe_get a i))) oc

let stream_ba_raw n ~size a oc =
  let b = Bytes.create block in
  let per = block / size in
  let i = ref 0 in
  while !i < n do
    let k = min per (n - !i) in
    let nbytes = k * size in
    Engine_buffer.unsafe_blit_to_bytes a (!i * size) b 0 nbytes;
    Out_channel.output oc b 0 nbytes;
    i := !i + k
  done

let int32s (a : (int32, int32_elt, c_layout) Array1.t) oc =
  if not Sys.big_endian then stream_ba_raw (Array1.dim a) ~size:4 a oc
  else encoded (Array1.dim a) ~size:4 (fun b o i -> Bytes.set_int32_le b o (Array1.unsafe_get a i)) oc

let int64s_u32 (a : (int64, int64_elt, c_layout) Array1.t) oc =
  encoded (Array1.dim a) ~size:4
    (fun b o i -> Bytes.set_int32_le b o (Int64.to_int32 (Array1.unsafe_get a i)))
    oc

let float32s (a : (float, float32_elt, c_layout) Array1.t) oc =
  if not Sys.big_endian then stream_ba_raw (Array1.dim a) ~size:4 a oc
  else
    encoded (Array1.dim a) ~size:4
      (fun b o i -> Bytes.set_int32_le b o (Int32.bits_of_float (Array1.unsafe_get a i)))
      oc

let floats_f64 a oc =
  encoded (Array.length a) ~size:8 (fun b o i -> Bytes.set_int64_le b o (Int64.bits_of_float a.(i))) oc

let string s oc = Out_channel.output_string oc s

let file f oc =
  In_channel.with_open_bin f (fun ic ->
      let b = Bytes.create block in
      let rec go () =
        let k = In_channel.input ic b 0 block in
        if k > 0 then begin
          Out_channel.output oc b 0 k;
          go ()
        end
      in
      go ())

let file_length f = Int64.to_int (In_channel.with_open_bin f In_channel.length)
