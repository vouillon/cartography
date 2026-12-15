(* The BP32 streams and zigzag LEB128 deltas of bp32_fixture.txt (written by
   an independent bit-by-bit encoder, also checked by the Rust codec of the cell pack's
   geometry chunks, routing-rs/cch/src/bp32.rs): the OCaml codec writes the same bytes
   and reads the same values.
     test_bp32_fixture.exe FIXTURE *)

open Map_format

let of_hex h =
  String.init
    (String.length h / 2)
    (fun i -> Char.chr (int_of_string ("0x" ^ String.sub h (2 * i) 2)))

let () =
  let ic = open_in_bin Sys.argv.(1) in
  let cases = ref 0 in
  (try
     while true do
       let line = input_line ic in
       if line <> "" && line.[0] <> '#' then begin
         let left, hex =
           match String.index_opt line ':' with
           | Some i ->
               ( String.trim (String.sub line 0 i),
                 String.trim
                   (String.sub line (i + 1) (String.length line - i - 1)) )
           | None -> failwith line
         in
         let words = String.split_on_char ' ' left in
         let kind = List.hd words and n = int_of_string (List.nth words 1) in
         let values =
           Array.of_list (List.map int_of_string (List.tl (List.tl words)))
         in
         assert (Array.length values = n);
         let bytes = of_hex hex in
         (match kind with
         | "bp32" ->
             if Bp32.encode values <> bytes then failwith ("encode: " ^ line);
             if Bp32.decode bytes ~count:n <> values then
               failwith ("decode: " ^ line)
         | "deltas" ->
             let ids = Array.map Int64.of_int values in
             if Bp32.encode_deltas64 ids <> bytes then
               failwith ("encode: " ^ line);
             if Bp32.decode_deltas64 bytes ~count:n <> ids then
               failwith ("decode: " ^ line)
         | _ -> failwith line);
         incr cases
       end
     done
   with End_of_file -> ());
  close_in ic;
  if !cases < 50 then failwith "too few cases";
  Printf.printf "bp32 fixture: %d cases, same bytes and values\n" !cases
