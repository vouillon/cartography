(* Unit tests of the protobuf primitives (Wire) and decoding kernels. *)

open Osm_pbf
module E = Pbf_encoder

let failures = ref 0

let check name cond =
  if not cond then begin
    incr failures;
    Printf.printf "FAIL: %s\n%!" name
  end

let raises_malformed name f =
  match f () with
  | _ -> check (name ^ ": no exception") false
  | exception Wire.Malformed _ -> ()
  | exception e ->
      check (Printf.sprintf "%s: raised %s" name (Printexc.to_string e)) false

let raises_invalid name f =
  match f () with
  | _ -> check (name ^ ": no exception") false
  | exception Invalid_argument _ -> ()
  | exception e ->
      check (Printf.sprintf "%s: raised %s" name (Printexc.to_string e)) false

let varint_of s = Wire.varint (Wire.cursor s)

let test_varint () =
  List.iter
    (fun (s, v) ->
      check (Printf.sprintf "varint %d" v) (varint_of s = v);
      check (Printf.sprintf "encode %d" v) (E.varint_string v = s))
    [
      ("\x00", 0);
      ("\x01", 1);
      ("\x7f", 127);
      ("\x80\x01", 128);
      ("\xac\x02", 300);
      ("\xff\xff\xff\xff\x07", 0x7fff_ffff);
      (* -1 as an int64: ten bytes. *)
      ("\xff\xff\xff\xff\xff\xff\xff\xff\xff\x01", -1);
      ("\xfe\xff\xff\xff\xff\xff\xff\xff\xff\x01", -2);
    ];
  (* 2^62 - 1, the largest positive native int. *)
  check "max_int" (varint_of (E.varint_string max_int) = max_int);
  check "min_int" (varint_of (E.varint_string min_int) = min_int);
  (* A cursor reads only its range, and advances. *)
  let c = Wire.cursor ~pos:1 ~len:3 "\xff\x96\x01\x05\x07" in
  check "range varint 1" (Wire.varint c = 150);
  check "range varint 2" (Wire.varint c = 5);
  check "range at_end" (Wire.at_end c);
  raises_malformed "varint past range" (fun () -> Wire.varint c);
  raises_malformed "empty" (fun () -> varint_of "");
  raises_malformed "truncated" (fun () -> varint_of "\x80");
  raises_malformed "truncated 2" (fun () -> varint_of "\xff\xff\xff");
  (* The terminating byte exists in the string, but not in the range. *)
  raises_malformed "truncated by range" (fun () ->
      Wire.varint (Wire.cursor ~len:1 "\x80\x01"));
  raises_malformed "11 bytes" (fun () ->
      varint_of (String.make 10 '\xff' ^ "\x01"));
  raises_invalid "cursor out of string" (fun () ->
      Wire.cursor ~pos:2 ~len:2 "abc");
  raises_invalid "cursor negative" (fun () -> Wire.cursor ~pos:(-1) "abc")

let test_zigzag () =
  List.iter
    (fun (z, v) -> check (Printf.sprintf "zigzag %d" z) (Wire.zigzag z = v))
    [
      (0, 0);
      (1, -1);
      (2, 1);
      (3, -2);
      (4294967294, 2147483647);
      (4294967295, -2147483648);
    ];
  (* Round trip with the encoder's zigzag, over a wide range. *)
  let rng = Random.State.make [| 42 |] in
  for _ = 1 to 10_000 do
    let v = Random.State.int64 rng Int64.max_int |> Int64.to_int in
    let v =
      (v asr Random.State.int rng 62) * if Random.State.bool rng then 1 else -1
    in
    let v = v asr 1 in
    check (Printf.sprintf "zigzag roundtrip %d" v) (Wire.zigzag (E.zigzag v) = v);
    check
      (Printf.sprintf "sint roundtrip %d" v)
      (Wire.sint (Wire.cursor (E.varint_string (E.zigzag v))) = v);
    if v >= 0 then
      check
        (Printf.sprintf "varint roundtrip %d" v)
        (varint_of (E.varint_string v) = v)
  done

let msg f = E.message f

let test_fields () =
  let s =
    msg (fun b ->
        E.field_varint b 1 150;
        E.field_bytes b 2 "testing";
        E.field_fixed32 b 3 0xdeadbeef;
        E.field_fixed64 b 4 (-2L);
        E.field_sint b 5 (-3))
  in
  let c = Wire.cursor s in
  let k = Wire.key c in
  check "key 1" (Wire.field_number k = 1 && Wire.wire_type k = Wire.wt_varint);
  check "value 1" (Wire.varint c = 150);
  let k = Wire.key c in
  check "key 2" (Wire.field_number k = 2 && Wire.wire_type k = 2);
  check "string" (Wire.string c = "testing");
  let k = Wire.key c in
  check "key 3" (Wire.wire_type k = Wire.wt_fixed32);
  check "fixed32" (Wire.fixed32 c = 0xdeadbeef);
  let k = Wire.key c in
  check "key 4" (Wire.wire_type k = Wire.wt_fixed64);
  check "fixed64" (Wire.fixed64 c = -2L);
  ignore (Wire.key c);
  check "sint" (Wire.sint c = -3);
  check "end" (Wire.at_end c);
  (* Skipping every field. *)
  let c = Wire.cursor s in
  let n = ref 0 in
  while not (Wire.at_end c) do
    Wire.skip c (Wire.key c);
    incr n
  done;
  check "skip all" (!n = 5);
  (* length_delimited returns the start, the cursor ends after. *)
  let c = Wire.cursor s ~pos:3 in
  ignore (Wire.key c);
  let start = Wire.length_delimited c in
  check "length_delimited" (String.sub s start (c.pos - start) = "testing");
  raises_malformed "expect" (fun () ->
      Wire.expect ((1 lsl 3) lor 0) Wire.wt_length_delimited);
  List.iter
    (fun wt ->
      raises_malformed (Printf.sprintf "wire type %d" wt) (fun () ->
          Wire.key (Wire.cursor (E.varint_string ((1 lsl 3) lor wt)))))
    [ 3; 4; 6; 7 ];
  raises_malformed "field 0" (fun () -> Wire.key (Wire.cursor "\x00"));
  (* Truncations. *)
  raises_malformed "fixed32 truncated" (fun () ->
      Wire.fixed32 (Wire.cursor "abc"));
  raises_malformed "fixed64 truncated" (fun () ->
      Wire.fixed64 (Wire.cursor "abcdefg"));
  raises_malformed "skip fixed32 truncated" (fun () ->
      Wire.skip (Wire.cursor "abc") Wire.wt_fixed32);
  raises_malformed "skip fixed64 truncated" (fun () ->
      Wire.skip (Wire.cursor "abcdefg") Wire.wt_fixed64);
  raises_malformed "length beyond string" (fun () ->
      Wire.length_delimited (Wire.cursor "\x05abc"));
  (* The bytes exist in the string but lie beyond the cursor's range. *)
  raises_malformed "length beyond range" (fun () ->
      Wire.length_delimited (Wire.cursor ~len:3 "\x03abc"));
  (* A length that wraps to a negative int. *)
  raises_malformed "negative length" (fun () ->
      Wire.length_delimited (Wire.cursor (E.varint_string (-5) ^ "abc")));
  raises_malformed "huge length" (fun () ->
      Wire.length_delimited (Wire.cursor (E.varint_string max_int ^ "abc")))

let test_packed () =
  let p = "\x01\x80\x01\x05\xac\x02" in
  let len = String.length p in
  check "packed_count" (Wire.packed_count p ~pos:0 ~len = 4);
  check "packed_count empty" (Wire.packed_count p ~pos:0 ~len:0 = 0);
  let l = ref [] in
  Wire.packed_iter (fun v -> l := v :: !l) p ~pos:0 ~len;
  check "packed_iter" (List.rev !l = [ 1; 128; 5; 300 ]);
  raises_malformed "packed_count truncated" (fun () ->
      Wire.packed_count "\x01\x80" ~pos:0 ~len:2);
  raises_malformed "packed_count truncated by range" (fun () ->
      Wire.packed_count "\x01\x80\x01" ~pos:0 ~len:2);
  raises_malformed "packed_iter truncated" (fun () ->
      Wire.packed_iter ignore "\x01\x80" ~pos:0 ~len:2);
  raises_invalid "packed_count out of string" (fun () ->
      Wire.packed_count p ~pos:2 ~len:10)

(* Kernels *)

open Engine_buffer

let packed_string values = msg (fun b -> List.iter (E.varint b) values)
let to_list a = List.init (Bigarray.Array1.dim a) (Bigarray.Array1.get a)

let test_kernels () =
  let ids = [ 5; 3; 1 lsl 40; -7; 0; -(1 lsl 50) ] in
  let s = "xx" ^ packed_string (List.map E.zigzag (E.deltas ids)) ^ "yy" in
  let len = String.length s - 4 in
  let dst = create int64 (List.length ids + 2) in
  let n = Kernels.delta_zigzag s ~pos:2 ~len dst ~dst_pos:1 in
  check "delta_zigzag count" (n = List.length ids);
  check "delta_zigzag values"
    (List.filteri (fun i _ -> i >= 1 && i <= n) (to_list dst)
    = List.map Int64.of_int ids);
  raises_invalid "delta_zigzag dst too small" (fun () ->
      Kernels.delta_zigzag s ~pos:2 ~len (create int64 2) ~dst_pos:0);
  raises_malformed "delta_zigzag truncated" (fun () ->
      Kernels.delta_zigzag "\x02\x80" ~pos:0 ~len:2 (create int64 4) ~dst_pos:0);
  raises_malformed "delta_zigzag 11-byte varint" (fun () ->
      Kernels.delta_zigzag
        (String.make 10 '\xff' ^ "\x01")
        ~pos:0 ~len:11 (create int64 4) ~dst_pos:0);
  raises_invalid "delta_zigzag range" (fun () ->
      Kernels.delta_zigzag s ~pos:(-1) ~len:2 dst ~dst_pos:0);
  (* Coordinates. *)
  let raws = [ 10; -20; 7 ] in
  let s = packed_string (List.map E.zigzag (E.deltas raws)) in
  let len = String.length s in
  let dst = create int32 3 in
  ignore
    (Kernels.delta_coords s ~pos:0 ~len dst ~dst_pos:0 ~offset:300
       ~granularity:1000);
  check "delta_coords fast path" (to_list dst = [ 103l; -197l; 73l ]);
  (* 5 * 10 - 50 = 0; 5 * -20 - 50 = -150 is not a multiple of 100. *)
  raises_malformed "delta_coords not representable" (fun () ->
      Kernels.delta_coords s ~pos:0 ~len dst ~dst_pos:0 ~offset:(-50)
        ~granularity:5);
  ignore
    (Kernels.delta_coords s ~pos:0 ~len dst ~dst_pos:0 ~offset:0
       ~granularity:100);
  check "delta_coords default" (to_list dst = [ 10l; -20l; 7l ]);
  let big = packed_string [ E.zigzag (1 lsl 31) ] in
  raises_malformed "delta_coords out of int32" (fun () ->
      Kernels.delta_coords big ~pos:0 ~len:(String.length big) dst ~dst_pos:0
        ~offset:0 ~granularity:100);
  check "delta_coords int32 min ok"
    (let s = packed_string [ E.zigzag (-(1 lsl 31)) ] in
     ignore
       (Kernels.delta_coords s ~pos:0 ~len:(String.length s) dst ~dst_pos:0
          ~offset:0 ~granularity:100);
     Bigarray.Array1.get dst 0 = Int32.min_int);
  raises_malformed "delta_coords overflow" (fun () ->
      let s = packed_string [ E.zigzag (1 lsl 59) ] in
      Kernels.delta_coords s ~pos:0 ~len:(String.length s) dst ~dst_pos:0
        ~offset:0 ~granularity:1000);
  raises_malformed "coord granularity 0" (fun () ->
      Kernels.coord ~offset:0 ~granularity:0 1);
  check "coord" (Kernels.coord ~offset:(-100) ~granularity:300 1 = 2l);
  raises_malformed "coord not representable" (fun () ->
      Kernels.coord ~offset:0 ~granularity:1 1);
  (* String ids. *)
  let s = packed_string [ 0; 3; 2 ] in
  let dst = create int32 3 in
  check "string_ids"
    (Kernels.string_ids s ~pos:0 ~len:3 dst ~dst_pos:0 ~strings:4 = 3
    && to_list dst = [ 0l; 3l; 2l ]);
  raises_malformed "string_ids out of table" (fun () ->
      Kernels.string_ids s ~pos:0 ~len:3 dst ~dst_pos:0 ~strings:3);
  raises_malformed "string_ids negative" (fun () ->
      let s = E.varint_string (-1) in
      Kernels.string_ids s ~pos:0 ~len:(String.length s) dst ~dst_pos:0
        ~strings:3);
  (* Member types. *)
  let dst = create uint8 3 in
  check "member_types"
    (Kernels.member_types "\x00\x02\x01" ~pos:0 ~len:3 dst ~dst_pos:0 = 3
    && to_list dst = [ 0; 2; 1 ]);
  raises_malformed "member type 3" (fun () ->
      Kernels.member_types "\x00\x03" ~pos:0 ~len:2 dst ~dst_pos:0);
  (* Dense tags: node 0 has (1,2) (3,4), node 1 none, node 2 has (5,1). *)
  let kv = packed_string [ 1; 2; 3; 4; 0; 0; 5; 1; 0 ] in
  let len = String.length kv in
  let offsets = create int32 4
  and keys = create int32 3
  and values = create int32 3 in
  let dense ?(nodes = 3) ?(strings = 6) s =
    Kernels.dense_tags s ~pos:0 ~len:(String.length s) ~nodes ~offsets
      ~offsets_pos:0 ~keys ~values ~tags_pos:0 ~strings
  in
  check "dense_tags count" (dense kv = 3);
  check "dense_tags offsets"
    (List.filteri (fun i _ -> i < 3) (to_list offsets) = [ 0l; 2l; 2l ]);
  check "dense_tags keys" (to_list keys = [ 1l; 3l; 5l ]);
  check "dense_tags values" (to_list values = [ 2l; 4l; 1l ]);
  ignore len;
  raises_malformed "dense_tags too short" (fun () -> dense ~nodes:4 kv);
  raises_malformed "dense_tags too long" (fun () -> dense ~nodes:2 kv);
  raises_malformed "dense_tags key without value" (fun () ->
      dense ~nodes:1 (packed_string [ 1 ]));
  raises_malformed "dense_tags bad string" (fun () -> dense ~strings:5 kv);
  (* Regression (found by fuzzing): 5 varints for 3 nodes allow one tag,
     but node 0 claims two before the terminators run out. The columns are
     sized for one tag: Malformed, not Invalid_argument. *)
  let one = create int32 1 in
  raises_malformed "dense_tags too many tags on first nodes" (fun () ->
      let s = packed_string [ 1; 2; 3; 4; 0 ] in
      Kernels.dense_tags s ~pos:0 ~len:(String.length s) ~nodes:3 ~offsets
        ~offsets_pos:0 ~keys:one ~values:one ~tags_pos:0 ~strings:6)

let () =
  test_varint ();
  test_zigzag ();
  test_fields ();
  test_packed ();
  test_kernels ();
  if !failures > 0 then begin
    Printf.printf "test_wire: %d failure(s)\n" !failures;
    exit 1
  end
  else print_endline "test_wire: all checks passed"
