(* Differential tests: every Rust kernel against the OCaml reference. *)

module B = Engine_buffer
module Ref = Engine_kernels.Reference
module Rust = Engine_kernels.Rust

(* Sizes biased towards the edge cases: empty, length 1, small, batch-sized. *)
let size =
  QCheck.Gen.oneof_weighted
    [
      (1, QCheck.Gen.return 0);
      (1, QCheck.Gen.return 1);
      (4, QCheck.Gen.int_range 2 64);
      (2, QCheck.Gen.int_range 65 10_000);
    ]

(* A buffer plus a random sub-range [pos, pos + len) of it. *)
let buffer_and_range elt =
  let open QCheck.Gen in
  let* a = array_size size elt in
  let n = Array.length a in
  let* pos = int_range 0 n in
  let+ len = int_range 0 (n - pos) in
  (a, pos, len)

let arb_range elt print =
  QCheck.make (buffer_and_range elt) ~print:(fun (a, pos, len) ->
      Printf.sprintf "pos=%d len=%d [|%s|]" pos len
        (String.concat "; " (Array.to_list (Array.map print a))))

let of_array kind a = B.init kind (Array.length a) (Array.get a)
let to_array b = Array.init (B.length b) (Bigarray.Array1.get b)

let sum_int32 =
  QCheck.Test.make ~name:"sum_int32: rust = reference" ~count:1000
    (arb_range QCheck.Gen.int32 Int32.to_string) (fun (a, pos, len) ->
      let b = of_array B.int32 a in
      Rust.sum_int32 b ~pos ~len = Ref.sum_int32 b ~pos ~len)

let delta_decode_int64 =
  QCheck.Test.make ~name:"delta_decode_int64: rust = reference" ~count:1000
    (arb_range QCheck.Gen.int64 Int64.to_string) (fun (a, pos, len) ->
      let b_rust = of_array B.int64 a and b_ref = of_array B.int64 a in
      Rust.delta_decode_int64 b_rust ~pos ~len;
      Ref.delta_decode_int64 b_ref ~pos ~len;
      to_array b_rust = to_array b_ref)

(* The reference itself, against a list-based definition. *)
let reference_sum =
  QCheck.Test.make ~name:"sum_int32: reference = list sum" ~count:200
    (arb_range QCheck.Gen.int32 Int32.to_string) (fun (a, pos, len) ->
      let expected =
        Array.sub a pos len |> Array.fold_left (fun s x -> s + Int32.to_int x) 0
      in
      Ref.sum_int32 (of_array B.int32 a) ~pos ~len = expected)

let reference_delta =
  QCheck.Test.make ~name:"delta_decode_int64: reference = list scan" ~count:200
    (arb_range QCheck.Gen.int64 Int64.to_string) (fun (a, pos, len) ->
      let b = of_array B.int64 a in
      Ref.delta_decode_int64 b ~pos ~len;
      let expected = Array.copy a in
      for i = pos + 1 to pos + len - 1 do
        expected.(i) <- Int64.add expected.(i - 1) a.(i)
      done;
      to_array b = expected)

(* ---- Radix sort ---- *)

(* Keys of [bits] significant bits: random, from a few values (many ties), or extreme. *)
let gen_radix =
  let open QCheck.Gen in
  let* bits =
    oneof_weighted
      [ (1, return 0); (1, return 1); (3, int_range 2 63); (2, return 64) ]
  in
  let mask = if bits = 64 then -1L else Int64.pred (Int64.shift_left 1L bits) in
  let key =
    oneof_weighted
      [
        (3, map (fun x -> Int64.logand x mask) int64);
        (2, map (fun i -> Int64.logand (Int64.of_int i) mask) (int_range 0 5));
        ( 1,
          oneof_list
            [
              0L;
              mask;
              Int64.logand Int64.min_int mask;
              Int64.logand Int64.max_int mask;
            ] );
      ]
  in
  let+ keys = array_size size key in
  (bits, keys)

let print_radix (bits, keys) =
  Printf.sprintf "bits=%d [|%s|]" bits
    (String.concat "; " (Array.to_list (Array.map Int64.to_string keys)))

let radix_with
    (sort :
      B.int64s ->
      B.int32s ->
      B.int64s ->
      B.int32s ->
      len:int ->
      bits:int ->
      unit) (bits, keys) =
  let n = Array.length keys in
  let k = of_array B.int64 keys and i = B.init B.int32 n Int32.of_int in
  (* Scratch longer than needed, with garbage. *)
  let tk = B.init B.int64 (n + 3) (fun _ -> 42L)
  and ti = B.init B.int32 (n + 3) (fun _ -> 7l) in
  sort k i tk ti ~len:n ~bits;
  (to_array k, to_array i)

let radix_sort =
  QCheck.Test.make ~name:"radix_sort: rust = reference" ~count:1000
    (QCheck.make gen_radix ~print:print_radix) (fun c ->
      radix_with Rust.radix_sort c = radix_with Ref.radix_sort c)

(* The reference against a stable sort of (key, index) by unsigned key. *)
let reference_radix =
  QCheck.Test.make ~name:"radix_sort: reference = stable sort" ~count:1000
    (QCheck.make gen_radix ~print:print_radix) (fun ((_, keys) as c) ->
      let expected =
        Array.mapi (fun i k -> (k, Int32.of_int i)) keys
        |> Array.to_list
        |> List.stable_sort (fun (a, _) (b, _) -> Int64.unsigned_compare a b)
      in
      let k, i = radix_with Ref.radix_sort c in
      Array.to_list (Array.map2 (fun a b -> (a, b)) k i) = expected)

(* Fixed edge cases, independent of the generator's luck. *)
let check name cond = if not cond then failwith ("edge case failed: " ^ name)

let raises_invalid f =
  match f () with exception Invalid_argument _ -> true | _ -> false

let edge_cases () =
  let empty32 = B.create B.int32 0 and empty64 = B.create B.int64 0 in
  check "sum empty" (Rust.sum_int32 empty32 ~pos:0 ~len:0 = 0);
  Rust.delta_decode_int64 empty64 ~pos:0 ~len:0;
  let one = of_array B.int32 [| -7l |] in
  check "sum one" (Rust.sum_int32 one ~pos:0 ~len:1 = -7);
  check "sum one, empty range at end" (Rust.sum_int32 one ~pos:1 ~len:0 = 0);
  let one64 = of_array B.int64 [| Int64.min_int |] in
  Rust.delta_decode_int64 one64 ~pos:0 ~len:1;
  check "delta one" (to_array one64 = [| Int64.min_int |]);
  let wrap = of_array B.int64 [| Int64.max_int; 1L |] in
  Rust.delta_decode_int64 wrap ~pos:0 ~len:2;
  check "delta wraps" (to_array wrap = [| Int64.max_int; Int64.min_int |]);
  (* A sub-buffer with a non-zero offset: the stubs must use its own data
     pointer, not the parent's. *)
  let parent = B.init B.int64 10 Int64.of_int in
  let child = B.sub parent ~pos:3 ~len:4 in
  Rust.delta_decode_int64 child ~pos:1 ~len:3;
  check "delta on sub"
    (to_array parent = [| 0L; 1L; 2L; 3L; 4L; 9L; 15L; 7L; 8L; 9L |]);
  let p32 = B.init B.int32 10 Int32.of_int in
  check "sum on sub"
    (Rust.sum_int32 (B.sub p32 ~pos:2 ~len:5) ~pos:1 ~len:3 = 12);
  List.iter
    (fun (name, f) -> check name (raises_invalid f))
    [
      ( "sum negative pos",
        fun () -> ignore (Rust.sum_int32 one ~pos:(-1) ~len:1) );
      ("sum too long", fun () -> ignore (Rust.sum_int32 one ~pos:0 ~len:2));
      ("sum past end", fun () -> ignore (Rust.sum_int32 one ~pos:2 ~len:0));
      ( "delta negative len",
        fun () -> Rust.delta_decode_int64 one64 ~pos:0 ~len:(-1) );
      ("ref sum too long", fun () -> ignore (Ref.sum_int32 one ~pos:1 ~len:1));
    ];
  (* Large enough for the Rust stub to release the runtime lock. *)
  let n = 200_000 in
  let keys = Array.init n (fun i -> Int64.of_int (i * 7919 mod 1000)) in
  check "radix sort, runtime lock released"
    (radix_with Rust.radix_sort (10, keys)
    = radix_with Ref.radix_sort (10, keys));
  print_endline "edge cases: ok"

(* ---- Codec & Key_index kernels ---- *)

let packed_words ~len ~width = ((len * width) + 63) / 64

let min_max_int64_test =
  let gen =
    let open QCheck.Gen in
    let* a =
      array_size
        (oneof_weighted
           [ (1, return 1); (4, int_range 2 150); (2, int_range 151 2000) ])
        int64
    in
    let n = Array.length a in
    let* pos = int_range 0 (n - 1) in
    let+ len = int_range 1 (n - pos) in
    (a, pos, len)
  in
  QCheck.Test.make ~name:"min_max_int64: rust = reference" ~count:500
    (QCheck.make gen) (fun (a, pos, len) ->
      let b = of_array B.int64 a in
      Rust.min_max_int64 b ~pos ~len = Ref.min_max_int64 b ~pos ~len)

let min_max_int32_test =
  let gen =
    let open QCheck.Gen in
    let* a =
      array_size
        (oneof_weighted
           [ (1, return 1); (4, int_range 2 150); (2, int_range 151 2000) ])
        int32
    in
    let n = Array.length a in
    let* pos = int_range 0 (n - 1) in
    let+ len = int_range 1 (n - pos) in
    (a, pos, len)
  in
  QCheck.Test.make ~name:"min_max_int32: rust = reference" ~count:500
    (QCheck.make gen) (fun (a, pos, len) ->
      let b = of_array B.int32 a in
      Rust.min_max_int32 b ~pos ~len = Ref.min_max_int32 b ~pos ~len)

let delta_min_max_int64_test =
  let gen =
    let open QCheck.Gen in
    let* a =
      array_size
        (oneof_weighted
           [ (1, return 2); (4, int_range 3 150); (2, int_range 151 2000) ])
        int64
    in
    let n = Array.length a in
    let* pos = int_range 0 (n - 2) in
    let+ len = int_range 2 (n - pos) in
    (a, pos, len)
  in
  QCheck.Test.make ~name:"delta_min_max_int64: rust = reference" ~count:500
    (QCheck.make gen) (fun (a, pos, len) ->
      let b = of_array B.int64 a in
      Rust.delta_min_max_int64 b ~pos ~len = Ref.delta_min_max_int64 b ~pos ~len)

let pack_unpack_test =
  let gen =
    let open QCheck.Gen in
    let* a, pos, len = buffer_and_range int64 in
    let* width =
      oneof_weighted
        [ (1, return 0); (1, return 1); (4, int_range 2 63); (1, return 64) ]
    in
    let* base = int64 in
    let+ dst = int_range 0 5 in
    (a, pos, len, base, width, dst)
  in
  QCheck.Test.make ~name:"pack_int64 & unpack_int64: rust = reference"
    ~count:800 (QCheck.make gen) (fun (a, pos, len, base, width, dst) ->
      let x = of_array B.int64 a in
      let nw = packed_words ~len ~width in
      let w_rust = B.init B.int64 (dst + nw + 3) (fun _ -> 0xdeadbeefL) in
      let w_ref = B.init B.int64 (dst + nw + 3) (fun _ -> 0xdeadbeefL) in
      Rust.pack_int64 x ~pos ~len ~base ~width w_rust ~dst;
      Ref.pack_int64 x ~pos ~len ~base ~width w_ref ~dst;
      let o_rust = B.init B.int64 (dst + len + 2) (fun _ -> -99L) in
      let o_ref = B.init B.int64 (dst + len + 2) (fun _ -> -99L) in
      Rust.unpack_int64 w_rust ~pos:dst ~width ~base o_rust ~dst ~len;
      Ref.unpack_int64 w_ref ~pos:dst ~width ~base o_ref ~dst ~len;
      to_array w_rust = to_array w_ref && to_array o_rust = to_array o_ref)

let pack_deltas_test =
  let gen =
    let open QCheck.Gen in
    let* a, pos, len = buffer_and_range int64 in
    let* width =
      oneof_weighted
        [ (1, return 0); (1, return 1); (4, int_range 2 63); (1, return 64) ]
    in
    let* base = int64 in
    let+ dst = int_range 0 5 in
    (a, pos, len, base, width, dst)
  in
  QCheck.Test.make ~name:"pack_deltas_int64: rust = reference" ~count:600
    (QCheck.make gen) (fun (a, pos, len, base, width, dst) ->
      let x = of_array B.int64 a in
      let count = max 0 (len - 1) in
      let nw = packed_words ~len:count ~width in
      let w_rust = B.init B.int64 (dst + nw + 3) (fun _ -> 0x12345678L) in
      let w_ref = B.init B.int64 (dst + nw + 3) (fun _ -> 0x12345678L) in
      Rust.pack_deltas_int64 x ~pos ~len ~base ~width w_rust ~dst;
      Ref.pack_deltas_int64 x ~pos ~len ~base ~width w_ref ~dst;
      to_array w_rust = to_array w_ref)

let bits_and_zeros_test =
  let gen =
    let open QCheck.Gen in
    let byte =
      oneof_weighted [ (2, return 0); (2, return 1); (1, int_range 2 255) ]
    in
    let* a, pos, len = buffer_and_range byte in
    let+ dst = int_range 0 4 in
    (a, pos, len, dst)
  in
  QCheck.Test.make
    ~name:"pack_bits, unpack_bits, count_zero_bytes: rust = reference"
    ~count:600 (QCheck.make gen) (fun (a, pos, len, dst) ->
      let bytes = of_array B.uint8 a in
      let nw = packed_words ~len ~width:1 in
      let w_rust = B.init B.int64 (dst + nw + 2) (fun _ -> -1L) in
      let w_ref = B.init B.int64 (dst + nw + 2) (fun _ -> -1L) in
      Rust.pack_bits bytes ~pos ~len w_rust ~dst;
      Ref.pack_bits bytes ~pos ~len w_ref ~dst;
      let u_rust = B.init B.uint8 (dst + len + 2) (fun _ -> 77) in
      let u_ref = B.init B.uint8 (dst + len + 2) (fun _ -> 77) in
      Rust.unpack_bits w_rust ~pos:dst u_rust ~dst ~len;
      Ref.unpack_bits w_ref ~pos:dst u_ref ~dst ~len;
      to_array w_rust = to_array w_ref
      && to_array u_rust = to_array u_ref
      && Rust.count_zero_bytes bytes ~pos ~len
         = Ref.count_zero_bytes bytes ~pos ~len)

let checksum_test =
  QCheck.Test.make ~name:"checksum_int64: rust = reference" ~count:800
    (arb_range QCheck.Gen.int64 Int64.to_string) (fun (a, pos, len) ->
      let b = of_array B.int64 a in
      Rust.checksum_int64 b ~pos ~len = Ref.checksum_int64 b ~pos ~len)

let checksum_v2_test =
  QCheck.Test.make ~name:"checksum_v2_int64: rust = reference" ~count:800
    (arb_range QCheck.Gen.int64 Int64.to_string) (fun (a, pos, len) ->
      let b = of_array B.int64 a in
      Rust.checksum_v2_int64 b ~pos ~len = Ref.checksum_v2_int64 b ~pos ~len)

let normalize_test =
  let gen =
    let open QCheck.Gen in
    let* n =
      oneof_weighted
        [
          (1, return 0);
          (1, return 1);
          (4, int_range 2 40);
          (2, int_range 41 200);
        ]
    in
    let* has_v = bool in
    let* v_arr = array_size (return n) (int_range 0 1) in
    let* a64 = array_size (return n) int64 in
    let+ a32 = array_size (return n) int32 in
    (n, has_v, v_arr, a64, a32)
  in
  QCheck.Test.make ~name:"normalize_i64/i32: rust = reference" ~count:600
    (QCheck.make gen) (fun (n, has_v, v_arr, a64, a32) ->
      let valid = if has_v then Some (of_array B.uint8 v_arr) else None in
      let s64 = of_array B.int64 a64 and s32 = of_array B.int32 a32 in
      let d64_r = B.create B.int64 n and d64_o = B.create B.int64 n in
      let d32_r = B.create B.int64 n and d32_o = B.create B.int64 n in
      let w64_r = Rust.normalize_i64 ~src:s64 ~valid ~len:n ~dst:d64_r
      and w64_o = Ref.normalize_i64 ~src:s64 ~valid ~len:n ~dst:d64_o in
      let w32_r = Rust.normalize_i32 ~src:s32 ~valid ~len:n ~dst:d32_r
      and w32_o = Ref.normalize_i32 ~src:s32 ~valid ~len:n ~dst:d32_o in
      w64_r = w64_o
      && to_array d64_r = to_array d64_o
      && w32_r = w32_o
      && to_array d32_r = to_array d32_o)

let run_starts_test =
  let gen =
    let open QCheck.Gen in
    let* n =
      oneof_weighted
        [
          (1, return 0);
          (1, return 1);
          (4, int_range 2 40);
          (2, int_range 41 200);
        ]
    in
    let+ a32 = array_size (return n) (map Int32.of_int (int_range (-4) 4)) in
    (n, a32)
  in
  QCheck.Test.make ~name:"run_starts_i64/i32: rust = reference" ~count:600
    (QCheck.make gen) (fun (n, a32) ->
      let s32 = of_array B.int32 a32 in
      let s64 = of_array B.int64 (Array.map Int64.of_int32 a32) in
      let o32_r = Array.make (max 1 n) 0 and o32_o = Array.make (max 1 n) 0 in
      let o64_r = Array.make (max 1 n) 0 and o64_o = Array.make (max 1 n) 0 in
      let c32_r = Rust.run_starts_i32 ~src:s32 ~len:n ~out:o32_r
      and c32_o = Ref.run_starts_i32 ~src:s32 ~len:n ~out:o32_o in
      let c64_r = Rust.run_starts_i64 ~src:s64 ~len:n ~out:o64_r
      and c64_o = Ref.run_starts_i64 ~src:s64 ~len:n ~out:o64_o in
      c32_r = c32_o
      && Array.sub o32_r 0 c32_r = Array.sub o32_o 0 c32_o
      && c64_r = c64_o
      && Array.sub o64_r 0 c64_r = Array.sub o64_o 0 c64_o)

let key_index_probe_test =
  let gen =
    let open QCheck.Gen in
    let* size =
      oneof_weighted
        [
          (1, return 0);
          (1, return 1);
          (4, int_range 2 80);
          (1, int_range 81 1000);
        ]
    in
    let* raw_keys =
      array_size (return size) (int_range (-1_000_000) 1_000_000)
    in
    let* nprobes = int_range 0 200 in
    let+ probes =
      array_size (return nprobes) (int_range (-1_100_000) 1_100_000)
    in
    (raw_keys, probes)
  in
  QCheck.Test.make ~name:"key_index_probe: rust = reference" ~count:500
    (QCheck.make gen) (fun (raw_keys, probe_arr) ->
      let sorted = Array.copy raw_keys in
      Array.sort Int.compare sorted;
      (* Deduplicate *)
      let uniq =
        let acc = ref [] in
        Array.iter
          (fun k ->
            match !acc with h :: _ when h = k -> () | _ -> acc := k :: !acc)
          sorted;
        Array.of_list (List.rev !acc)
      in
      let size = Array.length uniq in
      let keys = B.init B.int64 size (fun i -> Int64.of_int uniq.(i)) in
      let rows = B.init B.int32 size (fun i -> Int32.of_int ((i * 3) + 1)) in
      let mn = if size = 0 then max_int else uniq.(0) in
      let mx = if size = 0 then min_int else uniq.(size - 1) in
      let bit_width x =
        let rec go x n = if x = 0 then n else go (x lsr 1) (n + 1) in
        go x 0
      in
      let range = if size = 0 then 0 else mx - mn in
      let log_buckets = bit_width (max 1 size) in
      let shift = max 0 (bit_width range - log_buckets) in
      let buckets = if size = 0 then 0 else (range lsr shift) + 1 in
      let dir = B.create B.int32 (buckets + 1) in
      let p = ref 0 in
      for b = 0 to buckets do
        while !p < size && (uniq.(!p) - mn) lsr shift < b do
          incr p
        done;
        Bigarray.Array1.set dir b (Int32.of_int !p)
      done;
      let probes =
        B.init B.int64 (Array.length probe_arr) (fun i ->
            Int64.of_int probe_arr.(i))
      in
      let len = Array.length probe_arr in
      let o_rust = B.create B.int32 len and o_ref = B.create B.int32 len in
      Rust.key_index_probe ~keys ~rows ~dir ~min:mn ~max:mx ~shift ~size ~probes
        ~pos:0 ~len ~out:o_rust ~dst:0;
      Ref.key_index_probe ~keys ~rows ~dir ~min:mn ~max:mx ~shift ~size ~probes
        ~pos:0 ~len ~out:o_ref ~dst:0;
      to_array o_rust = to_array o_ref)

let rice32_encode_zigzag_test =
  let gen =
    QCheck.Gen.(
      let* n = oneof [ int_range 0 5; int_range 1 40; int_range 32 300 ] in
      let* scale = int_range 0 24 in
      array_size (return n)
        (oneof
           [
             return 0;
             return (-1);
             return 1;
             return (-(1 lsl 31));
             return ((1 lsl 31) - 1);
             map
               (fun x -> x - (1 lsl scale))
               (int_range 0 ((1 lsl (scale + 1)) - 1));
             int_range (-(1 lsl 20)) (1 lsl 20);
           ]))
  in
  QCheck.Test.make ~count:500 ~name:"rice32_encode_zigzag" (QCheck.make gen)
    (fun a ->
      String.equal (Rust.rice32_encode_zigzag a) (Ref.rice32_encode_zigzag a))

let () =
  edge_cases ();
  QCheck_base_runner.run_tests_main
    [
      sum_int32;
      delta_decode_int64;
      reference_sum;
      reference_delta;
      radix_sort;
      reference_radix;
      min_max_int64_test;
      min_max_int32_test;
      delta_min_max_int64_test;
      pack_unpack_test;
      pack_deltas_test;
      bits_and_zeros_test;
      checksum_test;
      checksum_v2_test;
      normalize_test;
      run_starts_test;
      key_index_probe_test;
      rice32_encode_zigzag_test;
    ]
