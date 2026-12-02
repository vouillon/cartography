(* Differential tests: every Rust kernel against the OCaml reference. *)

module B = Engine_buffer
module Ref = Engine_kernels.Reference
module Rust = Engine_kernels.Rust

(* Sizes biased towards the edge cases: empty, length 1, small, batch-sized. *)
let size =
  QCheck.Gen.oneof_weighted
    [ (1, QCheck.Gen.return 0)
    ; (1, QCheck.Gen.return 1)
    ; (4, QCheck.Gen.int_range 2 64)
    ; (2, QCheck.Gen.int_range 65 10_000)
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
  QCheck.make (buffer_and_range elt)
    ~print:(fun (a, pos, len) ->
      Printf.sprintf "pos=%d len=%d [|%s|]" pos len
        (String.concat "; " (Array.to_list (Array.map print a))))

let of_array kind a = B.init kind (Array.length a) (Array.get a)

let to_array b = Array.init (B.length b) (Bigarray.Array1.get b)

let sum_int32 =
  QCheck.Test.make ~name:"sum_int32: rust = reference" ~count:1000
    (arb_range QCheck.Gen.int32 Int32.to_string)
    (fun (a, pos, len) ->
      let b = of_array B.int32 a in
      Rust.sum_int32 b ~pos ~len = Ref.sum_int32 b ~pos ~len)

let delta_decode_int64 =
  QCheck.Test.make ~name:"delta_decode_int64: rust = reference" ~count:1000
    (arb_range QCheck.Gen.int64 Int64.to_string)
    (fun (a, pos, len) ->
      let b_rust = of_array B.int64 a and b_ref = of_array B.int64 a in
      Rust.delta_decode_int64 b_rust ~pos ~len;
      Ref.delta_decode_int64 b_ref ~pos ~len;
      to_array b_rust = to_array b_ref)

(* The reference itself, against a list-based definition. *)
let reference_sum =
  QCheck.Test.make ~name:"sum_int32: reference = list sum" ~count:200
    (arb_range QCheck.Gen.int32 Int32.to_string)
    (fun (a, pos, len) ->
      let expected =
        Array.sub a pos len |> Array.fold_left (fun s x -> s + Int32.to_int x) 0
      in
      Ref.sum_int32 (of_array B.int32 a) ~pos ~len = expected)

let reference_delta =
  QCheck.Test.make ~name:"delta_decode_int64: reference = list scan"
    ~count:200
    (arb_range QCheck.Gen.int64 Int64.to_string)
    (fun (a, pos, len) ->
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
  let* bits = oneof_weighted [ (1, return 0); (1, return 1); (3, int_range 2 63); (2, return 64) ] in
  let mask = if bits = 64 then -1L else Int64.pred (Int64.shift_left 1L bits) in
  let key =
    oneof_weighted
      [
        (3, map (fun x -> Int64.logand x mask) int64);
        (2, map (fun i -> Int64.logand (Int64.of_int i) mask) (int_range 0 5));
        (1, oneof_list [ 0L; mask; Int64.logand Int64.min_int mask; Int64.logand Int64.max_int mask ]);
      ]
  in
  let+ keys = array_size size key in
  (bits, keys)

let print_radix (bits, keys) =
  Printf.sprintf "bits=%d [|%s|]" bits
    (String.concat "; " (Array.to_list (Array.map Int64.to_string keys)))

let radix_with (sort : B.int64s -> B.int32s -> B.int64s -> B.int32s -> len:int -> bits:int -> unit)
    (bits, keys) =
  let n = Array.length keys in
  let k = of_array B.int64 keys and i = B.init B.int32 n Int32.of_int in
  (* Scratch longer than needed, with garbage. *)
  let tk = B.init B.int64 (n + 3) (fun _ -> 42L) and ti = B.init B.int32 (n + 3) (fun _ -> 7l) in
  sort k i tk ti ~len:n ~bits;
  (to_array k, to_array i)

let radix_sort =
  QCheck.Test.make ~name:"radix_sort: rust = reference" ~count:1000
    (QCheck.make gen_radix ~print:print_radix)
    (fun c -> radix_with Rust.radix_sort c = radix_with Ref.radix_sort c)

(* The reference against a stable sort of (key, index) by unsigned key. *)
let reference_radix =
  QCheck.Test.make ~name:"radix_sort: reference = stable sort" ~count:1000
    (QCheck.make gen_radix ~print:print_radix)
    (fun ((_, keys) as c) ->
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
  check "sum on sub" (Rust.sum_int32 (B.sub p32 ~pos:2 ~len:5) ~pos:1 ~len:3 = 12);
  List.iter
    (fun (name, f) -> check name (raises_invalid f))
    [ ("sum negative pos", fun () -> ignore (Rust.sum_int32 one ~pos:(-1) ~len:1))
    ; ("sum too long", fun () -> ignore (Rust.sum_int32 one ~pos:0 ~len:2))
    ; ("sum past end", fun () -> ignore (Rust.sum_int32 one ~pos:2 ~len:0))
    ; ("delta negative len", fun () -> Rust.delta_decode_int64 one64 ~pos:0 ~len:(-1))
    ; ("ref sum too long", fun () -> ignore (Ref.sum_int32 one ~pos:1 ~len:1))
    ];
  (* Large enough for the Rust stub to release the runtime lock. *)
  let n = 200_000 in
  let keys = Array.init n (fun i -> Int64.of_int ((i * 7919) mod 1000)) in
  check "radix sort, runtime lock released"
    (radix_with Rust.radix_sort (10, keys) = radix_with Ref.radix_sort (10, keys));
  print_endline "edge cases: ok"

let () =
  edge_cases ();
  QCheck_base_runner.run_tests_main
    [ sum_int32; delta_decode_int64; reference_sum; reference_delta; radix_sort; reference_radix ]
