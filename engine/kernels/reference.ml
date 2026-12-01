module A = Bigarray.Array1

(* The buffer types must be written out: with an inferred, polymorphic
   Bigarray kind, ocamlopt cannot inline the element accesses and calls a
   boxing C primitive per element. *)

let sum_int32 (b : Engine_buffer.int32s) ~pos ~len =
  Engine_buffer.check_range b ~pos ~len;
  let acc = ref 0 in
  for i = pos to pos + len - 1 do
    acc := !acc + Int32.to_int (A.unsafe_get b i)
  done;
  !acc

let delta_decode_int64 (b : Engine_buffer.int64s) ~pos ~len =
  Engine_buffer.check_range b ~pos ~len;
  for i = pos + 1 to pos + len - 1 do
    A.unsafe_set b i (Int64.add (A.unsafe_get b (i - 1)) (A.unsafe_get b i))
  done
