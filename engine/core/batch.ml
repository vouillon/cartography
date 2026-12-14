module A = Bigarray.Array1

type t = {
  length : int;
  columns : Column.any array;
  selection : Engine_buffer.int32s option;
}

let rows b = match b.selection with None -> b.length | Some s -> A.dim s

let row b k =
  match b.selection with None -> k | Some s -> Int32.to_int (A.get s k)

let iter_rows b f =
  for k = 0 to rows b - 1 do
    f (row b k)
  done

let active b =
  match b.selection with
  | None -> Array.make b.length true
  | Some _ ->
      let a = Array.make b.length false in
      iter_rows b (fun i -> a.(i) <- true);
      a

let select b = function
  | [] -> None
  | rows ->
      let a = Array.of_list rows in
      let n = Array.length a in
      let s = Engine_buffer.create Engine_buffer.int32 n in
      for k = 0 to n - 1 do
        A.unsafe_set s k (Int32.of_int (Array.unsafe_get a k))
      done;
      Some { b with selection = Some s }
