module A = Bigarray.Array1

type words = Engine_buffer.int32s

(* Buffers are annotated with their full type, so that accesses are inline loads (not
   generic C calls). *)

let page_bytes = 4096
let page_words = 1024
let per_page = 256
let empty_min = 0x7fffffff
let empty_max = -0x80000000
let pages_for n = (n + per_page - 1) / per_page

(* Word of field [f] (0 to 3) of box [i]. *)
let[@inline] word ~page f i =
  ((page + (i lsr 8)) * page_words) + (f * per_page) + (i land (per_page - 1))

let set (w : words) ~page i x0 y0 x1 y1 =
  A.set w (word ~page 0 i) (Int32.of_int x0);
  A.set w (word ~page 1 i) (Int32.of_int y0);
  A.set w (word ~page 2 i) (Int32.of_int x1);
  A.set w (word ~page 3 i) (Int32.of_int y1)

let[@inline] get (w : words) ~page f i = Int32.to_int (A.get w (word ~page f i))
let min_x w ~page i = get w ~page 0 i
let min_y w ~page i = get w ~page 1 i
let max_x w ~page i = get w ~page 2 i
let max_y w ~page i = get w ~page 3 i
let is_empty w ~page i = min_x w ~page i > max_x w ~page i

let intersecting (w : words) ~page ~first ~count qx0 qy0 qx1 qy1
    (out : int array) =
  if
    count < 0
    || (first land (per_page - 1)) + count > per_page
    || Array.length out < count
  then invalid_arg "Boxes.intersecting";
  if count = 0 then 0
  else begin
    let base = word ~page 0 first in
    (* Bounds checked once for the whole node. *)
    Engine_buffer.check_range w ~pos:base ~len:(count + (3 * per_page));
    let n = ref 0 in
    for k = 0 to count - 1 do
      let p = base + k in
      if
        Int32.to_int (A.unsafe_get w p) <= qx1
        && Int32.to_int (A.unsafe_get w (p + per_page)) <= qy1
        && qx0 <= Int32.to_int (A.unsafe_get w (p + (2 * per_page)))
        && qy0 <= Int32.to_int (A.unsafe_get w (p + (3 * per_page)))
      then begin
        Array.unsafe_set out !n (first + k);
        incr n
      end
    done;
    !n
  end
