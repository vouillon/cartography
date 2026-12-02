module A = Bigarray.Array1
module B = Engine_buffer
module C = Codec

let fail = Storage_error.fail

(* ---- Encoding ---- *)

let plain = 0L
and frame = 1L
and delta = 2L
and runs = 3L

(* Values are bit-packed in miniblocks, each with its own base and width, so
   that an outlier only widens its own miniblock. *)
let miniblock = 128
let width_of (mn, mx) = C.bit_width (Int64.sub mx mn)

(* Sums [f p m] over the miniblocks [p, p + m) of [pos, pos + len). *)
let fold_blocks ~pos ~len f =
  let rec go p acc =
    if p >= pos + len then acc
    else
      let m = min miniblock (pos + len - p) in
      go (p + m) (acc + f p m)
  in
  go pos 0

(* Words used by each encoding, including the encoding word. *)
let frame_cost x ~pos ~len =
  1
  + fold_blocks ~pos ~len (fun p m ->
      2 + C.packed_words ~len:m ~width:(width_of (C.min_max x ~pos:p ~len:m)))

(* Deltas [k] are [x.{pos + k + 1} - x.{pos + k}], for [k < len - 1]. *)
let delta_cost x ~pos ~len =
  2
  + fold_blocks ~pos:0 ~len:(len - 1) (fun k m ->
      2
      + C.packed_words ~len:m
          ~width:(width_of (C.delta_min_max x ~pos:(pos + k) ~len:(m + 1))))

let encode_frame w x ~pos ~len =
  Words.push w frame;
  ignore
    (fold_blocks ~pos ~len (fun p m ->
         let mn, mx = C.min_max x ~pos:p ~len:m in
         let width = width_of (mn, mx) in
         Words.push w mn;
         Words.push w (Int64.of_int width);
         let dst = Words.reserve w (C.packed_words ~len:m ~width) in
         C.pack x ~pos:p ~len:m ~base:mn ~width (Words.buffer w) ~dst;
         0)
      : int)

let encode_delta w x ~pos ~len =
  Words.push w delta;
  Words.push w (A.get x pos);
  ignore
    (fold_blocks ~pos:0 ~len:(len - 1) (fun k m ->
         let dmn, dmx = C.delta_min_max x ~pos:(pos + k) ~len:(m + 1) in
         let width = width_of (dmn, dmx) in
         Words.push w dmn;
         Words.push w (Int64.of_int width);
         let dst = Words.reserve w (C.packed_words ~len:m ~width) in
         C.pack_deltas x ~pos:(pos + k) ~len:(m + 1) ~base:dmn ~width (Words.buffer w)
           ~dst;
         0)
      : int)

let encode_plain w x ~pos ~len =
  Words.push w plain;
  let dst = Words.reserve w len in
  A.blit (A.sub x pos len) (A.sub (Words.buffer w) dst len)

(* Runs of equal values: (values, lengths). *)
let runs_of (x : B.int64s) ~pos ~len =
  let r = ref 0 in
  for i = pos to pos + len - 1 do
    if i = pos || A.unsafe_get x i <> A.unsafe_get x (i - 1) then incr r
  done;
  let values = B.create B.int64 !r and lengths = B.create B.int64 !r in
  let k = ref (-1) in
  for i = pos to pos + len - 1 do
    if i = pos || A.unsafe_get x i <> A.unsafe_get x (i - 1) then begin
      incr k;
      A.unsafe_set values !k (A.unsafe_get x i);
      A.unsafe_set lengths !k 0L
    end;
    A.unsafe_set lengths !k (Int64.succ (A.unsafe_get lengths !k))
  done;
  (values, lengths)

(* The cheapest encoding of [x.{pos .. pos + len - 1}], as (cost, emit). *)
let rec best ~runs_allowed x ~pos ~len =
  let candidates =
    [ (1 + len, fun w -> encode_plain w x ~pos ~len) ]
    @ (if len > 0 then [ (frame_cost x ~pos ~len, fun w -> encode_frame w x ~pos ~len) ]
       else [])
    @ (if len > 1 then [ (delta_cost x ~pos ~len, fun w -> encode_delta w x ~pos ~len) ]
       else [])
    @
    if runs_allowed && len > 1 then
      let values, lengths = runs_of x ~pos ~len in
      let r = A.dim values in
      if 2 * r > len then []
      else
        let cv, ev = best ~runs_allowed:false values ~pos:0 ~len:r in
        let cl, el = best ~runs_allowed:false lengths ~pos:0 ~len:r in
        [
          ( 2 + cv + cl,
            fun w ->
              Words.push w runs;
              Words.push w (Int64.of_int r);
              ev w;
              el w );
        ]
    else []
  in
  List.fold_left
    (fun (c, e) (c', e') -> if c' < c then (c', e') else (c, e))
    (List.hd candidates) (List.tl candidates)

let encode_ints w x ~pos ~len = (snd (best ~runs_allowed:true x ~pos ~len)) w

let encode_bits w bytes ~len =
  let n = C.packed_words ~len ~width:1 in
  let dst = Words.reserve w n in
  C.pack_bits bytes ~pos:0 ~len (Words.buffer w) ~dst

let rec encode : type a. Words.t -> a Column.t -> unit =
 fun w c ->
  let rows = Column.length c in
  Words.push w (Int64.of_int rows);
  (match Column.validity c with
  | None -> Words.push w 0L
  | Some v ->
      let nulls = C.count_zero_bytes v ~pos:0 ~len:rows in
      Words.push w (Int64.of_int nulls);
      if nulls > 0 then encode_bits w v ~len:rows);
  match Column.data c with
  | Column.Ints x -> encode_ints w x ~pos:0 ~len:rows
  | Column.Floats x ->
      let dst = Words.reserve w rows in
      let buf = Words.buffer w in
      for i = 0 to rows - 1 do
        A.unsafe_set buf (dst + i) (Int64.bits_of_float (A.unsafe_get x i))
      done
  | Column.Bools x -> encode_bits w x ~len:rows
  | Column.Strings { codes; _ } ->
      let x = B.init B.int64 rows (fun i -> Int64.of_int32 (A.unsafe_get codes i)) in
      encode_ints w x ~pos:0 ~len:rows
  | Column.Lists { offsets; values } ->
      let lengths =
        B.init B.int64 rows (fun i -> Int64.sub (A.get offsets (i + 1)) (A.get offsets i))
      in
      encode_ints w lengths ~pos:0 ~len:rows;
      let first = Int64.to_int (A.get offsets 0) in
      let last = Int64.to_int (A.get offsets rows) in
      encode w (Column.sub values ~pos:first ~len:(last - first))

(* ---- Zone maps ---- *)

let zone (type a) (c : a Column.t) =
  let n = Column.length c in
  let fold (get : int -> int64) cmp =
    let r = ref None in
    for i = 0 to n - 1 do
      if not (Column.is_null c i) then
        let v = get i in
        match !r with
        | None -> r := Some (v, v)
        | Some (mn, mx) ->
            r := Some ((if cmp v mn < 0 then v else mn), if cmp v mx > 0 then v else mx)
    done;
    !r
  in
  match Column.data c with
  | Column.Ints x -> fold (A.get x) Int64.compare
  | Column.Bools x -> fold (fun i -> if A.get x i <> 0 then 1L else 0L) Int64.compare
  | Column.Floats x ->
      fold
        (fun i -> Int64.bits_of_float (A.get x i))
        (fun a b -> Float.compare (Int64.float_of_bits a) (Int64.float_of_bits b))
  | Column.Strings _ | Column.Lists _ -> None

(* ---- Decoding ---- *)

type cursor = { words : B.int64s; mutable pos : int; stop : int }

let take cur n what =
  if n < 0 || n > cur.stop - cur.pos then
    fail "page truncated: %s needs %d words, %d left" what n (cur.stop - cur.pos);
  let p = cur.pos in
  cur.pos <- p + n;
  p

let word cur what = A.get cur.words (take cur 1 what)

let small_word cur what ~max =
  let v = word cur what in
  if Int64.compare v 0L < 0 || Int64.compare v (Int64.of_int max) > 0 then
    fail "invalid %s: %Ld (at most %d)" what v max;
  Int64.to_int v

let width cur = small_word cur "bit width" ~max:64

(* [n] integers. Plain ones share the words. *)
let rec decode_ints ?(runs_allowed = true) cur n =
  (* [f p m src base width] for each miniblock [p, p + m) of [count] values. *)
  let blocks count f =
    let rec go p =
      if p < count then begin
        let m = min miniblock (count - p) in
        let base = word cur "base" in
        let width = width cur in
        let src = take cur (C.packed_words ~len:m ~width) "packed integers" in
        f p m src base width;
        go (p + m)
      end
    in
    go 0
  in
  match word cur "integer encoding" with
  | 0L -> B.sub cur.words ~pos:(take cur n "plain integers") ~len:n
  | 1L ->
      let out = B.create B.int64 n in
      blocks n (fun p m src base width ->
          C.unpack cur.words ~pos:src ~width ~base out ~dst:p ~len:m);
      out
  | 2L ->
      if n = 0 then fail "delta encoding of no values";
      let out = B.create B.int64 n in
      A.set out 0 (word cur "first value");
      (* Delta [k] goes to [out.{k + 1}]; the prefix sum then gives the values. *)
      blocks (n - 1) (fun k m src base width ->
          C.unpack cur.words ~pos:src ~width ~base out ~dst:(k + 1) ~len:m);
      C.prefix_sum out ~pos:0 ~len:n;
      out
  | 3L when runs_allowed ->
      let r = small_word cur "run count" ~max:n in
      let values = decode_ints ~runs_allowed:false cur r in
      let lengths = decode_ints ~runs_allowed:false cur r in
      let out = B.create B.int64 n in
      let p = ref 0 in
      for k = 0 to r - 1 do
        let l = A.get lengths k in
        if Int64.compare l 1L < 0 || Int64.compare l (Int64.of_int (n - !p)) > 0 then
          fail "invalid run length %Ld" l;
        let v = A.get values k in
        for i = !p to !p + Int64.to_int l - 1 do
          A.unsafe_set out i v
        done;
        p := !p + Int64.to_int l
      done;
      if !p <> n then fail "runs cover %d values, expected %d" !p n;
      out
  | e -> fail "unknown integer encoding %Ld" e

let decode_bits cur n what =
  let p = take cur (C.packed_words ~len:n ~width:1) what in
  let out = B.create B.uint8 n in
  C.unpack_bits cur.words ~pos:p out ~dst:0 ~len:n;
  out

(* A bound on the elements of the lists of one page, against absurd
   allocations on corrupted lengths. *)
let max_elements = Int64.shift_left 1L 40

let rec decode_page : type a. a Type.t -> Dict.t -> cursor -> int -> a Column.t =
 fun ty dict cur rows ->
  let n = small_word cur "row count" ~max:max_int in
  if n <> rows then fail "page has %d rows, expected %d" n rows;
  let nulls = small_word cur "null count" ~max:rows in
  let validity =
    if nulls = 0 then None
    else
      let v = decode_bits cur rows "validity" in
      if C.count_zero_bytes v ~pos:0 ~len:rows <> nulls then
        fail "validity does not have the recorded %d nulls" nulls;
      Some v
  in
  match ty with
  | Type.Int -> Column.of_ints ?validity (decode_ints cur rows)
  | Type.Float ->
      let p = take cur rows "floats" in
      let out =
        B.init B.float64 rows (fun i ->
            Int64.float_of_bits (A.unsafe_get cur.words (p + i)))
      in
      Column.of_floats ?validity out
  | Type.Bool -> Column.of_bools ?validity (decode_bits cur rows "booleans")
  | Type.String ->
      let x = decode_ints cur rows in
      let size = Dict.size dict in
      let valid i = match validity with None -> true | Some v -> A.get v i <> 0 in
      let codes =
        B.init B.int32 rows (fun i ->
            let c = A.unsafe_get x i in
            if not (valid i) then 0l
            else if Int64.compare c 0L < 0 || Int64.compare c (Int64.of_int size) >= 0
            then fail "string code %Ld out of the dictionary (%d strings)" c size
            else Int64.to_int32 c)
      in
      Column.of_codes ?validity dict codes
  | Type.List elt ->
      let lengths = decode_ints cur rows in
      let offsets = B.create B.int64 (rows + 1) in
      A.set offsets 0 0L;
      for i = 0 to rows - 1 do
        let l = A.get lengths i in
        if Int64.compare l 0L < 0 || Int64.compare l max_elements > 0 then
          fail "invalid list length %Ld" l;
        let o = Int64.add (A.get offsets i) l in
        if Int64.compare o max_elements > 0 then fail "too many list elements";
        A.set offsets (i + 1) o
      done;
      let total = Int64.to_int (A.get offsets rows) in
      let values = decode_page elt dict cur total in
      if Column.validity values <> None then fail "null list elements";
      Column.of_offsets ?validity offsets values

let decode ty ~dict words ~pos ~len ~rows =
  (try B.check_range words ~pos ~len
   with Invalid_argument _ -> fail "page [%d, +%d) out of the file" pos len);
  let cur = { words; pos; stop = pos + len } in
  let c = decode_page ty dict cur rows in
  if cur.pos <> cur.stop then
    fail "%d unused words at the end of the page" (cur.stop - cur.pos);
  c
