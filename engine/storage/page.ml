module A = Bigarray.Array1
module B = Engine_buffer
module C = Codec
module K = Engine_kernels.Active

let min (a : int) (b : int) = if a <= b then a else b

let fail = Storage_error.fail

(* ---- Encoding ---- *)

let plain = 0L
and frame = 1L
and delta = 2L
and runs = 3L
and plain32 = 4L

(* Values are bit-packed in miniblocks, each with its own base and width, so
   that an outlier only widens its own miniblock. *)
let miniblock = 128
let width_of (mn, mx) = C.bit_width (Int64.sub mx mn)

(* Plans miniblock bases/widths and total word cost in one pass, reused by emit. *)
let frame_plan x ~pos ~len =
  let nb = (len + miniblock - 1) / miniblock in
  let bases = Array.make nb 0L and widths = Array.make nb 0 in
  let cost = ref 1 in
  for b = 0 to nb - 1 do
    let p = pos + (b * miniblock) in
    let m = min miniblock (pos + len - p) in
    let mn, mx = C.min_max x ~pos:p ~len:m in
    let w = width_of (mn, mx) in
    Array.unsafe_set bases b mn;
    Array.unsafe_set widths b w;
    cost := !cost + 2 + C.packed_words ~len:m ~width:w
  done;
  (!cost, bases, widths)

(* Deltas [k] are [x.{pos + k + 1} - x.{pos + k}], for [k < len - 1]. *)
let delta_plan x ~pos ~len =
  let n = len - 1 in
  let nb = (n + miniblock - 1) / miniblock in
  let bases = Array.make nb 0L and widths = Array.make nb 0 in
  let cost = ref 2 in
  for b = 0 to nb - 1 do
    let k = b * miniblock in
    let m = min miniblock (n - k) in
    let dmn, dmx = C.delta_min_max x ~pos:(pos + k) ~len:(m + 1) in
    let w = width_of (dmn, dmx) in
    Array.unsafe_set bases b dmn;
    Array.unsafe_set widths b w;
    cost := !cost + 2 + C.packed_words ~len:m ~width:w
  done;
  (!cost, bases, widths)

let encode_frame_plan w x ~pos ~len bases widths =
  Words.push w frame;
  let nb = Array.length bases in
  for b = 0 to nb - 1 do
    let p = pos + (b * miniblock) in
    let m = min miniblock (pos + len - p) in
    let base = Array.unsafe_get bases b and width = Array.unsafe_get widths b in
    Words.push w base;
    Words.push w (Int64.of_int width);
    let dst = Words.reserve w (C.packed_words ~len:m ~width) in
    C.pack x ~pos:p ~len:m ~base ~width (Words.buffer w) ~dst
  done

let encode_delta_plan w x ~pos ~len bases widths =
  Words.push w delta;
  Words.push w (A.get x pos);
  let n = len - 1 in
  let nb = Array.length bases in
  for b = 0 to nb - 1 do
    let k = b * miniblock in
    let m = min miniblock (n - k) in
    let base = Array.unsafe_get bases b and width = Array.unsafe_get widths b in
    Words.push w base;
    Words.push w (Int64.of_int width);
    let dst = Words.reserve w (C.packed_words ~len:m ~width) in
    C.pack_deltas x ~pos:(pos + k) ~len:(m + 1) ~base ~width (Words.buffer w) ~dst
  done

let encode_plain w x ~pos ~len =
  Words.push w plain;
  let dst = Words.reserve w len in
  if len > 0 then B.unsafe_blit_i64 x pos (Words.buffer w) dst len

(* Counts runs, bailing out early once the count exceeds [limit]. *)
let count_runs_bounded (x : B.int64s) ~pos ~len ~limit =
  K.count_runs_bounded_int64 x ~pos ~len ~limit

(* Runs of equal values: (values, lengths), given pre-counted run count [r]. *)
let runs_of (x : B.int64s) ~pos ~len ~r =
  let values = B.create B.int64 r and lengths = B.create B.int64 r in
  let k = ref (-1) in
  for i = pos to pos + len - 1 do
    let v = A.unsafe_get x i in
    if i = pos || v <> A.unsafe_get x (i - 1) then begin
      incr k;
      A.unsafe_set values !k v;
      A.unsafe_set lengths !k 1L
    end
    else A.unsafe_set lengths !k (Int64.succ (A.unsafe_get lengths !k))
  done;
  (values, lengths)

(* The cheapest encoding of [x.{pos .. pos + len - 1}], as (cost, emit). *)
let rec best ~runs_allowed x ~pos ~len =
  let best_cost = ref (1 + len) in
  let best_emit = ref (fun w -> encode_plain w x ~pos ~len) in
  if len > 0 then begin
    let c, bases, widths = frame_plan x ~pos ~len in
    if c < !best_cost then begin
      best_cost := c;
      best_emit := fun w -> encode_frame_plan w x ~pos ~len bases widths
    end
  end;
  if len > 1 then begin
    let c, bases, widths = delta_plan x ~pos ~len in
    if c < !best_cost then begin
      best_cost := c;
      best_emit := fun w -> encode_delta_plan w x ~pos ~len bases widths
    end
  end;
  if runs_allowed && len > 1 then begin
    let limit = len / 2 in
    let r = count_runs_bounded x ~pos ~len ~limit in
    if r <= limit then begin
      let values, lengths = runs_of x ~pos ~len ~r in
      let cv, ev = best ~runs_allowed:false values ~pos:0 ~len:r in
      let cl, el = best ~runs_allowed:false lengths ~pos:0 ~len:r in
      let c = 2 + cv + cl in
      if c < !best_cost then begin
        best_cost := c;
        best_emit :=
          fun w ->
            Words.push w runs;
            Words.push w (Int64.of_int r);
            ev w;
            el w
      end
    end
  end;
  (!best_cost, !best_emit)

(* 1-pass fast bitpacking for ephemeral scratch spills: samples only the first miniblock
   to pick plain vs. frame vs. delta, then encodes directly in one pass without RLE
   trials or plan arrays. Cuts France scratch I/O ~3x while staying at Rust SIMD speed. *)
let encode_frame_fast w x ~pos ~len =
  Words.push w frame;
  let stop = pos + len in
  let p = ref pos in
  while !p < stop do
    let m = min miniblock (stop - !p) in
    let mn, mx = C.min_max x ~pos:!p ~len:m in
    let width = width_of (mn, mx) in
    Words.push w mn;
    Words.push w (Int64.of_int width);
    let dst = Words.reserve w (C.packed_words ~len:m ~width) in
    C.pack x ~pos:!p ~len:m ~base:mn ~width (Words.buffer w) ~dst;
    p := !p + m
  done

let encode_delta_fast w x ~pos ~len =
  Words.push w delta;
  Words.push w (A.unsafe_get x pos);
  let n = len - 1 in
  let k = ref 0 in
  while !k < n do
    let m = min miniblock (n - !k) in
    let dmn, dmx = C.delta_min_max x ~pos:(pos + !k) ~len:(m + 1) in
    let width = width_of (dmn, dmx) in
    Words.push w dmn;
    Words.push w (Int64.of_int width);
    let dst = Words.reserve w (C.packed_words ~len:m ~width) in
    C.pack_deltas x ~pos:(pos + !k) ~len:(m + 1) ~base:dmn ~width (Words.buffer w) ~dst;
    k := !k + m
  done

let encode_ints_fast w x ~pos ~len =
  if len < 32 then encode_plain w x ~pos ~len
  else
    let m0 = min miniblock len in
    let mn0, mx0 = C.min_max x ~pos ~len:m0 in
    let wf = width_of (mn0, mx0) in
    let dmn0, dmx0 = C.delta_min_max x ~pos ~len:m0 in
    let wd = width_of (dmn0, dmx0) in
    if min wf wd >= 56 then encode_plain w x ~pos ~len
    else if wd < wf then encode_delta_fast w x ~pos ~len
    else encode_frame_fast w x ~pos ~len

let encode_ints ~fast w x ~pos ~len =
  if fast then encode_ints_fast w x ~pos ~len
  else (snd (best ~runs_allowed:true x ~pos ~len)) w

let encode_bits w bytes ~len =
  let n = C.packed_words ~len ~width:1 in
  let dst = Words.reserve w n in
  C.pack_bits bytes ~pos:0 ~len (Words.buffer w) ~dst

external pack_i32 : B.int32s -> int -> int -> B.int64s -> int -> unit = "caml_words_pack_i32" [@@noalloc]
external unpack_i32 : B.int64s -> int -> B.int32s -> int -> int -> unit = "caml_words_unpack_i32" [@@noalloc]

let encode_plain32 w (x : B.int32s) ~pos ~len =
  Words.push w plain32;
  let nw = (len + 1) lsr 1 in
  let dst = Words.reserve w nw in
  pack_i32 x pos len (Words.buffer w) dst

let frame_plan_i32 (x : B.int32s) ~pos ~len =
  let nb = (len + miniblock - 1) / miniblock in
  let bases = Array.make nb 0L and widths = Array.make nb 0 in
  let cost = ref 1 in
  for b = 0 to nb - 1 do
    let p = pos + (b * miniblock) in
    let m = min miniblock (pos + len - p) in
    let mn32, mx32 = K.min_max_int32 x ~pos:p ~len:m in
    let mn = Int64.of_int32 mn32 and mx = Int64.of_int32 mx32 in
    let w = width_of (mn, mx) in
    Array.unsafe_set bases b mn;
    Array.unsafe_set widths b w;
    cost := !cost + 2 + C.packed_words ~len:m ~width:w
  done;
  (!cost, bases, widths)

let delta_plan_i32 (x : B.int32s) ~pos ~len =
  let n = len - 1 in
  let nb = (n + miniblock - 1) / miniblock in
  let bases = Array.make nb 0L and widths = Array.make nb 0 in
  let cost = ref 2 in
  for b = 0 to nb - 1 do
    let k = b * miniblock in
    let m = min miniblock (n - k) in
    let dmn, dmx = K.delta_min_max_int32 x ~pos:(pos + k) ~len:(m + 1) in
    let w = width_of (dmn, dmx) in
    Array.unsafe_set bases b dmn;
    Array.unsafe_set widths b w;
    cost := !cost + 2 + C.packed_words ~len:m ~width:w
  done;
  (!cost, bases, widths)

let encode_frame_plan_i32 w (x : B.int32s) ~pos ~len bases widths =
  Words.push w frame;
  let nb = Array.length bases in
  for b = 0 to nb - 1 do
    let p = pos + (b * miniblock) in
    let m = min miniblock (pos + len - p) in
    let base = Array.unsafe_get bases b and width = Array.unsafe_get widths b in
    Words.push w base;
    Words.push w (Int64.of_int width);
    let dst = Words.reserve w (C.packed_words ~len:m ~width) in
    K.pack_int32 x ~pos:p ~len:m ~base ~width (Words.buffer w) ~dst
  done

let encode_delta_plan_i32 w (x : B.int32s) ~pos ~len bases widths =
  Words.push w delta;
  Words.push w (Int64.of_int32 (A.get x pos));
  let n = len - 1 in
  let nb = Array.length bases in
  for b = 0 to nb - 1 do
    let k = b * miniblock in
    let m = min miniblock (n - k) in
    let base = Array.unsafe_get bases b and width = Array.unsafe_get widths b in
    Words.push w base;
    Words.push w (Int64.of_int width);
    let dst = Words.reserve w (C.packed_words ~len:m ~width) in
    K.pack_deltas_int32 x ~pos:(pos + k) ~len:(m + 1) ~base ~width (Words.buffer w) ~dst
  done

let encode_plain_of_i32 w (x : B.int32s) ~pos ~len =
  Words.push w plain;
  let dst = Words.reserve w len in
  let buf = Words.buffer w in
  for i = 0 to len - 1 do
    A.unsafe_set buf (dst + i) (Int64.of_int32 (A.unsafe_get x (pos + i)))
  done

let runs_of_i32 (x : B.int32s) ~pos ~len ~r =
  let values = B.create B.int64 r and lengths = B.create B.int64 r in
  let k = ref (-1) in
  for i = pos to pos + len - 1 do
    let v = A.unsafe_get x i in
    if i = pos || v <> A.unsafe_get x (i - 1) then begin
      incr k;
      A.unsafe_set values !k (Int64.of_int32 v);
      A.unsafe_set lengths !k 1L
    end
    else A.unsafe_set lengths !k (Int64.succ (A.unsafe_get lengths !k))
  done;
  (values, lengths)

let best_i32 (x : B.int32s) ~pos ~len =
  let best_cost = ref (1 + len) in
  let best_emit = ref (fun w -> encode_plain_of_i32 w x ~pos ~len) in
  if len > 0 then begin
    let c, bases, widths = frame_plan_i32 x ~pos ~len in
    if c < !best_cost then begin
      best_cost := c;
      best_emit := fun w -> encode_frame_plan_i32 w x ~pos ~len bases widths
    end
  end;
  if len > 1 then begin
    let c, bases, widths = delta_plan_i32 x ~pos ~len in
    if c < !best_cost then begin
      best_cost := c;
      best_emit := fun w -> encode_delta_plan_i32 w x ~pos ~len bases widths
    end
  end;
  if len > 1 then begin
    let limit = len / 2 in
    let r = K.count_runs_bounded_int32 x ~pos ~len ~limit in
    if r <= limit then begin
      let values, lengths = runs_of_i32 x ~pos ~len ~r in
      let cv, ev = best ~runs_allowed:false values ~pos:0 ~len:r in
      let cl, el = best ~runs_allowed:false lengths ~pos:0 ~len:r in
      let c = 2 + cv + cl in
      if c < !best_cost then begin
        best_cost := c;
        best_emit :=
          fun w ->
            Words.push w runs;
            Words.push w (Int64.of_int r);
            ev w;
            el w
      end
    end
  end;
  (!best_cost, !best_emit)

let encode_ints32_fast w (x : B.int32s) ~pos ~len =
  if len < 64 then encode_plain32 w x ~pos ~len
  else
    let m0 = min miniblock len in
    let mn0_32, mx0_32 = K.min_max_int32 x ~pos ~len:m0 in
    let wf = width_of (Int64.of_int32 mn0_32, Int64.of_int32 mx0_32) in
    let dmn0, dmx0 = K.delta_min_max_int32 x ~pos ~len:m0 in
    let wd = width_of (dmn0, dmx0) in
    if min wf wd >= 26 then encode_plain32 w x ~pos ~len
    else if wd < wf then begin
      Words.push w delta;
      Words.push w (Int64.of_int32 (A.unsafe_get x pos));
      let n = len - 1 in
      let k = ref 0 in
      while !k < n do
        let m = min miniblock (n - !k) in
        let dmn, dmx = K.delta_min_max_int32 x ~pos:(pos + !k) ~len:(m + 1) in
        let width = width_of (dmn, dmx) in
        Words.push w dmn;
        Words.push w (Int64.of_int width);
        let dst = Words.reserve w (C.packed_words ~len:m ~width) in
        K.pack_deltas_int32 x ~pos:(pos + !k) ~len:(m + 1) ~base:dmn ~width (Words.buffer w) ~dst;
        k := !k + m
      done
    end
    else begin
      Words.push w frame;
      let stop = pos + len in
      let p = ref pos in
      while !p < stop do
        let m = min miniblock (stop - !p) in
        let mn32, mx32 = K.min_max_int32 x ~pos:!p ~len:m in
        let mn = Int64.of_int32 mn32 and mx = Int64.of_int32 mx32 in
        let width = width_of (mn, mx) in
        Words.push w mn;
        Words.push w (Int64.of_int width);
        let dst = Words.reserve w (C.packed_words ~len:m ~width) in
        K.pack_int32 x ~pos:!p ~len:m ~base:mn ~width (Words.buffer w) ~dst;
        p := !p + m
      done
    end

let encode_ints32 ~fast w (x : B.int32s) ~pos ~len =
  if fast then encode_ints32_fast w x ~pos ~len else (snd (best_i32 x ~pos ~len)) w

let rec encode_col : type a. fast:bool -> Words.t -> a Column.t -> unit =
 fun ~fast w c ->
  let rows = Column.length c in
  Words.push w (Int64.of_int rows);
  (match Column.validity c with
  | None -> Words.push w 0L
  | Some v ->
      let nulls = C.count_zero_bytes v ~pos:0 ~len:rows in
      Words.push w (Int64.of_int nulls);
      if nulls > 0 then encode_bits w v ~len:rows);
  match Column.data c with
  | Column.Ints x -> encode_ints ~fast w x ~pos:0 ~len:rows
  | Column.Ints32 x -> encode_ints32 ~fast w x ~pos:0 ~len:rows
  | Column.Floats x ->
      let dst = Words.reserve w rows in
      let buf = Words.buffer w in
      for i = 0 to rows - 1 do
        A.unsafe_set buf (dst + i) (Int64.bits_of_float (A.unsafe_get x i))
      done
  | Column.Bools x -> encode_bits w x ~len:rows
  | Column.Strings { codes; _ } ->
      if fast then encode_plain32 w codes ~pos:0 ~len:rows
      else encode_ints32 ~fast:false w codes ~pos:0 ~len:rows
  | Column.Lists { offsets; values } ->
      let lengths = B.create B.int64 rows in
      for i = 0 to rows - 1 do
        A.unsafe_set lengths i (Int64.sub (A.unsafe_get offsets (i + 1)) (A.unsafe_get offsets i))
      done;
      encode_ints ~fast w lengths ~pos:0 ~len:rows;
      let first = Int64.to_int (A.get offsets 0) in
      let last = Int64.to_int (A.get offsets rows) in
      encode_col ~fast w (Column.sub values ~pos:first ~len:(last - first))

let encode ?(fast = false) w c = encode_col ~fast w c

(* ---- Zone maps ---- *)

let zone (type a) (c : a Column.t) =
  let n = Column.length c in
  if n = 0 then None
  else
    match (Column.data c, Column.validity c) with
    | Column.Ints x, None -> Some (C.min_max x ~pos:0 ~len:n)
    | Column.Ints x, Some v ->
        let i = ref 0 in
        while !i < n && A.unsafe_get v !i = 0 do
          incr i
        done;
        if !i = n then None
        else begin
          let first = A.unsafe_get x !i in
          let mn = ref first and mx = ref first in
          for j = !i + 1 to n - 1 do
            if A.unsafe_get v j <> 0 then begin
              let u = A.unsafe_get x j in
              if Int64.compare u !mn < 0 then mn := u;
              if Int64.compare u !mx > 0 then mx := u
            end
          done;
          Some (!mn, !mx)
        end
    | Column.Ints32 x, None ->
        let mn, mx = C.min_max_i32 x ~pos:0 ~len:n in
        Some (Int64.of_int32 mn, Int64.of_int32 mx)
    | Column.Ints32 x, Some v ->
        let i = ref 0 in
        while !i < n && A.unsafe_get v !i = 0 do
          incr i
        done;
        if !i = n then None
        else begin
          let first = Int32.to_int (A.unsafe_get x !i) in
          let mn = ref first and mx = ref first in
          for j = !i + 1 to n - 1 do
            if A.unsafe_get v j <> 0 then begin
              let u = Int32.to_int (A.unsafe_get x j) in
              if u < !mn then mn := u;
              if u > !mx then mx := u
            end
          done;
          Some (Int64.of_int !mn, Int64.of_int !mx)
        end
    | Column.Bools x, None ->
        let has0 = ref false and has1 = ref false and i = ref 0 in
        while !i < n && not (!has0 && !has1) do
          if A.unsafe_get x !i = 0 then has0 := true else has1 := true;
          incr i
        done;
        Some ((if !has0 then 0L else 1L), if !has1 then 1L else 0L)
    | Column.Bools x, Some v ->
        let has0 = ref false and has1 = ref false and i = ref 0 in
        while !i < n && not (!has0 && !has1) do
          if A.unsafe_get v !i <> 0 then
            if A.unsafe_get x !i = 0 then has0 := true else has1 := true;
          incr i
        done;
        if (not !has0) && not !has1 then None
        else Some ((if !has0 then 0L else 1L), if !has1 then 1L else 0L)
    | Column.Floats x, None ->
        let first = A.unsafe_get x 0 in
        let mn = ref first and mx = ref first in
        for i = 1 to n - 1 do
          let u = A.unsafe_get x i in
          if Float.compare u !mn < 0 then mn := u;
          if Float.compare u !mx > 0 then mx := u
        done;
        Some (Int64.bits_of_float !mn, Int64.bits_of_float !mx)
    | Column.Floats x, Some v ->
        let i = ref 0 in
        while !i < n && A.unsafe_get v !i = 0 do
          incr i
        done;
        if !i = n then None
        else begin
          let first = A.unsafe_get x !i in
          let mn = ref first and mx = ref first in
          for j = !i + 1 to n - 1 do
            if A.unsafe_get v j <> 0 then begin
              let u = A.unsafe_get x j in
              if Float.compare u !mn < 0 then mn := u;
              if Float.compare u !mx > 0 then mx := u
            end
          done;
          Some (Int64.bits_of_float !mn, Int64.bits_of_float !mx)
        end
    | (Column.Strings _ | Column.Lists _), _ -> None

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

let i32_min64 = Int64.of_int32 Int32.min_int
let i32_max64 = Int64.of_int32 Int32.max_int

let zone_fits_i32 = function
  | Some (mn, mx) -> Int64.compare mn i32_min64 >= 0 && Int64.compare mx i32_max64 <= 0
  | None -> false

let decode_plain32 cur n =
  let nw = (n + 1) lsr 1 in
  let p = take cur nw "plain int32s" in
  let out = B.create B.int32 n in
  unpack_i32 cur.words p out 0 n;
  out

let try_narrow_col ?validity (x : B.int64s) n =
  if n = 0 then Column.of_ints32 ?validity (B.create B.int32 0)
  else
    let out32 = B.create B.int32 n in
    if Engine_kernels.Active.try_narrow_i64_to_i32 x ~pos:0 out32 ~dst:0 ~len:n then
      Column.of_ints32 ?validity out32
    else Column.of_ints ?validity x

let i64_fits_i32 v = Int64.compare v i32_min64 >= 0 && Int64.compare v i32_max64 <= 0

(* O(n / 128) header pre-scan proving all frame-packed miniblocks fit in int32. *)
let frame_blocks_fit_i32 cur n =
  let saved = cur.pos in
  let rec go p =
    if p >= n then true
    else
      let m = min miniblock (n - p) in
      let base = word cur "base" in
      let w = width cur in
      ignore (take cur (C.packed_words ~len:m ~width:w) "packed integers" : int);
      if
        w <= 32 && i64_fits_i32 base
        && Int64.compare (Int64.sub i32_max64 base)
             (if w = 32 then 0xFFFF_FFFFL else Int64.pred (Int64.shift_left 1L w))
           >= 0
      then go (p + m)
      else false
  in
  let ok = go 0 in
  cur.pos <- saved;
  ok

let decode_ints_col ~want_i32 ~try_narrow ?validity cur n =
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
  | 0L -> Column.of_ints ?validity (B.sub cur.words ~pos:(take cur n "plain integers") ~len:n)
  | 4L -> Column.of_ints32 ?validity (decode_plain32 cur n)
  | 1L ->
      if want_i32 || (try_narrow && frame_blocks_fit_i32 cur n) then begin
        let out = B.create B.int32 n in
        blocks n (fun p m src base width ->
            K.unpack_int32 cur.words ~pos:src ~width ~base out ~dst:p ~len:m);
        Column.of_ints32 ?validity out
      end
      else begin
        let out = B.create B.int64 n in
        blocks n (fun p m src base width ->
            C.unpack cur.words ~pos:src ~width ~base out ~dst:p ~len:m);
        if try_narrow then try_narrow_col ?validity out n else Column.of_ints ?validity out
      end
  | 2L ->
      if n = 0 then fail "delta encoding of no values";
      let first = word cur "first value" in
      if want_i32 then begin
        let out = B.create B.int32 n in
        A.unsafe_set out 0 (Int64.to_int32 first);
        blocks (n - 1) (fun k m src base width ->
            K.unpack_int32 cur.words ~pos:src ~width ~base out ~dst:(k + 1) ~len:m);
        K.delta_decode_int32 out ~pos:0 ~len:n;
        Column.of_ints32 ?validity out
      end
      else if try_narrow && i64_fits_i32 first then begin
        let saved = cur.pos in
        let out32 = B.create B.int32 n in
        A.unsafe_set out32 0 (Int64.to_int32 first);
        let acc = ref (Int64.to_int first) in
        let rec go k =
          if k >= n - 1 then true
          else
            let m = min miniblock (n - 1 - k) in
            let base = word cur "base" in
            let w = width cur in
            let src = take cur (C.packed_words ~len:m ~width:w) "packed integers" in
            if K.unpack_delta_int32_checked cur.words ~pos:src ~width:w ~base ~acc:!acc out32 ~dst:(k + 1) ~len:m then begin
              acc := Int32.to_int (A.unsafe_get out32 (k + m));
              go (k + m)
            end
            else false
        in
        if go 0 then Column.of_ints32 ?validity out32
        else begin
          cur.pos <- saved;
          let out = B.create B.int64 n in
          A.unsafe_set out 0 first;
          blocks (n - 1) (fun k m src base width ->
              C.unpack cur.words ~pos:src ~width ~base out ~dst:(k + 1) ~len:m);
          C.prefix_sum out ~pos:0 ~len:n;
          Column.of_ints ?validity out
        end
      end
      else begin
        let out = B.create B.int64 n in
        A.unsafe_set out 0 first;
        blocks (n - 1) (fun k m src base width ->
            C.unpack cur.words ~pos:src ~width ~base out ~dst:(k + 1) ~len:m);
        C.prefix_sum out ~pos:0 ~len:n;
        Column.of_ints ?validity out
      end
  | 3L ->
      let r = small_word cur "run count" ~max:n in
      let values = decode_ints ~runs_allowed:false cur r in
      let lengths = decode_ints ~runs_allowed:false cur r in
      let narrow_runs =
        (want_i32 || try_narrow)
        && (r = 0 || let mn, mx = C.min_max values ~pos:0 ~len:r in i64_fits_i32 mn && i64_fits_i32 mx)
      in
      if narrow_runs then begin
        let out = B.create B.int32 n in
        let p = ref 0 in
        for k = 0 to r - 1 do
          let l = A.unsafe_get lengths k in
          if Int64.compare l 1L < 0 || Int64.compare l (Int64.of_int (n - !p)) > 0 then
            fail "invalid run length %Ld" l;
          let li = Int64.to_int l in
          let v = Int64.to_int32 (A.unsafe_get values k) in
          for i = !p to !p + li - 1 do
            A.unsafe_set out i v
          done;
          p := !p + li
        done;
        if !p <> n then fail "runs cover %d values, expected %d" !p n;
        Column.of_ints32 ?validity out
      end
      else begin
        let out = B.create B.int64 n in
        let p = ref 0 in
        for k = 0 to r - 1 do
          let l = A.unsafe_get lengths k in
          if Int64.compare l 1L < 0 || Int64.compare l (Int64.of_int (n - !p)) > 0 then
            fail "invalid run length %Ld" l;
          let li = Int64.to_int l in
          let v = A.unsafe_get values k in
          for i = !p to !p + li - 1 do
            A.unsafe_set out i v
          done;
          p := !p + li
        done;
        if !p <> n then fail "runs cover %d values, expected %d" !p n;
        Column.of_ints ?validity out
      end
  | e -> fail "unknown integer encoding %Ld" e

(* Decodes [rows] list lengths and builds [offsets] (length [rows + 1]) in one buffer
   without an intermediate lengths allocation. *)
let decode_list_offsets cur rows =
  let offsets = B.create B.int64 (rows + 1) in
  let blocks count f =
    let rec go p =
      if p < count then begin
        let m = min miniblock (count - p) in
        let base = word cur "base" in
        let w = width cur in
        let src = take cur (C.packed_words ~len:m ~width:w) "packed integers" in
        f p m src base w;
        go (p + m)
      end
    in
    go 0
  in
  let rc, src_ba, src_pos =
    match word cur "integer encoding" with
    | 0L ->
        let p = take cur rows "plain integers" in
        (K.lengths_to_offsets_int64 cur.words ~pos:p offsets ~len:rows ~max_elements, cur.words, p)
    | 1L ->
        blocks rows (fun p m src base w ->
            C.unpack cur.words ~pos:src ~width:w ~base offsets ~dst:(1 + p) ~len:m);
        (K.lengths_to_offsets_int64 offsets ~pos:1 offsets ~len:rows ~max_elements, offsets, 1)
    | 2L ->
        if rows = 0 then fail "delta encoding of no values";
        A.unsafe_set offsets 1 (word cur "first value");
        blocks (rows - 1) (fun k m src base w ->
            C.unpack cur.words ~pos:src ~width:w ~base offsets ~dst:(2 + k) ~len:m);
        C.prefix_sum offsets ~pos:1 ~len:rows;
        (K.lengths_to_offsets_int64 offsets ~pos:1 offsets ~len:rows ~max_elements, offsets, 1)
    | 3L ->
        let r = small_word cur "run count" ~max:rows in
        let values = decode_ints ~runs_allowed:false cur r in
        let lengths = decode_ints ~runs_allowed:false cur r in
        let p = ref 0 in
        for k = 0 to r - 1 do
          let l = A.unsafe_get lengths k in
          if Int64.compare l 1L < 0 || Int64.compare l (Int64.of_int (rows - !p)) > 0 then
            fail "invalid run length %Ld" l;
          let li = Int64.to_int l in
          let v = A.unsafe_get values k in
          for i = !p to !p + li - 1 do
            A.unsafe_set offsets (1 + i) v
          done;
          p := !p + li
        done;
        if !p <> rows then fail "runs cover %d values, expected %d" !p rows;
        (K.lengths_to_offsets_int64 offsets ~pos:1 offsets ~len:rows ~max_elements, offsets, 1)
    | e -> fail "unknown integer encoding %Ld" e
  in
  if rc >= 0 then fail "invalid list length %Ld" (A.unsafe_get src_ba (src_pos + rc))
  else if rc < -1 then fail "too many list elements";
  offsets

let rec decode_page : type a. ?zone:int64 * int64 -> a Type.t -> Dict.t -> cursor -> int -> a Column.t =
 fun ?zone ty dict cur rows ->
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
  | Type.Int ->
      let want_i32 = zone_fits_i32 zone in
      decode_ints_col ~want_i32 ~try_narrow:(zone = None) ?validity cur rows
  | Type.Float ->
      let p = take cur rows "floats" in
      let out = B.create B.float64 rows in
      let w = cur.words in
      for i = 0 to rows - 1 do
        A.unsafe_set out i (Int64.float_of_bits (A.unsafe_get w (p + i)))
      done;
      Column.of_floats ?validity out
  | Type.Bool -> Column.of_bools ?validity (decode_bits cur rows "booleans")
  | Type.String ->
      let size = Dict.size dict in
      let raw_col = decode_ints_col ~want_i32:false ~try_narrow:true cur rows in
      let codes =
        match Column.data raw_col with
        | Column.Ints32 codes ->
            (match validity with
            | None ->
                if rows > 0 then begin
                  let mn, mx = C.min_max_i32 codes ~pos:0 ~len:rows in
                  if Int32.compare mn 0l < 0 || Int32.to_int mx >= size then
                    for i = 0 to rows - 1 do
                      let c = Int32.to_int (A.unsafe_get codes i) in
                      if c < 0 || c >= size then
                        fail "string code %d out of the dictionary (%d strings)" c size
                    done
                end
            | Some v ->
                for i = 0 to rows - 1 do
                  if A.unsafe_get v i = 0 then A.unsafe_set codes i 0l
                  else begin
                    let c = Int32.to_int (A.unsafe_get codes i) in
                    if c < 0 || c >= size then
                      fail "string code %d out of the dictionary (%d strings)" c size
                  end
                done);
            codes
        | Column.Ints x ->
            let size64 = Int64.of_int size in
            let out = B.create B.int32 rows in
            (match validity with
            | None ->
                for i = 0 to rows - 1 do
                  let c = A.unsafe_get x i in
                  if Int64.compare c 0L < 0 || Int64.compare c size64 >= 0 then
                    fail "string code %Ld out of the dictionary (%d strings)" c size;
                  A.unsafe_set out i (Int64.to_int32 c)
                done
            | Some v ->
                for i = 0 to rows - 1 do
                  if A.unsafe_get v i = 0 then A.unsafe_set out i 0l
                  else begin
                    let c = A.unsafe_get x i in
                    if Int64.compare c 0L < 0 || Int64.compare c size64 >= 0 then
                      fail "string code %Ld out of the dictionary (%d strings)" c size;
                    A.unsafe_set out i (Int64.to_int32 c)
                  end
                done);
            out
      in
      Column.of_codes_unchecked ?validity dict codes
  | Type.List elt ->
      let offsets = decode_list_offsets cur rows in
      let total = Int64.to_int (A.unsafe_get offsets rows) in
      let values = decode_page elt dict cur total in
      if Column.validity values <> None then fail "null list elements";
      Column.of_offsets_unchecked ?validity offsets values

let decode ?zone ty ~dict words ~pos ~len ~rows =
  (try B.check_range words ~pos ~len
   with Invalid_argument _ -> fail "page [%d, +%d) out of the file" pos len);
  let cur = { words; pos; stop = pos + len } in
  let c = decode_page ?zone ty dict cur rows in
  if cur.pos <> cur.stop then
    fail "%d unused words at the end of the page" (cur.stop - cur.pos);
  c
