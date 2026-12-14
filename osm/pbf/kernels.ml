open Engine_buffer
module A = Bigarray.Array1

(* Reading state: the position of the next byte. One small allocation per
   kernel call; the field is an immediate, so writes need no barrier. *)
type st = { mutable i : int }

(* Precondition of every kernel: the range is within the string and its
   last byte ends a varint. Then any varint starting inside the range ends
   inside it, so the reads below need no bounds checks. *)
let check src ~pos ~len =
  if pos < 0 || len < 0 || pos > String.length src - len then
    invalid_arg "Kernels: source range out of string";
  if len > 0 && Char.code (String.unsafe_get src (pos + len - 1)) >= 0x80 then
    Wire.malformed "packed field: truncated varint"

let rec read_slow st src i shift acc =
  let b = Char.code (String.unsafe_get src i) in
  let acc = if shift < 63 then acc lor ((b land 0x7f) lsl shift) else acc in
  if b < 0x80 then begin
    st.i <- i + 1;
    acc
  end
  else if shift >= 63 then Wire.malformed "varint longer than 10 bytes"
  else read_slow st src (i + 1) (shift + 7) acc

let[@inline] read st src =
  let i = st.i in
  let b = Char.code (String.unsafe_get src i) in
  if b < 0x80 then begin
    st.i <- i + 1;
    b
  end
  else read_slow st src (i + 1) 7 (b land 0x7f)

let[@inline] zigzag v = (v lsr 1) lxor -(v land 1)

let delta_zigzag src ~pos ~len (dst : int64s) ~dst_pos =
  check src ~pos ~len;
  let fast =
    Engine_kernels.Active.pbf_delta_zigzag src ~pos ~len dst ~dst_pos
  in
  if fast >= 0 then fast
  else
    let limit = pos + len in
    let st = { i = pos } in
    let k = ref dst_pos and acc = ref 0 in
    while st.i < limit do
      acc := !acc + zigzag (read st src);
      A.set dst !k (Int64.of_int !acc);
      incr k
    done;
    !k - dst_pos

let min_int32 = -0x8000_0000
let max_int32 = 0x7fff_ffff

let[@inline never] not_representable nano =
  Wire.malformed "coordinate %d nanodegrees is not a multiple of 1e-7 degrees"
    nano

let[@inline never] out_of_range what v =
  Wire.malformed "coordinate out of range (%s %d)" what v

let delta_coords src ~pos ~len (dst : int32s) ~dst_pos ~offset ~granularity =
  check src ~pos ~len;
  if granularity <= 0 then Wire.malformed "granularity %d" granularity;
  let fast =
    Engine_kernels.Active.pbf_delta_coords src ~pos ~len dst ~dst_pos ~offset
      ~granularity
  in
  if fast >= 0 then fast
  else begin
    (* Keeps [offset + granularity * raw] within the native int range. *)
    let bound = (1 lsl 61) / granularity in
    let limit = pos + len in
    let st = { i = pos } in
    let k = ref dst_pos and raw = ref 0 in
    if granularity mod 100 = 0 && offset mod 100 = 0 then begin
      (* Common case (granularity 100, offset 0): exact by construction. *)
      let g = granularity / 100 and o = offset / 100 in
      while st.i < limit do
        raw := !raw + zigzag (read st src);
        let r = !raw in
        if r > bound || r < -bound then out_of_range "raw" r;
        let v = o + (g * r) in
        if v > max_int32 || v < min_int32 then out_of_range "1e-7 degrees" v;
        A.set dst !k (Int32.of_int v);
        incr k
      done
    end
    else
      while st.i < limit do
        raw := !raw + zigzag (read st src);
        let r = !raw in
        if r > bound || r < -bound then out_of_range "raw" r;
        let nano = offset + (granularity * r) in
        if nano mod 100 <> 0 then not_representable nano;
        let v = nano / 100 in
        if v > max_int32 || v < min_int32 then out_of_range "1e-7 degrees" v;
        A.set dst !k (Int32.of_int v);
        incr k
      done;
    !k - dst_pos
  end

let coord ~offset ~granularity raw =
  if granularity <= 0 then Wire.malformed "granularity %d" granularity;
  let bound = (1 lsl 61) / granularity in
  if raw > bound || raw < -bound then out_of_range "raw" raw;
  let nano = offset + (granularity * raw) in
  if nano mod 100 <> 0 then not_representable nano;
  let v = nano / 100 in
  if v > max_int32 || v < min_int32 then out_of_range "1e-7 degrees" v;
  Int32.of_int v

let[@inline never] bad_string_id v strings =
  Wire.malformed "string index %d out of a table of %d strings" v strings

let string_ids src ~pos ~len (dst : int32s) ~dst_pos ~strings =
  check src ~pos ~len;
  let fast =
    Engine_kernels.Active.pbf_string_ids src ~pos ~len dst ~dst_pos ~strings
  in
  if fast >= 0 then fast
  else
    let limit = pos + len in
    let st = { i = pos } in
    let k = ref dst_pos in
    while st.i < limit do
      let v = read st src in
      (* [v < 0] after wrapping of a 10-byte varint. *)
      if v < 0 || v >= strings then bad_string_id v strings;
      A.set dst !k (Int32.of_int v);
      incr k
    done;
    !k - dst_pos

let member_types src ~pos ~len (dst : uint8s) ~dst_pos =
  check src ~pos ~len;
  let limit = pos + len in
  let st = { i = pos } in
  let k = ref dst_pos in
  while st.i < limit do
    let v = read st src in
    if v < 0 || v > 2 then Wire.malformed "member type %d" v;
    A.set dst !k v;
    incr k
  done;
  !k - dst_pos

let dense_tags src ~pos ~len ~nodes ~(offsets : int32s) ~offsets_pos
    ~(keys : int32s) ~(values : int32s) ~tags_pos ~strings =
  check src ~pos ~len;
  let fast =
    Engine_kernels.Active.pbf_dense_tags src ~pos ~len ~nodes ~offsets
      ~offsets_pos ~keys ~values ~tags_pos ~strings
  in
  if fast >= 0 then fast
  else begin
    let limit = pos + len in
    let st = { i = pos } in
    let t = ref tags_pos in
    for n = offsets_pos to offsets_pos + nodes - 1 do
      A.set offsets n (Int32.of_int !t);
      let continue = ref true in
      while !continue do
        if st.i >= limit then Wire.malformed "dense nodes: keys_vals too short";
        let k = read st src in
        if k = 0 then continue := false
        else begin
          if st.i >= limit then
            Wire.malformed "dense nodes: key without value in keys_vals";
          let v = read st src in
          if k < 0 || k >= strings then bad_string_id k strings;
          if v < 0 || v >= strings then bad_string_id v strings;
          (* Callers size [keys] for [(varints - nodes) / 2] tags. A valid
             field never exceeds it, but a malformed one can put too many tags
             on its first nodes before running out of terminators. *)
          if !t >= A.dim keys || !t >= A.dim values then
            Wire.malformed "dense nodes: keys_vals has too few terminators";
          A.set keys !t (Int32.of_int k);
          A.set values !t (Int32.of_int v);
          incr t
        end
      done
    done;
    if st.i <> limit then Wire.malformed "dense nodes: keys_vals too long";
    !t - tags_pos
  end
