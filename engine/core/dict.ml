module A = Bigarray.Array1

type chars = (char, Bigarray.int8_unsigned_elt, Bigarray.c_layout) A.t

(* See [index] below. *)
type index = { mutable slots : Engine_buffer.int32s; mutable count : int }

(* Off-heap storage for strings added after the base: immutable-on-swap pair so concurrent
   lock-free readers ([get], [compare], [byte_length], [blit_bytes]) always observe a
   consistent [(tdata, tends)] pair for any code already handed out. *)
type tail_buf = { tdata : chars; tends : Engine_buffer.int64s }

(* Small transient dictionaries (e.g. per-block/per-batch dicts with <= 4096 strings) keep
   their tail in a tiny OCaml string array to avoid per-batch Bigarray and 512 KB cache
   allocations. Persistent dictionaries and any dictionary growing past [small_limit]
   promote their tail to off-heap Bigarrays so Planet-scale dictionaries (~200M strings)
   hold zero strings in the OCaml heap. *)
let small_limit = 4096
let next_dict_id = Atomic.make 0
let fresh_id () = Atomic.fetch_and_add next_dict_id 1

type hot_snap = {
  snap_base : int;
  snap_data : chars;
  snap_ends : Engine_buffer.int64s;
  snap_tdata : chars;
  snap_tends : Engine_buffer.int64s;
  snap_slots : Engine_buffer.int32s;
}

type t = {
  id : int;
      (** Monotonic unique ID for lock-free/GC-free remap cache keying. *)
  data : chars;  (** Base strings, concatenated. *)
  ends : Engine_buffer.int64s;  (** End offset of each base string. *)
  base : int;
  mutable small_tail : string array;
      (** Non-empty while in small-transient mode. *)
  mutable tail_buf : tail_buf;  (** Off-heap strings added after the base. *)
  mutable tail_bytes : int;  (** Bytes used in [tail_buf.tdata]. *)
  mutable tail_size : int;
      (** Number of strings in tail (either small or off-heap). *)
  mutable offheap_tail : bool;
  mutable index : index option;
  lock : Mutex.t;
      (** For [index], [find] and [add]: queries run on several domains. *)
  mutable last_remap_id : int;
      (** 1-entry cache of the last source dictionary ID remapped into [dst]
          (protected by [dst.lock]): reuses the code-mapping array across
          columns sharing a block dictionary without retaining source
          dictionaries or touching ephemerons. *)
  mutable last_remap_len : int;
  mutable last_remap : int array;
  mutable src_remap_dst : int;
      (** Destination dictionary ID cached on [src] by {!intern_codes} ([-1]
          until bound). Once bound, slots transition at most once from [-1] to
          [>= 0] before worker tasks read them, enabling lock-free parallel
          {!remap_codes}. *)
  mutable src_remap : Engine_buffer.int32s;
  mutable pre_all_mapped : bool;
  hot_snap : hot_snap option Atomic.t;
      (** Frozen read-only prefix snapshot (published at 4k/16k/64k/256k
          strings) for lock-free parallel {!pre_intern} during bulk loading. *)
  mutable hot_snap_next : int;
  mutable persistent : bool;
}

(* Per-domain direct-mapped cache for off-heap string reads (4,096 slots, ~32 KiB per
   domain): avoids cross-core cache-line bouncing on a shared cache array and avoids
   allocating [(code, str)] tuples on misses. Only short strings (<= 128 bytes) are
   cached so large strings are never pinned in DLS. *)
let dls_cache_size = 1 lsl 12
let dls_cache_mask = dls_cache_size - 1
let dls_cache_max_len = 128

type domain_cache = {
  dict_ids : int array;
  codes : int array;
  strs : string array;
}

let domain_cache_key =
  Domain.DLS.new_key (fun () ->
      {
        dict_ids = Array.make dls_cache_size (-1);
        codes = Array.make dls_cache_size (-1);
        strs = Array.make dls_cache_size "";
      })

let empty_chars = A.create Bigarray.char Bigarray.c_layout 0
let empty_i32 = Engine_buffer.create Engine_buffer.int32 0

let empty_tail_buf () =
  { tdata = empty_chars; tends = Engine_buffer.create Engine_buffer.int64 0 }

let create () =
  {
    id = fresh_id ();
    data = empty_chars;
    ends = Engine_buffer.create Engine_buffer.int64 0;
    base = 0;
    small_tail = Array.make 16 "";
    tail_buf = empty_tail_buf ();
    tail_bytes = 0;
    tail_size = 0;
    offheap_tail = false;
    index = None;
    lock = Mutex.create ();
    last_remap_id = -1;
    last_remap_len = 0;
    last_remap = [||];
    src_remap_dst = -1;
    src_remap = empty_i32;
    pre_all_mapped = false;
    hot_snap = Atomic.make None;
    hot_snap_next = 4096;
    persistent = false;
  }

let of_buffers ~data ~ends =
  let n = A.dim ends in
  let prev = ref 0L in
  for i = 0 to n - 1 do
    let e = A.get ends i in
    if
      Int64.compare e !prev < 0
      || Int64.compare e (Int64.of_int (A.dim data)) > 0
    then
      invalid_arg
        "Dict.of_buffers: string ends are not increasing within the data";
    prev := e
  done;
  {
    id = fresh_id ();
    data;
    ends;
    base = n;
    small_tail = [||];
    tail_buf = empty_tail_buf ();
    tail_bytes = 0;
    tail_size = 0;
    offheap_tail = true;
    index = None;
    lock = Mutex.create ();
    last_remap_id = -1;
    last_remap_len = 0;
    last_remap = [||];
    src_remap_dst = -1;
    src_remap = empty_i32;
    pre_all_mapped = false;
    hot_snap = Atomic.make None;
    hot_snap_next = 4096;
    persistent = false;
  }

let of_packed_strings ~(data : string) ~(offsets : Engine_buffer.int32s) =
  let m = A.dim offsets in
  if m < 1 then invalid_arg "Dict.of_packed_strings: offsets empty";
  let n = m - 1 in
  let total = Int32.to_int (A.unsafe_get offsets n) in
  if total < 0 || total > String.length data then
    invalid_arg "Dict.of_packed_strings: offsets out of bounds";
  let buf = A.create Bigarray.char Bigarray.c_layout total in
  if total > 0 then
    begin if total = String.length data then
      Engine_kernels.Active.blit_string_to_chars data buf ~dpos:0
    else
      for k = 0 to total - 1 do
        A.unsafe_set buf k (String.unsafe_get data k)
      done
    end;
  let ends = Engine_buffer.create Engine_buffer.int64 n in
  let prev = ref 0 in
  for i = 0 to n - 1 do
    let e = Int32.to_int (A.unsafe_get offsets (i + 1)) in
    if e < !prev || e > total then
      invalid_arg "Dict.of_packed_strings: string offsets are not increasing";
    A.unsafe_set ends i (Int64.of_int e);
    prev := e
  done;
  {
    id = fresh_id ();
    data = buf;
    ends;
    base = n;
    small_tail = [||];
    tail_buf = empty_tail_buf ();
    tail_bytes = 0;
    tail_size = 0;
    offheap_tail = true;
    index = None;
    lock = Mutex.create ();
    last_remap_id = -1;
    last_remap_len = 0;
    last_remap = [||];
    src_remap_dst = -1;
    src_remap = empty_i32;
    pre_all_mapped = false;
    hot_snap = Atomic.make None;
    hot_snap_next = 4096;
    persistent = false;
  }

let id d = d.id
let size d = d.base + d.tail_size
let base_size d = d.base

let payload_bytes d =
  let base_b = A.dim d.data + (8 * d.base) in
  let tail_b =
    if d.tail_size = 0 then 0
    else if d.offheap_tail then d.tail_bytes + (8 * d.tail_size)
    else
      let sum = ref (8 * d.tail_size) in
      for i = 0 to d.tail_size - 1 do
        sum := !sum + String.length (Array.unsafe_get d.small_tail i)
      done;
      !sum
  in
  base_b + tail_b

let snapshot_buffers d =
  if d.tail_size = 0 then (d.data, A.dim d.data, d.ends, d.base)
  else
    Mutex.protect d.lock (fun () ->
        let n = d.base + d.tail_size in
        if d.tail_size = 0 then (d.data, A.dim d.data, d.ends, d.base)
        else if d.base = 0 && d.offheap_tail then
          let tb = d.tail_buf in
          (tb.tdata, d.tail_bytes, tb.tends, d.tail_size)
        else
          let base_bytes =
            if d.base = 0 then 0
            else Int64.to_int (A.unsafe_get d.ends (d.base - 1))
          in
          let tail_bytes =
            if d.offheap_tail then d.tail_bytes
            else
              let sum = ref 0 in
              for i = 0 to d.tail_size - 1 do
                sum := !sum + String.length (Array.unsafe_get d.small_tail i)
              done;
              !sum
          in
          let total_bytes = base_bytes + tail_bytes in
          let data = A.create Bigarray.char Bigarray.c_layout total_bytes in
          let ends = Engine_buffer.create Engine_buffer.int64 n in
          if base_bytes > 0 then
            A.blit (A.sub d.data 0 base_bytes) (A.sub data 0 base_bytes);
          if d.base > 0 then
            Engine_buffer.unsafe_blit_i64 d.ends 0 ends 0 d.base;
          if d.offheap_tail then begin
            let tb = d.tail_buf in
            if tail_bytes > 0 then
              A.blit
                (A.sub tb.tdata 0 tail_bytes)
                (A.sub data base_bytes tail_bytes);
            let bb = Int64.of_int base_bytes in
            for j = 0 to d.tail_size - 1 do
              A.unsafe_set ends (d.base + j)
                (Int64.add bb (A.unsafe_get tb.tends j))
            done
          end
          else begin
            let pos = ref base_bytes in
            for j = 0 to d.tail_size - 1 do
              let s = Array.unsafe_get d.small_tail j in
              let slen = String.length s in
              if slen > 0 then
                Engine_kernels.Active.blit_string_to_chars s data ~dpos:!pos;
              pos := !pos + slen;
              A.unsafe_set ends (d.base + j) (Int64.of_int !pos)
            done
          end;
          (data, total_bytes, ends, n))

let start_in (ends : Engine_buffer.int64s) i =
  if i = 0 then 0 else Int64.to_int (A.unsafe_get ends (i - 1))

let stop_in (ends : Engine_buffer.int64s) i = Int64.to_int (A.unsafe_get ends i)

let byte_length d code =
  if code < 0 || code >= size d then invalid_arg "Dict.byte_length";
  if code < d.base then stop_in d.ends code - start_in d.ends code
  else
    let j = code - d.base in
    if d.offheap_tail then
      let tb = d.tail_buf in
      stop_in tb.tends j - start_in tb.tends j
    else String.length (Array.unsafe_get d.small_tail j)

let blit_bytes d code dst dst_pos =
  if code < 0 || code >= size d then invalid_arg "Dict.blit_bytes";
  if code < d.base then begin
    let o = start_in d.ends code in
    let n = stop_in d.ends code - o in
    for k = 0 to n - 1 do
      Bytes.unsafe_set dst (dst_pos + k) (A.unsafe_get d.data (o + k))
    done
  end
  else
    let j = code - d.base in
    if d.offheap_tail then begin
      let tb = d.tail_buf in
      let o = start_in tb.tends j in
      let n = stop_in tb.tends j - o in
      for k = 0 to n - 1 do
        Bytes.unsafe_set dst (dst_pos + k) (A.unsafe_get tb.tdata (o + k))
      done
    end
    else
      let s = Array.unsafe_get d.small_tail j in
      Bytes.blit_string s 0 dst dst_pos (String.length s)

let get_offheap d code (buf : chars) s len =
  if len > dls_cache_max_len then
    String.init len (fun k -> A.unsafe_get buf (s + k))
  else
    let dc = Domain.DLS.get domain_cache_key in
    let slot = code lxor (d.id * 2654435761) land dls_cache_mask in
    if
      Array.unsafe_get dc.codes slot = code
      && Array.unsafe_get dc.dict_ids slot = d.id
    then Array.unsafe_get dc.strs slot
    else begin
      let str = String.init len (fun k -> A.unsafe_get buf (s + k)) in
      Array.unsafe_set dc.dict_ids slot d.id;
      Array.unsafe_set dc.codes slot code;
      Array.unsafe_set dc.strs slot str;
      str
    end

let get d code =
  if code < 0 || code >= size d then invalid_arg "Dict.get";
  if code < d.base then
    let s = start_in d.ends code in
    get_offheap d code d.data s (stop_in d.ends code - s)
  else
    let j = code - d.base in
    if d.offheap_tail then
      let tb = d.tail_buf in
      let s = start_in tb.tends j in
      get_offheap d code tb.tdata s (stop_in tb.tends j - s)
    else Array.unsafe_get d.small_tail j

(* ---- The index: string to code, for [find] and [add] ---- *)

let empty_slot = -1l

(* FNV-1a over the bytes (on 63-bit ints, so the offset basis loses its top bit), made non-negative. *)
let hash_string s =
  let h = ref 0x4bf29ce484222325 in
  for k = 0 to String.length s - 1 do
    h := !h lxor Char.code (String.unsafe_get s k) * 0x100000001b3
  done;
  !h land max_int

let hash_chars (data : chars) o n =
  let h = ref 0x4bf29ce484222325 in
  for k = 0 to n - 1 do
    h := !h lxor Char.code (A.unsafe_get data (o + k)) * 0x100000001b3
  done;
  !h land max_int

let hash_code d code =
  if code < d.base then
    let o = start_in d.ends code in
    hash_chars d.data o (stop_in d.ends code - o)
  else
    let j = code - d.base in
    if d.offheap_tail then
      let tb = d.tail_buf in
      let o = start_in tb.tends j in
      hash_chars tb.tdata o (stop_in tb.tends j - o)
    else hash_string (Array.unsafe_get d.small_tail j)

(* String [code] of [d] equals [s]. *)
let equal_code d code s =
  if code >= d.base && not d.offheap_tail then
    String.equal (Array.unsafe_get d.small_tail (code - d.base)) s
  else
    let buf, o, len =
      if code < d.base then
        let o = start_in d.ends code in
        (d.data, o, stop_in d.ends code - o)
      else
        let tb = d.tail_buf in
        let j = code - d.base in
        let o = start_in tb.tends j in
        (tb.tdata, o, stop_in tb.tends j - o)
    in
    len = String.length s
    &&
    let rec go k =
      k = len
      || Char.equal (A.unsafe_get buf (o + k)) (String.unsafe_get s k)
         && go (k + 1)
    in
    go 0

(* Strings [a] and [b] of [d] (read in place: no copy) are equal. *)
let equal_codes d a b =
  if b >= d.base && not d.offheap_tail then
    equal_code d a (Array.unsafe_get d.small_tail (b - d.base))
  else if a >= d.base && not d.offheap_tail then
    equal_code d b (Array.unsafe_get d.small_tail (a - d.base))
  else
    let ba, oa, na =
      if a < d.base then
        let o = start_in d.ends a in
        (d.data, o, stop_in d.ends a - o)
      else
        let tb = d.tail_buf in
        let j = a - d.base in
        let o = start_in tb.tends j in
        (tb.tdata, o, stop_in tb.tends j - o)
    in
    let bb, ob, nb =
      if b < d.base then
        let o = start_in d.ends b in
        (d.data, o, stop_in d.ends b - o)
      else
        let tb = d.tail_buf in
        let j = b - d.base in
        let o = start_in tb.tends j in
        (tb.tdata, o, stop_in tb.tends j - o)
    in
    na = nb
    &&
    let rec go k =
      k = na
      || Char.equal (A.unsafe_get ba (oa + k)) (A.unsafe_get bb (ob + k))
         && go (k + 1)
    in
    go 0

(* The index has at least twice as many slots as codes. *)
let capacity_for n =
  let c = ref 16 in
  while !c < 2 * n do
    c := 2 * !c
  done;
  !c

(* The slot of [s] (hash [h]): where its code is, or the empty slot where it goes. *)
let probe d (slots : Engine_buffer.int32s) h s =
  let mask = A.dim slots - 1 in
  let rec go i =
    let c = A.unsafe_get slots i in
    if Int32.equal c empty_slot || equal_code d (Int32.to_int c) s then i
    else go ((i + 1) land mask)
  in
  go (h land mask)

(* Puts [code] in a free slot (it is not in the index). *)
let insert_new (slots : Engine_buffer.int32s) h code =
  let mask = A.dim slots - 1 in
  let rec go i =
    if Int32.equal (A.unsafe_get slots i) empty_slot then
      A.unsafe_set slots i (Int32.of_int code)
    else go ((i + 1) land mask)
  in
  go (h land mask)

let index d =
  match d.index with
  | Some ix -> ix
  | None ->
      let n = size d in
      let slots = Engine_buffer.create Engine_buffer.int32 (capacity_for n) in
      let dup =
        Engine_kernels.Active.dict_build_index ~data:d.data ~ends:d.ends
          ~n:d.base ~slots
      in
      if dup >= 0 then
        invalid_arg
          (Printf.sprintf "Dict: string %S appears twice in the dictionary"
             (get d dup));
      let mask = A.dim slots - 1 in
      for code = d.base to n - 1 do
        let h = hash_code d code in
        let rec go i =
          let c = A.unsafe_get slots i in
          if Int32.equal c empty_slot then
            A.unsafe_set slots i (Int32.of_int code)
          else if equal_codes d (Int32.to_int c) code then
            invalid_arg
              (Printf.sprintf "Dict: string %S appears twice in the dictionary"
                 (get d code))
          else go ((i + 1) land mask)
        in
        go (h land mask)
      done;
      let ix = { slots; count = n } in
      d.index <- Some ix;
      ix

let find_code d ix s =
  if d.offheap_tail then
    let tb = d.tail_buf in
    let r =
      Engine_kernels.Active.dict_probe_string ~base_data:d.data
        ~base_ends:d.ends ~base:d.base ~tail_data:tb.tdata ~tail_ends:tb.tends
        ~slots:ix.slots s
    in
    if r >= 0 then Some r else None
  else
    let i = probe d ix.slots (hash_string s) s in
    let c = A.unsafe_get ix.slots i in
    if Int32.equal c empty_slot then None else Some (Int32.to_int c)

let find d s = Mutex.protect d.lock (fun () -> find_code d (index d) s)

let promote_to_offheap d =
  if not d.offheap_tail then begin
    let n = d.tail_size in
    let total = ref 0 in
    for i = 0 to n - 1 do
      total := !total + String.length (Array.unsafe_get d.small_tail i)
    done;
    let ecap = max 16 (2 * n) in
    let dcap = max 256 (2 * !total) in
    let tends = Engine_buffer.create Engine_buffer.int64 ecap in
    let tdata = A.create Bigarray.char Bigarray.c_layout dcap in
    let pos = ref 0 in
    for i = 0 to n - 1 do
      let s = Array.unsafe_get d.small_tail i in
      let slen = String.length s in
      let o = !pos in
      if slen > 0 then
        Engine_kernels.Active.blit_string_to_chars s tdata ~dpos:o;
      pos := o + slen;
      A.unsafe_set tends i (Int64.of_int !pos)
    done;
    d.tail_buf <- { tdata; tends };
    d.tail_bytes <- !pos;
    d.offheap_tail <- true;
    d.small_tail <- [||]
  end

(* Above 16 MiB, grow off-heap tail buffers by 1.25x instead of 2x so Planet-scale
   dictionaries (~150M strings / ~4 GB text) avoid multi-GB doubling spikes while
   staying O(N) amortized and preserving lock-free immutable [tail_buf] reads. *)
let[@inline] grow_tail_cap ~min_cap ~threshold cur need =
  let grown = if cur < threshold then 2 * cur else cur + (cur lsr 2) in
  max need (max min_cap grown)

let ensure_tail_cap d ~need_ends ~need_data =
  let tb = d.tail_buf in
  let cur_ends = A.dim tb.tends and cur_data = A.dim tb.tdata in
  if need_ends > cur_ends || need_data > cur_data then begin
    let tends =
      if need_ends > cur_ends then begin
        let cap =
          grow_tail_cap ~min_cap:16 ~threshold:(2 lsl 20) cur_ends need_ends
        in
        let e = Engine_buffer.create Engine_buffer.int64 cap in
        if d.tail_size > 0 then
          A.blit (A.sub tb.tends 0 d.tail_size) (A.sub e 0 d.tail_size);
        e
      end
      else tb.tends
    in
    let tdata =
      if need_data > cur_data then begin
        let cap =
          grow_tail_cap ~min_cap:256 ~threshold:(16 lsl 20) cur_data need_data
        in
        let b = A.create Bigarray.char Bigarray.c_layout cap in
        if d.tail_bytes > 0 then
          A.blit (A.sub tb.tdata 0 d.tail_bytes) (A.sub b 0 d.tail_bytes);
        b
      end
      else tb.tdata
    in
    let tb' = { tdata; tends } in
    d.tail_buf <- tb';
    tb'
  end
  else tb

let append_offheap d s =
  let slen = String.length s in
  let tb =
    ensure_tail_cap d ~need_ends:(d.tail_size + 1)
      ~need_data:(d.tail_bytes + slen)
  in
  let o = d.tail_bytes in
  if slen > 0 then Engine_kernels.Active.blit_string_to_chars s tb.tdata ~dpos:o;
  let new_bytes = o + slen in
  A.unsafe_set tb.tends d.tail_size (Int64.of_int new_bytes);
  d.tail_bytes <- new_bytes;
  d.tail_size <- d.tail_size + 1

let append_tail d s =
  if (not d.offheap_tail) && (d.persistent || d.tail_size >= small_limit) then
    promote_to_offheap d;
  if d.offheap_tail then append_offheap d s
  else begin
    if d.tail_size = Array.length d.small_tail then begin
      let tail = Array.make (2 * d.tail_size) "" in
      Array.blit d.small_tail 0 tail 0 d.tail_size;
      d.small_tail <- tail
    end;
    Array.unsafe_set d.small_tail d.tail_size s;
    d.tail_size <- d.tail_size + 1
  end

let rehash_slots d ix code =
  let old_slots = ix.slots in
  let slots =
    Engine_buffer.create Engine_buffer.int32 (capacity_for (ix.count + 1))
  in
  if d.base = 0 && d.offheap_tail then begin
    let tb = d.tail_buf in
    ignore
      (Engine_kernels.Active.dict_build_index ~data:tb.tdata ~ends:tb.tends
         ~n:code ~slots
        : int)
  end
  else if d.base > 0 then begin
    ignore
      (Engine_kernels.Active.dict_build_index ~data:d.data ~ends:d.ends
         ~n:d.base ~slots
        : int);
    for c = d.base to code - 1 do
      insert_new slots (hash_code d c) c
    done
  end
  else begin
    A.fill slots empty_slot;
    for c = 0 to code - 1 do
      insert_new slots (hash_code d c) c
    done
  end;
  ix.slots <- slots;
  ignore (Engine_buffer.try_destroy old_slots : bool)

let append_offheap_chars d (src : chars) ~pos ~len =
  let tb =
    ensure_tail_cap d ~need_ends:(d.tail_size + 1)
      ~need_data:(d.tail_bytes + len)
  in
  let o = d.tail_bytes in
  if len > 0 then A.blit (A.sub src pos len) (A.sub tb.tdata o len);
  let new_bytes = o + len in
  A.unsafe_set tb.tends d.tail_size (Int64.of_int new_bytes);
  d.tail_bytes <- new_bytes;
  d.tail_size <- d.tail_size + 1

let add_chars_unlocked d ix (src : chars) ~pos ~len =
  let tb = d.tail_buf in
  let r =
    Engine_kernels.Active.dict_probe_chars ~base_data:d.data ~base_ends:d.ends
      ~base:d.base ~tail_data:tb.tdata ~tail_ends:tb.tends ~slots:ix.slots src
      ~pos ~len
  in
  if r >= 0 then r
  else begin
    let code = size d in
    if code > Int32.to_int Int32.max_int then
      failwith "Dict.add: too many strings";
    append_offheap_chars d src ~pos ~len;
    if 2 * (ix.count + 1) > A.dim ix.slots then begin
      rehash_slots d ix code;
      insert_new ix.slots (hash_chars src pos len) code
    end
    else A.unsafe_set ix.slots (-r - 1) (Int32.of_int code);
    ix.count <- ix.count + 1;
    code
  end

let add_unlocked d ix s =
  if d.offheap_tail then
    let tb = d.tail_buf in
    let r =
      Engine_kernels.Active.dict_probe_string ~base_data:d.data
        ~base_ends:d.ends ~base:d.base ~tail_data:tb.tdata ~tail_ends:tb.tends
        ~slots:ix.slots s
    in
    if r >= 0 then r
    else begin
      let code = size d in
      if code > Int32.to_int Int32.max_int then
        failwith "Dict.add: too many strings";
      append_offheap d s;
      if 2 * (ix.count + 1) > A.dim ix.slots then begin
        rehash_slots d ix code;
        insert_new ix.slots (hash_string s) code
      end
      else A.unsafe_set ix.slots (-r - 1) (Int32.of_int code);
      ix.count <- ix.count + 1;
      code
    end
  else
    let h = hash_string s in
    let slot = probe d ix.slots h s in
    let c = A.unsafe_get ix.slots slot in
    if not (Int32.equal c empty_slot) then Int32.to_int c
    else begin
      let code = size d in
      if code > Int32.to_int Int32.max_int then
        failwith "Dict.add: too many strings";
      append_tail d s;
      if 2 * (ix.count + 1) > A.dim ix.slots then begin
        rehash_slots d ix code;
        insert_new ix.slots h code
      end
      else A.unsafe_set ix.slots slot (Int32.of_int code);
      ix.count <- ix.count + 1;
      code
    end

let of_array (table : string array) =
  let n = Array.length table in
  let slots = Engine_buffer.create Engine_buffer.int32 (capacity_for n) in
  A.fill slots empty_slot;
  let codes = Array.make n 0 in
  let identity = ref true in
  if n <= small_limit then begin
    let small_tail = Array.make (max 16 n) "" in
    let ix = { slots; count = 0 } in
    let d =
      {
        id = fresh_id ();
        data = empty_chars;
        ends = Engine_buffer.create Engine_buffer.int64 0;
        base = 0;
        small_tail;
        tail_buf = empty_tail_buf ();
        tail_bytes = 0;
        tail_size = 0;
        offheap_tail = false;
        index = Some ix;
        lock = Mutex.create ();
        last_remap_id = -1;
        last_remap_len = 0;
        last_remap = [||];
        src_remap_dst = -1;
        pre_all_mapped = false;
        src_remap = empty_i32;
        hot_snap = Atomic.make None;
        hot_snap_next = 4096;
        persistent = false;
      }
    in
    let mask = A.dim slots - 1 in
    for i = 0 to n - 1 do
      let s = Array.unsafe_get table i in
      let h = hash_string s in
      let rec go slot =
        let c = A.unsafe_get slots slot in
        if Int32.equal c empty_slot then begin
          let code = d.tail_size in
          Array.unsafe_set small_tail code s;
          d.tail_size <- code + 1;
          A.unsafe_set slots slot (Int32.of_int code);
          ix.count <- ix.count + 1;
          code
        end
        else
          let ci = Int32.to_int c in
          if String.equal (Array.unsafe_get small_tail ci) s then ci
          else go ((slot + 1) land mask)
      in
      let c = go (h land mask) in
      Array.unsafe_set codes i c;
      if c <> i then identity := false
    done;
    (d, codes, !identity)
  end
  else begin
    let total_bytes = ref 0 in
    for i = 0 to n - 1 do
      total_bytes := !total_bytes + String.length (Array.unsafe_get table i)
    done;
    let tends = Engine_buffer.create Engine_buffer.int64 (max 16 n) in
    let tdata =
      A.create Bigarray.char Bigarray.c_layout (max 256 !total_bytes)
    in
    let tb = { tdata; tends } in
    let ix = { slots; count = 0 } in
    let d =
      {
        id = fresh_id ();
        data = empty_chars;
        ends = Engine_buffer.create Engine_buffer.int64 0;
        base = 0;
        small_tail = [||];
        tail_buf = tb;
        tail_bytes = 0;
        tail_size = 0;
        offheap_tail = true;
        index = Some ix;
        lock = Mutex.create ();
        last_remap_id = -1;
        last_remap_len = 0;
        last_remap = [||];
        src_remap_dst = -1;
        pre_all_mapped = false;
        src_remap = empty_i32;
        hot_snap = Atomic.make None;
        hot_snap_next = 4096;
        persistent = false;
      }
    in
    for i = 0 to n - 1 do
      let s = Array.unsafe_get table i in
      let r =
        Engine_kernels.Active.dict_probe_string ~base_data:d.data
          ~base_ends:d.ends ~base:0 ~tail_data:tb.tdata ~tail_ends:tb.tends
          ~slots s
      in
      let c =
        if r >= 0 then r
        else begin
          let code = d.tail_size in
          let o = d.tail_bytes and slen = String.length s in
          if slen > 0 then
            Engine_kernels.Active.blit_string_to_chars s tb.tdata ~dpos:o;
          let nb = o + slen in
          A.unsafe_set tb.tends code (Int64.of_int nb);
          d.tail_bytes <- nb;
          d.tail_size <- code + 1;
          A.unsafe_set slots (-r - 1) (Int32.of_int code);
          ix.count <- ix.count + 1;
          code
        end
      in
      Array.unsafe_set codes i c;
      if c <> i then identity := false
    done;
    (d, codes, !identity)
  end

let add d s = Mutex.protect d.lock @@ fun () -> add_unlocked d (index d) s

let fast_get src =
  if src.base = 0 && not src.offheap_tail then
    let st = src.small_tail in
    fun sc -> Array.unsafe_get st sc
  else fun sc -> get src sc

let make_add_src ~dst ~ix ~src =
  if dst.offheap_tail && (src.base > 0 || src.offheap_tail) then
    let sbase = src.base and sdata = src.data and sends = src.ends in
    fun sc ->
      if sc < sbase then
        let o = start_in sends sc in
        add_chars_unlocked dst ix sdata ~pos:o ~len:(stop_in sends sc - o)
      else
        let tb = src.tail_buf in
        let j = sc - sbase in
        let o = start_in tb.tends j in
        add_chars_unlocked dst ix tb.tdata ~pos:o ~len:(stop_in tb.tends j - o)
  else
    let get_src = fast_get src in
    fun sc -> add_unlocked dst ix (get_src sc)

let acquire_remap_unlocked ~dst ~src src_sz =
  if src_sz > 262_144 then Array.make src_sz (-1)
  else if dst.last_remap_id = src.id then begin
    let r = dst.last_remap in
    let valid = dst.last_remap_len in
    if src_sz <= valid then r
    else if src_sz <= Array.length r then begin
      Array.fill r valid (src_sz - valid) (-1);
      dst.last_remap_len <- src_sz;
      r
    end
    else begin
      let r' = Array.make src_sz (-1) in
      Array.blit r 0 r' 0 valid;
      dst.last_remap <- r';
      dst.last_remap_len <- src_sz;
      r'
    end
  end
  else begin
    let r = dst.last_remap in
    let r =
      if Array.length r >= src_sz then begin
        Array.fill r 0 src_sz (-1);
        r
      end
      else begin
        let r' = Array.make src_sz (-1) in
        dst.last_remap <- r';
        r'
      end
    in
    dst.last_remap_id <- src.id;
    dst.last_remap_len <- src_sz;
    r
  end

let can_defer_intern ~dst ~src =
  if src == dst then true
  else
    let sz = size src in
    sz <= 262_144 && (src.src_remap_dst = -1 || src.src_remap_dst = dst.id)

let ensure_src_remap ~dst ~src =
  let src_sz = size src in
  if src.src_remap_dst = dst.id && A.dim src.src_remap >= src_sz then
    src.src_remap
  else if src.src_remap_dst = -1 then begin
    let r = Engine_buffer.create Engine_buffer.int32 src_sz in
    A.fill r (-1l);
    src.src_remap <- r;
    src.src_remap_dst <- dst.id;
    src.pre_all_mapped <- false;
    r
  end
  else if src.src_remap_dst = dst.id then begin
    let old = src.src_remap in
    let old_n = A.dim old in
    let r = Engine_buffer.create Engine_buffer.int32 src_sz in
    if old_n > 0 then Engine_buffer.unsafe_blit_i32 old 0 r 0 old_n;
    for i = old_n to src_sz - 1 do
      A.unsafe_set r i (-1l)
    done;
    src.src_remap <- r;
    src.pre_all_mapped <- false;
    r
  end
  else
    invalid_arg
      "Dict.intern_codes: source dictionary bound to another destination"

type probe_scratch = {
  mutable uniq_ids : Engine_buffer.int32s;
  mutable probe_out : Engine_buffer.int32s;
}

let probe_scratch_dls =
  Domain.DLS.new_key (fun () ->
      {
        uniq_ids = Engine_buffer.create Engine_buffer.int32 4096;
        probe_out = Engine_buffer.create Engine_buffer.int32 4096;
      })

let maybe_publish_hot_snap d =
  if
    d.offheap_tail && d.persistent
    && d.hot_snap_next <= 16_777_216
    && size d >= d.hot_snap_next
  then
    match d.index with
    | None -> ()
    | Some ix ->
        let n_slots = A.dim ix.slots in
        let snap_slots = Engine_buffer.create Engine_buffer.int32 n_slots in
        Engine_buffer.unsafe_blit_i32 ix.slots 0 snap_slots 0 n_slots;
        let tb = d.tail_buf in
        let nb = d.tail_bytes and nt = d.tail_size in
        let snap_tdata = A.create Bigarray.char Bigarray.c_layout nb in
        if nb > 0 then A.blit (A.sub tb.tdata 0 nb) snap_tdata;
        let snap_tends = Engine_buffer.create Engine_buffer.int64 nt in
        if nt > 0 then Engine_buffer.unsafe_blit_i64 tb.tends 0 snap_tends 0 nt;
        Atomic.set d.hot_snap
          (Some
             {
               snap_base = d.base;
               snap_data = d.data;
               snap_ends = d.ends;
               snap_tdata;
               snap_tends;
               snap_slots;
             });
        d.hot_snap_next <- d.hot_snap_next * 4

let pre_intern ~dst ~src =
  if
    src != dst && src.base > 0 && src.base <= 262_144 && src.tail_size = 0
    && src.src_remap_dst = -1
  then
    match Atomic.get dst.hot_snap with
    | None -> ()
    | Some snap ->
        let src_sz = src.base in
        let remap = ensure_src_remap ~dst ~src in
        let ps = Domain.DLS.get probe_scratch_dls in
        if A.dim ps.uniq_ids < src_sz then begin
          let cap = max src_sz (2 * A.dim ps.uniq_ids) in
          ps.uniq_ids <- Engine_buffer.create Engine_buffer.int32 cap;
          ps.probe_out <- Engine_buffer.create Engine_buffer.int32 cap
        end;
        let uniq = ps.uniq_ids and out = ps.probe_out in
        for sc = 0 to src_sz - 1 do
          A.unsafe_set uniq sc (Int32.of_int sc)
        done;
        Engine_kernels.Active.dict_probe_batch ~base_data:snap.snap_data
          ~base_ends:snap.snap_ends ~base:snap.snap_base
          ~tail_data:snap.snap_tdata ~tail_ends:snap.snap_tends
          ~slots:snap.snap_slots ~src_data:src.data ~src_ends:src.ends
          ~src_ids:uniq ~len:src_sz ~out_codes:out;
        let all_mapped = ref true in
        for sc = 0 to src_sz - 1 do
          let dc = A.unsafe_get out sc in
          if Int32.compare dc 0l >= 0 then A.unsafe_set remap sc dc
          else all_mapped := false
        done;
        if !all_mapped then src.pre_all_mapped <- true

let intern_codes ~dst ~src ~(src_codes : Engine_buffer.int32s) ~pos ~len
    ?(validity : Engine_buffer.uint8s option) () =
  if len > 0 && src != dst then
    if src.src_remap_dst = dst.id && src.pre_all_mapped then ()
    else begin
      let remap = ensure_src_remap ~dst ~src in
      if src.base > 0 && src.tail_size = 0 then begin
        let ps = Domain.DLS.get probe_scratch_dls in
        let src_sz = src.base in
        if A.dim ps.uniq_ids < src_sz then begin
          let cap = max src_sz (2 * A.dim ps.uniq_ids) in
          ps.uniq_ids <- Engine_buffer.create Engine_buffer.int32 cap;
          ps.probe_out <- Engine_buffer.create Engine_buffer.int32 cap
        end;
        let uniq = ps.uniq_ids and out = ps.probe_out in
        Mutex.protect dst.lock @@ fun () ->
        let n_uniq =
          Engine_kernels.Active.dict_collect_misses ~src_codes ~valid:validity
            ~pos ~len ~remap ~out_uniq:uniq
        in
        if n_uniq > 0 then begin
          if (not dst.offheap_tail) && dst.persistent then
            promote_to_offheap dst;
          let ix = index dst in
          if dst.offheap_tail then begin
            let sdata = src.data and sends = src.ends in
            if n_uniq >= 4 then begin
              let tb = dst.tail_buf in
              let orig_slots = ix.slots in
              let orig_cap = A.dim orig_slots in
              Engine_kernels.Active.dict_probe_batch ~base_data:dst.data
                ~base_ends:dst.ends ~base:dst.base ~tail_data:tb.tdata
                ~tail_ends:tb.tends ~slots:orig_slots ~src_data:sdata
                ~src_ends:sends ~src_ids:uniq ~len:n_uniq ~out_codes:out;
              for i = 0 to n_uniq - 1 do
                let sc = Int32.to_int (A.unsafe_get uniq i) in
                let dc = Int32.to_int (A.unsafe_get out i) in
                if dc >= 0 then A.unsafe_set remap sc (Int32.of_int dc)
                else begin
                  let o = start_in sends sc in
                  let slen = stop_in sends sc - o in
                  let slot = -dc - 1 in
                  let c =
                    if
                      ix.slots == orig_slots
                      && orig_cap <= 1 lsl 31
                      && Int32.equal (A.unsafe_get orig_slots slot) empty_slot
                      && 2 * (ix.count + 1) <= orig_cap
                    then begin
                      (* Fast path: [slot] is still empty and no rehash occurred, so
                         linear probing guarantees no earlier insert in this batch
                         collided with or duplicated this string. *)
                      let code = size dst in
                      if code > Int32.to_int Int32.max_int then
                        failwith "Dict.add: too many strings";
                      append_offheap_chars dst sdata ~pos:o ~len:slen;
                      A.unsafe_set orig_slots slot (Int32.of_int code);
                      ix.count <- ix.count + 1;
                      code
                    end
                    else add_chars_unlocked dst ix sdata ~pos:o ~len:slen
                  in
                  A.unsafe_set remap sc (Int32.of_int c)
                end
              done
            end
            else
              for i = 0 to n_uniq - 1 do
                let sc = Int32.to_int (A.unsafe_get uniq i) in
                let o = start_in sends sc in
                let c =
                  add_chars_unlocked dst ix sdata ~pos:o
                    ~len:(stop_in sends sc - o)
                in
                A.unsafe_set remap sc (Int32.of_int c)
              done;
            maybe_publish_hot_snap dst
          end
          else begin
            let add_src = make_add_src ~dst ~ix ~src in
            for i = 0 to n_uniq - 1 do
              let sc = Int32.to_int (A.unsafe_get uniq i) in
              A.unsafe_set remap sc (Int32.of_int (add_src sc))
            done
          end
        end
      end
      else begin
        let first_miss =
          match validity with
          | None ->
              let rec scan k =
                if k >= len then len
                else
                  let sc = Int32.to_int (A.unsafe_get src_codes (pos + k)) in
                  if Int32.compare (A.unsafe_get remap sc) 0l >= 0 then
                    scan (k + 1)
                  else k
              in
              scan 0
          | Some v ->
              let rec scan k =
                if k >= len then len
                else if A.unsafe_get v (pos + k) = 0 then scan (k + 1)
                else
                  let sc = Int32.to_int (A.unsafe_get src_codes (pos + k)) in
                  if Int32.compare (A.unsafe_get remap sc) 0l >= 0 then
                    scan (k + 1)
                  else k
              in
              scan 0
        in
        if first_miss < len then (
          Mutex.protect dst.lock @@ fun () ->
          if (not dst.offheap_tail) && dst.persistent then
            promote_to_offheap dst;
          let ix = index dst in
          let add_src = make_add_src ~dst ~ix ~src in
          match validity with
          | None ->
              for k = first_miss to len - 1 do
                let sc = Int32.to_int (A.unsafe_get src_codes (pos + k)) in
                if Int32.compare (A.unsafe_get remap sc) 0l < 0 then
                  A.unsafe_set remap sc (Int32.of_int (add_src sc))
              done
          | Some v ->
              for k = first_miss to len - 1 do
                if A.unsafe_get v (pos + k) <> 0 then begin
                  let sc = Int32.to_int (A.unsafe_get src_codes (pos + k)) in
                  if Int32.compare (A.unsafe_get remap sc) 0l < 0 then
                    A.unsafe_set remap sc (Int32.of_int (add_src sc))
                end
              done)
      end
    end

let remap_codes ~dst ~src ~(src_codes : Engine_buffer.int32s) ~pos
    ~(dst_codes : Engine_buffer.int32s) ~dpos ~len
    ?(validity : Engine_buffer.uint8s option) () =
  if len > 0 then begin
    (* Lock-free fast path when [src] was pre-interned into [dst] via {!intern_codes}. *)
    let done_k =
      if src.src_remap_dst = dst.id then
        Engine_kernels.Active.dict_remap_codes ~src_codes ~valid:validity ~pos
          ~dst_codes ~dpos ~len ~remap:src.src_remap
      else 0
    in
    let pos = pos + done_k and dpos = dpos + done_k and len = len - done_k in
    if len > 0 then
      Mutex.protect dst.lock @@ fun () ->
      let ix = index dst in
      let src_sz = size src in
      let add_src = make_add_src ~dst ~ix ~src in
      let cached_hit = dst.last_remap_id = src.id in
      if cached_hit || (len >= 16 && src_sz <= max 256 (len * 4)) then begin
        let remap = acquire_remap_unlocked ~dst ~src src_sz in
        match validity with
        | None ->
            for k = 0 to len - 1 do
              let sc = Int32.to_int (A.unsafe_get src_codes (pos + k)) in
              let dc = Array.unsafe_get remap sc in
              let dc =
                if dc >= 0 then dc
                else begin
                  let c = add_src sc in
                  Array.unsafe_set remap sc c;
                  c
                end
              in
              A.unsafe_set dst_codes (dpos + k) (Int32.of_int dc)
            done
        | Some v ->
            for k = 0 to len - 1 do
              if A.unsafe_get v (pos + k) = 0 then
                A.unsafe_set dst_codes (dpos + k) 0l
              else begin
                let sc = Int32.to_int (A.unsafe_get src_codes (pos + k)) in
                let dc = Array.unsafe_get remap sc in
                let dc =
                  if dc >= 0 then dc
                  else begin
                    let c = add_src sc in
                    Array.unsafe_set remap sc c;
                    c
                  end
                in
                A.unsafe_set dst_codes (dpos + k) (Int32.of_int dc)
              end
            done
      end
      else
        match validity with
        | None ->
            for k = 0 to len - 1 do
              let sc = Int32.to_int (A.unsafe_get src_codes (pos + k)) in
              A.unsafe_set dst_codes (dpos + k) (Int32.of_int (add_src sc))
            done
        | Some v ->
            for k = 0 to len - 1 do
              if A.unsafe_get v (pos + k) = 0 then
                A.unsafe_set dst_codes (dpos + k) 0l
              else
                let sc = Int32.to_int (A.unsafe_get src_codes (pos + k)) in
                A.unsafe_set dst_codes (dpos + k) (Int32.of_int (add_src sc))
            done
  end

let remap_rows ~dst ~src ~(src_codes : Engine_buffer.int32s) ~(rows : int array)
    ~(dst_codes : Engine_buffer.int32s) ~dpos ~len
    ?(validity : Engine_buffer.uint8s option) () =
  if len > 0 then
    Mutex.protect dst.lock @@ fun () ->
    let ix = index dst in
    let src_sz = size src in
    let add_src = make_add_src ~dst ~ix ~src in
    if len >= 16 && src_sz <= max 256 (len * 4) then begin
      let remap = Array.make src_sz (-1) in
      match validity with
      | None ->
          for k = 0 to len - 1 do
            let r = Array.unsafe_get rows k in
            let sc = Int32.to_int (A.unsafe_get src_codes r) in
            let dc = Array.unsafe_get remap sc in
            let dc =
              if dc >= 0 then dc
              else begin
                let c = add_src sc in
                Array.unsafe_set remap sc c;
                c
              end
            in
            A.unsafe_set dst_codes (dpos + k) (Int32.of_int dc)
          done
      | Some v ->
          for k = 0 to len - 1 do
            let r = Array.unsafe_get rows k in
            if A.unsafe_get v r = 0 then A.unsafe_set dst_codes (dpos + k) 0l
            else begin
              let sc = Int32.to_int (A.unsafe_get src_codes r) in
              let dc = Array.unsafe_get remap sc in
              let dc =
                if dc >= 0 then dc
                else begin
                  let c = add_src sc in
                  Array.unsafe_set remap sc c;
                  c
                end
              in
              A.unsafe_set dst_codes (dpos + k) (Int32.of_int dc)
            end
          done
    end
    else
      match validity with
      | None ->
          for k = 0 to len - 1 do
            let sc =
              Int32.to_int (A.unsafe_get src_codes (Array.unsafe_get rows k))
            in
            A.unsafe_set dst_codes (dpos + k) (Int32.of_int (add_src sc))
          done
      | Some v ->
          for k = 0 to len - 1 do
            let r = Array.unsafe_get rows k in
            if A.unsafe_get v r = 0 then A.unsafe_set dst_codes (dpos + k) 0l
            else
              let sc = Int32.to_int (A.unsafe_get src_codes r) in
              A.unsafe_set dst_codes (dpos + k) (Int32.of_int (add_src sc))
          done

let remap_list_rows ~dst ~src ~(src_offsets : Engine_buffer.int64s)
    ~(src_codes : Engine_buffer.int32s) ~(rows : int array)
    ~(dst_codes : Engine_buffer.int32s) ~dpos ~len ~total_elems =
  if total_elems > 0 then
    Mutex.protect dst.lock @@ fun () ->
    let ix = index dst in
    let src_sz = size src in
    let add_src = make_add_src ~dst ~ix ~src in
    let pos = ref dpos in
    if total_elems >= 16 && src_sz <= max 256 (total_elems * 4) then begin
      let remap = Array.make src_sz (-1) in
      for k = 0 to len - 1 do
        let r = Array.unsafe_get rows k in
        let lo = Int64.to_int (A.unsafe_get src_offsets r) in
        let hi = Int64.to_int (A.unsafe_get src_offsets (r + 1)) in
        for e = lo to hi - 1 do
          let sc = Int32.to_int (A.unsafe_get src_codes e) in
          let dc = Array.unsafe_get remap sc in
          let dc =
            if dc >= 0 then dc
            else begin
              let c = add_src sc in
              Array.unsafe_set remap sc c;
              c
            end
          in
          A.unsafe_set dst_codes !pos (Int32.of_int dc);
          incr pos
        done
      done
    end
    else
      for k = 0 to len - 1 do
        let r = Array.unsafe_get rows k in
        let lo = Int64.to_int (A.unsafe_get src_offsets r) in
        let hi = Int64.to_int (A.unsafe_get src_offsets (r + 1)) in
        for e = lo to hi - 1 do
          let sc = Int32.to_int (A.unsafe_get src_codes e) in
          A.unsafe_set dst_codes !pos (Int32.of_int (add_src sc));
          incr pos
        done
      done

let remap_chunks ~dst ~(uniq_dicts : t array) ~(dict_idx : int array)
    ~(chunk_codes : Engine_buffer.int32s array)
    ~(validities : Engine_buffer.uint8s option array) ~no_validity ~nulls
    ~(ids : int array) ~(offsets : int array)
    ~(dst_codes : Engine_buffer.int32s) =
  let n = Array.length ids in
  if n > 0 then
    Mutex.protect dst.lock @@ fun () ->
    let ix = index dst in
    let nd = Array.length uniq_dicts in
    let remaps : int array array = Array.make nd [||] in
    let hits = Array.make nd 0 in
    let limit = max 1024 (n * 4) in
    let translate u src sc =
      let r = Array.unsafe_get remaps u in
      if Array.length r > 0 then
        let dc = Array.unsafe_get r sc in
        if dc >= 0 then dc
        else begin
          let c = add_unlocked dst ix (get src sc) in
          Array.unsafe_set r sc c;
          c
        end
      else begin
        let h = Array.unsafe_get hits u + 1 in
        Array.unsafe_set hits u h;
        let c = add_unlocked dst ix (get src sc) in
        if h = 8 then begin
          let sz = size src in
          if sz <= limit then begin
            let r = Array.make sz (-1) in
            Array.unsafe_set r sc c;
            Array.unsafe_set remaps u r
          end
        end;
        c
      end
    in
    for k = 0 to n - 1 do
      let c = Array.unsafe_get ids k in
      if nulls && c < 0 then A.unsafe_set dst_codes k 0l
      else
        let row = Array.unsafe_get offsets k in
        let is_valid =
          if no_validity then true
          else
            match Array.unsafe_get validities c with
            | None -> true
            | Some v -> A.unsafe_get v row <> 0
        in
        if not is_valid then A.unsafe_set dst_codes k 0l
        else
          let u = Array.unsafe_get dict_idx c in
          let src = Array.unsafe_get uniq_dicts u in
          let sc =
            Int32.to_int (A.unsafe_get (Array.unsafe_get chunk_codes c) row)
          in
          A.unsafe_set dst_codes k (Int32.of_int (translate u src sc))
    done

let remap_list_chunks ~dst ~(uniq_dicts : t array) ~(dict_idx : int array)
    ~(chunk_offs : Engine_buffer.int64s array)
    ~(chunk_codes : Engine_buffer.int32s array)
    ~(validities : Engine_buffer.uint8s option array) ~no_validity ~nulls
    ~(ids : int array) ~(offsets : int array)
    ~(dst_codes : Engine_buffer.int32s) ~total_elems =
  let n = Array.length ids in
  if total_elems > 0 && n > 0 then
    Mutex.protect dst.lock @@ fun () ->
    let ix = index dst in
    let nd = Array.length uniq_dicts in
    let remaps : int array array = Array.make nd [||] in
    let hits = Array.make nd 0 in
    let limit = max 1024 (total_elems * 4) in
    let pos = ref 0 in
    for k = 0 to n - 1 do
      let c = Array.unsafe_get ids k in
      if (not nulls) || c >= 0 then begin
        let row = Array.unsafe_get offsets k in
        let is_valid =
          if no_validity then true
          else
            match Array.unsafe_get validities c with
            | None -> true
            | Some v -> A.unsafe_get v row <> 0
        in
        if is_valid then begin
          let co = Array.unsafe_get chunk_offs c in
          let lo = Int64.to_int (A.unsafe_get co row) in
          let hi = Int64.to_int (A.unsafe_get co (row + 1)) in
          if hi > lo then begin
            let u = Array.unsafe_get dict_idx c in
            let src = Array.unsafe_get uniq_dicts u in
            let scs = Array.unsafe_get chunk_codes c in
            let r = Array.unsafe_get remaps u in
            if Array.length r > 0 then
              for e = lo to hi - 1 do
                let sc = Int32.to_int (A.unsafe_get scs e) in
                let dc = Array.unsafe_get r sc in
                let dc =
                  if dc >= 0 then dc
                  else begin
                    let dc = add_unlocked dst ix (get src sc) in
                    Array.unsafe_set r sc dc;
                    dc
                  end
                in
                A.unsafe_set dst_codes !pos (Int32.of_int dc);
                incr pos
              done
            else begin
              let h = Array.unsafe_get hits u + (hi - lo) in
              Array.unsafe_set hits u h;
              if h >= 8 && size src <= limit then begin
                let r = Array.make (size src) (-1) in
                Array.unsafe_set remaps u r;
                for e = lo to hi - 1 do
                  let sc = Int32.to_int (A.unsafe_get scs e) in
                  let dc = Array.unsafe_get r sc in
                  let dc =
                    if dc >= 0 then dc
                    else begin
                      let dc = add_unlocked dst ix (get src sc) in
                      Array.unsafe_set r sc dc;
                      dc
                    end
                  in
                  A.unsafe_set dst_codes !pos (Int32.of_int dc);
                  incr pos
                done
              end
              else
                for e = lo to hi - 1 do
                  let sc = Int32.to_int (A.unsafe_get scs e) in
                  A.unsafe_set dst_codes !pos
                    (Int32.of_int (add_unlocked dst ix (get src sc)));
                  incr pos
                done
            end
          end
        end
      end
    done

let compare_chars_str (data : chars) o n1 s =
  let n2 = String.length s in
  let n = min n1 n2 in
  let rec go k =
    if k = n then Int.compare n1 n2
    else
      let a = A.unsafe_get data (o + k) and b = String.unsafe_get s k in
      if Char.equal a b then go (k + 1) else Char.compare a b
  in
  go 0

let compare d1 c1 d2 c2 =
  if c1 < 0 || c1 >= size d1 || c2 < 0 || c2 >= size d2 then
    invalid_arg "Dict.compare";
  let s1 = c1 >= d1.base && not d1.offheap_tail in
  let s2 = c2 >= d2.base && not d2.offheap_tail in
  match (s1, s2) with
  | true, true ->
      String.compare
        (Array.unsafe_get d1.small_tail (c1 - d1.base))
        (Array.unsafe_get d2.small_tail (c2 - d2.base))
  | false, true ->
      let b1, o1, n1 =
        if c1 < d1.base then
          let o = start_in d1.ends c1 in
          (d1.data, o, stop_in d1.ends c1 - o)
        else
          let tb = d1.tail_buf in
          let j = c1 - d1.base in
          let o = start_in tb.tends j in
          (tb.tdata, o, stop_in tb.tends j - o)
      in
      compare_chars_str b1 o1 n1 (Array.unsafe_get d2.small_tail (c2 - d2.base))
  | true, false ->
      let b2, o2, n2 =
        if c2 < d2.base then
          let o = start_in d2.ends c2 in
          (d2.data, o, stop_in d2.ends c2 - o)
        else
          let tb = d2.tail_buf in
          let j = c2 - d2.base in
          let o = start_in tb.tends j in
          (tb.tdata, o, stop_in tb.tends j - o)
      in
      -compare_chars_str b2 o2 n2
         (Array.unsafe_get d1.small_tail (c1 - d1.base))
  | false, false ->
      let b1, o1, n1 =
        if c1 < d1.base then
          let o = start_in d1.ends c1 in
          (d1.data, o, stop_in d1.ends c1 - o)
        else
          let tb = d1.tail_buf in
          let j = c1 - d1.base in
          let o = start_in tb.tends j in
          (tb.tdata, o, stop_in tb.tends j - o)
      in
      let b2, o2, n2 =
        if c2 < d2.base then
          let o = start_in d2.ends c2 in
          (d2.data, o, stop_in d2.ends c2 - o)
        else
          let tb = d2.tail_buf in
          let j = c2 - d2.base in
          let o = start_in tb.tends j in
          (tb.tdata, o, stop_in tb.tends j - o)
      in
      Engine_kernels.Active.compare_chars b1 o1 n1 b2 o2 n2

let set_persistent d =
  Mutex.protect d.lock (fun () ->
      d.persistent <- true;
      promote_to_offheap d)

let persistent d = d.persistent

let check_sorted_i64 x0 codes d ~pos ~len ~strict =
  let r =
    if d.base = 0 && not d.offheap_tail then
      Engine_kernels.Active.check_sorted_i64_small_dict x0 codes
        ~small_tail:d.small_tail ~tail_size:d.tail_size ~pos ~len ~strict
    else
      let tb = d.tail_buf in
      Engine_kernels.Active.check_sorted_i64_offheap_dict x0 codes ~pos ~len
        ~strict ~base_data:d.data ~base_ends:d.ends ~base_n:d.base
        ~tail_data:tb.tdata ~tail_ends:tb.tends ~tail_n:d.tail_size
  in
  if r = -(len + 1) then invalid_arg "Dict.compare";
  r

let check_sorted_i32 x0 codes d ~pos ~len ~strict =
  let r =
    if d.base = 0 && not d.offheap_tail then
      Engine_kernels.Active.check_sorted_i32_small_dict x0 codes
        ~small_tail:d.small_tail ~tail_size:d.tail_size ~pos ~len ~strict
    else
      let tb = d.tail_buf in
      Engine_kernels.Active.check_sorted_i32_offheap_dict x0 codes ~pos ~len
        ~strict ~base_data:d.data ~base_ends:d.ends ~base_n:d.base
        ~tail_data:tb.tdata ~tail_ends:tb.tends ~tail_n:d.tail_size
  in
  if r = -(len + 1) then invalid_arg "Dict.compare";
  r
