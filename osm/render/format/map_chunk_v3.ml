type layout = Raw | Open | Closed

type group = {
  cls : int;
  bucket : int;
  layout : layout;
  point_first : int;
  point_count : int;
  index_first : int;
  index_count : int;
  feature_first : int;
  feature_count : int;
}

type coded = { topology : string; bits : string }

type head = {
  tier : int;
  origin_x : float;
  origin_y : float;
  box : Map_chunk.box;
  quantum : float;
  groups : group array;
}

type t = {
  head : head;
  part_lens : int array;
  routes : string;
  multi_parts : (int * int) array;
  anchors : int array;
  deltas : int array;
  coded : coded;
  feat_info : int array;
  feat_id : int64 array;
}

let magic = "OSMCHUNK"
let version = 5
let format = 3
let fail fmt = Printf.ksprintf (fun s -> raise (Container.Format_error s)) fmt
let layout_code = function Raw -> 0 | Open -> 1 | Closed -> 2

let layout_of_code = function
  | 0 -> Raw
  | 1 -> Open
  | 2 -> Closed
  | n -> fail "group: invalid layout %d" n

(* Unpacked points per part of [l] stored vertices. *)
let layout_extra = function Raw -> 0 | Open -> 1 | Closed -> 2
let min_part = function Raw | Closed -> 3 | Open -> 2
let features h = Array.fold_left (fun n g -> n + g.feature_count) 0 h.groups
let points h = Array.fold_left (fun n g -> n + g.point_count) 0 h.groups
let index_count h = Array.fold_left (fun n g -> n + g.index_count) 0 h.groups

(* ---- The layout (§4.1) ----

   Geometry prefix: magic (8), version (u32), the chunk header (8 f64), the groups
   (uleb128 count, then per group: cls uleb128, bucket lor (layout lsl 4) in a byte,
   point_count, index_count, feature_count uleb128), the byte lengths of the six
   sections (uleb128, in order), the six sections. Version 5 adds a seventh section with two route bits per feature (low bits first). Tail: the length of feat_info_rle
   (uleb128), feat_info_rle, feat_id_delta (to the chunk's end). *)

let header_len = 76

let prefix_sections =
  [|
    "part_lens";
    "multi_parts";
    "pt_anchors_rice";
    "pt_deltas_rice";
    "tri_topology";
    "tri_bits";
  |]

(* Groups: at most 256 classes times 16 buckets, strictly increasing (§4.7.3); each at
   least 5 bytes. *)
let max_groups = 4096
let min_group_bytes = 5

(* Counts and lengths: below 2^31 (as the Rust decoder's i32 and u32). *)
let max_count = if Sys.int_size > 31 then (1 lsl 31) - 1 else max_int

(* ---- Checks ---- *)

let check_header h =
  let finite = Float.is_finite in
  if
    not
      (finite h.origin_x && finite h.origin_y && finite h.quantum
     && h.quantum >. 0.)
  then fail "chunk: non-finite origin or quantum";
  let b = h.box in
  if not (finite b.min_x && finite b.min_y && finite b.max_x && finite b.max_y)
  then fail "chunk: non-finite box";
  if h.tier < 0 || h.tier > 255 then fail "chunk: tier %d" h.tier

(* §4.7.3: sorted by (cls, bucket), non-negative, contiguous, index counts of whole
   triangles. *)
let check_groups groups =
  if Array.length groups > max_groups then
    fail "groups: %d" (Array.length groups);
  let np = ref 0 and ni = ref 0 and nf = ref 0 in
  Array.iteri
    (fun k g ->
      if k > 0 then begin
        let p = groups.(k - 1) in
        if p.cls > g.cls || (p.cls = g.cls && p.bucket >= g.bucket) then
          fail "group %d: not sorted" k
      end;
      if
        g.cls < 0 || g.bucket < 0 || g.point_first < 0 || g.point_count < 0
        || g.index_first < 0 || g.index_count < 0 || g.feature_first < 0
        || g.feature_count < 0
      then fail "group %d: negative field" k;
      (* The v2 feat_info holds them in 8 and 4 bits (§4.6). *)
      if g.cls > 255 || g.bucket > 15 then
        fail "group %d: class %d, bucket %d" k g.cls g.bucket;
      if g.point_first <> !np || g.index_first <> !ni || g.feature_first <> !nf
      then fail "group %d: ranges are not contiguous" k;
      if g.index_count mod 3 <> 0 then
        fail "group %d: index count is not a multiple of 3" k;
      let add r n =
        if n > max_count - !r then fail "group %d: counts of 2^31 or more" k
        else r := !r + n
      in
      add np g.point_count;
      add ni g.index_count;
      add nf g.feature_count)
    groups

(* Version 4 stays byte-identical where there are no marked lines. The
   route bits refer to entire features, including all their clipped parts. *)
let route_flags routes f =
  if String.length routes = 0 then 0
  else (Char.code routes.[f / 4] lsr (2 * (f mod 4))) land 3

let check_routes head routes =
  if String.length routes <> 0 then begin
    let nf = features head in
    if String.length routes <> (nf + 3) / 4 then fail "route flags: wrong size";
    for f = nf to (4 * String.length routes) - 1 do
      if route_flags routes f <> 0 then fail "route flags: nonzero padding"
    done;
    Array.iter
      (fun g ->
        if g.layout != Open || g.index_count <> 0 then
          for f = g.feature_first to g.feature_first + g.feature_count - 1 do
            if route_flags routes f <> 0 then
              fail "route flags on non-line feature %d" f
          done)
      head.groups
  end

(* Per feature, its extra parts (§4.7.4), over [multi_parts.(0 .. mp_len - 1)]. *)
let extra_parts_len multi_parts mp_len nf =
  let a = Array.make nf 0 and previous = ref (-1) in
  for k = 0 to mp_len - 1 do
    let i, extra = Array.unsafe_get multi_parts k in
    if i <= !previous || i >= nf || extra < 1 then
      fail "invalid multi_parts entry (%d, %d)" i extra;
    a.(i) <- extra;
    previous := i
  done;
  a

let extra_parts_flat mp_feat mp_extra mp_len nf =
  let a = Array.make nf 0 and previous = ref (-1) in
  for k = 0 to mp_len - 1 do
    let i = Array.unsafe_get mp_feat k
    and extra = Array.unsafe_get mp_extra k in
    if i <= !previous || i >= nf || extra < 1 then
      fail "invalid multi_parts entry (%d, %d)" i extra;
    a.(i) <- extra;
    previous := i
  done;
  a

(* §4.7.5: the parts of every group, their lengths and the unpacked point counts. The
   number of stored vertices. *)
let check_parts_len groups extra part_lens np =
  let part = ref 0 and stored = ref 0 in
  Array.iteri
    (fun k g ->
      let unpacked = ref 0
      and min_len = min_part g.layout
      and add = layout_extra g.layout in
      for f = g.feature_first to g.feature_first + g.feature_count - 1 do
        let n = match extra with None -> 1 | Some e -> 1 + e.(f) in
        if n > np - !part then fail "group %d: parts beyond part_lens" k;
        for p = !part to !part + n - 1 do
          let l = Array.unsafe_get part_lens p in
          if l < min_len then fail "feature %d: part of %d vertices" f l;
          unpacked := !unpacked + l + add;
          stored := !stored + l
        done;
        part := !part + n
      done;
      if !unpacked <> g.point_count then
        fail "group %d: %d unpacked points, %d announced" k !unpacked
          g.point_count)
    groups;
  if !part <> np then fail "part_lens: %d parts for %d" np !part;
  !stored

(* The metadata is absent (read_geometry) or one value per feature. *)
let has_metadata t =
  Array.length t.feat_info > 0
  || Array.length t.feat_id > 0
  || features t.head = 0

let check_geometry_sub ~head ~part_lens ~part_lens_len ~multi_parts
    ~multi_parts_len ~anchors_len ~deltas_len =
  check_header head;
  check_groups head.groups;
  let nf = features head in
  if anchors_len <> 2 * nf then
    fail "anchors: %d values for %d features" anchors_len nf;
  let extra, parts =
    if multi_parts_len = 0 then (None, nf)
    else
      let e = extra_parts_len multi_parts multi_parts_len nf in
      (Some e, Array.fold_left ( + ) nf e)
  in
  if part_lens_len <> parts then
    fail "part_lens: %d values for %d parts" part_lens_len parts;
  let stored = check_parts_len head.groups extra part_lens part_lens_len in
  if deltas_len <> 2 * (stored - nf) then
    fail "deltas: %d values for %d" deltas_len (2 * (stored - nf))

let check_geometry t =
  check_geometry_sub ~head:t.head ~part_lens:t.part_lens
    ~part_lens_len:(Array.length t.part_lens) ~multi_parts:t.multi_parts
    ~multi_parts_len:(Array.length t.multi_parts)
    ~anchors_len:(Array.length t.anchors) ~deltas_len:(Array.length t.deltas);
  check_routes t.head t.routes

let check_sub ~head ~part_lens ~part_lens_len ~multi_parts ~multi_parts_len
    ~anchors_len ~deltas_len ~feat_info ~feat_id ~nf =
  check_geometry_sub ~head ~part_lens ~part_lens_len ~multi_parts
    ~multi_parts_len ~anchors_len ~deltas_len;
  let h_nf = features head in
  if nf <> h_nf || Array.length feat_info < nf || Array.length feat_id < nf then
    fail "feature metadata: %d features" h_nf;
  for i = 0 to nf - 1 do
    let v = Array.unsafe_get feat_info i in
    if v < 0 || v > 7 then fail "feature info %d outside 3 bits" i
  done

let check t =
  let nf = features t.head in
  if Array.length t.feat_info <> nf || Array.length t.feat_id <> nf then
    fail "feature metadata: %d features" nf;
  check_sub ~head:t.head ~part_lens:t.part_lens
    ~part_lens_len:(Array.length t.part_lens) ~multi_parts:t.multi_parts
    ~multi_parts_len:(Array.length t.multi_parts)
    ~anchors_len:(Array.length t.anchors) ~deltas_len:(Array.length t.deltas)
    ~feat_info:t.feat_info ~feat_id:t.feat_id ~nf;
  check_routes t.head t.routes

(* ---- Writing ---- *)

(* The geometry prefix: [sections] its first six, in order. *)
let put_prefix b ~routes ~(head : head) sections =
  let h = head in
  Buffer.add_string b magic;
  check_routes head routes;
  Buffer.add_int32_le b
    (Int32.of_int (if String.length routes = 0 then 4 else version));
  List.iter
    (fun v -> Buffer.add_int64_le b (Int64.bits_of_float v))
    [
      float h.tier;
      h.origin_x;
      h.origin_y;
      h.box.min_x;
      h.box.min_y;
      h.box.max_x;
      h.box.max_y;
      h.quantum;
    ];
  Bp32.put_uleb_int b (Array.length h.groups);
  Array.iter
    (fun g ->
      Bp32.put_uleb_int b g.cls;
      Buffer.add_uint8 b (g.bucket lor (layout_code g.layout lsl 4));
      Bp32.put_uleb_int b g.point_count;
      Bp32.put_uleb_int b g.index_count;
      Bp32.put_uleb_int b g.feature_count)
    h.groups;
  let sections =
    sections @ if String.length routes = 0 then [] else [ routes ]
  in
  List.iter (fun s -> Bp32.put_uleb_int b (String.length s)) sections;
  List.iter (Buffer.add_string b) sections

let put_tail b ~info ~ids =
  Bp32.put_uleb_int b (String.length info);
  Buffer.add_string b info;
  Buffer.add_string b ids

let to_bytes_sub ~encode_rice_zigzag ~routes ~head ~part_lens ~part_lens_len
    ~multi_parts ~multi_parts_len ~anchors ~anchors_len ~deltas ~deltas_len
    ~coded ~feat_info ~feat_id ~nf =
  check_sub ~head ~part_lens ~part_lens_len ~multi_parts ~multi_parts_len
    ~anchors_len ~deltas_len ~feat_info ~feat_id ~nf;
  let b = Buffer.create 4096 in
  put_prefix b ~routes ~head
    [
      Bp32.encode_len part_lens part_lens_len;
      Bp32.encode_multi_parts_len multi_parts multi_parts_len;
      encode_rice_zigzag anchors anchors_len;
      encode_rice_zigzag deltas deltas_len;
      coded.topology;
      coded.bits;
    ];
  put_tail b
    ~info:(Bp32.encode_rle3_len feat_info nf)
    ~ids:(Bp32.encode_deltas64_len feat_id nf);
  Buffer.to_bytes b

let to_bytes_flat ~encode_rice_zigzag ~routes ~head ~part_lens ~part_lens_len
    ~mp_feat ~mp_extra ~multi_parts_len ~anchors ~anchors_len ~deltas
    ~deltas_len ~coded ~feat_info ~feat_id ~nf =
  check_header head;
  check_groups head.groups;
  let h_nf = features head in
  if anchors_len <> 2 * h_nf then
    fail "anchors: %d values for %d features" anchors_len h_nf;
  let extra, parts =
    if multi_parts_len = 0 then (None, h_nf)
    else
      let e = extra_parts_flat mp_feat mp_extra multi_parts_len h_nf in
      (Some e, Array.fold_left ( + ) h_nf e)
  in
  if part_lens_len <> parts then
    fail "part_lens: %d values for %d parts" part_lens_len parts;
  let stored = check_parts_len head.groups extra part_lens part_lens_len in
  if deltas_len <> 2 * (stored - h_nf) then
    fail "deltas: %d values for %d" deltas_len (2 * (stored - h_nf));
  if
    nf <> h_nf
    || Array.length feat_info < nf
    || Bigarray.Array1.dim feat_id < nf
  then fail "feature metadata: %d features" h_nf;
  for i = 0 to nf - 1 do
    let v = Array.unsafe_get feat_info i in
    if v < 0 || v > 7 then fail "feature info %d outside 3 bits" i
  done;
  let b = Buffer.create 4096 in
  put_prefix b ~routes ~head
    [
      Bp32.encode_len part_lens part_lens_len;
      Bp32.encode_multi_parts_flat mp_feat mp_extra multi_parts_len;
      encode_rice_zigzag anchors anchors_len;
      encode_rice_zigzag deltas deltas_len;
      coded.topology;
      coded.bits;
    ];
  put_tail b
    ~info:(Bp32.encode_rle3_len feat_info nf)
    ~ids:(Bp32.encode_deltas64_ba feat_id nf);
  Buffer.to_bytes b

let to_bytes_with ~encode_rice_zigzag t =
  to_bytes_sub
    ~encode_rice_zigzag:(fun a _ -> encode_rice_zigzag a)
    ~routes:t.routes ~head:t.head ~part_lens:t.part_lens
    ~part_lens_len:(Array.length t.part_lens) ~multi_parts:t.multi_parts
    ~multi_parts_len:(Array.length t.multi_parts)
    ~anchors:t.anchors ~anchors_len:(Array.length t.anchors) ~deltas:t.deltas
    ~deltas_len:(Array.length t.deltas) ~coded:t.coded ~feat_info:t.feat_info
    ~feat_id:t.feat_id ~nf:(Array.length t.feat_info)

let to_bytes t = to_bytes_with ~encode_rice_zigzag:Rice32.encode_zigzag t

let geometry_to_string t =
  check_geometry t;
  let b = Buffer.create 65536 in
  put_prefix b ~routes:t.routes ~head:t.head
    [
      Bp32.encode t.part_lens;
      Bp32.encode_multi_parts t.multi_parts;
      Rice32.encode_zigzag t.anchors;
      Rice32.encode_zigzag t.deltas;
      t.coded.topology;
      t.coded.bits;
    ];
  Buffer.contents b

let tail_to_string ~info ~ids =
  let b = Buffer.create (String.length ids + 256) in
  put_tail b ~info:(Bp32.encode_rle3 info) ~ids;
  Buffer.contents b

(* ---- Reading ---- *)

let older =
  "a chunk of an older map: rebuild the map with osmq render-chunks --format-v3"

let wrap f = try f () with Bp32.Format_error m -> fail "%s" m

(* The geometry prefix at the start of [src]: its head, its sections' offsets and lengths
   (in [src]), its length. Reads only the header and the tables; checks §4.7 items 1 to
   3 and the counts' bounds. *)
type prefix = {
  head : head;
  offsets : int array;
  lengths : int array;
  length : int;
}

let get_count s ~pos what =
  match Bp32.get_uleb_int s ~pos with
  | v when v > max_count -> fail "%s: %d, 2^31 or more" what v
  | v -> v
  | exception Bp32.Format_error m -> fail "%s: %s" what m

let parse_prefix (src : Container.source) =
  if src.length < 12 then fail "truncated chunk header (%d bytes)" src.length;
  let h = src.sub_string ~pos:0 ~len:12 in
  if not (String.equal (String.sub h 0 8) magic) then
    fail "bad magic %S (expected %S)" (String.sub h 0 8) magic;
  let v = Int32.to_int (String.get_int32_le h 8) in
  if v = 2 || v = 3 then fail "chunk version %d: %s" v older;
  if v <> 4 && v <> version then
    fail "unsupported chunk version %d (expected %d)" v version;
  if src.length < header_len then
    fail "truncated chunk header (%d bytes)" src.length;
  (* The tables: at most 10 bytes for the group count, then 41 per group and 70. *)
  let window =
    src.sub_string ~pos:12 ~len:(min (src.length - 12) (header_len - 12 + 10))
  in
  let f i = Int64.float_of_bits (String.get_int64_le window (8 * i)) in
  let pos = ref 64 in
  let ng = get_count window ~pos "groups" in
  if ng > max_groups || ng > (src.length - (12 + !pos)) / min_group_bytes then
    fail "groups: %d for %d bytes" ng src.length;
  let start = 12 + !pos in
  let s =
    src.sub_string ~pos:start ~len:(min (src.length - start) ((41 * ng) + 70))
  in
  let pos = ref 0 in
  let np = ref 0 and ni = ref 0 and nf = ref 0 in
  let groups =
    Array.init ng (fun k ->
        let cls = get_count s ~pos "group class" in
        if !pos >= String.length s then fail "group %d: truncated" k;
        let lb = Char.code s.[!pos] in
        incr pos;
        if lb lsr 4 > 2 then fail "group %d: invalid layout %d" k (lb lsr 4);
        let point_count = get_count s ~pos "group points" in
        let index_count = get_count s ~pos "group indices" in
        let feature_count = get_count s ~pos "group features" in
        let g =
          {
            cls;
            bucket = lb land 15;
            layout = layout_of_code (lb lsr 4);
            point_first = !np;
            point_count;
            index_first = !ni;
            index_count;
            feature_first = !nf;
            feature_count;
          }
        in
        let add r n =
          if n > max_count - !r then fail "group %d: counts of 2^31 or more" k
          else r := !r + n
        in
        add np point_count;
        add ni index_count;
        add nf feature_count;
        g)
  in
  let tier = f 0 in
  if not (Float.is_integer tier && tier >=. 0. && tier <. 256.) then
    fail "chunk: tier %g" tier;
  let head =
    {
      tier = int_of_float tier;
      origin_x = f 1;
      origin_y = f 2;
      box = { Map_chunk.min_x = f 3; min_y = f 4; max_x = f 5; max_y = f 6 };
      quantum = f 7;
      groups;
    }
  in
  check_header head;
  check_groups groups;
  let prefix_sections =
    if v = 4 then prefix_sections
    else Array.append prefix_sections [| "routes" |]
  in
  let n = Array.length prefix_sections in
  let lengths = Array.make n 0 and offsets = Array.make n 0 in
  for i = 0 to n - 1 do
    lengths.(i) <- get_count s ~pos prefix_sections.(i)
  done;
  let at = ref (start + !pos) in
  for i = 0 to n - 1 do
    if lengths.(i) > src.length - !at then
      fail "%s: %d bytes beyond the chunk (%d)" prefix_sections.(i) lengths.(i)
        src.length;
    offsets.(i) <- !at;
    at := !at + lengths.(i)
  done;
  (* What the sections can hold (§4.7.6, 4.7.7): 2 nf anchor values and 2 (stored - nf)
     deltas of at least a unary bit each; at most 2 GPU points per stored vertex; a
     triangle is 2 bits of tri_bits, or 3 varints of tri_topology. *)
  let nf = !nf and len i = lengths.(i) in
  (* [n > k * l] without overflow (31-bit ints). *)
  let over n k l = l < max_int / k && n > k * l in
  if over nf 4 (len 2) then
    fail "%d features for %d bytes of pt_anchors_rice" nf (len 2);
  if over (!np - (2 * nf)) 8 (len 3) then
    fail "%d points for %d features and %d bytes of pt_deltas_rice" !np nf
      (len 3);
  if over (!ni - len 4) 12 (len 5) then
    fail "%d indices for %d bytes of tri_bits and %d of tri_topology" !ni
      (len 5) (len 4);
  if v = 5 && (nf = 0 || len 6 <> (nf + 3) / 4) then
    fail "route flags: wrong size";
  { head; offsets; lengths; length = !at }

let section src p i =
  src.Container.sub_string ~pos:p.offsets.(i) ~len:p.lengths.(i)

let read_head src = (parse_prefix src).head
let geometry_length src = (parse_prefix src).length

(* The tail (its own bytes): feat_info_rle and feat_id_delta. *)
let tail_sections tail =
  let pos = ref 0 in
  let n = get_count tail ~pos "feat_info_rle length" in
  if n > String.length tail - !pos then
    fail "feat_info_rle: %d bytes beyond the tail (%d)" n (String.length tail);
  ( String.sub tail !pos n,
    String.sub tail (!pos + n) (String.length tail - !pos - n),
    !pos )

(* The features are not told by the tail: counted from its ids. *)
let read_tail tail =
  let info, ids, _ = tail_sections tail in
  let id_len = String.length ids in
  if id_len > 0 && Char.code ids.[id_len - 1] >= 128 then
    fail "feat_id_delta: truncated varint";
  let nf = ref 0 in
  String.iter (fun c -> if Char.code c < 128 then incr nf) ids;
  wrap (fun () -> (Bp32.decode_rle3 info ~count:!nf, ids))

let metadata tail head =
  let nf = features head in
  let info, ids, _ = tail_sections tail in
  wrap (fun () ->
      (Bp32.decode_rle3 info ~count:nf, Bp32.decode_deltas64 ids ~count:nf))

let read_metadata (src : Container.source) head =
  metadata (src.sub_string ~pos:0 ~len:src.length) head

let geometry src p =
  let head = p.head in
  wrap (fun () ->
      let nf = features head in
      (* The anchors first (their count is bounded by the section, above). *)
      let anchors = Rice32.decode_zigzag (section src p 2) ~count:(2 * nf) in
      let multi_parts = Bp32.decode_multi_parts (section src p 1) in
      let extra, parts =
        let mp_len = Array.length multi_parts in
        if mp_len = 0 then (None, nf)
        else
          let e = extra_parts_len multi_parts mp_len nf in
          (Some e, Array.fold_left ( + ) nf e)
      in
      let part_lens = Bp32.decode (section src p 0) ~count:parts in
      let stored = check_parts_len head.groups extra part_lens parts in
      let deltas =
        Rice32.decode_zigzag (section src p 3) ~count:(2 * (stored - nf))
      in
      let routes = if Array.length p.lengths = 6 then "" else section src p 6 in
      {
        head;
        routes;
        part_lens;
        multi_parts;
        anchors;
        deltas;
        coded = { topology = section src p 4; bits = section src p 5 };
        feat_info = [||];
        feat_id = [||];
      })

let read_geometry src =
  let t = geometry src (parse_prefix src) in
  check_geometry t;
  t

let read (src : Container.source) =
  let p = parse_prefix src in
  if p.length >= src.length then
    fail "no tail after the geometry prefix (%d bytes)" p.length;
  let g = geometry src p in
  let feat_info, feat_id =
    metadata (src.sub_string ~pos:p.length ~len:(src.length - p.length)) p.head
  in
  let t = { g with feat_info; feat_id } in
  check t;
  t

let sections (src : Container.source) =
  let p = parse_prefix src in
  let tail = src.sub_string ~pos:p.length ~len:(src.length - p.length) in
  let info, ids, n = tail_sections tail in
  [
    ("header", src.sub_string ~pos:0 ~len:header_len);
    ( "groups and lengths",
      src.sub_string ~pos:header_len ~len:(p.offsets.(0) - header_len) );
  ]
  @ Array.to_list
      (Array.mapi (fun i name -> (name, section src p i)) prefix_sections)
  @ (if Array.length p.lengths = 6 then [] else [ ("routes", section src p 6) ])
  @ [
      ("tail length", String.sub tail 0 n);
      ("feat_info_rle", info);
      ("feat_id_delta", ids);
    ]

(* ---- From and to the v2 chunk ---- *)

module Ints = struct
  type t = { mutable a : int array; mutable n : int }

  let create () = { a = Array.make 1024 0; n = 0 }

  let add t x =
    if t.n = Array.length t.a then begin
      let b = Array.make (2 * t.n) 0 in
      Array.blit t.a 0 b 0 t.n;
      t.a <- b
    end;
    Array.unsafe_set t.a t.n x;
    t.n <- t.n + 1

  let contents t = Array.sub t.a 0 t.n
end

let type_code = function
  | Map_chunk.Node -> 0
  | Way -> 1
  | Relation -> 2
  | Sea -> 3

let type_of_code = function
  | 0 -> Map_chunk.Node
  | 1 -> Way
  | 2 -> Relation
  | _ -> Sea

let info_code osm_type ~piece = type_code osm_type lor if piece then 4 else 0

let info_code_v2 v =
  info_code (Map_chunk.info_osm_type v) ~piece:(Map_chunk.info_piece v)

let info_value g code =
  Map_chunk.info ~cls:g.cls ~bucket:g.bucket
    ~osm_type:(type_of_code (code land 3))
    ~piece:(code land 4 <> 0)

let of_chunk ~quantum (c : Map_chunk.t) =
  if not (Float.is_finite quantum && quantum >. 0.) then
    invalid_arg "Map_chunk_v3.of_chunk: quantum";
  let bad fmt =
    Printf.ksprintf (fun s -> invalid_arg ("Map_chunk_v3.of_chunk: " ^ s)) fmt
  in
  let np = Map_chunk.points c and nf = Bigarray.Array1.dim c.feat_point in
  let pts = c.points in
  let is_break i = Map_pack.is_break pts.{2 * i} in
  (* Global quantised coordinates of the points (breaks: 0, never read). *)
  let qx = Array.make np 0 and qy = Array.make np 0 in
  let x0 = ref max_int
  and y0 = ref max_int
  and x1 = ref min_int
  and y1 = ref min_int in
  for i = 0 to np - 1 do
    if not (is_break i) then begin
      let x =
        Float.to_int (Float.round ((pts.{2 * i} +. c.origin_x) /. quantum))
      and y =
        Float.to_int
          (Float.round ((pts.{(2 * i) + 1} +. c.origin_y) /. quantum))
      in
      qx.(i) <- x;
      qy.(i) <- y;
      if x < !x0 then x0 := x;
      if x > !x1 then x1 := x;
      if y < !y0 then y0 := y;
      if y > !y1 then y1 := y
    end
  done;
  let empty = !x0 > !x1 in
  let oxq =
    if empty then 0 else Float.to_int (Float.round (float (!x0 + !x1) /. 2.))
  and oyq =
    if empty then 0 else Float.to_int (Float.round (float (!y0 + !y1) /. 2.))
  in
  let ox = float oxq *. quantum and oy = float oyq *. quantum in
  let box =
    if empty then Map_chunk.empty_box
    else
      {
        Map_chunk.min_x = float !x0 *. quantum;
        min_y = float !y0 *. quantum;
        max_x = float !x1 *. quantum;
        max_y = float !y1 *. quantum;
      }
  in
  let part_lens = Ints.create ()
  and deltas = Ints.create ()
  and multi = Ints.create () in
  let anchors = Array.make (2 * nf) 0 in
  let feat_end f (g : Map_chunk.group) =
    if f + 1 < g.feature_first + g.feature_count then
      Int32.to_int c.feat_point.{f + 1}
    else g.point_first + g.point_count
  in
  let same i j =
    pts.{2 * i} =. pts.{2 * j} && pts.{(2 * i) + 1} =. pts.{(2 * j) + 1}
  in
  let groups =
    Array.map
      (fun (g : Map_chunk.group) ->
        let first = g.point_first and last = g.point_first + g.point_count in
        let breaks = ref false in
        for i = first to last - 1 do
          if is_break i then breaks := true
        done;
        (* Layout: no break at all, Raw; parts all rings (the first vertex repeated
           last), Closed; else Open (closing vertices kept as vertices). *)
        let layout =
          if not !breaks then Raw
          else begin
            let rings = ref true and start = ref first in
            for i = first to last - 1 do
              if is_break i then begin
                let l = i - !start in
                if l < 4 || not (same !start (i - 1)) then rings := false;
                start := i + 1
              end
            done;
            if !rings then Closed else Open
          end
        in
        let px = ref 0 and py = ref 0 and ax = ref 0 and ay = ref 0 in
        for f = g.feature_first to g.feature_first + g.feature_count - 1 do
          let a = Int32.to_int c.feat_point.{f} and e = feat_end f g in
          if a >= e then bad "feature %d has no point" f;
          let nparts = ref 0 and first_vertex = ref true in
          let emit i =
            let x = qx.(i) - oxq and y = qy.(i) - oyq in
            if !first_vertex then begin
              anchors.(2 * f) <- x - !ax;
              anchors.((2 * f) + 1) <- y - !ay;
              ax := x;
              ay := y;
              first_vertex := false
            end
            else begin
              Ints.add deltas (x - !px);
              Ints.add deltas (y - !py)
            end;
            px := x;
            py := y
          in
          let part s l =
            if l < min_part layout then
              bad "feature %d: part of %d vertices in a %s group" f l
                (match layout with
                | Raw -> "Raw"
                | Open -> "Open"
                | Closed -> "Closed");
            Ints.add part_lens l;
            for i = s to s + l - 1 do
              emit i
            done;
            incr nparts
          in
          (match layout with
          | Raw -> part a (e - a)
          | Open | Closed ->
              if not (is_break (e - 1)) then
                bad "feature %d does not end with a break" f;
              let start = ref a in
              for i = a to e - 1 do
                if is_break i then begin
                  let l = i - !start in
                  (* Closed: the repeated first vertex is not stored. *)
                  part !start
                    (match layout with Closed -> l - 1 | Raw | Open -> l);
                  start := i + 1
                end
              done);
          if !nparts > 1 then begin
            Ints.add multi f;
            Ints.add multi (!nparts - 1)
          end
        done;
        {
          cls = g.cls;
          bucket = g.bucket;
          layout;
          point_first = g.point_first;
          point_count = g.point_count;
          index_first = g.index_first;
          index_count = g.index_count;
          feature_first = g.feature_first;
          feature_count = g.feature_count;
        })
      c.groups
  in
  let multi = Ints.contents multi in
  let t =
    {
      head =
        { tier = c.tier; origin_x = ox; origin_y = oy; box; quantum; groups };
      part_lens = Ints.contents part_lens;
      routes = "";
      multi_parts =
        Array.init
          (Array.length multi / 2)
          (fun k -> (multi.(2 * k), multi.((2 * k) + 1)));
      anchors;
      deltas = Ints.contents deltas;
      coded = { topology = c.coded.topology; bits = c.coded.bits };
      feat_info = Array.init nf (fun i -> info_code_v2 c.feat_info.{i});
      feat_id = Array.init nf (fun i -> Int64.of_float c.feat_id.{i});
    }
  in
  (* The metadata is lossless only when feat_info repeats its group's class and bucket. *)
  Array.iter
    (fun (g : Map_chunk.group) ->
      for f = g.feature_first to g.feature_first + g.feature_count - 1 do
        let v = c.feat_info.{f} in
        if Map_chunk.info_cls v <> g.cls || Map_chunk.info_bucket v <> g.bucket
        then bad "feature %d: info of another group" f
      done)
    c.groups;
  t

let v2_groups (h : head) =
  Array.map
    (fun g ->
      {
        Map_chunk.cls = g.cls;
        bucket = g.bucket;
        point_first = g.point_first;
        point_count = g.point_count;
        index_first = g.index_first;
        index_count = g.index_count;
        feature_first = g.feature_first;
        feature_count = g.feature_count;
      })
    h.groups

(* Signed 32-bit wrap of the cursors, as the Rust decoder's [i32] arithmetic (identity
   with 32-bit ints; with 31-bit ones, coordinates beyond 2{^30} cannot be held). *)
let wrap32 =
  if Sys.int_size > 32 then fun x ->
    (x lsl (Sys.int_size - 32)) asr (Sys.int_size - 32)
  else fun x -> x

let to_chunk (t : t) =
  check_geometry t;
  let meta = has_metadata t in
  if meta then check t;
  let h = t.head in
  let np = points h and nf = features h in
  let q = h.quantum in
  let pts =
    Bigarray.Array1.create Bigarray.float32 Bigarray.c_layout (2 * np)
  in
  let feat_point = Bigarray.Array1.create Bigarray.int32 Bigarray.c_layout nf in
  let feat_info = Bigarray.Array1.create Bigarray.int32 Bigarray.c_layout nf in
  let feat_id = Bigarray.Array1.create Bigarray.float64 Bigarray.c_layout nf in
  let extra = extra_parts_len t.multi_parts (Array.length t.multi_parts) nf in
  let point = ref 0 and delta = ref 0 and part = ref 0 in
  let emit x y =
    Bigarray.Array1.unsafe_set pts (2 * !point) (float x *. q);
    Bigarray.Array1.unsafe_set pts ((2 * !point) + 1) (float y *. q);
    incr point
  in
  let emit_break () =
    pts.{2 * !point} <- Map_pack.break;
    pts.{(2 * !point) + 1} <- Map_pack.break;
    incr point
  in
  Array.iter
    (fun g ->
      let ax = ref 0 and ay = ref 0 in
      for f = g.feature_first to g.feature_first + g.feature_count - 1 do
        ax := wrap32 (!ax + t.anchors.(2 * f));
        ay := wrap32 (!ay + t.anchors.((2 * f) + 1));
        feat_point.{f} <- Int32.of_int !point;
        (* Without the metadata (read_geometry): the group's class and bucket, no id. *)
        feat_info.{f} <- info_value g (if meta then t.feat_info.(f) else 0);
        feat_id.{f} <-
          (if meta then Int64.to_float t.feat_id.(f) else Float.nan);
        let px = ref !ax and py = ref !ay in
        for p = 0 to extra.(f) do
          let length = t.part_lens.(!part) in
          incr part;
          let fx = ref 0 and fy = ref 0 in
          for v = 0 to length - 1 do
            if v > 0 || p > 0 then begin
              px := wrap32 (!px + t.deltas.(!delta));
              py := wrap32 (!py + t.deltas.(!delta + 1));
              delta := !delta + 2
            end;
            if v = 0 then begin
              fx := !px;
              fy := !py
            end;
            emit !px !py
          done;
          match g.layout with
          | Raw -> ()
          | Open -> emit_break ()
          | Closed ->
              emit !fx !fy;
              emit_break ()
        done
      done)
    h.groups;
  {
    Map_chunk.tier = h.tier;
    origin_x = h.origin_x;
    origin_y = h.origin_y;
    box = h.box;
    points = pts;
    groups = v2_groups h;
    coded = { Map_chunk.topology = t.coded.topology; bits = t.coded.bits };
    feat_point;
    feat_info;
    feat_id;
  }
