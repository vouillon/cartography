module V = Map_chunk_v3

type kind = Raw | Geometry | Labels | Tail

let code = function Raw -> 0 | Geometry -> 1 | Labels -> 2 | Tail -> 3

let of_code = function
  | 0 -> Some Raw
  | 1 -> Some Geometry
  | 2 -> Some Labels
  | 3 -> Some Tail
  | _ -> None

let fail fmt = Printf.ksprintf (fun s -> raise (Container.Format_error s)) fmt
let uleb = Bp32.put_uleb_int

(* ---- Reading an unpacked chunk ---- *)

type reader = { s : string; mutable pos : int }

let left r = String.length r.s - r.pos

let byte r =
  if left r < 1 then fail "unpacked chunk: truncated";
  let c = Char.code (String.unsafe_get r.s r.pos) in
  r.pos <- r.pos + 1;
  c

(* Mostly of a byte. *)
let get r =
  let c = byte r in
  if c < 128 then c
  else begin
    let pos = ref (r.pos - 1) in
    let v = Bp32.get_uleb_int r.s ~pos in
    r.pos <- !pos;
    v
  end

(* [n] values of a byte at least each: refused before they are allocated. *)
let values r n f =
  if n < 0 || n > left r then
    fail "unpacked chunk: %d values, %d bytes" n (left r);
  Array.init n (fun _ -> f r)

let signed r = Bp32.unzigzag32 (get r)

let bytes r n =
  if n < 0 || n > left r then
    fail "unpacked chunk: %d bytes, %d left" n (left r);
  let s = String.sub r.s r.pos n in
  r.pos <- r.pos + n;
  s

let finish r =
  if left r <> 0 then fail "unpacked chunk: %d bytes too many" (left r)

(* ---- Two bits a byte ---- *)

let put_pairs b s =
  String.iter
    (fun c ->
      let c = Char.code c in
      for k = 0 to 3 do
        Buffer.add_uint8 b ((c lsr (2 * k)) land 3)
      done)
    s

let pack_pairs s =
  let pair i =
    if i >= String.length s then 0
    else
      let v = Char.code (String.unsafe_get s i) in
      if v > 3 then fail "unpacked chunk: %d in two bits" v else v
  in
  String.init
    ((String.length s + 3) / 4)
    (fun i ->
      let i = 4 * i in
      Char.unsafe_chr
        (pair i
        lor (pair (i + 1) lsl 2)
        lor (pair (i + 2) lsl 4)
        lor (pair (i + 3) lsl 6)))

(* ---- Geometry ---- *)

let layout_code = function V.Raw -> 0 | Open -> 1 | Closed -> 2

let layout_of_code = function
  | 0 -> V.Raw
  | 1 -> V.Open
  | 2 -> V.Closed
  | n -> fail "unpacked chunk: layout %d" n

let zigzags b a = Array.iter (fun v -> uleb b (Bp32.zigzag32 v)) a

let unpack_geometry s =
  let t = V.read_geometry (Container.source_of_string s) in
  if V.geometry_length (Container.source_of_string s) <> String.length s then
    fail "chunk: bytes after its geometry";
  let h = t.head in
  let b = Buffer.create (4 * String.length s) in
  Buffer.add_uint8 b (if String.length t.routes = 0 then 0 else 1);
  Buffer.add_uint8 b h.tier;
  List.iter
    (fun v -> Buffer.add_int64_le b (Int64.bits_of_float v))
    [
      h.origin_x;
      h.origin_y;
      h.box.min_x;
      h.box.min_y;
      h.box.max_x;
      h.box.max_y;
      h.quantum;
    ];
  uleb b (Array.length h.groups);
  Array.iter
    (fun (g : V.group) ->
      uleb b g.cls;
      uleb b (g.bucket lor (layout_code g.layout lsl 4));
      uleb b g.point_count;
      uleb b g.index_count;
      uleb b g.feature_count)
    h.groups;
  uleb b (Array.length t.multi_parts);
  let before = ref 0 in
  Array.iter
    (fun (f, extra) ->
      uleb b (f - !before);
      before := f;
      uleb b extra)
    t.multi_parts;
  uleb b (String.length t.coded.topology);
  uleb b (String.length t.coded.bits);
  Array.iter (uleb b) t.part_lens;
  for f = 0 to if String.length t.routes = 0 then -1 else V.features h - 1 do
    Buffer.add_uint8 b (V.route_flags t.routes f)
  done;
  zigzags b t.anchors;
  zigzags b t.deltas;
  Buffer.add_string b t.coded.topology;
  put_pairs b t.coded.bits;
  Buffer.contents b

let repack_geometry s =
  let r = { s; pos = 0 } in
  let flags = byte r in
  if flags > 1 then fail "unpacked chunk: flags %d" flags;
  let tier = byte r in
  let header = bytes r 56 in
  let f i = Int64.float_of_bits (String.get_int64_le header (8 * i)) in
  let points = ref 0 and indices = ref 0 and features = ref 0 in
  let sum total n =
    let first = !total in
    if n > max_int - first then fail "unpacked chunk: counts";
    total := first + n;
    first
  in
  let groups = get r in
  let groups =
    values r groups (fun r ->
        let cls = get r in
        let bucket = get r in
        let point_count = get r in
        let index_count = get r in
        let feature_count = get r in
        {
          V.cls;
          bucket = bucket land 15;
          layout = layout_of_code (bucket lsr 4);
          point_first = sum points point_count;
          point_count;
          index_first = sum indices index_count;
          index_count;
          feature_first = sum features feature_count;
          feature_count;
        })
  in
  let features = !features in
  let multi = get r in
  let before = ref 0 and parts = ref features in
  let multi_parts =
    values r multi (fun r ->
        let f = !before + get r in
        before := f;
        let extra = get r in
        ignore (sum parts extra : int);
        (f, extra))
  in
  let topology = get r in
  let bits = get r in
  let part_lens = values r !parts get in
  let routes = if flags = 0 then "" else pack_pairs (bytes r features) in
  let stored =
    Array.fold_left
      (fun n l ->
        ignore (sum n l : int);
        n)
      (ref 0) part_lens
  in
  if features > left r / 2 then fail "unpacked chunk: %d features" features;
  let anchors = values r (2 * features) signed in
  if !stored < features || !stored - features > left r / 2 then
    fail "unpacked chunk: %d vertices" !stored;
  let deltas = values r (2 * (!stored - features)) signed in
  let topology = bytes r topology in
  if bits > left r / 4 then fail "unpacked chunk: %d bytes of bits" bits;
  let bits = pack_pairs (bytes r (4 * bits)) in
  finish r;
  V.geometry_to_string
    {
      head =
        {
          tier;
          origin_x = f 0;
          origin_y = f 1;
          box = { min_x = f 2; min_y = f 3; max_x = f 4; max_y = f 5 };
          quantum = f 6;
          groups;
        };
      part_lens;
      routes;
      multi_parts;
      anchors;
      deltas;
      coded = { topology; bits };
      feat_info = [||];
      feat_id = [||];
    }

(* ---- Labels ---- *)

(* Reads a body up to its ids: its labels, and its points. *)
let label_head r =
  ignore (bytes r 9 : string);
  ignore (get r : int);
  ignore (get r : int);
  let n = get r in
  ignore (bytes r n : string);
  let skip () = ignore (values r n get : int array) in
  skip ();
  skip ();
  skip ();
  skip ();
  let points =
    Array.fold_left
      (fun total c ->
        if c < 1 || c > max_int - total then fail "label chunk: %d points" c
        else total + c)
      0 (values r n get)
  in
  skip ();
  for _ = 1 to n do
    while byte r >= 128 do () done
  done;
  (n, points)

let unpack_labels body =
  let r = { s = body; pos = 0 } in
  let n, points = label_head r in
  let b = Buffer.create (2 * String.length body) in
  Buffer.add_substring b body 0 r.pos;
  let stream count =
    let len = get r in
    let s = bytes r len in
    (* A bit a value at least. *)
    if count > 8 * len then fail "label chunk: %d values in %d bytes" count len;
    Array.iter (uleb b) (Rice32.decode s ~count)
  in
  stream (2 * n);
  stream (2 * (points - n));
  Buffer.add_substring b body r.pos (left r);
  Buffer.contents b

let repack_labels s =
  let r = { s; pos = 0 } in
  let n, points = label_head r in
  let b = Buffer.create (String.length s) in
  Buffer.add_substring b s 0 r.pos;
  let stream count =
    if count > left r / 2 then fail "unpacked labels: %d points" count;
    let coded = Rice32.encode (values r (2 * count) get) in
    uleb b (String.length coded);
    Buffer.add_string b coded
  in
  stream n;
  stream (points - n);
  Buffer.add_substring b s r.pos (left r);
  let body = Buffer.contents b in
  Map_labels.stored_v2 ~body ~deflated:(Zlib_deflate.raw body)

(* ---- Tails ---- *)

let unpack_tail s =
  let info, ids = V.read_tail s in
  let nf = Array.length info in
  let b = Buffer.create (nf + String.length s) in
  uleb b nf;
  Array.iter (Buffer.add_uint8 b) info;
  Buffer.add_string b ids;
  Buffer.contents b

let repack_tail s =
  let r = { s; pos = 0 } in
  let nf = get r in
  let info = values r nf byte in
  V.tail_to_string ~info ~ids:(bytes r (left r))

(* ---- *)

let deflated kind s =
  match kind with
  | Raw | Geometry | Tail -> None
  | Labels -> Some (Map_labels.deflated_v2 (Container.source_of_string s))

(* A value out of the range of a coding, whatever it is. *)
let checked f s =
  try f s with
  | Bp32.Format_error e -> fail "%s" e
  | Invalid_argument e -> fail "unpacked chunk: %s" e

let unpack kind s =
  checked
    (match kind with
    | Raw -> Fun.id
    | Geometry -> unpack_geometry
    | Labels -> unpack_labels
    | Tail -> unpack_tail)
    s

let repack kind s =
  checked
    (match kind with
    | Raw -> Fun.id
    | Geometry -> repack_geometry
    | Labels -> repack_labels
    | Tail -> repack_tail)
    s
