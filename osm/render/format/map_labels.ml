open Bigarray

type float32s = Container.float32s
type placement = Point | Line

type shield = {
  fill : Map_pack.colour;
  border : Map_pack.colour;
  border_px : float;
  pad_x : float;
  pad_y : float;
  radius_px : float;
}

type style = {
  name : string;
  placement : placement;
  size_px : float;
  bold : bool;
  italic : bool;
  colour : Map_pack.colour;
  halo : Map_pack.colour;
  halo_px : float;
  repeat_px : float;
  max_angle : float;
  padding_px : float;
  uppercase : bool;
  tracking_px : float;
  wrap_chars : int;
  offset_px : float;
  shield : shield option;
}

let has_ext s =
  s.uppercase || s.tracking_px <>. 0. || s.wrap_chars <> 0 || s.offset_px <>. 0.
  || Option.is_some s.shield

let plain_style s =
  {
    s with
    uppercase = false;
    tracking_px = 0.;
    wrap_chars = 0;
    offset_px = 0.;
    shield = None;
  }

let scale_text k s =
  {
    s with
    size_px = s.size_px *. k;
    tracking_px = s.tracking_px *. k;
    offset_px = s.offset_px *. k;
    shield =
      Option.map
        (fun b ->
          {
            b with
            pad_x = b.pad_x *. k;
            pad_y = b.pad_y *. k;
            radius_px = b.radius_px *. k;
          })
        s.shield;
  }

type label = {
  cls : int;
  priority : int;
  min_zoom : float;
  max_zoom : float;
  text : string;
  osm_type : int;
  id : float;
  piece : int;
  point_first : int;
  point_count : int;
}

type t = {
  tier : int;
  origin_x : float;
  origin_y : float;
  box : Map_chunk.box;
  labels : label array;
  points : float32s;
}

let magic = "OSMLABEL"
let version = 1
let fail fmt = Printf.ksprintf (fun s -> raise (Container.Format_error s)) fmt
let label_ints = 8
let no_zoom = 10000

let compare_label a b =
  let c = Int.compare b.priority a.priority in
  if c <> 0 then c
  else
    let c = Int.compare a.osm_type b.osm_type in
    if c <> 0 then c
    else
      let c = Float.compare a.id b.id in
      if c <> 0 then c else Int.compare a.piece b.piece

(* ---- Writing ---- *)

let zoom_code z =
  if z =. infinity then no_zoom else int_of_float (Float.round (z *. 100.))

let to_bytes_with ~blit t =
  let b = t.box in
  let header = Array1.create float64 c_layout 8 in
  Array1.unsafe_set header 0 (float t.tier);
  Array1.unsafe_set header 1 t.origin_x;
  Array1.unsafe_set header 2 t.origin_y;
  Array1.unsafe_set header 3 b.min_x;
  Array1.unsafe_set header 4 b.min_y;
  Array1.unsafe_set header 5 b.max_x;
  Array1.unsafe_set header 6 b.max_y;
  Array1.unsafe_set header 7 0.;
  let n = Array.length t.labels in
  let buf = Buffer.create 4096 in
  let ints = Array1.create int32 c_layout (label_ints * n) in
  let ids = Array1.create float64 c_layout (2 * n) in
  for i = 0 to n - 1 do
    let l = Array.unsafe_get t.labels i in
    let first = Buffer.length buf in
    Buffer.add_string buf l.text;
    let o = i * label_ints in
    Array1.unsafe_set ints o (Int32.of_int l.cls);
    Array1.unsafe_set ints (o + 1) (Int32.of_int l.priority);
    Array1.unsafe_set ints (o + 2) (Int32.of_int (zoom_code l.min_zoom));
    Array1.unsafe_set ints (o + 3) (Int32.of_int (zoom_code l.max_zoom));
    Array1.unsafe_set ints (o + 4) (Int32.of_int first);
    Array1.unsafe_set ints (o + 5) (Int32.of_int (String.length l.text));
    Array1.unsafe_set ints (o + 6) (Int32.of_int l.point_first);
    Array1.unsafe_set ints (o + 7) (Int32.of_int l.point_count);
    Array1.unsafe_set ids (2 * i) l.id;
    Array1.unsafe_set ids ((2 * i) + 1) (float ((l.piece * 4) + l.osm_type))
  done;
  Container.to_bytes_with ~blit ~magic ~version
    [
      ("chunk", Container.F64 header);
      ("labels", I32 ints);
      ("label_id", F64 ids);
      ("points", F32 t.points);
      ("text", Bytes (Buffer.contents buf));
    ]

let to_bytes t = to_bytes_with ~blit:Container.blit_payload t

(* ---- Checking ---- *)

(* A label of a class with an icon may have no text (an icon alone). *)
let icon_ok icons cls =
  match icons with
  | Some a -> cls >= 0 && cls < Array.length a && a.(cls) >= 0
  | None -> false

let check ?classes ?icons t =
  let np = Array1.dim t.points / 2 in
  if Array1.dim t.points mod 2 <> 0 then fail "label points: odd length";
  for i = 0 to Array1.dim t.points - 1 do
    if not (Float.is_finite t.points.{i}) then
      fail "label point %d: not finite" (i / 2)
  done;
  Array.iteri
    (fun i l ->
      if l.cls < 0 then fail "label %d: class %d" i l.cls;
      Option.iter
        (fun n -> if l.cls >= n then fail "label %d: class %d of %d" i l.cls n)
        classes;
      if
        l.point_count < 1 || l.point_first < 0
        || l.point_first + l.point_count > np
      then fail "label %d: points %d+%d of %d" i l.point_first l.point_count np;
      if String.equal l.text "" && not (icon_ok icons l.cls) then
        fail "label %d: empty text" i;
      if not (String.is_valid_utf_8 l.text) then
        fail "label %d: text not UTF-8" i;
      if not (l.min_zoom >=. 0. && l.min_zoom <. l.max_zoom) then
        fail "label %d: zooms %g..%g" i l.min_zoom l.max_zoom;
      if l.osm_type < 0 || l.osm_type > 2 || l.piece < 0 then
        fail "label %d: type %d, piece %d" i l.osm_type l.piece;
      if not (Float.is_integer l.id) then fail "label %d: id %g" i l.id)
    t.labels;
  let b = t.box in
  if not (List.for_all Float.is_finite [ t.origin_x; t.origin_y ]) then
    fail "label chunk: origin";
  if
    Array.length t.labels > 0
    && not (List.for_all Float.is_finite [ b.min_x; b.min_y; b.max_x; b.max_y ])
  then fail "label chunk: box"

(* ---- Reading ---- *)

let read src =
  let c = Container.read ~magic ~version src in
  let h = Container.f64s c "chunk" in
  if Array1.dim h < 7 then fail "label chunk: %d values" (Array1.dim h);
  let li = Container.i32s c "labels" and ids = Container.f64s c "label_id" in
  let text = Container.bytes c "text" in
  let n = Array1.dim li / label_ints in
  if n * label_ints <> Array1.dim li then
    fail "labels: %d values" (Array1.dim li);
  if Array1.dim ids <> 2 * n then
    fail "label_id: %d values for %d labels" (Array1.dim ids) n;
  let zoom v = if v = no_zoom then infinity else float v /. 100. in
  let labels =
    Array.init n (fun i ->
        let v j = Int32.to_int li.{(i * label_ints) + j} in
        let first = v 4 and len = v 5 in
        if first < 0 || len < 0 || first > String.length text - len then
          fail "label %d: text %d+%d" i first len;
        let code = ids.{(2 * i) + 1} in
        if not (Float.is_integer code && code >=. 0. && code <. 1e9) then
          fail "label %d: piece and type %g" i code;
        let code = int_of_float code in
        {
          cls = v 0;
          priority = v 1;
          min_zoom = zoom (v 2);
          max_zoom = zoom (v 3);
          text = String.sub text first len;
          osm_type = code land 3;
          id = ids.{2 * i};
          piece = code lsr 2;
          point_first = v 6;
          point_count = v 7;
        })
  in
  let t =
    {
      tier = int_of_float h.{0};
      origin_x = h.{1};
      origin_y = h.{2};
      box = { min_x = h.{3}; min_y = h.{4}; max_x = h.{5}; max_y = h.{6} };
      labels;
      points = Container.f32s c "points";
    }
  in
  check t;
  t

(* ---- Format 2: compact, deflated ---- *)

let version_2 = 2

(* Raw deflate makes at most 1032 bytes of a byte (a length of 258 in two bits). *)
let max_ratio = 1032

(* Grid coordinates: at most 2^28 in magnitude (26,843 km at 0.1 m; Mercator spans
   +-20,037 km), so that a coordinate plus a delta (at most 2^29) fits in the 31-bit ints
   of wasm_of_ocaml. *)
let grid_limit = 1 lsl 28
let zigzag v = if v >= 0 then 2 * v else (-2 * v) - 1
let unzigzag z = (z lsr 1) lxor -(z land 1)

let stored_version src =
  if src.Container.length < 12 then fail "label chunk: %d bytes" src.length;
  let h = src.sub_string ~pos:0 ~len:12 in
  if not (String.equal (String.sub h 0 8) magic) then
    fail "label chunk: bad magic";
  (* An unsigned u32: any version not 1 or 2 is refused, a negative one too. *)
  Int32.to_int (String.get_int32_le h 8)

let put_f64 b v = Buffer.add_int64_le b (Int64.bits_of_float v)

let body_v2_with ?icons ~encode_rice_zigzag ~tier ~quantum labels ~xs ~ys =
  let np = Array.length xs in
  let nl = Array.length labels in
  if Array.length ys <> np then invalid_arg "Map_labels.body_v2: xs and ys";
  if tier < 0 || tier > 255 || not (Float.is_finite quantum && quantum >. 0.)
  then invalid_arg "Map_labels.body_v2: tier or quantum";
  let next = ref 0 and text_bytes = ref 0 in
  for i = 0 to nl - 1 do
    let l = Array.unsafe_get labels i in
    let tl = String.length l.text in
    if tl = 0 && not (icon_ok icons l.cls) then
      invalid_arg "Map_labels.body_v2: empty text";
    if l.point_first <> !next || l.point_count < 1 then
      invalid_arg "Map_labels.body_v2: labels' points not in order";
    next := !next + l.point_count;
    text_bytes := !text_bytes + tl
  done;
  if !next <> np then invalid_arg "Map_labels.body_v2: points left over";
  let min_x = ref max_int
  and max_x = ref min_int
  and min_y = ref max_int
  and max_y = ref min_int in
  for i = 0 to np - 1 do
    let x = Array.unsafe_get xs i and y = Array.unsafe_get ys i in
    if abs x >= grid_limit || abs y >= grid_limit then
      invalid_arg "Map_labels.body_v2: coordinate beyond 2^28";
    if x < !min_x then min_x := x;
    if x > !max_x then max_x := x;
    if y < !min_y then min_y := y;
    if y > !max_y then max_y := y
  done;
  let ox = if np = 0 then 0 else (!min_x + !max_x) asr 1
  and oy = if np = 0 then 0 else (!min_y + !max_y) asr 1 in
  let b = Buffer.create (max 4096 ((nl * 20) + (np * 3) + !text_bytes)) in
  let u = Bp32.put_uleb_int b in
  Buffer.add_char b (Char.chr tier);
  put_f64 b quantum;
  u (zigzag ox);
  u (zigzag oy);
  u nl;
  for i = 0 to nl - 1 do
    Buffer.add_char b (Char.chr (Array.unsafe_get labels i).cls)
  done;
  for i = 0 to nl - 1 do
    u (Array.unsafe_get labels i).priority
  done;
  for i = 0 to nl - 1 do
    u (zoom_code (Array.unsafe_get labels i).min_zoom)
  done;
  for i = 0 to nl - 1 do
    u (zoom_code (Array.unsafe_get labels i).max_zoom)
  done;
  for i = 0 to nl - 1 do
    u (String.length (Array.unsafe_get labels i).text)
  done;
  for i = 0 to nl - 1 do
    u (Array.unsafe_get labels i).point_count
  done;
  for i = 0 to nl - 1 do
    let l = Array.unsafe_get labels i in
    u ((l.piece * 4) + l.osm_type)
  done;
  for i = 0 to nl - 1 do
    let l = Array.unsafe_get labels i in
    if not (Float.is_integer l.id && l.id >=. 0. && l.id <=. 0x1p53) then
      invalid_arg "Map_labels.body_v2: id";
    Bp32.put_uleb128 b (Int64.of_float l.id)
  done;
  (* The first point of each label from the previous label's (the first from the
     origin), its others from the point before; x and y interleaved. *)
  let anchors = Array.make (2 * nl) 0
  and deltas = Array.make (2 * (np - nl)) 0 in
  let ax = ref ox and ay = ref oy and d = ref 0 in
  for i = 0 to nl - 1 do
    let l = Array.unsafe_get labels i in
    let p = l.point_first in
    let xp = Array.unsafe_get xs p and yp = Array.unsafe_get ys p in
    Array.unsafe_set anchors (2 * i) (xp - !ax);
    Array.unsafe_set anchors ((2 * i) + 1) (yp - !ay);
    ax := xp;
    ay := yp;
    let di = ref !d in
    for k = p + 1 to p + l.point_count - 1 do
      let pos = !di in
      Array.unsafe_set deltas pos
        (Array.unsafe_get xs k - Array.unsafe_get xs (k - 1));
      Array.unsafe_set deltas (pos + 1)
        (Array.unsafe_get ys k - Array.unsafe_get ys (k - 1));
      di := pos + 2
    done;
    d := !di
  done;
  let sa = encode_rice_zigzag anchors in
  u (String.length sa);
  Buffer.add_string b sa;
  let sd = encode_rice_zigzag deltas in
  u (String.length sd);
  Buffer.add_string b sd;
  for i = 0 to nl - 1 do
    Buffer.add_string b (Array.unsafe_get labels i).text
  done;
  Buffer.contents b

let body_v2_sub ?icons ~encode_rice_zigzag ~tier ~quantum labels ~point_firsts
    ~point_counts ~nl ~xs ~ys ~np ~anchors ~deltas =
  if
    nl < 0 || np < 0
    || Array.length labels < nl
    || Array.length point_firsts < nl
    || Array.length point_counts < nl
    || Array.length xs < np
    || Array.length ys < np
    || Array.length anchors < 2 * nl
    || Array.length deltas < 2 * (np - nl)
  then invalid_arg "Map_labels.body_v2_sub: array length";
  if tier < 0 || tier > 255 || not (Float.is_finite quantum && quantum >. 0.)
  then invalid_arg "Map_labels.body_v2: tier or quantum";
  let next = ref 0 and text_bytes = ref 0 in
  for i = 0 to nl - 1 do
    let l = Array.unsafe_get labels i in
    let tl = String.length l.text in
    if tl = 0 && not (icon_ok icons l.cls) then
      invalid_arg "Map_labels.body_v2: empty text";
    let pf = Array.unsafe_get point_firsts i
    and pc = Array.unsafe_get point_counts i in
    if pf <> !next || pc < 1 then
      invalid_arg "Map_labels.body_v2: labels' points not in order";
    next := !next + pc;
    text_bytes := !text_bytes + tl
  done;
  if !next <> np then invalid_arg "Map_labels.body_v2: points left over";
  let min_x = ref max_int
  and max_x = ref min_int
  and min_y = ref max_int
  and max_y = ref min_int in
  for i = 0 to np - 1 do
    let x = Array.unsafe_get xs i and y = Array.unsafe_get ys i in
    if abs x >= grid_limit || abs y >= grid_limit then
      invalid_arg "Map_labels.body_v2: coordinate beyond 2^28";
    if x < !min_x then min_x := x;
    if x > !max_x then max_x := x;
    if y < !min_y then min_y := y;
    if y > !max_y then max_y := y
  done;
  let ox = if np = 0 then 0 else (!min_x + !max_x) asr 1
  and oy = if np = 0 then 0 else (!min_y + !max_y) asr 1 in
  let b = Buffer.create (max 4096 ((nl * 20) + (np * 3) + !text_bytes)) in
  let u = Bp32.put_uleb_int b in
  Buffer.add_char b (Char.chr tier);
  put_f64 b quantum;
  u (zigzag ox);
  u (zigzag oy);
  u nl;
  for i = 0 to nl - 1 do
    Buffer.add_char b (Char.chr (Array.unsafe_get labels i).cls)
  done;
  for i = 0 to nl - 1 do
    u (Array.unsafe_get labels i).priority
  done;
  for i = 0 to nl - 1 do
    u (zoom_code (Array.unsafe_get labels i).min_zoom)
  done;
  for i = 0 to nl - 1 do
    u (zoom_code (Array.unsafe_get labels i).max_zoom)
  done;
  for i = 0 to nl - 1 do
    u (String.length (Array.unsafe_get labels i).text)
  done;
  for i = 0 to nl - 1 do
    u (Array.unsafe_get point_counts i)
  done;
  for i = 0 to nl - 1 do
    let l = Array.unsafe_get labels i in
    u ((l.piece * 4) + l.osm_type)
  done;
  for i = 0 to nl - 1 do
    let l = Array.unsafe_get labels i in
    if not (Float.is_integer l.id && l.id >=. 0. && l.id <=. 0x1p53) then
      invalid_arg "Map_labels.body_v2: id";
    Bp32.put_uleb128 b (Int64.of_float l.id)
  done;
  let ax = ref ox and ay = ref oy and d = ref 0 in
  for i = 0 to nl - 1 do
    let p = Array.unsafe_get point_firsts i
    and pc = Array.unsafe_get point_counts i in
    let xp = Array.unsafe_get xs p and yp = Array.unsafe_get ys p in
    Array.unsafe_set anchors (2 * i) (xp - !ax);
    Array.unsafe_set anchors ((2 * i) + 1) (yp - !ay);
    ax := xp;
    ay := yp;
    let di = ref !d in
    for k = p + 1 to p + pc - 1 do
      let pos = !di in
      Array.unsafe_set deltas pos
        (Array.unsafe_get xs k - Array.unsafe_get xs (k - 1));
      Array.unsafe_set deltas (pos + 1)
        (Array.unsafe_get ys k - Array.unsafe_get ys (k - 1));
      di := pos + 2
    done;
    d := !di
  done;
  let sa = encode_rice_zigzag anchors (2 * nl) in
  u (String.length sa);
  Buffer.add_string b sa;
  let sd = encode_rice_zigzag deltas (2 * (np - nl)) in
  u (String.length sd);
  Buffer.add_string b sd;
  for i = 0 to nl - 1 do
    Buffer.add_string b (Array.unsafe_get labels i).text
  done;
  Buffer.contents b

let body_v2 ?icons ~tier ~quantum labels ~xs ~ys =
  body_v2_with ?icons ~encode_rice_zigzag:Rice32.encode_zigzag ~tier ~quantum
    labels ~xs ~ys

let stored_v2 ~body ~deflated =
  let b = Buffer.create (String.length deflated + 24) in
  Buffer.add_string b magic;
  Buffer.add_int32_le b (Int32.of_int version_2);
  Bp32.put_uleb_int b (String.length body);
  Buffer.add_string b deflated;
  Buffer.contents b

let deflated_v2 src =
  if stored_version src <> version_2 then
    fail "label chunk: version %d, not 2" (stored_version src);
  let head = src.sub_string ~pos:0 ~len:(min src.length 22) in
  let pos = ref 12 in
  let n =
    try Bp32.get_uleb_int head ~pos
    with Bp32.Format_error e -> fail "label chunk: length: %s" e
  in
  let z = src.length - !pos in
  if z < 1 then fail "label chunk: no deflate stream";
  if n > max_ratio * z then fail "label chunk: %d bytes from %d deflated" n z;
  (n, !pos)

let read_body_v2 ?icons s =
  let len = String.length s in
  let pos = ref 0 in
  try
    if len < 9 then fail "label body: %d bytes" len;
    let tier = Char.code s.[0] in
    let quantum = Int64.float_of_bits (String.get_int64_le s 1) in
    if not (Float.is_finite quantum && quantum >. 0.) then
      fail "label body: quantum %g" quantum;
    pos := 9;
    let u () = Bp32.get_uleb_int s ~pos in
    let coord () =
      let v = unzigzag (u ()) in
      if abs v >= grid_limit then fail "label body: coordinate %d beyond 2^28" v;
      v
    in
    let ox = coord () in
    let oy = coord () in
    let n = u () in
    (* A label takes at least 8 bytes: its 8 fields (its text may be empty: an icon). *)
    if n > (len - !pos) / 8 then
      fail "label body: %d labels in %d bytes" n (len - !pos);
    if n > len - !pos then fail "label body: classes";
    let cls = Array.init n (fun i -> Char.code s.[!pos + i]) in
    pos := !pos + n;
    let column () = Array.init n (fun _ -> u ()) in
    let priority = column () in
    let min_zoom = column () in
    let max_zoom = column () in
    let text_len = column () in
    let point_count = column () in
    let type_piece = column () in
    let ids =
      Array.init n (fun _ ->
          let v = Bp32.get_uleb128 s ~pos in
          if Int64.compare v 0L < 0 || Int64.compare v 0x20000000000000L > 0
          then fail "label body: id %Lu" v;
          Int64.to_float v)
    in
    (* The points: counts bounded by the bytes left (a bit per value in each Rice
       stream) before they are summed or allocated. *)
    let np = ref 0 in
    Array.iteri
      (fun i c ->
        if c < 1 || c > (8 * (len - !pos)) - !np then
          fail "label %d: %d points" i c;
        np := !np + c)
      point_count;
    let np = !np in
    let stream count =
      let l = u () in
      if l > len - !pos then fail "label body: point stream of %d bytes" l;
      if count > 8 * l then fail "label body: %d values in %d bytes" count l;
      let out = Array.make count 0 in
      Rice32.decode_into s ~pos:!pos ~len:l ~count out ~dst:0;
      pos := !pos + l;
      out
    in
    let anchors = stream (2 * n) in
    let deltas = stream (2 * (np - n)) in
    let left = len - !pos in
    let text_total =
      Array.fold_left
        (fun a l ->
          if l < 0 || l > left - a then fail "label body: texts beyond the body"
          else a + l)
        0 text_len
    in
    if text_total <> left then
      fail "label body: %d bytes of text, %d left" text_total left;
    let pts = Array1.create float32 c_layout (2 * np) in
    let origin_x = float ox *. quantum and origin_y = float oy *. quantum in
    (* The box of the points as read: rounding to f32 is monotonic, so the f32 of the
       extreme grid values (no point read back, no box per point). *)
    let min_x = ref max_int
    and min_y = ref max_int
    and max_x = ref min_int
    and max_y = ref min_int in
    let ax = ref ox
    and ay = ref oy
    and d = ref 0
    and p = ref 0
    and t = ref !pos in
    let step a z =
      let v = a + unzigzag z in
      if abs v >= grid_limit then fail "label body: coordinate %d beyond 2^28" v;
      v
    in
    let emit x y =
      pts.{2 * !p} <- float (x - ox) *. quantum;
      pts.{(2 * !p) + 1} <- float (y - oy) *. quantum;
      if x < !min_x then min_x := x;
      if x > !max_x then max_x := x;
      if y < !min_y then min_y := y;
      if y > !max_y then max_y := y;
      incr p
    in
    let labels =
      Array.init n (fun i ->
          ax := step !ax anchors.(2 * i);
          ay := step !ay anchors.((2 * i) + 1);
          let first = !p in
          emit !ax !ay;
          let x = ref !ax and y = ref !ay in
          for _ = 2 to point_count.(i) do
            x := step !x deltas.(!d);
            y := step !y deltas.(!d + 1);
            d := !d + 2;
            emit !x !y
          done;
          let text = String.sub s !t text_len.(i) in
          t := !t + text_len.(i);
          let zoom c = if c = no_zoom then infinity else float c /. 100. in
          if min_zoom.(i) >= no_zoom || max_zoom.(i) > no_zoom then
            fail "label %d: zoom codes %d, %d" i min_zoom.(i) max_zoom.(i);
          let tp = type_piece.(i) in
          if tp land 3 > 2 then fail "label %d: type %d" i (tp land 3);
          {
            cls = cls.(i);
            priority = priority.(i);
            min_zoom = zoom min_zoom.(i);
            max_zoom = zoom max_zoom.(i);
            text;
            osm_type = tp land 3;
            id = ids.(i);
            piece = tp lsr 2;
            point_first = first;
            point_count = point_count.(i);
          })
    in
    let f32 v = Int32.float_of_bits (Int32.bits_of_float v) in
    let x v = origin_x +. f32 (float (v - ox) *. quantum)
    and y v = origin_y +. f32 (float (v - oy) *. quantum) in
    let box =
      if np = 0 then Map_chunk.empty_box
      else
        {
          Map_chunk.min_x = x !min_x;
          min_y = y !min_y;
          max_x = x !max_x;
          max_y = y !max_y;
        }
    in
    let t = { tier; origin_x; origin_y; box; labels; points = pts } in
    check ?icons t;
    t
  with Bp32.Format_error e -> fail "label body: %s" e

let read_v2 ?icons ~inflate src =
  let n, pos = deflated_v2 src in
  read_body_v2 ?icons
    (inflate ~length:n (src.sub_string ~pos ~len:(src.length - pos)))

let read_any ?icons ?inflate src =
  match stored_version src with
  | 1 -> read src
  | 2 -> (
      match inflate with
      | Some inflate -> read_v2 ?icons ~inflate src
      | None -> fail "label chunk of version 2: no inflate given")
  | v -> fail "label chunk: version %d" v

(* ---- Styles ---- *)

let style_floats s =
  let c (x : Map_pack.colour) = [ x.r; x.g; x.b; x.a ] in
  Array.of_list
    ([
       s.size_px;
       (if s.bold then 1. else 0.);
       (if s.italic then 1. else 0.);
       (match s.placement with Point -> 0. | Line -> 1.);
       s.halo_px;
       s.repeat_px;
       s.max_angle;
       s.padding_px;
     ]
    @ c s.colour @ c s.halo)

let style_of_floats ~name f =
  for i = 0 to 15 do
    if not (Float.is_finite (f i)) then
      fail "label style %s: value %d not finite" name i
  done;
  if f 0 <=. 0. || f 0 >. 200. || f 4 <. 0. || f 5 <. 0. || f 7 <. 0. then
    fail "label style %s: sizes" name;
  let colour k =
    { Map_pack.r = f k; g = f (k + 1); b = f (k + 2); a = f (k + 3) }
  in
  {
    name;
    size_px = f 0;
    bold = f 1 <>. 0.;
    italic = f 2 <>. 0.;
    placement = (if f 3 =. 0. then Point else Line);
    halo_px = f 4;
    repeat_px = f 5;
    max_angle = f 6;
    padding_px = f 7;
    colour = colour 8;
    halo = colour 12;
    uppercase = false;
    tracking_px = 0.;
    wrap_chars = 0;
    offset_px = 0.;
    shield = None;
  }
