open Bigarray
open Unpacked

let fail fmt = Printf.ksprintf (fun s -> raise (Container.Format_error s)) fmt

(* What an int of the browser holds, there and here; and once signed. *)
let max_value = (1 lsl 30) - 1
let half = 1 lsl 29
let max_u32 = 0xFFFF_FFFFL
let max_u31 = 0x7FFF_FFFFL

let uleb b v =
  if v < 0 || v > max_value then fail "routing chunk: a value of %d" v;
  Bp32.put_uleb_int b v

let ulebs b a = Array.iter (uleb b) a

let uleb64 b v =
  if Int64.compare v 0L < 0 || Int64.compare v max_u32 > 0 then
    fail "routing chunk: a value of %Ld" v;
  Bp32.put_uleb128 b v

let ulebs64 b a = Array.iter (uleb64 b) a

let get_u32 r =
  let v = get64 r in
  if Int64.compare v 0L < 0 || Int64.compare v max_u32 > 0 then
    fail "unpacked chunk: a value of %Lu" v;
  v

let zigzag b v =
  if v >= half || v < -half then fail "routing chunk: a value of %d" v;
  Bp32.put_uleb_int b (Bp32.zigzag32 v)

let zigzag64 b v = Bp32.put_uleb128 b (Bp32.zigzag64 v)

(* ---- The sections ---- *)

let magic_of_kind =
  [| "OSMRGEOM"; "OSMRSEPP"; "OSMRSEPM"; "OSMRCELL"; "OSMRTRAN" |]

let head c n =
  let a = Container.u32s c "head" in
  if Array1.dim a <> n then fail "routing chunk: a head of %d" (Array1.dim a);
  Array.init n (fun i ->
      let v = Int32.to_int a.{i} in
      if
        v > max_value || v < -max_value
        || not (Int32.equal (Int32.of_int v) a.{i})
      then fail "routing chunk: %ld in its head" a.{i};
      v)

(* Arcs, or values of a section: far more than a chunk has (45,000 in the largest of
   Luxembourg). Blocks of zeros and the arcs implied take next to no byte, so that the
   size of a chunk bounds neither. *)
let max_count = 1 lsl 20

let bp32 c name count =
  if count < 0 || count > max_count then
    fail "routing chunk: %d values of %s" count name;
  Bp32.decode (Container.bytes c name) ~count

let bp32_u32 c name count =
  if count < 0 || count > max_count then
    fail "routing chunk: %d values of %s" count name;
  Bp32.decode_u32 (Container.bytes c name) ~count

let packed name a = (name, Container.Bytes (Bp32.encode a))
let packed_u32 name a = (name, Container.Bytes (Bp32.encode_u32 a))

let to_string ?(version = Route_pack.plain_version) kind head sections =
  let head =
    Container.U32 (Array1.of_array int32 c_layout (Array.map Int32.of_int head))
  in
  Bytes.unsafe_to_string
    (Container.to_bytes ~magic:magic_of_kind.(kind) ~version
       (("head", head) :: sections))

(* ---- 0-1-2-4 StreamVByte (routing-rs/cch/src/svb.rs) ---- *)

let svb_decode s ~count =
  let control = (count + 3) / 4 in
  if count < 0 || control > String.length s then
    fail "routing chunk: StreamVByte";
  let at = ref control in
  let byte () =
    if !at >= String.length s then fail "routing chunk: StreamVByte";
    incr at;
    Char.code s.[!at - 1]
  in
  let a =
    Array.init count (fun i ->
        match (Char.code s.[i / 4] lsr (2 * (i land 3))) land 3 with
        | 0 -> 0
        | 1 -> byte ()
        | 2 ->
            let v = byte () in
            v lor (byte () lsl 8)
        | _ ->
            let v = byte () in
            let v = v lor (byte () lsl 8) in
            let v = v lor (byte () lsl 16) in
            let high = byte () in
            if high >= 64 then fail "routing chunk: StreamVByte: a large value";
            v lor (high lsl 24))
  in
  if !at <> String.length s then fail "routing chunk: StreamVByte";
  a

let svb_encode a =
  let count = Array.length a in
  let control = Bytes.make ((count + 3) / 4) '\000' in
  let data = Buffer.create count in
  Array.iteri
    (fun i v ->
      if v < 0 || v > max_value then fail "routing chunk: a value of %d" v;
      let code =
        if v = 0 then 0 else if v < 256 then 1 else if v < 65536 then 2 else 3
      in
      Bytes.set_uint8 control (i / 4)
        (Bytes.get_uint8 control (i / 4) lor (code lsl (2 * (i land 3))));
      match code with
      | 0 -> ()
      | 1 -> Buffer.add_uint8 data v
      | 2 -> Buffer.add_uint16_le data v
      | _ -> Buffer.add_int32_le data (Int32.of_int v))
    a;
  Bytes.unsafe_to_string control ^ Buffer.contents data

(* ---- Near one of the last values ---- *)

let lasts = 8
let near () = Array.make lasts 0

let use t j v =
  Array.blit t 0 t 1 j;
  t.(0) <- v

let encode_near t v =
  let j = ref 0 in
  for i = 1 to lasts - 1 do
    if abs (v - t.(i)) < abs (v - t.(!j)) then j := i
  done;
  let d = v - t.(!j) in
  use t !j v;
  (!j, d)

let decode_near t j d =
  if j < 0 || j >= lasts then fail "unpacked chunk: near %d" j;
  let v = t.(j) + d in
  if v < 0 || v > max_value then fail "unpacked chunk: a value of %d" v;
  use t j v;
  v

let near64 () = Array.make lasts 0L

let encode_near64 t v =
  let j = ref 0 in
  let dist i = Int64.abs (Int64.sub v t.(i)) in
  for i = 1 to lasts - 1 do
    if Int64.compare (dist i) (dist !j) < 0 then j := i
  done;
  let d = Int64.sub v t.(!j) in
  use t !j v;
  (!j, d)

let decode_near64 t j d =
  if j < 0 || j >= lasts then fail "unpacked chunk: near %d" j;
  let v = Int64.add t.(j) d in
  if Int64.compare v 0L < 0 || Int64.compare v max_u32 > 0 then
    fail "unpacked chunk: a value of %Ld" v;
  use t j v;
  v

(* ---- Geometry ---- *)

let geometry_sections ne np =
  [
    ("e_len", ne);
    ("shape_counts", ne);
    ("pt_anchors", 2 * ne);
    ("pt_deltas", 2 * (np - ne));
  ]

let unpack_geometry b c =
  let h = head c 8 in
  for i = 0 to 3 do
    uleb b h.(i)
  done;
  for i = 4 to 7 do
    zigzag b h.(i)
  done;
  let mask = Container.bytes c "e_mask" in
  uleb b (String.length mask);
  Buffer.add_string b mask;
  let bytes = Container.bytes c "e_id" and pos = ref 0 and id = ref 0L in
  if h.(1) > String.length bytes then fail "routing chunk: e_id";
  let ids =
    Array.init h.(1) (fun _ ->
        id := Int64.add !id (Bp32.unzigzag64 (Bp32.get_uleb128 bytes ~pos));
        if Int64.compare !id 0L < 0 || Int64.compare !id max_u32 > 0 then
          fail "routing chunk: e_id %Ld" !id;
        !id)
  in
  let order = Array.init h.(1) Fun.id in
  Array.stable_sort (fun i j -> Int64.compare ids.(i) ids.(j)) order;
  let place = Array.make h.(1) 0 and before = ref 0L in
  Array.iteri
    (fun k i ->
      place.(i) <- k;
      uleb64 b (Int64.sub ids.(i) !before);
      before := ids.(i))
    order;
  let from = Buffer.create h.(1) and t = near () in
  Array.iter
    (fun k ->
      let j, d = encode_near t k in
      uleb b j;
      zigzag from d)
    place;
  Buffer.add_buffer b from;
  List.iter
    (fun (name, count) -> ulebs b (bp32 c name count))
    (geometry_sections h.(1) h.(2))

let repack_geometry r =
  let h = values r 4 get in
  let box = values r 4 signed in
  let mask = bytes r (get r) in
  let id = ref 0L in
  let sorted =
    values r h.(1) (fun r ->
        let d = get_u32 r in
        if Int64.compare d (Int64.sub max_u32 !id) > 0 then
          fail "unpacked chunk: edge %Ld" d;
        id := Int64.add !id d;
        !id)
  in
  let places = values r h.(1) get in
  let from = values r h.(1) signed in
  let ids = Buffer.create (2 * h.(1)) and before = ref 0L and t = near () in
  Array.iteri
    (fun i j ->
      let k = decode_near t j from.(i) in
      if k >= h.(1) then fail "unpacked chunk: edge %d of %d" k h.(1);
      zigzag64 ids (Int64.sub sorted.(k) !before);
      before := sorted.(k))
    places;
  if h.(1) > left r || h.(2) > left r then
    fail "unpacked chunk: %d edges, %d points" h.(1) h.(2);
  match
    List.map
      (fun (name, count) -> packed name (values r count get))
      (geometry_sections h.(1) h.(2))
  with
  | e_len :: rest ->
      to_string 0 (Array.append h box)
        (("e_mask", Container.Bytes mask)
        :: e_len
        :: ("e_id", Bytes (Buffer.contents ids))
        :: rest)
  | [] -> assert false

(* ---- The arcs moved by turn restrictions ---- *)

(* Of a piece or a cell of format 9 (cells.rs, Moved): their values as they are. The
   copies of a vertex are next to it, and an arc is given from the ends of its edge, so
   that what changes elsewhere moves none of them. *)
let moved = "m_dir"

let counted c name per =
  let s = Container.bytes c name in
  if String.length s < 4 then fail "routing chunk: %s" name;
  let n = Int32.to_int (String.get_int32_le s 0) in
  if n < 0 || n > max_count then fail "routing chunk: %d values of %s" n name;
  Bp32.decode (String.sub s 4 (String.length s - 4)) ~count:(per * n)

let unpack_moved b c =
  let dir = counted c moved 1 in
  let count = bp32 c "m_count" (Array.length dir) in
  let ends = counted c "m_ends" 2 in
  uleb b (Array.length dir);
  ulebs b dir;
  ulebs b count;
  uleb b (Array.length ends / 2);
  ulebs b ends

let repack_moved r =
  let counted name per a =
    let n = Bytes.create 4 in
    Bytes.set_int32_le n 0 (Int32.of_int (Array.length a / per));
    (name, Container.Bytes (Bytes.to_string n ^ Bp32.encode a))
  in
  let n = get r in
  let dir = values r n get in
  let count = values r n get in
  let arcs = get r in
  if arcs > max_count then fail "unpacked chunk: %d arcs moved" arcs;
  let ends = values r (2 * arcs) get in
  [ counted moved 1 dir; packed "m_count" count; counted "m_ends" 2 ends ]

(* ---- Pieces and cells ---- *)

(* The upper neighbours known of each vertex in turn, from those of the vertices before
   it: [implied t x], then [set t x heads], for x = 0, 1, ... Both increasing. *)
module Hierarchy = struct
  type t = {
    heads : int array array;
    below : int array;  (** The last vertex whose first head it is, or -1. *)
    next : int array;  (** The one before with the same first head. *)
  }

  let create n =
    {
      heads = Array.make n [||];
      below = Array.make n (-1);
      next = Array.make n (-1);
    }

  let rest a = Array.sub a 1 (Array.length a - 1)

  let implied t x =
    let rec all l y =
      if y < 0 then l else all (rest t.heads.(y) :: l) t.next.(y)
    in
    match all [] t.below.(x) with
    | [] -> [||]
    | [ a ] -> a
    | l ->
        let a = Array.concat l in
        Array.stable_sort Int.compare a;
        let n = ref 0 in
        Array.iter
          (fun v ->
            if !n = 0 || a.(!n - 1) <> v then begin
              a.(!n) <- v;
              incr n
            end)
          a;
        Array.sub a 0 !n

  let set t x heads =
    t.heads.(x) <- heads;
    if Array.length heads > 0 && heads.(0) < Array.length t.below then begin
      t.next.(x) <- t.below.(heads.(0));
      t.below.(heads.(0)) <- x
    end
end

(* Of the head of a piece or a cell: vertices, edges, values of its first list. *)
let shape kind h =
  if kind = 1 then (h.(2), h.(3), h.(2)) else (h.(3), h.(5), h.(4))

let head_length kind = if kind = 1 then 4 else 6
let list_name kind = if kind = 1 then "rank" else "boundary"
let weights = "e_w:"

let unpack_part kind b c =
  let h = head c (head_length kind) in
  let n, ne, listed = shape kind h in
  ulebs b h;
  let profiles =
    List.filter_map
      (fun (e : Container.entry) ->
        if String.starts_with ~prefix:weights e.name then Some e.name else None)
      (Container.entries c)
  in
  uleb b (List.length profiles);
  List.iter
    (fun name ->
      let l = String.length weights in
      uleb b (String.length name - l);
      Buffer.add_substring b name l (String.length name - l))
    profiles;
  let degree = bp32 c "up_degree" n in
  let arcs =
    Array.fold_left
      (fun total d ->
        if d > max_count - total then
          fail "routing chunk: more than %d arcs" max_count;
        total + d)
      0 degree
  in
  uleb b arcs;
  ulebs64 b (bp32_u32 c (list_name kind) listed);
  let gaps = svb_decode (Container.bytes c "up_head") ~count:arcs in
  let inner = Array.make n 0 and outer = Array.make n 0 in
  let inner_heads = Buffer.create 4096 and outer_heads = Buffer.create 4096 in
  let first = Array.make (n + 1) 0 in
  let t = Hierarchy.create n in
  for x = 0 to n - 1 do
    first.(x + 1) <- first.(x) + degree.(x);
    let before = ref x in
    let heads =
      Array.init degree.(x) (fun i ->
          before := !before + 1 + gaps.(first.(x) + i);
          !before)
    in
    let implied = Hierarchy.implied t x in
    let i = ref 0 and before = ref x and before_outer = ref 0 in
    Array.iter
      (fun v ->
        if !i < Array.length implied && implied.(!i) = v then incr i
        else if v < n then begin
          inner.(x) <- inner.(x) + 1;
          uleb inner_heads (v - !before - 1);
          before := v
        end
        else begin
          outer.(x) <- outer.(x) + 1;
          uleb outer_heads (v - n - !before_outer);
          before_outer := v - n
        end)
      heads;
    if !i <> Array.length implied then
      fail "routing chunk: an arc of the hierarchy is missing";
    Hierarchy.set t x heads
  done;
  ulebs b inner;
  ulebs b outer;
  Buffer.add_buffer b inner_heads;
  Buffer.add_buffer b outer_heads;
  let e_arc = bp32 c "e_arc" ne in
  let ends = Buffer.create ne and places = Buffer.create ne in
  let t = near () and loops = ref 0 in
  Array.iter
    (fun a ->
      if a = 0 then begin
        incr loops;
        uleb b 0
      end
      else begin
        let a = a - 1 in
        if a >= arcs then fail "routing chunk: arc %d of %d" a arcs;
        (* The last vertex whose arcs start there or before. *)
        let rec find lo hi =
          if hi - lo = 1 then lo
          else
            let m = (lo + hi) / 2 in
            if first.(m) <= a then find m hi else find lo m
        in
        let v = find 0 n in
        let j, d = encode_near t v in
        uleb b (1 + j);
        zigzag ends d;
        uleb places (a - first.(v))
      end)
    e_arc;
  Buffer.add_buffer b ends;
  Buffer.add_buffer b places;
  ulebs b (bp32 c "e_loop" !loops);
  ulebs b (bp32 c "e_flags" ne);
  List.iter (fun name -> ulebs64 b (bp32_u32 c name (2 * ne))) profiles

let repack_part ~restricted kind r =
  let h = values r (head_length kind) get in
  let n, ne, listed = shape kind h in
  let count = get r in
  let profiles =
    values r count (fun r -> weights ^ bytes r (get r)) |> Array.to_list
  in
  let arcs = get r in
  if arcs > max_count then fail "unpacked chunk: %d arcs" arcs;
  let list = values r listed get_u32 in
  let inner = values r n get in
  let outer = values r n get in
  let total a =
    Array.fold_left
      (fun total d ->
        if d > left r - total then fail "unpacked chunk: %d arcs of a vertex" d;
        total + d)
      0 a
  in
  let inner_heads = values r (total inner) get in
  let outer_heads = values r (total outer) get in
  let degree = Array.make n 0 and gaps = Array.make arcs 0 in
  let first = Array.make (n + 1) 0 in
  let t = Hierarchy.create n in
  let at_inner = ref 0 and at_outer = ref 0 in
  for x = 0 to n - 1 do
    let implied = Hierarchy.implied t x in
    let ni = inner.(x) in
    let before = ref x and before_outer = ref 0 in
    let own =
      Array.init
        (ni + outer.(x))
        (fun i ->
          if i < ni then begin
            before := !before + 1 + inner_heads.(!at_inner + i);
            if !before >= n then fail "unpacked chunk: an arc out of the chunk";
            !before
          end
          else begin
            let d = outer_heads.(!at_outer + i - ni) in
            if
              d > max_value - !before_outer || !before_outer + d > max_value - n
            then fail "unpacked chunk: a far arc";
            before_outer := !before_outer + d;
            n + !before_outer
          end)
    in
    at_inner := !at_inner + ni;
    at_outer := !at_outer + outer.(x);
    let ni = Array.length implied and no = Array.length own in
    if ni + no > arcs - first.(x) then
      fail "unpacked chunk: more than %d arcs" arcs;
    let i = ref 0 and j = ref 0 in
    let heads =
      Array.init (ni + no) (fun _ ->
          if !j >= no || (!i < ni && implied.(!i) < own.(!j)) then begin
            incr i;
            implied.(!i - 1)
          end
          else begin
            incr j;
            own.(!j - 1)
          end)
    in
    let before = ref x in
    Array.iteri
      (fun k v ->
        if v <= !before then fail "unpacked chunk: an arc twice";
        gaps.(first.(x) + k) <- v - !before - 1;
        before := v)
      heads;
    degree.(x) <- ni + no;
    first.(x + 1) <- first.(x) + ni + no;
    Hierarchy.set t x heads
  done;
  if first.(n) <> arcs then
    fail "unpacked chunk: %d arcs, not %d" first.(n) arcs;
  let edges = values r ne get in
  let straight =
    Array.fold_left (fun k e -> if e = 0 then k else k + 1) 0 edges
  in
  let ends = values r straight signed in
  let places = values r straight get in
  let t = near () and k = ref 0 in
  let e_arc =
    Array.map
      (fun e ->
        if e = 0 then 0
        else begin
          let v = decode_near t (e - 1) ends.(!k) in
          let place = places.(!k) in
          if v >= n || place >= degree.(v) then
            fail "unpacked chunk: arc %d of vertex %d" place v;
          incr k;
          first.(v) + place + 1
        end)
      edges
  in
  let e_loop = values r (ne - straight) get in
  let e_flags = values r ne get in
  let w =
    List.map (fun name -> packed_u32 name (values r (2 * ne) get_u32)) profiles
  in
  let moved = if restricted then repack_moved r else [] in
  let version =
    if restricted then Route_pack.v9_version else Route_pack.plain_version
  in
  to_string ~version kind h
    (packed_u32 (list_name kind) list
    :: packed "up_degree" degree
    :: ("up_head", Container.Bytes (svb_encode gaps))
    :: packed "e_arc" e_arc :: packed "e_loop" e_loop
    :: packed "e_flags" e_flags :: (w @ moved))

(* ---- The metrics of the pieces ---- *)

(* [how] (cells.rs, PieceMetric): 0, 2 * edge + 1, or 2 * distance + 2, the distance of
   the middle vertex to the lower end. *)
let unpack_metric b c =
  let h = head c 3 in
  let n = h.(2) in
  ulebs b h;
  let up = bp32_u32 c "w_up" n in
  ulebs64 b up;
  Array.iteri
    (fun i w -> zigzag64 b (Int64.sub w up.(i)))
    (bp32_u32 c "w_down" n);
  let how t values v =
    if Int64.equal v 0L then 0
    else if Int64.equal (Int64.logand v 1L) 1L then begin
      uleb64 values (Int64.shift_right_logical v 1);
      1
    end
    else begin
      let j, d = encode_near64 t (Int64.pred (Int64.shift_right_logical v 1)) in
      zigzag64 values d;
      2 + j
    end
  in
  let up = bp32_u32 c "how_up" n and down = bp32_u32 c "how_down" n in
  let values = Buffer.create n and t = near64 () in
  Array.iter (fun v -> uleb b (how t values v)) up;
  Buffer.add_buffer b values;
  let values = Buffer.create n and t = near64 () in
  Array.iteri
    (fun i v -> uleb b (if Int64.equal v up.(i) then 0 else 1 + how t values v))
    down;
  Buffer.add_buffer b values

let metric_ext_names =
  [
    "len_up";
    "len_down";
    "time_up";
    "time_down";
    "ext_head";
    "need_set";
    "need_deg";
    "need_items";
    "tref_arc";
    "tref_cell";
    "tref_root";
  ]

let unpack_metric_ext b c =
  let present =
    List.filter_map
      (fun name ->
        Option.map
          (fun (e : Container.entry) -> (name, e))
          (Container.find c name))
      metric_ext_names
  in
  uleb b (List.length present);
  List.iter
    (fun (name, (e : Container.entry)) ->
      uleb b (String.length name);
      Buffer.add_string b name;
      let is_u32 =
        Container.dtype_code e.dtype = Container.dtype_code Container.U32
      in
      Buffer.add_uint8 b (if is_u32 then 1 else 0);
      if is_u32 then begin
        let a = Container.u32s c name in
        let n = Array1.dim a in
        uleb b n;
        for i = 0 to n - 1 do
          uleb64 b (Int64.logand (Int64.of_int32 a.{i}) max_u32)
        done
      end
      else begin
        let s = Container.bytes c name in
        uleb b (String.length s);
        Buffer.add_string b s
      end)
    present

let repack_metric_ext r =
  let count = get r in
  if count < 0 || count > List.length metric_ext_names || count > left r then
    fail "unpacked chunk: %d metric extension sections" count;
  List.init count (fun _ ->
      let nlen = get r in
      if nlen <= 0 || nlen > 24 then
        fail "unpacked chunk: section name length %d" nlen;
      let name = bytes r nlen in
      let kind = byte r in
      if kind = 1 then begin
        let n = get r in
        let vs = values r n get_u32 in
        let a = Array1.init int32 c_layout n (fun i -> Int64.to_int32 vs.(i)) in
        (name, Container.U32 a)
      end
      else if kind = 0 then begin
        let blen = get r in
        let s = bytes r blen in
        (name, Container.Bytes s)
      end
      else fail "unpacked chunk: metric extension kind %d" kind)

let repack_metric ~extended r =
  let h = values r 3 get in
  let n = h.(2) in
  let w_up = values r n get_u32 in
  let w_down =
    Array.mapi
      (fun i d ->
        let w = Int64.add w_up.(i) d in
        if Int64.compare w 0L < 0 || Int64.compare w max_u32 > 0 then
          fail "unpacked chunk: a weight of %Ld" w;
        w)
      (values r n signed64)
  in
  (* [same]: what a code of none stands for. *)
  let hows ~first ~same =
    let codes = values r n get in
    let valued =
      Array.fold_left (fun k c -> if c > first then k + 1 else k) 0 codes
    in
    let given = values r valued get64 in
    let t = near64 () and k = ref 0 in
    Array.mapi
      (fun i c ->
        if c < first then same i
        else if c = first then 0L
        else begin
          let v = given.(!k) in
          incr k;
          if c = first + 1 then begin
            if Int64.compare v 0L < 0 || Int64.compare v max_u31 > 0 then
              fail "unpacked chunk: a value of %Lu" v;
            Int64.add (Int64.shift_left v 1) 1L
          end
          else begin
            let u = decode_near64 t (c - first - 2) (Bp32.unzigzag64 v) in
            if Int64.compare u (Int64.pred max_u31) > 0 then
              fail "unpacked chunk: a value of %Ld" u;
            Int64.add (Int64.shift_left u 1) 2L
          end
        end)
      codes
  in
  let how_up = hows ~first:0 ~same:(fun _ -> 0L) in
  let how_down = hows ~first:1 ~same:(fun i -> how_up.(i)) in
  let ext = if extended then repack_metric_ext r else [] in
  let version =
    if extended then Route_pack.cells_version else Route_pack.plain_version
  in
  to_string ~version 2 h
    ([
       packed_u32 "w_up" w_up;
       packed_u32 "w_down" w_down;
       packed_u32 "how_up" how_up;
       packed_u32 "how_down" how_down;
     ]
    @ ext)

(* ---- Pre-unpacked transit DAG (`OSMRTRAN`, format 10) ---- *)

let unpack_transit b c =
  let h = head c 4 in
  let nl = h.(2) and nn = h.(3) in
  ulebs b h;
  ulebs64 b (bp32_u32 c "leaf_edge" nl);
  ulebs64 b (bp32_u32 c "leaf_w" nl);
  ulebs64 b (bp32_u32 c "leaf_head" nl);
  ulebs64 b (bp32_u32 c "node_left" nn);
  ulebs64 b (bp32_u32 c "node_right" nn);
  match Container.find c "leaf_time" with
  | None -> Buffer.add_uint8 b 0
  | Some _ ->
      Buffer.add_uint8 b 1;
      ulebs64 b (bp32_u32 c "leaf_time" nl)

let repack_transit r =
  let h = values r 4 get in
  let nl = h.(2) and nn = h.(3) in
  if
    nl < 0 || nn < 0 || nl > max_count || nn > max_count
    || nl > left r
    || nn > left r
  then fail "unpacked chunk: transit counts %d/%d" nl nn;
  let leaf_edge = values r nl get_u32 in
  let leaf_w = values r nl get_u32 in
  let leaf_head = values r nl get_u32 in
  let node_left = values r nn get_u32 in
  let node_right = values r nn get_u32 in
  let has_time = byte r in
  let time_sec =
    if has_time = 0 then []
    else if has_time = 1 then [ packed_u32 "leaf_time" (values r nl get_u32) ]
    else fail "unpacked chunk: transit leaf_time flag %d" has_time
  in
  to_string ~version:Route_pack.cells_version 4 h
    ([
       packed_u32 "leaf_edge" leaf_edge;
       packed_u32 "leaf_w" leaf_w;
       packed_u32 "leaf_head" leaf_head;
       packed_u32 "node_left" node_left;
       packed_u32 "node_right" node_right;
     ]
    @ time_sec)

(* ---- *)

(* Added to the kind of a piece or a cell that has arcs moved (or a metric with
   format 10 extensions); the unpacked form of the others is that of format 7. *)
let with_moved = 4
let kind_transit_tag = 8

let unpack s =
  let kind =
    match
      Array.find_index
        (fun magic -> String.starts_with ~prefix:magic s)
        magic_of_kind
    with
    | Some k -> k
    | None -> fail "not a routing chunk"
  in
  let c =
    Route_pack.read_cells_container ~magic:magic_of_kind.(kind)
      (Container.source_of_string s)
  in
  let b = Buffer.create (2 * String.length s) in
  (match kind with
  | 0 ->
      Buffer.add_uint8 b 0;
      unpack_geometry b c
  | 2 ->
      let extended =
        Int32.to_int (String.get_int32_le s 8) = Route_pack.cells_version
        || List.exists
             (fun name -> Option.is_some (Container.find c name))
             metric_ext_names
      in
      Buffer.add_uint8 b (if extended then kind + with_moved else kind);
      unpack_metric b c;
      if extended then unpack_metric_ext b c
  | 4 ->
      Buffer.add_uint8 b kind_transit_tag;
      unpack_transit b c
  | _ ->
      let restricted = Option.is_some (Container.find c moved) in
      Buffer.add_uint8 b (if restricted then kind + with_moved else kind);
      unpack_part kind b c;
      if restricted then unpack_moved b c);
  Buffer.contents b

let repack s =
  let r = reader s in
  let s =
    match byte r with
    | 0 -> repack_geometry r
    | 2 -> repack_metric ~extended:false r
    | 6 -> repack_metric ~extended:true r
    | 8 -> repack_transit r
    | (1 | 3) as kind -> repack_part ~restricted:false kind r
    | (5 | 7) as kind -> repack_part ~restricted:true (kind - with_moved) r
    | k -> fail "unpacked chunk: a routing chunk of kind %d" k
  in
  finish r;
  s
