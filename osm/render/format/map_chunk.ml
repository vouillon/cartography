open Bigarray

type float32s = Container.float32s
type float64s = Container.float64s
type int32s = Container.int32s
type box = { min_x : float; min_y : float; max_x : float; max_y : float }

let empty_box = { min_x = infinity; min_y = infinity; max_x = neg_infinity; max_y = neg_infinity }

let union a b =
  {
    min_x = Float.min a.min_x b.min_x;
    min_y = Float.min a.min_y b.min_y;
    max_x = Float.max a.max_x b.max_x;
    max_y = Float.max a.max_y b.max_y;
  }

let is_empty b = b.min_x > b.max_x || b.min_y > b.max_y
let intersects a b = a.min_x <= b.max_x && b.min_x <= a.max_x && a.min_y <= b.max_y && b.min_y <= a.max_y

let contains a b =
  a.min_x <= b.min_x && b.max_x <= a.max_x && a.min_y <= b.min_y && b.max_y <= a.max_y

type group = {
  cls : int;
  bucket : int;
  point_first : int;
  point_count : int;
  index_first : int;
  index_count : int;
  ring_first : int;
  ring_count : int;
  feature_first : int;
  feature_count : int;
}

type indices = No_indices | U16 of Container.uint16s | U32 of int32s
type coded = { topology : string; bits : string }

type t = {
  tier : int;
  origin_x : float;
  origin_y : float;
  box : box;
  points : float32s;
  groups : group array;
  indices : indices;
  coded : coded option;
  ring_first : int32s;
  ring_count : int32s;
  feat_point : int32s;
  feat_info : int32s;
  feat_id : float64s;
}

let magic = "OSMCHUNK"
let version = 1
let max_u16_points = 65_535
let fail fmt = Printf.ksprintf (fun s -> raise (Container.Format_error s)) fmt
let has_rings t = Array1.dim t.ring_first > 0 || Array1.dim t.ring_count > 0
let has_indices t = t.indices <> No_indices
let has_coded t = t.coded <> None
let points t = Array1.dim t.points / 2

let index_count t =
  match t.indices with No_indices -> 0 | U16 a -> Array1.dim a | U32 a -> Array1.dim a

let triangle_count t = Array.fold_left (fun n g -> n + (g.index_count / 3)) 0 t.groups

let index_get t i =
  match t.indices with
  | No_indices -> invalid_arg "Map_chunk.index_get"
  | U16 a -> a.{i}
  | U32 a -> Container.to_u32 a.{i}

(* ---- Feature info ---- *)

type osm_type = Node | Way | Relation | Sea

let type_code = function Node -> 0 | Way -> 1 | Relation -> 2 | Sea -> 3

let info ~cls ~bucket ~osm_type ~piece =
  if cls < 0 || cls > 255 || bucket < 0 || bucket > 15 then invalid_arg "Map_chunk.info";
  Int32.of_int (cls lor (bucket lsl 8) lor (type_code osm_type lsl 12) lor (Bool.to_int piece lsl 14))

let info_cls i = Int32.to_int i land 0xff
let info_bucket i = (Int32.to_int i lsr 8) land 0xf

let info_osm_type i =
  match (Int32.to_int i lsr 12) land 3 with 0 -> Node | 1 -> Way | 2 -> Relation | _ -> Sea

let info_piece i = (Int32.to_int i lsr 14) land 1 = 1

(* ---- Writing ---- *)

let group_ints = 10
let i32_of_list l = Array1.of_array int32 c_layout (Array.of_list (List.map Int32.of_int l))

let to_bytes t =
  let b = t.box in
  let header = Array1.of_array float64 c_layout [| float t.tier; t.origin_x; t.origin_y; b.min_x; b.min_y; b.max_x; b.max_y; 0. |] in
  let groups =
    i32_of_list
      (List.concat_map
         (fun g ->
           [
             g.cls; g.bucket; g.point_first; g.point_count; g.index_first; g.index_count; g.ring_first; g.ring_count;
             g.feature_first; g.feature_count;
           ])
         (Array.to_list t.groups))
  in
  Container.to_bytes ~magic ~version
    ([ ("chunk", Container.F64 header); ("points", F32 t.points); ("groups", I32 groups) ]
    @ (match t.indices with No_indices -> [] | U16 a -> [ ("indices", Container.U16 a) ] | U32 a -> [ ("indices", U32 a) ])
    @ (match t.coded with
      | None -> []
      | Some c -> [ ("tri_topology", Container.Bytes c.topology); ("tri_bits", Bytes c.bits) ])
    @ (if has_rings t then [ ("ring_first", Container.I32 t.ring_first); ("ring_count", I32 t.ring_count) ] else [])
    @ [ ("feat_point", I32 t.feat_point); ("feat_info", I32 t.feat_info); ("feat_id", F64 t.feat_id) ])

(* ---- Checking ---- *)

let is_break x = Map_pack.is_break x

let check ?(indices = true) t =
  let np = Array1.dim t.points / 2 in
  if Array1.dim t.points mod 2 <> 0 then fail "points: odd length";
  let ni = index_count t in
  if ni mod 3 <> 0 then fail "indices: length %d not a multiple of 3" ni;
  (* The groups' index ranges are into the indices section when there is one, else into
     the buffer the coded triangles decode to (Tri_codec), else empty. *)
  let ni =
    if has_indices t then ni
    else if has_coded t then Array.fold_left (fun n g -> n + max 0 g.index_count) 0 t.groups
    else 0
  in
  (match t.indices with U16 _ when np > max_u16_points -> fail "u16 indices for %d points" np | _ -> ());
  let nr = Array1.dim t.ring_first and nf = Array1.dim t.feat_point in
  if Array1.dim t.ring_count <> nr then fail "ring_first and ring_count differ in length";
  if Array1.dim t.feat_info <> nf || Array1.dim t.feat_id <> nf then fail "feature sections differ in length";
  let p = ref 0 and i = ref 0 and r = ref 0 and f = ref 0 in
  Array.iteri
    (fun k g ->
      if k > 0 then begin
        let h = t.groups.(k - 1) in
        if compare (h.cls, h.bucket) (g.cls, g.bucket) >= 0 then fail "group %d: not sorted or not unique" k
      end;
      if g.cls < 0 || g.bucket < 0 then fail "group %d: class %d bucket %d" k g.cls g.bucket;
      if g.point_first <> !p || g.index_first <> !i || g.ring_first <> !r || g.feature_first <> !f then
        fail "group %d: ranges not contiguous" k;
      if g.point_count < 0 || g.index_count < 0 || g.ring_count < 0 || g.feature_count < 0 then fail "group %d: negative count" k;
      p := !p + g.point_count;
      i := !i + g.index_count;
      r := !r + g.ring_count;
      f := !f + g.feature_count;
      if !p > np || !i > ni || !r > nr || !f > nf then fail "group %d: range out of its section" k;
      if g.index_count mod 3 <> 0 then fail "group %d: %d indices" k g.index_count;
      for j = g.ring_first to g.ring_first + g.ring_count - 1 do
        let a = Int32.to_int t.ring_first.{j} and n = Int32.to_int t.ring_count.{j} in
        if n < 3 || a < g.point_first || a + n > g.point_first + g.point_count then
          fail "ring %d: %d+%d out of its group's points" j a n;
        for q = a to a + n - 1 do
          if is_break t.points.{2 * q} then fail "ring %d touches a break point" j
        done
      done;
      for j = g.feature_first to g.feature_first + g.feature_count - 1 do
        let a = Int32.to_int t.feat_point.{j} in
        let b = if j + 1 < g.feature_first + g.feature_count then Int32.to_int t.feat_point.{j + 1} else g.point_first + g.point_count in
        if a < g.point_first || b < a || b > g.point_first + g.point_count then fail "feature %d: points %d..%d" j a b;
        if info_cls t.feat_info.{j} <> g.cls || info_bucket t.feat_info.{j} <> g.bucket then
          fail "feature %d: class or bucket differs from its group" j
      done)
    t.groups;
  if !p <> np || !i <> ni || !r <> nr || !f <> nf then fail "sections longer than the groups";
  if indices && has_indices t then
    for k = 0 to ni - 1 do
      let v = index_get t k in
      if v >= np then fail "index %d = %d: out of the %d points" k v np
    done

(* ---- Reading ---- *)

let read ?indices:scan src =
  let c = Container.read ~magic ~version src in
  let h = Container.f64s c "chunk" in
  if Array1.dim h < 7 then fail "chunk: %d values" (Array1.dim h);
  let g = Container.i32s c "groups" in
  let n = Array1.dim g / group_ints in
  if n * group_ints <> Array1.dim g then fail "groups: %d values" (Array1.dim g);
  let groups =
    Array.init n (fun k ->
        let v j = Int32.to_int g.{(k * group_ints) + j} in
        {
          cls = v 0;
          bucket = v 1;
          point_first = v 2;
          point_count = v 3;
          index_first = v 4;
          index_count = v 5;
          ring_first = v 6;
          ring_count = v 7;
          feature_first = v 8;
          feature_count = v 9;
        })
  in
  let indices =
    match Container.find c "indices" with
    | None -> No_indices
    | Some { Container.dtype = Container.U16; _ } -> U16 (Container.u16s c "indices")
    | Some { Container.dtype = Container.U32; _ } -> U32 (Container.u32s c "indices")
    | Some e -> fail "indices: element type %s" (Container.dtype_name e.dtype)
  in
  let coded =
    match (Container.find c "tri_topology", Container.find c "tri_bits") with
    | None, None -> None
    | Some _, Some _ -> Some { topology = Container.bytes c "tri_topology"; bits = Container.bytes c "tri_bits" }
    | _ -> fail "tri_topology and tri_bits: one without the other"
  in
  let empty = Array1.create int32 c_layout 0 in
  let rings name = match Container.find c name with None -> empty | Some _ -> Container.i32s c name in
  let t =
    {
      tier = int_of_float h.{0};
      origin_x = h.{1};
      origin_y = h.{2};
      box = { min_x = h.{3}; min_y = h.{4}; max_x = h.{5}; max_y = h.{6} };
      points = Container.f32s c "points";
      groups;
      indices;
      coded;
      ring_first = rings "ring_first";
      ring_count = rings "ring_count";
      feat_point = Container.i32s c "feat_point";
      feat_info = Container.i32s c "feat_info";
      feat_id = Container.f64s c "feat_id";
    }
  in
  check ?indices:scan t;
  t

let group_bounds t g =
  let b = ref empty_box in
  for q = g.point_first to g.point_first + g.point_count - 1 do
    let x = t.points.{2 * q} and y = t.points.{(2 * q) + 1} in
    if not (is_break x) then
      b :=
        union !b
          { min_x = x +. t.origin_x; min_y = y +. t.origin_y; max_x = x +. t.origin_x; max_y = y +. t.origin_y }
  done;
  !b
