open Bigarray

type float32s = Container.float32s
type float64s = Container.float64s
type int32s = Container.int32s
type box = { min_x : float; min_y : float; max_x : float; max_y : float }

let empty_box =
  {
    min_x = infinity;
    min_y = infinity;
    max_x = neg_infinity;
    max_y = neg_infinity;
  }

let union a b =
  {
    min_x = Float.min a.min_x b.min_x;
    min_y = Float.min a.min_y b.min_y;
    max_x = Float.max a.max_x b.max_x;
    max_y = Float.max a.max_y b.max_y;
  }

let is_empty b = b.min_x >. b.max_x || b.min_y >. b.max_y

let intersects a b =
  a.min_x <=. b.max_x && b.min_x <=. a.max_x && a.min_y <=. b.max_y
  && b.min_y <=. a.max_y

let contains a b =
  a.min_x <=. b.min_x && b.max_x <=. a.max_x && a.min_y <=. b.min_y
  && b.max_y <=. a.max_y

type group = {
  cls : int;
  bucket : int;
  point_first : int;
  point_count : int;
  index_first : int;
  index_count : int;
  feature_first : int;
  feature_count : int;
}

type indices = U16 of Container.uint16s | U32 of int32s
type coded = { topology : string; bits : string }

type t = {
  tier : int;
  origin_x : float;
  origin_y : float;
  box : box;
  points : float32s;
  groups : group array;
  coded : coded;
  feat_point : int32s;
  feat_info : int32s;
  feat_id : float64s;
}

let magic = "OSMCHUNK"
let version = 2
let max_u16_points = 65_535
let fail fmt = Printf.ksprintf (fun s -> raise (Container.Format_error s)) fmt
let points t = Array1.dim t.points / 2

let triangle_count t =
  Array.fold_left (fun n g -> n + (g.index_count / 3)) 0 t.groups

let index_get a i =
  match a with U16 a -> a.{i} | U32 a -> Container.to_u32 a.{i}

(* ---- Feature info ---- *)

type osm_type = Node | Way | Relation | Sea

let type_code = function Node -> 0 | Way -> 1 | Relation -> 2 | Sea -> 3

let info ~cls ~bucket ~osm_type ~piece =
  if cls < 0 || cls > 255 || bucket < 0 || bucket > 15 then
    invalid_arg "Map_chunk.info";
  Int32.of_int
    (cls lor (bucket lsl 8)
    lor (type_code osm_type lsl 12)
    lor (Bool.to_int piece lsl 14))

let info_cls i = Int32.to_int i land 0xff
let info_bucket i = (Int32.to_int i lsr 8) land 0xf

let info_osm_type i =
  match (Int32.to_int i lsr 12) land 3 with
  | 0 -> Node
  | 1 -> Way
  | 2 -> Relation
  | _ -> Sea

let info_piece i = (Int32.to_int i lsr 14) land 1 = 1

(* ---- Writing ---- *)

let group_ints = 8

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
  let ng = Array.length t.groups in
  let groups = Array1.create int32 c_layout (ng * group_ints) in
  for k = 0 to ng - 1 do
    let g = Array.unsafe_get t.groups k in
    let o = k * group_ints in
    Array1.unsafe_set groups o (Int32.of_int g.cls);
    Array1.unsafe_set groups (o + 1) (Int32.of_int g.bucket);
    Array1.unsafe_set groups (o + 2) (Int32.of_int g.point_first);
    Array1.unsafe_set groups (o + 3) (Int32.of_int g.point_count);
    Array1.unsafe_set groups (o + 4) (Int32.of_int g.index_first);
    Array1.unsafe_set groups (o + 5) (Int32.of_int g.index_count);
    Array1.unsafe_set groups (o + 6) (Int32.of_int g.feature_first);
    Array1.unsafe_set groups (o + 7) (Int32.of_int g.feature_count)
  done;
  Container.to_bytes_with ~blit ~magic ~version
    [
      ("chunk", Container.F64 header);
      ("points", F32 t.points);
      ("groups", I32 groups);
      ("tri_topology", Bytes t.coded.topology);
      ("tri_bits", Bytes t.coded.bits);
      ("feat_point", I32 t.feat_point);
      ("feat_info", I32 t.feat_info);
      ("feat_id", F64 t.feat_id);
    ]

let to_bytes t = to_bytes_with ~blit:Container.blit_payload t

(* ---- Checking ---- *)

let is_break x = Map_pack.is_break x

let check t =
  let np = Array1.dim t.points / 2 in
  if Array1.dim t.points mod 2 <> 0 then fail "points: odd length";
  (* The groups' index ranges are into the buffer the coded triangles decode to. *)
  let ni = Array.fold_left (fun n g -> n + max 0 g.index_count) 0 t.groups in
  let nf = Array1.dim t.feat_point in
  if Array1.dim t.feat_info <> nf || Array1.dim t.feat_id <> nf then
    fail "feature sections differ in length";
  let p = ref 0 and i = ref 0 and f = ref 0 in
  Array.iteri
    (fun k g ->
      if k > 0 then begin
        let h = t.groups.(k - 1) in
        if h.cls > g.cls || (h.cls = g.cls && h.bucket >= g.bucket) then
          fail "group %d: not sorted or not unique" k
      end;
      if g.cls < 0 || g.bucket < 0 then
        fail "group %d: class %d bucket %d" k g.cls g.bucket;
      if g.point_first <> !p || g.index_first <> !i || g.feature_first <> !f
      then fail "group %d: ranges not contiguous" k;
      if g.point_count < 0 || g.index_count < 0 || g.feature_count < 0 then
        fail "group %d: negative count" k;
      p := !p + g.point_count;
      i := !i + g.index_count;
      f := !f + g.feature_count;
      if !p > np || !i > ni || !f > nf then
        fail "group %d: range out of its section" k;
      if g.index_count mod 3 <> 0 then
        fail "group %d: %d indices" k g.index_count;
      for j = g.feature_first to g.feature_first + g.feature_count - 1 do
        let a = Int32.to_int t.feat_point.{j} in
        let b =
          if j + 1 < g.feature_first + g.feature_count then
            Int32.to_int t.feat_point.{j + 1}
          else g.point_first + g.point_count
        in
        if a < g.point_first || b < a || b > g.point_first + g.point_count then
          fail "feature %d: points %d..%d" j a b;
        if
          info_cls t.feat_info.{j} <> g.cls
          || info_bucket t.feat_info.{j} <> g.bucket
        then fail "feature %d: class or bucket differs from its group" j
      done)
    t.groups;
  if !p <> np || !i <> ni || !f <> nf then
    fail "sections longer than the groups"

(* ---- Reading ---- *)

let older =
  "a chunk of an older map (explicit, stencil or coded fills): rebuild the map \
   with osmq render-chunks"

let read src =
  let c = Container.read ~older ~magic ~version src in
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
          feature_first = v 6;
          feature_count = v 7;
        })
  in
  let coded =
    {
      topology = Container.bytes c "tri_topology";
      bits = Container.bytes c "tri_bits";
    }
  in
  let t =
    {
      tier = int_of_float h.{0};
      origin_x = h.{1};
      origin_y = h.{2};
      box = { min_x = h.{3}; min_y = h.{4}; max_x = h.{5}; max_y = h.{6} };
      points = Container.f32s c "points";
      groups;
      coded;
      feat_point = Container.i32s c "feat_point";
      feat_info = Container.i32s c "feat_info";
      feat_id = Container.f64s c "feat_id";
    }
  in
  check t;
  t

let group_bounds t g =
  let ox = t.origin_x and oy = t.origin_y in
  let pts = t.points in
  let min_x = ref infinity and min_y = ref infinity in
  let max_x = ref neg_infinity and max_y = ref neg_infinity in
  for q = g.point_first to g.point_first + g.point_count - 1 do
    let x = Array1.unsafe_get pts (2 * q) in
    if not (is_break x) then begin
      let y = Array1.unsafe_get pts ((2 * q) + 1) in
      let gx = x +. ox and gy = y +. oy in
      if gx <. !min_x then min_x := gx;
      if gx >. !max_x then max_x := gx;
      if gy <. !min_y then min_y := gy;
      if gy >. !max_y then max_y := gy
    end
  done;
  { min_x = !min_x; min_y = !min_y; max_x = !max_x; max_y = !max_y }
