open Bigarray

type colour = { r : float; g : float; b : float; a : float }
type width = { metres : float; min_px : float; max_px : float }
type kind = Triangles | Segments
type pass = Fill | Outline | Casing | Inline | Arrows

type dash = {
  dash_px : float;
  gap_px : float;
  dash_w : float;
  gap_w : float;
  round : bool;
  ornament : bool;
}

type pattern_kind = Hatch | Dots | Bars | Crosses

type pattern = {
  kind : pattern_kind;
  spacing_px : float;
  row_px : float;
  size_px : float;
  thickness_px : float;
  angle : float;
  stagger : bool;
}

type offset = { ref_width : width; ref_k : float; px : float }

type paint = {
  colour : colour;
  width : width;
  extra_px : float;
  min_zoom : float;
  fade_zoom : float;
  dash : dash option;
  pattern : pattern option;
  offset : offset option;
}

type batch = {
  cls : int;
  kind : kind;
  pass : pass;
  z : int;
  first : int;
  count : int;
  paint : paint;
}

type frame = {
  origin_x : float;
  origin_y : float;
  min_x : float;
  min_y : float;
  max_x : float;
  max_y : float;
  units_per_metre : float;
}

type float32s = Container.float32s
type int32s = Container.int32s

type t = {
  frame : frame;
  background : colour;
  classes : string array;
  batches : batch array;
  fill_xy : float32s;
  fill_idx : int32s;
  line_xy : float32s;
}

let magic = "OSMPACK\000"
let version = 1
let break = 1e30
let is_break x = Float.abs x >. 1e29
let fail fmt = Printf.ksprintf (fun s -> raise (Container.Format_error s)) fmt
let kind_code = function Triangles -> 0 | Segments -> 1

let pass_code = function
  | Fill -> 0
  | Outline -> 1
  | Casing -> 2
  | Inline -> 3
  | Arrows -> 4

let pass_name = function
  | Fill -> "fill"
  | Outline -> "outline"
  | Casing -> "casing"
  | Inline -> "inline"
  | Arrows -> "arrows"

let kind_of_code = function
  | 0 -> Triangles
  | 1 -> Segments
  | k -> fail "unknown batch kind %d" k

let pass_of_code = function
  | 0 -> Fill
  | 1 -> Outline
  | 2 -> Casing
  | 3 -> Inline
  | 4 -> Arrows
  | p -> fail "unknown batch pass %d" p

let x_of_lon (f : frame) lon =
  Mercator.x_of_lon (float lon *. 1e-7) -. f.origin_x

let y_of_lat (f : frame) lat =
  Mercator.y_of_lat (float lat *. 1e-7) -. f.origin_y

let project f ~lon ~lat = (x_of_lon f lon, y_of_lat f lat)

let frame_floats f =
  [|
    f.origin_x;
    f.origin_y;
    f.min_x;
    f.min_y;
    f.max_x;
    f.max_y;
    f.units_per_metre;
    0.;
  |]

let frame_of_floats fr =
  if Array1.dim fr < 7 then fail "frame: %d values" (Array1.dim fr);
  {
    origin_x = fr.{0};
    origin_y = fr.{1};
    min_x = fr.{2};
    min_y = fr.{3};
    max_x = fr.{4};
    max_y = fr.{5};
    units_per_metre = fr.{6};
  }

let width_px f p ~zoom =
  let w = p.width in
  let px = w.metres *. f.units_per_metre *. Mercator.pixels_per_unit ~zoom in
  Float.min w.max_px (Float.max w.min_px px) +. p.extra_px

let offset_px f (o : offset) ~zoom =
  let w = o.ref_width in
  let px = w.metres *. f.units_per_metre *. Mercator.pixels_per_unit ~zoom in
  (o.ref_k *. Float.min w.max_px (Float.max w.min_px px)) +. o.px

let opacity p ~zoom =
  if p.fade_zoom <=. p.min_zoom then 1.
  else
    Float.min 1.
      (Float.max 0. ((zoom -. p.min_zoom) /. (p.fade_zoom -. p.min_zoom)))

(* ---- Writing ---- *)

let batch_ints = 8
let paint_floats = 12

let to_bytes t =
  if Array.exists (fun b -> Option.is_some b.paint.dash) t.batches then
    invalid_arg "Map_pack.to_bytes: a pack has no dashes";
  if Array.exists (fun b -> Option.is_some b.paint.pattern) t.batches then
    invalid_arg "Map_pack.to_bytes: a pack has no patterns";
  if Array.exists (fun b -> Option.is_some b.paint.offset) t.batches then
    invalid_arg "Map_pack.to_bytes: a pack has no offsets";
  let f = t.frame in
  let frame = Array1.of_array float64 c_layout (frame_floats f) in
  let n = Array.length t.batches in
  let ints = Array1.create int32 c_layout (n * batch_ints) in
  let floats = Array1.create float32 c_layout (n * paint_floats) in
  Array1.fill ints 0l;
  Array1.fill floats 0.;
  Array.iteri
    (fun i b ->
      List.iteri
        (fun j v -> ints.{(i * batch_ints) + j} <- Int32.of_int v)
        [ b.cls; kind_code b.kind; pass_code b.pass; b.z; b.first; b.count ];
      let p = b.paint in
      List.iteri
        (fun j v -> floats.{(i * paint_floats) + j} <- v)
        [
          p.colour.r;
          p.colour.g;
          p.colour.b;
          p.colour.a;
          p.width.metres;
          p.width.min_px;
          p.width.max_px;
          p.extra_px;
          p.min_zoom;
          p.fade_zoom;
        ])
    t.batches;
  let names =
    String.concat "" (Array.to_list (Array.map (fun s -> s ^ "\n") t.classes))
  in
  Container.to_bytes ~magic ~version
    [
      ("frame", F64 frame);
      ( "background",
        F32
          (Array1.of_array float32 c_layout
             [|
               t.background.r; t.background.g; t.background.b; t.background.a;
             |]) );
      ("class_names", Bytes names);
      ("batches", I32 ints);
      ("paints", F32 floats);
      ("fill_xy", F32 t.fill_xy);
      ("fill_idx", U32 t.fill_idx);
      ("line_xy", F32 t.line_xy);
    ]

(* ---- Checking ---- *)

(* A casing comes before the inline of its class, but a class drawn at several levels
   (bridges, {!Osm_render.Layering}, which this library cannot see: batches carry no
   level) has the casing of a level after the inline of the level below. The levels are
   [Layering.step] = 50 apart in z and a casing is at most 10 below its inline within a
   level (roads: z 60 + rank and 70 + rank in {!Osm_render.Style}; synthesized bridge
   edges of paths and rails 2 to 5 below), so that casing comes at least 40 after the
   inline below. A casing less than [level_gap] after an inline of its class is thus
   of the same level, drawn over its inline. *)
let level_gap = 20

let check ?(indices = true) t =
  let nv = Array1.dim t.fill_xy / 2 and ni = Array1.dim t.fill_idx in
  let np = Array1.dim t.line_xy / 2 in
  if Array1.dim t.fill_xy mod 2 <> 0 then fail "fill_xy: odd length";
  if Array1.dim t.line_xy mod 2 <> 0 then fail "line_xy: odd length";
  if ni mod 3 <> 0 then fail "fill_idx: length %d not a multiple of 3" ni;
  if indices then
    for i = 0 to ni - 1 do
      let v = Container.to_u32 (Array1.unsafe_get t.fill_idx i) in
      if v >= nv then fail "fill_idx.{%d} = %d: out of the %d vertices" i v nv
    done;
  let module Int_tbl = Hashtbl.Make (Int) in
  let prev_z = ref min_int and seen_inline = Int_tbl.create 8 in
  Array.iteri
    (fun i b ->
      if b.cls < 0 || b.cls >= Array.length t.classes then
        fail "batch %d: class %d" i b.cls;
      if b.z < !prev_z then
        fail "batch %d: z %d after %d (not sorted)" i b.z !prev_z;
      prev_z := b.z;
      let limit, unit =
        match b.kind with Triangles -> (ni, 3) | Segments -> (np, 1)
      in
      if
        b.first < 0 || b.count < 0
        || b.first + b.count > limit
        || b.count mod unit <> 0
      then fail "batch %d: range %d+%d out of %d" i b.first b.count limit;
      (match (b.kind, b.pass) with
      | Triangles, Fill | Segments, (Outline | Casing | Inline | Arrows) -> ()
      | _ ->
          fail "batch %d: pass %s does not match its kind" i (pass_name b.pass));
      match b.pass with
      | Inline -> Int_tbl.replace seen_inline b.cls b.z
      | Casing -> (
          match Int_tbl.find_opt seen_inline b.cls with
          | Some iz when b.z - iz < level_gap ->
              fail
                "batch %d: casing of class %d after its inline (z %d after %d)"
                i b.cls b.z iz
          | _ -> ())
      | _ -> ())
    t.batches

(* ---- Reading ---- *)

let read ?indices src =
  let c = Container.read ~magic ~version src in
  let frame = frame_of_floats (Container.f64s c "frame") in
  let bg = Container.f32s c "background" in
  if Array1.dim bg <> 4 then fail "background: %d values" (Array1.dim bg);
  let background = { r = bg.{0}; g = bg.{1}; b = bg.{2}; a = bg.{3} } in
  let classes =
    match String.split_on_char '\n' (Container.bytes c "class_names") with
    | [] -> [||]
    | l -> Array.of_list (List.filteri (fun i _ -> i < List.length l - 1) l)
  in
  let ints = Container.i32s c "batches"
  and floats = Container.f32s c "paints" in
  let n = Array1.dim ints / batch_ints in
  if Array1.dim ints <> n * batch_ints || Array1.dim floats <> n * paint_floats
  then
    fail "batches and paints: sizes %d and %d do not match" (Array1.dim ints)
      (Array1.dim floats);
  let batches =
    Array.init n (fun i ->
        let int j = Int32.to_int ints.{(i * batch_ints) + j} in
        let float j = floats.{(i * paint_floats) + j} in
        {
          cls = int 0;
          kind = kind_of_code (int 1);
          pass = pass_of_code (int 2);
          z = int 3;
          first = int 4;
          count = int 5;
          paint =
            {
              colour = { r = float 0; g = float 1; b = float 2; a = float 3 };
              width = { metres = float 4; min_px = float 5; max_px = float 6 };
              extra_px = float 7;
              min_zoom = float 8;
              fade_zoom = float 9;
              dash = None;
              pattern = None;
              offset = None;
            };
        })
  in
  let t =
    {
      frame;
      background;
      classes;
      batches;
      fill_xy = Container.f32s c "fill_xy";
      fill_idx = Container.u32s c "fill_idx";
      line_xy = Container.f32s c "line_xy";
    }
  in
  check ?indices t;
  t

let triangles t = Array1.dim t.fill_idx / 3

let segments t =
  let n = Array1.dim t.line_xy / 2 and k = ref 0 in
  for i = 0 to n - 2 do
    if not (is_break t.line_xy.{2 * i} || is_break t.line_xy.{2 * (i + 1)}) then
      incr k
  done;
  !k
