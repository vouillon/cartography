open Bigarray

type float32s = Container.float32s
type placement = Point | Line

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

type t = { tier : int; origin_x : float; origin_y : float; box : Map_chunk.box; labels : label array; points : float32s }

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

let zoom_code z = if z = infinity then no_zoom else int_of_float (Float.round (z *. 100.))

let to_bytes t =
  let b = t.box in
  let header =
    Array1.of_array float64 c_layout [| float t.tier; t.origin_x; t.origin_y; b.min_x; b.min_y; b.max_x; b.max_y; 0. |]
  in
  let buf = Buffer.create 4096 in
  let ints = Array.make (label_ints * Array.length t.labels) 0l in
  let ids = Array.make (2 * Array.length t.labels) 0. in
  Array.iteri
    (fun i l ->
      let first = Buffer.length buf in
      Buffer.add_string buf l.text;
      List.iteri
        (fun j v -> ints.((i * label_ints) + j) <- Int32.of_int v)
        [
          l.cls; l.priority; zoom_code l.min_zoom; zoom_code l.max_zoom; first; String.length l.text; l.point_first;
          l.point_count;
        ];
      ids.(2 * i) <- l.id;
      ids.((2 * i) + 1) <- float ((l.piece * 4) + l.osm_type))
    t.labels;
  Container.to_bytes ~magic ~version
    [
      ("chunk", Container.F64 header);
      ("labels", I32 (Array1.of_array int32 c_layout ints));
      ("label_id", F64 (Array1.of_array float64 c_layout ids));
      ("points", F32 t.points);
      ("text", Bytes (Buffer.contents buf));
    ]

(* ---- Checking ---- *)

let check ?classes t =
  let np = Array1.dim t.points / 2 in
  if Array1.dim t.points mod 2 <> 0 then fail "label points: odd length";
  for i = 0 to Array1.dim t.points - 1 do
    if not (Float.is_finite t.points.{i}) then fail "label point %d: not finite" (i / 2)
  done;
  Array.iteri
    (fun i l ->
      if l.cls < 0 then fail "label %d: class %d" i l.cls;
      Option.iter (fun n -> if l.cls >= n then fail "label %d: class %d of %d" i l.cls n) classes;
      if l.point_count < 1 || l.point_first < 0 || l.point_first + l.point_count > np then
        fail "label %d: points %d+%d of %d" i l.point_first l.point_count np;
      if l.text = "" then fail "label %d: empty text" i;
      if not (String.is_valid_utf_8 l.text) then fail "label %d: text not UTF-8" i;
      if not (l.min_zoom >= 0. && l.min_zoom < l.max_zoom) then fail "label %d: zooms %g..%g" i l.min_zoom l.max_zoom;
      if l.osm_type < 0 || l.osm_type > 2 || l.piece < 0 then fail "label %d: type %d, piece %d" i l.osm_type l.piece;
      if not (Float.is_integer l.id) then fail "label %d: id %g" i l.id)
    t.labels;
  let b = t.box in
  if not (List.for_all Float.is_finite [ t.origin_x; t.origin_y ]) then fail "label chunk: origin";
  if Array.length t.labels > 0 && not (List.for_all Float.is_finite [ b.min_x; b.min_y; b.max_x; b.max_y ]) then
    fail "label chunk: box"

(* ---- Reading ---- *)

let read src =
  let c = Container.read ~magic ~version src in
  let h = Container.f64s c "chunk" in
  if Array1.dim h < 7 then fail "label chunk: %d values" (Array1.dim h);
  let li = Container.i32s c "labels" and ids = Container.f64s c "label_id" in
  let text = Container.bytes c "text" in
  let n = Array1.dim li / label_ints in
  if n * label_ints <> Array1.dim li then fail "labels: %d values" (Array1.dim li);
  if Array1.dim ids <> 2 * n then fail "label_id: %d values for %d labels" (Array1.dim ids) n;
  let zoom v = if v = no_zoom then infinity else float v /. 100. in
  let labels =
    Array.init n (fun i ->
        let v j = Int32.to_int li.{(i * label_ints) + j} in
        let first = v 4 and len = v 5 in
        if first < 0 || len < 0 || first > String.length text - len then fail "label %d: text %d+%d" i first len;
        let code = ids.{(2 * i) + 1} in
        if not (Float.is_integer code && code >= 0. && code < 1e9) then fail "label %d: piece and type %g" i code;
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

(* ---- Styles ---- *)

let style_floats s =
  let c (x : Map_pack.colour) = [ x.r; x.g; x.b; x.a ] in
  Array.of_list
    ([
       s.size_px; (if s.bold then 1. else 0.); (if s.italic then 1. else 0.); (match s.placement with Point -> 0. | Line -> 1.);
       s.halo_px; s.repeat_px; s.max_angle; s.padding_px;
     ]
    @ c s.colour @ c s.halo)

let style_of_floats ~name f =
  for i = 0 to 15 do
    if not (Float.is_finite (f i)) then fail "label style %s: value %d not finite" name i
  done;
  if f 0 <= 0. || f 0 > 200. || f 4 < 0. || f 5 < 0. || f 7 < 0. then fail "label style %s: sizes" name;
  let colour k = { Map_pack.r = f k; g = f (k + 1); b = f (k + 2); a = f (k + 3) } in
  {
    name;
    size_px = f 0;
    bold = f 1 <> 0.;
    italic = f 2 <> 0.;
    placement = (if f 3 = 0. then Point else Line);
    halo_px = f 4;
    repeat_px = f 5;
    max_angle = f 6;
    padding_px = f 7;
    colour = colour 8;
    halo = colour 12;
  }
