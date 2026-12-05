open Engine
open Map_format
module F = Osm_geometry.Feature_tables
module P = F.Polygons
module L = F.Lines
module C = F.Coastlines
module Rules = Osm_geometry.Rules
module Geom = Spatial_geom.Geom
module Triangulate = Spatial_geom.Triangulate

type tables = { polygons : Table.t; lines : Table.t; coastlines : Table.t; sea : Table.t; points : Table.t }

let tables_of_db db =
  let sea =
    if Db.mem db F.Sea.path then F.Sea.table db
    else Q.to_table ~def:F.Sea.def (Q.scan (P.table db) |> Q.filter (E.bool false))
  in
  { points = F.Points.table db; polygons = P.table db; lines = L.table db; coastlines = C.table db; sea }

(* ---- Classification ---- *)

let style_class geometry keys values =
  E.func2 "style_class" Type.(list string) Type.(list string) Type.int
    (fun keys values -> Style.classify geometry (Rules.zip keys values))
    keys values

module Style_out = struct
  let def = Table.define "style_out"
  let style_class = Table.int def "style_class"
end

let classify_query geometry ~keys ~values q =
  q
  |> Q.flat_map_batch ~at_most_one:true "classify" Style_out.def [ keys; values ] (fun b ->
         let kc = Slice.String_list_codes.of_slice (Batch.column b keys) in
         let vc = Slice.String_list_codes.of_slice (Batch.column b values) in
         let classify = Style.compile_classifier geometry ~keys:kc ~values:vc in
         fun row out ->
           let c = classify row in
           if c >= 0 then Rows.add out (fun o -> Record.set o Style_out.style_class c))

let classified table geometry ~keys ~values =
  Q.scan table |> classify_query geometry ~keys ~values

let classified_polygons t = classified t.polygons Area ~keys:P.tag_keys ~values:P.tag_values
let classified_lines t = classified t.lines Line ~keys:L.tag_keys ~values:L.tag_values
let classified_coastlines t = classified t.coastlines Line ~keys:C.tag_keys ~values:C.tag_values
let class_has f = E.func1 "class_has" Type.int Type.bool f (col "style_class")

(* ---- Extent and projection ---- *)

(* The centres of the filled areas, one row each. *)
let centres t =
  classified_polygons t
  |> Q.filter (class_has Style.has_fill)
  |> Q.select
       [
         E.((P.min_lon + P.max_lon) / int 2) |> as_ "lon";
         E.((P.min_lat + P.max_lat) / int 2) |> as_ "lat";
         P.osm_type;
         P.osm_id;
       ]
  (* One row per element, as the planner must know for the window below: the table is
     not declared unique on (osm_type, osm_id). *)
  |> Q.group_by [ P.osm_type; P.osm_id ] [ Agg.first (col "lon") |> as_ "lon"; Agg.first (col "lat") |> as_ "lat" ]

(* In-place 3-way quickselect on an int32 bigarray: returns the k-th smallest value. *)
let select_i32 (a : (int32, Bigarray.int32_elt, Bigarray.c_layout) Bigarray.Array1.t) n k =
  let module A = Bigarray.Array1 in
  let swap i j =
    let t = A.unsafe_get a i in
    A.unsafe_set a i (A.unsafe_get a j);
    A.unsafe_set a j t
  in
  let lo = ref 0 and hi = ref (n - 1) in
  let done_ = ref false in
  while (not !done_) && !lo < !hi do
    let l = !lo and r = !hi in
    let m = l + ((r - l) lsr 1) in
    if A.unsafe_get a m < A.unsafe_get a l then swap l m;
    if A.unsafe_get a r < A.unsafe_get a l then swap l r;
    if A.unsafe_get a r < A.unsafe_get a m then swap m r;
    let pivot = A.unsafe_get a m in
    let lt = ref l and i = ref l and gt = ref r in
    while !i <= !gt do
      let v = A.unsafe_get a !i in
      if v < pivot then begin
        swap !lt !i;
        incr lt;
        incr i
      end
      else if v > pivot then begin
        swap !i !gt;
        decr gt
      end
      else incr i
    done;
    if k < !lt then hi := !lt - 1
    else if k > !gt then lo := !gt + 1
    else done_ := true
  done;
  Int32.to_int (A.unsafe_get a k)

(* The extent of the bulk of the data: from the 0.1th to the 99.9th percentile of the
   centres of the filled areas, on each axis. Lines, boundaries and the few areas that
   reach far beyond the extract are left out: the Rhine and its banks run from
   Liechtenstein to Lake Constance, the maritime boundary of Monaco would make its
   extent twenty times too large. *)
let extent t =
  let module A = Bigarray.Array1 in
  let cap = ref 1024 in
  let lons = ref (A.create Bigarray.int32 Bigarray.c_layout !cap) in
  let lats = ref (A.create Bigarray.int32 Bigarray.c_layout !cap) in
  let n = ref 0 in
  let ensure needed =
    if needed > !cap then begin
      let c = ref !cap in
      while !c < needed do
        c := 2 * !c
      done;
      let nl = A.create Bigarray.int32 Bigarray.c_layout !c in
      let nt = A.create Bigarray.int32 Bigarray.c_layout !c in
      A.blit (A.sub !lons 0 !n) (A.sub nl 0 !n);
      A.blit (A.sub !lats 0 !n) (A.sub nt 0 !n);
      lons := nl;
      lats := nt;
      cap := !c
    end
  in
  let lon_col = col ~ty:Type.int "lon" and lat_col = col ~ty:Type.int "lat" in
  centres t
  |> Q.iter_batches (fun b ->
         let len = Batch.length b in
         if len > 0 then begin
           ensure (!n + len);
           let lc = Batch.column b lon_col and tc = Batch.column b lat_col in
           let xs = !lons and ys = !lats and base = !n in
           for i = 0 to len - 1 do
             A.unsafe_set xs (base + i) (Int32.of_int (Slice.get lc i));
             A.unsafe_set ys (base + i) (Int32.of_int (Slice.get tc i))
           done;
           n := base + len
         end);
  let n = !n in
  if n = 0 then None
  else
    let lo_rank = n / 1000 and hi_rank = n - 1 - (n / 1000) in
    let min_lon = select_i32 !lons n lo_rank in
    let max_lon = if hi_rank = lo_rank then min_lon else select_i32 !lons n hi_rank in
    let min_lat = select_i32 !lats n lo_rank in
    let max_lat = if hi_rank = lo_rank then min_lat else select_i32 !lats n hi_rank in
    Some (min_lon, min_lat, max_lon, max_lat)

let deg x = float x *. 1e-7

let frame_of_extent ~min_lon ~min_lat ~max_lon ~max_lat : Map_pack.frame =
  let x0 = Mercator.x_of_lon (deg min_lon) and x1 = Mercator.x_of_lon (deg max_lon) in
  let y0 = Mercator.y_of_lat (deg min_lat) and y1 = Mercator.y_of_lat (deg max_lat) in
  let origin_x = Float.round ((x0 +. x1) /. 2.) and origin_y = Float.round ((y0 +. y1) /. 2.) in
  {
    origin_x;
    origin_y;
    min_x = x0 -. origin_x;
    min_y = y0 -. origin_y;
    max_x = x1 -. origin_x;
    max_y = y1 -. origin_y;
    units_per_metre = Mercator.units_per_metre (Mercator.lat_of_y origin_y);
  }

let project = Map_pack.project

let xs (f : Map_pack.frame) lons =
  E.func1 "mercator_x" Type.(list int) Type.(list float)
    (List.map (Map_pack.x_of_lon f))
    lons

let ys (f : Map_pack.frame) lats =
  E.func1 "mercator_y" Type.(list int) Type.(list float)
    (List.map (Map_pack.y_of_lat f))
    lats

(* ---- Fills ---- *)

(* The triangles of a multipolygon, as indices into its vertices. Triangulation runs on
   the integer coordinates (exact predicates); Mercator is monotone in both axes and
   nearly affine over one polygon, so the triangles stay valid once projected. *)
let triangles lons lats rings polygons =
  let mp =
    {
      Geom.Multi_polygon.coords = Geom.Coords.of_arrays (Array.of_list lons) (Array.of_list lats);
      rings = Array.of_list rings;
      polygons = Array.of_list polygons;
    }
  in
  let out = Geom.Ints.create () in
  for p = 0 to Geom.Multi_polygon.num_polygons mp - 1 do
    Triangulate.polygon ~offset:mp.rings.(mp.polygons.(p)) (Geom.Multi_polygon.polygon mp p) out
  done;
  Array.to_list (Geom.Ints.to_array out)

let triangulate =
  E.func "triangulate" Type.(list int)
    [
      (Type.(list int), P.lons); (Type.(list int), P.lats); (Type.(list int), P.rings); (Type.(list int), P.polygons);
    ]
    triangles

let fills t ~frame =
  (* The sea pieces (geometry/sea) have the columns of the polygons. *)
  Q.union [ Q.scan t.polygons; Q.scan t.sea |> Q.bind P.def ]
  |> Q.bind P.def
  |> classify_query Area ~keys:P.tag_keys ~values:P.tag_values
  |> Q.filter (class_has Style.has_fill)
  |> Q.order_by [ col "style_class"; P.hilbert; P.osm_type; P.osm_id ]
  |> Q.select
       [
         col "style_class";
         P.osm_type;
         P.osm_id;
         xs frame P.lons |> as_ "xs";
         ys frame P.lats |> as_ "ys";
         P.rings;
         triangulate |> as_ "triangles";
       ]

(* ---- Strokes ---- *)

let strokes t ~frame =
  let one_part lons = E.func1 "one_part" Type.int Type.(list int) (fun n -> [ 0; n ]) (E.list_length lons) in
  let lines q ~lons ~lats ~hilbert =
    q
    |> Q.select
         [
           col "style_class";
           hilbert |> as_ "hilbert";
           xs frame lons |> as_ "xs";
           ys frame lats |> as_ "ys";
           one_part lons |> as_ "parts";
           E.bool false |> as_ "closed";
         ]
  in
  let rings =
    classified_polygons t
    |> Q.filter (class_has Style.has_stroke)
    |> Q.select
         [
           col "style_class";
           P.hilbert |> as_ "hilbert";
           xs frame P.lons |> as_ "xs";
           ys frame P.lats |> as_ "ys";
           P.rings |> as_ "parts";
           E.bool true |> as_ "closed";
         ]
  in
  Q.union
    [
      rings;
      classified_lines t |> lines ~lons:L.lons ~lats:L.lats ~hilbert:L.hilbert;
      classified_coastlines t |> lines ~lons:C.lons ~lats:C.lats ~hilbert:C.hilbert;
    ]
  |> Q.order_by [ col "style_class"; col "hilbert" ]

(* ---- Growable buffers ---- *)

module Grow (K : sig
  type elt
  type kind

  val kind : (elt, kind) Bigarray.kind
end) =
struct
  type t = { mutable a : (K.elt, K.kind, Bigarray.c_layout) Bigarray.Array1.t; mutable n : int }

  let create () = { a = Bigarray.Array1.create K.kind Bigarray.c_layout 1024; n = 0 }

  let add t x =
    let cap = Bigarray.Array1.dim t.a in
    if t.n = cap then begin
      let b = Bigarray.Array1.create K.kind Bigarray.c_layout (2 * cap) in
      Bigarray.Array1.blit t.a (Bigarray.Array1.sub b 0 cap);
      t.a <- b
    end;
    Bigarray.Array1.unsafe_set t.a t.n x;
    t.n <- t.n + 1

  let length t = t.n
  let contents t = Bigarray.Array1.sub t.a 0 t.n
end

module F32 = Grow (struct
  type elt = float
  type kind = Bigarray.float32_elt

  let kind = Bigarray.float32
end)

module I32 = Grow (struct
  type elt = int32
  type kind = Bigarray.int32_elt

  let kind = Bigarray.int32
end)

(* ---- The pack ---- *)

type stats = {
  features : int array;
  fill_vertices : int;
  triangles : int;
  line_points : int;
  segments : int;
  batches : int;
  farthest : float;
}

let ints = Type.(list int)
let floats = Type.(list float)

(* Ranges of the classes in a buffer, filled in class order. *)
let ranges () = Array.make Style.count (0, 0)

let extend r c ~first ~last =
  let f, n = r.(c) in
  r.(c) <- (if n = 0 then (first, last - first) else (f, last - f))

let pack t =
  let frame =
    match extent t with
    | Some (min_lon, min_lat, max_lon, max_lat) -> frame_of_extent ~min_lon ~min_lat ~max_lon ~max_lat
    | None -> failwith "render-pack: no filled area to draw"
  in
  let features = Array.make Style.count 0 in
  (* Fills: vertices, then the triangles offset by the first vertex of the feature. *)
  let fill_xy = F32.create () and fill_idx = I32.create () and fill_ranges = ranges () in
  Q.iter_rows
    (fun r ->
      let c = Row.get r (col ~ty:Type.int "style_class") in
      let base = F32.length fill_xy / 2 and first = I32.length fill_idx in
      List.iter2
        (fun x y ->
          F32.add fill_xy x;
          F32.add fill_xy y)
        (Row.get r (col ~ty:floats "xs"))
        (Row.get r (col ~ty:floats "ys"));
      List.iter (fun i -> I32.add fill_idx (Int32.of_int (base + i))) (Row.get r (col ~ty:ints "triangles"));
      features.(c) <- features.(c) + 1;
      extend fill_ranges c ~first ~last:(I32.length fill_idx))
    (fills t ~frame);
  (* Strokes: each part (closed again for rings) followed by a break point. *)
  let line_xy = F32.create () and line_ranges = ranges () in
  let point x y =
    F32.add line_xy x;
    F32.add line_xy y
  in
  Q.iter_rows
    (fun r ->
      let c = Row.get r (col ~ty:Type.int "style_class") in
      let xs = Array.of_list (Row.get r (col ~ty:floats "xs")) in
      let ys = Array.of_list (Row.get r (col ~ty:floats "ys")) in
      let parts = Array.of_list (Row.get r (col ~ty:ints "parts")) in
      let closed = Row.get r (col ~ty:Type.bool "closed") in
      let first = F32.length line_xy / 2 in
      for k = 0 to Array.length parts - 2 do
        let a = parts.(k) and b = parts.(k + 1) in
        if b - a >= 2 then begin
          for i = a to b - 1 do
            point xs.(i) ys.(i)
          done;
          if closed then point xs.(a) ys.(a);
          point Map_pack.break Map_pack.break
        end
      done;
      if not (Style.has_fill c) then features.(c) <- features.(c) + 1;
      extend line_ranges c ~first ~last:(F32.length line_xy / 2))
    (strokes t ~frame);
  let batches =
    Style.classes |> Array.to_list
    |> List.mapi (fun c (cls : Style.style_class) ->
        (* No arrows in a pack: it does not know which lines are one-way. *)
        List.filter_map
          (fun (l : Style.layer) ->
            let batch kind (first, count) = Some { Map_pack.cls = c; kind; pass = l.pass; z = l.z; first; count; paint = l.paint } in
            match l.pass with
            | Fill -> batch Map_pack.Triangles fill_ranges.(c)
            | Outline | Casing | Inline -> batch Segments line_ranges.(c)
            | Arrows -> None)
          cls.layers)
    |> List.concat
    |> List.stable_sort (fun (a : Map_pack.batch) b -> compare a.z b.z)
    |> Array.of_list
  in
  let p =
    {
      Map_pack.frame;
      background = Style.background;
      classes = Array.map (fun (c : Style.style_class) -> c.name) Style.classes;
      batches;
      fill_xy = F32.contents fill_xy;
      fill_idx = I32.contents fill_idx;
      line_xy = F32.contents line_xy;
    }
  in
  Map_pack.check p;
  ( p,
    {
      features;
      fill_vertices = F32.length fill_xy / 2;
      triangles = I32.length fill_idx / 3;
      line_points = F32.length line_xy / 2;
      segments = Map_pack.segments p;
      batches = Array.length batches;
      farthest =
        List.fold_left
          (fun m a ->
            let r = ref m in
            for i = 0 to Bigarray.Array1.dim a - 1 do
              let v = Float.abs a.{i} in
              if not (Map_pack.is_break v) then r := Float.max !r v
            done;
            !r)
          0. [ p.fill_xy; p.line_xy ];
    } )
