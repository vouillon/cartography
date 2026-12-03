open Engine
open Map_format
module F = Osm_geometry.Feature_tables
module P = F.Polygons
module Rules = Osm_geometry.Rules
module Geom = Spatial_geom.Geom
module Simplify = Spatial_geom.Simplify
module Clip = Spatial_geom.Clip

type tier = {
  min_zoom : float;
  max_zoom : float;
  detail_zoom : float;
  tolerance_px : float;
  drop_px : float;
  min_area_px : float;
  snap : bool;
  grid_px : float;
}

let tier ?(detail_zoom = nan) ?(tolerance_px = 0.5) ?(drop_px = 1.) ?(min_area_px = 8.) ?(snap = false)
    ?(grid_px = 1024.) min_zoom max_zoom =
  {
    min_zoom;
    max_zoom;
    detail_zoom = (if Float.is_nan detail_zoom then max_zoom else detail_zoom);
    tolerance_px;
    drop_px;
    min_area_px;
    snap;
    grid_px;
  }

let defaults =
  [|
    tier 0. 7.;
    tier 7. 11.;
    tier 11. 14.;
    tier 14. infinity ~detail_zoom:16. ~tolerance_px:0. ~drop_px:0. ~min_area_px:0.;
  |]

let pixel_m z = 2. *. Float.pi *. Mercator.radius /. 256. /. (2. ** z)
let tolerance_m t = t.tolerance_px *. pixel_m t.detail_zoom
let grid_m t = t.grid_px *. pixel_m t.detail_zoom

(* Mercator metres per 1e-7 degree of longitude (and of latitude at the equator). *)
let unit_m = 2. *. Float.pi *. Mercator.radius /. 360e7

module Grow_int = struct
  type t = { mutable a : int array; mutable n : int }

  let create () = { a = Array.make 64 0; n = 0 }

  let add t x =
    if t.n = Array.length t.a then begin
      let b = Array.make (2 * t.n) 0 in
      Array.blit t.a 0 b 0 t.n;
      t.a <- b
    end;
    t.a.(t.n) <- x;
    t.n <- t.n + 1

  let length t = t.n
  let last t = t.a.(t.n - 1)
  let to_array t = Array.sub t.a 0 t.n
end

let class_min_zoom c =
  List.fold_left (fun m (l : Style.layer) -> Float.min m l.paint.min_zoom) infinity Style.classes.(c).layers

let in_tier t c = class_min_zoom c < t.max_zoom

(* Classes whose features tile an area (the sea, cut on a grid): a small piece is not
   dropped, or the tiling would have holes. *)
let tiles c = Style.name c = "sea"

(* ---- The tier tables ---- *)

module Feature = struct
  let def = Table.define "render_tier"
  let cls = Table.int def "cls"
  let bucket = Table.int def "bucket"
  let osm_type = Table.string def "osm_type"
  let osm_id = Table.int def "osm_id"
  let piece = Table.int def "piece"
  let closed = Table.bool def "closed"
  let lons = Table.list def Type.int "lons"
  let lats = Table.list def Type.int "lats"
  let parts = Table.list def Type.int "parts"
  let polygons = Table.list def Type.int "polygons"
  let min_lon = Table.int def "min_lon"
  let min_lat = Table.int def "min_lat"
  let max_lon = Table.int def "max_lon"
  let max_lat = Table.int def "max_lat"
  let hilbert = Table.int def "hilbert"
end

(* ---- Sources: each feature table mapped to one schema ---- *)

let common ~cls ~bucket ~osm_type ~osm_id ~closed ~lons ~lats ~parts ~polygons ~box:(x0, y0, x1, y1) ~hilbert q =
  q
  |> Q.select
       [
         cls |> as_ "cls";
         bucket |> as_ "bucket";
         osm_type |> as_ "osm_type";
         osm_id |> as_ "osm_id";
         closed |> as_ "closed";
         lons |> as_ "lons";
         lats |> as_ "lats";
         parts |> as_ "parts";
         polygons |> as_ "polygons";
         x0 |> as_ "min_lon";
         y0 |> as_ "min_lat";
         x1 |> as_ "max_lon";
         y1 |> as_ "max_lat";
         hilbert |> as_ "hilbert";
       ]

let cls_col = col ~ty:Type.int "cls"

(* A table of areas (multipolygons): [cls] is the class of a row, -1 to leave it out. *)
let areas table ~cls ~osm_type ~osm_id ~lons ~lats ~rings ~polygons ~box ~hilbert =
  Q.scan table
  |> Q.with_column "cls" cls
  |> Q.filter E.(cls_col >= int 0)
  |> common ~cls:cls_col ~bucket:(E.int 0) ~osm_type ~osm_id ~closed:(E.bool true) ~lons ~lats ~parts:rings ~polygons ~box
       ~hilbert

(* A table of lines with the columns of Feature_tables.LINES, classified by its tags. *)
let lines (module M : F.LINES) table =
  let bucket =
    E.func "bucket" Type.int
      [ (Type.int, cls_col); (Type.(list string), M.tag_keys); (Type.(list string), M.tag_values) ]
      (fun c keys values -> Layering.bucket c (Rules.zip keys values))
  in
  let one_part = E.func1 "one_part" Type.(list int) Type.(list int) (fun l -> [ 0; List.length l ]) M.lons in
  let no_polygon = E.func1 "no_polygon" Type.(list int) Type.(list int) (fun _ -> [ 0 ]) M.lons in
  Q.scan table
  |> Q.with_column "cls" (Build.style_class Line M.tag_keys M.tag_values)
  |> Q.filter E.(cls_col >= int 0)
  |> common ~cls:cls_col ~bucket ~osm_type:(E.string "way") ~osm_id:M.osm_id ~closed:(E.bool false) ~lons:M.lons
       ~lats:M.lats ~parts:one_part ~polygons:no_polygon ~box:(M.min_lon, M.min_lat, M.max_lon, M.max_lat)
       ~hilbert:M.hilbert

let sources (t : Build.tables) =
  [
    areas t.polygons ~cls:(Build.style_class Area P.tag_keys P.tag_values) ~osm_type:P.osm_type ~osm_id:P.osm_id
      ~lons:P.lons ~lats:P.lats ~rings:P.rings ~polygons:P.polygons
      ~box:(P.min_lon, P.min_lat, P.max_lon, P.max_lat) ~hilbert:P.hilbert;
    lines (module F.Lines) t.lines;
    lines (module F.Coastlines) t.coastlines;
    areas t.sea ~cls:(Build.style_class Area F.Sea.tag_keys F.Sea.tag_values) ~osm_type:F.Sea.osm_type
      ~osm_id:F.Sea.osm_id ~lons:F.Sea.lons ~lats:F.Sea.lats ~rings:F.Sea.rings ~polygons:F.Sea.polygons
      ~box:(F.Sea.min_lon, F.Sea.min_lat, F.Sea.max_lon, F.Sea.max_lat) ~hilbert:F.Sea.hilbert;
  ]

let classified t = Q.union (sources t)

(* ---- The row function: simplify, drop, shatter ---- *)

let bounds xs ys =
  let n = Array.length xs in
  let x0 = ref max_int and y0 = ref max_int and x1 = ref min_int and y1 = ref min_int in
  for i = 0 to n - 1 do
    x0 := min !x0 xs.(i);
    x1 := max !x1 xs.(i);
    y0 := min !y0 ys.(i);
    y1 := max !y1 ys.(i)
  done;
  (!x0, !y0, !x1, !y1)

let deg v = float v *. 1e-7

type shape = bool * int array * int array * int array * int array

let of_multi_polygon (mp : Geom.Multi_polygon.t) : shape =
  let xs, ys = Geom.Coords.to_arrays mp.coords in
  (true, xs, ys, mp.rings, mp.polygons)

let of_multi_line (ml : Geom.Multi_line.t) : shape =
  let xs, ys = Geom.Coords.to_arrays ml.coords in
  (false, xs, ys, ml.parts, [| 0 |])

let multi_polygon xs ys parts polygons =
  { Geom.Multi_polygon.coords = Geom.Coords.of_arrays xs ys; rings = parts; polygons }

(* Simplification runs on projected coordinates, so that the tolerance is the same in
   every direction: [x] is the longitude (Mercator [x] in units of [unit_m]) and [y] the
   Mercator [y] in the same units. It selects vertices (indices), so the kept ones keep
   their exact coordinates; with [snap], they are then moved to the nearest point of a
   grid of [tolerance] units (the old renderer's surfaces.ml), consecutive duplicates
   removed. *)
let proj_y lat = int_of_float (Float.round (Mercator.y_of_lat (deg lat) /. unit_m))
let unproj_y y = int_of_float (Float.round (Mercator.lat_of_y (float y *. unit_m) *. 1e7))

let snap_to g v =
  let h = g / 2 in
  (if v + h >= 0 then (v + h) / g else -((-(v + h) + g - 1) / g)) * g

(* Projected area (shoelace, units squared) of vertices [a, a + n) of a ring. *)
let ring_area xs ys a n =
  let s = ref 0. in
  for i = 0 to n - 1 do
    let j = if i = n - 1 then 0 else i + 1 in
    s := !s +. ((float xs.(a + i) *. float ys.(a + j)) -. (float xs.(a + j) *. float ys.(a + i)))
  done;
  !s /. 2.

(* The kept vertices of one part, in projected coordinates: [None] if it vanishes. *)
let simplify_part ~tolerance ~snap ~ring px py =
  let c = Geom.Coords.of_arrays px py in
  let kept = if ring then Simplify.ring ~small:Drop ~tolerance c else Simplify.line ~tolerance c in
  let xs = Array.map (fun i -> px.(i)) kept and ys = Array.map (fun i -> py.(i)) kept in
  let xs, ys =
    if not snap then (xs, ys)
    else begin
      let g = max 1 (int_of_float tolerance) in
      let sx = Array.map (snap_to g) xs and sy = Array.map (snap_to g) ys in
      let ox = Grow_int.create () and oy = Grow_int.create () in
      Array.iteri
        (fun i x ->
          let n = Grow_int.length ox in
          if n = 0 || Grow_int.last ox <> x || Grow_int.last oy <> sy.(i) then begin
            Grow_int.add ox x;
            Grow_int.add oy sy.(i)
          end)
        sx;
      let xs = Grow_int.to_array ox and ys = Grow_int.to_array oy in
      let n = Array.length xs in
      if ring && n > 1 && xs.(0) = xs.(n - 1) && ys.(0) = ys.(n - 1) then (Array.sub xs 0 (n - 1), Array.sub ys 0 (n - 1))
      else (xs, ys)
    end
  in
  let n = Array.length xs in
  if ring then if n < 3 || ring_area xs ys 0 n = 0. then None else Some (xs, ys)
  else if n < 2 then None
  else Some (xs, ys)

let simplify ~tolerance ~snap ((closed, xs, ys, parts, polygons) : shape) : shape option =
  let py = Array.map proj_y ys in
  let ox = Grow_int.create () and oy = Grow_int.create () and oparts = Grow_int.create () in
  let opolys = Grow_int.create () in
  Grow_int.add oparts 0;
  Grow_int.add opolys 0;
  let part a e ~ring =
    simplify_part ~tolerance ~snap ~ring (Array.sub xs a (e - a)) (Array.sub py a (e - a))
  in
  let append (px, qy) =
    Array.iteri
      (fun i x ->
        Grow_int.add ox x;
        Grow_int.add oy (unproj_y qy.(i)))
      px;
    Grow_int.add oparts (Grow_int.length ox)
  in
  if closed then
    for p = 0 to Array.length polygons - 2 do
      let r0 = polygons.(p) and r1 = polygons.(p + 1) in
      if r1 > r0 then
        match part parts.(r0) parts.(r0 + 1) ~ring:true with
        | None -> ()
        | Some outer ->
            append outer;
            for k = r0 + 1 to r1 - 1 do
              Option.iter append (part parts.(k) parts.(k + 1) ~ring:true)
            done;
            Grow_int.add opolys (Grow_int.length oparts - 1)
    done
  else
    for k = 0 to Array.length parts - 2 do
      if parts.(k + 1) - parts.(k) >= 2 then Option.iter append (part parts.(k) parts.(k + 1) ~ring:false)
    done;
  if Grow_int.length oparts = 1 then None
  else
    Some
      ( closed,
        Grow_int.to_array ox,
        Grow_int.to_array oy,
        Grow_int.to_array oparts,
        if closed then Grow_int.to_array opolys else [| 0 |] )

(* Area of a multipolygon in projected units squared: outer rings minus holes. *)
let area ((_, xs, ys, parts, polygons) : shape) =
  let py = Array.map proj_y ys in
  let total = ref 0. in
  for p = 0 to Array.length polygons - 2 do
    for k = polygons.(p) to polygons.(p + 1) - 1 do
      let a = Float.abs (ring_area xs py parts.(k) (parts.(k + 1) - parts.(k))) in
      total := !total +. if k = polygons.(p) then a else -.a
    done
  done;
  !total

let floor_div a b = if a >= 0 then a / b else -(((-a) + b - 1) / b)

(* The pieces of a shape on the grid of [cell] units, or [None] when it lies in one cell. *)
let shatter ~cell ~outline_only ((closed, xs, ys, parts, polygons) : shape) : shape list option =
  let x0, y0, x1, y1 = bounds xs ys in
  let i0 = floor_div x0 cell and i1 = floor_div x1 cell and j0 = floor_div y0 cell and j1 = floor_div y1 cell in
  if i0 = i1 && j0 = j1 then None
  else begin
    let c = Geom.Coords.of_arrays xs ys in
    let mp = multi_polygon xs ys parts polygons in
    (* Rings of an outline-only class, as closed polylines. *)
    let closed_rings =
      if closed && outline_only then
        List.init (Array.length parts - 1) (fun k ->
            let a = parts.(k) and n = parts.(k + 1) - parts.(k) in
            Geom.Coords.of_arrays (Array.init (n + 1) (fun i -> xs.(a + (i mod n)))) (Array.init (n + 1) (fun i -> ys.(a + (i mod n)))))
      else []
    in
    let pieces = ref [] in
    for j = j0 to j1 do
      for i = i0 to i1 do
        let r = { Clip.xmin = i * cell; xmax = (i + 1) * cell; ymin = j * cell; ymax = (j + 1) * cell } in
        let b = Geom.Builder.create () in
        if closed && not outline_only then begin
          for p = 0 to Geom.Multi_polygon.num_polygons mp - 1 do
            ignore (Clip.polygon r (Geom.Multi_polygon.polygon mp p) b : bool)
          done;
          if Geom.Builder.num_polygons b > 0 then pieces := of_multi_polygon (Geom.Builder.multi_polygon b) :: !pieces
        end
        else begin
          if closed then List.iter (fun ring -> Clip.line r ring b) closed_rings
          else
            for k = 0 to Array.length parts - 2 do
              Clip.line r (Geom.Coords.sub c ~pos:parts.(k) ~len:(parts.(k + 1) - parts.(k))) b
            done;
          if Geom.Builder.num_parts b > 0 then pieces := of_multi_line (Geom.Builder.multi_line b) :: !pieces
        end
      done
    done;
    Some (List.rev !pieces)
  end

let transform tier ~cls ((closed, _, _, _, _) as shape : shape) =
  let fill = Style.has_fill cls and stroke = Style.has_stroke cls in
  let simplified =
    if tier.tolerance_px > 0. then simplify ~tolerance:(tolerance_m tier /. unit_m) ~snap:tier.snap shape
    else Some shape
  in
  let px = pixel_m tier.detail_zoom in
  let too_small ((_, xs, ys, _, _) as shape) =
    if closed && fill then
      tier.min_area_px > 0.
      && (not (tiles cls))
      && area shape *. unit_m *. unit_m < tier.min_area_px *. px *. px
    else
      let x0, y0, x1, y1 = bounds xs ys in
      let width = float (x1 - x0) *. unit_m and height = Mercator.y_of_lat (deg y1) -. Mercator.y_of_lat (deg y0) in
      tier.drop_px > 0. && Float.max width height < tier.drop_px *. px
  in
  match simplified with
  | None -> ([], false)
  | Some shape when too_small shape -> ([], false)
  | Some shape -> (
      if fill && stroke then ([ shape ], false)
      else
        let cell = int_of_float (Float.round (grid_m tier /. unit_m)) in
        match shatter ~cell ~outline_only:(not fill) shape with
        | None -> ([ shape ], false)
        | Some pieces -> (pieces, true))

(* ---- Building a tier table ---- *)

type stats = {
  input : int;
  dropped : int;
  shattered : int;
  rows : int;
  vertices_in : int;
  vertices_out : int;
  class_vertices : int array;
}

let ints = Type.(list int)

let build db tables ~index tier =
  let raw = Printf.sprintf "render/tier%d-pieces" index and path = Printf.sprintf "render/tier%d" index in
  let w = Db.Writer.create db raw Feature.def in
  let pending = ref [] and n_pending = ref 0 in
  let flush () =
    if !pending <> [] then begin
      let rows = List.rev !pending in
      let column f d = Table.values d (List.map f rows) in
      Db.Writer.add w
        [
          column (fun (c, _, _, _, _, _, _, _, _, _, _) -> c) Feature.cls;
          column (fun (_, b, _, _, _, _, _, _, _, _, _) -> b) Feature.bucket;
          column (fun (_, _, t, _, _, _, _, _, _, _, _) -> t) Feature.osm_type;
          column (fun (_, _, _, i, _, _, _, _, _, _, _) -> i) Feature.osm_id;
          column (fun (_, _, _, _, p, _, _, _, _, _, _) -> p) Feature.piece;
          column (fun (_, _, _, _, _, c, _, _, _, _, _) -> c) Feature.closed;
          column (fun (_, _, _, _, _, _, x, _, _, _, _) -> Array.to_list x) Feature.lons;
          column (fun (_, _, _, _, _, _, _, y, _, _, _) -> Array.to_list y) Feature.lats;
          column (fun (_, _, _, _, _, _, _, _, p, _, _) -> Array.to_list p) Feature.parts;
          column (fun (_, _, _, _, _, _, _, _, _, p, _) -> Array.to_list p) Feature.polygons;
          column (fun (_, _, _, _, _, _, _, _, _, _, (x0, _, _, _, _)) -> x0) Feature.min_lon;
          column (fun (_, _, _, _, _, _, _, _, _, _, (_, y0, _, _, _)) -> y0) Feature.min_lat;
          column (fun (_, _, _, _, _, _, _, _, _, _, (_, _, x1, _, _)) -> x1) Feature.max_lon;
          column (fun (_, _, _, _, _, _, _, _, _, _, (_, _, _, y1, _)) -> y1) Feature.max_lat;
          column (fun (_, _, _, _, _, _, _, _, _, _, (_, _, _, _, h)) -> h) Feature.hilbert;
        ];
      pending := [];
      n_pending := 0
    end
  in
  let class_vertices = Array.make Style.count 0 in
  let input = ref 0 and dropped = ref 0 and shattered = ref 0 and rows = ref 0 and v_in = ref 0 and v_out = ref 0 in
  let get r name ty = Row.get r (col ~ty name) in
  classified tables
  |> Q.filter (E.func1 "in_tier" Type.int Type.bool (in_tier tier) cls_col)
  |> Q.iter_rows (fun r ->
      let cls = get r "cls" Type.int and closed = get r "closed" Type.bool in
      let xs = Array.of_list (get r "lons" ints) and ys = Array.of_list (get r "lats" ints) in
      let parts = Array.of_list (get r "parts" ints) and polygons = Array.of_list (get r "polygons" ints) in
      incr input;
      v_in := !v_in + Array.length xs;
      let pieces, cut = transform tier ~cls (closed, xs, ys, parts, polygons) in
      if pieces = [] then incr dropped;
      let whole = not cut in
      if cut then incr shattered;
      List.iteri
        (fun k ((closed, xs, ys, parts, polygons) : shape) ->
          let x0, y0, x1, y1 = bounds xs ys in
          let h = Spatial.Hilbert.of_lon_lat ((x0 + x1) / 2) ((y0 + y1) / 2) in
          pending :=
            ( cls,
              get r "bucket" Type.int,
              get r "osm_type" Type.string,
              get r "osm_id" Type.int,
              (if whole then 0 else k + 1),
              closed,
              xs,
              ys,
              parts,
              polygons,
              (x0, y0, x1, y1, h) )
            :: !pending;
          incr n_pending;
          incr rows;
          v_out := !v_out + Array.length xs;
          class_vertices.(cls) <- class_vertices.(cls) + Array.length xs;
          if !n_pending >= 4096 then flush ())
        pieces);
  flush ();
  Db.Writer.commit w;
  let pieces = Db.table db raw ~def:Feature.def in
  Db.materialize db path (Q.scan pieces |> Q.order_by [ Feature.hilbert; Feature.osm_type; Feature.osm_id; Feature.piece ]);
  Db.drop db raw;
  ( Db.table db path ~def:Feature.def,
    {
      input = !input;
      dropped = !dropped;
      shattered = !shattered;
      rows = !rows;
      vertices_in = !v_in;
      vertices_out = !v_out;
      class_vertices;
    } )
