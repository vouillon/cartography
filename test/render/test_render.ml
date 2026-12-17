(* M6a map pack: format round trip and corruption, Mercator, and on the data files
   (missing ones print SKIP): index bounds, style table consistency, and conservation of
   area through triangulation and the pack.

   Area: per fill class, the signed area of the triangles stored in the pack equals the
   signed shoelace area of the rings of the classified polygons, both on the same
   float32-rounded projected coordinates (outer rings counter-clockwise, holes clockwise,
   Mercator preserving orientation). Polygons the triangulation covers only partly
   (degenerate input, reported in [diagnostics]) are listed one by one. *)

open Engine
open Map_format
module F = Osm_geometry.Feature_tables
module Build = Osm_render.Build
module Style = Osm_render.Style

let failures = ref 0

let check name ok detail =
  if ok then Printf.printf "ok   %s\n%!" name
  else begin
    incr failures;
    Printf.printf "FAIL %s: %s\n%!" name detail
  end

(* ---- Format, synthetic ---- *)

let f32 l =
  Bigarray.Array1.of_array Bigarray.float32 Bigarray.c_layout (Array.of_list l)

let i32 l =
  Bigarray.Array1.of_array Bigarray.int32 Bigarray.c_layout
    (Array.of_list (List.map Int32.of_int l))

let synthetic () : Map_pack.t =
  let paint =
    {
      Map_pack.colour = { r = 0.5; g = 0.25; b = 1.; a = 1. };
      width = { metres = 3.; min_px = 1.; max_px = 9. };
      extra_px = 2.;
      min_zoom = 12.;
      fade_zoom = 12.5;
      dash = None;
      pattern = None;
      offset = None;
    }
  in
  {
    frame =
      {
        origin_x = 826_000.;
        origin_y = 5_423_000.;
        min_x = -1.5;
        min_y = -2.;
        max_x = 3.;
        max_y = 4.;
        units_per_metre = 1.38;
      };
    background = { r = 0.9; g = 0.9; b = 0.9; a = 1. };
    classes = [| "a"; "b" |];
    batches =
      [|
        {
          cls = 0;
          kind = Triangles;
          pass = Fill;
          z = 1;
          first = 0;
          count = 3;
          paint;
        };
        {
          cls = 1;
          kind = Segments;
          pass = Casing;
          z = 2;
          first = 0;
          count = 4;
          paint;
        };
        {
          cls = 1;
          kind = Segments;
          pass = Inline;
          z = 3;
          first = 0;
          count = 4;
          paint;
        };
      |];
    fill_xy = f32 [ 0.; 0.; 1.; 0.; 0.; 1. ];
    fill_idx = i32 [ 0; 1; 2 ];
    line_xy = f32 [ 0.; 0.; 1.; 1.; 2.; 0.; Map_pack.break; Map_pack.break ];
  }

let round32 x = Int32.float_of_bits (Int32.bits_of_float x)

(* Colours and paints are stored as float32. *)
let colour32 (c : Map_pack.colour) =
  {
    Map_pack.r = round32 c.r;
    g = round32 c.g;
    b = round32 c.b;
    a = round32 c.a;
  }

let batch32 (b : Map_pack.batch) =
  let p = b.paint in
  {
    b with
    paint =
      {
        colour = colour32 p.colour;
        width =
          {
            metres = round32 p.width.metres;
            min_px = round32 p.width.min_px;
            max_px = round32 p.width.max_px;
          };
        extra_px = round32 p.extra_px;
        min_zoom = round32 p.min_zoom;
        fade_zoom = round32 p.fade_zoom;
        dash = p.dash;
        pattern = p.pattern;
        offset = p.offset;
      };
  }

let same_pack (a : Map_pack.t) (b : Map_pack.t) =
  let arr x = Array.init (Bigarray.Array1.dim x) (Bigarray.Array1.get x) in
  a.frame = b.frame
  && colour32 a.background = b.background
  && a.classes = b.classes
  && Array.map batch32 a.batches = b.batches
  && arr a.fill_xy = arr b.fill_xy
  && arr a.fill_idx = arr b.fill_idx
  && arr a.line_xy = arr b.line_xy

let read_bytes b =
  Map_pack.read (Container.source_of_string (Bytes.to_string b))

let raises f =
  match f () with _ -> false | exception Container.Format_error _ -> true

let test_format () =
  let p = synthetic () in
  let b = Map_pack.to_bytes p in
  let q = read_bytes b in
  check "round trip (synthetic)" (same_pack p q) "differs";
  check "rewrite is identical"
    (Bytes.equal b (Map_pack.to_bytes q))
    "bytes differ";
  check "payloads aligned on 64"
    (List.for_all
       (fun (e : Container.entry) -> e.offset mod 64 = 0)
       (Container.entries
          (Container.read ~magic:Map_pack.magic ~version:Map_pack.version
             (Container.source_of_string (Bytes.to_string b)))))
    "misaligned";
  check "truncated file rejected"
    (raises (fun () -> read_bytes (Bytes.sub b 0 (Bytes.length b - 1))))
    "accepted";
  check "bad magic rejected"
    (raises (fun () ->
         let c = Bytes.copy b in
         Bytes.set c 0 'X';
         read_bytes c))
    "accepted";
  check "index out of bounds rejected"
    (raises (fun () ->
         read_bytes (Map_pack.to_bytes { p with fill_idx = i32 [ 0; 1; 3 ] })))
    "accepted";
  check "batch out of range rejected"
    (raises (fun () ->
         read_bytes
           (Map_pack.to_bytes
              { p with batches = [| { (p.batches.(1)) with count = 5 } |] })))
    "accepted";
  check "segments skip break points"
    (Map_pack.segments p = 2)
    (string_of_int (Map_pack.segments p));
  let lon = 7.4246 and lat = 43.7384 in
  let x = Mercator.x_of_lon lon and y = Mercator.y_of_lat lat in
  check "Mercator inverse"
    (Float.abs (Mercator.lon_of_x x -. lon) < 1e-12
    && Float.abs (Mercator.lat_of_y y -. lat) < 1e-12)
    "not inverse";
  (* EPSG:3857 bounds: the world is +-20037508.342789244 m, square up to +-85.0511287798. *)
  let edge = 20_037_508.342789244 in
  check "Mercator bounds"
    (Float.abs (Mercator.x_of_lon 180. -. edge) < 1e-6
    && Float.abs (Mercator.y_of_lat 85.0511287798 -. edge) < 1e-2
    && Float.abs (Mercator.y_of_lat 90. -. edge) < 1e-6
    && Float.abs (Mercator.y_of_lat (-90.) +. edge) < 1e-6
    && Float.is_finite (Mercator.units_per_metre (-90.))
    && Mercator.x_of_lon 0. = 0.
    && Float.abs (Mercator.y_of_lat 0.) < 1e-9)
    (Printf.sprintf "%.6f %.6f" (Mercator.x_of_lon 180.)
       (Mercator.y_of_lat 85.0511287798));
  check "zoom scale"
    (Float.abs
       ((Mercator.pixels_per_unit ~zoom:0. *. 2. *. Float.pi *. Mercator.radius)
       -. 256.)
    < 1e-9)
    ""

(* ---- On an extract ---- *)

let shoelace xs ys a b =
  (* Ring of vertices a .. b-1, closing edge included. *)
  let s = ref 0. in
  for i = a to b - 1 do
    let j = if i = b - 1 then a else i + 1 in
    s := !s +. ((xs.(i) *. ys.(j)) -. (xs.(j) *. ys.(i)))
  done;
  !s /. 2.

let tri_area (xy : Container.float32s) i j k =
  let x n = xy.{2 * n} and y n = xy.{(2 * n) + 1} in
  ((x j -. x i) *. (y k -. y i)) -. ((x k -. x i) *. (y j -. y i)) |> fun d ->
  d /. 2.

let test_extract pbf =
  let name = Filename.basename pbf in
  let work = Filename.temp_dir "osm-ng-render-test-" "" in
  Fun.protect ~finally:(fun () ->
      ignore (Sys.command (Printf.sprintf "rm -rf %s" (Filename.quote work))))
  @@ fun () ->
  let c0 = Sys.time () in
  let db = Db.create (Filename.concat work "db") in
  ignore (Osm_base.load db pbf : Osm_base.stats);
  let r = Osm_geometry.Assemble.(run in_memory (base_of_db db)) in
  let tables =
    {
      Build.polygons = r.polygons;
      lines = r.lines;
      coastlines = r.coastlines;
      sea = r.sea;
      points = r.points;
    }
  in
  let pack, stats = Build.pack tables in
  let bytes = Map_pack.to_bytes pack in
  let p = read_bytes bytes in
  Printf.printf
    "\n=== %s: %d bytes, %d triangles, %d segments, %d batches (%.1f s CPU)\n%!"
    name (Bytes.length bytes) stats.triangles stats.segments stats.batches
    (Sys.time () -. c0);
  check (name ^ ": round trip") (same_pack pack p) "differs";
  (* Map_pack.read checked the bounds; check them again explicitly. *)
  let nv = Bigarray.Array1.dim p.fill_xy / 2 in
  let max_idx = ref (-1) in
  Bigarray.Array1.(
    for i = 0 to dim p.fill_idx - 1 do
      max_idx := max !max_idx (Int32.to_int p.fill_idx.{i})
    done);
  check
    (name ^ ": indices within vertices")
    (!max_idx < nv)
    (Printf.sprintf "%d >= %d" !max_idx nv);
  (* Style table: one batch per layer of each class, with its paint; sorted by z. *)
  let expected =
    Array.to_list Style.classes
    |> List.mapi (fun c (cls : Style.style_class) ->
        List.map (fun (l : Style.layer) -> (c, l)) (Style.undashed cls.layers))
    |> List.concat
    |> List.filter (fun (_, (l : Style.layer)) -> l.pass <> Arrows)
  in
  let r32 (q : Map_pack.paint) =
    let c = q.colour and w = q.width in
    List.map round32
      [
        c.r;
        c.g;
        c.b;
        c.a;
        w.metres;
        w.min_px;
        w.max_px;
        q.extra_px;
        q.min_zoom;
        q.fade_zoom;
      ]
  in
  let found =
    List.for_all
      (fun (c, (l : Style.layer)) ->
        List.length
          (List.filter
             (fun (b : Map_pack.batch) ->
               b.cls = c && b.pass = l.pass && b.z = l.z
               && r32 b.paint = r32 l.paint)
             (Array.to_list p.batches))
        = 1)
      expected
  in
  check
    (name ^ ": batches are the style table")
    (found && List.length expected = Array.length p.batches)
    "mismatch";
  check (name ^ ": class names")
    (p.classes = Array.map (fun (c : Style.style_class) -> c.name) Style.classes)
    "";
  (* Line ranges: each class range starts on a point and ends right after a break. *)
  let lines_ok =
    Array.for_all
      (fun (b : Map_pack.batch) ->
        b.kind = Triangles || b.count = 0
        || (not (Map_pack.is_break p.line_xy.{2 * b.first}))
           && Map_pack.is_break p.line_xy.{2 * (b.first + b.count - 1)}
           && (b.first = 0 || Map_pack.is_break p.line_xy.{2 * (b.first - 1)}))
      p.batches
  in
  check (name ^ ": line ranges end on breaks") lines_ok "a range cuts a line";
  (* Area conservation, per class, walking the fill query in pack order. *)
  let n = Style.count in
  let pack_area = Array.make n 0. and table_area = Array.make n 0. in
  (* The signed sum alone is nearly an identity of ear clipping (each ear removes its own
     signed area): the absolute sum and the clockwise or flat triangles detect flipped
     or overlapping triangles. *)
  let abs_area = Array.make n 0. and negative = ref 0 and flat = ref 0 in
  Array.iter
    (fun (b : Map_pack.batch) ->
      if b.kind = Triangles then
        for t = 0 to (b.count / 3) - 1 do
          let k = b.first + (3 * t) in
          let v i = Int32.to_int p.fill_idx.{k + i} in
          let a = tri_area p.fill_xy (v 0) (v 1) (v 2) in
          pack_area.(b.cls) <- pack_area.(b.cls) +. a;
          abs_area.(b.cls) <- abs_area.(b.cls) +. Float.abs a;
          if a < 0. then incr negative else if a = 0. then incr flat
        done)
    p.batches;
  Printf.printf
    "     triangles in pack coordinates: %d clockwise, %d flat (of %d)\n"
    !negative !flat (Map_pack.triangles p);
  let partial = ref [] and vbase = ref 0 and ibase = ref 0 in
  let diag = Hashtbl.create 16 and shapes = Hashtbl.create 16 in
  Q.scan r.polygons
  |> Q.iter_rows (fun row ->
      let key =
        (Row.get row F.Polygons.osm_type, Row.get row F.Polygons.osm_id)
      in
      Hashtbl.replace diag key (Row.get row F.Polygons.diagnostics);
      Hashtbl.replace shapes key
        F.Polygons.
          ( Row.get row lons,
            Row.get row lats,
            Row.get row rings,
            Row.get row polygons ));
  (* Clockwise triangles of a polygon on its integer coordinates (exact), as triangulated
     by the build: there, a clockwise triangle is an error of the triangulation, not of
     the projection or of the float32 rounding. *)
  let clockwise_in_degrees key =
    let lons, lats, rings, polygons = Hashtbl.find shapes key in
    let x = Array.of_list lons and y = Array.of_list lats in
    let rec count acc = function
      | i :: j :: k :: rest ->
          let c =
            ((x.(j) - x.(i)) * (y.(k) - y.(i)))
            - ((x.(k) - x.(i)) * (y.(j) - y.(i)))
          in
          count (if c < 0 then acc + 1 else acc) rest
      | _ -> acc
    in
    count 0 (Build.triangles lons lats rings polygons)
  in
  let fills = Build.fills tables ~frame:p.frame in
  Q.iter_rows
    (fun row ->
      let c = Row.get row (col ~ty:Type.int "style_class") in
      let xs =
        Array.of_list
          (List.map round32 (Row.get row (col ~ty:Type.(list float) "xs")))
      in
      let ys =
        Array.of_list
          (List.map round32 (Row.get row (col ~ty:Type.(list float) "ys")))
      in
      let rings = Array.of_list (Row.get row F.Polygons.rings) in
      let ntri =
        List.length (Row.get row (col ~ty:Type.(list int) "triangles")) / 3
      in
      let a = ref 0. in
      for k = 0 to Array.length rings - 2 do
        a := !a +. shoelace xs ys rings.(k) rings.(k + 1)
      done;
      table_area.(c) <- table_area.(c) +. !a;
      (* The same polygon in the pack: its vertices and triangles are the next ones. *)
      let t = ref 0. and tabs = ref 0. in
      for i = 0 to ntri - 1 do
        let v j = Int32.to_int p.fill_idx.{!ibase + (3 * i) + j} in
        let x = tri_area p.fill_xy (v 0) (v 1) (v 2) in
        t := !t +. x;
        tabs := !tabs +. Float.abs x
      done;
      let tol = (1e-6 *. Float.abs !a) +. 1e-3 in
      if Float.abs (!t -. !a) > tol || Float.abs (!tabs -. !a) > tol then
        partial :=
          ( Row.get row F.Polygons.osm_type,
            Row.get row F.Polygons.osm_id,
            Style.name c,
            !a,
            !t,
            !tabs )
          :: !partial;
      vbase := !vbase + Array.length xs;
      ibase := !ibase + (3 * ntri))
    fills;
  check
    (name ^ ": fill query and pack agree on sizes")
    (!vbase = nv && !ibase = Bigarray.Array1.dim p.fill_idx)
    (Printf.sprintf "%d/%d vertices, %d/%d indices" !vbase nv !ibase
       (Bigarray.Array1.dim p.fill_idx));
  let partial = List.rev !partial in
  (* A polygon whose triangles' signed areas add up but whose absolute areas do not, with
     no clockwise triangle in degrees: slivers flipped by the projection and the float32
     rounding of the pack (a few millimetres), not a triangulation error. *)
  let slivers, partial =
    List.partition
      (fun (ty, id, _, a, t, tabs) ->
        Float.abs (t -. a) <= (1e-6 *. Float.abs a) +. 1e-3
        && clockwise_in_degrees (ty, id) = 0
        && tabs -. a < (1e-6 *. Float.abs a) +. 1.)
      partial
  in
  let undiagnosed =
    List.filter
      (fun (ty, id, _, _, _, _) -> Hashtbl.find_opt diag (ty, id) = Some "")
      partial
  in
  List.iter
    (fun (ty, id, cls, a, t, tabs) ->
      Printf.printf
        "     partly covered or overlapping: %s %d (%s) %.3f m2 (absolute \
         %.3f) of %.3f m2, diagnostics: %s\n"
        ty id cls t tabs a
        (Option.value ~default:"?" (Hashtbl.find_opt diag (ty, id))))
    partial;
  let sliver_excess =
    List.fold_left
      (fun acc (_, _, _, a, _, tabs) -> acc +. (tabs -. a))
      0. slivers
  in
  Printf.printf
    "     %d polygons with slivers flipped by projection and rounding \
     (absolute excess %.4f m2)\n"
    (List.length slivers) sliver_excess;
  check
    (name ^ ": every polygon without diagnostics is triangulated exactly")
    (undiagnosed = [])
    (Printf.sprintf "%d polygons" (List.length undiagnosed));
  let lost =
    List.fold_left (fun acc (_, _, _, a, t, _) -> acc +. (a -. t)) 0. partial
  in
  let lost_abs =
    List.fold_left
      (fun acc (_, _, _, a, _, tabs) -> acc +. (a -. tabs))
      0. partial
  in
  let worst = ref 0. in
  for c = 0 to n - 1 do
    if table_area.(c) > 0. then begin
      let rel = (pack_area.(c) -. table_area.(c)) /. table_area.(c) in
      worst := Float.max !worst (Float.abs rel);
      Printf.printf
        "     %-16s table %14.1f  pack %14.1f  rel %+.1e  |pack| rel %+.1e  \
         (Mercator m2)\n"
        (Style.name c) table_area.(c) pack_area.(c) rel
        ((abs_area.(c) -. table_area.(c)) /. table_area.(c))
    end
  done;
  let total_t = Array.fold_left ( +. ) 0. table_area
  and total_p = Array.fold_left ( +. ) 0. pack_area in
  let total_abs = Array.fold_left ( +. ) 0. abs_area in
  check
    (name ^ ": area conserved, up to the listed polygons")
    (Float.abs (total_t -. total_p -. lost) <= 1e-6 *. total_t)
    (Printf.sprintf "table %.1f pack %.1f listed %.1f" total_t total_p lost);
  check
    (name ^ ": no overlap (absolute area conserved), up to the listed polygons")
    (Float.abs (total_t -. total_abs -. lost_abs) <= 1e-6 *. total_t)
    (Printf.sprintf "table %.1f |pack| %.1f listed %.1f" total_t total_abs
       lost_abs)

let () =
  test_format ();
  Array.iteri
    (fun i pbf ->
      if i > 0 then
        if Sys.file_exists pbf then test_extract pbf
        else Printf.printf "SKIP %s: missing\n" pbf)
    Sys.argv;
  if !failures > 0 then begin
    Printf.printf "%d failures\n" !failures;
    exit 1
  end
