(* M6c: the two-bit triangle codec (Map_format.Tri_codec) on its own: fixed cases (holes,
   pinches, apart components, a vertex inside), QCheck random polygons triangulated by
   Spatial_geom.Triangulate (stars with holes, collinear inserts, holes touching each other
   and the outer ring, garbage), malformed streams. A coded feature must decode to the
   same triangles as a set, each wound the same way (so the same area, exactly); a feature
   the codec rejects is stored as explicit indices, which must decode as given. Counts of
   the fallbacks by reason are printed. The extracts are checked in test_chunks (decoded
   triangles = a triangulation computed again from the tier tables). *)

module Tri_codec = Map_format.Tri_codec
module Map_chunk = Map_format.Map_chunk
module Container = Map_format.Container
module Geom = Spatial_geom.Geom
module Triangulate = Spatial_geom.Triangulate
module P = Spatial_geom.Predicates
module Gen = Geom_gen

let failures = ref 0

let check name ok detail =
  if ok then Printf.printf "ok   %s\n%!" name
  else begin
    incr failures;
    Printf.printf "FAIL %s: %s\n%!" name detail
  end

(* ---- A chunk of one group of features (fill only, no break points) ---- *)

let i32 a =
  Bigarray.Array1.of_array Bigarray.int32 Bigarray.c_layout
    (Array.map Int32.of_int a)

(* [features]: (points, triangles over them); points are placed at x = index. *)
let chunk_of (features : (int * int array) list) : Map_chunk.t =
  let w = Tri_codec.writer () in
  let np = List.fold_left (fun a (n, _) -> a + n) 0 features in
  let nt = List.fold_left (fun a (_, t) -> a + Array.length t) 0 features in
  let first = ref 0 and fp = ref [] in
  List.iter
    (fun (n, tris) ->
      fp := !first :: !fp;
      first := !first + n;
      ignore (Tri_codec.add_feature w tris : Tri_codec.failure option))
    features;
  {
    tier = 0;
    origin_x = 0.;
    origin_y = 0.;
    box = Map_chunk.empty_box;
    points =
      Bigarray.Array1.of_array Bigarray.float32 Bigarray.c_layout
        (Array.init (2 * np) float);
    groups =
      (if nt = 0 then [||]
       else
         [|
           {
             cls = 1;
             bucket = 0;
             point_first = 0;
             point_count = np;
             index_first = 0;
             index_count = nt;
             feature_first = 0;
             feature_count = List.length features;
           };
         |]);
    coded = { topology = Tri_codec.topology w; bits = Tri_codec.bits w };
    feat_point = i32 (Array.of_list (List.rev !fp));
    feat_info =
      Bigarray.Array1.of_array Bigarray.int32 Bigarray.c_layout
        (Array.of_list
           (List.map
              (fun _ ->
                Map_chunk.info ~cls:1 ~bucket:0 ~osm_type:Way ~piece:false)
              features));
    feat_id =
      Bigarray.Array1.of_array Bigarray.float64 Bigarray.c_layout
        (Array.of_list (List.map (fun _ -> 1.) features));
  }

let decoded c =
  let b = Tri_codec.decode_bytes c in
  if Map_chunk.points c > Map_chunk.max_u16_points then
    Array.init
      (Bytes.length b / 4)
      (fun i -> Int32.to_int (Bytes.get_int32_le b (4 * i)))
  else Array.init (Bytes.length b / 2) (fun i -> Bytes.get_uint16_le b (2 * i))

(* Triangles as a sorted list of triples, each from its smallest point. *)
let normalise tris =
  List.init
    (Array.length tris / 3)
    (fun t ->
      let a = tris.(3 * t)
      and b = tris.((3 * t) + 1)
      and c = tris.((3 * t) + 2) in
      if a <= b && a <= c then (a, b, c)
      else if b <= c then (b, c, a)
      else (c, a, b))
  |> List.sort compare

let offset k = Array.map (fun v -> v + k)

(* Round trip of features through a chunk: same triangles, per feature, with each
   feature's points shifted to its place. *)
let round_trip features =
  let c = chunk_of features in
  Map_chunk.check c;
  let back = decoded c in
  let expected, _ =
    List.fold_left
      (fun (acc, k) (n, t) -> (Array.append acc (offset k t), k + n))
      ([||], 0) features
  in
  normalise back = normalise expected

let pp_tris t =
  String.concat " "
    (List.map
       (fun (a, b, c) -> Printf.sprintf "(%d,%d,%d)" a b c)
       (normalise t))

(* ---- Fixed cases ---- *)

let tris l = Array.of_list (List.concat_map (fun (a, b, c) -> [ a; b; c ]) l)

let fixed () =
  let square = tris [ (0, 1, 2); (0, 2, 3) ] in
  let annulus =
    tris
      [
        (0, 1, 5);
        (0, 5, 4);
        (1, 2, 6);
        (1, 6, 5);
        (2, 3, 7);
        (2, 7, 6);
        (3, 0, 4);
        (3, 4, 7);
      ]
  in
  let apart = tris [ (0, 1, 2); (3, 4, 5) ] in
  let bowtie = tris [ (0, 1, 2); (2, 3, 4) ] in
  (* The points of a ring stored backwards, and a vertex the triangulation skipped. *)
  let backwards = tris [ (3, 2, 1); (3, 1, 0) ]
  and skipped = tris [ (0, 1, 3); (1, 2, 3); (3, 4, 0) ] in
  let skipped = Array.map (fun v -> if v >= 3 then v + 1 else v) skipped in
  let fan = tris [ (0, 1, 4); (1, 2, 4); (2, 3, 4); (3, 0, 4) ] in
  let coded name t =
    match Tri_codec.encode_feature t with
    | Ok _ ->
        check
          (name ^ ": coded, round trip")
          (round_trip [ (1 + Array.fold_left max 0 t, t) ])
          (pp_tris t)
    | Error f -> check (name ^ ": coded") false (Tri_codec.failure_name f)
  in
  coded "square" square;
  coded "annulus (cut along one edge)" annulus;
  coded "two triangles apart (two components)" apart;
  coded "bowtie (a pinch)" bowtie;
  coded "a ring stored backwards" backwards;
  coded "a point in no triangle" skipped;
  check "a vertex inside: refused"
    (Tri_codec.encode_feature fan = Error Interior_vertex)
    "";
  check "overlapping triangles: refused"
    (Tri_codec.encode_feature (tris [ (0, 1, 2); (0, 1, 3) ])
    = Error Shared_edge)
    "";
  check "a repeated vertex: refused"
    (Tri_codec.encode_feature (tris [ (0, 1, 1) ]) = Error Repeated_vertex)
    "";
  check "explicit fallback decodes as given"
    (round_trip [ (5, fan); (4, square); (3, [||]); (8, annulus) ])
    "";
  let w = Tri_codec.writer () in
  check "add_feature reports the fallback"
    (Tri_codec.add_feature w fan = Some Interior_vertex)
    ""

(* ---- Random polygons ---- *)

let stats = Hashtbl.create 16

let count gen what =
  let k = (gen, what) in
  Hashtbl.replace stats k
    (1 + Option.value ~default:0 (Hashtbl.find_opt stats k))

let area2 xs ys t =
  let s = ref 0 in
  for i = 0 to (Array.length t / 3) - 1 do
    let a = t.(3 * i) and b = t.((3 * i) + 1) and c = t.((3 * i) + 2) in
    s :=
      !s
      + (((xs.(b) - xs.(a)) * (ys.(c) - ys.(a)))
        - ((xs.(c) - xs.(a)) * (ys.(b) - ys.(a))))
  done;
  !s

(* Triangulate, code, decode: the triangles come back (with their areas). *)
let check_rings gen rings =
  let rings = List.filter (fun r -> r <> []) rings in
  if rings = [] then true
  else
    let p = Geom.Polygon.of_lists rings in
    let t = Triangulate.indices p in
    if Array.length t = 0 then (
      count gen "no triangle";
      true)
    else begin
      let n = Geom.Coords.length p.coords in
      let xs = Array.init n (Geom.Coords.x p.coords)
      and ys = Array.init n (Geom.Coords.y p.coords) in
      let c = chunk_of [ (n, t) ] in
      let w = Tri_codec.writer () in
      (match Tri_codec.add_feature w t with
      | None -> count gen "coded"
      | Some f -> count gen (Tri_codec.failure_name f));
      match decoded c with
      | back ->
          let same =
            normalise back = normalise t && area2 xs ys back = area2 xs ys t
          in
          if not same then
            Printf.printf "     %s: differs: %s\n" gen (pp_tris t);
          same
      | exception Container.Format_error e ->
          Printf.printf "     %s: %s on %s\n" gen e (pp_tris t);
          false
    end

let with_collinear_points rings =
  List.map
    (fun r ->
      let a = Array.of_list r in
      let n = Array.length a in
      List.concat
        (List.init n (fun i ->
             let x1, y1 = a.(i) and x2, y2 = a.((i + 1) mod n) in
             if (x1 + x2) mod 2 = 0 && (y1 + y2) mod 2 = 0 then
               [ (x1, y1); ((x1 + x2) / 2, (y1 + y2) / 2) ]
             else [ (x1, y1) ])))
    rings

let sq x0 y0 s = [ (x0, y0); (x0 + s, y0); (x0 + s, y0 + s); (x0, y0 + s) ]

(* Holes touching the outer ring or each other at vertices and along edges. *)
let touching st =
  let s = 4 * Gen.int_in st 5 50 in
  let k = Gen.int_in st 0 5 in
  let outer = sq 0 0 (4 * s) in
  let holes =
    match k with
    | 0 -> [ [ (0, 0); (s, 2 * s); (2 * s, s) ] ]
    | 1 -> [ [ (2 * s, 0); (3 * s, s); (s, s) ] ]
    | 2 -> [ sq s s s; sq (2 * s) s s ]
    | 3 -> [ sq s s s; sq (2 * s) (2 * s) s ]
    | 4 -> [ sq 0 s s; sq s (2 * s) s; sq (2 * s) s s ]
    | _ -> [ List.rev (sq s s (2 * s)); sq s s s ]
  in
  outer :: List.map List.rev holes

let garbage st =
  let n = Gen.int_in st 0 60 and range = Gen.int_in st 0 20 in
  let ring m =
    List.init m (fun _ -> (Gen.int_in st 0 range, Gen.int_in st 0 range))
  in
  ring n :: List.init (Gen.int_in st 0 3) (fun _ -> ring (Gen.int_in st 0 10))

let pp_rings rs =
  String.concat " | "
    (List.map
       (fun r ->
         String.concat " "
           (List.map (fun (x, y) -> Printf.sprintf "(%d,%d)" x y) r))
       rs)

let prop ~count name gen =
  QCheck.Test.make ~name ~count
    (QCheck.make ~print:pp_rings gen)
    (check_rings name)

let random_tests =
  [
    prop ~count:2000 "stars with holes" (fun st ->
        Gen.simple_polygon st ~size:(Gen.int_in st 200 1_000_000) ~max_holes:6);
    prop ~count:1000 "collinear inserts" (fun st ->
        List.map
          (fun r -> List.map (fun (x, y) -> (2 * x, 2 * y)) r)
          (Gen.simple_polygon st ~size:(Gen.int_in st 200 100_000) ~max_holes:3)
        |> with_collinear_points);
    prop ~count:500 "touching holes" touching;
    (* Walks longer than the decoder's first buffers (256). *)
    prop ~count:50 "large rings" (fun st ->
        let outer =
          Gen.wobbly st ~cx:0 ~cy:0 ~r:10_000_000 ~n:(Gen.int_in st 300 5000)
        in
        let holes =
          List.init (Gen.int_in st 0 3) (fun k ->
              List.rev
                (Gen.star st ~cx:(k * 2_000_000) ~cy:0 ~rmin:300_000
                   ~rmax:600_000 ~n:(Gen.int_in st 8 400)))
        in
        outer :: holes);
    prop ~count:2000 "garbage" garbage;
  ]

(* ---- Malformed streams ---- *)

let malformed () =
  let st = Random.State.make [| 7 |] in
  let base =
    List.init 20 (fun _ ->
        let rings =
          Gen.simple_polygon st ~size:(Gen.int_in st 200 100_000) ~max_holes:3
        in
        let p = Geom.Polygon.of_lists rings in
        (Geom.Coords.length p.coords, Triangulate.indices p))
  in
  let c = chunk_of base in
  let coded = c.coded in
  let crashes = ref 0
  and rejected = ref 0
  and accepted = ref 0
  and out_of_bounds = ref 0 in
  let np = Map_chunk.points c in
  let try_ c =
    match decoded c with
    | back ->
        incr accepted;
        if Array.exists (fun v -> v < 0 || v >= np) back then incr out_of_bounds
    | exception Container.Format_error _ -> incr rejected
    | exception e ->
        incr crashes;
        if !crashes <= 3 then
          Printf.printf "     crash: %s\n" (Printexc.to_string e)
  in
  let mutate s =
    let b = Bytes.of_string s in
    if Bytes.length b > 0 then
      for _ = 1 to 1 + Random.State.int st 3 do
        Bytes.set b
          (Random.State.int st (Bytes.length b))
          (Char.chr (Random.State.int st 256))
      done;
    Bytes.to_string b
  in
  for i = 1 to 3000 do
    let topology, bits =
      match i mod 4 with
      | 0 -> (mutate coded.topology, coded.bits)
      | 1 -> (coded.topology, mutate coded.bits)
      | 2 ->
          ( String.sub coded.topology 0
              (Random.State.int st (String.length coded.topology)),
            coded.bits )
      | _ ->
          ( coded.topology,
            String.sub coded.bits 0
              (Random.State.int st (max 1 (String.length coded.bits))) )
    in
    try_ { c with coded = { topology; bits } }
  done;
  (* Group counts that do not match. *)
  let g = c.groups.(0) in
  try_ { c with groups = [| { g with index_count = g.index_count + 3 } |] };
  try_ { c with groups = [| { g with index_count = g.index_count - 3 } |] };
  try_ { c with coded = { topology = ""; bits = "" } };
  Printf.printf
    "     malformed streams: %d rejected, %d accepted (all indices in bounds: \
     %b)\n"
    !rejected !accepted (!out_of_bounds = 0);
  check "malformed streams: Format_error or indices in bounds, never a crash"
    (!crashes = 0 && !out_of_bounds = 0)
    (Printf.sprintf "%d crashes, %d out of bounds" !crashes !out_of_bounds)

let () =
  fixed ();
  let code =
    QCheck_base_runner.run_tests ~verbose:false
      ~rand:(Random.State.make [| 11 |])
      random_tests
  in
  if code <> 0 then incr failures;
  let gens =
    List.sort_uniq compare
      (Hashtbl.fold (fun (g, _) _ acc -> g :: acc) stats [])
  in
  List.iter
    (fun g ->
      let l =
        Hashtbl.fold
          (fun (g', w) n acc -> if g' = g then (w, n) :: acc else acc)
          stats []
        |> List.sort compare
      in
      Printf.printf "     %s: %s\n" g
        (String.concat ", "
           (List.map (fun (w, n) -> Printf.sprintf "%s %d" w n) l)))
    gens;
  malformed ();
  if !failures > 0 then begin
    Printf.printf "%d failures\n" !failures;
    exit 1
  end
