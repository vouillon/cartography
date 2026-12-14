(* Timing of the geometry algorithms on large synthetic inputs (not a test:
   run by hand, timings are only meaningful on an idle machine).
   dune exec --build-dir _build-geom ./spatial/test/bench_geom.exe *)

open Spatial_geom
module Gen = Geom_gen

let time name f =
  let t0 = Sys.time () in
  let r = f () in
  Printf.printf "%-55s %8.3fs cpu\n%!" name (Sys.time () -. t0);
  r

let () =
  let st = Random.State.make [| 7 |] in
  List.iter
    (fun n ->
      let w =
        Geom.Polygon.of_lists [ Gen.wobbly st ~cx:0 ~cy:0 ~r:100_000_000 ~n ]
      in
      ignore
        (time
           (Printf.sprintf "triangulate wobbly circle (coastline-like), n = %d"
              n) (fun () -> Triangulate.indices w)))
    [ 25_000; 50_000; 100_000; 200_000; 400_000 ];
  (* Shattering: a large ring cut into the cells of a grid, each cell clipped on its own
     (four passes per cell) or a column at a time (two passes per column, two per cell). *)
  List.iter
    (fun (n, g) ->
      let w =
        Geom.Polygon.of_lists [ Gen.wobbly st ~cx:0 ~cy:0 ~r:100_000_000 ~n ]
      in
      let side = 200_000_000 / g in
      let cell i j =
        {
          Clip.xmin = -100_000_000 + (i * side);
          xmax = -100_000_000 + ((i + 1) * side);
          ymin = -100_000_000 + (j * side);
          ymax = -100_000_000 + ((j + 1) * side);
        }
      in
      ignore
        (time (Printf.sprintf "clip ring per cell, n = %d, %dx%d cells" n g g)
           (fun () ->
             for i = 0 to g - 1 do
               for j = 0 to g - 1 do
                 ignore
                   (Clip.polygon (cell i j) w (Geom.Builder.create ()) : bool)
               done
             done));
      ignore
        (time (Printf.sprintf "clip ring by column, n = %d, %dx%d cells" n g g)
           (fun () ->
             for i = 0 to g - 1 do
               let r = cell i 0 in
               let col = Clip.column ~xmin:r.xmin ~xmax:r.xmax w in
               for j = 0 to g - 1 do
                 ignore
                   (Clip.polygon_in_column (cell i j) col
                      (Geom.Builder.create ())
                     : bool)
               done
             done)))
    [ (20_000, 8); (20_000, 32); (100_000, 16); (100_000, 64) ];
  List.iter
    (fun n ->
      let star =
        Geom.Polygon.of_lists
          [ Gen.star st ~cx:0 ~cy:0 ~rmin:50_000_000 ~rmax:100_000_000 ~n ]
      in
      let tris =
        time
          (Printf.sprintf "triangulate spiky star ring (worst case), n = %d" n)
          (fun () -> Triangulate.indices star)
      in
      ignore tris;
      ignore
        (time (Printf.sprintf "simplify star ring (tol 1e5), n = %d" n)
           (fun () -> Simplify.ring ~tolerance:1e5 (Geom.Polygon.ring star 0)));
      ignore
        (time (Printf.sprintf "polylabel star ring, n = %d" n) (fun () ->
             Polylabel.polygon star));
      ignore
        (time (Printf.sprintf "self-intersection check, n = %d" n) (fun () ->
             Predicates.ring_self_intersects (Geom.Polygon.ring star 0)));
      let b = Geom.Builder.create () in
      ignore
        (time (Printf.sprintf "clip star ring to a quarter, n = %d" n)
           (fun () ->
             Clip.polygon
               {
                 Clip.xmin = 0;
                 ymin = 0;
                 xmax = 100_000_000;
                 ymax = 100_000_000;
               }
               star b)))
    [ 25_000; 50_000; 100_000; 200_000 ];
  (* garbage: random points, heavily self-intersecting *)
  List.iter
    (fun n ->
      let pts =
        List.init n (fun _ ->
            (Random.State.int st 1_000_000, Random.State.int st 1_000_000))
      in
      let p = Geom.Polygon.of_lists [ pts ] in
      let tris =
        time (Printf.sprintf "triangulate random garbage ring, n = %d" n)
          (fun () -> Triangulate.indices p)
      in
      Printf.printf "  -> %d triangles\n" (Array.length tris / 3))
    [ 1_000; 4_000; 16_000 ];
  (* polygon with many holes *)
  List.iter
    (fun g ->
      let holes =
        List.concat_map
          (fun i ->
            List.map
              (fun j ->
                List.rev
                  (Gen.star st
                     ~cx:((i * 1000) + 500)
                     ~cy:((j * 1000) + 500)
                     ~rmin:200 ~rmax:400 ~n:12))
              (List.init g Fun.id))
          (List.init g Fun.id)
      in
      let p =
        Geom.Polygon.of_lists
          ([ (0, 0); (g * 1000, 0); (g * 1000, g * 1000); (0, g * 1000) ]
          :: holes)
      in
      ignore
        (time
           (Printf.sprintf "triangulate square with %d holes (%d vertices)"
              (g * g)
              (Geom.Polygon.num_vertices p))
           (fun () -> Triangulate.indices p)))
    [ 10; 30; 60 ]
