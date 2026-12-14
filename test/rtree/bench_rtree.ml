(* Measurements of the packed R-tree (M5), run by hand on an assembled database:

     bench_rtree.exe report DB            sizes, query work and CPU times, tiers, builders
     bench_rtree.exe perf DB TABLE CLASS N FANOUT ROW_GROUP_SIZE
                                          N queries of one class (for perf stat; N = 0
                                          gives the set-up cost to subtract)
     bench_rtree.exe synthetic N          traversal alone on N Hilbert-sorted points,
                                          one per leaf entry (planet-like leaf counts)

   The report creates tables bench-m5/<table>-<row group size> (copies of the feature
   tables with other row-group sizes) in the database, and indexes attached to them; it
   drops them at the end. Times are process CPU time, the minimum over 5 runs of a batch
   of queries, divided by the batch size. *)

open Engine
module R = Spatial_rtree.Rtree
module L = Spatial_rtree.Level_queries

let box_cols =
  R.Box
    {
      min_x = "min_lon";
      min_y = "min_lat";
      max_x = "max_lon";
      max_y = "max_lat";
    }

let tables =
  [
    ( "points",
      R.Point { x = "lon"; y = "lat" },
      R.Points { x = "lon"; y = "lat" } );
    ("lines", box_cols, R.Lines { xs = "lons"; ys = "lats" });
    ( "polygons",
      box_cols,
      R.Polygons
        { xs = "lons"; ys = "lats"; rings = "rings"; polygons = "polygons" } );
  ]

let row_group_sizes = [ 65_536; 4_096; 1_024 ]
let fanouts = [ 16; 64; 256 ]

let cpu f =
  let c0 = Sys.time () in
  let r = f () in
  (r, Sys.time () -. c0)

(* Minimum CPU time over [runs] runs of [f], divided by [n]. *)
let per_query ?(runs = 5) n f =
  let best = ref infinity in
  for _ = 1 to runs do
    let (), t = cpu f in
    best := Float.min !best t
  done;
  !best /. float (max 1 n)

let us t = t *. 1e6

(* ---- Queries ---- *)

type data = {
  boxes : (int * int * int * int) array;
  extent : int * int * int * int;
}

let read_boxes t =
  let table = R.table t in
  let int n = col ~ty:Type.int n in
  let names =
    match fst (R.columns t) with
    | R.Box { min_x; min_y; max_x; max_y } -> [ min_x; min_y; max_x; max_y ]
    | R.Point { x; y } -> [ x; y; x; y ]
  in
  let l = ref [] in
  Q.iter_rows
    (fun r ->
      match List.map (fun n -> Row.get r (int n)) names with
      | [ a; b; c; d ] -> l := (a, b, c, d) :: !l
      | _ -> assert false)
    (Q.scan table
    |> Q.select
         (Exprs.of_list
            (List.map (fun n -> E.Any (int n)) (List.sort_uniq compare names)))
    );
  let boxes = Array.of_list (List.rev !l) in
  let extent =
    Array.fold_left
      (fun (a, b, c, d) (x0, y0, x1, y1) ->
        (min a x0, min b y0, max c x1, max d y1))
      (max_int, max_int, min_int, min_int)
      boxes
  in
  { boxes; extent }

let centre rand d =
  let a, b, c, e = d.boxes.(Random.State.int rand (Array.length d.boxes)) in
  ((a + c) / 2, (b + e) / 2)

let uniform rand d =
  let x0, y0, x1, y1 = d.extent in
  ( x0 + Random.State.int rand (x1 - x0 + 1),
    y0 + Random.State.int rand (y1 - y0 + 1) )

type cls = Tiny | Z14 | Region | Nearest1 | Nearest10 | At

let cls_name = function
  | Tiny -> "tiny box"
  | Z14 -> "z14 tile"
  | Region -> "whole region"
  | Nearest1 -> "nearest k=1"
  | Nearest10 -> "nearest k=10"
  | At -> "point in polygon"

let cls_of_string = function
  | "tiny" -> Tiny
  | "z14" -> Z14
  | "region" -> Region
  | "nearest1" -> Nearest1
  | "nearest10" -> Nearest10
  | "at" -> At
  | s -> failwith ("unknown class " ^ s)

(* A z14 tile at latitude 47: 360 / 2^14 degrees wide, cos 47 times that high. *)
let z14_w = 219_727
let z14_h = 149_854
let kx = cos (47.1 *. Float.pi /. 180.)

let queries rand d cls n =
  Array.init n (fun _ ->
      match cls with
      | Tiny ->
          let x, y = centre rand d in
          `Box { R.min_x = x; min_y = y; max_x = x + 10; max_y = y + 10 }
      | Z14 ->
          let x, y =
            if Random.State.bool rand then centre rand d else uniform rand d
          in
          `Box
            {
              R.min_x = x - (z14_w / 2);
              min_y = y - (z14_h / 2);
              max_x = x + (z14_w / 2);
              max_y = y + (z14_h / 2);
            }
      | Region ->
          let x0, y0, x1, y1 = d.extent in
          `Box { R.min_x = x0; min_y = y0; max_x = x1; max_y = y1 }
      | Nearest1 | Nearest10 ->
          `Point
            (if Random.State.bool rand then centre rand d else uniform rand d)
      | At ->
          `Point
            (if Random.State.bool rand then centre rand d else uniform rand d))

let run_query ?stats t cls q =
  match (cls, q) with
  | (Tiny | Z14 | Region), `Box b -> ignore (R.search ?stats t b : int array)
  | Nearest1, `Point p ->
      ignore (R.nearest ?stats ~kx t ~k:1 p : (int * float) list)
  | Nearest10, `Point p ->
      ignore (R.nearest ?stats ~kx t ~k:10 p : (int * float) list)
  | At, `Point p -> ignore (R.at ?stats t p : int array)
  | _ -> assert false

let traverse t q =
  match q with
  | `Box b -> ignore (R.leaf_pages t b : int array * int array)
  | `Point _ -> ()

(* ---- Report ---- *)

let pr = Printf.printf

let index_name fanout tiers =
  Printf.sprintf "b%d%s" fanout (if tiers then "" else "-notiers")

let build db path ~fanout ~tiers ~box ~geometry =
  R.build_in_db ~fanout
    ~oversize:(if tiers then R.default_oversize else R.No_tiers)
    ~name:(index_name fanout tiers) db path ~box ~geometry

let sizes db =
  pr "\n## Index size (leaf pages of 256 rows, size tiers on)\n\n";
  pr
    "| table | rows | table bytes | fanout | boxes per level, tier 0 \
     (bottom-up) | other tiers (features) | index bytes | %% of table | build \
     CPU |\n";
  pr "| :-- | --: | --: | --: | :-- | :-- | --: | --: | --: |\n";
  List.iter
    (fun (name, box, geometry) ->
      let path = "geometry/" ^ name in
      List.iter
        (fun fanout ->
          let i, t =
            cpu (fun () -> build db path ~fanout ~tiers:true ~box ~geometry)
          in
          let tb = (Db.info db path).bytes in
          pr "| %s | %d | %d | %d | %s | %s | %d | %.2f | %.1f ms |\n" name
            i.rows tb fanout
            (String.concat " / " (List.map string_of_int (snd i.tiers.(0))))
            (String.concat ", "
               (List.filteri
                  (fun k _ -> k > 0)
                  (Array.to_list
                     (Array.map (fun (n, _) -> string_of_int n) i.tiers))))
            i.bytes
            (100. *. float i.bytes /. float tb)
            (t *. 1e3))
        fanouts)
    tables

let n_queries rgs = function
  | Region -> 20
  | Nearest1 | Nearest10 | At -> if rgs > 4096 then 40 else 200
  | _ -> 500

let queries_table db =
  pr "\n## Queries (per query: averages of the work, min-of-5 CPU time)\n\n";
  pr
    "Traversal: the tree alone (`Rtree.leaf_pages`). Fetch: reading the leaf \
     pages' rows and testing them (total minus traversal).\n\n";
  pr
    "| table | row group | fanout | query | nodes | index pages | leaf pages | \
     row groups | rows scanned | results | selectivity | traversal µs | total \
     µs | fetch µs |\n";
  pr
    "| :-- | --: | --: | :-- | --: | --: | --: | --: | --: | --: | --: | --: | \
     --: | --: |\n";
  List.iter
    (fun (name, box, geometry) ->
      List.iter
        (fun rgs ->
          let path = Printf.sprintf "bench-m5/%s-%d" name rgs in
          Db.materialize ~row_group_size:rgs db path
            (Q.scan (Db.table db ("geometry/" ^ name)));
          List.iter
            (fun fanout ->
              if rgs = 65_536 || fanout = 16 then begin
                ignore
                  (build db path ~fanout ~tiers:true ~box ~geometry : R.info);
                let t = R.load ~name:(index_name fanout true) db path in
                let d = read_boxes t in
                let classes =
                  [ Tiny; Z14; Region; Nearest1; Nearest10 ]
                  @ if name = "polygons" then [ At ] else []
                in
                List.iter
                  (fun cls ->
                    let n = n_queries rgs cls in
                    let qs = queries (Random.State.make [| 5 |]) d cls n in
                    let s = R.stats () in
                    Array.iter (run_query ~stats:s t cls) qs;
                    let runs = if n < 100 then 3 else 5 in
                    let total =
                      per_query ~runs n (fun () ->
                          Array.iter (run_query t cls) qs)
                    in
                    let trav =
                      per_query n (fun () -> Array.iter (traverse t) qs)
                    in
                    let f x = float x /. float n in
                    let is_box =
                      match cls with Tiny | Z14 | Region -> true | _ -> false
                    in
                    pr
                      "| %s | %d | %d | %s | %.1f | %.1f | %.1f | %.1f | %.0f \
                       | %.1f | %s | %s | %.0f | %s |\n\
                       %!"
                      name rgs fanout (cls_name cls) (f s.nodes)
                      (f s.index_pages) (f s.leaf_pages) (f s.row_groups)
                      (f s.rows_scanned) (f s.results)
                      (if s.rows_scanned = 0 then ""
                       else
                         Printf.sprintf "%.3f"
                           (float s.results /. float s.rows_scanned))
                      (if is_box then Printf.sprintf "%.1f" (us trav) else "")
                      (us total)
                      (if is_box then Printf.sprintf "%.0f" (us (total -. trav))
                       else ""))
                  classes
              end)
            fanouts;
          Db.drop db path)
        row_group_sizes)
    tables

let tiers_table db =
  pr
    "\n\
     ## Size tiers: leaf pages touched per query, with and without (fanout 16)\n\n";
  pr
    "| table | query | features in tiers | leaf pages, no tiers | leaf pages, \
     tiers | rows scanned, no tiers | rows scanned, tiers | geometries read, \
     no tiers | tiers | index boxes tested, no tiers | tiers |\n";
  pr "| :-- | :-- | --: | --: | --: | --: | --: | --: | --: | --: | --: |\n";
  List.iter
    (fun (name, box, geometry) ->
      let path = "geometry/" ^ name in
      let i = build db path ~fanout:16 ~tiers:true ~box ~geometry in
      ignore (build db path ~fanout:16 ~tiers:false ~box ~geometry : R.info);
      let with_ = R.load ~name:(index_name 16 true) db path
      and without = R.load ~name:(index_name 16 false) db path in
      let d = read_boxes with_ in
      List.iter
        (fun cls ->
          let n = match cls with Tiny | Z14 -> 2000 | _ -> 300 in
          let qs = queries (Random.State.make [| 9 |]) d cls n in
          let work t =
            let s = R.stats () in
            Array.iter (run_query ~stats:s t cls) qs;
            s
          in
          let a = work without and b = work with_ in
          let f x = float x /. float n in
          pr
            "| %s | %s | %d | %.2f | %.2f | %.0f | %.0f | %.1f | %.1f | %.1f | \
             %.1f |\n\
             %!"
            name (cls_name cls)
            (Array.fold_left ( + ) 0 (Array.map fst i.tiers) - fst i.tiers.(0))
            (f a.leaf_pages) (f b.leaf_pages) (f a.rows_scanned)
            (f b.rows_scanned) (f a.features) (f b.features) (f a.boxes)
            (f b.boxes))
        ([ Tiny; Z14; Nearest1 ] @ if name = "polygons" then [ At ] else []))
    tables

let builders_table db =
  pr
    "\n\
     ## Builder: direct streaming build vs the levels as engine queries (tier \
     0, no tiers, fanout 16)\n\n";
  pr
    "| table | rows | direct build (whole index file) | levels as queries | \
     ratio |\n\
     | :-- | --: | --: | --: | --: |\n";
  List.iter
    (fun (name, box, geometry) ->
      let path = "geometry/" ^ name in
      let table = Db.table db path in
      let direct =
        per_query ~runs:3 1 (fun () ->
            ignore
              (R.build_in_db ~oversize:R.No_tiers ~name:"tmp" db path ~box
                 ~geometry
                : R.info))
      in
      let order =
        Exprs.[ col ~ty:Type.int "hilbert"; col ~ty:Type.int "osm_id" ]
      in
      match
        per_query ~runs:3 1 (fun () ->
            let q =
              ref
                (L.leaf_level table ~order ~leaf_rows:256 ~box
                   ~threshold:Spatial_rtree.Index_file.no_threshold)
            in
            let rec go () =
              let rows = Q.to_table !q in
              if Table.length rows > 16 then begin
                q := L.parent_level ~fanout:16 (Q.scan rows);
                go ()
              end
            in
            go ())
      with
      | queries ->
          pr "| %s | %d | %.1f ms | %.1f ms | %.1f |\n%!" name
            (Table.length table) (direct *. 1e3) (queries *. 1e3)
            (queries /. direct)
      | exception Query_error msg ->
          pr "| %s | %d | %.1f ms | not expressible: %s | |\n%!" name
            (Table.length table) (direct *. 1e3)
            (String.sub msg 0 (min 90 (String.length msg))))
    tables

let decode_table db =
  pr
    "\n\
     ## Fetch cost: reading the rows of one leaf page (256 rows) through \
     Table.slice, by row-group size\n\n";
  pr
    "| table | columns | row group | µs per leaf page (min of 5 × 50 pages) |\n\
     | :-- | :-- | --: | --: |\n";
  List.iter
    (fun (name, box, geometry) ->
      let cols_box =
        match box with
        | R.Box _ -> [ "min_lon"; "min_lat"; "max_lon"; "max_lat" ]
        | R.Point _ -> [ "lon"; "lat" ]
      in
      let cols_geom =
        match geometry with
        | R.Points _ -> [ "lon"; "lat" ]
        | R.Lines _ -> [ "lons"; "lats" ]
        | R.Polygons _ -> [ "lons"; "lats"; "rings"; "polygons" ]
      in
      List.iter
        (fun rgs ->
          let path = Printf.sprintf "bench-m5/%s-%d" name rgs in
          Db.materialize ~row_group_size:rgs db path
            (Q.scan (Db.table db ("geometry/" ^ name)));
          let table = Db.table db path in
          let n = Table.length table in
          let rand = Random.State.make [| 3 |] in
          let pages =
            Array.init 50 (fun _ -> Random.State.int rand (max 1 (n / 256)))
          in
          List.iter
            (fun (what, cols) ->
              let positions =
                List.map
                  (fun c ->
                    let rec find i = function
                      | x :: r -> if x = c then i else find (i + 1) r
                      | [] -> assert false
                    in
                    find 0 (Table.column_names table))
                  cols
              in
              let t =
                per_query 50 (fun () ->
                    Array.iter
                      (fun p ->
                        Engine_plan.Table.iter_chunks ~columns:positions
                          (Table.slice table
                             [ (p * 256, min n ((p + 1) * 256)) ])
                          ignore)
                      pages)
              in
              pr "| %s | %s | %d | %.1f |\n%!" name what rgs (us t))
            [ ("box", cols_box); ("geometry", cols_geom) ];
          Db.drop db path)
        row_group_sizes)
    tables;
  (* The checksum verified on every page read, alone. *)
  let words = 1 lsl 20 in
  let buf =
    Engine_buffer.init Engine_buffer.int64 words (fun i ->
        Int64.of_int (i * 7919))
  in
  let t =
    per_query 1 (fun () ->
        ignore (Engine_storage.Codec.checksum buf ~pos:0 ~len:words : int))
  in
  pr
    "\n\
     Page checksum (verified on every read of a page): %.2f ns per 8-byte word.\n"
    (t *. 1e9 /. float words)

let report dir =
  let db = Db.open_ dir in
  pr "# R-tree measurements on %s\n" dir;
  sizes db;
  queries_table db;
  tiers_table db;
  builders_table db;
  decode_table db;
  List.iter
    (fun p -> if Db.mem db p then Db.drop db p)
    (Db.tables db
    |> List.filter (fun p ->
        String.length p > 9 && String.sub p 0 9 = "bench-m5/"))

(* ---- perf ---- *)

let perf dir table cls n fanout rgs =
  let db = Db.open_ dir in
  let _, box, geometry = List.find (fun (t, _, _) -> t = table) tables in
  let path = Printf.sprintf "bench-m5/%s-%d" table rgs in
  if not (Db.mem db path) then begin
    Db.materialize ~row_group_size:rgs db path
      (Q.scan (Db.table db ("geometry/" ^ table)));
    ignore (build db path ~fanout ~tiers:true ~box ~geometry : R.info)
  end;
  let t = R.load ~name:(index_name fanout true) db path in
  let d = read_boxes t in
  let cls = cls_of_string cls in
  let qs = queries (Random.State.make [| 5 |]) d cls (max n 1) in
  (* Warm the page cache and the mapping. *)
  run_query t cls qs.(0);
  for i = 0 to n - 1 do
    run_query t cls qs.(i)
  done

(* ---- Synthetic: traversal on planet-like leaf counts ---- *)

let synthetic n =
  let rand = Random.State.make [| 11 |] in
  (* Uniform points over a square of 10 degrees, Hilbert-sorted. *)
  let pts =
    Array.init n (fun _ ->
        let x = 50_000_000 + Random.State.int rand 100_000_000
        and y = 400_000_000 + Random.State.int rand 100_000_000 in
        (Spatial.Hilbert.of_lon_lat x y, x, y))
  in
  Array.sort compare pts;
  let def = Table.define "synthetic" in
  let cx = Table.int def "x" and cy = Table.int def "y" in
  let ch = Table.int def "hilbert" and cid = Table.int def "id" in
  let buf f =
    Engine_buffer.init Engine_buffer.int64 n (fun i ->
        Int64.of_int (f i pts.(i)))
  in
  let table =
    Table.build ~sorted_by:[ ch; cid ] ~unique:[ cid ] def
      [
        Table.of_column cx (Column.ints (buf (fun _ (_, x, _) -> x)));
        Table.of_column cy (Column.ints (buf (fun _ (_, _, y) -> y)));
        Table.of_column ch (Column.ints (buf (fun _ (h, _, _) -> h)));
        Table.of_column cid (Column.ints (buf (fun i _ -> i)));
      ]
  in
  (* The builders, on this table: leaf pages of 256 points, fanout 16, no tiers. *)
  let file = Filename.temp_file "rtree-synthetic" ".idx" in
  let box = R.Point { x = "x"; y = "y" } in
  let direct =
    per_query ~runs:3 1 (fun () ->
        ignore
          (R.build ~oversize:R.No_tiers ~file table ~box
             ~geometry:(R.Points { x = "x"; y = "y" })
            : R.info))
  in
  let queries =
    per_query ~runs:3 1 (fun () ->
        let q =
          ref
            (L.leaf_level table ~order:[ ch; cid ] ~leaf_rows:256 ~box
               ~threshold:Spatial_rtree.Index_file.no_threshold)
        in
        let rec go () =
          let rows = Q.to_table !q in
          if Table.length rows > 16 then begin
            q := L.parent_level ~fanout:16 (Q.scan rows);
            go ()
          end
        in
        go ())
  in
  pr
    "\n\
     ## Builders on %d Hilbert-sorted points in memory (leaf pages of 256, \
     fanout 16, no tiers)\n\n"
    n;
  pr
    "| direct build (whole index file) | levels as engine queries | ratio |\n\
     | --: | --: | --: |\n";
  pr "| %.0f ms | %.0f ms | %.1f |\n%!" (direct *. 1e3) (queries *. 1e3)
    (queries /. direct);
  Sys.remove file;
  pr
    "\n\
     ## Traversal alone, %d leaf entries (one point per leaf entry, uniform, \
     Hilbert-sorted)\n\n"
    n;
  pr
    "Query boxes sized to hold about 8 leaf entries on average (a z14 tile \
     over 4-12 leaf pages, as in the design note).\n\n";
  pr
    "| fanout | levels (boxes, bottom-up) | index bytes | nodes | boxes tested \
     | index pages | leaf entries | traversal µs (min of 5) |\n";
  pr "| --: | :-- | --: | --: | --: | --: | --: | --: |\n";
  let file = Filename.temp_file "rtree-synthetic" ".idx" in
  let side = Float.to_int (sqrt (8. /. float n) *. 100_000_000.) in
  let qs =
    Array.init 2000 (fun _ ->
        let x = 50_000_000 + Random.State.int rand (100_000_000 - side)
        and y = 400_000_000 + Random.State.int rand (100_000_000 - side) in
        { R.min_x = x; min_y = y; max_x = x + side; max_y = y + side })
  in
  List.iter
    (fun fanout ->
      let i =
        R.build ~leaf_rows:1 ~fanout ~oversize:R.No_tiers ~file table
          ~box:(R.Point { x = "x"; y = "y" })
          ~geometry:(R.Points { x = "x"; y = "y" })
      in
      let t = R.open_ ~file table in
      let s = R.stats () in
      Array.iter
        (fun q -> ignore (R.leaf_pages ~stats:s t q : int array * int array))
        qs;
      let pages = ref 0 in
      Array.iter
        (fun q -> pages := !pages + Array.length (fst (R.leaf_pages t q)))
        qs;
      let tr =
        per_query 2000 (fun () ->
            Array.iter
              (fun q -> ignore (R.leaf_pages t q : int array * int array))
              qs)
      in
      let f x = float x /. 2000. in
      pr "| %d | %s | %d | %.1f | %.0f | %.1f | %.1f | %.2f |\n%!" fanout
        (String.concat " / " (List.map string_of_int (snd i.tiers.(0))))
        i.bytes (f s.nodes) (f s.boxes) (f s.index_pages) (f !pages) (us tr))
    fanouts;
  Sys.remove file

let () =
  match Array.to_list Sys.argv |> List.tl with
  | [ "report"; dir ] -> report dir
  | [ "perf"; dir; table; cls; n; fanout; rgs ] ->
      perf dir table cls (int_of_string n) (int_of_string fanout)
        (int_of_string rgs)
  | [ "synthetic"; n ] -> synthetic (int_of_string n)
  | _ ->
      prerr_endline
        "usage: bench_rtree.exe (report DB | perf DB TABLE CLASS N FANOUT RGS \
         | synthetic N)";
      exit 2
