(* Packed R-tree (spatial/rtree) on synthetic tables, against brute force:
   - the index file: round trip, structure, corrupted and truncated files rejected;
   - bbox search, k nearest and point location equal to brute force over the rows, on
     random tables (clustered points, long thin lines, huge polygons, duplicates, empty
     table, 1 row, exactly B and B + 1 leaf pages, ...) stored in memory or in a database
     with various row-group sizes, for random leaf sizes, fanouts and size tiers;
   - the levels built by engine queries (Level_queries) equal to the index's. *)

open Engine
module G = QCheck.Gen
module R = Spatial_rtree.Rtree
module L = Spatial_rtree.Level_queries
module Geom = Spatial_geom.Geom
module Pred = Spatial_geom.Predicates

let rec remove path =
  match (Unix.lstat path).st_kind with
  | Unix.S_DIR ->
      Array.iter (fun f -> remove (Filename.concat path f)) (Sys.readdir path);
      Unix.rmdir path
  | _ -> Sys.remove path
  | exception Unix.Unix_error _ -> ()

let counter = ref 0

let with_dir f =
  incr counter;
  let dir =
    Filename.concat
      (Filename.get_temp_dir_name ())
      (Printf.sprintf "osmng-rtree-%d-%d" (Unix.getpid ()) !counter)
  in
  remove dir;
  Unix.mkdir dir 0o755;
  Fun.protect ~finally:(fun () -> remove dir) (fun () -> f dir)

(* ---- Synthetic features ---- *)

type shape =
  | Pt of int * int
  | Ln of (int * int) list
  | Pg of (int * int) list list list  (** polygons, each rings (outer first) *)

let base_x = 95_000_000
let base_y = 470_000_000
let span = 1_000_000

let vertices = function
  | Pt (x, y) -> [ (x, y) ]
  | Ln l -> l
  | Pg p -> List.concat (List.concat p)

let bbox s =
  let v = vertices s in
  let xs = List.map fst v and ys = List.map snd v in
  ( List.fold_left min max_int xs,
    List.fold_left min max_int ys,
    List.fold_left max min_int xs,
    List.fold_left max min_int ys )

type kind = Points | Lines | Polygons

let gen_center =
  G.(
    oneof_weighted
      [
        (* Three clusters. *)
        ( 3,
          map3
            (fun c dx dy ->
              let cx, cy =
                List.nth
                  [ (100_000, 100_000); (500_000, 520_000); (900_000, 300_000) ]
                  c
              in
              (base_x + cx + dx, base_y + cy + dy))
            (int_range 0 2) (int_range (-2000) 2000) (int_range (-2000) 2000) );
        ( 2,
          map2
            (fun x y -> (base_x + x, base_y + y))
            (int_range 0 span) (int_range 0 span) );
      ])

(* A star-shaped ring around a centre, counter-clockwise when [ccw]. *)
let gen_ring ~ccw (cx, cy) radius =
  G.(
    int_range 3 7 >>= fun n ->
    list_size (return n) (pair (float_range 0. 6.28) (float_range 0.3 1.))
    >|= fun l ->
    let l = List.sort_uniq compare l in
    let l = if ccw then l else List.rev l in
    List.map
      (fun (a, r) ->
        ( cx + Float.to_int (Float.of_int radius *. r *. cos a),
          cy + Float.to_int (Float.of_int radius *. r *. sin a) ))
      l)

let gen_shape kind =
  G.(
    match kind with
    | Points -> map (fun (x, y) -> Pt (x, y)) gen_center
    | Lines ->
        oneof_weighted
          [
            ( 5,
              gen_center >>= fun (x, y) ->
              list_size (int_range 1 5)
                (pair (int_range (-800) 800) (int_range (-800) 800))
              >|= fun steps ->
              let _, l =
                List.fold_left
                  (fun ((x, y), acc) (dx, dy) ->
                    let p = (x + dx, y + dy) in
                    (p, p :: acc))
                  ((x, y), [ (x, y) ])
                  steps
              in
              Ln (List.rev l) );
            (* Long and thin. *)
            ( 1,
              map2
                (fun (x, y) len ->
                  Ln [ (x, y); (x + len, y + 7); (x + (2 * len), y) ])
                gen_center (int_range 50_000 300_000) );
            (* Huge. *)
            (1, return (Ln [ (base_x, base_y); (base_x + span, base_y + span) ]));
          ]
    | Polygons ->
        let polygon (radius : int) c : (int * int) list list G.t =
          gen_ring ~ccw:true c radius >>= fun outer ->
          oneof_weighted
            [
              (3, return [ outer ]);
              ( 1,
                gen_ring ~ccw:false c (radius / 4) >|= fun hole ->
                [ outer; hole ] );
            ]
        in
        oneof_weighted
          [
            ( 5,
              gen_center >>= fun c ->
              int_range 50 3000 >>= fun r ->
              polygon r c >|= fun p -> Pg [ p ] );
            ( 1,
              pair gen_center gen_center >>= fun (c1, c2) ->
              pair (polygon 1000 c1) (polygon 500 c2) >|= fun (a, b) ->
              Pg [ a; b ] );
            ( 1,
              polygon (span / 2) (base_x + (span / 2), base_y + (span / 2))
              >|= fun p -> Pg [ p ] );
          ])

(* Features, some repeated (duplicates). *)
let gen_shapes kind n =
  G.(
    list_size (return n) (pair (gen_shape kind) (int_range 0 9)) >|= fun l ->
    let prev = ref None in
    List.map
      (fun (s, d) ->
        let s = match !prev with Some p when d = 0 -> p | _ -> s in
        prev := Some s;
        s)
      l)

(* ---- Tables ---- *)

let ints_ty = Type.(list int)

module T = struct
  let def = Table.define "features"
  let osm_id = Table.int def "osm_id"
  let min_x = Table.int def "min_x"
  let min_y = Table.int def "min_y"
  let max_x = Table.int def "max_x"
  let max_y = Table.int def "max_y"
  let x = Table.int def "x"
  let y = Table.int def "y"
  let xs = Table.column def ints_ty "xs"
  let ys = Table.column def ints_ty "ys"
  let rings = Table.column def ints_ty "rings"
  let polygons = Table.column def ints_ty "polygons"
  let hilbert = Table.int def "hilbert"
end

let box_columns = function
  | Points -> R.Point { x = "x"; y = "y" }
  | _ ->
      R.Box
        { min_x = "min_x"; min_y = "min_y"; max_x = "max_x"; max_y = "max_y" }

let geometry = function
  | Points -> R.Points { x = "x"; y = "y" }
  | Lines -> R.Lines { xs = "xs"; ys = "ys" }
  | Polygons ->
      R.Polygons
        { xs = "xs"; ys = "ys"; rings = "rings"; polygons = "polygons" }

(* Ring and polygon offsets of a multipolygon, as in the feature tables. *)
let offsets s =
  match s with
  | Pg p ->
      let rings = List.concat p in
      let r = ref [ 0 ] and v = ref 0 in
      List.iter
        (fun ring ->
          v := !v + List.length ring;
          r := !v :: !r)
        rings;
      let q = ref [ 0 ] and k = ref 0 in
      List.iter
        (fun poly ->
          k := !k + List.length poly;
          q := !k :: !q)
        p;
      (List.rev !r, List.rev !q)
  | _ -> ([ 0 ], [ 0 ])

(* Rows in table order: sorted by Hilbert key of the box centre (then id), or not. *)
let make_rows ~sorted shapes =
  let rows =
    List.mapi
      (fun id s ->
        let x0, y0, x1, y1 = bbox s in
        (Spatial.Hilbert.of_lon_lat ((x0 + x1) / 2) ((y0 + y1) / 2), id, s))
      shapes
  in
  if sorted then List.sort compare rows else rows

let table_values rows =
  let col f = List.map f rows in
  let b k = col (fun (_, _, s) -> k (bbox s)) in
  [
    Table.values T.osm_id (col (fun (_, id, _) -> id));
    Table.values T.min_x (b (fun (a, _, _, _) -> a));
    Table.values T.min_y (b (fun (_, a, _, _) -> a));
    Table.values T.max_x (b (fun (_, _, a, _) -> a));
    Table.values T.max_y (b (fun (_, _, _, a) -> a));
    Table.values T.x (b (fun (a, _, _, _) -> a));
    Table.values T.y (b (fun (_, a, _, _) -> a));
    Table.values T.xs (col (fun (_, _, s) -> List.map fst (vertices s)));
    Table.values T.ys (col (fun (_, _, s) -> List.map snd (vertices s)));
    Table.values T.rings (col (fun (_, _, s) -> fst (offsets s)));
    Table.values T.polygons (col (fun (_, _, s) -> snd (offsets s)));
    Table.values T.hilbert (col (fun (h, _, _) -> h));
  ]

(* ---- Brute force ---- *)

let feature = function
  | Pt (x, y) -> R.Point_feature (x, y)
  | Ln l -> R.Line_feature (Geom.Coords.of_list l)
  | Pg p ->
      let rings, polygons = offsets (Pg p) in
      R.Polygon_feature
        {
          Geom.Multi_polygon.coords = Geom.Coords.of_list (vertices (Pg p));
          rings = Array.of_list rings;
          polygons = Array.of_list polygons;
        }

let intersects (q : R.box) s =
  let x0, y0, x1, y1 = bbox s in
  x0 <= q.max_x && q.min_x <= x1 && y0 <= q.max_y && q.min_y <= y1

let brute_search rows q =
  List.filteri (fun _ _ -> true) rows
  |> List.mapi (fun i (_, _, s) -> (i, s))
  |> List.filter (fun (_, s) -> intersects q s)
  |> List.map fst |> Array.of_list

let brute_nearest ~kx features ~k (x, y) =
  Array.to_list (Array.mapi (fun i f -> (i, R.distance2 ~kx x y f)) features)
  |> List.filter (fun (_, d) -> d < infinity)
  |> List.sort (fun (i, d) (j, e) -> compare (d, i) (e, j))
  |> List.filteri (fun i _ -> i < k)

let contains x y = function
  | Pt (x', y') -> x = x' && y = y'
  | Ln l -> (
      let rec go = function
        | (ax, ay) :: ((bx, by) :: _ as rest) ->
            Pred.on_segment x y ax ay bx by || go rest
        | [ (ax, ay) ] -> ax = x && ay = y
        | [] -> false
      in
      match l with [ _ ] -> go l | _ -> go l)
  | Pg p ->
      List.exists
        (fun poly ->
          Pred.point_in_polygon (Geom.Polygon.of_lists poly) x y <> Pred.Outside)
        p

let brute_at rows (x, y) =
  List.mapi (fun i (_, _, s) -> (i, s)) rows
  |> List.filter (fun (_, s) -> contains x y s)
  |> List.map fst |> Array.of_list

(* ---- Queries ---- *)

let gen_point rows =
  let shapes = Array.of_list (List.map (fun (_, _, s) -> s) rows) in
  G.(
    oneof_weighted
      ([
         ( 2,
           map2
             (fun x y -> (base_x + x, base_y + y))
             (int_range (-1000) (span + 1000))
             (int_range (-1000) (span + 1000)) );
       ]
      @
      if shapes = [||] then []
      else
        [
          (* A vertex, the centre of a box, or near one. *)
          ( 2,
            int_range 0 (Array.length shapes - 1) >>= fun i ->
            oneof_list (vertices shapes.(i)) );
          ( 2,
            map2
              (fun i (dx, dy) ->
                let x0, y0, x1, y1 = bbox shapes.(i) in
                (((x0 + x1) / 2) + dx, ((y0 + y1) / 2) + dy))
              (int_range 0 (Array.length shapes - 1))
              (pair (int_range (-50) 50) (int_range (-50) 50)) );
        ]))

let gen_box rows =
  G.(
    map2
      (fun (x, y) (w, h) ->
        { R.min_x = x - w; min_y = y - h; max_x = x + w; max_y = y + h })
      (gen_point rows)
      (oneof_list
         [
           (0, 0);
           (10, 10);
           (500, 300);
           (5000, 5000);
           (60_000, 40_000);
           (span, span);
         ]))

type query =
  | Search of R.box
  | Nearest of int * float * (int * int)
  | At of int * int

let gen_query rows =
  G.(
    oneof
      [
        map (fun b -> Search b) (gen_box rows);
        map3
          (fun k kx p -> Nearest (k, kx, p))
          (oneof_list [ 1; 3; 20; List.length rows + 3 ])
          (oneof_list [ 1.; 0.68 ])
          (gen_point rows);
        map (fun (x, y) -> At (x, y)) (gen_point rows);
      ])

(* ---- Cases ---- *)

type case = {
  kind : kind;
  shapes : shape list;
  sorted : bool;
  leaf_rows : int;
  fanout : int;
  oversize : R.oversize;
  storage : int option;  (** Row-group size, or in memory. *)
  queries : query list;
}

let gen_case =
  G.(
    oneof_list [ Points; Lines; Polygons ] >>= fun kind ->
    oneof_list [ 1; 3; 16; 256 ] >>= fun leaf_rows ->
    oneof_list [ 2; 4; 16; 256 ] >>= fun fanout ->
    (* Sizes around the boundaries: 0, 1, B and B + 1 leaf pages, ... *)
    oneof_list
      [
        0;
        1;
        2;
        leaf_rows;
        leaf_rows + 1;
        fanout * leaf_rows;
        (fanout * leaf_rows) + 1;
        -1;
      ]
    >>= fun n ->
    (if n < 0 then int_range 0 700 else return (min n 1500)) >>= fun n ->
    gen_shapes kind n >>= fun shapes ->
    oneof_weighted [ (4, return true); (1, return false) ] >>= fun sorted ->
    oneof_list
      [
        R.No_tiers;
        R.default_oversize;
        R.Tiers { factor = 0.; ratio = 2; count = 3 };
        R.Tiers { factor = 1.; ratio = 4; count = 1 };
      ]
    >>= fun oversize ->
    oneof_list [ None; Some 5; Some 64; Some 65536 ] >>= fun storage ->
    let rows = make_rows ~sorted shapes in
    list_size (return 40) (gen_query rows) >|= fun queries ->
    { kind; shapes; sorted; leaf_rows; fanout; oversize; storage; queries })

let print_case c =
  Printf.sprintf "%s, %d rows%s, leaf_rows %d, fanout %d, %s, %s"
    (match c.kind with
    | Points -> "points"
    | Lines -> "lines"
    | Polygons -> "polygons")
    (List.length c.shapes)
    (if c.sorted then "" else " (not sorted)")
    c.leaf_rows c.fanout
    (match c.oversize with
    | R.No_tiers -> "no tiers"
    | R.Tiers { factor; ratio; count } ->
        Printf.sprintf "tiers %g %d %d" factor ratio count)
    (match c.storage with
    | None -> "in memory"
    | Some g -> Printf.sprintf "row groups of %d" g)

let show_ids a = String.concat " " (Array.to_list (Array.map string_of_int a))

let with_table c f =
  let rows = make_rows ~sorted:c.sorted c.shapes in
  let sorted_by, unique =
    if c.sorted then (Exprs.[ T.hilbert; T.osm_id ], Exprs.[ T.osm_id ])
    else (Exprs.[], Exprs.[ T.osm_id ])
  in
  with_dir (fun dir ->
      let table =
        match c.storage with
        | None -> Table.build ~sorted_by ~unique T.def (table_values rows)
        | Some rgs ->
            let db = Db.create (Filename.concat dir "db") in
            let w =
              Db.Writer.create ~sorted_by ~unique ~row_group_size:rgs db "t"
                T.def
            in
            Db.Writer.add w (table_values rows);
            Db.Writer.commit w;
            Db.table db "t" ~def:T.def
      in
      let file = Filename.concat dir "index" in
      let info =
        R.build ~leaf_rows:c.leaf_rows ~fanout:c.fanout ~oversize:c.oversize
          ~file table ~box:(box_columns c.kind) ~geometry:(geometry c.kind)
      in
      f rows table (R.open_ ~file table) info file)

let fail fmt = QCheck.Test.fail_reportf fmt

let queries_test =
  QCheck.Test.make ~name:"rtree: search, nearest and at equal brute force"
    ~count:250 (QCheck.make ~print:print_case gen_case) (fun c ->
      with_table c (fun rows table t _ _ ->
          let features =
            Array.of_list (List.map (fun (_, _, s) -> feature s) rows)
          in
          List.iter
            (function
              | Search q ->
                  let expected = brute_search rows q
                  and actual = R.search t q in
                  if expected <> actual then
                    fail "search (%d,%d)-(%d,%d): expected %s, got %s" q.min_x
                      q.min_y q.max_x q.max_y (show_ids expected)
                      (show_ids actual);
                  (* The same rows as a query. *)
                  let ids =
                    Q.to_rows (R.within t q |> Q.select [ T.osm_id ])
                    |> List.map (function
                      | [ Value.Int i ] -> i
                      | _ -> assert false)
                  in
                  let expected_ids =
                    Array.to_list
                      (Array.map
                         (fun i ->
                           let _, id, _ = List.nth rows i in
                           id)
                         expected)
                  in
                  if ids <> expected_ids then fail "within: different rows"
              | Nearest (k, kx, p) ->
                  let expected = brute_nearest ~kx features ~k p in
                  let actual = R.nearest ~kx t ~k p in
                  if expected <> actual then
                    let show l =
                      String.concat " "
                        (List.map (fun (i, d) -> Printf.sprintf "%d:%h" i d) l)
                    in
                    fail "nearest k=%d kx=%g (%d,%d): expected %s, got %s" k kx
                      (fst p) (snd p) (show expected) (show actual)
              | At (x, y) ->
                  let expected = brute_at rows (x, y)
                  and actual = R.at t (x, y) in
                  if expected <> actual then
                    fail "at (%d,%d): expected %s, got %s" x y
                      (show_ids expected) (show_ids actual))
            c.queries;
          ignore table;
          true))

(* ---- The index file ---- *)

let structure_test =
  QCheck.Test.make ~name:"rtree: file round trip and level structure" ~count:150
    (QCheck.make ~print:print_case gen_case) (fun c ->
      with_table c (fun rows _ t info _ ->
          let info' = R.info t in
          if info <> info' then fail "info differs after opening";
          let n = List.length rows in
          if Array.fold_left (fun s (k, _) -> s + k) 0 info.tiers <> n then
            fail "tier sizes do not add up";
          (* Each box bounds its children; level 0 of tier 0 bounds its rows' boxes. *)
          Array.iteri
            (fun tier (_, levels) ->
              List.iteri
                (fun l _ ->
                  if l > 0 then begin
                    let parent = R.level t ~tier l
                    and child = R.level t ~tier (l - 1) in
                    Array.iteri
                      (fun j (b : R.box) ->
                        if b.min_x <= b.max_x then
                          if
                            not
                              (Array.length parent > j / info.fanout
                              &&
                              let p = parent.(j / info.fanout) in
                              p.min_x <= b.min_x && p.min_y <= b.min_y
                              && b.max_x <= p.max_x && b.max_y <= p.max_y)
                          then
                            fail
                              "tier %d level %d: box %d not inside its parent"
                              tier l j)
                      child
                  end)
                levels)
            info.tiers;
          (if n > 0 then
             let leaves = R.level t ~tier:0 0 in
             List.iteri
               (fun i (_, _, s) ->
                 let x0, y0, x1, y1 = bbox s in
                 let p = leaves.(i / info.leaf_rows) in
                 if
                   max (x1 - x0) (y1 - y0) <= info.threshold
                   && not
                        (p.min_x <= x0 && p.min_y <= y0 && x1 <= p.max_x
                       && y1 <= p.max_y)
                 then fail "row %d outside its leaf page" i)
               rows);
          true))

let expect_invalid name f =
  match f () with
  | _ -> failwith (name ^ ": accepted")
  | exception R.Invalid_index _ -> ()

let corruption_test () =
  let shapes =
    QCheck.Gen.generate1
      ~rand:(Random.State.make [| 7 |])
      (gen_shapes Polygons 3000)
  in
  let c =
    {
      kind = Polygons;
      shapes;
      sorted = true;
      leaf_rows = 16;
      fanout = 4;
      oversize = R.default_oversize;
      storage = None;
      queries = [];
    }
  in
  with_table c (fun _ table _ _ file ->
      let original = In_channel.with_open_bin file In_channel.input_all in
      let size = String.length original in
      assert (size mod 4096 = 0 && size > 4096 * 3);
      let write s =
        Out_channel.with_open_bin file (fun oc ->
            Out_channel.output_string oc s)
      in
      let check name s =
        write s;
        expect_invalid name (fun () -> R.open_ ~file table)
      in
      check "empty" "";
      check "truncated by a page" (String.sub original 0 (size - 4096));
      check "truncated by a byte" (String.sub original 0 (size - 1));
      check "extended by a page" (original ^ String.make 4096 '\000');
      check "garbage" (String.make 8192 'x');
      (* A byte changed anywhere: header fields, header padding, boxes, ids. *)
      let rand = Random.State.make [| 42 |] in
      let positions =
        [ 0; 8; 16; 20; 24; 36; 48; 64; 100; 2048; 4095; 4096; 4097; size - 1 ]
        @ List.init 200 (fun _ -> Random.State.int rand size)
      in
      List.iter
        (fun p ->
          let b = Bytes.of_string original in
          Bytes.set b p
            (Char.chr
               ((Char.code original.[p] + 1 + Random.State.int rand 255)
               land 255));
          check (Printf.sprintf "byte %d changed" p) (Bytes.to_string b))
        positions;
      write original;
      ignore (R.open_ ~file table : R.t);
      (* Another table. *)
      let other = Table.slice table [ (0, Table.length table - 1) ] in
      expect_invalid "another table" (fun () -> R.open_ ~file other);
      expect_invalid "missing file" (fun () ->
          R.open_ ~file:(file ^ ".missing") table))

(* ---- Builder as queries ---- *)

let level_queries_test =
  QCheck.Test.make
    ~name:"rtree: levels built by engine queries equal the index's" ~count:60
    (QCheck.make ~print:print_case
       G.(
         gen_case >|= fun c ->
         {
           c with
           kind = (if c.kind = Points then Points else Lines);
           sorted = true;
           queries = [];
         }))
    (fun c ->
      with_table c (fun _ table t info _ ->
          let box (r : Value.t list) =
            match r with
            | [ _; Value.Int a; Value.Int b; Value.Int c; Value.Int d ] ->
                { R.min_x = a; min_y = b; max_x = c; max_y = d }
            | [ _; Value.Null; Value.Null; Value.Null; Value.Null ] ->
                {
                  R.min_x = 0x7fffffff;
                  min_y = 0x7fffffff;
                  max_x = -0x80000000;
                  max_y = -0x80000000;
                }
            | _ -> fail "level row"
          in
          let _, levels = info.tiers.(0) in
          let q =
            ref
              (L.leaf_level table ~order:[ T.hilbert; T.osm_id ]
                 ~leaf_rows:info.leaf_rows ~box:(box_columns c.kind)
                 ~threshold:info.threshold)
          in
          List.iteri
            (fun l _ ->
              if l > 0 then q := L.parent_level ~fanout:info.fanout !q;
              let from_queries = Array.of_list (List.map box (Q.to_rows !q)) in
              if from_queries <> R.level t ~tier:0 l then
                fail "level %d differs" l;
              if Plan.count (( = ) Plan.Sort) (Q.plan !q) <> 0 then
                fail "level %d sorts" l)
            levels;
          true))

let unit name f =
  QCheck.Test.make ~name ~count:1 QCheck.unit (fun () ->
      f ();
      true)

let () =
  QCheck_base_runner.run_tests_main
    [
      unit "rtree: corrupted and truncated index files raise Invalid_index"
        corruption_test;
      structure_test;
      queries_test;
      level_queries_test;
    ]
