(* The parts of the buildings (Building_height, Building_parts): their classes, which
   buildings they replace and the steps of their roofs, on synthetic tables. *)

open Engine
module F = Osm_geometry.Feature_tables
module B = Osm_render.Building_parts
module M = Osm_render.Markings
module Style = Osm_render.Style
module H = Map_format.Building_height

let failures = ref 0

let check name ok detail =
  if ok then Printf.printf "ok   %s\n" name
  else begin
    incr failures;
    Printf.printf "FAIL %s %s\n" name detail
  end

let extent (cls, bucket) = H.part_extent ~cls ~bucket
let last = Array.length H.heights - 1

let test_levels () =
  let all =
    List.concat_map
      (fun t -> List.init t (fun b -> (b, t)))
      (List.init last (fun i -> i + 1))
  in
  check "levels: a class and a bucket that give them back"
    (List.for_all
       (fun (b, t) ->
         let cls, bucket = H.part_of_levels (b, t) in
         bucket >= 0 && bucket < H.buckets
         && List.mem cls H.part_classes
         &&
         match extent (cls, bucket) with
         | Some (base, top) ->
             top = H.heights.(t)
             (* 16 levels at most: from higher. *)
             &&
             if t - b <= 16 || b = 0 then
               base = H.heights.(b) || (t > 16 && b = 0)
             else base > H.heights.(b)
         | None -> false)
       all)
    "";
  check "levels: from the ground to the highest"
    (List.for_all
       (fun t ->
         match extent (H.part_of_levels (0, t)) with
         | Some (base, top) -> base = 0. && top = H.heights.(t)
         | None -> false)
       (List.init last (fun i -> i + 1)))
    "";
  check "levels: never flat, nor upside down"
    (List.for_all
       (fun (base, top) ->
         let b, t = H.part_levels ~base ~top in
         b >= 0 && b < t && t <= last)
       [
         (0., 0.5);
         (57.63, 60.63);
         (115.7, 120.);
         (300., 330.);
         (400., 500.);
         (20., 10.);
       ])
    "";
  check "glass: as the others, from the same level or the one under it"
    (List.for_all
       (fun (b, t) ->
         let cls, bucket = H.part_of_levels ~glass:true (b, t) in
         H.is_glass cls && bucket >= 0 && bucket < H.buckets
         && List.mem cls H.part_classes
         &&
         match (extent (cls, bucket), extent (H.part_of_levels (b, t))) with
         | Some (base, top), Some (base', top') ->
             top = top'
             && (t - b >= 15 || base = base' || base = H.heights.(b - 1))
         | _ -> false)
       all)
    "";
  check "slopes: their pieces are one level high together"
    (List.for_all
       (fun level ->
         let extent piece = extent (H.slope ~piece ~level) in
         let lo = H.heights.(level - 1) and hi = H.heights.(level) in
         extent H.filling = Some (lo, hi)
         && List.for_all
              (fun n ->
                let l =
                  List.init n (fun i -> Option.get (extent (H.piece ~n i)))
                in
                fst (List.hd l) = lo
                && snd (List.nth l (n - 1)) = hi
                && List.for_all2
                     (fun (_, top) (base, _) -> top = base)
                     (List.filteri (fun i _ -> i < n - 1) l)
                     (List.tl l))
              [ 1; 2; 4 ]
         && List.for_all
              (fun piece ->
                let cls, bucket = H.slope ~piece ~level in
                bucket < H.buckets
                && List.mem cls H.part_classes
                && List.mem (H.glass cls) H.part_classes
                && H.slope_piece cls = Some piece)
              (List.init (H.filling + 1) Fun.id))
       (List.init last (fun i -> i + 1)))
    "";
  check "slopes without walls: of the height of the others"
    (List.for_all
       (fun level ->
         extent (H.open_slope ~level) = extent (H.slope ~piece:0 ~level))
       (List.init last (fun i -> i + 1)))
    "";
  check "classes: in the style, of the colours of the buildings"
    (List.for_all
       (fun c -> Style.index c >= 0 && H.flat_class c = "building")
       H.part_classes
    && List.for_all
         (fun c ->
           let p = H.with_parts c in
           Style.index p >= 0 && H.has_parts p && H.flat_class p = c)
         [ "building"; "building_major"; "building_light" ]
    && H.flat_class "wood" = "wood"
    && H.part_extent ~cls:"building" ~bucket:3 = None)
    "";
  check "slopes: malformed class names return None safely"
    (List.for_all
       (fun cls ->
         H.slope_piece cls = None && H.part_extent ~cls ~bucket:0 = None)
       [
         "building_slope_";
         "building_slope_9";
         "building_slope_x";
         "building_slope_12";
       ])
    ""

let test_metals () =
  let is tags want =
    let got = B.metal_roof (fun k -> List.assoc_opt k tags) in
    check
      ("metal: "
      ^ String.concat ", " (List.map (fun (k, v) -> k ^ "=" ^ v) tags))
      (got = want) ""
  in
  let colour c = ("roof:colour", c) and material m = ("roof:material", m) in
  let shape s = ("roof:shape", s) in
  is [] None;
  is [ material "gold"; colour "#F4FA00" ] (Some H.Gold);
  is [ material "copper" ] (Some H.Copper);
  is [ material "copper"; colour "#8A4B2A" ] None;
  is [ colour "#ECC47F" ] (Some H.Gold);
  is [ colour "Gold" ] (Some H.Gold);
  is [ colour "#ECC47F"; shape "skillion" ] None;
  is [ colour "#8DF0B8" ] (Some H.Copper);
  is [ colour "#a3d8cc"; material "metal" ] (Some H.Copper);
  is [ colour "#a3d8cc"; material "grass" ] None;
  (* Painted, blue, slate, tiles, not a colour. *)
  List.iter
    (fun c -> is [ colour c ] None)
    [
      "#088a68";
      "#1d4b23";
      "#00ffff";
      "#2A2E52";
      "#aaaaaa";
      "#b9897f";
      "#faecbb";
      "#000000";
      "green";
      "#12";
      "#zzzzzz";
      "";
    ];
  check "metals: the same extents as the other slopes, up to 115 m"
    (List.for_all
       (fun metal ->
         List.for_all
           (fun level ->
             List.for_all
               (fun piece ->
                 let cls, bucket = H.slope ~piece ~level in
                 let made = H.of_metal metal cls in
                 List.mem made H.part_classes
                 && (H.metal made = if level <= 16 then Some metal else None)
                 && H.slope_piece made = Some piece
                 && extent (made, bucket) = extent (cls, bucket))
               (List.init (H.filling + 1) Fun.id))
           (List.init last (fun i -> i + 1)))
       [ H.Gold; H.Copper ]
    && H.of_metal H.Gold "building_part" = "building_part")
    "";
  check "classes: a byte is enough" (Style.count <= 256)
    (string_of_int Style.count)

(* ---- Tables ---- *)

(* In about 10 cm, near Paris. *)
let x0 = 23_000_000
let y0 = 488_000_000
let box x y w h = [ (x, y); (x + w, y); (x + w, y + h); (x, y + h) ]

let polygons l =
  let module P = F.Polygons in
  let col d f = Table.values d (List.map f l) in
  let xs (_, _, p) = List.map (fun (x, _) -> x0 + (10 * x)) p
  and ys (_, _, p) = List.map (fun (_, y) -> y0 + (10 * y)) p in
  let tags (_, t, _) = List.sort compare t in
  let least = List.fold_left min max_int
  and most = List.fold_left max min_int in
  Table.build P.def
    [
      col P.osm_type (fun _ -> "way");
      col P.osm_id (fun (id, _, _) -> id);
      col P.lons xs;
      col P.lats ys;
      col P.complete (fun _ -> true);
      col P.diagnostics (fun _ -> "");
      col P.rings (fun w -> [ 0; List.length (xs w) ]);
      col P.polygons (fun _ -> [ 0; 1 ]);
      col P.tag_keys (fun w -> List.map fst (tags w));
      col P.tag_values (fun w -> List.map snd (tags w));
      col P.min_lon (fun w -> least (xs w));
      col P.min_lat (fun w -> least (ys w));
      col P.max_lon (fun w -> most (xs w));
      col P.max_lat (fun w -> most (ys w));
      col P.hilbert (fun _ -> 0);
    ]

let features =
  let b l = ("building", "yes") :: l and p l = ("building:part", "yes") :: l in
  [
    (* By its two parts, one over a passage. *)
    (1, b [ ("height", "30") ], box 0 0 1000 1000);
    (2, p [ ("height", "60") ], box 0 0 500 1000);
    (3, p [ ("height", "30"); ("min_height", "9") ], box 500 0 500 1000);
    (* Itself: its part covers a quarter of it, and takes its height. *)
    (4, b [ ("height", "15") ], box 3000 0 1000 1000);
    (5, p [], box 3000 0 500 500);
    (* Said to be all in its parts. *)
    (6, ("building:part", "no") :: b [ ("height", "300") ], box 6000 0 1000 1000);
    (7, p [ ("building:levels", "2") ], box 6400 400 300 300);
    (* Alone. *)
    (8, b [], box 9000 0 1000 1000);
    (* Up to the north from the ground, 30 m. *)
    ( 9,
      p
        [
          ("height", "30");
          ("roof:height", "30");
          ("roof:shape", "skillion");
          ("roof:direction", "180");
        ],
      box 12000 0 1000 1000 );
    (* A spire over a tower. *)
    ( 10,
      p
        [
          ("height", "60");
          ("roof:height", "30");
          ("roof:shape", "pyramidal");
          ("roof:colour", "#ECC47F");
        ],
      box 15000 0 1000 1000 );
    (* An arch, up to the north over it: 10 m wide legs. *)
    ( 12,
      p
        [
          ("height", "30");
          ("roof:height", "30");
          ("roof:shape", "skillion");
          ("roof:direction", "180");
        ],
      [
        (21000, 0);
        (21100, 0);
        (21100, 700);
        (21900, 700);
        (21900, 0);
        (22000, 0);
        (22000, 1000);
        (21000, 1000);
      ] );
    (* A whole building of glass, a pyramid; one under the ground. *)
    ( 13,
      b
        [
          ("height", "21.65");
          ("roof:height", "21.65");
          ("roof:shape", "pyramidal");
          ("building:material", "glass");
        ],
      box 24000 0 350 350 );
    ( 14,
      b [ ("building:material", "glass"); ("location", "underground") ],
      box 27000 0 350 350 );
    (* A dome on a building that it covers little of: over its 30 m. *)
    (15, b [ ("height", "30") ], box 30000 0 1000 1000);
    (16, p [ ("roof:shape", "dome") ], box 30300 300 250 250);
    (* A small one. *)
    (17, p [ ("roof:shape", "onion") ], box 30901 901 40 40);
    (* Low roofs stay flat. *)
    ( 11,
      p [ ("height", "9"); ("roof:height", "1"); ("roof:shape", "pyramidal") ],
      box 18000 0 1000 1000 );
    (* Underground building:part must not cover an above-ground building or emit steps. *)
    (18, b [ ("height", "20") ], box 33000 0 1000 1000);
    ( 19,
      p
        [
          ("height", "20");
          ("roof:height", "10");
          ("roof:shape", "pyramidal");
          ("location", "underground");
        ],
      box 33000 0 1000 1000 );
    (* East/West skillion on a non-convex arch (vertical clip lines). *)
    ( 20,
      p
        [
          ("height", "30");
          ("roof:height", "30");
          ("roof:shape", "skillion");
          ("roof:direction", "270");
        ],
      [
        (36000, 0);
        (37000, 0);
        (37000, 1000);
        (36000, 1000);
        (36000, 900);
        (36700, 900);
        (36700, 100);
        (36000, 100);
      ] );
    (* A side of the Eiffel tower: only its slope, from a base of 9 m up to 60 m. *)
    ( 21,
      p
        [
          ("height", "60");
          ("min_height", "4");
          ("roof:height", "51");
          ("roof:shape", "skillion");
          ("roof:direction", "180");
          ("wall", "no");
        ],
      box 39000 0 1000 1000 );
  ]

let tables : Osm_render.Build.tables =
  let none = polygons [] in
  {
    points = none;
    lines = none;
    polygons = polygons features;
    coastlines = none;
    sea = none;
  }

(* By feature: the class and the bucket it gets. *)
let classes parts =
  let got = Hashtbl.create 16 in
  let given =
    E.func "given" Type.int
      [ (Type.int, F.Polygons.osm_id) ]
      (fun id ->
        let _, tags, _ = List.find (fun (i, _, _) -> i = id) features in
        Style.index
          (if List.mem_assoc "building" tags then "building"
           else "building_part"))
  in
  let id = E.as_ "id" F.Polygons.osm_id
  and cls = E.as_ "cls" (B.cls parts given)
  and bucket = E.as_ "bucket" (B.bucket parts ~cls:given (E.int 5)) in
  Q.scan tables.polygons
  |> Q.select [ id; cls; bucket ]
  |> Q.iter_batches (fun b ->
      let get c i = Slice.get (Batch.column b c) i in
      let id = E.col ~ty:Type.int "id"
      and cls = E.col ~ty:Type.int "cls"
      and bucket = E.col ~ty:Type.int "bucket" in
      for i = 0 to Batch.length b - 1 do
        Hashtbl.replace got (get id i) (Style.name (get cls i), get bucket i)
      done);
  got

(* The steps of the roofs: the feature, the class, the bucket, the ring in metres of the
   feature's units (10 cm east at the equator). *)
let steps parts =
  let got = ref [] in
  B.steps tables parts
  |> Q.iter_batches (fun b ->
      let get c i = Slice.get (Batch.column b c) i in
      for i = 0 to Batch.length b - 1 do
        let ring =
          List.combine
            (List.map (fun x -> float (x - x0) /. 10.) (get M.lons i))
            (List.map (fun y -> float (y - y0) /. 10.) (get M.lats i))
        in
        got :=
          (get M.osm_id i, Style.name (get M.cls i), get M.bucket i, ring)
          :: !got
      done);
  List.rev !got

let test_matching () =
  let parts = B.find tables in
  let cls = classes parts in
  let is id want =
    let name, bucket = Hashtbl.find cls id in
    let show = function
      | None -> "none"
      | Some (a, b) -> Printf.sprintf "%g-%g" a b
    in
    let got =
      if List.mem name H.part_classes then extent (name, bucket) else None
    in
    check
      (Printf.sprintf "matching: feature %d" id)
      (match want with
      | `Building -> name = "building" && bucket = 5
      | `By_parts -> name = "building_with_parts"
      | `Part e -> got = Some e
      | `Hidden -> name = H.hidden_part)
      (name ^ " " ^ show got)
  in
  is 1 `By_parts;
  is 2 (`Part (0., 60.));
  is 3 (`Part (9., 30.));
  is 4 `Building;
  is 5 (`Part (0., 15.));
  is 6 `By_parts;
  is 7 (`Part (0., 6.));
  is 8 `Building;
  is 9 `Hidden;
  is 10 (`Part (0., 30.));
  is 11 (`Part (0., 9.));
  is 12 `Hidden;
  is 13 `By_parts;
  is 14 `Building;
  is 15 `Building;
  is 16 (`Part (0., 30.));
  is 17 (`Part (0., 30.));
  is 18 `Building;
  is 20 `Hidden;
  is 21 `Hidden

let test_steps () =
  let all = steps (B.find tables) in
  let of_ id = List.filter (fun (i, _, _, _) -> i = id) all in
  check "steps: only of the roofs that are not flat"
    (List.sort_uniq compare (List.map (fun (i, _, _, _) -> i) all)
    = [ 9; 10; 12; 13; 16; 17; 20; 21 ])
    (String.concat ","
       (List.map string_of_int
          (List.sort_uniq compare (List.map (fun (i, _, _, _) -> i) all))));
  (* The height of the corners as the viewer works them out: the roof of the feature 9
     is that of a plane, 30 m high in 1000 units. *)
  let plane id =
    List.for_all
      (fun (_, cls, bucket, ring) ->
        match (H.slope_piece cls, extent (cls, bucket)) with
        | Some p, Some (base, top) when p <> H.filling ->
            let p = Array.of_list ring in
            let (xa, ya), (xb, yb) = (p.(0), p.(1)) in
            let l = Float.hypot (xb -. xa) (yb -. ya) in
            let h (x, y) =
              ((-.(yb -. ya) *. (x -. xa)) +. ((xb -. xa) *. (y -. ya))) /. l
            in
            let high = Array.fold_left (fun m q -> Float.max m (h q)) 0. p in
            Array.for_all
              (fun ((_, y) as q) ->
                let z = base +. (h q /. high *. (top -. base)) in
                Float.abs (z -. (30. *. y /. 1000.)) < 0.02)
              p
        | Some _, Some _ -> true
        | _ -> false)
      (of_ id)
  in
  check "steps: a slope is a plane" (plane 9) "";
  check "steps: so is that of an arch, and nothing is over its gap"
    (plane 12
    && List.for_all
         (fun (_, _, _, ring) ->
           let y = List.map snd ring and x = List.map fst ring in
           List.exists (fun y -> y > 699.) y
           || List.for_all (fun x -> x < 21100.5) x
           || List.for_all (fun x -> x > 21899.5) x)
         (of_ 12))
    "";
  let faces =
    List.filter (fun (_, cls, _, _) -> H.slope_piece cls <> None) (of_ 13)
  in
  (* In the map: a roof after the other, each at one place, in the order they are made. *)
  let placed = ref [] in
  let module T = Osm_render.Tiers in
  T.roofs tables (B.find tables) T.defaults.(Array.length T.defaults - 1)
  |> Q.iter_batches (fun b ->
      let get c i = Slice.get (Batch.column b c) i in
      for i = 0 to Batch.length b - 1 do
        placed :=
          ( get T.Feature.osm_id i,
            get T.Feature.hilbert i,
            Style.name (get T.Feature.cls i) )
          :: !placed
      done);
  let placed = List.rev !placed in
  check "steps: those of a roof all at one place, in order"
    (List.length placed = List.length all
    && List.length
         (List.sort_uniq compare (List.map (fun (i, h, _) -> (i, h)) placed))
       = 8
    && List.for_all
         (fun id ->
           List.filter_map
             (fun (i, _, c) -> if i = id then Some c else None)
             placed
           = List.map (fun (_, c, _, _) -> c) (of_ id))
         [ 9; 10; 12; 13; 16; 17; 20; 21 ])
    "";
  check "steps: E/W skillion arch leaves its gap empty"
    (of_ 20 <> []
    && List.for_all
         (fun (_, _, _, ring) ->
           let x = List.map fst ring and y = List.map snd ring in
           List.exists (fun x -> x > 36699.) x
           || List.for_all (fun y -> y < 100.5) y
           || List.for_all (fun y -> y > 899.5) y)
         (of_ 20))
    "";
  check "steps: no walls, nothing under the slope"
    (List.length (of_ 21) = 10
    && List.for_all
         (fun (_, cls, _, _) ->
           H.is_open cls
           && H.slope_piece cls = Some 0
           && List.mem cls H.part_classes)
         (of_ 21)
    && not (List.exists (fun (_, cls, _, _) -> H.is_open cls) (of_ 9)))
    (string_of_int (List.length (of_ 21)));
  check "steps: a pyramid of gold"
    (of_ 10 <> []
    && List.for_all (fun (_, cls, _, _) -> H.metal cls = Some H.Gold) (of_ 10))
    "";
  check "steps: a pyramid of glass on its four sides"
    (faces <> []
    && List.length faces mod 4 = 0
    && List.for_all (fun (_, cls, _, _) -> H.is_glass cls) (of_ 13)
    && List.exists
         (fun (_, _, _, ring) -> List.length (List.sort_uniq compare ring) = 3)
         faces)
    (string_of_int (List.length faces));
  (* Disk-spilled steps & multi-band partitioning must match default in-memory
     single-band output identically, including buildings straddling a band cut. *)
  let ref_bp = B.find tables in
  let spilled_bp = B.find_with ~band_limit:2 ~step_spill:2 tables in
  let sort_steps l = List.sort compare l in
  let roofs_of tbl bp =
    let acc = ref [] in
    T.roofs tbl bp T.defaults.(Array.length T.defaults - 1)
    |> Q.iter_batches (fun b ->
        let get c i = Slice.get (Batch.column b c) i in
        for i = 0 to Batch.length b - 1 do
          acc :=
            ( get T.Feature.osm_id i,
              get T.Feature.hilbert i,
              get T.Feature.cls i,
              get T.Feature.bucket i )
            :: !acc
        done);
    List.rev !acc
  in
  check "steps: disk-spilled find_with matches in-memory find"
    (sort_steps (steps ref_bp) = sort_steps (steps spilled_bp)
    && roofs_of tables ref_bp = roofs_of tables spilled_bp)
    "";
  (* Read long after they were found, as on a large map: the file must still be there. *)
  let later =
    let q = B.steps tables (B.find_with ~band_limit:2 ~step_spill:2 tables) in
    Gc.full_major ();
    Gc.full_major ();
    let n = ref 0 in
    match Q.iter_batches (fun b -> n := !n + Batch.length b) q with
    | () -> Ok !n
    | exception e -> Error (Printexc.to_string e)
  in
  check "steps: disk-spilled ones kept until they are read"
    (later = Ok (List.length (steps ref_bp)))
    (match later with Ok n -> string_of_int n | Error e -> e);
  (* Multi-band straddling test: parts across three 0.01-deg (100_000) longitude
     bins, with a building straddling the x = 100_000 band cut. *)
  let box_row id x0 y0 x1 y1 tags =
    (id, [ x0; x1; x1; x0 ], [ y0; y0; y1; y1 ], tags)
  in
  let band_rows =
    [
      (* Building 100 straddles x=100_000 (99_500..100_500), covered by parts 101 & 102 *)
      box_row 100 99_500 0 100_500 1000
        [ ("building", "yes"); ("height", "24") ];
      box_row 101 99_500 0 100_000 1000 [ ("building:part", "yes") ];
      box_row 102 100_000 0 100_500 1000
        [
          ("building:part", "yes");
          ("roof:shape", "pyramidal");
          ("roof:height", "6");
        ];
      (* Separate building+part in bin x=250_000 *)
      box_row 103 250_000 0 251_000 1000
        [
          ("building", "yes");
          ("height", "15");
          ("roof:shape", "pyramidal");
          ("roof:height", "5");
        ];
      box_row 104 250_100 100 250_300 300 [ ("building:part", "yes") ];
    ]
  in
  let band_poly =
    let xs = List.map (fun (_, x, _, _) -> x) band_rows
    and ys = List.map (fun (_, _, y, _) -> y) band_rows in
    let mn = List.map (fun l -> List.fold_left min max_int l)
    and mx = List.map (fun l -> List.fold_left max min_int l) in
    Table.build F.Polygons.def
      [
        Table.values F.Polygons.osm_type (List.map (fun _ -> "way") band_rows);
        Table.values F.Polygons.osm_id
          (List.map (fun (i, _, _, _) -> i) band_rows);
        Table.values F.Polygons.lons xs;
        Table.values F.Polygons.lats ys;
        Table.values F.Polygons.rings (List.map (fun _ -> [ 0; 4 ]) band_rows);
        Table.values F.Polygons.polygons
          (List.map (fun _ -> [ 0; 1 ]) band_rows);
        Table.values F.Polygons.min_lon (mn xs);
        Table.values F.Polygons.min_lat (mn ys);
        Table.values F.Polygons.max_lon (mx xs);
        Table.values F.Polygons.max_lat (mx ys);
        Table.values F.Polygons.complete (List.map (fun _ -> true) band_rows);
        Table.values F.Polygons.diagnostics (List.map (fun _ -> "") band_rows);
        Table.values F.Polygons.hilbert (List.map (fun _ -> 0) band_rows);
        Table.values F.Polygons.tag_keys
          (List.map (fun (_, _, _, t) -> List.map fst t) band_rows);
        Table.values F.Polygons.tag_values
          (List.map (fun (_, _, _, t) -> List.map snd t) band_rows);
      ]
  in
  let band_tables = { tables with polygons = band_poly } in
  let bp_one = B.find band_tables in
  let bp_many = B.find_with ~band_limit:1 ~step_spill:1 band_tables in
  let cls_of bp =
    let c0 =
      E.func "given_band" Type.int
        [ (Type.int, F.Polygons.osm_id) ]
        (fun id ->
          Style.index
            (if id = 100 || id = 103 then "building" else "building_part"))
    in
    Q.scan band_poly
    |> Q.select
         [
           F.Polygons.osm_id;
           B.cls bp c0 |> E.as_ "c";
           B.bucket bp ~cls:c0 (E.int 5) |> E.as_ "b";
         ]
    |> Q.to_rows
  in
  check "steps: multi-band straddling boundary matches single-band find"
    (cls_of bp_one = cls_of bp_many
    && roofs_of band_tables bp_one = roofs_of band_tables bp_many)
    ""

let () =
  test_levels ();
  test_metals ();
  test_matching ();
  test_steps ();
  if !failures > 0 then begin
    Printf.printf "%d failures\n" !failures;
    exit 1
  end
