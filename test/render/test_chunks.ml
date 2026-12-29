(* M6b chunked maps: chunk and manifest formats (round trip, corruption), the client's
   pure policies (tree search, tier choice, range coalescing, LRU), and on the data files
   (missing ones print SKIP): tiers (simplification bounds, ring validity, shattering
   conserves length and area), chunks (every feature of a tier in exactly one chunk,
   boxes containing the geometry, triangles conserving area), tree search equal to brute
   force on the real manifests, the lines joined end to end and the runs they are cut
   into in the last tier, and byte-identical rebuilds (hash stability). The same chunk
   checks on a format-v3 map (built on the tiers' grids, phase 2: chunks decoded to
   format 2 by Map_chunk_v3.to_chunk), with its own: origins and points on the grid,
   no triangle of zero area, and the points shared by two features of a tier before
   snapping shared after.

   OSM_NG_TEST_DB=DIR runs the extract checks on an existing assembled database too
   (e.g. Luxembourg), writing its tier tables there. *)

open Engine
open Map_format
module Build = Osm_render.Build
module Tiers = Osm_render.Tiers
module Chunk_build = Osm_render.Chunk_build
module Line_merge = Osm_render.Line_merge
module Content_cuts = Osm_render.Content_cuts
module Style = Osm_render.Style
module Geom = Spatial_geom.Geom
module Measure = Spatial_geom.Measure
module Tri_codec = Map_format.Tri_codec
module Map_digest = Osm_render.Map_digest
module Label_style = Osm_render.Label_style
module Poi_style = Osm_render.Poi_style

let housenumber_cls = Label_style.index "housenumber"
let failures = ref 0

let check name ok detail =
  if ok then Printf.printf "ok   %s\n%!" name
  else begin
    incr failures;
    Printf.printf "FAIL %s: %s\n%!" name detail
  end

module Astring_contains = struct
  let has s sub =
    let n = String.length s and k = String.length sub in
    let rec go i = i + k <= n && (String.sub s i k = sub || go (i + 1)) in
    go 0
end

let raises f =
  match f () with _ -> false | exception Container.Format_error _ -> true

let f32 a = Bigarray.Array1.of_array Bigarray.float32 Bigarray.c_layout a
let f64 a = Bigarray.Array1.of_array Bigarray.float64 Bigarray.c_layout a

let i32 a =
  Bigarray.Array1.of_array Bigarray.int32 Bigarray.c_layout
    (Array.map Int32.of_int a)

let src_of b = Container.source_of_string (Bytes.to_string b)
let br = Map_pack.break

(* ---- Synthetic formats ---- *)

let synthetic_chunk () : Map_chunk.t =
  (* Group (2, 0): a filled triangle (fill only: no closing point, no break); group
     (5, 1): one polyline. *)
  let info c b = Map_chunk.info ~cls:c ~bucket:b ~osm_type:Way ~piece:false in
  let w = Tri_codec.writer () in
  assert (Tri_codec.add_feature w [| 0; 1; 2 |] = None);
  {
    tier = 3;
    origin_x = 100.;
    origin_y = -50.;
    box = { min_x = 100.; min_y = -50.; max_x = 103.; max_y = -48. };
    points = f32 [| 0.; 0.; 1.; 0.; 0.; 1.; 1.; 1.; 3.; 2.; br; br |];
    groups =
      [|
        {
          cls = 2;
          bucket = 0;
          point_first = 0;
          point_count = 3;
          index_first = 0;
          index_count = 3;
          feature_first = 0;
          feature_count = 1;
        };
        {
          cls = 5;
          bucket = 1;
          point_first = 3;
          point_count = 3;
          index_first = 3;
          index_count = 0;
          feature_first = 1;
          feature_count = 1;
        };
      |];
    coded = { topology = Tri_codec.topology w; bits = Tri_codec.bits w };
    feat_point = i32 [| 0; 3 |];
    feat_info =
      Bigarray.Array1.of_array Bigarray.int32 Bigarray.c_layout
        [| info 2 0; info 5 1 |];
    feat_id = f64 [| 42.; 1e10 |];
  }

let arr a = Array.init (Bigarray.Array1.dim a) (Bigarray.Array1.get a)

let same_chunk (a : Map_chunk.t) (b : Map_chunk.t) =
  a.tier = b.tier && a.origin_x = b.origin_x && a.origin_y = b.origin_y
  && a.box = b.box
  && arr a.points = arr b.points
  && a.groups = b.groups && a.coded = b.coded
  && arr a.feat_point = arr b.feat_point
  && arr a.feat_info = arr b.feat_info
  && arr a.feat_id = arr b.feat_id

let test_chunk_format () =
  let c = synthetic_chunk () in
  let b = Map_chunk.to_bytes c in
  let r = Map_chunk.read (src_of b) in
  check "chunk round trip" (same_chunk c r) "differs";
  check "chunk rewrite identical"
    (Bytes.equal b (Map_chunk.to_bytes r))
    "bytes differ";
  check "chunk decodes its triangle"
    (match Tri_codec.decode r with
    | U16 a -> arr a = [| 0; 1; 2 |]
    | U32 _ -> false)
    "differs";
  check "chunk round trip, no triangles"
    (let c0 =
       {
         c with
         coded = { topology = ""; bits = "" };
         groups =
           Array.map
             (fun (g : Map_chunk.group) ->
               { g with index_count = 0; index_first = 0 })
             c.groups;
       }
     in
     same_chunk c0 (Map_chunk.read (src_of (Map_chunk.to_bytes c0)))
     && Map_chunk.triangle_count c0 = 0)
    "differs";
  check "chunk feature info"
    (Map_chunk.info_cls r.feat_info.{1} = 5
    && Map_chunk.info_bucket r.feat_info.{1} = 1
    && Map_chunk.info_osm_type r.feat_info.{1} = Way
    && not (Map_chunk.info_piece r.feat_info.{1}))
    "";
  let bad name c' =
    check
      ("chunk rejected: " ^ name)
      (raises (fun () -> Map_chunk.read (src_of (Map_chunk.to_bytes c'))))
      "accepted"
  in
  bad "group ranges not contiguous"
    {
      c with
      groups = [| c.groups.(0); { (c.groups.(1)) with point_first = 4 } |];
    };
  bad "groups not sorted" { c with groups = [| c.groups.(1); c.groups.(0) |] };
  bad "index range not a multiple of 3"
    {
      c with
      groups =
        [|
          { (c.groups.(0)) with index_count = 2 };
          { (c.groups.(1)) with index_first = 2 };
        |];
    };
  check "coded triangles beyond their feature rejected"
    (raises (fun () ->
         let w = Tri_codec.writer () in
         ignore
           (Tri_codec.add_feature w [| 0; 1; 5 |] : Tri_codec.failure option);
         Tri_codec.decode
           {
             c with
             coded =
               { topology = Tri_codec.topology w; bits = Tri_codec.bits w };
           }))
    "accepted";
  (* Version 1 (explicit indices, rings: M6b, M6c) is refused, saying to rebuild. *)
  let v1 = Bytes.copy b in
  Bytes.set_int32_le v1 8 1l;
  check "chunk of format version 1 rejected, with a hint"
    (match Map_chunk.read (src_of v1) with
    | _ -> false
    | exception Container.Format_error m -> Astring_contains.has m "rebuild")
    "accepted or no hint";
  bad "feature class differs from its group"
    {
      c with
      feat_info =
        Bigarray.Array1.of_array Bigarray.int32 Bigarray.c_layout
          [| c.feat_info.{1}; c.feat_info.{1} |];
    };
  check "chunk truncated rejected"
    (raises (fun () ->
         Map_chunk.read (src_of (Bytes.sub b 0 (Bytes.length b - 1)))))
    "accepted";
  let corrupt = Bytes.copy b in
  Bytes.set corrupt 3 'X';
  check "chunk bad magic rejected"
    (raises (fun () -> Map_chunk.read (src_of corrupt)))
    "accepted";
  (* A chunk inside a larger buffer (a coalesced range): read through a sub-source. *)
  let file = Bytes.cat (Bytes.make 128 '\001') b in
  let sub = Container.sub_source (src_of file) ~pos:128 ~len:(Bytes.length b) in
  check "chunk through a sub-source"
    (same_chunk c (Map_chunk.read sub))
    "differs";
  check "misaligned sub-source rejected"
    (raises (fun () -> Container.sub_source (src_of file) ~pos:100 ~len:10))
    "accepted"

(* Tiers.clip_lines against Clip.line on every line, cell after cell over the lines'
   bounding box: random walks with long and short steps, axis-parallel steps, repeated
   vertices and vertices on the grid lines. *)
(* Line_merge.chains_with_cycles (on int arrays) against the implementation it replaced
   (hash tables and lists): random pairings of the ends of sparse way ids, directed or
   not, with repeated links, and faulty inputs (an end with two partners, a way linked
   to itself) raising the same error. *)
(* The priorities of the points of interest (December 17, 2026): below 1,000,000, the
   groups apart whatever the size term (each group's least priority, unnamed node of its
   last category, above the next group's greatest, named area of 64,000 square metres
   or more of its first), a large area some ranks ahead of a node of its group. *)
let test_poi_priorities () =
  let n = Poi_style.count in
  let p cat ~named ~ground_m2 =
    Poi_style.priority ~cat ~group:Poi_style.categories.(cat).group ~named
      ~ground_m2
  in
  let group cat = Poi_style.categories.(cat).group in
  let groups = List.sort_uniq compare (List.init n group) in
  let range g =
    let cats = List.filter (fun c -> group c = g) (List.init n Fun.id) in
    ( List.fold_left min max_int
        (List.map (fun c -> p c ~named:false ~ground_m2:0.) cats),
      List.fold_left max min_int
        (List.map (fun c -> p c ~named:true ~ground_m2:1e9) cats) )
  in
  let rec apart = function
    | g :: (h :: _ as rest) -> fst (range g) > snd (range h) && apart rest
    | _ -> true
  in
  let cat = Poi_style.index in
  check "points of interest: priorities below 1,000,000, the groups apart"
    (snd (range (List.hd groups)) < 1_000_000
    && apart groups
    && snd (range (List.nth groups (List.length groups - 1)))
       > Label_style.classes.(Label_style.index "housenumber").base
    && fst (range (List.nth groups (List.length groups - 1)))
       > Label_style.classes.(Label_style.index "housenumber").base)
    (String.concat "; "
       (List.map
          (fun g ->
            let lo, hi = range g in
            Printf.sprintf "group %d: %d to %d" g lo hi)
          groups));
  (* The Opéra Garnier (a theatre promoted, 10,200 square metres) after a rail station
     node, before a museum node; an area of 1,000 square metres or less as a node; a
     pharmacy node before a supermarket of 4,000 square metres. *)
  let opera = p (cat "major_theatre") ~named:true ~ground_m2:10_200.
  and museum = p (cat "museum") ~named:true ~ground_m2:0.
  and station = p (cat "rail_station") ~named:true ~ground_m2:0. in
  check "points of interest: a large area some ranks ahead of a node"
    (opera > museum && opera < station
    && p (cat "museum") ~named:true ~ground_m2:1_000. = museum
    && p (cat "pharmacy") ~named:true ~ground_m2:0.
       > p (cat "supermarket") ~named:true ~ground_m2:4_000.)
    (Printf.sprintf "opera %d, museum %d, station %d" opera museum station)

let test_chains () =
  let reference ?(directed = false) links =
    let open Line_merge in
    let code way last = (2 * way) + Bool.to_int last
    and way_of e = e asr 1
    and is_last e = e land 1 = 1 in
    let partner = Hashtbl.create 16 in
    let link e f =
      match Hashtbl.find_opt partner e with
      | Some g when g <> f ->
          invalid_arg "Line_merge.chains: an end with two partners"
      | _ -> Hashtbl.replace partner e f
    in
    Array.iter
      (fun (w, l, v, m) ->
        if w = v then invalid_arg "Line_merge.chains: a way linked to itself";
        let e = code w l and f = code v m in
        link e f;
        link f e)
      links;
    let ways =
      Hashtbl.fold (fun e _ acc -> way_of e :: acc) partner []
      |> List.sort_uniq compare |> Array.of_list
    in
    let visited = Hashtbl.create 16 in
    let out = ref [] in
    let walk ~cycle w rev =
      let members = ref [] in
      let rec go w rev =
        Hashtbl.replace visited w ();
        members := (w, rev) :: !members;
        match Hashtbl.find_opt partner (code w (not rev)) with
        | None -> ()
        | Some e ->
            if not (Hashtbl.mem visited (way_of e)) then
              go (way_of e) (is_last e)
      in
      go w rev;
      let members = List.rev !members in
      let chain = List.fold_left (fun m (w, _) -> min m w) max_int members in
      List.iteri
        (fun seq (member, reversed) ->
          out := ({ member; chain; seq; reversed }, cycle) :: !out)
        members
    in
    Array.iter
      (fun w ->
        if not (Hashtbl.mem visited w) then
          let first_free = not (Hashtbl.mem partner (code w false)) in
          let last_free = not (Hashtbl.mem partner (code w true)) in
          if first_free then walk ~cycle:false w false
          else if last_free && not directed then walk ~cycle:false w true)
      ways;
    Array.iter
      (fun w -> if not (Hashtbl.mem visited w) then walk ~cycle:true w false)
      ways;
    let a = Array.of_list !out in
    Array.sort
      (fun ((p : place), _) ((q : place), _) -> compare p.member q.member)
      a;
    a
  in
  let outcome f =
    match f () with r -> Ok r | exception Invalid_argument m -> Error m
  in
  let rnd = Random.State.make [| 23 |] in
  let bad = ref 0 and faulty = ref 0 in
  for t = 1 to 3000 do
    let n = 1 + Random.State.int rnd 40 in
    let ids =
      Array.init n (fun _ ->
          Random.State.int rnd (if t mod 2 = 0 then 60 else 1_000_000_000))
    in
    let ends = Array.init (2 * n) (fun e -> (ids.(e / 2), e land 1 = 1)) in
    (* A random matching of the ends. *)
    for i = Array.length ends - 1 downto 1 do
      let j = Random.State.int rnd (i + 1) in
      let x = ends.(i) in
      ends.(i) <- ends.(j);
      ends.(j) <- x
    done;
    let links = ref [] in
    for p = 0 to n - 1 do
      let w, l = ends.(2 * p) and v, m = ends.((2 * p) + 1) in
      if w <> v && Random.State.int rnd 5 > 0 then begin
        links := (w, l, v, m) :: !links;
        if Random.State.int rnd 20 = 0 then links := (v, m, w, l) :: !links
      end
    done;
    if t mod 10 = 0 && !links <> [] then begin
      incr faulty;
      let w, l, _, _ = List.hd !links in
      links :=
        (if Random.State.bool rnd then (w, l, w, not l) else (w, l, w + 1, false))
        :: !links
    end;
    let links = Array.of_list (List.rev !links)
    and directed = Random.State.bool rnd in
    if
      outcome (fun () -> Line_merge.chains_with_cycles ~directed links)
      <> outcome (fun () -> reference ~directed links)
    then incr bad
  done;
  (* One long path and many short ones (France's largest group: a few million links). *)
  let n = 1_000_000 in
  let links =
    Array.init (n - 1) (fun i ->
        if i mod 1000 = 999 then (3 * i, true, (3 * i) + 1, true)
        else (3 * (i + 1), false, 3 * i, true))
  in
  let t0 = Unix.gettimeofday () in
  let got = Line_merge.chains_with_cycles links in
  let t1 = Unix.gettimeofday () in
  let want = reference links in
  let t2 = Unix.gettimeofday () in
  check
    (Printf.sprintf
       "chains_with_cycles = the previous implementation (3000 random cases, \
        %d faulty; %d links: %.2f s, before %.2f s)"
       !faulty (n - 1) (t1 -. t0) (t2 -. t1))
    (!bad = 0 && got = want)
    (Printf.sprintf "%d cases differ" !bad)

let test_clip_lines () =
  let rnd = Random.State.make [| 17 |] in
  let reference ~cell lines =
    let fd a = if a >= 0 then a / cell else -((-a + cell - 1) / cell) in
    let all = List.concat_map Geom.Coords.to_list lines in
    let xs = List.map fst all and ys = List.map snd all in
    let mn = List.fold_left min max_int and mx = List.fold_left max min_int in
    let out = ref [] in
    for j = fd (mn ys) to fd (mx ys) do
      for i = fd (mn xs) to fd (mx xs) do
        let r =
          {
            Spatial_geom.Clip.xmin = i * cell;
            xmax = (i + 1) * cell;
            ymin = j * cell;
            ymax = (j + 1) * cell;
          }
        in
        let b = Geom.Builder.create () in
        List.iter (fun c -> Spatial_geom.Clip.line r c b) lines;
        if Geom.Builder.num_parts b > 0 then
          out := Geom.Builder.multi_line b :: !out
      done
    done;
    List.rev !out
  in
  let pieces l = List.map Geom.Multi_line.to_lists l in
  let bad = ref 0 and total = ref 0 in
  for t = 1 to 3000 do
    let cell = [| 7; 10; 100; 1000 |].(t mod 4) in
    let line () =
      let n = 1 + Random.State.int rnd 30 in
      let x = ref (Random.State.int rnd (20 * cell) - (10 * cell))
      and y = ref (Random.State.int rnd (20 * cell) - (10 * cell)) in
      Geom.Coords.of_list
        (List.init n (fun _ ->
             (* Steps of up to a few cells (the bounding box stays small for the reference). *)
             let step =
               [| 0; 3; cell / 2; cell; 4 * cell |].(Random.State.int rnd 5)
             in
             (match Random.State.int rnd 6 with
             | 0 -> x := !x + Random.State.int rnd ((2 * step) + 1) - step
             | 1 -> y := !y + Random.State.int rnd ((2 * step) + 1) - step
             | 2 -> x := !x / cell * cell (* on a grid line *)
             | _ ->
                 x := !x + Random.State.int rnd ((2 * step) + 1) - step;
                 y := !y + Random.State.int rnd ((2 * step) + 1) - step);
             (!x, !y)))
    in
    let lines = List.init (1 + Random.State.int rnd 4) (fun _ -> line ()) in
    let got = pieces (Tiers.clip_lines ~cell lines)
    and want = pieces (reference ~cell lines) in
    total := !total + List.length want;
    if got <> want then incr bad
  done;
  check
    (Printf.sprintf
       "clip_lines = Clip.line cell by cell (3000 random cases, %d cells with \
        pieces)"
       !total)
    (!bad = 0)
    (Printf.sprintf "%d cases differ" !bad)

let random_boxes rnd n ~spread ~size =
  Array.init n (fun _ ->
      let x = Random.State.float rnd spread
      and y = Random.State.float rnd spread in
      let w = Random.State.float rnd size and h = Random.State.float rnd size in
      { Map_chunk.min_x = x; min_y = y; max_x = x +. w; max_y = y +. h })

let synthetic_manifest ~fanout ~counts =
  let rnd = Random.State.make [| 7 |] in
  let chunks = ref []
  and tiers = ref []
  and nodes = ref []
  and offset = ref 0.
  and first = ref 0 in
  List.iteri
    (fun k n ->
      let boxes =
        random_boxes rnd n ~spread:1000. ~size:(50. *. float (k + 1))
      in
      Array.iter
        (fun box ->
          let length = 64 + Random.State.int rnd 1000 in
          chunks :=
            {
              Map_manifest.offset = !offset;
              length;
              prefix = length;
              box;
              features = 1;
              points = 1;
              hash = String.make 16 'h';
              tail_hash = Map_manifest.empty_hash Blake2b_128;
            }
            :: !chunks;
          offset := Float.of_int ((int_of_float !offset + length + 63) / 64 * 64))
        boxes;
      nodes := Map_manifest.levels ~fanout boxes :: !nodes;
      tiers :=
        {
          Map_manifest.min_zoom = float k;
          max_zoom =
            (if k = List.length counts - 1 then infinity else float (k + 1));
          tolerance_m = 1.;
          grid_m = 2.;
          chunk_first = !first;
          chunk_count = n;
        }
        :: !tiers;
      first := !first + n)
    counts;
  (* Label chunks after every geometry chunk, with trees of their own. *)
  let label_tiers = ref [] and label_nodes = ref [] in
  List.iteri
    (fun k _ ->
      let n = [| 2; 3; 0; 40 |].(k mod 4) in
      let boxes = random_boxes rnd n ~spread:1000. ~size:200. in
      Array.iter
        (fun box ->
          let length = 64 + Random.State.int rnd 300 in
          chunks :=
            {
              Map_manifest.offset = !offset;
              length;
              prefix = length;
              box;
              features = 3;
              points = 9;
              hash = String.make 16 'l';
              tail_hash = Map_manifest.empty_hash Blake2b_128;
            }
            :: !chunks;
          offset := Float.of_int ((int_of_float !offset + length + 63) / 64 * 64))
        boxes;
      label_nodes := Map_manifest.levels ~fanout boxes :: !label_nodes;
      label_tiers :=
        { Map_manifest.label_first = !first; label_count = n } :: !label_tiers;
      first := !first + n)
    counts;
  let style : Map_labels.style =
    {
      name = "city";
      placement = Point;
      size_px = 14.;
      bold = true;
      italic = false;
      colour = { r = 0.25; g = 0.25; b = 0.25; a = 1. };
      halo = { r = 1.; g = 1.; b = 1.; a = 0.75 };
      halo_px = 1.5;
      repeat_px = 200.;
      max_angle = 40.;
      padding_px = 2.;
      uppercase = false;
      tracking_px = 0.;
      wrap_chars = 0;
      offset_px = 0.;
      shield = None;
    }
  in
  let paint =
    {
      Map_pack.colour = { r = 1.; g = 0.5; b = 0.25; a = 1. };
      width = { metres = 2.; min_px = 1.; max_px = 4. };
      extra_px = 0.;
      min_zoom = 3.;
      fade_zoom = 3.25;
      dash = None;
      pattern = None;
      offset = None;
    }
  in
  {
    Map_manifest.frame =
      {
        origin_x = 1e6;
        origin_y = 5e6;
        min_x = -1.;
        min_y = -2.;
        max_x = 3.;
        max_y = 4.;
        units_per_metre = 1.5;
      };
    background = { r = 0.9; g = 0.9; b = 0.9; a = 1. };
    classes = [| "a"; "b" |];
    layers =
      [|
        { cls = 0; bucket = 0; kind = Triangles; pass = Fill; z = 1; paint };
        { cls = 1; bucket = 1; kind = Segments; pass = Inline; z = 5; paint };
      |];
    buckets = 2;
    layer_step = 50;
    fanout;
    tiers = Array.of_list (List.rev !tiers);
    chunks = Array.of_list (List.rev !chunks);
    nodes = Array.of_list (List.rev !nodes);
    label_classes =
      [|
        style;
        {
          style with
          name = "road";
          placement = Line;
          bold = false;
          italic = true;
        };
      |];
    label_tiers = Array.of_list (List.rev !label_tiers);
    label_nodes = Array.of_list (List.rev !label_nodes);
    data = "x.chunks";
    data_length = !offset;
    data_parts = [||];
    chunk_format = 2;
    content_hash = Blake2b_128;
    paging = Map_manifest.unpaged;
    extras = Map_manifest.no_extras;
  }

(* The manifest as a map of format 3: its geometry chunks have a geometry prefix shorter
   than the chunk and a tail hash (the hashes are not those of any bytes). *)
let as_format3 ?(content_hash = Map_manifest.Blake2b_128) (m : Map_manifest.t) =
  {
    m with
    chunk_format = 3;
    content_hash;
    chunks =
      Array.mapi
        (fun i (c : Map_manifest.chunk) ->
          if Map_manifest.is_label_chunk m i then c
          else
            {
              c with
              prefix = c.length - 1 - (i mod 7);
              tail_hash = String.make 16 (Char.chr (65 + (i mod 26)));
            })
        m.chunks;
  }

let round32 x = Int32.float_of_bits (Int32.bits_of_float x)

(* Version 13: area patterns, on fills, with and without dashes and label sets; older
   versions read without them; strict validation. *)
let test_patterns ~bad ~bad_bytes (m : Map_manifest.t) (m8 : Map_manifest.t)
    (m9 : Map_manifest.t) =
  let with_pattern ?(layer = 0) q (m : Map_manifest.t) =
    {
      m with
      layers =
        Array.mapi
          (fun i (l : Map_manifest.layer) ->
            if i = layer then { l with paint = { l.paint with pattern = q } }
            else l)
          m.layers;
    }
  in
  let hatch =
    {
      Map_pack.kind = Hatch;
      spacing_px = 8.;
      row_px = 0.;
      size_px = 1.;
      thickness_px = 0.;
      angle = 45.;
      stagger = false;
    }
  in
  let crosses =
    {
      Map_pack.kind = Crosses;
      spacing_px = 14.;
      row_px = 14.;
      size_px = 6.;
      thickness_px = 1.25;
      angle = 0.;
      stagger = true;
    }
  in
  let dash =
    Some
      {
        Map_pack.dash_px = 3.;
        gap_px = 2.;
        dash_w = 3.5;
        gap_w = 2.;
        round = false;
        ornament = false;
      }
  in
  let with_dash (m : Map_manifest.t) =
    {
      m with
      layers =
        Array.mapi
          (fun i (l : Map_manifest.layer) ->
            if i = 1 then { l with paint = { l.paint with dash } } else l)
          m.layers;
    }
  in
  List.iter
    (fun (name, base, q) ->
      let m13 = with_pattern (Some q) base in
      let b = Map_manifest.to_bytes m13 in
      let r = Map_manifest.read (src_of b) in
      check
        ("manifest of version 13 " ^ name ^ ": read back, rewrite identical")
        (Bytes.get_int32_le b 8 = 13l
        && r.layers.(0).paint.pattern = Some q
        && Option.is_none r.layers.(1).paint.pattern
        && r.layers.(1).paint.dash = base.layers.(1).paint.dash
        && r.extras = base.extras && r.chunks = m13.chunks
        && Map_manifest.has_patterns r
        && Bytes.equal b (Map_manifest.to_bytes r))
        "differs";
      (* Its bytes called version 12: read without patterns (the section is not read). *)
      let b' = Bytes.copy b in
      Bytes.set_int32_le b' 8 12l;
      check
        ("manifest of version 13 " ^ name ^ " called version 12: no pattern")
        (match Map_manifest.read (src_of b') with
        | r12 ->
            (not (Map_manifest.has_patterns r12))
            && r12.layers.(1).paint.dash = base.layers.(1).paint.dash
        | exception Container.Format_error _ ->
            (* Without label sets, version 12 needs... nothing more: it reads. *)
            false)
        "")
    [
      ("(a hatch, no label sets)", m8, hatch);
      ("(crosses, label sets)", m9, crosses);
      ("(a hatch, dashes, label sets)", with_dash m9, hatch);
    ];
  check "manifest without patterns: as before (version 8, 9 or 11)"
    (Bytes.get_int32_le (Map_manifest.to_bytes m8) 8 = 8l
    && Bytes.get_int32_le (Map_manifest.to_bytes (with_dash m9)) 8 = 11l
    && Map_manifest.version_of ~patterns:true ~chunk_format:3
         ~content_hash:Sha256_128 ()
       = 13
    && (match
          Map_manifest.version_of ~patterns:true ~chunk_format:2
            ~content_hash:Blake2b_128 ()
        with
      | _ -> false
      | exception Invalid_argument _ -> true)
    && raises (fun () -> Map_manifest.check (with_pattern (Some hatch) m)))
    "";
  check "map pack: no pattern written"
    (match
       Map_pack.to_bytes
         {
           frame = m.frame;
           background = m.background;
           classes = m.classes;
           batches =
             [|
               {
                 cls = 0;
                 kind = Triangles;
                 pass = Fill;
                 z = 1;
                 first = 0;
                 count = 0;
                 paint = { (m.layers.(0).paint) with pattern = Some hatch };
               };
             |];
           fill_xy = f32 [||];
           fill_idx = Bigarray.Array1.create Bigarray.int32 Bigarray.c_layout 0;
           line_xy = f32 [||];
         }
     with
    | _ -> false
    | exception Invalid_argument _ -> true)
    "written";
  let bad_pattern name q =
    bad ("version 13: " ^ name) (with_pattern (Some q) m8)
  in
  bad_pattern "spacing 1" { hatch with spacing_px = 1. };
  bad_pattern "spacing 300" { hatch with spacing_px = 300. };
  bad_pattern "size over the spacing" { hatch with size_px = 9. };
  bad_pattern "size 0" { hatch with size_px = 0. };
  bad_pattern "nan angle" { hatch with angle = nan };
  bad_pattern "angle 400" { hatch with angle = 400. };
  bad_pattern "infinite spacing" { hatch with spacing_px = infinity };
  bad_pattern "a grid's row 0" { crosses with row_px = 0. };
  bad_pattern "crosses without thickness" { crosses with thickness_px = 0. };
  bad_pattern "negative thickness" { hatch with thickness_px = -1. };
  bad "version 13: a pattern on a stroke"
    (with_pattern ~layer:1 (Some hatch) m8);
  (* The section's values, byte by byte: kind, stagger, layer index and order. *)
  let b = Map_manifest.to_bytes (with_pattern (Some crosses) m8) in
  let c = Container.read ~magic:Map_manifest.magic ~version:13 (src_of b) in
  match Container.find c "patterns" with
  | None -> check "patterns section" false "missing"
  | Some e ->
      let set j v =
        let b' = Bytes.copy b in
        Bytes.set_int32_le b' (e.offset + (4 * j)) (Int32.bits_of_float v);
        b'
      in
      bad_bytes "version 13: pattern kind 5" (set 1 5.);
      bad_bytes "version 13: pattern kind 0" (set 1 0.);
      bad_bytes "version 13: pattern stagger 2" (set 7 2.);
      bad_bytes "version 13: pattern of layer 2 (of 2)" (set 0 2.);
      bad_bytes "version 13: pattern of layer -1" (set 0 (-1.));
      bad_bytes "version 13: pattern of layer 0.5" (set 0 0.5);
      bad_bytes "version 13: a pattern on the stroke layer 1" (set 0 1.);
      bad_bytes "version 13: pattern spacing 0" (set 2 0.)

(* Version 13 too: strokes beside their lines (the section [offsets]), alone and with
   a pattern, dashes and label sets; older versions read without offsets. *)
let test_offsets ~bad ~bad_bytes (m : Map_manifest.t) (m8 : Map_manifest.t)
    (m9 : Map_manifest.t) =
  let with_offset ?(layer = 1) o (m : Map_manifest.t) =
    {
      m with
      layers =
        Array.mapi
          (fun i (l : Map_manifest.layer) ->
            if i = layer then { l with paint = { l.paint with offset = o } }
            else l)
          m.layers;
    }
  in
  let lane =
    {
      Map_pack.ref_width = { metres = 6.5; min_px = 0.8; max_px = 17. };
      ref_k = -0.5;
      px = 0.75;
    }
  and ticks =
    {
      Map_pack.ref_width = { metres = 0.; min_px = 0.; max_px = 0. };
      ref_k = 0.;
      px = -2.5;
    }
  in
  let hatch =
    {
      Map_pack.kind = Hatch;
      spacing_px = 8.;
      row_px = 0.;
      size_px = 1.;
      thickness_px = 0.;
      angle = 45.;
      stagger = false;
    }
  in
  let with_hatch (m : Map_manifest.t) =
    {
      m with
      layers =
        Array.mapi
          (fun i (l : Map_manifest.layer) ->
            if i = 0 then
              { l with paint = { l.paint with pattern = Some hatch } }
            else l)
          m.layers;
    }
  in
  (* The values as stored: 32-bit floats (0.8 px reads back as 0.800000012). *)
  let single x = Int32.float_of_bits (Int32.bits_of_float x) in
  let stored (o : Map_pack.offset) =
    {
      Map_pack.ref_width =
        {
          Map_pack.metres = single o.ref_width.metres;
          min_px = single o.ref_width.min_px;
          max_px = single o.ref_width.max_px;
        };
      ref_k = single o.ref_k;
      px = single o.px;
    }
  in
  List.iter
    (fun (name, base, o) ->
      let m13 = with_offset (Some o) base in
      let b = Map_manifest.to_bytes m13 in
      let r = Map_manifest.read (src_of b) in
      check
        ("manifest of version 13 " ^ name ^ ": read back, rewrite identical")
        (Bytes.get_int32_le b 8 = 13l
        && r.layers.(1).paint.offset = Some (stored o)
        && Option.is_none r.layers.(0).paint.offset
        && r.layers.(0).paint.pattern = base.layers.(0).paint.pattern
        && r.extras = base.extras && r.chunks = m13.chunks
        && Map_manifest.has_offsets r
        && Bytes.equal b (Map_manifest.to_bytes r))
        "differs";
      let b' = Bytes.copy b in
      Bytes.set_int32_le b' 8 12l;
      check
        ("manifest of version 13 " ^ name ^ " called version 12: no offset")
        (match Map_manifest.read (src_of b') with
        | r12 ->
            (not (Map_manifest.has_offsets r12))
            && not (Map_manifest.has_patterns r12)
        | exception Container.Format_error _ -> false)
        "")
    [
      ("(a lane, no label sets)", m8, lane);
      ("(ticks, label sets)", m9, ticks);
      ("(a lane, a pattern, label sets)", with_hatch m9, lane);
    ];
  check "manifest without offsets: as before"
    (Bytes.get_int32_le (Map_manifest.to_bytes m8) 8 = 8l
    && Map_manifest.version_of ~offsets:true ~chunk_format:3
         ~content_hash:Sha256_128 ()
       = 13
    && (match
          Map_manifest.version_of ~offsets:true ~chunk_format:2
            ~content_hash:Blake2b_128 ()
        with
      | _ -> false
      | exception Invalid_argument _ -> true)
    && raises (fun () -> Map_manifest.check (with_offset (Some lane) m)))
    "";
  check "map pack: no offset written"
    (match
       Map_pack.to_bytes
         {
           frame = m.frame;
           background = m.background;
           classes = m.classes;
           batches =
             [|
               {
                 cls = 0;
                 kind = Segments;
                 pass = Inline;
                 z = 1;
                 first = 0;
                 count = 0;
                 paint = { (m.layers.(1).paint) with offset = Some lane };
               };
             |];
           fill_xy = f32 [||];
           fill_idx = Bigarray.Array1.create Bigarray.int32 Bigarray.c_layout 0;
           line_xy = f32 [||];
         }
     with
    | _ -> false
    | exception Invalid_argument _ -> true)
    "written";
  let bad_offset name o =
    bad ("version 13: " ^ name) (with_offset (Some o) m8)
  in
  bad_offset "offset of 5 widths" { lane with ref_k = 5. };
  bad_offset "offset of 65 px" { lane with px = -65. };
  bad_offset "nan offset" { lane with px = nan };
  bad_offset "reference min over max"
    { lane with ref_width = { metres = 6.5; min_px = 18.; max_px = 17. } };
  bad_offset "reference of 2 km"
    { lane with ref_width = { metres = 2000.; min_px = 0.; max_px = 17. } };
  bad_offset "infinite reference"
    { lane with ref_width = { metres = infinity; min_px = 0.; max_px = 17. } };
  bad "version 13: an offset on a fill" (with_offset ~layer:0 (Some lane) m8);
  let b = Map_manifest.to_bytes (with_offset (Some lane) m8) in
  let c = Container.read ~magic:Map_manifest.magic ~version:13 (src_of b) in
  match Container.find c "offsets" with
  | None -> check "offsets section" false "missing"
  | Some e ->
      let set j v =
        let b' = Bytes.copy b in
        Bytes.set_int32_le b' (e.offset + (4 * j)) (Int32.bits_of_float v);
        b'
      in
      bad_bytes "version 13: offset of layer 2 (of 2)" (set 0 2.);
      bad_bytes "version 13: offset of layer -1" (set 0 (-1.));
      bad_bytes "version 13: offset of layer 0.5" (set 0 0.5);
      bad_bytes "version 13: an offset on the fill layer 0" (set 0 0.);
      bad_bytes "version 13: offset of 9 widths" (set 1 9.);
      bad_bytes "version 13: reference max_px 300" (set 5 300.);
      (* Version 14: extended label style fields (uppercase, tracking, wrap, offset,
     shields). Older versions read without them; format 2 rejects them. *)
      let sh : Map_labels.shield =
        {
          fill = { r = 0.25; g = 0.5; b = 0.75; a = 1. };
          border = { r = 1.; g = 1.; b = 1.; a = 1. };
          border_px = 1.5;
          pad_x = 5.;
          pad_y = 2.;
          radius_px = 3.;
        }
      in
      let with_lstyle (s : Map_labels.style) (m : Map_manifest.t) =
        { m with label_classes = [| s; m.label_classes.(1) |] }
      in
      let s_ext : Map_labels.style =
        {
          (m8.label_classes.(0)) with
          uppercase = true;
          tracking_px = 2.5;
          wrap_chars = 14;
          offset_px = 8.5;
          shield = Some sh;
        }
      in
      let m14 = with_lstyle s_ext m8 in
      let b14 = Map_manifest.to_bytes m14 in
      let r14 = Map_manifest.read (src_of b14) in
      check
        "manifest of version 14 (extended label style): read back, rewrite \
         identical"
        (Bytes.get_int32_le b14 8 = 14l
        && Map_manifest.has_label_ext r14
        && r14.label_classes = m14.label_classes
        && r14.extras = m14.extras && r14.chunks = m14.chunks
        && Bytes.equal (Map_manifest.to_bytes r14) b14)
        "";
      let b13 = Bytes.copy b14 in
      Bytes.set_int32_le b13 8 13l;
      let r13 = Map_manifest.read (src_of b13) in
      check
        "manifest of version 14 called version 13: extended label fields \
         default"
        ((not (Map_manifest.has_label_ext r13))
        && r13.label_classes.(0) = Map_labels.plain_style s_ext)
        "";
      check "manifest version_of for label_ext"
        (Map_manifest.version_of ~label_ext:true ~chunk_format:3
           ~content_hash:Sha256_128 ()
         = 14
        &&
        match
          Map_manifest.version_of ~label_ext:true ~chunk_format:2
            ~content_hash:Blake2b_128 ()
        with
        | _ -> false
        | exception Invalid_argument _ -> true)
        "";
      bad "version 14: negative tracking"
        (with_lstyle { s_ext with tracking_px = -1. } m8);
      bad "version 14: negative wrap_chars"
        (with_lstyle { s_ext with wrap_chars = -2 } m8);
      bad "version 14: huge offset_px"
        (with_lstyle { s_ext with offset_px = 100. } m8);
      bad "version 14: invalid shield radius"
        (with_lstyle
           { s_ext with shield = Some { sh with radius_px = -1. } }
           m8)

(* Version 10: dashed strokes, with and without the label sets and icons of version 9;
   older versions read without dashes (their spare slots were written 0). Version 11:
   dashes with least lengths in widths of their stroke; version 10 read with dashes in
   pixels alone. *)
let test_dashes ~bad ~bad_bytes (m : Map_manifest.t) (m8 : Map_manifest.t)
    (m9 : Map_manifest.t) =
  let with_dash ?(layer = 1) d (m : Map_manifest.t) =
    {
      m with
      layers =
        Array.mapi
          (fun i (l : Map_manifest.layer) ->
            if i = layer then { l with paint = { l.paint with dash = d } }
            else l)
          m.layers;
    }
  in
  let dash =
    Some
      {
        Map_pack.dash_px = 6.;
        gap_px = 3.;
        dash_w = 0.;
        gap_w = 0.;
        round = false;
        ornament = false;
      }
  in
  let dots =
    Some
      {
        Map_pack.dash_px = 0.;
        gap_px = 2.5;
        dash_w = 0.;
        gap_w = 0.;
        round = true;
        ornament = false;
      }
  in
  let ties =
    Some
      {
        Map_pack.dash_px = 6.;
        gap_px = 6.;
        dash_w = 0.;
        gap_w = 0.;
        round = false;
        ornament = true;
      }
  in
  let scaled =
    Some
      {
        Map_pack.dash_px = 3.;
        gap_px = 2.;
        dash_w = 3.5;
        gap_w = 1.75;
        round = false;
        ornament = false;
      }
  in
  let round_trip (m : Map_manifest.t) =
    let b = Map_manifest.to_bytes m in
    let r = Map_manifest.read (src_of b) in
    (b, r)
  in
  let same_dash (x : Map_pack.dash) (y : Map_pack.dash) =
    x.dash_px = y.dash_px && x.gap_px = y.gap_px && x.dash_w = y.dash_w
    && x.gap_w = y.gap_w && Bool.equal x.round y.round
    && Bool.equal x.ornament y.ornament
  in
  List.iter
    (fun (name, version, base, d) ->
      let m10 = with_dash d base in
      let b, r = round_trip m10 in
      check
        (Printf.sprintf
           "manifest of version %ld %s: read back, rewrite identical" version
           name)
        (Bytes.get_int32_le b 8 = version
        && Option.equal same_dash r.layers.(1).paint.dash d
        && Option.is_none r.layers.(0).paint.dash
        && r.extras = base.extras && r.chunks = m10.chunks
        && Map_manifest.has_dashes r
        && Bool.equal (Map_manifest.has_dash_widths r) (version = 11l)
        && Bytes.equal b (Map_manifest.to_bytes r))
        "differs")
    [
      ("(dashes, no label sets)", 10l, m8, dash);
      ("(dots, no label sets)", 10l, m8, dots);
      ("(an ornament, no label sets)", 10l, m8, ties);
      ("(dashes and label sets)", 10l, m9, dash);
      ("(dashes in widths, no label sets)", 11l, m8, scaled);
      ("(dashes in widths and label sets)", 11l, m9, scaled);
    ];
  (* A version 11 map's bytes called version 10: the same dashes, in pixels alone. *)
  (let b, _ = round_trip (with_dash scaled m9) in
   let b' = Bytes.copy b in
   Bytes.set_int32_le b' 8 10l;
   let r = Map_manifest.read (src_of b') in
   check "version 11 bytes read as version 10: dashes in pixels"
     (match r.layers.(1).paint.dash with
     | Some d ->
         d.dash_px = 3. && d.gap_px = 2. && d.dash_w = 0. && d.gap_w = 0.
         && not (Map_manifest.has_dash_widths r)
     | None -> false)
     "");
  (* Versions 8 and 9 are unchanged, and do not read the slots of the dashes. *)
  let b8 = Map_manifest.to_bytes m8 and b9 = Map_manifest.to_bytes m9 in
  check "manifest without dashes: version 8 or 9, as before"
    (Bytes.get_int32_le b8 8 = 8l
    && Bytes.get_int32_le b9 8 = 9l
    && (not (Map_manifest.has_dashes m8))
    && Map_manifest.version_of ~chunk_format:3 ~content_hash:Sha256_128 () = 8
    && Map_manifest.version_of ~dashes:true ~chunk_format:3
         ~content_hash:Sha256_128 ()
       = 10
    && Map_manifest.version_of ~dashes:true ~dash_widths:true ~chunk_format:3
         ~content_hash:Sha256_128 ()
       = 11)
    "";
  (* A version 10 map's bytes called version 9: the dashes are not read (and the label
     sets of a map without them are missing). *)
  (let b, _ = round_trip (with_dash dash m9) in
   let b' = Bytes.copy b in
   Bytes.set_int32_le b' 8 9l;
   let r = Map_manifest.read (src_of b') in
   check "version 10 bytes read as version 9: no dashes"
     (not (Map_manifest.has_dashes r))
     "dashes";
   let b, _ = round_trip (with_dash dash m8) in
   let b' = Bytes.copy b in
   Bytes.set_int32_le b' 8 9l;
   bad_bytes "version 10 without label sets called version 9" b');
  (* Strict validation of the dashes. *)
  let bad_dash name d = bad ("version 10: " ^ name) (with_dash (Some d) m8) in
  bad_dash "gap 0"
    {
      dash_px = 6.;
      gap_px = 0.;
      dash_w = 0.;
      gap_w = 0.;
      round = false;
      ornament = false;
    };
  bad_dash "dash 0 without round ends"
    {
      dash_px = 0.;
      gap_px = 3.;
      dash_w = 0.;
      gap_w = 0.;
      round = false;
      ornament = false;
    };
  bad_dash "negative dash"
    {
      dash_px = -1.;
      gap_px = 3.;
      dash_w = 0.;
      gap_w = 0.;
      round = false;
      ornament = false;
    };
  bad_dash "period over 1024"
    {
      dash_px = 1000.;
      gap_px = 100.;
      dash_w = 0.;
      gap_w = 0.;
      round = false;
      ornament = false;
    };
  bad_dash "nan"
    {
      dash_px = nan;
      gap_px = 3.;
      dash_w = 0.;
      gap_w = 0.;
      round = false;
      ornament = false;
    };
  bad "version 10: a dash on a fill" (with_dash ~layer:0 dash m8);
  let bad_widths name dash_w gap_w =
    bad ("version 11: " ^ name)
      (with_dash
         (Option.map
            (fun (d : Map_pack.dash) -> { d with dash_w; gap_w })
            scaled)
         m8)
  in
  bad_widths "negative dash widths" (-1.) 2.;
  bad_widths "gap widths over 64" 3. 65.;
  check "version 11: nan widths refused (check, to_bytes)"
    (let m =
       with_dash
         (Option.map
            (fun (d : Map_pack.dash) -> { d with dash_w = nan })
            scaled)
         m8
     in
     raises (fun () -> Map_manifest.check m)
     &&
     match Map_manifest.to_bytes m with
     | _ -> false
     | exception Invalid_argument _ -> true)
    "accepted";
  (* Flags other than bits 0 and 1 (slot 5 of [layers], the first layer's at byte offset of
     the section + 20). *)
  (let b, _ = round_trip (with_dash dash m8) in
   let c = Container.read ~magic:Map_manifest.magic ~version:10 (src_of b) in
   match Container.find c "layers" with
   | Some e ->
       let b' = Bytes.copy b in
       Bytes.set_int32_le b' (e.offset + 20) 4l;
       bad_bytes "version 10: layer flags 4" b';
       (* Flags 1 alone, with no dash: refused too. *)
       Bytes.set_int32_le b' (e.offset + 20) 1l;
       bad_bytes "version 10: round flag without a dash" b'
   | None -> check "layers section" false "missing");
  (* Widths (slots 6 and 7, byte offsets 24 and 28) on the first layer, which has no
     dash: refused in version 11. *)
  (let b, _ = round_trip (with_dash scaled m8) in
   let c = Container.read ~magic:Map_manifest.magic ~version:11 (src_of b) in
   match Container.find c "layers" with
   | Some e ->
       let b' = Bytes.copy b in
       Bytes.set_int32_le b' (e.offset + 28) 256l;
       bad_bytes "version 11: gap widths without a dash" b'
   | None -> check "layers section" false "missing");
  check "dashes refused in format 2 and with BLAKE2b-128"
    (raises (fun () -> Map_manifest.check (with_dash dash m))
    && (match Map_manifest.to_bytes (with_dash dash m) with
      | _ -> false
      | exception Invalid_argument _ -> true)
    && raises (fun () -> Map_manifest.check (with_dash dash (as_format3 m))))
    "accepted"

let test_manifest () =
  let m = synthetic_manifest ~fanout:4 ~counts:[ 1; 4; 5; 300 ] in
  let b = Map_manifest.to_bytes m in
  let r = Map_manifest.read (src_of b) in
  let paints_32 (l : Map_manifest.layer) =
    let p = l.paint in
    {
      l with
      paint =
        {
          p with
          colour =
            {
              r = round32 p.colour.r;
              g = round32 p.colour.g;
              b = round32 p.colour.b;
              a = round32 p.colour.a;
            };
          width =
            {
              metres = round32 p.width.metres;
              min_px = round32 p.width.min_px;
              max_px = round32 p.width.max_px;
            };
          min_zoom = round32 p.min_zoom;
          fade_zoom = round32 p.fade_zoom;
          dash = p.dash;
        };
    }
  in
  check "manifest round trip"
    (r.frame = m.frame && r.classes = m.classes
    && r.layers = Array.map paints_32 m.layers
    && r.tiers = m.tiers && r.chunks = m.chunks && r.nodes = m.nodes
    && r.data = m.data
    && r.data_length = m.data_length
    && r.buckets = m.buckets
    && r.layer_step = m.layer_step
    && r.label_tiers = m.label_tiers
    && r.label_nodes = m.label_nodes
    && r.label_classes = m.label_classes)
    "differs";
  check "manifest rewrite identical"
    (Bytes.equal b (Map_manifest.to_bytes r))
    "";
  Map_manifest.check_tree r;
  check "manifest tree levels"
    (Array.map Array.length r.nodes.(3) = [| 75; 19; 5; 2 |])
    "";
  let bad_bytes name b' =
    check
      ("manifest rejected: " ^ name)
      (raises (fun () -> Map_manifest.read (src_of b')))
      "accepted"
  in
  let bad name m' = bad_bytes name (Map_manifest.to_bytes m') in
  bad "overlapping chunks"
    {
      m with
      chunks =
        Array.mapi
          (fun i c -> if i = 2 then { c with Map_manifest.offset = 0. } else c)
          m.chunks;
    };
  bad "chunk beyond the data" { m with data_length = 64. };
  bad "layers not sorted" { m with layers = [| m.layers.(1); m.layers.(0) |] };
  bad "bad bucket" { m with layers = [| { (m.layers.(0)) with bucket = 2 } |] };
  bad "tree of the wrong size" { m with nodes = [| [||]; [||]; [||]; [||] |] };
  bad "label tree of the wrong size"
    { m with label_nodes = [| [||]; [||]; [||]; [||] |] };
  bad "label tiers not after the geometry"
    {
      m with
      label_tiers =
        Array.map
          (fun (lt : Map_manifest.label_tier) ->
            { lt with label_first = lt.label_first - 1 })
          m.label_tiers;
    };
  bad "label tiers missing" { m with label_tiers = [||]; label_nodes = [||] };
  bad "label style of size 0"
    { m with label_classes = [| { (m.label_classes.(0)) with size_px = 0. } |] };
  check "manifest truncated rejected"
    (raises (fun () ->
         Map_manifest.read (src_of (Bytes.sub b 0 (Bytes.length b - 8)))))
    "";
  List.iter
    (fun v ->
      let old = Bytes.copy b in
      Bytes.set_int32_le old 8 (Int32.of_int v);
      check
        (Printf.sprintf "manifest of format version %d rejected, with a hint" v)
        (match Map_manifest.read (src_of old) with
        | _ -> false
        | exception Container.Format_error m -> Astring_contains.has m "rebuild")
        "accepted or no hint")
    [ 1; 2; 4 ];
  (* Format 6: the chunk format recorded; version 5 read as chunk format 2. Format 3:
     version 7, its geometry chunks' prefixes and tail hashes kept. *)
  let m3 = as_format3 m in
  let b3 = Map_manifest.to_bytes m3 in
  let r3 = Map_manifest.read (src_of b3) in
  check "manifest of format 3: version 7, records with prefix and tail hash"
    (r3.chunk_format = 3
    && Bytes.get_int32_le b3 8 = 7l
    && Bytes.get_int32_le b 8 = 6l
    && r3.chunks = m3.chunks
    && Bytes.equal b3 (Map_manifest.to_bytes r3))
    "differs";
  (* Version 8: version 7 with SHA-256/128 hashes, the same sections; read back as such,
     version 7 and 6 as BLAKE2b-128. *)
  let m8 = as_format3 ~content_hash:Sha256_128 m in
  let b8 = Map_manifest.to_bytes m8 in
  let r8 = Map_manifest.read (src_of b8) in
  let b8' = Bytes.copy b8 in
  Bytes.set_int32_le b8' 8 7l;
  check
    "manifest of format 3, SHA-256/128: version 8, otherwise version 7's bytes"
    (Bytes.get_int32_le b8 8 = 8l
    && r8.content_hash = Sha256_128
    && r8.chunks = m8.chunks
    && Bytes.equal b8 (Map_manifest.to_bytes r8)
    && Bytes.equal b8' b3
    && r3.content_hash = Blake2b_128
    && (Map_manifest.read (src_of b)).content_hash = Blake2b_128)
    "differs";
  check "format 2 with SHA-256/128: not written"
    ((match Map_manifest.to_bytes { m with content_hash = Sha256_128 } with
       | _ -> false
       | exception Invalid_argument _ -> true)
    && raises (fun () ->
        Map_manifest.check { m with content_hash = Sha256_128 }))
    "accepted";
  (let b17 = Bytes.copy b8 in
   Bytes.set_int32_le b17 8 17l;
   bad_bytes "manifest version 17" b17;
   (* Version 8 bytes called version 9: no label sets nor icons. *)
   let b9 = Bytes.copy b8 in
   Bytes.set_int32_le b9 8 9l;
   bad_bytes "manifest version 9 without its sections" b9);
  (* Version 15: multi-part data cut points (Parts + Chunk_policy + Map_manifest). *)
  (let parts_url_ok =
     String.equal (Parts.part_url "data/france.chunks" 0) "data/france.chunks"
     && String.equal
          (Parts.part_url "data/france.chunks" 1)
          "data/france.001.chunks"
     && String.equal
          (Parts.part_url "https://cdn.example/x.dempack?v=2#h" 12)
          "https://cdn.example/x.012.dempack?v=2#h"
     && String.equal (Parts.part_url "data/noext" 3) "data/noext.003"
   in
   check "Parts.part_url" parts_url_ok "mismatch";
   let spans =
     List.init (Array.length m8.chunks) (fun i ->
         let c = m8.chunks.(i) in
         (c.offset, c.length))
   in
   let max_chunk = List.fold_left (fun acc (_, l) -> max acc l) 0 spans in
   let cuts =
     Parts.plan_cuts
       ~max_bytes:(float (max (max_chunk * 2) 2048))
       ~total:m8.data_length spans
   in
   check "Parts.plan_cuts splits into multiple parts"
     (Array.length cuts >= 2
     && Parts.check ~total:m8.data_length cuts = Ok ()
     && Array.for_all
          (fun (c : Map_manifest.chunk) ->
            Parts.check_span ~total:m8.data_length cuts ~offset:c.offset
              ~length:c.length)
          m8.chunks)
     "bad cuts";
   (* Coalescing must never cross a cut point even with max_gap = 0. *)
   let ranges =
     Chunk_policy.coalesce ~parts:cuts ~max_gap:1_000_000
       (List.mapi (fun i (o, l) -> (o, l, i)) spans)
   in
   check "Chunk_policy.coalesce respects part boundaries"
     (List.length ranges >= Array.length cuts + 1
     && List.for_all
          (fun (r : int Chunk_policy.range) ->
            fst (Parts.of_offset cuts r.first)
            = fst (Parts.of_offset cuts r.last))
          ranges)
     "crossed boundary";
   (* Manifest v15 round-trip (inline and paged, keeping .mapidx identical). *)
   let m15 = { m8 with data_parts = cuts } in
   Map_manifest.check m15;
   let b15 = Map_manifest.to_bytes m15 in
   let r15 =
     Map_manifest.read (Container.source_of_string (Bytes.unsafe_to_string b15))
   in
   check
     "manifest version 15 (data_parts): version, read back, rewrite identical"
     (Int32.to_int (Bytes.get_int32_le b15 8) = 15
     && Array.length r15.data_parts = Array.length cuts
     && Array.for_all2 Float.equal r15.data_parts cuts
     && Bytes.equal (Map_manifest.to_bytes r15) b15)
     "differs";
   let pm8, idx8 =
     Map_manifest.paginate ~page_chunks:16 ~digest:Map_digest.digest m8
       ~index:"x.mapidx"
   in
   let pm15 = { pm8 with data_parts = cuts } in
   Map_manifest.check pm15;
   let bp15 = Map_manifest.to_bytes pm15 in
   let rp15 =
     Map_manifest.read
       (Container.source_of_string (Bytes.unsafe_to_string bp15))
   in
   Map_manifest.load_index ~digest:Map_digest.digest rp15
     (Container.source_of_string idx8);
   check "manifest version 15 paged loads unchanged .mapidx"
     (Array.length rp15.data_parts = Array.length cuts
     && Map_manifest.complete rp15)
     "failed";
   (* Validation rejects bad data_parts and crossing chunks. *)
   check "data_parts with format 2 refused"
     ((match Map_manifest.to_bytes { m with data_parts = [| 64. |] } with
        | _ -> false
        | exception Invalid_argument _ -> true)
     && raises (fun () -> Map_manifest.check { m with data_parts = [| 64. |] })
     )
     "accepted";
   bad "data_parts out of order"
     { m8 with data_parts = [| cuts.(1); cuts.(0) |] };
   bad "data_parts past data_length"
     { m8 with data_parts = [| m8.data_length |] };
   let mid = m8.chunks.(0).offset +. float (m8.chunks.(0).length / 2) in
   bad "chunk crossing data_parts boundary" { m8 with data_parts = [| mid |] };
   check "version_of data_parts"
     (Map_manifest.version_of ~data_parts:true ~chunk_format:3
        ~content_hash:Sha256_128 ()
     = 15)
     "wrong version";
   check
     "Parts.check / plan_cuts reject NaN and overlaps when total <= max_bytes"
     (Result.is_error (Parts.check ~total:Float.nan [| 10. |])
     && (not (Parts.check_span ~total:Float.nan [||] ~offset:0. ~length:1))
     && (not (Parts.check_span ~total:100. [||] ~offset:Float.nan ~length:1))
     && (match
           Parts.plan_cuts ~max_bytes:1000. ~total:100. [ (Float.nan, 10) ]
         with
       | _ -> false
       | exception Invalid_argument _ -> true)
     &&
     match
       Parts.plan_cuts ~max_bytes:1000. ~total:100. [ (0., 30); (20., 30) ]
     with
     | _ -> false
     | exception Invalid_argument _ -> true)
     "accepted");
  (* Version 9 (points of interest): a label set of the last tier (three label chunks after
     the others), an icon, a class of the second pass with it. *)
  let m9 =
    let n = Array.length m8.chunks and nt = Array.length m8.tiers in
    let last = m8.chunks.(n - 1) in
    let added =
      Array.init 3 (fun j ->
          {
            last with
            Map_manifest.offset = m8.data_length +. float (j * 1024);
            box = m8.chunks.(n - 1 - j).box;
          })
    in
    {
      m8 with
      chunks = Array.append m8.chunks added;
      data_length = m8.data_length +. 3072.;
      label_tiers =
        Array.append m8.label_tiers
          [| { Map_manifest.label_first = n; label_count = 3 } |];
      label_nodes =
        Array.append m8.label_nodes
          [|
            Map_manifest.levels ~fanout:m8.fanout
              (Array.map (fun (c : Map_manifest.chunk) -> c.box) added);
          |];
      extras =
        {
          sets =
            [|
              { set_tier = nt - 1; set_min_zoom = 16.5; set_chunk_bytes = 0 };
            |];
          icons =
            [|
              {
                icon_name = "dot";
                view =
                  { Map_chunk.min_x = 0.; min_y = 0.; max_x = 15.; max_y = 15. };
                path = "M7.5 0A7.5 7.5 0 1 0 7.5 15A7.5 7.5 0 1 0 7.5 0Z";
                icon_px = 15.;
                icon_halo_px = 1.5;
              };
            |];
          class_icon = [| -1; 0 |];
          class_pass = [| 0; 1 |];
          icons_file = "";
        };
    }
  in
  let b9 = Map_manifest.to_bytes m9 in
  let r9 = Map_manifest.read (src_of b9) in
  let nt = Array.length m9.tiers and n8 = Array.length m8.chunks in
  (* Version 16: the paths of the icons in a file of their own. *)
  let m16 =
    { m9 with extras = { m9.extras with icons_file = "icons-x.txt" } }
  in
  let b16 = Map_manifest.to_bytes m16 in
  let r16 = Map_manifest.read (src_of b16) in
  let blank =
    Array.for_all (fun (i : Map_manifest.icon) -> i.path = "") r16.extras.icons
  in
  let refused text =
    match Map_manifest.set_icon_paths r16 text with
    | () -> false
    | exception Container.Format_error _ -> true
  in
  let refusals =
    refused "" && refused "M0 0" && refused "M0 0\nM0 0\n" && refused "<svg>\n"
  in
  let kept =
    Array.for_all (fun (i : Map_manifest.icon) -> i.path = "") r16.extras.icons
  in
  Map_manifest.set_icon_paths r16 (Map_manifest.icon_paths m9.extras);
  check "manifest of version 16: icons in another file, read back, filled in"
    (Bytes.get_int32_le b16 8 = 16l
    && blank && refusals && kept && r16.extras = m16.extras
    && Bytes.equal b16 (Map_manifest.to_bytes r16))
    "differs";
  check "manifest of version 16: rejects bad icons_file names and format 2"
    (List.for_all
       (fun bad_name ->
         raises (fun () ->
             Map_manifest.check
               { m9 with extras = { m9.extras with icons_file = bad_name } }))
       [
         "../icons.txt"; "a\\icons.txt"; "icons.txt?x=1"; "icons.txt#h"; "a%2fb";
       ]
    && raises (fun () ->
        Map_manifest.check
          { m with extras = { m.extras with icons_file = "icons.txt" } }))
    "accepted";
  check "Unpacked raises Container.Format_error on truncated varint"
    ((match Unpacked.get (Unpacked.reader "\x80") with
       | _ -> false
       | exception Container.Format_error _ -> true)
    &&
    match Unpacked.signed (Unpacked.reader "\x80") with
    | _ -> false
    | exception Container.Format_error _ -> true)
    "wrong exception";
  check "Map_chunk_v3.read_tail rejects truncated trailing varint in ids"
    (match Map_chunk_v3.read_tail "\x00\x80" with
    | _ -> false
    | exception Container.Format_error _ -> true)
    "accepted";
  check
    "manifest of version 9: label sets and icons read back, rewrite identical"
    (Bytes.get_int32_le b9 8 = 9l
    && r9.extras = m9.extras && r9.chunks = m9.chunks
    && r9.label_tiers = m9.label_tiers
    && Bytes.equal b9 (Map_manifest.to_bytes r9)
    && r9.content_hash = Sha256_128)
    "differs";
  check
    "manifest of version 9: the label set's chunks: tier, label tier, search"
    (Map_manifest.tier_of_chunk r9 n8 = nt - 1
    && Map_manifest.label_tier_of_chunk r9 (n8 + 2) = nt
    && Map_manifest.label_tiers_of r9 ~tier:(nt - 1) = [ nt - 1; nt ]
    && Map_manifest.label_tiers_of r9 ~tier:0 = [ 0 ]
    && Map_manifest.label_tier_min_zoom r9 nt = 16.5
    && Map_manifest.label_tier_min_zoom r9 0 = 0.
    && List.sort compare
         (Map_manifest.search_labels r9 ~tier:nt
            { Map_chunk.min_x = -1e9; min_y = -1e9; max_x = 1e9; max_y = 1e9 })
       = [ n8; n8 + 1; n8 + 2 ]
    && Map_manifest.class_icon r9 1 = 0
    && Map_manifest.class_icon r9 0 = -1
    && Map_manifest.class_pass r9 1 = 1
    && Map_manifest.class_icon m8 1 = -1
    && Map_manifest.icons_of_classes m8 = None)
    "";
  check "manifest of version 9: paged, read back with its index"
    (let p9, idx =
       Map_manifest.paginate ~page_chunks:1 ~digest:Map_digest.digest m9
         ~index:"x.mapidx"
     in
     let rp = Map_manifest.read (src_of (Map_manifest.to_bytes p9)) in
     Map_manifest.load_index ~digest:Map_digest.digest rp
       (Container.source_of_string idx);
     Array.length rp.paging.pages > 0
     && Map_manifest.complete rp && rp.extras = m9.extras
     && rp.chunks = m9.chunks
     && Array.length rp.label_tiers = nt + 1)
    "";
  test_dashes ~bad ~bad_bytes m m8 m9;
  test_patterns ~bad ~bad_bytes m m8 m9;
  test_offsets ~bad ~bad_bytes m m8 m9;
  let with_extras f = { m9 with extras = f m9.extras } in
  let with_icon f =
    with_extras (fun e -> { e with icons = Array.map f e.icons })
  in
  List.iter
    (fun (name, path) ->
      bad
        ("version 9: icon path " ^ name)
        (with_icon (fun i -> { i with path })))
    [
      ("empty", "");
      ("without a move first", "L0 0L1 1");
      ("an argument short", "M0 0L1");
      ("arc flag 2", "M0 0A1 1 0 2 0 3 3");
      ("not a number", "M0 0Lx 1");
      ("an unknown command", "M0 0B1 1");
      ("a newline", "M0 0\nL1 1");
      ("an exponent alone", "M0 0L1e 1");
    ];
  bad "version 9: icon size 0" (with_icon (fun i -> { i with icon_px = 0. }));
  bad "version 9: empty view box"
    (with_icon (fun i -> { i with view = { i.view with max_x = i.view.min_x } }));
  bad "version 9: two icons of one name"
    (with_extras (fun e -> { e with icons = Array.append e.icons e.icons }));
  bad "version 9: a class's icon out of range"
    (with_extras (fun e -> { e with class_icon = [| -1; 1 |] }));
  (* A class of the second pass without an icon: the house numbers (December 15,
     2026). *)
  check "version 9: a class of the second pass without an icon read back"
    (let m = with_extras (fun e -> { e with class_icon = [| -1; -1 |] }) in
     let r = Map_manifest.read (src_of (Map_manifest.to_bytes m)) in
     r.extras = m.extras
     && Map_manifest.class_pass r 1 = 1
     && Map_manifest.class_icon r 1 = -1)
    "";
  bad "version 9: pass 2"
    (with_extras (fun e -> { e with class_pass = [| 0; 2 |] }));
  bad "version 9: icons of fewer classes"
    (with_extras (fun e ->
         { e with class_icon = [| -1 |]; class_pass = [| 0 |] }));
  bad "version 9: a label set of a tier out of range"
    (with_extras (fun e ->
         {
           e with
           sets =
             [| { set_tier = nt; set_min_zoom = 16.5; set_chunk_bytes = 0 } |];
         }));
  bad "version 9: a label set of zoom nan"
    (with_extras (fun e ->
         {
           e with
           sets =
             [| { set_tier = 0; set_min_zoom = nan; set_chunk_bytes = 0 } |];
         }));
  bad "version 12: a label set of negative chunk bytes"
    (with_extras (fun e ->
         {
           e with
           sets =
             Array.map
               (fun (s : Map_manifest.label_set) ->
                 { s with set_chunk_bytes = -1 })
               e.sets;
         }));
  (* Version 12 (December 16, 2026): the label sets' chunks merged up to a stored size,
     a third value per set; the records unchanged, so version 11 and before read as
     before, with 0. *)
  (let m12 =
     with_extras (fun e ->
         {
           e with
           sets =
             Array.map
               (fun (s : Map_manifest.label_set) ->
                 { s with set_chunk_bytes = 8192 })
               e.sets;
         })
   in
   let b12 = Map_manifest.to_bytes m12 in
   let r12 = Map_manifest.read (src_of b12) in
   check
     "version 12: merged label sets written as 12, read back, rewrite identical"
     (Bytes.get_int32_le b12 8 = 12l
     && r12.extras = m12.extras && r12.chunks = m12.chunks
     && Bytes.equal b12 (Map_manifest.to_bytes r12)
     && (Map_manifest.read (src_of b9)).extras.sets.(0).set_chunk_bytes = 0
     && Map_manifest.has_merged_sets m12.extras
     && not (Map_manifest.has_merged_sets m9.extras))
     "differs";
   check "version 12: paged, read back with its index"
     (let p, idx =
        Map_manifest.paginate ~page_chunks:1 ~digest:Map_digest.digest m12
          ~index:"x.mapidx"
      in
      let rp = Map_manifest.read (src_of (Map_manifest.to_bytes p)) in
      Map_manifest.load_index ~digest:Map_digest.digest rp
        (Container.source_of_string idx);
      Map_manifest.complete rp && rp.extras = m12.extras
      && rp.chunks = m12.chunks)
     "";
   (* Version 12 bytes called version 11: two values per set expected, three there. *)
   let b11 = Bytes.copy b12 in
   Bytes.set_int32_le b11 8 11l;
   bad_bytes "version 12 bytes called version 11" b11);
  bad "version 9: label tiers for no label set"
    (with_extras (fun e -> { e with sets = [||] }));
  check "version 9: label sets and icons on a map of format 2 refused"
    (raises (fun () ->
         Map_manifest.check
           { m9 with chunk_format = 2; content_hash = Blake2b_128 })
    && (match
          Map_manifest.version_of ~extras:true ~chunk_format:3
            ~content_hash:Blake2b_128 ()
        with
      | _ -> false
      | exception Invalid_argument _ -> true)
    &&
    match
      Map_manifest.version_of ~merged_sets:true ~chunk_format:3
        ~content_hash:Blake2b_128 ()
    with
    | _ -> false
    | exception Invalid_argument _ -> true)
    "accepted";
  bad "chunk format 4" { m with chunk_format = 4 };
  bad "format 3: a geometry prefix of the whole chunk"
    {
      m3 with
      chunks =
        Array.mapi
          (fun i c ->
            if i = 2 then { c with Map_manifest.prefix = c.Map_manifest.length }
            else c)
          m3.chunks;
    };
  bad "format 3: a geometry prefix of 0 bytes"
    {
      m3 with
      chunks =
        Array.mapi
          (fun i c -> if i = 2 then { c with Map_manifest.prefix = 0 } else c)
          m3.chunks;
    };
  check "manifest rejected: format 2: a prefix shorter than the chunk (check)"
    (raises (fun () ->
         Map_manifest.check
           {
             m with
             chunks =
               Array.mapi
                 (fun i c ->
                   if i = 2 then { c with Map_manifest.prefix = 1 } else c)
                 m.chunks;
           }))
    "accepted";
  (let lab = m3.label_tiers.(0).label_first in
   bad "format 3: a label chunk with a prefix"
     {
       m3 with
       chunks =
         Array.mapi
           (fun i c ->
             if i = lab then { c with Map_manifest.prefix = 1 } else c)
           m3.chunks;
     });
  (* A version 6 manifest of format 3 (chunks of the older layout): refused, saying to
     rebuild; version 7 with format 2: refused. *)
  (let with_format bytes version f =
     let c = Container.read ~magic:Map_manifest.magic ~version (src_of bytes) in
     let e = Option.get (Container.find c "meta") in
     let b = Bytes.copy bytes in
     Bytes.set_int64_le b (e.offset + 16) (Int64.bits_of_float f);
     b
   in
   check "manifest version 6 of format 3 rejected, saying to rebuild"
     (match Map_manifest.read (src_of (with_format b 6 3.)) with
     | _ -> false
     | exception Container.Format_error msg ->
         Astring_contains.has msg "rebuild")
     "accepted or no hint";
   bad_bytes "manifest version 7 of format 2" (with_format b3 7 2.);
   bad_bytes "manifest version 8 of format 2" (with_format b8 8 2.));
  (let v5 = Bytes.copy b in
   Bytes.set_int32_le v5 8 5l;
   check "manifest of version 5 read with chunk format 2"
     ((Map_manifest.read (src_of v5)).chunk_format = 2)
     "not read");
  (* Tree search against brute force, on random queries of all sizes. *)
  let rnd = Random.State.make [| 11 |] in
  let ok = ref true and hits = ref 0 in
  for _ = 1 to 2000 do
    let q =
      (random_boxes rnd 1 ~spread:1100. ~size:(Random.State.float rnd 400.)).(0)
    in
    for tier = 0 to 3 do
      let a = Map_manifest.search r ~tier q
      and b = Map_manifest.brute_force r ~tier q in
      hits := !hits + List.length a;
      if a <> b then ok := false;
      let a = Map_manifest.search_labels r ~tier q
      and b = Map_manifest.brute_force_labels r ~tier q in
      hits := !hits + List.length a;
      if
        a <> b
        || List.exists
             (fun i ->
               (not (Map_manifest.is_label_chunk r i))
               || Map_manifest.tier_of_chunk r i <> tier)
             a
      then ok := false
    done
  done;
  check
    (Printf.sprintf "tree search = brute force (2000 random boxes, %d hits)"
       !hits)
    !ok "differs"

(* The Rust SHA-256 (Engine_kernels.Sha256, the content hash of manifest version 8)
   through its binding: FIPS 180-4 examples, the SHA extensions against the portable
   code, and the constant SHA-256/128 of "". *)
let test_sha256 () =
  let module S = Engine_kernels.Sha256 in
  let hex = Digest.to_hex in
  let h s =
    hex (String.sub (S.string s) 0 16) ^ hex (String.sub (S.string s) 16 16)
  in
  check
    "SHA-256: FIPS 180-4 examples (\"\", abc, 448 and 896 bits, a million a)"
    (h "" = "e3b0c44298fc1c149afbf4c8996fb92427ae41e4649b934ca495991b7852b855"
    && h "abc"
       = "ba7816bf8f01cfea414140de5dae2223b00361a396177a9cb410ff61f20015ad"
    && h "abcdbcdecdefdefgefghfghighijhijkijkljklmklmnlmnomnopnopq"
       = "248d6a61d20638b8e5c026930c3e6039a33ce45964ff2167f6ecedd419db06c1"
    && h
         "abcdefghbcdefghicdefghijdefghijkefghijklfghijklmghijklmnhijklmnoijklmnopjklmnopqklmnopqrlmnopqrsmnopqrstnopqrstu"
       = "cf5b16a778af8380036ce59e7b0492370b249b11e8f07a51afac45037afee9d1"
    && h (String.make 1_000_000 'a')
       = "cdc76e5c9914fb9281a1c7e284d73e67f1809a48a497200e046d39ccc7112cd0")
    "";
  let data = String.init 1000 (fun i -> Char.chr (i * 7919 land 255)) in
  check
    "SHA-256: substrings, accelerated = portable (every length to 300, every \
     offset to 64)"
    (List.for_all
       (fun len ->
         List.for_all
           (fun pos ->
             let d = S.substring data ~pos ~len in
             d = S.substring_portable data ~pos ~len
             && d = S.string (String.sub data pos len))
           [ 0; 1; 3; 17; 64 ])
       (List.init 301 Fun.id))
    "";
  check "SHA-256/128 of \"\" (the tail hash of a chunk without tail)"
    (Map_manifest.empty_hash Sha256_128 = String.sub (S.string "") 0 16
    && Map_manifest.empty_hash Blake2b_128 = Digest.BLAKE128.string ""
    && Map_digest.digest Sha256_128 "abc" = String.sub (S.string "abc") 0 16)
    "";
  check "SHA-256: out of bounds refused"
    (match S.substring "abc" ~pos:2 ~len:2 with
    | _ -> false
    | exception Invalid_argument _ -> true)
    "accepted"

(* Pages (format 5): the large tiers' chunk records in an index file, loaded lazily. *)
let test_pages () =
  let full = synthetic_manifest ~fanout:4 ~counts:[ 1; 4; 5; 300 ] in
  let paged, index =
    Map_manifest.paginate ~page_chunks:16 ~digest:Map_digest.digest full
      ~index:"x.mapidx"
  in
  check "pages: tiers above 16 chunks paged (level 2), the others inline"
    (Array.to_list paged.paging.level = [ 0; 0; 0; 2 ]
    && Array.length paged.paging.pages > 0)
    (Printf.sprintf "levels %s"
       (String.concat ","
          (List.map string_of_int (Array.to_list paged.paging.level))));
  let b = Map_manifest.to_bytes paged in
  let root () = Map_manifest.read (src_of b) in
  let r = root () in
  check "pages: manifest smaller than with every chunk"
    (Bytes.length b < Bytes.length (Map_manifest.to_bytes full))
    "";
  check "pages: none loaded after reading"
    (not (Array.exists Fun.id r.paging.loaded))
    "";
  check "pages: rewrite identical" (Bytes.equal b (Map_manifest.to_bytes r)) "";
  let page_src j =
    let pg = r.paging.pages.(j) in
    let s = String.sub index (int_of_float pg.offset) pg.length in
    if not (Map_manifest.page_hash_ok ~digest:Map_digest.digest r pg s) then
      check (Printf.sprintf "page %d hash" j) false "";
    Container.source_of_string s
  in
  (* Loading only the pages a query names gives the chunks the full manifest gives. *)
  let rnd = Random.State.make [| 17 |] in
  let ok = ref true and loaded_some = ref 0 in
  for _ = 1 to 300 do
    let r = root () in
    let q =
      (random_boxes rnd 1 ~spread:1100. ~size:(Random.State.float rnd 300.)).(0)
    in
    for tier = 0 to 3 do
      List.iter
        (fun j ->
          incr loaded_some;
          Map_manifest.load_page r j (page_src j))
        (Map_manifest.missing_pages r ~labels:false ~tier q);
      List.iter
        (fun j -> Map_manifest.load_page r j (page_src j))
        (Map_manifest.missing_pages r ~labels:true ~tier q);
      if Map_manifest.missing_pages r ~labels:false ~tier q <> [] then
        ok := false;
      if Map_manifest.search r ~tier q <> Map_manifest.search full ~tier q then
        ok := false;
      if
        Map_manifest.search_labels r ~tier q
        <> Map_manifest.search_labels full ~tier q
      then ok := false
    done
  done;
  check
    (Printf.sprintf
       "pages: the pages a query names suffice for it (300 queries, %d page \
        loads)"
       !loaded_some)
    !ok "differs";
  let r = root () in
  Map_manifest.load_index ~digest:Map_digest.digest r
    (Container.source_of_string index);
  check "pages: all loaded = every chunk"
    (Map_manifest.complete r && r.chunks = full.chunks && r.nodes = full.nodes
    && r.label_nodes = full.label_nodes)
    "";
  Map_manifest.check_tree r;
  (* Bad pages. *)
  let r = root () in
  let j = Array.length r.paging.pages - 1 in
  let pg = r.paging.pages.(j) in
  let s = String.sub index (int_of_float pg.offset) pg.length in
  let rejected name s' =
    check ("page rejected: " ^ name)
      (raises (fun () ->
           Map_manifest.load_page r j (Container.source_of_string s')))
      "accepted"
  in
  rejected "another page's bytes"
    (String.sub index
       (int_of_float r.paging.pages.(0).offset)
       r.paging.pages.(0).length);
  (* A chunk box moved (the first f64 of a box in the chunks section): its tree no longer matches. *)
  let c =
    Container.read ~magic:Map_manifest.page_magic ~version:1
      (* format 2 *) (Container.source_of_string s)
  in
  let e = Option.get (Container.find c "chunks") in
  let s' = Bytes.of_string s in
  Bytes.set_int64_le s' (e.offset + 16) (Int64.bits_of_float (-1e7));
  rejected "a chunk box changed" (Bytes.to_string s');
  rejected "truncated" (String.sub s 0 (String.length s - 8));
  check "page hash rejects other bytes"
    (not
       (Map_manifest.page_hash_ok ~digest:Map_digest.digest r pg
          (Bytes.to_string s')))
    "";
  check "the page itself loads"
    (match Map_manifest.load_page r j (Container.source_of_string s) with
    | () -> true
    | exception _ -> false)
    "";
  (* Format 3: pages of version 2, with the prefixes and tail hashes; a page of version 1
     refused. *)
  let full3 = as_format3 full in
  let paged3, index3 =
    Map_manifest.paginate ~page_chunks:16 ~digest:Map_digest.digest full3
      ~index:"x.mapidx"
  in
  let r3 = Map_manifest.read (src_of (Map_manifest.to_bytes paged3)) in
  Map_manifest.load_index ~digest:Map_digest.digest r3
    (Container.source_of_string index3);
  check
    "pages of format 3: all loaded = every chunk, prefixes and tail hashes kept"
    (Map_manifest.complete r3 && r3.chunks = full3.chunks)
    "";
  (* Version 8: the same pages (version 2), hashed with SHA-256/128 in the manifest; a
     page hash of the other function refused. *)
  let full8 = as_format3 ~content_hash:Sha256_128 full in
  let paged8, index8 =
    Map_manifest.paginate ~page_chunks:16 ~digest:Map_digest.digest full8
      ~index:"x.mapidx"
  in
  let r8 = Map_manifest.read (src_of (Map_manifest.to_bytes paged8)) in
  Map_manifest.load_index ~digest:Map_digest.digest r8
    (Container.source_of_string index8);
  let pg8 = paged8.paging.pages.(0) in
  let s8 = String.sub index8 (int_of_float pg8.offset) pg8.length in
  check
    "pages of version 8: the index file of version 7's, SHA-256/128 page \
     hashes, all loaded = every chunk"
    (index8 = index3 && Map_manifest.complete r8 && r8.chunks = full8.chunks
    && pg8.hash = String.sub (Engine_kernels.Sha256.string s8) 0 16
    && pg8.hash <> paged3.paging.pages.(0).hash)
    "";
  (let r8 =
     Map_manifest.read
       (src_of
          (Map_manifest.to_bytes
             {
               paged8 with
               paging =
                 {
                   paged8.paging with
                   pages =
                     Array.mapi
                       (fun j (p : Map_manifest.page) ->
                         if j = 0 then
                           { p with hash = paged3.paging.pages.(0).hash }
                         else p)
                       paged8.paging.pages;
                 };
             }))
   in
   check "page of version 8 with a BLAKE2b-128 hash refused"
     (raises (fun () ->
          Map_manifest.load_index ~digest:Map_digest.digest r8
            (Container.source_of_string index8)))
     "accepted");
  let r3 = Map_manifest.read (src_of (Map_manifest.to_bytes paged3)) in
  let pg = r3.paging.pages.(0) in
  let s3 = String.sub index3 (int_of_float pg.offset) pg.length in
  check "page of format 3: version 2" (String.get_int32_le s3 8 = 2l) "";
  let v1 = Bytes.of_string s3 in
  Bytes.set_int32_le v1 8 1l;
  check "page of format 3 and version 1 rejected"
    (raises (fun () -> Map_manifest.load_page r3 0 (src_of v1)))
    "accepted"

let test_appear () =
  let m = synthetic_manifest ~fanout:4 ~counts:[ 1; 1; 1; 1 ] in
  let layer cls pass ?(fade = 0.) ?(extra_px = 0.) min_zoom : Map_manifest.layer
      =
    let kind : Map_pack.kind =
      match pass with Map_pack.Fill -> Triangles | _ -> Segments
    in
    {
      cls;
      bucket = 0;
      kind;
      pass;
      z = 0;
      paint =
        {
          colour = { r = 0.; g = 0.; b = 0.; a = 1. };
          width = { metres = 0.; min_px = 4.; max_px = 4. };
          extra_px;
          min_zoom;
          fade_zoom = fade;
          dash = None;
          pattern = None;
          offset = None;
        };
    }
  in
  let styled =
    [|
      layer 0 Inline 2.;
      layer 0 Casing ~extra_px:2. 2.6;
      layer 1 Fill 1.;
      layer 1 Fill ~fade:2.3 2.1;
      layer 2 Fill 0.;
    |]
  in
  let m = { m with classes = [| "road"; "wood"; "land" |]; layers = styled } in
  let t = Appear.create m styled in
  let l = Appear.layers t styled in
  let near a b = Float.abs (a -. b) < 1e-9 in
  let zooms i = (l.(i).paint.min_zoom, l.(i).paint.fade_zoom) in
  let is i (a, b) =
    let x, y = zooms i in
    near x a && near y b
  in
  check "appear: around the zoom of the style, not before its tier"
    (near (fst (zooms 0)) 2. && near (fst (zooms 1)) 2.35 && is 2 (1., 1.5))
    "";
  check "appear: a fade of the style and what is always there unchanged"
    (is 3 (2.1, 2.3) && is 4 (0., 0.))
    "";
  let w i zoom = Appear.width_px t m.frame l.(i) ~zoom in
  check "appear: a road grows, its edges from under it"
    (near (w 0 2.) 0.
    && near (w 0 2.25) 2.
    && near (w 0 3.) 4.
    && near (w 1 2.2) 0.
    && w 1 2.35 < w 0 2.35
    && near (w 1 2.85) 6.
    && near (w 3 2.0) 0.
    && near (w 3 2.1) 4.)
    (Printf.sprintf "%g %g %g %g %g %g" (w 0 2.25) (w 1 2.2) (w 1 2.35)
       (w 0 2.35) (w 1 2.85) (w 3 2.0))

let test_policy () =
  let tiers = (synthetic_manifest ~fanout:4 ~counts:[ 1; 1; 1; 1 ]).tiers in
  let choose current zoom =
    Chunk_policy.choose_tier tiers ~current ~hysteresis:0.25 ~zoom
  in
  check "tier for zoom"
    (List.map
       (fun z -> Chunk_policy.tier_for_zoom tiers ~zoom:z)
       [ -1.; 0.; 0.9; 1.; 2.5; 3.; 30. ]
    = [ 0; 0; 0; 1; 2; 3; 3 ])
    "";
  check "hysteresis keeps the tier near a boundary"
    (choose (Some 1) 1.9 = 1 && choose (Some 2) 1.8 = 2)
    "";
  check "hysteresis lets go beyond the margin"
    (choose (Some 1) 2. = 2 && choose (Some 2) 1.7 = 1)
    "";
  check "first view: no hysteresis" (choose None 2.1 = 2) "";
  let r =
    Chunk_policy.coalesce ~max_gap:10
      [
        (200., 50, "c");
        (0., 64, "a");
        (64., 64, "b");
        (260., 4, "d");
        (1000., 8, "e");
      ]
  in
  check "coalesce"
    (List.map (fun (x : _ Chunk_policy.range) -> (x.first, x.last, x.items)) r
    = [
        (0., 127., [ "a"; "b" ]);
        (200., 263., [ "c"; "d" ]);
        (1000., 1007., [ "e" ]);
      ])
    "";
  let r =
    Chunk_policy.coalesce ~max_length:100 ~max_gap:10
      [ (0., 64, "a"); (64., 64, "b"); (128., 30, "c") ]
  in
  check "coalesce, bounded length"
    (List.map (fun (x : _ Chunk_policy.range) -> x.items) r
    = [ [ "a" ]; [ "b"; "c" ] ])
    "";
  let module L = Chunk_policy.Lru in
  let l = L.create () in
  List.iter
    (fun (k, b) -> L.add l k ~bytes:b)
    [ (1, 10); (2, 20); (3, 30); (4, 40) ];
  L.touch l 1;
  check "lru total" (L.bytes l = 100 && L.length l = 4) "";
  check "lru victims, least recent first, skipping kept"
    (L.victims l ~limit:50 ~keep:(fun k -> k = 3) = [ 2; 4 ])
    "";
  check "lru nothing to evict under the limit"
    (L.victims l ~limit:100 ~keep:(fun _ -> false) = [])
    "";
  L.remove l 2;
  check "lru remove" (L.bytes l = 80 && not (L.mem l 2)) ""

(* ---- Layering ---- *)

module Layering = Osm_render.Layering

let test_layering () =
  let cls name =
    Option.get
      (Array.find_index
         (fun (c : Style.style_class) -> c.name = name)
         Style.classes)
  in
  let primary = cls "primary"
  and footway = cls "footway"
  and wood = cls "wood" in
  check "layering buckets"
    (List.map
       (fun (c, tags) -> Layering.bucket c tags)
       [
         (primary, []);
         (primary, [ ("bridge", "yes") ]);
         (primary, [ ("bridge", "viaduct"); ("layer", "2") ]);
         (primary, [ ("layer", "5") ]);
         (primary, [ ("layer", "-1"); ("tunnel", "yes") ]);
         (primary, [ ("bridge", "no") ]);
         (footway, [ ("bridge", "yes") ]);
         (wood, [ ("layer", "1") ]);
         (primary, [ ("layer", "x") ]);
       ]
    = [ 0; 1; 2; 2; Layering.underpass_level; 0; 1; 0; 0 ])
    "";
  (* One-way roads: the one-way bit (4), implied on motorways and roundabouts, not on
     paths. *)
  let motorway = cls "motorway" in
  check "layering: one-way buckets"
    (List.map
       (fun (c, tags) -> (Layering.bucket c tags, Layering.oneway c tags))
       [
         (primary, [ ("oneway", "yes") ]);
         (primary, [ ("oneway", "-1"); ("bridge", "yes") ]);
         (primary, [ ("junction", "roundabout") ]);
         (primary, [ ("junction", "roundabout"); ("oneway", "no") ]);
         (motorway, [ ("highway", "motorway") ]);
         (motorway, [ ("highway", "motorway_link"); ("oneway", "no") ]);
         (primary, [ ("oneway", "reversible") ]);
         (footway, [ ("oneway", "yes") ]);
       ]
    = [ (4, 1); (5, -1); (4, 1); (0, 0); (4, 1); (0, 0); (0, 0); (0, 0) ])
    "";
  (* Every layer of a level-b road, path or railway comes after every layer of the
     lower levels of those classes (underpasses, -1, < 0 < 1 < 2), and the casing of a
     class before its inline. *)
  let layers = Layering.layers () in
  let pos f =
    List.filter_map Fun.id
      (Array.to_list
         (Array.mapi (fun i l -> if f l then Some i else None) layers))
  in
  let ok = ref true in
  let level (l : Map_manifest.layer) =
    let v = Map_manifest.level l.bucket in
    if v = Layering.underpass_level then -1 else v
  in
  for b = 0 to Layering.levels - 2 do
    let lower =
      pos (fun (l : Map_manifest.layer) ->
          Layering.layered l.cls && level l < b)
    in
    let upper =
      pos (fun (l : Map_manifest.layer) ->
          Layering.layered l.cls && level l = b)
    in
    if List.fold_left max min_int lower > List.fold_left min max_int upper then
      ok := false
  done;
  Array.iteri
    (fun i (l : Map_manifest.layer) ->
      if l.pass = Inline then
        Array.iteri
          (fun j (k : Map_manifest.layer) ->
            if k.pass = Casing && k.cls = l.cls && k.bucket = l.bucket && j > i
            then ok := false)
          layers)
    layers;
  (* Arrows only for one-way buckets, after the inline of their class and bucket. *)
  Array.iteri
    (fun i (l : Map_manifest.layer) ->
      if l.pass = Arrows then begin
        if not (Map_manifest.oneway l.bucket) then ok := false;
        Array.iteri
          (fun j (k : Map_manifest.layer) ->
            if k.pass = Inline && k.cls = l.cls && k.bucket = l.bucket && j > i
            then ok := false)
          layers
      end)
    layers;
  check "layering: one-way arrows only on one-way buckets"
    (Array.exists (fun (l : Map_manifest.layer) -> l.pass = Arrows) layers)
    "";
  check
    "layering: higher levels drawn above, casings before inlines, arrows after"
    !ok "";
  (* The cycleways after every road of their level, before the railways. *)
  check "layering: cycleways over the roads of their level, under the railways"
    (List.for_all
       (fun b ->
         let at names =
           let cls = List.map Style.index names in
           pos (fun (l : Map_manifest.layer) ->
               List.mem l.cls cls && level l = b && l.pass <> Casing)
         in
         let cycleways = at [ "cycleway"; "cycle_path" ] in
         let after a b =
           List.fold_left min max_int a > List.fold_left max min_int b
         in
         List.length cycleways = 2
         && after cycleways
              (at
                 [
                   "motorway";
                   "trunk";
                   "primary";
                   "primary_lanes";
                   "secondary";
                   "tertiary";
                   "minor";
                   "service";
                   "footway";
                   "track";
                 ])
         && after (at [ "rail"; "tram" ]) cycleways)
       [ -1; 0; 1; 2 ])
    "";
  (* Bridges of paths: the synthesized edges and decks of all the path classes of a
     level come before every inline of those classes of that level, so that bridges of
     different paths meeting merge. *)
  let paths =
    List.map cls [ "sidewalk"; "footway"; "cycleway"; "track"; "steps" ]
  in
  let bridge_ok =
    List.for_all
      (fun b ->
        let of_pass p =
          pos (fun (l : Map_manifest.layer) ->
              l.bucket = b && l.pass = p && List.mem l.cls paths)
        in
        let edges = of_pass Casing and inlines = of_pass Inline in
        List.length edges = 2 * List.length paths
        && List.fold_left max min_int edges < List.fold_left min max_int inlines)
      [ 1; 2 ]
  in
  check "layering: bridge edges of paths below every path inline of the level"
    bridge_ok "";
  (* Tiers: the one-way bit only where arrows are drawn, levels only where casings are. *)
  let tb max_zoom =
    List.map (Layering.tier_bucket ~max_zoom) [ 0; 1; 2; 4; 5; 6 ]
  in
  let last = Array.length Tiers.defaults - 1 in
  check
    (Printf.sprintf "layering: tier buckets (arrows from %g, casings from %g)"
       Layering.arrow_zoom Layering.casing_zoom)
    (Layering.arrow_zoom = 16. && Layering.casing_zoom = 12.
    && tb infinity = [ 0; 1; 2; 4; 5; 6 ]
    && tb 14. = [ 0; 1; 1; 0; 1; 1 ]
    && tb 11. = [ 0; 0; 0; 0; 0; 0 ]
    && Tiers.directed Tiers.defaults.(last)
    && not (Array.exists Tiers.directed (Array.sub Tiers.defaults 0 last)))
    (String.concat " " (List.map string_of_int (tb 14.)))

(* Cycle lanes (Style.lane_classes): the side of the line drawn (one-way roads against
   their way reversed), the class, the bucket (one-way: 4; contraflow bike: 8);
   cliffs sided; labels of the road. *)
let test_lanes () =
  let line tags = Style.classify Line (("highway", "primary") :: tags) in
  let named c = if c < 0 then "-" else Style.name c in
  let cases =
    [
      ([], "primary", 0);
      ([ ("cycleway", "lane") ], "primary_lanes", 0);
      ([ ("cycleway", "track"); ("bridge", "yes") ], "primary_lanes", 1);
      ([ ("cycleway", "shared_lane") ], "primary", 0);
      ([ ("cycleway", "no") ], "primary", 0);
      ([ ("cycleway:both", "lane") ], "primary_lanes", 0);
      ([ ("cycleway:right", "lane") ], "primary_lane_right", 0);
      ([ ("cycleway:left", "lane") ], "primary_lane_left", 0);
      ( [ ("cycleway:right", "lane"); ("cycleway:left", "lane") ],
        "primary_lanes",
        0 );
      ([ ("oneway", "yes"); ("cycleway", "lane") ], "primary_lane_right", 4);
      ( [ ("oneway", "yes"); ("cycleway", "opposite_lane") ],
        "primary_lane_left",
        12 );
      (* Against its way: drawn reversed, its right lane on the left. *)
      ([ ("oneway", "-1"); ("cycleway:right", "lane") ], "primary_lane_left", 4);
      ( [ ("oneway", "-1"); ("cycleway:left", "opposite_lane") ],
        "primary_lane_right",
        12 );
      ( [ ("junction", "roundabout"); ("cycleway", "lane") ],
        "primary_lane_right",
        4 );
      ([ ("tunnel", "yes"); ("cycleway", "lane") ], "tunnel_major", 0);
    ]
  in
  let got =
    List.map
      (fun (tags, _, _) ->
        let tags = ("highway", "primary") :: tags in
        let c = Style.classify Line tags in
        (named c, if c < 0 then -1 else Layering.bucket c tags))
      cases
  in
  let want = List.map (fun (_, n, b) -> (n, b)) cases in
  ignore line;
  check "lanes: classes and buckets by side, one-way and level" (got = want)
    (String.concat "; "
       (List.map (fun (n, b) -> Printf.sprintf "%s %d" n b) got));
  let cls name =
    Option.get
      (Array.find_index
         (fun (c : Style.style_class) -> c.name = name)
         Style.classes)
  in
  let minor_right =
    Style.classify Line
      [ ("highway", "residential"); ("cycleway:right", "lane") ]
  in
  check "lanes: minor roads, cliffs sided, roads and lanes on both sides not"
    (named minor_right = "minor_lane_right"
    && Layering.sided (cls "cliff")
    && Layering.bucket (cls "cliff") [] = 0
    && Layering.sided (cls "minor_lane_left")
    && Layering.directed (cls "minor_lane_left")
    && Layering.layered (cls "secondary_lanes")
    && (not (Layering.sided (cls "primary")))
    && (not (Layering.sided (cls "minor_lanes")))
    && not (Layering.sided (cls "protected_area")))
    "";
  check "oneway: contraflow bit for two-way cycling on one-way roads"
    (Layering.bucket (cls "minor") [ ("oneway", "yes") ] = Layering.oneway_bit
    && Layering.bucket (cls "minor")
         [ ("oneway", "yes"); ("oneway:bicycle", "no") ]
       = Layering.oneway_bit + Layering.contraflow_bit
    && Layering.bucket (cls "minor_lane_left")
         [ ("oneway", "yes"); ("cycleway", "opposite_lane") ]
       = Layering.oneway_bit + Layering.contraflow_bit
    && Layering.bucket (cls "minor")
         [
           ("oneway", "yes"); ("oneway:bicycle", "yes"); ("cycleway", "opposite");
         ]
       = Layering.oneway_bit
    && Layering.bucket (cls "minor") [ ("oneway:bicycle", "no") ] = 0
    && Layering.tier_bucket ~max_zoom:infinity 13 = 13
    && Layering.tier_bucket ~max_zoom:14. 13 = 1
    && Layering.tier_bucket ~max_zoom:14. 5 = 1)
    "";
  check "lanes: labelled as their roads"
    (List.for_all
       (fun (v, r) ->
         Label_style.line_class (cls v) = Label_style.line_class (cls r)
         && Option.is_some (Label_style.line_class (cls v)))
       [
         ("primary_lanes", "primary");
         ("secondary_lane_left", "secondary");
         ("tertiary_lane_right", "tertiary");
         ("minor_lanes", "minor");
       ])
    "";
  (* Every lane layer beside its line, at the road's half width less 0.75 px, on its
     side; no lane layer in packs (an ornament). *)
  let lane_layers name =
    List.filter_map
      (fun (l : Style.layer) -> l.paint.offset)
      Style.classes.(cls name).layers
  in
  check "lanes: offsets by side"
    (List.map
       (fun (o : Map_pack.offset) -> (o.ref_k, o.px))
       (lane_layers "minor_lanes")
     = [ (0.5, -0.75); (-0.5, 0.75) ]
    && List.map
         (fun (o : Map_pack.offset) -> (o.ref_k, o.px))
         (lane_layers "minor_lane_right")
       = [ (-0.5, 0.75) ]
    && List.for_all
         (fun (l : Style.layer) -> Option.is_none l.paint.offset)
         (Style.undashed Style.classes.(cls "minor_lanes").layers))
    ""

(* ---- On an extract ---- *)

let ints = Type.(list int)
let read_file f = In_channel.with_open_bin f In_channel.input_all

let multi_polygon xs ys parts polygons =
  {
    Geom.Multi_polygon.coords = Geom.Coords.of_arrays xs ys;
    rings = parts;
    polygons;
  }

let shape_area (_, xs, ys, parts, polygons) =
  Measure.multi_polygon_area_m2 (multi_polygon xs ys parts polygons)

let shape_length (closed, xs, ys, parts, _) =
  let c = Geom.Coords.of_arrays xs ys in
  let s = ref 0. in
  for k = 0 to Array.length parts - 2 do
    let p = Geom.Coords.sub c ~pos:parts.(k) ~len:(parts.(k + 1) - parts.(k)) in
    s := !s +. if closed then Measure.ring_length_m p else Measure.length_m p
  done;
  !s

(* Tier rows checked on the source features through the row function: simplification
   bounds, ring validity, conservation by shattering. *)
let check_transform name tables =
  let tiers = Tiers.defaults in
  let worst_area = Array.make (Array.length tiers) 0.
  and short_rings = ref 0
  and checked = ref 0 in
  let cut_area_err = ref 0.
  and cut_len_err = ref 0.
  and cut = ref 0
  and cut_outlines = ref 0
  and outline_err = ref 0. in
  let vertices = Array.make (Array.length tiers) 0 and total = ref 0 in
  Tiers.classified tables
  |> Q.iter_rows (fun r ->
      let get n ty = Row.get r (col ~ty n) in
      let cls = get "cls" Type.int and closed = get "closed" Type.bool in
      let shape : Tiers.shape =
        ( closed,
          Array.of_list (get "lons" ints),
          Array.of_list (get "lats" ints),
          Array.of_list (get "parts" ints),
          Array.of_list (get "polygons" ints) )
      in
      let _, xs, _, parts, _ = shape in
      total := !total + Array.length xs;
      Array.iteri
        (fun k tier ->
          if Tiers.in_tier tier cls then begin
            let pieces, shattered = Tiers.transform tier ~cls shape in
            List.iter
              (fun (c, xs, _, parts, _) ->
                vertices.(k) <- vertices.(k) + Array.length xs;
                if c then
                  for j = 0 to Array.length parts - 2 do
                    if parts.(j + 1) - parts.(j) < 3 then incr short_rings
                  done)
              pieces;
            let fill = closed && Style.has_fill cls in
            (* Simplification moves each kept boundary within the tolerance: the area of a
               simplified, unshattered polygon differs by at most its perimeter times the
               tolerance (in metres, generously converted from Mercator). *)
            (match pieces with
            | [ s ] when fill && (not shattered) && tier.tolerance_px > 0. ->
                incr checked;
                let a0 = shape_area shape and a1 = shape_area s in
                let bound = shape_length shape *. Tiers.tolerance_m tier in
                if bound > 0. then
                  worst_area.(k) <-
                    Float.max worst_area.(k) (Float.abs (a1 -. a0) /. bound)
            | _ -> ());
            if shattered && tier.tolerance_px = 0. then begin
              (* Cut points are rounded to the 1e-7 degree grid (half a unit, under 1 cm):
                 errors are bounded by 1 cm times the pieces' boundary length (area) or by
                 2 cm per piece end (length). *)
              incr cut;
              let total f = List.fold_left (fun a p -> a +. f p) 0. pieces in
              let ends =
                total (fun (_, _, _, parts, _) ->
                    float (2 * (Array.length parts - 1)))
              in
              if fill then
                cut_area_err :=
                  Float.max !cut_area_err
                    (Float.abs (total shape_area -. shape_area shape)
                    /. (0.01 *. total shape_length))
              else if closed then begin
                incr cut_outlines;
                (* Outline-only areas are cut as lines: no ring left, length conserved. *)
                if List.exists (fun (c, _, _, _, _) -> c) pieces then
                  outline_err := infinity
                else
                  outline_err :=
                    Float.max !outline_err
                      (Float.abs (total shape_length -. shape_length shape)
                      /. (0.02 *. ends))
              end
              else
                cut_len_err :=
                  Float.max !cut_len_err
                    (Float.abs (total shape_length -. shape_length shape)
                    /. (0.02 *. ends))
            end
          end)
        tiers;
      ignore parts);
  Printf.printf "     vertices: source %d, tiers %s\n" !total
    (String.concat " / " (Array.to_list (Array.map string_of_int vertices)));
  check
    (name ^ ": no simplified ring with fewer than 3 vertices")
    (!short_rings = 0)
    (string_of_int !short_rings);
  check
    (name ^ ": simplified areas within perimeter x tolerance")
    (Array.for_all (fun w -> w <= 1.) worst_area)
    (String.concat " " (Array.to_list (Array.map string_of_float worst_area)));
  Printf.printf
    "     %d polygons simplified; worst |area change| / (perimeter x \
     tolerance) per tier: %s\n"
    !checked
    (String.concat " "
       (Array.to_list (Array.map (Printf.sprintf "%.3f") worst_area)));
  check
    (name ^ ": shattering conserves area, length, outlines cut as lines")
    (!cut_area_err <= 1. && !cut_len_err <= 1. && !outline_err <= 1.)
    (Printf.sprintf "area %g length %g outline %g" !cut_area_err !cut_len_err
       !outline_err);
  Printf.printf
    "     last tier: %d features shattered (%d outlines); worst error / \
     rounding bound: area %.2f, length %.2f, outline %.2f\n"
    !cut !cut_outlines !cut_area_err !cut_len_err !outline_err

let tri_area (p : Map_chunk.float32s) i j k =
  let x n = p.{2 * n} and y n = p.{(2 * n) + 1} in
  (((x j -. x i) *. (y k -. y i)) -. ((x k -. x i) *. (y j -. y i))) /. 2.

let ring_area (p : Map_chunk.float32s) a n =
  let s = ref 0. in
  for i = 0 to n - 1 do
    let j = if i = n - 1 then a else a + i + 1 in
    s :=
      !s
      +. ((p.{2 * (a + i)} *. p.{(2 * j) + 1})
         -. (p.{2 * j} *. p.{(2 * (a + i)) + 1}))
  done;
  !s /. 2.

(* The label chunks of a built map (M9): each reads and checks, with classes of the
   manifest, the tier it is filed under and its box; ids unique per tier; zooms meeting the
   tier's; no line of a (class, text) twice in a tier (chains joined, not duplicated); and
   expected place names in the expected tiers. *)
let check_labels name (m : Map_manifest.t) src =
  let ok = ref true and detail = ref "" in
  let fail fmt =
    Printf.ksprintf
      (fun s ->
        if !ok then detail := s;
        ok := false)
      fmt
  in
  let per_tier =
    Array.mapi
      (fun k (lt : Map_manifest.label_tier) ->
        List.init lt.label_count (fun j ->
            let i = lt.label_first + j in
            let c = m.chunks.(i) in
            match
              Map_labels.read_any
                ?icons:(Map_manifest.icons_of_classes m)
                ~inflate:Osm_render.Deflate.inflate_raw
                (Container.sub_source src ~pos:(int_of_float c.offset)
                   ~len:c.length)
            with
            | l ->
                (* Classes, icons, the tier (a label set's: its tier's) and the pass. *)
                (try Map_manifest.check_labels m i l
                 with Container.Format_error e -> fail "chunk %d: %s" i e);
                if l.tier <> Map_manifest.label_tier_tier m k then
                  fail "chunk %d: tier %d filed under %d" i l.tier k;
                (* The manifest's box holds the chunk's and the reach of its texts. *)
                if not (Map_chunk.contains c.box l.box) then
                  fail "chunk %d: box not within the manifest's" i;
                if Array.length l.labels <> c.features then
                  fail "chunk %d: %d labels, manifest says %d" i
                    (Array.length l.labels) c.features;
                for q = 0 to (Bigarray.Array1.dim l.points / 2) - 1 do
                  let x = l.origin_x +. l.points.{2 * q}
                  and y = l.origin_y +. l.points.{(2 * q) + 1} in
                  let b = l.box in
                  if
                    x < b.min_x -. 1e-3
                    || x > b.max_x +. 1e-3
                    || y < b.min_y -. 1e-3
                    || y > b.max_y +. 1e-3
                  then fail "chunk %d: point outside its box" i
                done;
                l
            | exception Container.Format_error e ->
                fail "chunk %d: %s" i e;
                {
                  Map_labels.tier = k;
                  origin_x = 0.;
                  origin_y = 0.;
                  box = Map_chunk.empty_box;
                  labels = [||];
                  points =
                    Bigarray.Array1.create Bigarray.float32 Bigarray.c_layout 0;
                }))
      m.label_tiers
  in
  check
    (name ^ ": label chunks read and check, in their tier and box")
    !ok !detail;
  ok := true;
  detail := "";
  let dup_ids = ref 0
  and zooms = ref 0
  and dup_segments = ref 0
  and segments = ref 0 in
  Array.iteri
    (fun k chunks ->
      let tier = m.tiers.(Map_manifest.label_tier_tier m k) in
      let ids = Hashtbl.create 1024 and segs = Hashtbl.create 4096 in
      List.iter
        (fun (l : Map_labels.t) ->
          Array.iter
            (fun (b : Map_labels.label) ->
              (* An unnamed point of interest with a house number, or a road with both a
                 street name and a ref shield, emits one label per class. *)
              let key = (b.osm_type, b.id, b.piece, b.cls) in
              if Hashtbl.mem ids key then incr dup_ids;
              Hashtbl.replace ids key ();
              if
                not
                  ((* A point of interest from the zoom of the theme that shows it
                      first. *)
                   List.fold_left
                     (fun z theme ->
                       Float.min z
                         (Map_format.Map_theme.label_zoom theme
                            m.label_classes.(b.cls).name b.min_zoom))
                     b.min_zoom Map_format.Map_theme.all
                   < tier.max_zoom +. 0.5
                  && b.max_zoom > tier.min_zoom -. 0.5)
              then incr zooms;
              if m.label_classes.(b.cls).placement = Line then
                for q = b.point_first to b.point_first + b.point_count - 2 do
                  let p q =
                    ( Float.round ((l.origin_x +. l.points.{2 * q}) *. 10.),
                      Float.round ((l.origin_y +. l.points.{(2 * q) + 1}) *. 10.)
                    )
                  in
                  let a = p q and c = p (q + 1) in
                  if a <> c then begin
                    let sk = (b.cls, b.text, min a c, max a c) in
                    incr segments;
                    if Hashtbl.mem segs sk then incr dup_segments;
                    Hashtbl.replace segs sk ()
                  end
                done)
            l.labels)
        chunks)
    per_tier;
  check
    (name ^ ": label ids unique per tier")
    (!dup_ids = 0) (string_of_int !dup_ids);
  check
    (name ^ ": label zooms meet their tier's")
    (!zooms = 0) (string_of_int !zooms);
  check
    (Printf.sprintf
       "%s: no line segment twice for one class and text (%d segments, %d \
        repeated)"
       name !segments !dup_segments)
    (!dup_segments = 0)
    (Printf.sprintf "%d repeated" !dup_segments);
  (* A named building or landuse area that is a point of interest has its name on the
     point of interest only, not also as an area label (in the label sets of a tier:
     points of interest have label sets of their own). *)
  let poi_areas = ref 0 and both = ref 0 in
  let area_ids = Array.map (fun _ -> Hashtbl.create 1024) m.tiers
  and poi_ids = Array.map (fun _ -> Hashtbl.create 1024) m.tiers in
  Array.iteri
    (fun k chunks ->
      let t = Map_manifest.label_tier_tier m k in
      List.iter
        (fun (l : Map_labels.t) ->
          Array.iter
            (fun (b : Map_labels.label) ->
              let key = (b.osm_type, b.id) in
              if b.osm_type <> 0 then
                if b.cls >= Osm_render.Label_style.count then begin
                  incr poi_areas;
                  Hashtbl.replace poi_ids.(t) key ()
                end
                else
                  match m.label_classes.(b.cls).name with
                  | "building" | "landuse" ->
                      Hashtbl.replace area_ids.(t) key ()
                  | _ -> ())
            l.labels)
        chunks)
    per_tier;
  Array.iteri
    (fun t ids ->
      Hashtbl.iter
        (fun key () -> if Hashtbl.mem area_ids.(t) key then incr both)
        ids)
    poi_ids;
  check
    (Printf.sprintf
       "%s: no building or landuse area label on a point of interest (%d \
        labels of areas of interest)"
       name !poi_areas)
    (!both = 0) (string_of_int !both);
  let counts =
    Array.map
      (List.fold_left (fun n (l : Map_labels.t) -> n + Array.length l.labels) 0)
      per_tier
  in
  Printf.printf "     labels per tier: %s\n"
    (String.concat ", " (Array.to_list (Array.map string_of_int counts)));
  let has k text cls =
    List.exists
      (fun (l : Map_labels.t) ->
        Array.exists
          (fun (b : Map_labels.label) ->
            b.text = text && m.label_classes.(b.cls).name = cls)
          l.labels)
      per_tier.(k)
  in
  let expected =
    match name with
    | "monaco" ->
        [
          ("Monaco", "town", [ 1; 2; 3; 4 ]);
          ("Monte-Carlo", "suburb", [ 2; 3; 4 ]);
          ("Boulevard du Larvotto", "road_primary", [ 3; 4 ]);
        ]
    | "liechtenstein" ->
        [
          ("Vaduz", "town", [ 1; 2; 3; 4 ]);
          ("Schaan", "town", [ 1; 2; 3; 4 ]);
          ("Rhein", "river", [ 2; 3; 4 ]);
        ]
    | _ -> []
  in
  List.iter
    (fun (text, cls, tiers) ->
      check
        (Printf.sprintf "%s: %s (%s) in tiers %s" name text cls
           (String.concat ", " (List.map string_of_int tiers)))
        (List.for_all (fun k -> has k text cls) tiers)
        "")
    expected;
  (* Placement on the real labels of the last tier: deterministic under shuffling. *)
  let k = Array.length m.tiers - 1 in
  let cands =
    List.concat_map
      (fun (l : Map_labels.t) ->
        Array.to_list l.labels
        |> List.map (fun (b : Map_labels.label) ->
            let st = m.label_classes.(b.cls) in
            let line = st.placement = Line && b.point_count >= 2 in
            let n = if line then b.point_count else 1 in
            {
              Label_place.priority = b.priority;
              osm_type = b.osm_type;
              id = b.id;
              piece = b.piece;
              cls = b.cls;
              text = b.text;
              line;
              width = 7. *. float (String.length b.text);
              height = st.size_px *. 1.5;
              padding = st.padding_px;
              repeat = st.repeat_px;
              max_angle = st.max_angle;
              icon = 0.;
              offset = st.offset_px;
              shield = Option.is_some st.shield;
              corners = [||];
              note = "";
              xs =
                Array.init n (fun q ->
                    l.origin_x +. l.points.{2 * (b.point_first + q)});
              ys =
                Array.init n (fun q ->
                    l.origin_y +. l.points.{(2 * (b.point_first + q)) + 1});
            }))
      per_tier.(k)
    |> Array.of_list
  in
  let ppu = 256. *. (2. ** 17.) /. (2. *. Float.pi *. 6378137.) in
  let sign c (p : Label_place.placed array) =
    Array.to_list p
    |> List.map (fun (q : Label_place.placed) ->
        (c.(q.cand).Label_place.id, c.(q.cand).piece, q.x, q.y))
    |> List.sort compare
  in
  let p = Label_place.place ~ppu cands in
  let rnd = Random.State.make [| 11 |] in
  let shuffled = Array.copy cands in
  for i = Array.length shuffled - 1 downto 1 do
    let j = Random.State.int rnd (i + 1) in
    let t = shuffled.(i) in
    shuffled.(i) <- shuffled.(j);
    shuffled.(j) <- t
  done;
  check
    (Printf.sprintf
       "%s: placement of tier %d at zoom 17 (%d of %d labels) independent of \
        order"
       name k (Array.length p) (Array.length cands))
    (sign cands p = sign shuffled (Label_place.place ~ppu shuffled))
    "";
  (* The chain (hysteresis) against a plain placement at each step's zoom, tier by tier:
     point labels the plain placement shows and the chain does not (hidden by labels
     kept from the steps below: the price of the hysteresis), at most 5% (or 3). *)
  Array.iteri
    (fun k chunks ->
      let labels =
        List.concat_map
          (fun (l : Map_labels.t) ->
            List.map (fun b -> (l, b)) (Array.to_list l.labels))
          chunks
      in
      let cands =
        List.map
          (fun ((l : Map_labels.t), (b : Map_labels.label)) ->
            let st = m.label_classes.(b.cls) in
            let line = st.placement = Line && b.point_count >= 2 in
            let n = if line then b.point_count else 1 in
            {
              Label_place.priority = b.priority;
              osm_type = b.osm_type;
              id = b.id;
              piece = b.piece;
              cls = b.cls;
              text = b.text;
              line;
              width = 7. *. float (String.length b.text);
              height = st.size_px *. 1.5;
              padding = st.padding_px;
              repeat = st.repeat_px;
              max_angle = st.max_angle;
              icon = 0.;
              offset = st.offset_px;
              shield = Option.is_some st.shield;
              corners = [||];
              note = "";
              xs =
                Array.init n (fun q ->
                    l.origin_x +. l.points.{2 * (b.point_first + q)});
              ys =
                Array.init n (fun q ->
                    l.origin_y +. l.points.{(2 * (b.point_first + q)) + 1});
            })
          labels
        |> Array.of_list
      in
      let zooms =
        Array.of_list
          (List.map
             (fun (_, (b : Map_labels.label)) -> (b.min_zoom, b.max_zoom))
             labels)
      in
      let tier = m.tiers.(k) in
      let base = tier.min_zoom -. 0.5
      and top = Float.min (tier.max_zoom +. 0.3) 19. in
      if Array.length cands > 0 then begin
        let c = Label_place.chain ~base cands zooms in
        let shown = ref 0 and missed = ref 0 in
        for step = 0 to Label_place.level ~base top do
          let z = Label_place.step_zoom ~base step in
          let chained =
            Option.get (Label_place.advance c step ~continue:(fun () -> true))
          in
          let elig =
            List.filter
              (fun i ->
                fst zooms.(i) < z +. Label_place.step && snd zooms.(i) > z)
              (List.init (Array.length cands) Fun.id)
          in
          let sub = Array.of_list (List.map (fun i -> cands.(i)) elig) in
          let plain =
            Label_place.place ~ppu:(Mercator.pixels_per_unit ~zoom:z) sub
          in
          let mem i =
            Array.exists (fun (q : Label_place.placed) -> q.cand = i) chained
          in
          Array.iter
            (fun (q : Label_place.placed) ->
              let i = List.nth elig q.cand in
              if not cands.(i).line then begin
                incr shown;
                if not (mem i) then incr missed
              end)
            plain
        done;
        check
          (Printf.sprintf
             "%s: tier %d, chain from zoom %.2f: %d of %d point labels of the \
              plain placements hidden by kept ones"
             name k base !missed !shown)
          (!missed * 100 <= 5 * max 1 !shown || !missed <= 3)
          ""
      end)
    (Array.sub per_tier 0 (Array.length m.tiers))

(* Format v3's tier tables (grid integers), per tier:
   - shattering cells: square, of side Tiers.grid_cell, with a corner at
     Tiers.grid_cell_origin: every piece (row with piece > 0) lies in one cell (a point
     on a side belongs to both cells);
   - coverage, as the chunk builder triangulates (the row's fallback triangles, else
     earcut on its points): the fill rows not covered exactly (a clockwise triangle, or
     the triangles' signed area not the polygons'), and those of them whose area is
     wrong, at most as many as known for the maps of the tests (the cells, the
     triangulator or the repair made worse otherwise), and
     none in the wood of the Grünewald (Luxembourg, relation 17875238), which square cells
     once painted over its clearings. *)
let known_inexact =
  [
    ("monaco", ([| 0; 0; 0; 0; 0 |], [| 0; 0; 0; 0; 0 |]));
    ("liechtenstein", ([| 0; 0; 0; 0; 1 |], [| 0; 0; 0; 0; 0 |]));
    (* Tier 1 (7..10), tier 2 (10..12), tier 3 (12..14), tier 4 (14..inf). *)
    ("luxembourg", ([| 0; 48; 48; 23; 10 |], [| 0; 0; 0; 0; 1 |]));
  ]

let check_v3_rows name ~base db (m : Map_manifest.t) =
  let grunewald = ref 0 and grunewald_inexact = ref 0 in
  Array.iteri
    (fun k _ ->
      let g = { Tiers.frame = m.frame; quantum = Chunk_build.v3_quantum k } in
      let side = Tiers.grid_cell g Tiers.defaults.(k)
      and cx, cy = Tiers.grid_cell_origin g in
      let fd a = if a >= 0 then a / side else -((-a + side - 1) / side) in
      let pieces = ref 0
      and outside = ref 0
      and fills = ref 0
      and inexact = ref 0
      and wrong_area = ref 0 in
      let open Tiers.Feature in
      Q.scan (Db.table db (Printf.sprintf "render/tier%d" k) ~def)
      |> Q.iter_rows (fun r ->
          let xs = Array.of_list (Row.get r lons)
          and ys = Array.of_list (Row.get r lats) in
          if Row.get r piece > 0 then begin
            incr pieces;
            let x0 = Array.fold_left min max_int xs
            and x1 = Array.fold_left max min_int xs in
            let y0 = Array.fold_left min max_int ys
            and y1 = Array.fold_left max min_int ys in
            if
              (fd (x0 - cx) <> fd (x1 - cx - 1) && x1 > x0)
              || (fd (y0 - cy) <> fd (y1 - cy - 1) && y1 > y0)
            then incr outside
          end;
          let cls_ = Row.get r cls in
          if Row.get r closed && Style.has_fill cls_ then begin
            incr fills;
            let parts_ = Array.of_list (Row.get r parts)
            and polys = Array.of_list (Row.get r polygons) in
            let t =
              match Row.get r fallback with
              | [] ->
                  Array.of_list
                    (Build.triangles (Row.get r lons) (Row.get r lats)
                       (Row.get r parts) (Row.get r polygons))
              | l -> Array.of_list l
            in
            let want = ref 0 in
            for p = 0 to Array.length polys - 2 do
              for q = polys.(p) to polys.(p + 1) - 1 do
                let a =
                  abs
                    (Tiers.ring_area2 xs ys parts_.(q)
                       (parts_.(q + 1) - parts_.(q)))
                in
                want := !want + if q = polys.(p) then a else -a
              done
            done;
            let got = ref 0 and cw = ref false in
            for j = 0 to (Array.length t / 3) - 1 do
              let a = t.(3 * j)
              and b = t.((3 * j) + 1)
              and d = t.((3 * j) + 2) in
              let o =
                ((xs.(b) - xs.(a)) * (ys.(d) - ys.(a)))
                - ((xs.(d) - xs.(a)) * (ys.(b) - ys.(a)))
              in
              if o < 0 then cw := true;
              got := !got + o
            done;
            let bad = !cw || !got <> !want in
            if bad then incr inexact;
            if !got <> !want then incr wrong_area;
            if Row.get r osm_type = "relation" && Row.get r osm_id = 17875238
            then begin
              incr grunewald;
              if bad then incr grunewald_inexact
            end
          end);
      check
        (Printf.sprintf
           "%s: tier %d: square cells of %d grid units, each of the %d pieces \
            in one cell"
           name k side !pieces)
        (!outside = 0)
        (Printf.sprintf "%d pieces over two cells" !outside);
      match List.assoc_opt base known_inexact with
      | Some (max, max_area) ->
          check
            (Printf.sprintf
               "%s: tier %d: %d fill rows not covered exactly of %d (at most \
                %d), %d of them of a wrong area (at most %d)"
               name k !inexact !fills max.(k) !wrong_area max_area.(k))
            (!inexact <= max.(k) && !wrong_area <= max_area.(k))
            ""
      | None ->
          Printf.printf
            "     tier %d: %d fill rows not covered exactly of %d, %d of a \
             wrong area\n"
            k !inexact !fills !wrong_area)
    m.tiers;
  if !grunewald > 0 then
    check
      (Printf.sprintf
         "%s: the Grünewald wood (relation 17875238) covered exactly in its %d \
          rows"
         name !grunewald)
      (!grunewald_inexact = 0)
      (Printf.sprintf "%d rows not" !grunewald_inexact)

(* The labels of the label chunks against the tier tables they come from
   (render/labels<k>): every row in exactly one chunk and nothing else there, its fields
   and text exact, its points from the row's: in a map of format 3 (label chunks of
   format 2) on the grid of the tier's quantum, exactly the row's frame coordinates
   rounded to it (as Tiers.grid_x), within half a quantum of them plus the float32
   rounding of the point relative to the chunk's origin (reported); in a map of format
   2, within that rounding (1 mm and 2^-24 relative) of them. Format 3: no label of a
   chunk but its first is a jump from the labels before it (Chunk_build.jump on the
   boxes of the manifest: the rows' points grown by their reach, Labels.reach), and the
   chunks cut at a jump short of their size are counted. *)
let check_label_source name db (m : Map_manifest.t) src =
  let module T = Osm_render.Labels.Tier in
  let v3 = m.chunk_format = 3 in
  let rows = ref 0
  and missing = ref 0
  and extra = ref 0
  and differ = ref 0
  and off = ref 0 in
  let max_d = ref 0. and max_resid = ref 0. and versions = ref [] in
  let inner_jumps = ref 0 and jump_cuts = ref 0 in
  Array.iteri
    (fun k (lt : Map_manifest.label_tier) ->
      let h = Hashtbl.create 4096 in
      for i = lt.label_first to lt.label_first + lt.label_count - 1 do
        let c = m.chunks.(i) in
        let s =
          Container.sub_source src ~pos:(int_of_float c.offset) ~len:c.length
        in
        let v = Map_labels.stored_version s in
        if not (List.mem v !versions) then versions := v :: !versions;
        let ch =
          Map_labels.read_any ~inflate:Osm_render.Deflate.inflate_raw s
        in
        Array.iter
          (fun (l : Map_labels.label) ->
            Hashtbl.replace h (l.osm_type, l.id, l.piece, l.cls) (i, ch, l))
          ch.labels
      done;
      let q = Chunk_build.v3_quantum k in
      let zoom z =
        if z = infinity then z else Float.round (z *. 100.) /. 100.
      in
      let margin =
        Chunk_build.jump_margin ~format_v3:false ~index:k Tiers.defaults.(k)
      in
      let last = ref (-1) and run_box = ref (0., 0., 0., 0.) in
      Q.scan (Db.table db (Printf.sprintf "render/labels%d" k) ~def:T.def)
      |> Q.iter_rows (fun r ->
          incr rows;
          let key =
            ( Row.get r T.osm_type,
              float (Row.get r T.osm_id),
              Row.get r T.piece,
              Row.get r T.cls )
          in
          match Hashtbl.find_opt h key with
          | None -> incr missing
          | Some (i, (ch : Map_labels.t), (l : Map_labels.label)) ->
              Hashtbl.remove h key;
              let lons = Array.of_list (Row.get r T.lons)
              and lats = Array.of_list (Row.get r T.lats) in
              let rx, ry =
                Osm_render.Labels.reach Tiers.defaults.(k)
                  ~cls:(Row.get r T.cls) ~min_zoom:(Row.get r T.min_zoom)
                  ~text:(Row.get r T.text)
              in
              let xs = Array.map (Map_pack.x_of_lon m.frame) lons
              and ys = Array.map (Map_pack.y_of_lat m.frame) lats in
              let box =
                ( Array.fold_left Float.min infinity xs -. rx,
                  Array.fold_left Float.min infinity ys -. ry,
                  Array.fold_left Float.max neg_infinity xs +. rx,
                  Array.fold_left Float.max neg_infinity ys +. ry )
              in
              if !last >= 0 && Chunk_build.jump ~margin !run_box box then
                if i = !last then incr inner_jumps else incr jump_cuts;
              (run_box :=
                 if i <> !last then box
                 else
                   let x0, y0, x1, y1 = !run_box and a0, b0, a1, b1 = box in
                   ( Float.min x0 a0,
                     Float.min y0 b0,
                     Float.max x1 a1,
                     Float.max y1 b1 ));
              last := i;
              if
                l.cls <> Row.get r T.cls
                || l.priority <> Row.get r T.priority
                || l.min_zoom <> zoom (Row.get r T.min_zoom)
                || l.max_zoom <> zoom (Row.get r T.max_zoom)
                || l.text <> Row.get r T.text
                || l.point_count <> Array.length lons
              then incr differ
              else
                Array.iteri
                  (fun j lon ->
                    let p = l.point_first + j in
                    let fx = ch.points.{2 * p}
                    and fy = ch.points.{(2 * p) + 1} in
                    let x = ch.origin_x +. fx and y = ch.origin_y +. fy in
                    let sx = Map_pack.x_of_lon m.frame lon
                    and sy = Map_pack.y_of_lat m.frame lats.(j) in
                    let d =
                      Float.max (Float.abs (x -. sx)) (Float.abs (y -. sy))
                    in
                    max_d := Float.max !max_d (if v3 then d /. (q /. 2.) else d);
                    let rounding =
                      1e-3 +. (Float.max (Float.abs fx) (Float.abs fy) *. 6e-8)
                    in
                    if v3 then begin
                      let gx = Float.round (sx /. q)
                      and gy = Float.round (sy /. q) in
                      let resid =
                        Float.max
                          (Float.abs (x -. (gx *. q)))
                          (Float.abs (y -. (gy *. q)))
                      in
                      max_resid := Float.max !max_resid resid;
                      if
                        Float.round (x /. q) <> gx
                        || Float.round (y /. q) <> gy
                        || d > (q /. 2.) +. rounding
                      then incr off
                    end
                    else if d > rounding then incr off)
                  lons);
      extra := !extra + Hashtbl.length h)
    m.label_tiers;
  let versions = List.sort compare !versions in
  check
    (Printf.sprintf
       "%s: label chunks (version%s %s) hold the tier tables' labels exactly \
        (%d rows; points: largest distance %.4f %s, float32 residual from the \
        grid %.2e m)"
       name
       (if List.length versions > 1 then "s" else "")
       (String.concat ", " (List.map string_of_int versions))
       !rows !max_d
       (if v3 then "half quanta" else "m")
       !max_resid)
    (!missing = 0 && !extra = 0 && !differ = 0 && !off = 0
    && versions
       = if v3 then [ Map_labels.version_2 ] else [ Map_labels.version ])
    (Printf.sprintf "%d missing, %d extra, %d differ, %d points off" !missing
       !extra !differ !off);
  if v3 then begin
    check
      (Printf.sprintf
         "%s: no jump inside a label chunk (%d label chunks end before one)"
         name !jump_cuts)
      (!inner_jumps = 0)
      (Printf.sprintf "%d jumps inside label chunks" !inner_jumps);
    (* The largest label chunk truncated anywhere, and corrupted: Format_error, never
       another exception. *)
    let lt = m.label_tiers.(Array.length m.label_tiers - 1) in
    let i = ref lt.label_first in
    for j = lt.label_first to lt.label_first + lt.label_count - 1 do
      if m.chunks.(j).length > m.chunks.(!i).length then i := j
    done;
    let c = m.chunks.(!i) in
    let s =
      (Container.sub_source src ~pos:(int_of_float c.offset) ~len:c.length)
        .sub_string ~pos:0 ~len:c.length
    in
    let read s =
      Map_labels.read_any ~inflate:Osm_render.Deflate.inflate_raw
        (Container.source_of_string s)
    in
    let other = ref 0 and accepted = ref 0 in
    let try_ s =
      match read s with
      | _ -> incr accepted
      | exception Container.Format_error _ -> ()
      | exception e ->
          incr other;
          Printf.printf "     %s\n" (Printexc.to_string e)
    in
    for n = 0 to c.length - 1 do
      try_ (String.sub s 0 n)
    done;
    let truncated_accepted = !accepted in
    let rnd = Random.State.make [| 11 |] in
    for _ = 1 to 500 do
      let b = Bytes.of_string s in
      for _ = 1 to 1 + Random.State.int rnd 4 do
        Bytes.set b
          (Random.State.int rnd c.length)
          (Char.chr (Random.State.int rnd 256))
      done;
      try_ (Bytes.to_string b)
    done;
    check
      (Printf.sprintf
         "%s: label chunk %d (%d bytes): every truncation rejected, 500 \
          corruptions valid or Format_error (%d valid)"
         name !i c.length
         (!accepted - truncated_accepted))
      (truncated_accepted = 0 && !other = 0)
      (Printf.sprintf "%d truncations accepted, %d other exceptions"
         truncated_accepted !other)
  end

let check_map ?(v3 = false) name db ~tables ~dir =
  let base = name in
  let manifest = Filename.concat dir (name ^ ".map")
  and data = Filename.concat dir (name ^ ".chunks") in
  let name = if v3 then name ^ " (format v3)" else name in
  let c0 = Sys.time () in
  let options = { Chunk_build.default_options with format_v3 = v3 } in
  let m, stats = Chunk_build.build ~options db tables ~manifest ~data in
  Printf.printf "     built in %.1f s CPU: %d chunks, %.2f MB\n"
    (Sys.time () -. c0)
    (Array.length m.chunks)
    (m.data_length /. 1048576.);
  let file = read_file data in
  let src = Container.source_of_string file in
  let m' =
    Map_manifest.read (Container.source_of_string (read_file manifest))
  in
  if m'.paging.index <> "" then
    Map_manifest.load_index ~digest:Map_digest.digest m'
      (Container.source_of_string
         (read_file (Filename.concat dir m'.paging.index)));
  check
    (name ^ ": manifest read back, with its pages")
    (m'.chunks = m.chunks && m'.nodes = m.nodes && Map_manifest.complete m')
    "";
  (try
     Map_manifest.check_tree m';
     check (name ^ ": tree nodes bound their children") true ""
   with Container.Format_error e ->
     check (name ^ ": tree nodes bound their children") false e);
  (* The geometry chunks (the label chunks follow them: check_labels). *)
  let n_geo = m.label_tiers.(0).label_first in
  let read (c : Map_manifest.chunk) =
    let s =
      Container.sub_source src ~pos:(int_of_float c.offset) ~len:c.length
    in
    if v3 then Map_chunk_v3.to_chunk (Map_chunk_v3.read s) else Map_chunk.read s
  in
  let chunks = Array.map read (Array.sub m.chunks 0 n_geo) in
  (* Format v3: points and origins on the grid of the tier's quantum, the box the
     bounds of the points, the manifest's counts the chunk's, and no triangle of zero
     area (on the grid integers). *)
  if v3 then begin
    let off_grid = ref 0
    and boxes = ref 0
    and counts = ref 0
    and zero = ref 0
    and n_points = ref 0 in
    Array.iteri
      (fun i (c : Map_chunk.t) ->
        let q = Chunk_build.v3_quantum c.tier in
        let on_grid v = Float.abs (v -. Float.round v) < 1e-6 in
        if not (on_grid (c.origin_x /. q) && on_grid (c.origin_y /. q)) then
          incr off_grid;
        let gx = Array.make (Map_chunk.points c) 0
        and gy = Array.make (Map_chunk.points c) 0 in
        let x0 = ref max_int
        and y0 = ref max_int
        and x1 = ref min_int
        and y1 = ref min_int in
        for p = 0 to Map_chunk.points c - 1 do
          let x = c.points.{2 * p} and y = c.points.{(2 * p) + 1} in
          if not (Map_pack.is_break x) then begin
            incr n_points;
            (* The f32 point is (integer * q) rounded to f32 (2^-24 relative): within that of
               a multiple of q (a point off the grid would be up to half a quantum off). *)
            let near v =
              Float.abs ((v /. q) -. Float.round (v /. q))
              <= (Float.abs v *. 1.2e-7 /. q) +. 1e-9
            in
            if not (near x && near y) then incr off_grid;
            gx.(p) <- Float.to_int (Float.round ((c.origin_x +. x) /. q));
            gy.(p) <- Float.to_int (Float.round ((c.origin_y +. y) /. q));
            x0 := min !x0 gx.(p);
            x1 := max !x1 gx.(p);
            y0 := min !y0 gy.(p);
            y1 := max !y1 gy.(p)
          end
        done;
        let b = c.box in
        if
          b.min_x <> float !x0 *. q
          || b.min_y <> float !y0 *. q
          || b.max_x <> float !x1 *. q
          || b.max_y <> float !y1 *. q
        then incr boxes;
        let e = m.chunks.(i) in
        if
          e.points <> Map_chunk.points c
          || e.features <> Bigarray.Array1.dim c.feat_point
        then incr counts;
        let ind = Tri_codec.decode c in
        for t = 0 to Map_chunk.triangle_count c - 1 do
          let v j = Map_chunk.index_get ind ((3 * t) + j) in
          let ax = gx.(v 0) and ay = gy.(v 0) in
          if
            ((gx.(v 1) - ax) * (gy.(v 2) - ay))
            - ((gx.(v 2) - ax) * (gy.(v 1) - ay))
            = 0
          then incr zero
        done)
      chunks;
    check
      (Printf.sprintf "%s: origins and points on the grid (%d points)" name
         !n_points)
      (!off_grid = 0) (string_of_int !off_grid);
    check
      (name ^ ": chunk boxes are the bounds of the grid points; manifest counts")
      (!boxes = 0 && !counts = 0)
      (Printf.sprintf "%d boxes, %d counts" !boxes !counts);
    check
      (name ^ ": no triangle of zero area")
      (!zero = 0) (string_of_int !zero)
  end;
  (* Format 3: the hash of the geometry prefix, the tail's apart; the prefix is the one
     the chunk's own tables give. *)
  let kind = if v3 then Map_manifest.Sha256_128 else Blake2b_128 in
  (* SHA-256/128 against coreutils' sha256sum on the bytes of real chunks: the first
     geometry chunk of each tier (its prefix and its tail) and the first label chunk. *)
  if v3 && Sys.command "sha256sum --version > /dev/null 2>&1" = 0 then begin
    let pieces =
      List.concat_map
        (fun (t : Map_manifest.tier) ->
          if t.chunk_count = 0 then []
          else
            let c = m.chunks.(t.chunk_first) in
            let o = int_of_float c.offset in
            [
              (o, c.prefix, c.hash);
              (o + c.prefix, c.length - c.prefix, c.tail_hash);
            ])
        (Array.to_list m.tiers)
      @
      let c = m.chunks.(m.label_tiers.(0).label_first) in
      [ (int_of_float c.offset, c.length, c.hash) ]
    in
    let tmp = Filename.concat dir "piece.bin" in
    let ok =
      List.for_all
        (fun (pos, len, hash) ->
          Out_channel.with_open_bin tmp (fun oc ->
              Out_channel.output_substring oc file pos len);
          let ic = Unix.open_process_in ("sha256sum " ^ Filename.quote tmp) in
          let line = In_channel.input_all ic in
          ignore (Unix.close_process_in ic);
          String.length line >= 32 && String.sub line 0 32 = Digest.to_hex hash)
        pieces
    in
    Sys.remove tmp;
    check
      (Printf.sprintf
         "%s: chunk hashes = the first 32 hex digits of sha256sum (%d pieces)"
         name (List.length pieces))
      ok ""
  end;
  check
    (Printf.sprintf
       "%s: hashes are %s of the chunks' prefixes and tails (geometry and \
        labels); manifest version %ld"
       name
       (Map_manifest.content_hash_name kind)
       (String.get_int32_le (read_file manifest) 8))
    (m.content_hash = kind && m'.content_hash = kind
    (* The style's dashes (some in widths), area patterns and extended label
       styles: version 14 in format 3, none in format 2. *)
    && Bool.equal (Map_manifest.has_dashes m') v3
    && Bool.equal (Map_manifest.has_dash_widths m') v3
    && Bool.equal (Map_manifest.has_patterns m') v3
    && Bool.equal (Map_manifest.has_label_ext m') v3
    && String.get_int32_le (read_file manifest) 8 = if v3 then 14l else 6l)
    "";
  check
    (name ^ ": the hashes are those of the chunks' prefixes and tails")
    (List.for_all
       (fun i ->
         let c = m.chunks.(i) in
         let o = int_of_float c.offset in
         Map_digest.substring kind file ~pos:o ~len:c.prefix = c.hash
         && Map_digest.substring kind file ~pos:(o + c.prefix)
              ~len:(c.length - c.prefix)
            = c.tail_hash
         && c.prefix = c.length
            = (m.chunk_format = 2 || Map_manifest.is_label_chunk m i)
         && (m.chunk_format = 2
            || Map_manifest.is_label_chunk m i
            || Map_format.Map_chunk_v3.geometry_length
                 (Container.source_of_string (String.sub file o c.length))
               = c.prefix))
       (List.init (Array.length m.chunks) Fun.id))
    "";
  (* Boxes contain the geometry. *)
  let outside = ref 0 in
  Array.iteri
    (fun i (c : Map_chunk.t) ->
      let b = m.chunks.(i).box in
      if c.box <> b then incr outside;
      for q = 0 to Map_chunk.points c - 1 do
        let x = c.points.{2 * q} and y = c.points.{(2 * q) + 1} in
        if not (Map_pack.is_break x) then
          (* Format v3's box is exact on the grid, the f32 points of to_chunk are not: each
             is off by up to half an f32 ulp of its value relative to the origin (2^-24
             relative; 1.6 mm in a tier-3 chunk 117 km tall). *)
          let ex = if v3 then 1e-3 +. (Float.abs x *. 6e-8) else 0.
          and ey = if v3 then 1e-3 +. (Float.abs y *. 6e-8) else 0. in
          let x = x +. c.origin_x and y = y +. c.origin_y in
          if
            x < b.min_x -. ex
            || x > b.max_x +. ex
            || y < b.min_y -. ey
            || y > b.max_y +. ey
          then incr outside
      done)
    chunks;
  check
    (name ^ ": chunk boxes contain their points")
    (!outside = 0) (string_of_int !outside);
  (* The triangles (M6c: coded, decoded here by Tri_codec): per group, the same
     triangles, each wound the same way, as a triangulation computed again from the
     tier table's rows (Build.triangles, independently of the chunk builder), mapped to
     the chunk's points by the layout of Chunk_build.point_layout; and per class of the
     last tier, triangle area equal to ring area on the stored float32 points. *)
  let differ = ref 0
  and decode_errors = ref 0
  and with_triangles = ref 0
  and total_triangles = ref 0 in
  let fallback_rows = ref 0 in
  let n = Style.count in
  let tri = Array.make n 0.
  and tri_abs = Array.make n 0.
  and rings = Array.make n 0. in
  let last = Array.length m.tiers - 1 in
  let canonical a b d =
    if a <= b && a <= d then (a, b, d)
    else if b <= d then (b, d, a)
    else (d, a, b)
  in
  let check_chunk (c : Map_chunk.t) rows =
    (* The chunk's features: its rows, stably sorted by draw group, as Chunk_build.encode. *)
    let rows =
      List.stable_sort
        (fun (c1, b1, _, _, _, _, _, _) (c2, b2, _, _, _, _, _, _) ->
          compare (c1, b1) (c2, b2))
        rows
    in
    let expected = Hashtbl.create 16 in
    let cursor = ref 0 in
    List.iter
      (fun (cls, bucket, closed, lons, lats, parts, polygons, fallback) ->
        let stroke = Style.has_stroke cls in
        let nv = List.length lons in
        let at = Array.make nv 0 in
        let parts_a = Array.of_list parts in
        for k = 0 to Array.length parts_a - 2 do
          for v = parts_a.(k) to parts_a.(k + 1) - 1 do
            at.(v) <- !cursor;
            incr cursor
          done;
          if closed && c.tier = last && Style.has_fill cls then
            rings.(cls) <-
              rings.(cls)
              +. ring_area c.points
                   at.(parts_a.(k))
                   (parts_a.(k + 1) - parts_a.(k));
          if closed then (if stroke then cursor := !cursor + 2) else incr cursor
        done;
        if closed && Style.has_fill cls then begin
          (* Format v3: the fallback's triangles of the tier table when there are (rows
             with a polygon that snapping made invalid, zero-area ones dropped already). *)
          if fallback <> [] then begin
            incr fallback_rows;
            if not v3 then incr differ
          end;
          let t =
            Array.of_list
              (if fallback <> [] then fallback
               else Build.triangles lons lats parts polygons)
          in
          (* Format v3 drops the triangles of zero area (on the grid integers). *)
          let t =
            if not v3 then t
            else begin
              let xs = Array.of_list lons and ys = Array.of_list lats in
              let keep = ref [] in
              for j = (Array.length t / 3) - 1 downto 0 do
                let a = t.(3 * j)
                and b = t.((3 * j) + 1)
                and d = t.((3 * j) + 2) in
                if
                  ((xs.(b) - xs.(a)) * (ys.(d) - ys.(a)))
                  - ((xs.(d) - xs.(a)) * (ys.(b) - ys.(a)))
                  <> 0
                then keep := a :: b :: d :: !keep
              done;
              Array.of_list !keep
            end
          in
          let l =
            Option.value ~default:[] (Hashtbl.find_opt expected (cls, bucket))
          in
          let l = ref l in
          for j = 0 to (Array.length t / 3) - 1 do
            l :=
              canonical at.(t.(3 * j)) at.(t.((3 * j) + 1)) at.(t.((3 * j) + 2))
              :: !l
          done;
          Hashtbl.replace expected (cls, bucket) !l
        end)
      rows;
    if !cursor <> Map_chunk.points c then incr differ;
    match Tri_codec.decode c with
    | ind ->
        if Map_chunk.triangle_count c > 0 then incr with_triangles;
        Array.iter
          (fun (g : Map_chunk.group) ->
            let got =
              List.init (g.index_count / 3) (fun t ->
                  let v j =
                    Map_chunk.index_get ind (g.index_first + (3 * t) + j)
                  in
                  total_triangles := !total_triangles + 1;
                  if c.tier = last then begin
                    let a = tri_area c.points (v 0) (v 1) (v 2) in
                    tri.(g.cls) <- tri.(g.cls) +. a;
                    tri_abs.(g.cls) <- tri_abs.(g.cls) +. Float.abs a
                  end;
                  canonical (v 0) (v 1) (v 2))
            in
            let want =
              Option.value ~default:[]
                (Hashtbl.find_opt expected (g.cls, g.bucket))
            in
            if List.sort compare got <> List.sort compare want then incr differ)
          c.groups
    | exception Container.Format_error e ->
        incr decode_errors;
        Printf.printf "     decode: %s\n" e
  in
  (* The order and the cuts: the rows sorted by their key, Tiers.box_key of their box (a
     Hilbert curve in Mercator); no row of a chunk but its first is a jump from the rows
     before it (Chunk_build.jump, on the rows' coordinates in the chunk), and the chunks
     cut at a jump short of the target size are counted. *)
  let unsorted = ref 0
  and bad_key = ref 0
  and inner_jumps = ref 0
  and jump_cuts = ref 0 in
  Array.iteri
    (fun k (tr : Map_manifest.tier) ->
      let table =
        Db.table db (Printf.sprintf "render/tier%d" k) ~def:Tiers.Feature.def
      in
      let next = ref tr.chunk_first
      and pending = ref []
      and n_pending = ref 0 in
      let margin =
        Chunk_build.jump_margin ~format_v3:v3 ~index:k Tiers.defaults.(k)
      in
      let last_key = ref min_int and box = ref None in
      let roofs = Hashtbl.create 16 in
      Q.scan table
      |> Q.iter_rows (fun r ->
          let open Tiers.Feature in
          let key = Row.get r hilbert in
          if key < !last_key then incr unsorted;
          last_key := key;
          if
            key
            <> Tiers.box_key (Row.get r min_lon) (Row.get r min_lat)
                 (Row.get r max_lon) (Row.get r max_lat)
          then begin
            (* The pieces of a roof are all at its place (Building_parts.place). *)
            let id = (Row.get r osm_type, Row.get r osm_id) in
            if
              not
                (List.mem
                   (Style.name (Row.get r cls))
                   Building_height.part_classes)
            then incr bad_key
            else
              match Hashtbl.find_opt roofs id with
              | None -> Hashtbl.add roofs id key
              | Some k -> if k <> key then incr bad_key
          end;
          let xs =
            List.map
              (fun x -> if v3 then float x else Map_pack.x_of_lon m.frame x)
              (Row.get r lons)
          and ys =
            List.map
              (fun y -> if v3 then float y else Map_pack.y_of_lat m.frame y)
              (Row.get r lats)
          in
          let rb =
            ( List.fold_left Float.min infinity xs,
              List.fold_left Float.min infinity ys,
              List.fold_left Float.max neg_infinity xs,
              List.fold_left Float.max neg_infinity ys )
          in
          (match !box with
          | Some b when Chunk_build.jump ~margin b rb ->
              if !n_pending > 0 then incr inner_jumps else incr jump_cuts
          | _ -> ());
          let union (x0, y0, x1, y1) (a0, b0, a1, b1) =
            (Float.min x0 a0, Float.min y0 b0, Float.max x1 a1, Float.max y1 b1)
          in
          box :=
            Some
              (match !box with
              | Some b when !n_pending > 0 -> union b rb
              | _ -> rb);
          pending :=
            ( Row.get r cls,
              Row.get r bucket,
              Row.get r closed,
              Row.get r lons,
              Row.get r lats,
              Row.get r parts,
              Row.get r polygons,
              Row.get r fallback )
            :: !pending;
          incr n_pending;
          if !n_pending = m.chunks.(!next).features then begin
            check_chunk chunks.(!next) (List.rev !pending);
            pending := [];
            n_pending := 0;
            incr next
          end);
      if !n_pending <> 0 || !next <> tr.chunk_first + tr.chunk_count then
        incr differ)
    m.tiers;
  check
    (Printf.sprintf
       "%s: tier rows sorted by their key in Mercator; no jump inside a chunk \
        (%d chunks end before one)"
       name !jump_cuts)
    (!unsorted = 0 && !bad_key = 0 && !inner_jumps = 0)
    (Printf.sprintf
       "%d rows out of order, %d keys not box_key, %d jumps inside chunks"
       !unsorted !bad_key !inner_jumps);
  check
    (Printf.sprintf
       "%s: decoded triangles = triangulation of the tier rows (or their \
        fallback triangles, %d rows), per group (%d chunks with triangles, %d \
        triangles)"
       name !fallback_rows !with_triangles !total_triangles)
    (!differ = 0 && !decode_errors = 0 && !with_triangles > 0)
    (Printf.sprintf "%d groups or chunks differ, %d chunks not decoded" !differ
       !decode_errors);
  let total_r = Array.fold_left ( +. ) 0. rings
  and total_t = Array.fold_left ( +. ) 0. tri in
  let total_abs = Array.fold_left ( +. ) 0. tri_abs in
  for c = 0 to n - 1 do
    if rings.(c) > 0. then
      Printf.printf
        "     %-16s rings %14.1f  triangles %+.1e  |triangles| %+.1e \
         (relative, Mercator m2)\n"
        (Style.name c) rings.(c)
        ((tri.(c) -. rings.(c)) /. rings.(c))
        ((tri_abs.(c) -. rings.(c)) /. rings.(c))
  done;
  (* Polygons the triangulation covers only partly (degenerate input, see test_render)
     lose a little area; overlapping triangles would add some. *)
  check
    (name ^ ": last tier: triangle area = ring area (rel. 1e-3)")
    (Float.abs (total_t -. total_r) <= 1e-3 *. total_r
    && total_abs -. total_r <= 1e-3 *. total_r)
    (Printf.sprintf "rings %.1f triangles %.1f |triangles| %.1f" total_r total_t
       total_abs);
  Array.iteri
    (fun k (s : Chunk_build.tier_stats) ->
      let explicit =
        List.fold_left (fun a (_, n) -> a + n) 0 s.explicit_features
      in
      Printf.printf
        "     tier %d: %d features with triangles, %d explicit%s; coded %d bytes\n"
        k
        (s.coded_features + explicit)
        explicit
        (String.concat ""
           (List.filter_map
              (fun (f, n) ->
                if n > 0 then
                  Some (Printf.sprintf ", %s %d" (Tri_codec.failure_name f) n)
                else None)
              s.explicit_features))
        s.coded_bytes;
      check
        (Printf.sprintf "%s: tier %d: no round-trip failure of the codec" name k)
        (List.assoc Tri_codec.Round_trip s.explicit_features = 0)
        "")
    stats.tiers;
  (* Every row of each tier table is in exactly one chunk of that tier: same multiset of
     (type, id, piece flag, points). *)
  Array.iteri
    (fun k (tr : Map_manifest.tier) ->
      let table =
        Db.table db (Printf.sprintf "render/tier%d" k) ~def:Tiers.Feature.def
      in
      let key t id piece pts = Printf.sprintf "%s %d %b %d" t id piece pts in
      let expected = Hashtbl.create 1024 in
      Q.scan table
      |> Q.iter_rows (fun r ->
          let open Tiers.Feature in
          let cls = Row.get r cls and closed = Row.get r closed in
          let pts =
            Chunk_build.point_layout ~cls ~closed
              (Array.of_list (Row.get r parts))
          in
          let k =
            key (Row.get r osm_type) (Row.get r osm_id)
              (Row.get r piece > 0)
              pts
          in
          Hashtbl.replace expected k
            (1 + Option.value ~default:0 (Hashtbl.find_opt expected k)));
      let found = Hashtbl.create 1024 and wrong_tier = ref 0 in
      let too_many_points = ref 0 in
      for i = tr.chunk_first to tr.chunk_first + tr.chunk_count - 1 do
        let c = chunks.(i) in
        if c.tier <> k then incr wrong_tier;
        let features, points =
          Array.fold_left
            (fun (nf, np) (g : Map_chunk.group) ->
              (nf + g.feature_count, np + g.point_count))
            (0, 0) c.groups
        in
        if features > 1 && points > Map_chunk.max_u16_points then
          incr too_many_points;
        Array.iter
          (fun (g : Map_chunk.group) ->
            for f = g.feature_first to g.feature_first + g.feature_count - 1 do
              let a = Int32.to_int c.feat_point.{f} in
              let e =
                if f + 1 < g.feature_first + g.feature_count then
                  Int32.to_int c.feat_point.{f + 1}
                else g.point_first + g.point_count
              in
              let info = c.feat_info.{f} in
              let t =
                match Map_chunk.info_osm_type info with
                | Way -> "way"
                | Relation -> "relation"
                | Node -> "node"
                | Sea -> "sea"
              in
              let kk =
                key t
                  (int_of_float c.feat_id.{f})
                  (Map_chunk.info_piece info)
                  (e - a)
              in
              Hashtbl.replace found kk
                (1 + Option.value ~default:0 (Hashtbl.find_opt found kk))
            done)
          c.groups
      done;
      let same =
        Hashtbl.length expected = Hashtbl.length found
        && Hashtbl.fold
             (fun k n ok -> ok && Hashtbl.find_opt found k = Some n)
             expected true
      in
      check
        (Printf.sprintf "%s: tier %d: each of its %d rows in exactly one chunk"
           name k (Table.length table))
        (same && !wrong_tier = 0)
        (Printf.sprintf "%d distinct expected, %d found"
           (Hashtbl.length expected) (Hashtbl.length found));
      check
        (Printf.sprintf
           "%s: tier %d: no chunk of several rows over %d points (%d chunks)"
           name k Map_chunk.max_u16_points tr.chunk_count)
        (!too_many_points = 0)
        (Printf.sprintf "%d chunks" !too_many_points))
    m.tiers;
  if v3 then check_v3_rows name ~base db m;
  (* Tree search on the real manifest. *)
  let rnd = Random.State.make [| 5 |] in
  let f = m.frame in
  let ok = ref true and hits = ref 0 in
  for _ = 1 to 1000 do
    let w = Random.State.float rnd (f.max_x -. f.min_x)
    and h = Random.State.float rnd (f.max_y -. f.min_y) in
    let x = f.min_x +. Random.State.float rnd (f.max_x -. f.min_x) -. (w /. 2.)
    and y =
      f.min_y +. Random.State.float rnd (f.max_y -. f.min_y) -. (h /. 2.)
    in
    let q =
      {
        Map_chunk.min_x = x;
        min_y = y;
        max_x = x +. (w /. 8.);
        max_y = y +. (h /. 8.);
      }
    in
    Array.iteri
      (fun tier _ ->
        let a = Map_manifest.search m ~tier q in
        hits := !hits + List.length a;
        if a <> Map_manifest.brute_force m ~tier q then ok := false)
      m.tiers
  done;
  check
    (Printf.sprintf "%s: tree search = brute force (1000 boxes, %d hits)" name
       !hits)
    !ok "";
  check_labels name m src;
  check_label_source name db m src;
  (m, stats, file, read_file manifest)

(* The lines joined end to end (render/lines, render/line_chains, written by
   Chunk_build.build), against the classified lines they come from:
   - every line is in exactly one row, and a row's vertices are its members' (reversed
     as said), the shared vertices once: so the multiset of segments (per class and
     bucket, undirected) is unchanged;
   - every junction of a chain (and the closing one of a cycle) is a node that ends both
     lines joined there: the exit end of one and the entry end of the next (other lines
     of the key may end there too, at a fork: they are paired otherwise or left alone);
     both complete, not closed, of the same class, bucket, layer, bridge and tunnel
     state; and each end is in at most one junction (each way in one row);
   - at every node, the ends of one key are paired as far as possible: floor(n / 2)
     junctions for n ends (pairing is greedy, without threshold). *)
let check_lines name db tables =
  let module L = Line_merge.Line in
  let module J = Line_merge.Joined in
  let module P = Line_merge.Place in
  let src = Hashtbl.create 4096 in
  Line_merge.classified tables
  |> Q.iter_rows (fun r ->
      Hashtbl.replace src (Row.get r L.osm_id)
        ( (Row.get r L.cls, Row.get r L.bucket, Row.get r L.state),
          Array.of_list (Row.get r L.lons),
          Array.of_list (Row.get r L.lats),
          Row.get r L.first_node,
          Row.get r L.last_node,
          Row.get r L.complete ));
  let places = Hashtbl.create 4096 in
  Q.scan (Db.table db "render/line_chains" ~def:P.def)
  |> Q.iter_rows (fun r ->
      Hashtbl.replace places (Row.get r P.way)
        (Row.get r P.seq, Row.get r P.reversed, Row.get r P.cycle));
  let segments = Hashtbl.create 4096 in
  let count k d =
    Hashtbl.replace segments k
      (d + Option.value ~default:0 (Hashtbl.find_opt segments k))
  in
  let add_segments (c, b) xs ys d =
    for i = 0 to Array.length xs - 2 do
      let p = (xs.(i), ys.(i)) and q = (xs.(i + 1), ys.(i + 1)) in
      count (c, b, min p q, max p q) d
    done
  in
  Hashtbl.iter
    (fun _ ((c, b, _), xs, ys, _, _, _) -> add_segments (c, b) xs ys 1)
    src;
  let seen = Hashtbl.create 4096
  and bad_rows = ref 0
  and bad_junctions = ref 0
  and junctions = ref 0 in
  let per_node = Hashtbl.create 4096 in
  Q.scan (Db.table db "render/lines" ~def:J.def)
  |> Q.iter_rows (fun r ->
      let ways = Row.get r J.ways in
      let xs = Array.of_list (Row.get r J.lons)
      and ys = Array.of_list (Row.get r J.lats) in
      add_segments (Row.get r J.cls, Row.get r J.bucket) xs ys (-1);
      List.iter
        (fun w ->
          Hashtbl.replace seen w
            (1 + Option.value ~default:0 (Hashtbl.find_opt seen w)))
        ways;
      let member w =
        let key, xs, ys, first, last, complete = Hashtbl.find src w in
        let seq, rev, cycle =
          Option.value ~default:(0, false, false) (Hashtbl.find_opt places w)
        in
        (key, xs, ys, first, last, complete, seq, rev, cycle)
      in
      let ms = List.map member ways in
      (* Vertices: the members' concatenated. *)
      let cx, cy =
        Line_merge.concat
          (List.map (fun (_, xs, ys, _, _, _, _, rev, _) -> (xs, ys, rev)) ms)
      in
      let k0, _, _, _, _, _, _, _, cycle = List.hd ms in
      let starts =
        List.fold_left
          (fun (acc, at) (_, mx, _, _, _, _, _, _, _) ->
            (at :: acc, at + Array.length mx - 1))
          ([], 0) ms
        |> fst |> List.rev
      in
      if
        cx <> xs || cy <> ys
        || Row.get r J.osm_id <> List.fold_left min max_int ways
        || Row.get r J.starts <> starts
        || List.mapi (fun i (_, _, _, _, _, _, seq, _, _) -> seq = i) ms
           |> List.mem false
        ||
        let c, b, _ = k0 in
        (c, b) <> (Row.get r J.cls, Row.get r J.bucket)
      then incr bad_rows;
      (* Junctions: consecutive members, and the last with the first in a cycle. *)
      let a = Array.of_list ms in
      let n = Array.length a in
      let junction (k1, _, _, f1, l1, c1, _, r1, _)
          (k2, _, _, f2, l2, c2, _, r2, _) =
        incr junctions;
        let exit = if r1 then f1 else l1 and entry = if r2 then l2 else f2 in
        if
          exit <> entry || k1 <> k2 || (not c1) || (not c2) || f1 = l1
          || f2 = l2
        then incr bad_junctions;
        let key = (k1, exit) in
        Hashtbl.replace per_node key
          (1 + Option.value ~default:0 (Hashtbl.find_opt per_node key))
      in
      for i = 0 to n - 2 do
        junction a.(i) a.(i + 1)
      done;
      if n > 1 && cycle then junction a.(n - 1) a.(0));
  let lost =
    Hashtbl.fold (fun _ d acc -> if d <> 0 then acc + 1 else acc) segments 0
  in
  let not_once =
    Hashtbl.fold
      (fun w _ acc ->
        if Hashtbl.find_opt seen w <> Some 1 then acc + 1 else acc)
      src 0
  in
  check
    (Printf.sprintf
       "%s: lines joined: every line in exactly one row, rows = members \
        concatenated (%d lines, %d rows)"
       name (Hashtbl.length src)
       ( Hashtbl.length seen |> fun _ ->
         Table.length (Db.table db "render/lines" ~def:J.def) ))
    (not_once = 0 && !bad_rows = 0 && Hashtbl.length seen = Hashtbl.length src)
    (Printf.sprintf "%d lines not exactly once, %d rows wrong" not_once
       !bad_rows);
  check
    (name ^ ": lines joined: segments unchanged (multiset per class and bucket)")
    (lost = 0)
    (Printf.sprintf "%d segments with a different count" lost);
  (* Ends per key and node, of the lines that may join. *)
  (* Per key and node: the first ends and the last ends. A one-way key pairs a last
     end with a first end only: min (firsts, lasts) junctions; others floor (n / 2). *)
  let ends = Hashtbl.create 4096 in
  Hashtbl.iter
    (fun _ (key, _, _, first, last, complete) ->
      if complete && first <> last then
        List.iter
          (fun (nd, is_last) ->
            let f, l =
              Option.value ~default:(0, 0) (Hashtbl.find_opt ends (key, nd))
            in
            Hashtbl.replace ends (key, nd)
              (if is_last then (f, l + 1) else (f + 1, l)))
          [ (first, false); (last, true) ])
    src;
  let possible ((_, b, _), _) (f, l) =
    if Map_manifest.oneway b then min f l else (f + l) / 2
  in
  let not_max =
    Hashtbl.fold
      (fun k fl acc ->
        if
          Option.value ~default:0 (Hashtbl.find_opt per_node k) <> possible k fl
        then acc + 1
        else acc)
      ends 0
  in
  (* One-way chains: no member reversed, so the line runs in the direction of travel. *)
  let reversed_oneway = ref 0 in
  Hashtbl.iter
    (fun w (_, rev, _) ->
      match Hashtbl.find_opt src w with
      | Some ((_, b, _), _, _, _, _, _) when Map_manifest.oneway b && rev ->
          incr reversed_oneway
      | _ -> ())
    places;
  check
    (name ^ ": lines joined: no one-way member reversed")
    (!reversed_oneway = 0)
    (Printf.sprintf "%d reversed" !reversed_oneway);
  let degree = Hashtbl.create 8 in
  Hashtbl.iter
    (fun _ (f, l) ->
      let e = min (f + l) 5 in
      Hashtbl.replace degree e
        (1 + Option.value ~default:0 (Hashtbl.find_opt degree e)))
    ends;
  check
    (Printf.sprintf
       "%s: lines joined: %d junctions, each at a node ending both lines \
        joined (exit, entry), same key"
       name !junctions)
    (!bad_junctions = 0)
    (Printf.sprintf "%d bad junctions" !bad_junctions);
  check
    (name
   ^ ": lines joined: n ends of a key at a node give floor(n / 2) junctions \
      (one-way: min (heads, tails))")
    (not_max = 0)
    (Printf.sprintf "%d nodes" not_max);
  Printf.printf "     ends of one key per node: %s\n"
    (String.concat ", "
       (List.map
          (fun k ->
            Printf.sprintf "%s: %d"
              (if k = 5 then "5+" else string_of_int k)
              (Option.value ~default:0 (Hashtbl.find_opt degree k)))
          [ 1; 2; 3; 4; 5 ]))

(* The runs of the last tier (joined lines cut at their ways' junctions, Tiers.chain_px),
   against render/lines and against the same tier built without joining (in [work]):
   - the open polylines of the tier (lines, and outlines cut as lines) have the same
     segments as without joining (multiset per class and bucket, undirected): runs and
     shattering only cut at vertices and on the same grid;
   - the open line rows of the tier are named by the runs of render/lines
     (Line_merge.runs at the tier's bound; bridges and lines with strokes beside them
     whole): each run by
     its smallest way,
     every way in exactly one run, and a run of several ways within the bound once its
     pieces are put together. *)
let check_runs name db tables ~work =
  let module J = Line_merge.Joined in
  let module T = Tiers.Feature in
  let last = Array.length Tiers.defaults - 1 in
  let tier = Tiers.defaults.(last) in
  let max_extent = Tiers.chain_m tier in
  let segments = Hashtbl.create 4096 in
  let add table d =
    Q.scan table
    |> Q.filter E.(not T.closed)
    |> Q.iter_rows (fun r ->
        let xs = Array.of_list (Row.get r T.lons)
        and ys = Array.of_list (Row.get r T.lats) in
        let parts = Array.of_list (Row.get r T.parts) in
        for k = 0 to Array.length parts - 2 do
          for i = parts.(k) to parts.(k + 1) - 2 do
            let p = (xs.(i), ys.(i)) and q = (xs.(i + 1), ys.(i + 1)) in
            let key = (Row.get r T.cls, Row.get r T.bucket, min p q, max p q) in
            Hashtbl.replace segments key
              (d + Option.value ~default:0 (Hashtbl.find_opt segments key))
          done
        done)
  in
  let joined = Db.table db (Printf.sprintf "render/tier%d" last) ~def:T.def in
  add joined 1;
  let other = Db.create (Filename.concat work "unjoined-db") in
  let unjoined, _ = Tiers.build other tables ~index:last tier in
  add unjoined (-1);
  let differ =
    Hashtbl.fold (fun _ d acc -> if d <> 0 then acc + 1 else acc) segments 0
  in
  check
    (Printf.sprintf
       "%s: last tier: open polylines' segments as without joining (%d \
        distinct)"
       name (Hashtbl.length segments))
    (differ = 0)
    (Printf.sprintf "%d segments with a different count" differ);
  (* The runs expected from render/lines. *)
  let expected = Hashtbl.create 4096
  and several = Hashtbl.create 4096
  and seen = Hashtbl.create 4096 in
  let bad = ref 0 and cut = ref 0 in
  let in_tier = Array.init Style.count (Tiers.in_tier tier) in
  (* But those of the low zooms only (long rivers, large roads in tunnels). *)
  Q.scan (Db.table db "render/lines" ~def:J.def)
  |> Q.filter
       (E.func1 "in_tier" Type.int Type.bool (fun c -> in_tier.(c)) J.cls)
  |> Q.iter_rows (fun r ->
      let ways = Array.of_list (Row.get r J.ways)
      and starts = Array.of_list (Row.get r J.starts) in
      let whole =
        Map_manifest.level (Row.get r J.bucket) > 0
        || Layering.beside (Row.get r J.cls)
      in
      let runs =
        if whole then [ (0, Array.length ways - 1) ]
        else
          Line_merge.runs ~max_extent
            (Array.of_list (Row.get r J.lons))
            (Array.of_list (Row.get r J.lats))
            starts
      in
      if List.length runs > 1 then incr cut;
      List.iter
        (fun (a, b) ->
          let members = Array.sub ways a (b - a + 1) in
          Array.iter
            (fun w ->
              Hashtbl.replace seen w
                (1 + Option.value ~default:0 (Hashtbl.find_opt seen w)))
            members;
          let id = Array.fold_left min max_int members in
          if Hashtbl.mem expected id then incr bad;
          Hashtbl.replace expected id ();
          if b > a && not whole then Hashtbl.replace several id ())
        runs);
  let not_once =
    Hashtbl.fold (fun _ n acc -> if n <> 1 then acc + 1 else acc) seen 0
  in
  let line_classes = Hashtbl.create 64 in
  Q.scan (Db.table db "render/lines" ~def:J.def)
  |> Q.iter_rows (fun r -> Hashtbl.replace line_classes (Row.get r J.cls) ());
  (* The open line rows of the tier, by name: their union box; and rows of a line class
     under another name (an extra cut, a bridge cut). *)
  let lines = Hashtbl.create 4096 and unexpected = ref 0 in
  Q.scan joined
  |> Q.filter E.(T.osm_type = string "way" && not T.closed)
  |> Q.iter_rows (fun r ->
      if
        Hashtbl.mem line_classes (Row.get r T.cls)
        && not (Hashtbl.mem expected (Row.get r T.osm_id))
      then incr unexpected;
      if Hashtbl.mem expected (Row.get r T.osm_id) then begin
        let id = Row.get r T.osm_id in
        let b =
          ( Row.get r T.min_lon,
            Row.get r T.min_lat,
            Row.get r T.max_lon,
            Row.get r T.max_lat )
        in
        let u =
          match Hashtbl.find_opt lines id with
          | None -> b
          | Some (a0, b0, a1, b1) ->
              let x0, y0, x1, y1 = b in
              (min a0 x0, min b0 y0, max a1 x1, max b1 y1)
        in
        Hashtbl.replace lines id u
      end);
  let missing =
    Hashtbl.fold
      (fun id () acc -> if Hashtbl.mem lines id then acc else acc + 1)
      expected 0
  in
  let too_big =
    Hashtbl.fold
      (fun id () acc ->
        match Hashtbl.find_opt lines id with
        | Some (x0, y0, x1, y1) ->
            let w = float (x1 - x0) *. Line_merge.unit_m
            and h =
              Mercator.y_of_lat (float y1 *. 1e-7)
              -. Mercator.y_of_lat (float y0 *. 1e-7)
            in
            if Float.max w h > max_extent *. (1. +. 1e-9) then acc + 1 else acc
        | None -> acc)
      several 0
  in
  check
    (Printf.sprintf
       "%s: last tier: %d runs (%d lines cut), each way in exactly one, each \
        run in the tier under its smallest way"
       name (Hashtbl.length expected) !cut)
    (!bad = 0 && not_once = 0 && missing = 0 && !unexpected = 0)
    (Printf.sprintf
       "%d duplicate names, %d ways not once, %d runs missing, %d rows of a \
        line class under another name"
       !bad not_once missing !unexpected);
  check
    (Printf.sprintf "%s: last tier: runs of several ways within %.0f m" name
       max_extent)
    (too_big = 0)
    (Printf.sprintf "%d runs larger" too_big)

let lines_digest db =
  let module J = Line_merge.Joined in
  let b = Buffer.create 1024 in
  Q.scan (Db.table db "render/lines" ~def:J.def)
  |> Q.iter_rows (fun r ->
      List.iter
        (fun v ->
          Buffer.add_string b (Value.to_string v);
          Buffer.add_char b ' ')
        (Row.values r));
  Digest.BLAKE128.string (Buffer.contents b)

(* Points shared by two features of a tier (whole, not shattered) in format 2's tier table
   (lon, lat), and the same features in format v3's (on the grid): the shared point's grid
   point is a vertex of both, unless the cleanup removed it from one (a spike tip, a
   ring collapsed). *)
let check_shared name ~v2 ~v3 (m : Map_manifest.t) =
  Array.iteri
    (fun k _ ->
      let g = { Tiers.frame = m.frame; quantum = Chunk_build.v3_quantum k } in
      let path = Printf.sprintf "render/tier%d" k in
      let owners = Hashtbl.create 65536 in
      let open Tiers.Feature in
      (* Compare the same runs on each side of snapping. At full detail
         the format 2 table joins across route boundaries, so its smallest
         way id can refer to a longer run than the same id in format 3. *)
      let unsnapped =
        if k = Array.length m.tiers - 1 then
          let lines = Db.table v2 "render/lines" ~def:Line_merge.Joined.def in
          fst
            (Tiers.query ~shared_routes:true ~lines (Build.tables_of_db v2)
               Tiers.defaults.(k))
        else Q.scan (Db.table v2 path ~def)
      in
      unsnapped
      |> Q.filter E.(piece = int 0)
      |> Q.iter_rows (fun r ->
          let f = (Row.get r osm_type, Row.get r osm_id) in
          List.iter2
            (fun x y ->
              match Hashtbl.find_opt owners (x, y) with
              | None -> Hashtbl.replace owners (x, y) [ f ]
              | Some l ->
                  if not (List.mem f l) then
                    Hashtbl.replace owners (x, y) (f :: l))
            (Row.get r lons) (Row.get r lats));
      let points = Hashtbl.create 65536 in
      Q.scan (Db.table v3 path ~def)
      |> Q.filter E.(piece = int 0)
      |> Q.iter_rows (fun r ->
          let f = (Row.get r osm_type, Row.get r osm_id) in
          List.iter2
            (fun x y -> Hashtbl.replace points (f, x, y) ())
            (Row.get r lons) (Row.get r lats);
          Hashtbl.replace points (f, min_int, min_int) ());
      let shared = ref 0 and kept = ref 0 in
      Hashtbl.iter
        (fun (x, y) fs ->
          if
            List.length fs >= 2
            && List.for_all
                 (fun f -> Hashtbl.mem points (f, min_int, min_int))
                 fs
          then begin
            incr shared;
            let gx = Tiers.grid_x g x and gy = Tiers.grid_y g y in
            if List.for_all (fun f -> Hashtbl.mem points (f, gx, gy)) fs then
              incr kept
          end)
        owners;
      check
        (Printf.sprintf
           "%s: tier %d: %d points shared by features before snapping, %d \
            still shared after"
           name k !shared !kept)
        (!shared - !kept <= max 2 (!shared / 1000))
        "")
    m.tiers

(* Points of interest (December 12, 2026): a format v3 map built with them (manifest
   version 9) has the same geometry and label chunks as without (the data file's prefix,
   the chunk records), and its label sets after them; read back, checked (empty texts
   only with an icon). And the exit criterion of the milestone, as the client places
   them: for views (laptop, 1280 by 800 CSS pixels, the loader's margin of 0.1) at zooms
   14.5 to 18, the candidates of the label chunks the loader asks for (the tier's own,
   and the label sets from their zoom), the labels of the first chain at every step up to
   zoom 19 exactly as without the second; no box of the second chain over a label's nor
   another's.

   House numbers below points of interest (December 15, 2026): with points of interest,
   the house numbers are in the second pass, in the label set of zoom 16.5, out of the
   last tier's own label chunks; the other label chunks are as without points of
   interest, and the last tier's own rows with the set's house numbers are the rows of
   the map without points of interest. In the order of the second pass every point of
   interest comes before every house number. Placement, at the views above and every
   step, from the chunks of the view: "before" (the house numbers in the first chain, as
   before this change) against "after" (in the second, after the points of interest):
   the first chain's other labels and the points of interest placed are compared (the
   house numbers' set taken at every view, whatever its zoom, so that both have the same
   candidates), no house number over a point of interest. *)
(* The label sets merged up to a stored size (December 16, 2026; manifest version 12):
   each set's chunks hold the rows of its table (render/poi_labels<k>) exactly once and
   in their order, fields, texts and points on the grid; a chunk merged from several
   pieces is within Chunk_build.merged_max of the set's stored size, and none ends below
   the window of Content_cuts where the next piece would have fitted but for a jump (the
   builder's account of its cuts, Chunk_build.label_cut, against the manifest's
   lengths); the chunks under the set in the manifest, found by
   a search on their boxes. Leftovers (chunks under half the size) are counted. *)
(* The rows of the chunks of label set [s] in order, with their points in frame
   coordinates as the client computes them (the chunk's origin plus the point,
   floats). *)
let set_rows_exact (m : Map_manifest.t) src s =
  let lt = m.label_tiers.(Array.length m.tiers + s) in
  let rows = ref [] in
  for i = lt.label_first to lt.label_first + lt.label_count - 1 do
    let c = m.chunks.(i) in
    let ch =
      Map_labels.read_any
        ?icons:(Map_manifest.icons_of_classes m)
        ~inflate:Osm_render.Deflate.inflate_raw
        (Container.sub_source src ~pos:(int_of_float c.offset) ~len:c.length)
    in
    Array.iter
      (fun (l : Map_labels.label) ->
        rows :=
          ( (l.cls, l.priority, l.min_zoom, l.max_zoom, l.text),
            (l.osm_type, l.id, l.piece),
            List.init l.point_count (fun k ->
                let p = l.point_first + k in
                ( ch.origin_x +. ch.points.{2 * p},
                  ch.origin_y +. ch.points.{(2 * p) + 1} )) )
          :: !rows)
      ch.labels
  done;
  List.rev !rows

let check_set_merge name db (m : Map_manifest.t) src (stats : Chunk_build.stats)
    =
  let module T = Osm_render.Labels.Tier in
  let nt = Array.length m.tiers in
  let zoom z = if z = infinity then z else Float.round (z *. 100.) /. 100. in
  Array.iteri
    (fun s (set : Map_manifest.label_set) ->
      let j = nt + s in
      let lt = m.label_tiers.(j) in
      let st = stats.label_tiers.(j) in
      let target = set.set_chunk_bytes in
      let most = Chunk_build.merged_max target
      and least = Content_cuts.low_of (Chunk_build.merge_target target) in
      let q = Chunk_build.v3_quantum set.set_tier in
      let chunk_rows = ref [] in
      for i = lt.label_first to lt.label_first + lt.label_count - 1 do
        let c = m.chunks.(i) in
        let ch =
          Map_labels.read_any
            ?icons:(Map_manifest.icons_of_classes m)
            ~inflate:Osm_render.Deflate.inflate_raw
            (Container.sub_source src ~pos:(int_of_float c.offset) ~len:c.length)
        in
        Array.iter
          (fun (l : Map_labels.label) ->
            chunk_rows :=
              ( (l.cls, l.priority, l.min_zoom, l.max_zoom, l.text),
                (l.osm_type, l.id, l.piece),
                List.init l.point_count (fun k ->
                    let p = l.point_first + k in
                    ( Float.round ((ch.origin_x +. ch.points.{2 * p}) /. q),
                      Float.round ((ch.origin_y +. ch.points.{(2 * p) + 1}) /. q)
                    )) )
              :: !chunk_rows)
          ch.labels
      done;
      let table_rows = ref [] in
      Q.scan (Db.table db (Printf.sprintf "render/poi_labels%d" s) ~def:T.def)
      |> Q.iter_rows (fun r ->
          table_rows :=
            ( ( Row.get r T.cls,
                Row.get r T.priority,
                zoom (Row.get r T.min_zoom),
                zoom (Row.get r T.max_zoom),
                Row.get r T.text ),
              ( Row.get r T.osm_type,
                float (Row.get r T.osm_id),
                Row.get r T.piece ),
              List.map2
                (fun lon lat ->
                  ( Float.round (Map_pack.x_of_lon m.frame lon /. q),
                    Float.round (Map_pack.y_of_lat m.frame lat /. q) ))
                (Row.get r T.lons) (Row.get r T.lats) )
            :: !table_rows);
      let n_rows = List.length !table_rows in
      check
        (Printf.sprintf
           "%s: label set %d: every row of its table in exactly one chunk, in \
            order (%d rows, %d chunks)"
           name s n_rows lt.label_count)
        ((* A small country may have no landmark. *)
         (n_rows > 0 || set.set_tier < Array.length m.tiers - 1)
        && !chunk_rows = !table_rows)
        (Printf.sprintf "%d rows in the chunks" (List.length !chunk_rows));
      let cuts = st.label_cuts in
      let len i = m.chunks.(lt.label_first + i).length in
      let over = ref 0
      and single_over = ref 0
      and not_maximal = ref 0
      and longer_than_sum = ref 0
      and leftovers = ref 0
      and leftover_end = ref 0
      and leftover_jump = ref 0 in
      Array.iteri
        (fun i (c : Chunk_build.label_cut) ->
          if c.pieces > 1 && len i > most then incr over;
          if c.pieces = 1 && len i > most then incr single_over;
          if c.pieces > 1 && len i > c.piece_bytes then incr longer_than_sum;
          if
            (not c.barrier) && (not c.fallback) && c.next_piece_bytes > 0
            && c.piece_bytes < least
            && c.piece_bytes + c.next_piece_bytes <= most
          then incr not_maximal;
          if 2 * len i < target then begin
            incr leftovers;
            if c.next_piece_bytes = 0 then incr leftover_end;
            if c.barrier then incr leftover_jump
          end)
        cuts;
      check
        (Printf.sprintf
           "%s: label set %d merged to about %d bytes stored: %d pieces in %d \
            chunks (%d merges stopped at a jump, %d written alone), none \
            merged over %d (%d single pieces over it), none under %d but at a \
            jump or the end; %d under half the size (%d at the end, %d before \
            a jump); merged longer than the sum of its pieces: %d"
           name s target st.label_pieces lt.label_count st.label_merge_jumps
           st.label_fallbacks most !single_over least !leftovers !leftover_end
           !leftover_jump !longer_than_sum)
        (target > 0 && st.label_target = target
        && Array.length cuts = lt.label_count
        && Array.fold_left
             (fun a (c : Chunk_build.label_cut) -> a + c.pieces)
             0 cuts
           = st.label_pieces
        && !over = 0 && !not_maximal = 0
        && st.label_pieces >= lt.label_count)
        (Printf.sprintf "%d over, %d not maximal" !over !not_maximal);
      check
        (Printf.sprintf
           "%s: label set %d: the pieces are merged, few merges stopped at a \
            jump"
           name s)
        (4 * st.label_merge_jumps <= max 8 st.label_pieces)
        (Printf.sprintf "%d of %d pieces" st.label_merge_jumps st.label_pieces);
      let misplaced = ref 0 in
      for i = lt.label_first to lt.label_first + lt.label_count - 1 do
        if
          Map_manifest.label_tier_of_chunk m i <> j
          || Map_manifest.tier_of_chunk m i <> set.set_tier
          || not
               (List.mem i
                  (Map_manifest.search_labels m ~tier:j m.chunks.(i).box))
        then incr misplaced
      done;
      check
        (Printf.sprintf
           "%s: label set %d: its chunks under it in the manifest, each found \
            by a search on its box"
           name s)
        (!misplaced = 0)
        (Printf.sprintf "%d not" !misplaced))
    m.extras.sets

(* The administrative areas are looked for in the classes of the polygons when they are
   known, else in their tags. *)
let check_admin name (tables : Build.tables) ~(m : Map_manifest.t) =
  let found () =
    ( Osm_render.Regions.extract ~frame:m.frame tables,
      Osm_render.Places.extract tables )
  in
  Build.clear_polygon_classes ();
  let regions, places = found () in
  ignore (Build.extent tables);
  let known = Option.is_some (Build.cached_polygon_classes tables.polygons) in
  let regions', places' = found () in
  Build.clear_polygon_classes ();
  let level n l =
    List.length (List.filter (fun r -> r.Osm_render.Regions.level = n) l)
  in
  check
    (Printf.sprintf
       "%s: the regions and the areas of the places, the same from the classes \
        as from the tags (%d regions, %d places)"
       name (List.length regions) (List.length places))
    (known && regions = regions' && places = places')
    (Printf.sprintf "known %b, %d regions of level 6 instead of %d" known
       (level 6 regions') (level 6 regions))

let check_pois name db ~tables ~work ~(m3 : Map_manifest.t) ~data3 ~manifest3 =
  let dir = Filename.concat work "out-pois" in
  if not (Sys.file_exists dir) then Sys.mkdir dir 0o755;
  let manifest = Filename.concat dir (name ^ ".map")
  and data = Filename.concat dir (name ^ ".chunks") in
  let c0 = Sys.time () in
  let options =
    { Chunk_build.default_options with format_v3 = true; pois = true }
  in
  let m, stats = Chunk_build.build ~options db tables ~manifest ~data in
  let ps = Option.get stats.poi_sources in
  Printf.printf
    "     with points of interest: built in %.1f s CPU, %d chunks, %.2f MB; %d \
     points of interest\n"
    (Sys.time () -. c0)
    (Array.length m.chunks)
    (m.data_length /. 1048576.)
    ps.rows;
  let file = read_file data in
  let last = Array.length m.tiers - 1 in
  (* The map without points of interest up to the last tier's label chunks. *)
  let n0 = m3.label_tiers.(last).label_first in
  let prefix =
    if n0 < Array.length m3.chunks then int_of_float m3.chunks.(n0).offset
    else String.length data3
  in
  check
    (name
   ^ ": with points of interest, the data file and the chunk records of the \
      map without them first, but the last tier's label chunks")
    (String.length file >= prefix
    && String.sub file 0 prefix = String.sub data3 0 prefix
    && Array.sub m.chunks 0 n0 = Array.sub m3.chunks 0 n0
    && Array.sub m.label_tiers 0 last = Array.sub m3.label_tiers 0 last
    && m.label_tiers.(last).label_first = n0)
    "";
  let src = Container.source_of_string file in
  let m' =
    Map_manifest.read (Container.source_of_string (read_file manifest))
  in
  if m'.paging.index <> "" then
    Map_manifest.load_index ~digest:Map_digest.digest m'
      (Container.source_of_string
         (read_file (Filename.concat dir m'.paging.index)));
  check
    (name
   ^ ": with points of interest, manifest version 14 (label sets merged, area \
      patterns, extended label styles) read back")
    (Map_manifest.complete m' && m'.chunks = m.chunks && m'.extras = m.extras
    && Map_manifest.has_extras m'.extras
    && Map_manifest.has_merged_sets m'.extras
    && Array.for_all
         (fun (s : Map_manifest.label_set) ->
           s.set_chunk_bytes = options.poi_label_bytes)
         m'.extras.sets
    && Map_manifest.has_patterns m'
    && Map_manifest.has_label_ext m'
    && String.get_int32_le (read_file manifest) 8 = 14l)
    "";
  check_set_merge name db m' src stats;
  (* A small size (1 kB stored): more chunks, merged from smaller pieces; the data file
     up to the label sets and the records before them unchanged. *)
  (let dir1 = Filename.concat work "out-pois-1k" in
   if not (Sys.file_exists dir1) then Sys.mkdir dir1 0o755;
   let manifest1 = Filename.concat dir1 (name ^ ".map")
   and data1 = Filename.concat dir1 (name ^ ".chunks") in
   let m1, stats1 =
     Chunk_build.build
       ~options:{ options with poi_label_bytes = 1024 }
       db tables ~manifest:manifest1 ~data:data1
   in
   let file1 = read_file data1 in
   let n1 = m1.label_tiers.(Array.length m1.tiers).label_first in
   let p1 = int_of_float m1.chunks.(n1).offset in
   check
     (name
    ^ ": label sets of 1 kB: the data file and the records before them as with \
       8 kB")
     (n1 = m.label_tiers.(Array.length m.tiers).label_first
     && p1 = int_of_float m.chunks.(n1).offset
     && String.sub file1 0 p1 = String.sub file 0 p1
     && Array.sub m1.chunks 0 n1 = Array.sub m.chunks 0 n1)
     "";
   let r1 =
     Map_manifest.read (Container.source_of_string (read_file manifest1))
   in
   if r1.paging.index <> "" then
     Map_manifest.load_index ~digest:Map_digest.digest r1
       (Container.source_of_string
          (read_file (Filename.concat dir1 r1.paging.index)));
   let src1 = Container.source_of_string file1 in
   check_set_merge (name ^ " (1 kB)") db r1 src1 stats1;
   (* Merged otherwise, the same candidates: the same rows in the same order; their
      points in frame coordinates (the chunk's origin plus the point, as the client
      adds them) depend on the chunk's origin below the grid's step: counted, and
      within that step. *)
   Array.iteri
     (fun s (set : Map_manifest.label_set) ->
       let q = Chunk_build.v3_quantum set.set_tier in
       let a = set_rows_exact m' src s and b = set_rows_exact r1 src1 s in
       let points = ref 0 and differ = ref 0 and worst = ref 0. in
       let rows_same = ref (List.length a = List.length b) in
       if !rows_same then
         List.iter2
           (fun (f, i, pa) (g, j, pb) ->
             if f <> g || i <> j || List.length pa <> List.length pb then
               rows_same := false
             else
               List.iter2
                 (fun (x, y) (x', y') ->
                   incr points;
                   let d =
                     Float.max (Float.abs (x -. x')) (Float.abs (y -. y'))
                   in
                   if d > 0. then incr differ;
                   worst := Float.max !worst d)
                 pa pb)
           a b;
       check
         (Printf.sprintf
            "%s: label set %d of 8 kB and of 1 kB: the same rows in the same \
             order (%d rows), their points within the grid step (%g m) in \
             frame coordinates (%d points, %d not the same float, at most %.2g \
             m apart)"
            name s (List.length a) q !points !differ !worst)
         (!rows_same && !worst <= q)
         "")
     m'.extras.sets);
  check_labels (name ^ " (points of interest)") m' src;
  ignore manifest3;
  (* The label chunks, read once. *)
  let read i =
    let c = m.chunks.(i) in
    Map_labels.read_any
      ?icons:(Map_manifest.icons_of_classes m)
      ~inflate:Osm_render.Deflate.inflate_raw
      (Container.sub_source src ~pos:(int_of_float c.offset) ~len:c.length)
  in
  let chunks = Hashtbl.create 256 in
  let get i =
    match Hashtbl.find_opt chunks i with
    | Some l -> l
    | None ->
        let l = read i in
        Hashtbl.replace chunks i l;
        l
  in
  (* The last tier's own rows and the house numbers of the label sets: the rows of the
     last tier of the map without points of interest (as multisets). *)
  let rows_of (mm : Map_manifest.t) src keep is =
    List.concat_map
      (fun i ->
        let c = mm.chunks.(i) in
        let l : Map_labels.t =
          Map_labels.read_any
            ?icons:(Map_manifest.icons_of_classes mm)
            ~inflate:Osm_render.Deflate.inflate_raw
            (Container.sub_source src ~pos:(int_of_float c.offset) ~len:c.length)
        in
        List.filter_map
          (fun (b : Map_labels.label) ->
            if keep b.cls then
              Some
                ( (b.cls, b.priority, b.min_zoom, b.max_zoom, b.text),
                  (b.osm_type, b.id, b.piece),
                  (* Decimetres: the points are on the tier's grid (0.1 m), stored as
                     float32 offsets from their chunk's origin (to about 1e-3 m). *)
                  List.init b.point_count (fun q ->
                      let dm v = Float.round (v *. 10.) in
                      ( dm (l.origin_x +. l.points.{2 * (b.point_first + q)}),
                        dm
                          (l.origin_y
                          +. l.points.{(2 * (b.point_first + q)) + 1}) )) )
            else None)
          (Array.to_list l.labels))
      is
  in
  let range (lt : Map_manifest.label_tier) =
    List.init lt.label_count (fun q -> lt.label_first + q)
  in
  let all_sets =
    List.init (Array.length m.extras.sets) (fun s -> last + 1 + s)
  in
  let sets, early =
    List.partition (fun j -> Map_manifest.label_tier_tier m j = last) all_sets
  in
  let hn_tier =
    List.find
      (fun j ->
        Map_manifest.label_tier_min_zoom m j
        = Poi_style.set_load_zoom
            (Poi_style.set_of_zoom
               Label_style.classes.(housenumber_cls).min_zoom))
      sets
  in
  let is_hn c = c = housenumber_cls in
  (* The landmarks: in the set of each earlier tier, those of the last tier's sets that
     show at its zooms, with the same zooms; none before the zoom of its group is
     another point of interest. *)
  let pois_of js =
    List.concat_map
      (fun j ->
        List.map
          (fun (row, id, _) -> (row, id))
          (rows_of m src (fun c -> not (is_hn c)) (range m.label_tiers.(j))))
      js
  in
  let shown = pois_of sets in
  let is_landmark ((c, _, _, _, _), _) =
    Poi_style.is_landmark (c - Label_style.count)
  in
  let landmarks = List.filter is_landmark shown in
  check
    (Printf.sprintf
       "%s: the landmarks (%d) again in the label sets of the earlier tiers \
        whose zooms they show at (%s)"
       name (List.length landmarks)
       (String.concat ", "
          (List.map
             (fun j ->
               Printf.sprintf "tier %d: %d"
                 (Map_manifest.label_tier_tier m j)
                 (List.length (pois_of [ j ])))
             early)))
    (List.map (Map_manifest.label_tier_tier m) early = [ 2; 3 ]
    && List.for_all
         (fun j ->
           let k = Map_manifest.label_tier_tier m j in
           let tr = m.tiers.(k) in
           (* In the one before the last, also what a theme shows before zoom 14. *)
           let expected (((c, _, z, _, _), _) as r) =
             (is_landmark r && z < tr.max_zoom +. Osm_render.Labels.margin)
             || k = last - 1
                && List.exists
                     (fun theme ->
                       Map_format.Map_theme.label_zoom theme
                         m.label_classes.(c).name z
                       < 14.)
                     Map_format.Map_theme.all
           in
           List.sort compare (pois_of [ j ])
           = List.sort compare (List.filter expected shown))
         early
    && List.for_all
         (fun (((c, _, z, _, _), _) as r) ->
           is_landmark r
           || z
              = Poi_style.group_zoom
                  Poi_style.categories.(c - Label_style.count).group)
         shown)
    "rows differ";
  let before_rows =
    rows_of m3
      (Container.source_of_string data3)
      (fun _ -> true)
      (range m3.label_tiers.(last))
  and own_rows = rows_of m src (fun _ -> true) (range m.label_tiers.(last))
  and set_hn =
    List.map (fun j -> rows_of m src is_hn (range m.label_tiers.(j))) sets
  in
  let hn_rows = List.concat set_hn in
  check
    (Printf.sprintf
       "%s: house numbers in the label set of zoom 16.5 only (%d), the last \
        tier's own rows with them the rows without points of interest (%d)"
       name (List.length hn_rows) (List.length before_rows))
    (List.for_all (fun ((c, _, _, _, _), _, _) -> not (is_hn c)) own_rows
    && List.for_all2 (fun j l -> j = hn_tier || l = []) sets set_hn
    && List.sort compare (own_rows @ hn_rows) = List.sort compare before_rows
    && (hn_rows <> []
       || not (List.exists (fun ((c, _, _, _, _), _, _) -> is_hn c) before_rows)
       ))
    "rows differ";
  (* The priority of the house numbers is below that of every point of interest. *)
  check
    (name ^ ": house numbers below every point of interest in priority")
    (let hn_p = Label_style.classes.(housenumber_cls).base in
     Array.for_all Fun.id
       (Array.init Poi_style.count (fun cat ->
            hn_p
            < Poi_style.priority ~cat ~group:Poi_style.categories.(cat).group
                ~named:false ~ground_m2:0.))
     && List.for_all (fun ((_, p, _, _, _), _, _) -> p = hn_p) hn_rows)
    "";
  let cands_of keep is =
    let out = ref [] in
    List.iter
      (fun i ->
        let l : Map_labels.t = get i in
        Array.iter
          (fun (b : Map_labels.label) ->
            if keep b.cls then begin
              let st = m.label_classes.(b.cls) in
              let line = st.placement = Line && b.point_count >= 2 in
              let n = if line then b.point_count else 1 in
              let icon =
                match Map_manifest.class_icon m b.cls with
                | -1 -> 0.
                | k -> m.extras.icons.(k).icon_px
              in
              let text =
                Label_place.label_text ~wrap_chars:st.wrap_chars ~icon
                  ~cls_name:st.name b.text
              in
              let c =
                {
                  Label_place.priority = b.priority;
                  osm_type = b.osm_type;
                  id = b.id;
                  piece = b.piece;
                  cls = b.cls;
                  text;
                  line;
                  width =
                    (if text = "" then 0.
                     else
                       7.
                       *. float
                            (List.fold_left max 0
                               (List.map String.length
                                  (String.split_on_char '\n' text))));
                  height =
                    (if text = "" then 0.
                     else
                       st.size_px
                       *. (1.5
                          +. float (Label_place.line_count text - 1)
                             *. Label_place.line_em));
                  padding = st.padding_px;
                  repeat = st.repeat_px;
                  max_angle = st.max_angle;
                  icon;
                  offset = st.offset_px;
                  shield = Option.is_some st.shield;
                  corners = [||];
                  note = "";
                  xs =
                    Array.init n (fun q ->
                        l.origin_x +. l.points.{2 * (b.point_first + q)});
                  ys =
                    Array.init n (fun q ->
                        l.origin_y +. l.points.{(2 * (b.point_first + q)) + 1});
                }
              in
              out := (c, (b.min_zoom, b.max_zoom)) :: !out
            end)
          l.labels)
      is;
    let a = Array.of_list (List.rev !out) in
    (Array.map fst a, Array.map snd a)
  in
  (* Views: the frame's centre, Luxembourg-Ville for Luxembourg, and the centres of the
     two densest label chunks of each label set. *)
  let f = m.frame in
  let dense =
    List.concat_map
      (fun j ->
        let lt = m.label_tiers.(j) in
        List.init lt.label_count (fun q -> lt.label_first + q)
        |> List.map (fun i -> (-m.chunks.(i).features, i))
        |> List.sort compare
        |> List.filteri (fun r _ -> r < 2)
        |> List.map (fun (_, i) ->
            let b = m.chunks.(i).box in
            ((b.min_x +. b.max_x) /. 2., (b.min_y +. b.max_y) /. 2.)))
      sets
  in
  let centres =
    ((f.min_x +. f.max_x) /. 2., (f.min_y +. f.max_y) /. 2.)
    ::
    (if name = "luxembourg" then
       [
         ( Mercator.x_of_lon 6.1300 -. f.origin_x,
           Mercator.y_of_lat 49.6110 -. f.origin_y );
       ]
     else [])
    @ dense
  in
  let views = ref 0
  and steps = ref 0
  and differ = ref 0
  and overlaps = ref 0
  and hn_over_poi = ref 0
  and pois = ref 0
  and first = ref 0
  and order_bad = ref 0
  and kept_own = ref 0
  and kept_other = ref 0 in
  (* Before and after: the steps whose first chain differs (but for the house numbers),
     the labels of the first chain lost and gained, the points of interest lost and
     gained, the house numbers placed, and the least zoom of a step that differs. *)
  let first_differ = ref 0
  and first_lost = ref 0
  and first_gained = ref 0
  and poi_lost = ref 0
  and poi_gained = ref 0
  and poi_steps_lost = ref 0
  and hn_before = ref 0
  and hn_after = ref 0
  and pois_before = ref 0
  and least_differ = ref infinity
  and least_poi_lost = ref infinity
  and unexplained = ref 0
  and displaced = ref 0
  and moved = ref 0
  and not_kept = ref 0
  and unexplained_cases = ref [] in
  let key (cs : Label_place.candidate array) (q : Label_place.placed) =
    let c = cs.(q.cand) in
    ((c.osm_type, c.id, c.piece, c.cls), (q.x, q.y, q.s, q.reversed))
  in
  let placed cs a = List.sort compare (List.map (key cs) (Array.to_list a)) in
  let minus a b =
    (* The elements of the sorted list [a] not in the sorted list [b]. *)
    let rec go a b n =
      match (a, b) with
      | [], _ -> n
      | _ :: a', [] -> go a' [] (n + 1)
      | x :: a', y :: b' ->
          let c = compare x y in
          if c = 0 then go a' b' n
          else if c < 0 then go a' b (n + 1)
          else go a b' n
    in
    go a b 0
  in
  List.iter
    (fun (cx, cy) ->
      List.iter
        (fun zoom ->
          incr views;
          let ppu = Mercator.pixels_per_unit ~zoom in
          let hw = 1280. /. 2. /. ppu *. 1.2
          and hh = 800. /. 2. /. ppu *. 1.2 in
          let box =
            {
              Map_chunk.min_x = cx -. hw;
              min_y = cy -. hh;
              max_x = cx +. hw;
              max_y = cy +. hh;
            }
          in
          let own = Map_manifest.search_labels m ~tier:last box in
          let set_chunks =
            List.concat_map
              (fun j ->
                if zoom >= Map_manifest.label_tier_min_zoom m j then
                  Map_manifest.search_labels m ~tier:j box
                else [])
              sets
          in
          let base = m.tiers.(last).min_zoom -. 0.5 in
          let cands, zooms =
            cands_of (fun c -> Map_manifest.class_pass m c = 0) own
          and pcands, pzooms =
            cands_of (fun c -> Map_manifest.class_pass m c = 1) set_chunks
          in
          (* The candidates of the second pass in the order of the chain: the points of
             interest first. *)
          let ord = Label_place.sorted pcands in
          let seen_hn = ref false in
          Array.iter
            (fun i ->
              if is_hn pcands.(i).cls then seen_hn := true
              else if !seen_hn then incr order_bad)
            ord;
          let alone = Label_place.chain ~base cands zooms in
          let c = Label_place.chain ~base cands zooms in
          let pc = Label_place.chain ~under:c ~base pcands pzooms in
          (* After and before, with the same candidates: the points of interest of the
             sets loaded (o, p) and the house numbers of their set (h) at any zoom. *)
          let p, pz =
            cands_of
              (fun c -> Map_manifest.class_pass m c = 1 && not (is_hn c))
              set_chunks
          and h, hz =
            cands_of is_hn (Map_manifest.search_labels m ~tier:hn_tier box)
          in
          let ca = Label_place.chain ~base cands zooms in
          let pa =
            Label_place.chain ~under:ca ~base (Array.append p h)
              (Array.append pz hz)
          in
          let cb_cands = Array.append cands h in
          let cb = Label_place.chain ~base cb_cands (Array.append zooms hz) in
          let pb = Label_place.chain ~under:cb ~base p pz in
          let pa_cands = Array.append p h in
          let top = Label_place.level ~base 19. in
          let go ch k =
            Option.get (Label_place.advance ch k ~continue:(fun () -> true))
          in
          let prev_before = ref (Hashtbl.create 1)
          and prev_after = ref (Hashtbl.create 1)
          and prev_pc = ref (Array.make (Array.length pcands) false) in
          for k = 0 to top do
            incr steps;
            let p2 = go pc k in
            let b = go c k in
            first := !first + Array.length b;
            pois := !pois + Array.length p2;
            if b <> go alone k then incr differ;
            let boxes a =
              List.concat_map
                (fun (q : Label_place.placed) -> q.boxes)
                (Array.to_list a)
            in
            let overlap (a0, b0, a1, b1) (x0, y0, x1, y1) =
              a0 < x1 && x0 < a1 && b0 < y1 && y0 < b1
            in
            (* A point of interest's boxes (its icon's and its text's, which touch)
               against the labels' and those of the others. *)
            let bb = boxes b
            and pb' =
              Array.of_list
                (List.concat_map
                   (fun (q : Label_place.placed) ->
                     List.map (fun bx -> (q.cand, bx)) q.boxes)
                   (Array.to_list p2))
            in
            Array.iteri
              (fun i (qi, x) ->
                if List.exists (overlap x) bb then incr overlaps;
                for j = i + 1 to Array.length pb' - 1 do
                  let qj, y = pb'.(j) in
                  if qj <> qi && overlap x y then incr overlaps
                done)
              pb';
            (* No house number over a point of interest. *)
            let hn_boxes, poi_boxes =
              List.partition
                (fun ((q : Label_place.placed), _) -> is_hn pcands.(q.cand).cls)
                (List.concat_map
                   (fun (q : Label_place.placed) ->
                     List.map (fun bx -> (q, bx)) q.boxes)
                   (Array.to_list p2))
            in
            List.iter
              (fun (_, x) ->
                if List.exists (fun (_, y) -> overlap x y) poi_boxes then
                  incr hn_over_poi)
              hn_boxes;
            (* No point of interest refused with only points of interest kept from the
               step below, of lower priority and of another class (category), in its
               way: whatever the order, those are tried after it, unless one of their
               class not kept outranks it (since December 17, 2026, the size term lets
               the categories' priorities interleave). *)
            let z = Label_place.step_zoom ~base k in
            let ppu = Mercator.pixels_per_unit ~zoom:z in
            let on = Array.make (Array.length pcands) false in
            Array.iter (fun (q : Label_place.placed) -> on.(q.cand) <- true) p2;
            let best_new = Hashtbl.create 64 in
            Array.iteri
              (fun i (c : Label_place.candidate) ->
                let lo, hi = pzooms.(i) in
                if
                  c.icon > 0.
                  && lo < z +. Label_place.step
                  && hi > z
                  && not !prev_pc.(i)
                then
                  match Hashtbl.find_opt best_new c.cls with
                  | Some p when p >= c.priority -> ()
                  | _ -> Hashtbl.replace best_new c.cls c.priority)
              pcands;
            Array.iteri
              (fun i (c : Label_place.candidate) ->
                let lo, hi = pzooms.(i) in
                if
                  c.icon > 0.
                  && (not on.(i))
                  && lo < z +. Label_place.step
                  && hi > z
                then begin
                  let bxs =
                    Label_place.poi_boxes ~icon_only:true c
                      (c.xs.(0) *. ppu)
                      (-.c.ys.(0) *. ppu)
                  in
                  let hits l =
                    List.exists (fun bx -> List.exists (overlap bx) l) bxs
                  in
                  if not (hits bb) then begin
                    let meet =
                      List.filter
                        (fun (q : Label_place.placed) ->
                          pcands.(q.cand).icon > 0. && hits q.boxes)
                        (Array.to_list p2)
                    in
                    if
                      (not (List.is_empty meet))
                      && List.for_all
                           (fun (q : Label_place.placed) ->
                             !prev_pc.(q.cand)
                             && pcands.(q.cand).priority < c.priority)
                           meet
                    then
                      if
                        List.for_all
                          (fun (q : Label_place.placed) ->
                            pcands.(q.cand).cls = c.cls)
                          meet
                      then incr kept_own
                      else if
                        List.for_all
                          (fun (q : Label_place.placed) ->
                            let cq = pcands.(q.cand).cls in
                            cq <> c.cls
                            &&
                            match Hashtbl.find_opt best_new cq with
                            | Some p -> p <= c.priority
                            | None -> true)
                          meet
                      then incr kept_other
                  end
                end)
              pcands;
            prev_pc := on;
            (* Before and after. *)
            let fa = placed cands (go ca k)
            and fb =
              List.filter
                (fun ((_, _, _, cls), _) -> not (is_hn cls))
                (placed cb_cands (go cb k))
            in
            let hb = Array.length (go cb k) - List.length fb in
            hn_before := !hn_before + hb;
            let sa = placed pa_cands (go pa k) in
            let poi_a =
              List.filter (fun ((_, _, _, cls), _) -> not (is_hn cls)) sa
            in
            hn_after := !hn_after + (List.length sa - List.length poi_a);
            let poi_b = placed p (go pb k) in
            pois_before := !pois_before + List.length poi_b;
            if fa <> fb then begin
              incr first_differ;
              least_differ :=
                Float.min !least_differ (Label_place.step_zoom ~base k)
            end;
            first_lost := !first_lost + minus fb fa;
            first_gained := !first_gained + minus fa fb;
            let lost = minus poi_b poi_a in
            if lost > 0 then begin
              incr poi_steps_lost;
              least_poi_lost :=
                Float.min !least_poi_lost (Label_place.step_zoom ~base k)
            end;
            poi_lost := !poi_lost + lost;
            poi_gained := !poi_gained + minus poi_a poi_b;
            (* Each label or point of interest placed before and not after (not at that
               place) is: displaced, after, by one placed that was not before (their
               boxes meet, or, a label with a repeat distance, that one has its class and
               text within it); or moved (a line label: placed after at another
               place); or not kept (placed there at the step below before, not after:
               the chain tries the labels kept from the step below first). *)
            let ppu =
              Mercator.pixels_per_unit ~zoom:(Label_place.step_zoom ~base k)
            in
            let with_boxes cs a =
              List.map
                (fun (q : Label_place.placed) -> (key cs q, cs.(q.cand), q))
                (Array.to_list a)
            in
            let before_all =
              with_boxes cb_cands (go cb k) @ with_boxes p (go pb k)
            and after_all =
              with_boxes cands (go ca k) @ with_boxes pa_cands (go pa k)
            in
            let tbl l =
              let t = Hashtbl.create 64 in
              List.iter
                (fun (q, _, (pl : Label_place.placed)) ->
                  Hashtbl.replace t q pl.icon_only)
                l;
              t
            in
            let tb = tbl before_all and ta = tbl after_all in
            let ida = Hashtbl.create 64 in
            List.iter (fun ((i, _), _, _) -> Hashtbl.replace ida i ()) after_all;
            let fresh =
              List.filter
                (fun (q, _, (pl : Label_place.placed)) ->
                  match Hashtbl.find_opt tb q with
                  | None -> true
                  | Some was_icon_only -> was_icon_only && not pl.icon_only)
                after_all
            in
            let fresh_boxes =
              List.concat_map
                (fun (_, _, (q : Label_place.placed)) -> q.boxes)
                fresh
            in
            List.iter
              (fun ( ((((_, _, _, cls) as i), _) as q),
                     (c : Label_place.candidate),
                     (pl : Label_place.placed) ) ->
                if (not (is_hn cls)) && not (Hashtbl.mem ta q) then
                  if
                    List.exists
                      (fun b -> List.exists (overlap b) fresh_boxes)
                      pl.boxes
                    || c.repeat > 0.
                       && List.exists
                            (fun ( _,
                                   (c' : Label_place.candidate),
                                   (pl' : Label_place.placed) ) ->
                              (if c.line then c'.line else c'.cls = c.cls)
                              && c'.text = c.text
                              && Float.hypot (pl'.x -. pl.x) (pl'.y -. pl.y)
                                 *. ppu
                                 < c.repeat)
                            fresh
                  then incr displaced
                  else if c.line && Hashtbl.mem ida i then incr moved
                  else if
                    Hashtbl.mem !prev_before q
                    && not (Hashtbl.mem !prev_after q)
                  then incr not_kept
                  else begin
                    incr unexplained;
                    if !unexplained <= 5 then
                      unexplained_cases :=
                        Printf.sprintf "%S (class %d, %s) at zoom %g" c.text cls
                          (if c.line then "line" else "point")
                          (Label_place.step_zoom ~base k)
                        :: !unexplained_cases
                  end)
              before_all;
            prev_before := tb;
            prev_after := ta
          done)
        [ 14.5; 15.5; 16.5; 17.; 18. ])
    centres;
  check
    (Printf.sprintf
       "%s: labels placed exactly as without the second chain (%d views, %d \
        steps: %d labels, %d points of interest and house numbers placed)"
       name !views !steps !first !pois)
    (!differ = 0 && !pois > 0)
    (Printf.sprintf "%d steps differ" !differ);
  check
    (Printf.sprintf "%s: no point of interest over a label or another" name)
    (!overlaps = 0)
    (Printf.sprintf "%d overlaps" !overlaps);
  check
    (Printf.sprintf
       "%s: in the second pass, every point of interest before every house \
        number"
       name)
    (!order_bad = 0)
    (Printf.sprintf "%d out of order" !order_bad);
  check
    (Printf.sprintf "%s: no house number over a point of interest" name)
    (!hn_over_poi = 0)
    (Printf.sprintf "%d overlaps" !hn_over_poi);
  check
    (Printf.sprintf
       "%s: no point of interest refused with only points of interest kept \
        from the step below, of lower priority and of another class, in its \
        way (%d with only kept ones of its class)"
       name !kept_own)
    (!kept_other = 0)
    (Printf.sprintf "%d refused" !kept_other);
  Printf.printf
    "     house numbers below points of interest, before -> after (%d steps): \
     first chain differs at %d steps (from zoom %g), %d labels lost, %d \
     gained; points of interest %d -> %d placed, %d lost at %d steps (from \
     zoom %g), %d gained; house numbers %d -> %d placed\n"
    !steps !first_differ !least_differ !first_lost !first_gained !pois_before
    (!pois_before - !poi_lost + !poi_gained)
    !poi_lost !poi_steps_lost !least_poi_lost !poi_gained !hn_before !hn_after;
  check
    (Printf.sprintf
       "%s: each label or point of interest placed before and not after \
        displaced (%d), moved (%d) or not kept from the step below (%d)"
       name !displaced !moved !not_kept)
    (!unexplained = 0)
    (Printf.sprintf "%d not: %s" !unexplained
       (String.concat ", " (List.rev !unexplained_cases)));
  (* What does not hold strictly: the placement is greedy with hysteresis. Before, a
     house number placed at a step is tried first at the next one, before the labels of
     higher priority not placed at the step below (a line label kept tries its old place
     after it): from the step after zoom 17, labels of the first chain gain room and
     move, and take the room of others. And a point of interest that gains room takes
     that of one of lower priority, from zoom 17. Checked: the first chain as before at
     every step up to zoom 17, every loss displaced by a gain (above), more points of
     interest placed in all. *)
  let hn_zoom = Label_style.classes.(housenumber_cls).min_zoom in
  check
    (Printf.sprintf
       "%s: the first chain's labels as before but the house numbers at every \
        step to zoom %g (above it %d of %d steps differ: %d lost, %d gained)"
       name hn_zoom !first_differ !steps !first_lost !first_gained)
    (!least_differ > hn_zoom)
    (Printf.sprintf "a step of zoom %g differs" !least_differ);
  check
    (Printf.sprintf
       "%s: more points of interest placed (%d -> %d: %d lost at %d steps from \
        zoom %g, %d gained)"
       name !pois_before
       (!pois_before - !poi_lost + !poi_gained)
       !poi_lost !poi_steps_lost !least_poi_lost !poi_gained)
    (!least_poi_lost >= hn_zoom && !poi_gained > !poi_lost)
    "";
  (m, file, read_file manifest)

(* The checks of a database run in phases, each reading what the phases before wrote to
   [work] (maps, tier tables): a phase's memory is its own when it runs in a process of
   its own (OSM_NG_TEST_DB: on Luxembourg the whole run in one process went beyond 3 GB,
   each phase stays below). *)
let phases = [ "v3"; "v2"; "pois"; "shared"; "lines"; "runs"; "rebuild" ]

let subdir work d =
  let dir = Filename.concat work d in
  if not (Sys.file_exists dir) then Sys.mkdir dir 0o755;
  dir

(* A map written by an earlier phase: its manifest (with its pages), data and manifest
   files. *)
let read_map dir name =
  let manifest = read_file (Filename.concat dir (name ^ ".map")) in
  let m = Map_manifest.read (Container.source_of_string manifest) in
  if m.paging.index <> "" then
    Map_manifest.load_index ~digest:Map_digest.digest m
      (Container.source_of_string
         (read_file (Filename.concat dir m.paging.index)));
  (m, read_file (Filename.concat dir (name ^ ".chunks")), manifest)

let test_phase name db ~work phase =
  let tables () = Build.tables_of_db db in
  (* Format v3 writes its tier tables to a database of its own: the checks of format 2
     read those of [db]. *)
  let v3db = Filename.concat work "v3db" in
  match phase with
  | "v3" ->
      check_transform name (tables ());
      ignore
        (check_map ~v3:true name (Db.create v3db) ~tables:(tables ())
           ~dir:(subdir work "out-v3"))
  | "v2" ->
      ignore (check_map name db ~tables:(tables ()) ~dir:(subdir work "out"))
  | "pois" ->
      let m3, data3, manifest3 = read_map (subdir work "out-v3") name in
      check_admin name (tables ()) ~m:m3;
      ignore
        (check_pois name
           (Db.create (Filename.concat work "v3db-pois"))
           ~tables:(tables ()) ~work ~m3 ~data3 ~manifest3)
  | "shared" ->
      let m3, _, _ = read_map (subdir work "out-v3") name in
      check_shared name ~v2:db ~v3:(Db.open_ v3db) m3
  | "lines" -> check_lines name db (tables ())
  | "runs" -> check_runs name db (tables ()) ~work
  | "rebuild" when Sys.getenv_opt "OSM_NG_TEST_REBUILD" <> Some "0" ->
      (* Hash stability: a second build, with two domains (small parallel chunks) and a
         small memory budget. *)
      let _, data, manifest = read_map (Filename.concat work "out") name
      and _, data3, manifest3 = read_map (Filename.concat work "out-v3") name
      and _, data3p, manifest3p =
        read_map (Filename.concat work "out-pois") name
      in
      let dir = Filename.concat work "out" in
      let lines = lines_digest db in
      let dir2 = subdir work "again" in
      Config.set_domains 2;
      Config.set_parallel_chunk_rows 1024;
      Config.set_memory_budget (Some (16 * 1024 * 1024));
      let _ =
        Chunk_build.build db (tables ())
          ~manifest:(Filename.concat dir2 (name ^ ".map"))
          ~data:(Filename.concat dir2 (name ^ ".chunks"))
      in
      let dir3' = subdir work "again-v3" in
      let _ =
        Chunk_build.build
          ~options:{ Chunk_build.default_options with format_v3 = true }
          (Db.create (Filename.concat work "v3db-again"))
          (tables ())
          ~manifest:(Filename.concat dir3' (name ^ ".map"))
          ~data:(Filename.concat dir3' (name ^ ".chunks"))
      in
      let dir3p = subdir work "again-pois" in
      let _ =
        Chunk_build.build
          ~options:
            { Chunk_build.default_options with format_v3 = true; pois = true }
          (Db.create (Filename.concat work "v3db-pois-again"))
          (tables ())
          ~manifest:(Filename.concat dir3p (name ^ ".map"))
          ~data:(Filename.concat dir3p (name ^ ".chunks"))
      in
      let m3_ref = Map_manifest.read (Container.source_of_string manifest3) in
      let max_chunk3 =
        Array.fold_left
          (fun a (c : Map_manifest.chunk) -> max a c.length)
          0 m3_ref.chunks
      in
      let part_limit = max (max_chunk3 * 2) 65_536 in
      let dir3_parts = subdir work "again-v3-parts" in
      let data_parts_path = Filename.concat dir3_parts (name ^ ".chunks") in
      let m3_parts, _ =
        Chunk_build.build
          ~options:
            {
              Chunk_build.default_options with
              format_v3 = true;
              part_bytes = Some part_limit;
            }
          (Db.create (Filename.concat work "v3db-parts-again"))
          (tables ())
          ~manifest:(Filename.concat dir3_parts (name ^ ".map"))
          ~data:data_parts_path
      in
      Config.set_domains 1;
      Config.set_parallel_chunk_rows 65536;
      Config.set_memory_budget None;
      let expected_cuts =
        let spans =
          List.init (Array.length m3_ref.chunks) (fun i ->
              let c = m3_ref.chunks.(i) in
              (c.offset, c.length))
        in
        Parts.plan_cuts ~max_bytes:(float part_limit) ~total:m3_ref.data_length
          spans
      in
      let joined_parts =
        let buf = Buffer.create (String.length data3) in
        for p = 0 to Array.length m3_parts.data_parts do
          Buffer.add_string buf (read_file (Parts.part_url data_parts_path p))
        done;
        Buffer.contents buf
      in
      check
        (name
       ^ ": inline multi-part .chunks matches Parts.plan_cuts byte-for-byte (2 \
          domains)")
        (Array.length m3_parts.data_parts >= 2
        && Array.length m3_parts.data_parts = Array.length expected_cuts
        && Array.for_all2 Float.equal m3_parts.data_parts expected_cuts
        && String.equal joined_parts data3)
        "part cuts or bytes differ";
      check
        (name
       ^ ": with points of interest, rebuild byte-identical (2 domains, 16 MB \
          budget)")
        (read_file (Filename.concat dir3p (name ^ ".chunks")) = data3p
        && read_file (Filename.concat dir3p (name ^ ".map")) = manifest3p)
        "files differ";
      check
        (name ^ ": rebuild byte-identical (2 domains, 16 MB budget)")
        (read_file (Filename.concat dir2 (name ^ ".chunks")) = data
        && read_file (Filename.concat dir2 (name ^ ".map")) = manifest
        &&
        let idx d =
          let f = Filename.concat d (name ^ ".mapidx") in
          if Sys.file_exists f then Some (read_file f) else None
        in
        idx dir2 = idx dir)
        "files differ";
      check
        (name ^ ": render/lines identical on 2 domains, 16 MB budget")
        (lines_digest db = lines)
        "";
      check
        (name ^ ": format v3 rebuild byte-identical (2 domains, 16 MB budget)")
        (read_file (Filename.concat dir3' (name ^ ".chunks")) = data3
        && read_file (Filename.concat dir3' (name ^ ".map")) = manifest3)
        "files differ"
  | "rebuild" -> ()
  | p -> invalid_arg ("test_chunks: unknown phase " ^ p)

let test_db name db ~work = List.iter (test_phase name db ~work) phases

(* Each phase in a process of its own (this executable with OSM_NG_TEST_PHASE and
   OSM_NG_TEST_WORK set), one after the other: its failures are its exit code. *)
let test_db_processes dir ~work =
  List.iter
    (fun phase ->
      let env =
        Array.append
          [|
            "OSM_NG_TEST_PHASE=" ^ phase;
            "OSM_NG_TEST_WORK=" ^ work;
            "OSM_NG_TEST_DB=" ^ dir;
          |]
          (Unix.environment ())
      in
      let t0 = Unix.gettimeofday () in
      let pid =
        Unix.create_process_env Sys.executable_name [| Sys.executable_name |]
          env Unix.stdin Unix.stdout Unix.stderr
      in
      let status = snd (Unix.waitpid [] pid) in
      Printf.printf "     phase %s: %.0f s\n%!" phase
        (Unix.gettimeofday () -. t0);
      match status with
      | WEXITED 0 -> ()
      | WEXITED n -> failures := !failures + n
      | WSIGNALED n | WSTOPPED n ->
          check
            (Printf.sprintf "%s: phase %s completed" dir phase)
            false
            (Printf.sprintf "killed by signal %d" n))
    phases

let test_extract pbf =
  let name =
    Filename.basename pbf |> Filename.remove_extension
    |> Filename.remove_extension
  in
  let name =
    match String.index_opt name '-' with
    | Some i -> String.sub name 0 i
    | None -> name
  in
  let work = Filename.temp_dir "osm-ng-chunks-test-" "" in
  Fun.protect ~finally:(fun () ->
      ignore (Sys.command (Printf.sprintf "rm -rf %s" (Filename.quote work))))
  @@ fun () ->
  Printf.printf "\n=== %s\n%!" name;
  let db = Db.create (Filename.concat work "db") in
  ignore (Osm_base.load db pbf : Osm_base.stats);
  (* With the sea, in the rectangle of the PBF header (as osmq assemble --pbf). *)
  let extract =
    Option.map
      (fun (b : Osm_pbf.Header.bbox) ->
        Osm_geometry.Coast.extract_of_header ~left:b.left ~bottom:b.bottom
          ~right:b.right ~top:b.top)
      (Osm_pbf.Reader.with_file pbf (fun r -> (Osm_pbf.Reader.header r).bbox))
  in
  ignore
    (Osm_geometry.Assemble.(run ?extract (in_db db) (base_of_db db))
      : Osm_geometry.Assemble.result);
  test_db name db ~work

(* Dashed strokes: the distances along the lines (the client's, at upload) and the
   pattern the stroke shader draws (Map_format.Dash, its reference). *)
let test_route_alignment () =
  let module A = Route_alignment in
  let road src draw =
    let n = Array.length src / 2 in
    let storage = f32 (Array.append src draw) in
    let r =
      Option.get
        (A.roads storage ~source_first:0 ~source_count:n ~first:n
           ~count:(Array.length draw / 2))
    in
    Bigarray.Array1.fill storage 0.;
    r
  in
  let match_chunk t index r =
    A.add_chunk t ~index ~origin_x:100. ~origin_y:20. [ r ]
  in
  let path t expected =
    let p, _ = A.polyline t in
    Bigarray.Array1.dim p = Array.length expected
    && Array.for_all2
         (fun a b -> Float.abs (a -. b) <= 1e-4)
         (Array.init (Array.length expected) (Bigarray.Array1.get p))
         expected
  in
  let first =
    road [| 10.; 0.; 0.; 0.; br; br |] [| 10.; 0.; 5.; 1.; 0.; 0.; br; br |]
  in
  let next =
    road [| 10.; 0.; 20.; 0.; br; br |] [| 10.; 0.; 15.; -1.; 20.; 0.; br; br |]
  in
  let src = f32 [| 102.; 20.; 110.03; 20.; 118.; 20. |] in
  let t = Option.get (A.create src ~points:3 src) in
  check "route: reverse span, partial start and unmatched fallback"
    (match_chunk t 1 first
    && A.matched t = 1
    && path t [| 102.; 20.4; 105.; 21.; 110.; 20.; 118.; 20. |])
    "";
  check "route: adjacent chunk replaces the fallback and moves the marker"
    ((not (match_chunk t 1 first))
    && match_chunk t 2 next
    && A.matched t = 2
    && path t [| 102.; 20.4; 105.; 21.; 110.; 20.; 115.; 19.; 118.; 19.6 |]
    && A.endpoint t 1 = Some (118., 19.6))
    "";
  check "route: distances of the planner line kept on the matched one"
    (let _, d = A.polyline t in
     let at i = d.{2 * i} and near a b = Float.abs (a -. b) < 1e-3 in
     (* 102, 105 (halfway of the curve), 110.03, 115, 118 on the planner line *)
     near (at 0) 0.
     && at 1 > 0.
     && at 1 < at 2
     && near (at 2) 8.03
     && at 2 < at 3
     && at 3 < at 4
     && near (at 4) 16.
     && List.for_all (fun i -> near d.{(2 * i) + 1} 16.) [ 0; 1; 2; 3; 4 ])
    "";
  let two = f32 [| 108.; 20.; 102.; 20. |] in
  let u = Option.get (A.create two ~points:2 two) in
  check "route: both ends inside a single span"
    (match_chunk u 0 first && path u [| 108.; 20.4; 105.; 21.; 102.; 20.4 |])
    "";
  let apart = [| 0.; 0.; 2.; 0.; br; br; 8.; 0.; 10.; 0.; br; br |] in
  let v = Option.get (A.create two ~points:2 two) in
  check "route: no match across a break"
    ((not (match_chunk v 0 (road apart apart))) && A.matched v = 0)
    ""

let test_dash () =
  let module Dash = Map_format.Dash in
  let xy =
    f32
      [|
        9.;
        9.;
        (* not in the range *)
        0.;
        0.;
        3.;
        4.;
        3.;
        10.;
        br;
        br;
        1.;
        1.;
        1.;
        2.;
        br;
        br;
        5.;
        5.;
        br;
        br;
      |]
  in
  let out = Bigarray.Array1.create Bigarray.float32 Bigarray.c_layout 24 in
  Bigarray.Array1.fill out (-1.);
  Dash.arc_lengths xy ~first:1 ~count:9 out ~pos:2;
  let got =
    Array.init 9 (fun i -> (out.{2 * (2 + i)}, out.{(2 * (2 + i)) + 1}))
  in
  check "dash: arc lengths per polyline, (0, 0) at breaks"
    (got
     = [|
         (0., 11.);
         (5., 11.);
         (11., 11.);
         (0., 0.);
         (0., 1.);
         (1., 1.);
         (0., 0.);
         (0., 0.);
         (0., 0.);
       |]
    && out.{3} = -1.
    && out.{22} = -1.)
    (String.concat " "
       (Array.to_list
          (Array.map (fun (a, b) -> Printf.sprintf "%g,%g" a b) got)));
  check "dash: arc lengths out of range refused"
    ((match Dash.arc_lengths xy ~first:2 ~count:9 out ~pos:0 with
       | () -> false
       | exception Invalid_argument _ -> true)
    &&
    match Dash.arc_lengths xy ~first:0 ~count:9 out ~pos:4 with
    | () -> false
    | exception Invalid_argument _ -> true)
    "accepted";
  (* The pattern's size on the ground is that of the nearest integer zoom: constant
     within a step, halved across a half level. *)
  let d =
    {
      Map_pack.dash_px = 6.;
      gap_px = 3.;
      dash_w = 0.;
      gap_w = 0.;
      round = false;
      ornament = false;
    }
  in
  (* A pattern in pixels alone never asks for the width. *)
  let no_width _ = failwith "width asked" in
  let period d ~dpr ~zoom = fst (Dash.pattern d ~width:no_width ~dpr ~zoom) in
  let ground z = period d ~dpr:2. ~zoom:z /. Float.pow 2. z in
  let close a b = Float.abs (a -. b) <= 1e-9 *. Float.abs b in
  check
    "dash: period fixed on the ground within a zoom step, halved at the next"
    (List.for_all
       (fun z -> close (ground z) (ground 14.))
       [ 13.5; 13.75; 14.; 14.25; 14.49 ]
    && close (ground 14.5) (ground 14. /. 2.)
    && close (ground 15.25) (ground 15.)
    && close (period d ~dpr:2. ~zoom:14.) 18.
    && snd (Dash.pattern d ~width:no_width ~dpr:1. ~zoom:14.) = 6. /. 9.)
    "";
  (* The pattern in pixels alone is the one of version 10, bit for bit: (dash + gap)
     times dpr times the scale, dash / (dash + gap). *)
  check "dash: a pattern in pixels as before"
    (List.for_all
       (fun (z, dpr) ->
         let p, f = Dash.pattern d ~width:no_width ~dpr ~zoom:z in
         p = (6. +. 3.) *. dpr *. Float.pow 2. (z -. Float.round z)
         && f = 6. /. (6. +. 3.))
       [ (14., 1.); (14.3, 2.625); (16.7, 1.); (18.49, 2.625); (19.5, 1.5) ])
    "";
  (* A pattern with least lengths in widths, on a stroke of 1.5 m between 0.8 and 2.2
     pixels (at 49 degrees north: 0.8 px to zoom 16, 1.9 px at 17, capped from 17.2). *)
  let scaled =
    {
      Map_pack.dash_px = 3.;
      gap_px = 2.;
      dash_w = 3.5;
      gap_w = 2.;
      round = false;
      ornament = false;
    }
  in
  let metres_width ~max_px z =
    Float.min max_px
      (Float.max 0.8 (1.5 *. 1.52 *. 256. *. Float.pow 2. z /. 40075016.686))
  in
  let width = metres_width ~max_px:2.2 in
  let sground z =
    fst (Dash.pattern scaled ~width ~dpr:2.625 ~zoom:z) /. Float.pow 2. z
  in
  let dash_in_widths ~width ~dpr z =
    let p, f = Dash.pattern scaled ~width ~dpr ~zoom:z in
    p *. f /. (dpr *. width z)
  in
  let zooms = List.init 81 (fun i -> 14. +. (float i *. 0.0625)) in
  check "dash: a pattern in widths, fixed on the ground within a zoom step"
    (List.for_all
       (fun z0 ->
         List.for_all
           (fun dz -> close (sground (z0 +. dz)) (sground z0))
           [ -0.5; -0.25; 0.25; 0.49 ])
       [ 15.; 16.; 17.; 18.; 19. ])
    "";
  check "dash: a pattern in widths, its pixel lengths on thin strokes"
    (Dash.lengths scaled ~width:0.8 = (3., 2.)
    && Dash.lengths scaled ~width:2. = (7., 4.)
    && close (fst (Dash.pattern scaled ~width ~dpr:1. ~zoom:15.)) 5.)
    "";
  (* A dash is at least 0.7 times dash_w widths long at every zoom (once the width term
     wins), exactly dash_w at the integer zooms, and at most 1.42 times. *)
  check "dash: a dash in widths at least 0.7 dash_w widths long"
    (List.for_all
       (fun dpr ->
         List.for_all
           (fun z ->
             let k = dash_in_widths ~width ~dpr z in
             (width (Float.round z) *. 3.5 < 3.
             || (k >= 0.7 *. 3.5 && k <= 1.42 *. 3.5))
             && (Float.round z <> z || z < 17. || close k 3.5))
           zooms)
       [ 1.; 2.625 ])
    (String.concat " "
       (List.map
          (fun z ->
            Printf.sprintf "%g:%.2f" z (dash_in_widths ~width ~dpr:1. z))
          zooms));
  (* Where the width follows the ground (no cap), the pattern in widths does too, across
     the half levels: no split, the period a constant number of widths. *)
  let free = metres_width ~max_px:1000. in
  check
    "dash: a pattern in widths on a stroke in metres, no split at half levels"
    (List.for_all
       (fun z ->
         close (dash_in_widths ~width:free ~dpr:1. z) 3.5
         && close
              (fst (Dash.pattern scaled ~width:free ~dpr:1. ~zoom:z)
              /. Float.pow 2. z)
              (fst (Dash.pattern scaled ~width:free ~dpr:1. ~zoom:17.)
              /. Float.pow 2. 17.))
       [ 17.; 17.4; 17.5; 17.6; 18.5; 19.25 ])
    "";
  check "dash: fitted periods"
    (close (Dash.fitted ~period:12. ~length:100.) 12.5
    && close (Dash.fitted ~period:12. ~length:5.) 5.
    && close (Dash.fitted ~period:12. ~length:17.) 17.
    && close (Dash.fitted ~period:12. ~length:19.) 9.5
    && Dash.fitted ~period:12. ~length:0. = 12.)
    "";
  (* Along a fitted polyline: dashes and gaps alternate at its period, the drawn
     share is the dash's, and both ends are in a dash (half a dash each). *)
  let fraction = 6. /. 9. in
  let profile ~length =
    let period = Dash.fitted ~period:18. ~length in
    let n = int_of_float (length *. 8.) in
    let cov =
      Array.init (n + 1) (fun i ->
          Dash.coverage ~period ~fraction ~round:false ~half_width:1.
            (float i /. 8.))
    in
    (period, cov)
  in
  let period, cov = profile ~length:250. in
  let n = Array.length cov in
  let share = Array.fold_left ( +. ) 0. cov /. float n in
  let starts = ref 0 in
  for i = 1 to n - 1 do
    if cov.(i) > 0.5 && cov.(i - 1) <= 0.5 then incr starts
  done;
  check "dash: alternation along a fitted polyline"
    (close period (250. /. 14.)
    && Float.abs (share -. fraction) < 0.01
    && !starts = 14
    && cov.(0) = 1.
    && cov.(n - 1) = 1.)
    (Printf.sprintf "period %g share %g dash starts %d" period share !starts);
  (* A line cut in two pieces (a cell border, a run's end): with fitting, each side of
     the cut ends in half a dash, so a whole dash spans the cut. *)
  let half_dash length =
    let period = Dash.fitted ~period:18. ~length in
    0.5 *. fraction *. period
  in
  let a = 137. and b = 71.3 in
  let cov_at ~length u =
    Dash.coverage
      ~period:(Dash.fitted ~period:18. ~length)
      ~fraction ~round:false ~half_width:1. u
  in
  check "dash: a whole dash across a cut"
    (cov_at ~length:a (a -. 0.5) = 1.
    && cov_at ~length:b 0.5 = 1.
    && cov_at ~length:a (a -. half_dash a -. 1.) = 0.
    && cov_at ~length:b (half_dash b +. 1.) = 0.
    && Float.abs (half_dash a +. half_dash b -. (fraction *. 18.)) < 1.)
    "";
  (* Dots: discs of the stroke's half width centred on the multiples of the period. *)
  let dots =
    {
      Map_pack.dash_px = 0.;
      gap_px = 8.;
      dash_w = 0.;
      gap_w = 0.;
      round = true;
      ornament = false;
    }
  in
  let c u =
    Dash.coverage ~period:8.
      ~fraction:(snd (Dash.pattern dots ~width:no_width ~dpr:1. ~zoom:14.))
      ~round:true ~half_width:1.5 u
  in
  check "dash: dots"
    (c 0. = 1. && c 16. = 1. && c 1. = 1. && c 4. = 0. && c 2. = 0.)
    ""

(* Area patterns (Pattern): zoom steps and their crossfade, anchoring on the plane
   (the same coverage of a ground point whatever the view centre, at any zoom), the
   marks of a step among those of the next, periods and shares, pixel ratios. *)
(* Offset joins (Offset, the line shader's offset_join): on a straight line, at the
   offset; at a corner, both segments' ends on one point, each offset segment parallel
   to its segment at the offset, the miter at most twice the offset away and, at an
   inner corner, no segment reversed; the same left and right by sign. *)
let test_offset () =
  let close ?(eps = 1e-9) a b = Float.abs (a -. b) <= eps in
  let dist_to_line (ax, ay) (bx, by) (px, py) =
    (* Signed distance of p to the line a -> b, positive on its left. *)
    let dx = bx -. ax and dy = by -. ay in
    ((dx *. (py -. ay)) -. (dy *. (px -. ax))) /. Float.hypot dx dy
  in
  let straight = [| (0., 0.); (10., 0.); (25., 0.) |] in
  check "offset: a straight line at the offset, left and right"
    (Array.for_all2
       (fun (x, y) (x', y') -> close x x' && close (y +. 3.) y')
       straight
       (Offset.polyline straight 3.)
    && Array.for_all2
         (fun (x, y) (x', y') -> close x x' && close (y -. 2.) y')
         straight
         (Offset.polyline straight (-2.)))
    "";
  (* Polylines with turns of every angle, long and short segments: each offset
     segment parallel to its own, at the offset (when not clamped). *)
  let ok_poly pts o =
    let q = Offset.polyline pts o in
    let n = Array.length pts in
    let ok = ref true in
    for i = 0 to n - 2 do
      let a = pts.(i) and b = pts.(i + 1) in
      let qa = q.(i) and qb = q.(i + 1) in
      (* Never farther than twice the offset from its vertex. *)
      let far (x, y) (x', y') =
        Float.hypot (x -. x') (y -. y') > (2. *. Float.abs o) +. 1e-9
      in
      if far a qa || far b qb then ok := false;
      (* Same direction as the segment (not reversed). *)
      let dx = fst b -. fst a and dy = snd b -. snd a in
      let ex = fst qb -. fst qa and ey = snd qb -. snd qa in
      if (dx *. ex) +. (dy *. ey) < -1e-9 then ok := false;
      (* Ends on the side of the offset. *)
      if dist_to_line a b qa *. o < -1e-9 || dist_to_line a b qb *. o < -1e-9
      then ok := false
    done;
    !ok
  in
  let corner deg l1 l2 =
    let a = deg *. Float.pi /. 180. in
    [| (-.l1, 0.); (0., 0.); (l2 *. Float.cos a, l2 *. Float.sin a) |]
  in
  let angles = [ 0.; 10.; 45.; 90.; 120.; 135.; 170.; 179. ] in
  let turns =
    List.concat_map (fun d -> [ d; -.d ]) angles
    |> List.concat_map (fun d ->
        [ corner d 40. 40.; corner d 3. 40.; corner d 40. 2.; corner d 1.5 1.5 ])
  in
  check
    "offset: segments beside theirs, never reversed, miters at most 2 offsets"
    (List.for_all
       (fun p -> List.for_all (ok_poly p) [ 3.; -3.; 0.5; -8. ])
       turns)
    "";
  (* An outer corner of 90 degrees with long segments: the miter, at sqrt 2 offsets
     on the bisector, each offset segment exactly at the offset. *)
  let q = Offset.polyline (corner 90. 40. 40.) 4. in
  check "offset: a right angle's miter"
    (close (fst q.(1)) (-4.)
    && close (snd q.(1)) 4.
    && close (dist_to_line (-40., 0.) (0., 0.) q.(0)) 4.
    && close (dist_to_line (0., 0.) (0., 40.) q.(2)) 4.)
    (Printf.sprintf "(%g, %g)" (fst q.(1)) (snd q.(1)));
  (* A turn of 150 degrees (sharper than the 120 degrees of the miter limit): moved
     tan 60 offsets along each segment, on the bisector. *)
  let q = Offset.polyline (corner 150. 40. 40.) (-3.) in
  check "offset: a sharp corner cut at tan 60 offsets along"
    (close ~eps:1e-9
       (Float.hypot (fst q.(1)) (snd q.(1)))
       (3. *. Float.sqrt 3. /. Float.sin (75. *. Float.pi /. 180.)))
    "";
  (* The point is the same seen from both segments: Offset.join with the neighbour's
     arguments (the shader computes it twice). *)
  let p0 = (0., 0.) and p1 = (7., 1.) and p2 = (9., 6.) in
  let dir (x0, y0) (x1, y1) =
    let l = Float.hypot (x1 -. x0) (y1 -. y0) in
    (((x1 -. x0) /. l, (y1 -. y0) /. l), l)
  in
  let t1, l1 = dir p0 p1 and t2, l2 = dir p1 p2 in
  let a = Offset.join p1 t1 l1 t2 l2 2.5
  and b = Offset.join p1 t1 l1 t2 l2 2.5 in
  check "offset: one join point for both segments" (a = b) "";
  (* An inner corner of short segments: no spike (moved along each by at most half
     the shorter one). *)
  let q = Offset.polyline (corner 135. 2. 2.) 5. in
  let along_in = -.fst q.(1) in
  check "offset: an inner corner of short segments clamped"
    (along_in <= 1. +. 1e-9 && ok_poly (corner 135. 2. 2.) 5.)
    (Printf.sprintf "moved %g along" along_in)

let test_pattern () =
  let close ?(eps = 1e-9) a b = Float.abs (a -. b) <= eps in
  let hatch =
    {
      Map_pack.kind = Hatch;
      spacing_px = 8.;
      row_px = 0.;
      size_px = 1.;
      thickness_px = 0.;
      angle = 45.;
      stagger = false;
    }
  in
  let dots =
    {
      hatch with
      kind = Dots;
      spacing_px = 10.;
      row_px = 8.;
      size_px = 3.;
      stagger = true;
      angle = 0.;
    }
  in
  let bars = { dots with kind = Bars; size_px = 6.; thickness_px = 1. } in
  let crosses =
    { dots with kind = Crosses; size_px = 6.; thickness_px = 1.2; row_px = 12. }
  in
  let steps z = Pattern.steps z in
  let sum l = List.fold_left (fun a (_, w) -> a +. w) 0. l in
  check "pattern: zoom steps and crossfade"
    (steps 15.2 = [ (15., 1.) ]
    && steps 15.7 = [ (16., 1.) ]
    && (match steps 15.5 with
      | [ (15., a); (16., b) ] -> close a 0.5 && close b 0.5
      | _ -> false)
    && (match steps 15.45 with
      | [ (15., a); (16., b) ] -> a > b && close (a +. b) 1.
      | _ -> false)
    && List.for_all (fun z -> close (sum (steps z)) 1.) [ 3.; 14.41; 17.59 ]
    && Pattern.steps ~band:0. 15.5 = [ (16., 1.) ]
    && Pattern.steps ~band:0. 15.49 = [ (15., 1.) ])
    "";
  (* A ground point seen from two view centres far apart (Paris, 2,600 km of pan), at
     fractional zooms and two pixel ratios: the same coverage at its pixel. *)
  let x0 = 261_500.123 and y0 = 6_250_300.456 in
  let anchored p =
    List.for_all
      (fun (zoom, dpr) ->
        let ppu = Mercator.pixels_per_unit ~zoom *. dpr in
        List.for_all
          (fun (gx, gy) ->
            let px = x0 +. gx and py = y0 +. gy in
            let cov (cx, cy) =
              Pattern.at p ~dpr ~zoom ~x:cx ~y:cy
                ((px -. cx) *. ppu, (py -. cy) *. ppu)
            in
            close ~eps:1e-4
              (cov (x0, y0))
              (cov (x0 -. 1234.567, y0 +. 2_600_000.)))
          [ (0., 0.); (3.21, -7.7); (101.5, 55.25); (-0.33, 0.71) ])
      [ (15., 1.); (16.37, 2.625); (17.5, 1.); (18.52, 2.) ]
  in
  check "pattern: anchored on the plane (hatch, dots, bars, crosses)"
    (anchored hatch && anchored dots && anchored bars && anchored crosses)
    "";
  (* The marks of a step are among those of the next: at the centre of a line (dot) of
     step 15, the pattern of step 16 is covered too. *)
  let nested p (qx, qy) =
    (* (qx, qy): a mark's centre at step 15 (pattern pixels from the plane's origin);
       the same ground point at step 16 is at twice those. *)
    close (Pattern.coverage p ~k:1. (qx, qy)) 1.
    && close (Pattern.coverage p ~k:1. (2. *. qx, 2. *. qy)) 1.
  in
  let s2 = 8. /. Float.sqrt 2. in
  check "pattern: the marks of a step among those of the next"
    (nested hatch (3. *. s2 *. -1., 3. *. s2)
    && nested dots (30., 16.)
    && nested dots (35., 8.)
    && nested bars (35., 24.)
    && nested crosses (25., 12.))
    "";
  (* Measured: the hatch's lines crossed along its normal, sampled every 1/16 pixel at
     k = 1 and k = 2.625: a line every spacing * k device pixels, its share size /
     spacing. *)
  let along p ~k =
    let nx, ny =
      let a = p.Map_pack.angle *. Float.pi /. 180. in
      (-.Float.sin a, Float.cos a)
    in
    let n = 16 * 400 in
    let cov =
      Array.init n (fun i ->
          let t = float i /. 16. /. k in
          Pattern.coverage p ~k (13.7 +. (t *. nx), -4.2 +. (t *. ny)))
    in
    let starts = ref [] in
    for i = 1 to n - 1 do
      if cov.(i) >= 0.5 && cov.(i - 1) < 0.5 then
        starts := (float i /. 16.) :: !starts
    done;
    let starts = List.rev !starts in
    let period =
      match (starts, List.rev starts) with
      | a :: _, b :: _ when List.length starts > 1 ->
          (b -. a) /. float (List.length starts - 1)
      | _ -> nan
    in
    (period, Array.fold_left ( +. ) 0. cov /. float n)
  in
  let ok_hatch ?(hatch = hatch) k =
    let period, share = along hatch ~k in
    close ~eps:0.05 period (hatch.spacing_px *. k)
    && close ~eps:0.01 share (hatch.size_px /. hatch.spacing_px)
  in
  (* Also horizontal lines (the glacier's: angle 0, 7 px). *)
  let level = { hatch with angle = 0.; spacing_px = 7. } in
  check "pattern: hatch period and share at two pixel ratios"
    (ok_hatch 1. && ok_hatch 2.625 && ok_hatch ~hatch:level 1.
    && ok_hatch ~hatch:level 2.625
    && anchored level)
    (let p1, s1 = along hatch ~k:1. and p2, s2 = along hatch ~k:2.625 in
     Printf.sprintf "k 1: period %g share %g; k 2.625: period %g share %g" p1 s1
       p2 s2);
  (* Shares of the grids over a whole period (2 rows when staggered), sampled finely:
     dots pi d^2 / 4 per cell, bars their box, crosses their two boxes less the overlap. *)
  let share p ~k =
    let n = 200 in
    let acc = ref 0. in
    for i = 0 to n - 1 do
      for j = 0 to n - 1 do
        let qx = (float i +. 0.5) /. float n *. p.Map_pack.spacing_px
        and qy = (float j +. 0.5) /. float n *. 2. *. p.row_px in
        acc := !acc +. Pattern.coverage p ~k (qx, qy)
      done
    done;
    !acc /. float (n * n)
  in
  let cell p = p.Map_pack.spacing_px *. p.row_px in
  let expect_dots = Float.pi *. 9. /. 4. /. cell dots
  and expect_bars = 6. /. cell bars
  and expect_cross =
    ((6. *. 1.2) +. (4. *. 1.2) -. (1.2 *. 1.2)) /. cell crosses
  in
  let near a b = Float.abs (a -. b) <= 0.08 *. b in
  check "pattern: shares of dots, bars and crosses at k 4 and 2.625"
    (near (share dots ~k:4.) expect_dots
    && near (share bars ~k:4.) expect_bars
    && near (share crosses ~k:4.) expect_cross
    && near (share dots ~k:2.625) expect_dots
    && near (share bars ~k:2.625) expect_bars)
    (Printf.sprintf "dots %g (%g), bars %g (%g), crosses %g (%g)"
       (share dots ~k:4.) expect_dots (share bars ~k:4.) expect_bars
       (share crosses ~k:4.) expect_cross);
  (* Staggered: the odd rows' marks halfway between the even rows' columns. *)
  check "pattern: staggered rows"
    (close (Pattern.coverage dots ~k:4. (0., 0.)) 1.
    && close (Pattern.coverage dots ~k:4. (5., 8.)) 1.
    && Pattern.coverage dots ~k:4. (0., 8.) = 0.
    && close (Pattern.coverage { dots with stagger = false } ~k:4. (0., 8.)) 1.
    )
    "";
  (* The phase is small (float32 in the shader) wherever the view is. *)
  check "pattern: phases reduced by a period"
    (List.for_all
       (fun (x, y) ->
         let hx, hy = Pattern.phase hatch ~ppu:3.7 ~x ~y
         and gx, gy = Pattern.phase dots ~ppu:3.7 ~x ~y in
         Float.hypot hx hy < 8. && gx >= 0. && gx < 10. && gy >= 0. && gy < 16.)
       [ (0., 0.); (-2e7, 2e7); (261_500.7, 6_250_300.1); (-1.5, -1e6) ])
    ""

(* This process's peak resident memory (Linux), printed after [label]. *)
let print_peak label =
  try
    In_channel.with_open_text "/proc/self/status" (fun ic ->
        Seq.iter
          (fun l ->
            if String.starts_with ~prefix:"VmHWM:" l then
              Printf.printf "     %s: peak resident %s\n%!" label
                (String.trim (String.sub l 6 (String.length l - 6))))
          (Seq.of_dispenser (fun () -> In_channel.input_line ic)))
  with Sys_error _ -> ()

let () =
  (* A phase of OSM_NG_TEST_DB's checks, in a process of its own (test_db_processes). *)
  match
    ( Sys.getenv_opt "OSM_NG_TEST_PHASE",
      Sys.getenv_opt "OSM_NG_TEST_WORK",
      Sys.getenv_opt "OSM_NG_TEST_DB" )
  with
  | Some phase, Some work, Some dir ->
      test_phase
        (Filename.basename dir |> Filename.remove_extension)
        (Db.open_ dir) ~work phase;
      print_peak ("phase " ^ phase);
      exit (min !failures 100)
  | _ -> ()

let () =
  (* The database's phases first, from a parent still small: it waits for each,
     and its own heap (the tests below: 550 MB) would add to theirs. *)
  (match Sys.getenv_opt "OSM_NG_TEST_DB" with
  | Some dir ->
      let work = Filename.temp_dir "osm-ng-chunks-test-" "" in
      Fun.protect ~finally:(fun () ->
          ignore
            (Sys.command (Printf.sprintf "rm -rf %s" (Filename.quote work))))
      @@ fun () ->
      Printf.printf "\n=== %s\n%!" dir;
      test_db_processes dir ~work;
      print_peak "phases' parent"
  | None -> ());
  test_route_alignment ();
  test_dash ();
  test_pattern ();
  test_offset ();
  test_lanes ();
  test_chunk_format ();
  test_manifest ();
  test_sha256 ();
  test_pages ();
  test_policy ();
  test_appear ();
  test_layering ();
  test_clip_lines ();
  test_chains ();
  test_poi_priorities ();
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
