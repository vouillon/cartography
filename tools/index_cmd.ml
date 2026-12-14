(* osmq index, osmq query: spatial indexes of the feature tables (M5). *)

open Cmdliner
open Engine
module Rtree = Spatial_rtree.Rtree

(* The spatial columns of the feature tables (see Osm_geometry.Feature_tables). *)
let box =
  Rtree.Box
    {
      min_x = "min_lon";
      min_y = "min_lat";
      max_x = "max_lon";
      max_y = "max_lat";
    }

let feature_tables =
  [
    ( "geometry/points",
      Rtree.Point { x = "lon"; y = "lat" },
      Rtree.Points { x = "lon"; y = "lat" } );
    ("geometry/lines", box, Rtree.Lines { xs = "lons"; ys = "lats" });
    ("geometry/coastlines", box, Rtree.Lines { xs = "lons"; ys = "lats" });
    ( "geometry/polygons",
      box,
      Rtree.Polygons
        { xs = "lons"; ys = "lats"; rings = "rings"; polygons = "polygons" } );
  ]

let guard f =
  try
    f ();
    0
  with
  | Storage_error msg
  | Query_error msg
  | Failure msg
  | Invalid_argument msg
  | Sys_error msg
  | Rtree.Invalid_index msg
  ->
    prerr_endline ("osmq: " ^ msg);
    1

let db_arg =
  Arg.(
    required
    & pos 0 (some string) None
    & info [] ~docv:"DB_DIR" ~doc:"Database directory.")

(* ---- index ---- *)

let index dir leaf_rows fanout no_tiers factor tiers ratio =
  guard (fun () ->
      let db = Db.open_ dir in
      let oversize =
        if no_tiers then Rtree.No_tiers
        else Rtree.Tiers { factor; ratio; count = tiers }
      in
      List.iter
        (fun (path, box, geometry) ->
          if Db.mem db path then begin
            let c0 = Sys.time () in
            let i =
              Rtree.build_in_db ~leaf_rows ~fanout ~oversize db path ~box
                ~geometry
            in
            let table_bytes = (Db.info db path).bytes in
            Printf.printf
              "%s: %d rows, %d bytes (%.2f%% of the table's %d), %.3f s CPU\n"
              path i.rows i.bytes
              (100. *. float i.bytes /. float (max 1 table_bytes))
              table_bytes
              (Sys.time () -. c0);
            Array.iteri
              (fun t (n, levels) ->
                Printf.printf
                  "  tier %d%s: %d features, boxes per level (bottom-up) %s\n" t
                  (if t = 0 then Printf.sprintf " (extent <= %d)" i.threshold
                   else "")
                  n
                  (String.concat " " (List.map string_of_int levels)))
              i.tiers
          end)
        feature_tables)

let index_cmd =
  let leaf_rows =
    Arg.(
      value & opt int 256
      & info [ "leaf-rows" ] ~docv:"R" ~doc:"Table rows per leaf page.")
  in
  let fanout =
    Arg.(
      value & opt int 16
      & info [ "fanout" ] ~docv:"B" ~doc:"Fan-out (2 to 256, a power of 2).")
  in
  let no_tiers =
    Arg.(
      value & flag
      & info [ "no-tiers" ] ~doc:"Keep oversized features in the leaf pages.")
  in
  let factor =
    Arg.(
      value & opt float 4.
      & info [ "tier-factor" ] ~docv:"F"
          ~doc:
            "Features larger than F times the median leaf page go to the size \
             tiers.")
  in
  let tiers =
    Arg.(
      value & opt int 2
      & info [ "tiers" ] ~docv:"N" ~doc:"Number of size tiers.")
  in
  let ratio =
    Arg.(
      value & opt int 16
      & info [ "tier-ratio" ] ~docv:"K" ~doc:"Extent ratio between size tiers.")
  in
  Cmd.v
    (Cmd.info "index"
       ~doc:
         "Build the spatial indexes (packed Hilbert R-trees) of the geometry \
          tables.")
    Term.(
      const index $ db_arg $ leaf_rows $ fanout $ no_tiers $ factor $ tiers
      $ ratio)

(* ---- query ---- *)

let fixed d = Float.to_int (Float.round (d *. 1e7))

let floats n s =
  match List.map float_of_string_opt (String.split_on_char ',' s) with
  | l when List.length l = n && List.for_all Option.is_some l ->
      List.map Option.get l
  | _ ->
      failwith
        (Printf.sprintf "expected %d numbers separated by commas: %s" n s)

(* The tags most telling of what a feature is, first. *)
let main_keys =
  [
    "name";
    "highway";
    "railway";
    "waterway";
    "building";
    "amenity";
    "shop";
    "landuse";
    "natural";
    "leisure";
    "boundary";
    "admin_level";
    "place";
  ]

let describe keys values =
  let tags = List.combine keys values in
  let main =
    List.filter_map
      (fun k -> Option.map (fun v -> k ^ "=" ^ v) (List.assoc_opt k tags))
      main_keys
  in
  let main =
    if main = [] then List.map (fun (k, v) -> k ^ "=" ^ v) tags else main
  in
  String.concat " " (List.filteri (fun i _ -> i < 4) main)

let print_rows ?(extra = fun _ -> "") t ids =
  let id = col ~ty:Type.int "osm_id" in
  let keys = col ~ty:Type.(list string) "tag_keys"
  and values = col ~ty:Type.(list string) "tag_values" in
  let has_type = List.mem "osm_type" (Table.column_names (Rtree.table t)) in
  let lines = ref [] in
  (* Rows come back in table order; [ids] gives the order wanted. *)
  let q = Q.scan (Rtree.rows t (Array.of_list (List.sort compare ids))) in
  let q =
    if has_type then
      Q.select [ col ~ty:Type.string "osm_type"; id; keys; values ] q
    else Q.select [ id; keys; values ] q
  in
  Q.iter_rows
    (fun r ->
      let kind =
        if has_type then
          String.sub (Row.get r (col ~ty:Type.string "osm_type")) 0 1
        else ""
      in
      lines :=
        ( kind ^ string_of_int (Row.get r id),
          describe (Row.get r keys) (Row.get r values) )
        :: !lines)
    q;
  let by_row = List.combine (List.sort compare ids) (List.rev !lines) in
  List.iter
    (fun row ->
      let osm, tags = List.assoc row by_row in
      Printf.printf "%-14s %s%s\n" osm (extra row) tags)
    ids

let query dir table bbox limit nearest k at =
  guard (fun () ->
      let db = Db.open_ dir in
      let t = Rtree.load db table in
      let c0 = Sys.time () in
      match (bbox, nearest, at) with
      | Some b, None, None ->
          let x0, y0, x1, y1 =
            match floats 4 b with
            | [ a; b; c; d ] -> (a, b, c, d)
            | _ -> assert false
          in
          let ids =
            Rtree.search t
              {
                min_x = fixed x0;
                min_y = fixed y0;
                max_x = fixed x1;
                max_y = fixed y1;
              }
          in
          let dt = Sys.time () -. c0 in
          Printf.printf "%d features (%.3f ms CPU)\n" (Array.length ids)
            (dt *. 1e3);
          print_rows t (List.filteri (fun i _ -> i < limit) (Array.to_list ids))
      | None, Some p, None ->
          let x, y =
            match floats 2 p with
            | [ a; b ] -> (fixed a, fixed b)
            | _ -> assert false
          in
          let kx = cos (float y *. 1e-7 *. Float.pi /. 180.) in
          let r = Rtree.nearest ~kx t ~k (x, y) in
          let dt = Sys.time () -. c0 in
          Printf.printf
            "%d nearest (%.3f ms CPU); distance in metres (local planar)\n"
            (List.length r) (dt *. 1e3);
          print_rows
            ~extra:(fun row ->
              Printf.sprintf "%9.1f m  "
                (sqrt (List.assoc row r) *. 1e-7 *. 111_195.))
            t (List.map fst r)
      | None, None, Some p ->
          let x, y =
            match floats 2 p with
            | [ a; b ] -> (fixed a, fixed b)
            | _ -> assert false
          in
          let ids = Rtree.at t (x, y) in
          let dt = Sys.time () -. c0 in
          Printf.printf "%d features at the point (%.3f ms CPU)\n"
            (Array.length ids) (dt *. 1e3);
          print_rows t (Array.to_list ids)
      | _ -> failwith "give exactly one of --bbox, --nearest, --at")

let query_cmd =
  let table =
    Arg.(
      required
      & pos 1 (some string) None
      & info [] ~docv:"TABLE" ~doc:"Indexed table (e.g. geometry/polygons).")
  in
  let bbox =
    Arg.(
      value
      & opt (some string) None
      & info [ "bbox" ] ~docv:"MINLON,MINLAT,MAXLON,MAXLAT"
          ~doc:"Features whose bounding box intersects this box (degrees).")
  in
  let limit =
    Arg.(
      value & opt int 20
      & info [ "limit" ] ~docv:"N"
          ~doc:"Features printed for --bbox (default 20).")
  in
  let nearest =
    Arg.(
      value
      & opt (some string) None
      & info [ "nearest" ] ~docv:"LON,LAT"
          ~doc:"The features nearest to this point.")
  in
  let k =
    Arg.(
      value & opt int 5
      & info [ "k" ] ~docv:"K" ~doc:"Number of nearest features (default 5).")
  in
  let at =
    Arg.(
      value
      & opt (some string) None
      & info [ "at" ] ~docv:"LON,LAT"
          ~doc:"The features containing this point (polygons).")
  in
  Cmd.v
    (Cmd.info "query" ~doc:"Query a spatial index built by $(b,osmq index).")
    Term.(const query $ db_arg $ table $ bbox $ limit $ nearest $ k $ at)

let cmds = [ index_cmd; query_cmd ]
