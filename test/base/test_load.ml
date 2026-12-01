(* The loader on generated PBF files: every base table holds exactly the
   elements of the file (tags sorted by key within each element); an
   unsorted file is rejected and leaves no table behind. *)

open Engine
module E = Pbf_encoder
module G = QCheck.Gen

let rec remove path =
  match (Unix.lstat path).st_kind with
  | Unix.S_DIR ->
      Array.iter (fun f -> remove (Filename.concat path f)) (Sys.readdir path);
      Unix.rmdir path
  | _ -> Sys.remove path
  | exception Unix.Unix_error _ -> ()

let with_dir f =
  let dir = Filename.temp_file "test_load" ".db" in
  Sys.remove dir;
  Fun.protect ~finally:(fun () -> remove dir) (fun () -> f dir)

(* ---- Sorted files ---- *)

type elements = { nodes : E.node list; ways : E.way list; relations : E.relation list }

(* Strictly increasing ids, possibly negative. *)
let gen_ids n =
  G.(
    let* start = int_range (-1000) 1_000_000 in
    let* gaps =
      list_size (return n)
        (oneof_weighted [ (5, int_range 1 3); (1, int_range 4 100_000) ])
    in
    return
      (List.rev
         (snd
            (List.fold_left
               (fun (id, acc) g -> (id + g, (id + g) :: acc))
               (start, []) gaps))))

let gen_tags = Pbf_gen.gen_tags ~binary:true

let gen_elements =
  let open G in
  let* nn = int_range 0 60 and* nw = int_range 0 30 and* nr = int_range 0 10 in
  let* nids = gen_ids nn and* wids = gen_ids nw and* rids = gen_ids nr in
  let* nodes =
    flatten_list
      (List.map
         (fun nid ->
           let* lat = int_range (-900_000_000) 900_000_000
           and* lon = int_range (-1_800_000_000) 1_800_000_000
           and* ntags = gen_tags in
           return { E.nid; lat; lon; ntags })
         nids)
  in
  let* ways =
    flatten_list
      (List.map
         (fun wid ->
           let* refs = list_size (int_range 0 8) Pbf_gen.gen_id and* wtags = gen_tags in
           return { E.wid; refs; wtags })
         wids)
  in
  let* relations =
    flatten_list
      (List.map
         (fun rid ->
           let* members =
             list_size (int_range 0 6)
               (let* mtype = int_range 0 2
                and* mref = Pbf_gen.gen_id
                and* role = Pbf_gen.gen_string ~binary:true in
                return { E.mtype; mref; role })
           and* rtags = gen_tags in
           return { E.rid; members; rtags })
         rids)
  in
  return { nodes; ways; relations }

(* Elements cut into blocks of a few groups, in file order. *)
let blocks_of ~dense ~cut els =
  let groups =
    List.map (fun n -> if dense then E.Dense [ n ] else E.Nodes [ n ]) els.nodes
    @ List.map (fun w -> E.Ways [ w ]) els.ways
    @ List.map (fun r -> E.Relations [ r ]) els.relations
  in
  (* Merge adjacent groups of the same kind. *)
  let merged =
    List.fold_right
      (fun g acc ->
        match (g, acc) with
        | E.Dense a, E.Dense b :: r -> E.Dense (a @ b) :: r
        | E.Nodes a, E.Nodes b :: r -> E.Nodes (a @ b) :: r
        | E.Ways a, E.Ways b :: r -> E.Ways (a @ b) :: r
        | E.Relations a, E.Relations b :: r -> E.Relations (a @ b) :: r
        | _ -> g :: acc)
      groups []
  in
  let split_group g =
    let chunks l make =
      let rec go l acc =
        match l with
        | [] -> List.rev acc
        | _ ->
            let a = List.filteri (fun i _ -> i < cut) l
            and b = List.filteri (fun i _ -> i >= cut) l in
            go b (make a :: acc)
      in
      go l []
    in
    match g with
    | E.Dense l -> chunks l (fun l -> E.Dense l)
    | E.Nodes l -> chunks l (fun l -> E.Nodes l)
    | E.Ways l -> chunks l (fun l -> E.Ways l)
    | E.Relations l -> chunks l (fun l -> E.Relations l)
  in
  List.map
    (fun g ->
      {
        E.granularity = 100;
        lat_offset = 0;
        lon_offset = 0;
        groups = [ g ];
        metadata = false;
        compression = E.Zlib;
      })
    (List.concat_map split_group merged)

let sort_tags tags = List.stable_sort (fun (a, _) (b, _) -> String.compare a b) tags
let i x = Value.Int x
let s x = Value.String x

let expected els =
  let tag_rows owner tags =
    List.map (fun (k, v) -> [ i owner; s k; s v ]) (sort_tags tags)
  in
  let kind = function 0 -> "node" | 1 -> "way" | _ -> "relation" in
  [
    ("base/nodes", List.map (fun (n : E.node) -> [ i n.nid; i n.lon; i n.lat ]) els.nodes);
    ( "base/node_tags",
      List.concat_map (fun (n : E.node) -> tag_rows n.nid n.ntags) els.nodes );
    ("base/ways", List.map (fun (w : E.way) -> [ i w.wid ]) els.ways);
    ( "base/way_nodes",
      List.concat_map
        (fun (w : E.way) -> List.mapi (fun k r -> [ i w.wid; i k; i r ]) w.refs)
        els.ways );
    ("base/way_tags", List.concat_map (fun (w : E.way) -> tag_rows w.wid w.wtags) els.ways);
    ("base/relations", List.map (fun (r : E.relation) -> [ i r.rid ]) els.relations);
    ( "base/rel_members",
      List.concat_map
        (fun (r : E.relation) ->
          List.mapi
            (fun k (m : E.member) ->
              [ i r.rid; i k; s (kind m.mtype); i m.mref; s m.role ])
            r.members)
        els.relations );
    ( "base/rel_tags",
      List.concat_map (fun (r : E.relation) -> tag_rows r.rid r.rtags) els.relations );
  ]

let show_rows rows =
  String.concat "\n"
    (List.map
       (fun r -> "  [" ^ String.concat "; " (List.map Value.to_string r) ^ "]")
       rows)

let load_test =
  QCheck.Test.make ~name:"load: base tables hold the elements of the file" ~count:60
    (QCheck.make
       G.(triple gen_elements bool (int_range 1 7))
       ~print:(fun (e, _, _) ->
         Printf.sprintf "%d nodes, %d ways, %d relations" (List.length e.nodes)
           (List.length e.ways) (List.length e.relations)))
    (fun (els, dense, cut) ->
      with_dir (fun dir ->
          let file = dir ^ ".pbf" in
          Fun.protect
            ~finally:(fun () -> Sys.remove file)
            (fun () ->
              E.write_file file (E.encode_file (blocks_of ~dense ~cut els));
              let db = Db.create dir in
              ignore (Osm_base.load ~domains:2 db file : Osm_base.stats);
              let db = Db.open_ dir in
              List.for_all
                (fun (name, rows) ->
                  let actual = Table.to_rows (Db.table db name) in
                  actual = rows
                  || QCheck.Test.fail_reportf "%s:\nexpected\n%s\ngot\n%s" name
                       (show_rows rows) (show_rows actual))
                (expected els))))

(* ---- Unsorted files ---- *)

let unsorted_test () =
  let node nid = { E.nid; lat = 0; lon = 0; ntags = [ ("k", "v") ] } in
  let block groups =
    {
      E.granularity = 100;
      lat_offset = 0;
      lon_offset = 0;
      groups;
      metadata = false;
      compression = E.Zlib;
    }
  in
  let cases =
    [
      ( "node after way",
        [
          block [ E.Dense [ node 1 ]; E.Ways [ { wid = 1; refs = []; wtags = [] } ] ];
          block [ E.Dense [ node 2 ] ];
        ],
        "block 1: node 2 after way 1" );
      ("decreasing ids", [ block [ E.Dense [ node 5; node 3 ] ] ], "node 3 after node 5");
    ]
  in
  List.iter
    (fun (name, blocks, fragment) ->
      with_dir (fun dir ->
          let file = dir ^ ".pbf" in
          Fun.protect
            ~finally:(fun () -> Sys.remove file)
            (fun () ->
              E.write_file file (E.encode_file blocks);
              let db = Db.create dir in
              match Osm_base.load db file with
              | _ -> failwith (name ^ ": unsorted file loaded")
              | exception Osm_base.Load_error msg ->
                  let contains s sub =
                    let n = String.length sub in
                    let rec go k =
                      k + n <= String.length s && (String.sub s k n = sub || go (k + 1))
                    in
                    go 0
                  in
                  if not (contains msg fragment && contains msg "not sorted") then
                    failwith (Printf.sprintf "%s: message %S" name msg);
                  if Db.tables db <> [] then failwith (name ^ ": tables left behind");
                  if Sys.readdir (Filename.concat dir ".tmp") <> [||] then
                    failwith (name ^ ": temporary files left behind"))))
    cases

let () =
  QCheck_base_runner.run_tests_main
    [
      load_test;
      QCheck.Test.make ~name:"load: unsorted files rejected, nothing written" ~count:1
        QCheck.unit (fun () ->
          unsorted_test ();
          true);
    ]
