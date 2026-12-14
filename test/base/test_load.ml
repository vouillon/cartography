(* The loader on generated PBF files: every base table holds exactly the
   elements of the file (tags sorted by key within each element), whether the
   file is sorted or not (then it takes the sort path); an unsorted file with
   duplicate ids is rejected and leaves no table behind. *)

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

type elements = {
  nodes : E.node list;
  ways : E.way list;
  relations : E.relation list;
}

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
           let* refs = list_size (int_range 0 8) Pbf_gen.gen_id
           and* wtags = gen_tags in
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

let sort_tags tags =
  List.stable_sort (fun (a, _) (b, _) -> String.compare a b) tags

let i x = Value.Int x
let s x = Value.String x

let expected els =
  let tag_rows owner tags =
    List.map (fun (k, v) -> [ i owner; s k; s v ]) (sort_tags tags)
  in
  let kind = function 0 -> "node" | 1 -> "way" | _ -> "relation" in
  [
    ( "base/nodes",
      List.map (fun (n : E.node) -> [ i n.nid; i n.lon; i n.lat ]) els.nodes );
    ( "base/node_tags",
      List.concat_map (fun (n : E.node) -> tag_rows n.nid n.ntags) els.nodes );
    ("base/ways", List.map (fun (w : E.way) -> [ i w.wid ]) els.ways);
    ( "base/way_nodes",
      List.concat_map
        (fun (w : E.way) -> List.mapi (fun k r -> [ i w.wid; i k; i r ]) w.refs)
        els.ways );
    ( "base/way_tags",
      List.concat_map (fun (w : E.way) -> tag_rows w.wid w.wtags) els.ways );
    ( "base/relations",
      List.map (fun (r : E.relation) -> [ i r.rid ]) els.relations );
    ( "base/rel_members",
      List.concat_map
        (fun (r : E.relation) ->
          List.mapi
            (fun k (m : E.member) ->
              [ i r.rid; i k; s (kind m.mtype); i m.mref; s m.role ])
            r.members)
        els.relations );
    ( "base/rel_tags",
      List.concat_map
        (fun (r : E.relation) -> tag_rows r.rid r.rtags)
        els.relations );
  ]

let show_rows rows =
  String.concat "\n"
    (List.map
       (fun r -> "  [" ^ String.concat "; " (List.map Value.to_string r) ^ "]")
       rows)

let load_test =
  QCheck.Test.make ~name:"load: base tables hold the elements of the file"
    ~count:60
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
              let stats = Osm_base.load ~domains:2 db file in
              let db = Db.open_ dir in
              (* The header is kept, and read back as it was in the file. *)
              (Osm_base.header db = Some stats.header
              || QCheck.Test.fail_reportf
                   "base/header does not give back the file's header")
              && Table.length (Db.table db "base/header") = 1
              && List.for_all
                   (fun (name, rows) ->
                     let actual = Table.to_rows (Db.table db name) in
                     actual = rows
                     || QCheck.Test.fail_reportf "%s:\nexpected\n%s\ngot\n%s"
                          name (show_rows rows) (show_rows actual))
                   (expected els))))

(* ---- Unsorted files ---- *)

(* The elements of a sorted file, in a random order (types interleaved), cut into
   blocks: the loader takes the sort path, and the tables are those of the sorted file. *)
let shuffled_test =
  QCheck.Test.make
    ~name:"load: shuffled files give the tables of the sorted file" ~count:60
    (QCheck.make
       G.(
         let* els = gen_elements in
         let groups =
           List.map (fun n -> E.Dense [ n ]) els.nodes
           @ List.map (fun w -> E.Ways [ w ]) els.ways
           @ List.map (fun r -> E.Relations [ r ]) els.relations
         in
         let* shuffled = shuffle_list groups in
         let* cut = int_range 1 7 in
         let* memory = oneof_list [ None; Some 1 ] in
         return (els, shuffled, cut, memory))
       ~print:(fun (e, _, cut, memory) ->
         Printf.sprintf "%d nodes, %d ways, %d relations, cut %d, memory %s"
           (List.length e.nodes) (List.length e.ways) (List.length e.relations)
           cut
           (match memory with None -> "unlimited" | Some m -> string_of_int m)))
    (fun (els, groups, cut, memory) ->
      with_dir (fun dir ->
          let file = dir ^ ".pbf" in
          let rec chunks = function
            | [] -> []
            | l ->
                List.filteri (fun i _ -> i < cut) l
                :: chunks (List.filteri (fun i _ -> i >= cut) l)
          in
          let blocks =
            List.map
              (fun gs ->
                {
                  E.granularity = 100;
                  lat_offset = 0;
                  lon_offset = 0;
                  groups = gs;
                  metadata = false;
                  compression = E.Zlib;
                })
              (chunks groups)
          in
          Fun.protect
            ~finally:(fun () ->
              Sys.remove file;
              Config.set_memory_budget None)
            (fun () ->
              E.write_file file (E.encode_file blocks);
              let db = Db.create dir in
              Config.set_memory_budget memory;
              ignore (Osm_base.load ~domains:2 db file : Osm_base.stats);
              let db = Db.open_ dir in
              List.for_all
                (fun (name, rows) ->
                  let actual = Table.to_rows (Db.table db name) in
                  actual = rows
                  || QCheck.Test.fail_reportf "%s:\nexpected\n%s\ngot\n%s" name
                       (show_rows rows) (show_rows actual))
                (expected els)
              && Db.tables db
                 = List.sort compare
                     ("base/header" :: List.map fst (expected els))
              && Sys.readdir (Filename.concat dir ".tmp") = [||]
              && not (Sys.file_exists (Filename.concat dir "load-staging")))))

(* Duplicate ids in an unsorted file: rejected, nothing left behind. *)
let duplicates_test () =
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
      ( "node twice, after a way",
        [
          block
            [
              E.Dense [ node 1 ]; E.Ways [ { wid = 1; refs = []; wtags = [] } ];
            ];
          block [ E.Dense [ node 1 ] ];
        ] );
      ( "decreasing ids, then a duplicate",
        [ block [ E.Dense [ node 5; node 3; node 5 ] ] ] );
    ]
  in
  List.iter
    (fun (name, blocks) ->
      with_dir (fun dir ->
          let file = dir ^ ".pbf" in
          Fun.protect
            ~finally:(fun () -> Sys.remove file)
            (fun () ->
              E.write_file file (E.encode_file blocks);
              let db = Db.create dir in
              match Osm_base.load db file with
              | _ -> failwith (name ^ ": file with duplicate ids loaded")
              | exception Osm_base.Load_error msg ->
                  let contains s sub =
                    let n = String.length sub in
                    let rec go k =
                      k + n <= String.length s
                      && (String.sub s k n = sub || go (k + 1))
                    in
                    go 0
                  in
                  if not (contains msg "not sorted" && contains msg "unique")
                  then failwith (Printf.sprintf "%s: message %S" name msg);
                  if Db.tables db <> [] then
                    failwith (name ^ ": tables left behind");
                  if Sys.readdir (Filename.concat dir ".tmp") <> [||] then
                    failwith (name ^ ": temporary files left behind"))))
    cases

let () =
  QCheck_base_runner.run_tests_main
    [
      load_test;
      shuffled_test;
      QCheck.Test.make
        ~name:
          "load: unsorted files with duplicate ids rejected, nothing written"
        ~count:1 QCheck.unit (fun () ->
          duplicates_test ();
          true);
    ]
