open Engine
open Tables
module A = Bigarray.Array1
module B = Engine_buffer
module Block = Osm_pbf.Block

exception Error of string

type stats = {
  header : Osm_pbf.Header.t;
  blocks : int;
  nodes : int;
  node_tags : int;
  ways : int;
  way_nodes : int;
  way_tags : int;
  relations : int;
  rel_members : int;
  rel_tags : int;
}

type writers = {
  nodes : Db.Writer.t;
  node_tags : Db.Writer.t;
  ways : Db.Writer.t;
  way_nodes : Db.Writer.t;
  way_tags : Db.Writer.t;
  relations : Db.Writer.t;
  rel_members : Db.Writer.t;
  rel_tags : Db.Writer.t;
}

(* The eight writers. Sorted: on the base table paths, with their declared order and
   keys (verified while writing). Staged: for an unsorted file, on temporary paths,
   without declarations; the base tables are then written in order from them. *)
let staging = "load-staging"

let staged_path path = staging ^ "/" ^ Filename.basename path

let create_writers ?(staged = false) db =
  let created = ref [] in
  let w ~sorted_by ?unique path def =
    let w =
      if staged then Db.Writer.create db (staged_path path) def
      else Db.Writer.create ~sorted_by ?unique db path def
    in
    created := w :: !created;
    w
  in
  try
    {
      nodes = w ~sorted_by:[ Nodes.id ] ~unique:[ Nodes.id ] Nodes.path Nodes.def;
      node_tags =
        w ~sorted_by:[ Node_tags.node; Node_tags.key ] Node_tags.path Node_tags.def;
      ways = w ~sorted_by:[ Ways.id ] ~unique:[ Ways.id ] Ways.path Ways.def;
      way_nodes =
        w
          ~sorted_by:[ Way_nodes.way; Way_nodes.seq ]
          ~unique:[ Way_nodes.way; Way_nodes.seq ]
          Way_nodes.path Way_nodes.def;
      way_tags = w ~sorted_by:[ Way_tags.way; Way_tags.key ] Way_tags.path Way_tags.def;
      relations =
        w ~sorted_by:[ Relations.id ] ~unique:[ Relations.id ] Relations.path
          Relations.def;
      rel_members =
        w
          ~sorted_by:[ Rel_members.rel; Rel_members.seq ]
          ~unique:[ Rel_members.rel; Rel_members.seq ]
          Rel_members.path Rel_members.def;
      rel_tags = w ~sorted_by:[ Rel_tags.rel; Rel_tags.key ] Rel_tags.path Rel_tags.def;
    }
  with e ->
    List.iter Db.Writer.abort !created;
    raise e

let all w =
  [
    w.nodes;
    w.node_tags;
    w.ways;
    w.way_nodes;
    w.way_tags;
    w.relations;
    w.rel_members;
    w.rel_tags;
  ]

(* ---- Columns from a block ---- *)

let int32 (b : B.int32s) i = Int32.to_int (A.unsafe_get b i)

(* For CSR attributes: the owner id of each entry, and its rank within its
   owner (offsets have one more entry than there are owners). *)
let owners (ids : B.int64s) (offsets : B.int32s) =
  let n = A.dim offsets - 1 in
  let total = if n < 0 then 0 else int32 offsets n in
  let owner = B.create B.int64 total and seq = B.create B.int64 total in
  for i = 0 to n - 1 do
    let id = A.get ids i in
    for k = int32 offsets i to int32 offsets (i + 1) - 1 do
      A.unsafe_set owner k id;
      A.unsafe_set seq k (Int64.of_int (k - int32 offsets i))
    done
  done;
  (owner, seq)

(* Tags, sorted by key within each element (tag order carries no meaning in
   OSM; sorting gives the tables the order (owner, key)). *)
let tags dict (strings : string array) ids (t : Block.tags) =
  let owner, _ = owners ids t.offsets in
  let total = A.dim owner in
  let order = Array.init total Fun.id in
  let n = A.dim t.offsets - 1 in
  let key k = strings.(int32 t.keys k) in
  for i = 0 to n - 1 do
    let lo = int32 t.offsets i and hi = int32 t.offsets (i + 1) in
    (* Insertion sort: elements have few tags. *)
    for a = lo + 1 to hi - 1 do
      let x = order.(a) in
      let j = ref (a - 1) in
      while !j >= lo && String.compare (key order.(!j)) (key x) > 0 do
        order.(!j + 1) <- order.(!j);
        decr j
      done;
      order.(!j + 1) <- x
    done
  done;
  let permute (b : B.int32s) = B.init B.int32 total (fun k -> A.get b order.(k)) in
  ( Column.ints owner,
    Column.strings dict (permute t.keys),
    Column.strings dict (permute t.values) )

let member_types = Column.dictionary [| "node"; "way"; "relation" |]

let add_block w (b : Block.t) =
  let strings = Array.init (Block.string_count b) (Block.string b) in
  let dict = Column.dictionary strings in
  (* Nodes *)
  let n = b.nodes in
  if Block.node_count b > 0 then begin
    Db.Writer.add w.nodes
      [
        Table.of_column Nodes.id (Column.ints n.ids);
        Table.of_column Nodes.lon (Column.ints_of_int32s n.lons);
        Table.of_column Nodes.lat (Column.ints_of_int32s n.lats);
      ];
    let owner, keys, values = tags dict strings n.ids n.tags in
    Db.Writer.add w.node_tags
      [
        Table.of_column Node_tags.node owner;
        Table.of_column Node_tags.key keys;
        Table.of_column Node_tags.value values;
      ]
  end;
  (* Ways *)
  let wy = b.ways in
  if Block.way_count b > 0 then begin
    Db.Writer.add w.ways [ Table.of_column Ways.id (Column.ints wy.ids) ];
    let way, seq = owners wy.ids wy.ref_offsets in
    let refs = B.sub wy.refs ~pos:0 ~len:(A.dim way) in
    Db.Writer.add w.way_nodes
      [
        Table.of_column Way_nodes.way (Column.ints way);
        Table.of_column Way_nodes.seq (Column.ints seq);
        Table.of_column Way_nodes.node (Column.ints refs);
      ];
    let owner, keys, values = tags dict strings wy.ids wy.tags in
    Db.Writer.add w.way_tags
      [
        Table.of_column Way_tags.way owner;
        Table.of_column Way_tags.key keys;
        Table.of_column Way_tags.value values;
      ]
  end;
  (* Relations *)
  let r = b.relations in
  if Block.relation_count b > 0 then begin
    Db.Writer.add w.relations [ Table.of_column Relations.id (Column.ints r.ids) ];
    let rel, seq = owners r.ids r.member_offsets in
    let m = A.dim rel in
    let types = B.init B.int32 m (fun k -> Int32.of_int (A.get r.member_types k)) in
    Db.Writer.add w.rel_members
      [
        Table.of_column Rel_members.rel (Column.ints rel);
        Table.of_column Rel_members.seq (Column.ints seq);
        Table.of_column Rel_members.member_type (Column.strings member_types types);
        Table.of_column Rel_members.member
          (Column.ints (B.sub r.member_ids ~pos:0 ~len:m));
        Table.of_column Rel_members.role
          (Column.strings dict (B.sub r.member_roles ~pos:0 ~len:m));
      ];
    let owner, keys, values = tags dict strings r.ids r.tags in
    Db.Writer.add w.rel_tags
      [
        Table.of_column Rel_tags.rel owner;
        Table.of_column Rel_tags.key keys;
        Table.of_column Rel_tags.value values;
      ]
  end

exception Unsorted of string

(* ---- The header ---- *)

let write_header db (h : Osm_pbf.Header.t) =
  let module H = Header in
  let bbox f = Table.values_opt f in
  let b g = [ Option.map g h.bbox ] in
  let w = Db.Writer.create db H.path H.def in
  (try
     Db.Writer.add w
       [
         bbox H.left (b (fun b -> b.left));
         bbox H.bottom (b (fun b -> b.bottom));
         bbox H.right (b (fun b -> b.right));
         bbox H.top (b (fun b -> b.top));
         Table.values_opt H.source [ h.source ];
         Table.values_opt H.writing_program [ h.writing_program ];
         Table.values_opt H.replication_timestamp [ h.replication_timestamp ];
         Table.values_opt H.replication_sequence_number [ h.replication_sequence_number ];
         Table.values_opt H.replication_base_url [ h.replication_base_url ];
         Table.values H.required_features [ h.required_features ];
         Table.values H.optional_features [ h.optional_features ];
       ]
   with e ->
     Db.Writer.abort w;
     raise e);
  Db.Writer.commit w

let header db =
  if not (Db.mem db Header.path) then None
  else
    let module H = Header in
        let result = ref None in
        Q.scan (H.table db)
        |> Q.limit 1
        |> Q.iter_rows (fun r ->
               let get e = Row.get_opt r e in
               let bbox =
                 match (get H.left, get H.right, get H.top, get H.bottom) with
                 | Some left, Some right, Some top, Some bottom ->
                     Some { Osm_pbf.Header.left; right; top; bottom }
                 | _ -> None
               in
               result :=
                 Some
                   {
                     Osm_pbf.Header.required_features =
                       Option.value ~default:[] (get H.required_features);
                     optional_features = Option.value ~default:[] (get H.optional_features);
                     bbox;
                     writing_program = get H.writing_program;
                     source = get H.source;
                     replication_timestamp = get H.replication_timestamp;
                     replication_sequence_number = get H.replication_sequence_number;
                     replication_base_url = get H.replication_base_url;
                   });
        !result

let stats_of header blocks w =
  let rows (w : Db.Writer.t) = Db.Writer.rows w in
  {
    header;
    blocks;
    nodes = rows w.nodes;
    node_tags = rows w.node_tags;
    ways = rows w.ways;
    way_nodes = rows w.way_nodes;
    way_tags = rows w.way_tags;
    relations = rows w.relations;
    rel_members = rows w.rel_members;
    rel_tags = rows w.rel_tags;
  }

(* Every block into the writers; with [~check], stops at the first block out of order. *)
let read_blocks ?domains ~check file w =
  Osm_pbf.Reader.with_file file (fun reader ->
      let header = Osm_pbf.Reader.header reader in
      let order = Osm_pbf.Order.create () and blocks = ref 0 in
      (try
         Osm_pbf.Reader.iter ?domains reader (fun b ->
             if check then begin
               Osm_pbf.Order.add order b;
               match Osm_pbf.Order.violation order with
               | Some v -> raise (Unsorted (Osm_pbf.Order.to_string v))
               | None -> ()
             end;
             incr blocks;
             add_block w b);
         List.iter Db.Writer.commit (all w)
       with e ->
         List.iter Db.Writer.abort (all w);
         raise e);
      (header, !blocks))

(* The key each base table is sorted by, as the sort of its staged copy. *)
let sort_keys =
  [
    (Nodes.path, Nodes.def, Exprs.[ Nodes.id ]);
    (Node_tags.path, Node_tags.def, Exprs.[ Node_tags.node; Node_tags.key ]);
    (Ways.path, Ways.def, Exprs.[ Ways.id ]);
    (Way_nodes.path, Way_nodes.def, Exprs.[ Way_nodes.way; Way_nodes.seq ]);
    (Way_tags.path, Way_tags.def, Exprs.[ Way_tags.way; Way_tags.key ]);
    (Relations.path, Relations.def, Exprs.[ Relations.id ]);
    (Rel_members.path, Rel_members.def, Exprs.[ Rel_members.rel; Rel_members.seq ]);
    (Rel_tags.path, Rel_tags.def, Exprs.[ Rel_tags.rel; Rel_tags.key ]);
  ]

(* An unsorted file: every block into staged tables, then each base table written from
   its staged table sorted by the engine (an external sort under the memory budget),
   through writers that verify the declared order and keys. The staged tables are
   dropped in every case. *)
let load_unsorted ?domains db file =
  let drop_staging () =
    List.iter
      (fun (path, _, _) -> if Db.mem db (staged_path path) then Db.drop db (staged_path path))
      sort_keys;
    try Unix.rmdir (Filename.concat (Db.path db) staging) with Unix.Unix_error _ -> ()
  in
  Fun.protect ~finally:drop_staging (fun () ->
      let header, blocks = read_blocks ?domains ~check:false file (create_writers ~staged:true db) in
      let w = create_writers db in
      (try
         List.iter2
           (fun (path, def, keys) (writer : Db.Writer.t) ->
             Db.table db (staged_path path) ~def
             |> Q.scan |> Q.order_by keys
             |> Q.iter_batches (Db.Writer.add_batch writer))
           sort_keys (all w);
         List.iter Db.Writer.commit (all w)
       with
      | Storage_error msg ->
          List.iter Db.Writer.abort (all w);
          raise (Error (Printf.sprintf "%s (not sorted, loaded through a sort): %s" file msg))
      | e ->
          List.iter Db.Writer.abort (all w);
          raise e);
      write_header db header;
      stats_of header blocks w)

let load ?domains db file =
  let w = create_writers db in
  match read_blocks ?domains ~check:true file w with
  | header, blocks ->
      write_header db header;
      stats_of header blocks w
  | exception Unsorted _ -> load_unsorted ?domains db file
