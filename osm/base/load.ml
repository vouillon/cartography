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

let create_writers db =
  let created = ref [] in
  let w ~sorted_by ?unique path def =
    let w = Db.Writer.create ~sorted_by ?unique db path def in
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

let load ?domains db file =
  Osm_pbf.Reader.with_file file (fun reader ->
      let header = Osm_pbf.Reader.header reader in
      let w = create_writers db in
      let order = Osm_pbf.Order.create () and blocks = ref 0 in
      (try
         Osm_pbf.Reader.iter ?domains reader (fun b ->
             Osm_pbf.Order.add order b;
             (match Osm_pbf.Order.violation order with
             | Some v ->
                 raise
                   (Error
                      (Printf.sprintf
                         "%s is not sorted by type then id (%s); loading an unsorted \
                          file needs the external sort of milestone M4 (sort it first \
                          with `osmium sort`)"
                         file (Osm_pbf.Order.to_string v)))
             | None -> ());
             incr blocks;
             add_block w b);
         List.iter Db.Writer.commit (all w)
       with e ->
         List.iter Db.Writer.abort (all w);
         raise e);
      let rows (w : Db.Writer.t) = Db.Writer.rows w in
      {
        header;
        blocks = !blocks;
        nodes = rows w.nodes;
        node_tags = rows w.node_tags;
        ways = rows w.ways;
        way_nodes = rows w.way_nodes;
        way_tags = rows w.way_tags;
        relations = rows w.relations;
        rel_members = rows w.rel_members;
        rel_tags = rows w.rel_tags;
      })
