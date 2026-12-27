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

let create_writers ?(staged = false) ?(trusted_order = false) db =
  let created = ref [] in
  let w ~sorted_by ?unique path def =
    let w =
      if staged then Db.Writer.create db (staged_path path) def
      else Db.Writer.create ~sorted_by ?unique ~trusted_order db path def
    in
    created := w :: !created;
    w
  in
  try
    {
      nodes =
        w ~sorted_by:[ Nodes.id ] ~unique:[ Nodes.id ] Nodes.path Nodes.def;
      node_tags =
        w
          ~sorted_by:[ Node_tags.node; Node_tags.key ]
          Node_tags.path Node_tags.def;
      ways = w ~sorted_by:[ Ways.id ] ~unique:[ Ways.id ] Ways.path Ways.def;
      way_nodes =
        w
          ~sorted_by:[ Way_nodes.way; Way_nodes.seq ]
          ~unique:[ Way_nodes.way; Way_nodes.seq ]
          Way_nodes.path Way_nodes.def;
      way_tags =
        w ~sorted_by:[ Way_tags.way; Way_tags.key ] Way_tags.path Way_tags.def;
      relations =
        w ~sorted_by:[ Relations.id ] ~unique:[ Relations.id ] Relations.path
          Relations.def;
      rel_members =
        w
          ~sorted_by:[ Rel_members.rel; Rel_members.seq ]
          ~unique:[ Rel_members.rel; Rel_members.seq ]
          Rel_members.path Rel_members.def;
      rel_tags =
        w ~sorted_by:[ Rel_tags.rel; Rel_tags.key ] Rel_tags.path Rel_tags.def;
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
  let owner = B.create B.int64 total and seq = B.create B.int32 total in
  if n > 0 && total > 0 then
    Engine_kernels.Active.expand_owners_seq ~ids ~offsets ~n ~owner ~seq;
  (owner, seq)

let owner_only (ids : B.int64s) (offsets : B.int32s) =
  let n = A.dim offsets - 1 in
  let total = if n < 0 then 0 else int32 offsets n in
  let owner = B.create B.int64 total in
  if n > 0 && total > 0 then
    Engine_kernels.Active.expand_owners ~ids ~offsets ~n ~owner;
  owner

(* Tags, sorted by key within each element (tag order carries no meaning in
   OSM; sorting gives the tables the order (owner, key)). Computes dense sorted
   ranks over only the distinct key IDs present in this block directly on the
   packed PBF string table (zero OCaml string allocations), then sorts [t.keys]
   and [t.values] in place by integer rank. *)
let tags dict (b : Block.t) ids (t : Block.tags) =
  let owner = owner_only ids t.offsets in
  let total = A.dim owner in
  if total > 1 then
    Engine_kernels.Active.pbf_sort_tags ~sdata:b.strings.data
      ~soffs:b.strings.offsets ~ns:(Block.string_count b) ~offsets:t.offsets
      ~keys:t.keys ~vals:t.values;
  (Column.ints owner, Column.strings dict t.keys, Column.strings dict t.values)

let member_types = Column.dictionary [| "node"; "way"; "relation" |]
let empty_dict = Column.dictionary [||]

type prepared = {
  order_check : Osm_pbf.Order.block_check option;
  p_nodes : (Table.values list * Table.values list) option;
  p_ways : (Table.values list * Table.values list * Table.values list) option;
  p_relations :
    (Table.values list * Table.values list * Table.values list) option;
}

let prepare_block ?pre_intern ~check (b : Block.t) =
  let order_check =
    if check then Some (Osm_pbf.Order.check_block b) else None
  in
  let has_strings =
    A.dim b.nodes.tags.keys > 0
    || A.dim b.ways.tags.keys > 0
    || A.dim b.relations.tags.keys > 0
    || A.dim b.relations.member_roles > 0
  in
  let dict =
    if has_strings then begin
      let d = Column.packed_dictionary b.strings.data b.strings.offsets in
      Option.iter (fun f -> f d) pre_intern;
      d
    end
    else empty_dict
  in
  let p_nodes =
    let n = b.nodes in
    if Block.node_count b > 0 then
      let owner, keys, values = tags dict b n.ids n.tags in
      Some
        ( [
            Table.of_column Nodes.id (Column.ints n.ids);
            Table.of_column Nodes.lon (Column.ints_of_int32s n.lons);
            Table.of_column Nodes.lat (Column.ints_of_int32s n.lats);
          ],
          [
            Table.of_column Node_tags.node owner;
            Table.of_column Node_tags.key keys;
            Table.of_column Node_tags.value values;
          ] )
    else None
  in
  let p_ways =
    let wy = b.ways in
    if Block.way_count b > 0 then
      let way, seq = owners wy.ids wy.ref_offsets in
      let refs = B.sub wy.refs ~pos:0 ~len:(A.dim way) in
      let owner, keys, values = tags dict b wy.ids wy.tags in
      Some
        ( [ Table.of_column Ways.id (Column.ints wy.ids) ],
          [
            Table.of_column Way_nodes.way (Column.ints way);
            Table.of_column Way_nodes.seq (Column.ints_of_int32s seq);
            Table.of_column Way_nodes.node (Column.ints refs);
          ],
          [
            Table.of_column Way_tags.way owner;
            Table.of_column Way_tags.key keys;
            Table.of_column Way_tags.value values;
          ] )
    else None
  in
  let p_relations =
    let r = b.relations in
    if Block.relation_count b > 0 then (
      let rel, seq = owners r.ids r.member_offsets in
      let m = A.dim rel in
      let types = B.create B.int32 m in
      for k = 0 to m - 1 do
        A.unsafe_set types k (Int32.of_int (A.unsafe_get r.member_types k))
      done;
      let owner, keys, values = tags dict b r.ids r.tags in
      Some
        ( [ Table.of_column Relations.id (Column.ints r.ids) ],
          [
            Table.of_column Rel_members.rel (Column.ints rel);
            Table.of_column Rel_members.seq (Column.ints_of_int32s seq);
            Table.of_column Rel_members.member_type
              (Column.strings member_types types);
            Table.of_column Rel_members.member
              (Column.ints (B.sub r.member_ids ~pos:0 ~len:m));
            Table.of_column Rel_members.role
              (Column.strings dict (B.sub r.member_roles ~pos:0 ~len:m));
          ],
          [
            Table.of_column Rel_tags.rel owner;
            Table.of_column Rel_tags.key keys;
            Table.of_column Rel_tags.value values;
          ] ))
    else None
  in
  { order_check; p_nodes; p_ways; p_relations }

let write_prepared (w : writers) (p : prepared) =
  (match p.p_nodes with
  | None -> ()
  | Some (ns, nts) ->
      Db.Writer.add w.nodes ns;
      Db.Writer.add w.node_tags nts);
  (match p.p_ways with
  | None -> ()
  | Some (ws, wns, wts) ->
      Db.Writer.add w.ways ws;
      Db.Writer.add w.way_nodes wns;
      Db.Writer.add w.way_tags wts);
  match p.p_relations with
  | None -> ()
  | Some (rs, rms, rts) ->
      Db.Writer.add w.relations rs;
      Db.Writer.add w.rel_members rms;
      Db.Writer.add w.rel_tags rts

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
         Table.values_opt H.replication_sequence_number
           [ h.replication_sequence_number ];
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
              optional_features =
                Option.value ~default:[] (get H.optional_features);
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

(* Every block into the writers; with [~check], stops at the first block out of order.
   When running with multiple domains, offloads both string-bearing table writes
   ([node_tags], [way_tags], [rel_members], [rel_tags]) and int-only table writes
   ([nodes], [ways], [way_nodes], [relations]) to dedicated FIFO writer lanes so
   dictionary interning and row-group disk flushes overlap with PBF reading and
   parallel block decoding without stalling the coordinator. *)
let make_lane ~cap =
  let lock = Mutex.create () in
  let not_empty = Condition.create () in
  let not_full = Condition.create () in
  let queue : (unit -> unit) Queue.t = Queue.create () in
  let done_ = ref false in
  let err : (exn * Printexc.raw_backtrace) option ref = ref None in
  let worker () =
    let rec loop () =
      Mutex.lock lock;
      while Queue.is_empty queue && not !done_ do
        Condition.wait not_empty lock
      done;
      if Queue.is_empty queue then Mutex.unlock lock
      else begin
        let job = Queue.pop queue in
        Condition.signal not_full;
        Mutex.unlock lock;
        (try job ()
         with e ->
           let bt = Printexc.get_raw_backtrace () in
           Mutex.protect lock (fun () ->
               if Option.is_none !err then err := Some (e, bt);
               done_ := true;
               Queue.clear queue;
               Condition.broadcast not_full));
        loop ()
      end
    in
    loop ()
  in
  let dom = Domain.spawn worker in
  let push job =
    Mutex.lock lock;
    while Queue.length queue >= cap && Option.is_none !err do
      Condition.wait not_full lock
    done;
    match !err with
    | Some (e, bt) ->
        Mutex.unlock lock;
        Printexc.raise_with_backtrace e bt
    | None ->
        Queue.push job queue;
        Condition.signal not_empty;
        Mutex.unlock lock
  in
  let finish ~abort =
    Mutex.protect lock (fun () ->
        done_ := true;
        if abort then Queue.clear queue;
        Condition.broadcast not_empty;
        Condition.broadcast not_full);
    Domain.join dom;
    if not abort then
      match !err with
      | None -> ()
      | Some (e, bt) -> Printexc.raise_with_backtrace e bt
  in
  (push, finish)

let read_blocks ?domains ~db ~check file w =
  Osm_pbf.Reader.with_file file (fun reader ->
      let header = Osm_pbf.Reader.header reader in
      let order = Osm_pbf.Order.create () and blocks = ref 0 in
      let d =
        match domains with
        | Some n -> max 1 n
        | None -> max 1 (Engine_pool.Pool.domains ())
      in
      let use_pool = d > 1 && Engine_pool.Pool.parallel () in
      (* Reserve 1-2 domains from the pool budget for the dedicated writer lanes
         when [d] already saturates the machine's cores so total active OCaml
         domains stay close to [d] (avoiding STW barrier oversubscription). *)
      let use_three_lanes = use_pool && d >= 12 in
      let prev_pool_domains = Engine_pool.Pool.domains () in
      let pool_d =
        if use_pool && d >= 3 && d >= Domain.recommended_domain_count () then
          if use_three_lanes then max 2 (d - 3) else d - 1
        else d
      in
      if use_pool && pool_d <> prev_pool_domains then
        Engine_pool.Pool.set_domains pool_d;
      Fun.protect
        ~finally:(fun () ->
          if use_pool && Engine_pool.Pool.domains () <> prev_pool_domains then
            Engine_pool.Pool.set_domains prev_pool_domains)
        (fun () ->
          let lane_cap = max 32 (4 * d) in
          let lanes =
            if use_three_lanes then
              `Three
                ( make_lane ~cap:lane_cap,
                  make_lane ~cap:lane_cap,
                  make_lane ~cap:lane_cap )
            else if use_pool then
              `Two (make_lane ~cap:lane_cap, make_lane ~cap:lane_cap)
            else `None
          in
          let finish_lanes ~abort =
            let finish_list fs =
              let first_err = ref None in
              List.iter
                (fun finish ->
                  try finish ~abort
                  with e ->
                    if Option.is_none !first_err then
                      first_err := Some (e, Printexc.get_raw_backtrace ()))
                fs;
              if not abort then
                match !first_err with
                | None -> ()
                | Some (e, bt) -> Printexc.raise_with_backtrace e bt
            in
            match lanes with
            | `None -> ()
            | `Two ((_, finish_int), (_, finish_str)) ->
                finish_list [ finish_int; finish_str ]
            | `Three ((_, finish_ent), (_, finish_mem), (_, finish_str)) ->
                finish_list [ finish_ent; finish_mem; finish_str ]
          in
          let write_two push_int push_str (p : prepared) =
            (match p.p_nodes with
            | None -> ()
            | Some (ns, nts) ->
                push_str (fun () -> Db.Writer.add w.node_tags nts);
                push_int (fun () -> Db.Writer.add w.nodes ns));
            (match p.p_ways with
            | None -> ()
            | Some (ws, wns, wts) ->
                push_str (fun () -> Db.Writer.add w.way_tags wts);
                push_int (fun () ->
                    Db.Writer.add w.ways ws;
                    Db.Writer.add w.way_nodes wns));
            match p.p_relations with
            | None -> ()
            | Some (rs, rms, rts) ->
                push_str (fun () ->
                    Db.Writer.add w.rel_members rms;
                    Db.Writer.add w.rel_tags rts);
                push_int (fun () -> Db.Writer.add w.relations rs)
          in
          let write_three push_ent push_mem push_str (p : prepared) =
            (match p.p_nodes with
            | None -> ()
            | Some (ns, nts) ->
                push_str (fun () -> Db.Writer.add w.node_tags nts);
                push_ent (fun () -> Db.Writer.add w.nodes ns));
            (match p.p_ways with
            | None -> ()
            | Some (ws, wns, wts) ->
                push_str (fun () -> Db.Writer.add w.way_tags wts);
                push_mem (fun () -> Db.Writer.add w.way_nodes wns);
                push_ent (fun () -> Db.Writer.add w.ways ws));
            match p.p_relations with
            | None -> ()
            | Some (rs, rms, rts) ->
                push_str (fun () ->
                    Db.Writer.add w.rel_members rms;
                    Db.Writer.add w.rel_tags rts);
                push_ent (fun () -> Db.Writer.add w.relations rs)
          in
          let consume (p : prepared) =
            (match p.order_check with
            | Some oc -> (
                Osm_pbf.Order.add_checked order oc;
                match Osm_pbf.Order.violation order with
                | Some v -> raise (Unsorted (Osm_pbf.Order.to_string v))
                | None -> ())
            | None -> ());
            incr blocks;
            match lanes with
            | `Three ((push_ent, _), (push_mem, _), (push_str, _)) ->
                write_three push_ent push_mem push_str p
            | `Two ((push_int, _), (push_str, _)) ->
                write_two push_int push_str p
            | `None -> write_prepared w p
          in
          try
            if use_pool then begin
              let pre_intern = Db.pre_intern db in
              (try
                 Osm_pbf.Reader.map_with
                   ~window:(max 32 (4 * pool_d))
                   ~async:Engine_pool.Pool.async ~await:Engine_pool.Pool.await
                   reader
                   (prepare_block ~pre_intern ~check)
                   consume
               with e ->
                 let bt = Printexc.get_raw_backtrace () in
                 finish_lanes ~abort:true;
                 Printexc.raise_with_backtrace e bt);
              finish_lanes ~abort:false
            end
            else if d > 1 then
              Osm_pbf.Reader.iter ~domains:d reader (fun b ->
                  consume (prepare_block ~check b))
            else
              Osm_pbf.Reader.iter ~domains:1 reader (fun b ->
                  consume (prepare_block ~check b));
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
    ( Rel_members.path,
      Rel_members.def,
      Exprs.[ Rel_members.rel; Rel_members.seq ] );
    (Rel_tags.path, Rel_tags.def, Exprs.[ Rel_tags.rel; Rel_tags.key ]);
  ]

(* An unsorted file: every block into staged tables, then each base table written from
   its staged table sorted by the engine (an external sort under the memory budget),
   through writers that verify the declared order and keys. Each staged table is released
   and dropped immediately after its final sorted table commits to halve peak disk usage. *)
let load_unsorted ?domains db file =
  let drop_staging () =
    List.iter
      (fun (path, _, _) ->
        if Db.mem db (staged_path path) then Db.drop db (staged_path path))
      sort_keys;
    try Unix.rmdir (Filename.concat (Db.path db) staging)
    with Unix.Unix_error _ -> ()
  in
  Fun.protect ~finally:drop_staging (fun () ->
      let header, blocks =
        read_blocks ?domains ~db ~check:false file
          (create_writers ~staged:true db)
      in
      let sort_one ~sorted_by ?unique path def keys =
        let writer =
          Db.Writer.create ~sorted_by ?unique ~trusted_order:false db path def
        in
        let sp = staged_path path in
        let staged_tbl = Db.table db sp ~def in
        (try
           Q.scan staged_tbl |> Q.order_by keys
           |> Q.iter_batches (Db.Writer.add_batch writer);
           Db.Writer.commit writer
         with
        | Storage_error msg ->
            Table.release staged_tbl;
            Db.Writer.abort writer;
            raise
              (Error
                 (Printf.sprintf "%s (not sorted, loaded through a sort): %s"
                    file msg))
        | e ->
            Table.release staged_tbl;
            Db.Writer.abort writer;
            raise e);
        Table.release staged_tbl;
        if Db.mem db sp then Db.drop db sp;
        Db.Writer.rows writer
      in
      let nodes =
        sort_one ~sorted_by:[ Nodes.id ] ~unique:[ Nodes.id ] Nodes.path
          Nodes.def
          Exprs.[ Nodes.id ]
      in
      let node_tags =
        sort_one
          ~sorted_by:[ Node_tags.node; Node_tags.key ]
          Node_tags.path Node_tags.def
          Exprs.[ Node_tags.node; Node_tags.key ]
      in
      let ways =
        sort_one ~sorted_by:[ Ways.id ] ~unique:[ Ways.id ] Ways.path Ways.def
          Exprs.[ Ways.id ]
      in
      let way_nodes =
        sort_one
          ~sorted_by:[ Way_nodes.way; Way_nodes.seq ]
          ~unique:[ Way_nodes.way; Way_nodes.seq ]
          Way_nodes.path Way_nodes.def
          Exprs.[ Way_nodes.way; Way_nodes.seq ]
      in
      let way_tags =
        sort_one
          ~sorted_by:[ Way_tags.way; Way_tags.key ]
          Way_tags.path Way_tags.def
          Exprs.[ Way_tags.way; Way_tags.key ]
      in
      let relations =
        sort_one ~sorted_by:[ Relations.id ] ~unique:[ Relations.id ]
          Relations.path Relations.def
          Exprs.[ Relations.id ]
      in
      let rel_members =
        sort_one
          ~sorted_by:[ Rel_members.rel; Rel_members.seq ]
          ~unique:[ Rel_members.rel; Rel_members.seq ]
          Rel_members.path Rel_members.def
          Exprs.[ Rel_members.rel; Rel_members.seq ]
      in
      let rel_tags =
        sort_one
          ~sorted_by:[ Rel_tags.rel; Rel_tags.key ]
          Rel_tags.path Rel_tags.def
          Exprs.[ Rel_tags.rel; Rel_tags.key ]
      in
      write_header db header;
      {
        header;
        blocks;
        nodes;
        node_tags;
        ways;
        way_nodes;
        way_tags;
        relations;
        rel_members;
        rel_tags;
      })

let load ?domains db file =
  Config.set_memory_budget (Config.memory_budget ());
  let w = create_writers ~trusted_order:true db in
  match read_blocks ?domains ~db ~check:true file w with
  | header, blocks ->
      write_header db header;
      stats_of header blocks w
  | exception Unsorted _ -> load_unsorted ?domains db file
