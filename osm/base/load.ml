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

(* Zero-allocation lexicographical comparison of two packed PBF strings. *)
let compare_packed (data : string) (offs : B.int32s) a b =
  let sa = int32 offs a in
  let la = int32 offs (a + 1) - sa in
  let sb = int32 offs b in
  let lb = int32 offs (b + 1) - sb in
  let m = if la <= lb then la else lb in
  let i = ref 0 in
  while
    !i < m
    && Char.equal
         (String.unsafe_get data (sa + !i))
         (String.unsafe_get data (sb + !i))
  do
    incr i
  done;
  if !i = m then Int.compare la lb
  else
    Char.compare
      (String.unsafe_get data (sa + !i))
      (String.unsafe_get data (sb + !i))

let equal_packed (data : string) (offs : B.int32s) a b =
  let sa = int32 offs a in
  let la = int32 offs (a + 1) - sa in
  let sb = int32 offs b in
  let lb = int32 offs (b + 1) - sb in
  if la <> lb then false
  else begin
    let i = ref 0 in
    while
      !i < la
      && Char.equal
           (String.unsafe_get data (sa + !i))
           (String.unsafe_get data (sb + !i))
    do
      incr i
    done;
    !i = la
  end

(* Per-domain scratch for [tags]: avoids per-block [ranks] array allocation. *)
type tag_scratch = { mutable ranks : int array; mutable uniq : int array }

let tag_scratch_dls =
  Domain.DLS.new_key (fun () ->
      { ranks = Array.make 256 (-1); uniq = Array.make 64 0 })

(* Tags, sorted by key within each element (tag order carries no meaning in
   OSM; sorting gives the tables the order (owner, key)). Computes dense sorted
   ranks over only the distinct key IDs present in this block directly on the
   packed PBF string table (zero OCaml string allocations), then sorts [t.keys]
   and [t.values] in place by integer rank. *)
let tags dict (b : Block.t) ids (t : Block.tags) =
  let owner = owner_only ids t.offsets in
  let total = A.dim owner in
  if total = 0 then
    (Column.ints owner, Column.strings dict t.keys, Column.strings dict t.values)
  else begin
    let ns = Block.string_count b in
    let sdata = b.strings.data and soffs = b.strings.offsets in
    let sc = Domain.DLS.get tag_scratch_dls in
    let ranks =
      if Array.length sc.ranks >= ns then sc.ranks
      else if ns <= 131_072 then begin
        let a = Array.make (max ns (2 * Array.length sc.ranks)) (-1) in
        sc.ranks <- a;
        a
      end
      else Array.make ns (-1)
    in
    let nk = ref 0 in
    let keys = t.keys and vals = t.values in
    for k = 0 to total - 1 do
      let kid = int32 keys k in
      if Array.unsafe_get ranks kid < 0 then begin
        Array.unsafe_set ranks kid 0;
        let c = !nk in
        let u = sc.uniq in
        if c = Array.length u then begin
          let u' = Array.make (2 * c) 0 in
          Array.blit u 0 u' 0 c;
          sc.uniq <- u'
        end;
        Array.unsafe_set sc.uniq c kid;
        nk := c + 1
      end
    done;
    let nk = !nk in
    let sorted = Array.sub sc.uniq 0 nk in
    Array.sort (fun a b -> compare_packed sdata soffs a b) sorted;
    if nk > 0 then begin
      let r = ref 0 in
      let prev = ref (Array.unsafe_get sorted 0) in
      Array.unsafe_set ranks !prev 0;
      for i = 1 to nk - 1 do
        let id = Array.unsafe_get sorted i in
        if not (equal_packed sdata soffs id !prev) then begin
          incr r;
          prev := id
        end;
        Array.unsafe_set ranks id !r
      done
    end;
    let n = A.dim t.offsets - 1 in
    for i = 0 to n - 1 do
      let lo = int32 t.offsets i and hi = int32 t.offsets (i + 1) in
      let len = hi - lo in
      if len = 2 then begin
        let k0 = A.unsafe_get keys lo and k1 = A.unsafe_get keys (lo + 1) in
        if
          Array.unsafe_get ranks (Int32.to_int k0)
          > Array.unsafe_get ranks (Int32.to_int k1)
        then begin
          A.unsafe_set keys lo k1;
          A.unsafe_set keys (lo + 1) k0;
          let v0 = A.unsafe_get vals lo in
          A.unsafe_set vals lo (A.unsafe_get vals (lo + 1));
          A.unsafe_set vals (lo + 1) v0
        end
      end
      else if len > 2 then
        for a = lo + 1 to hi - 1 do
          let ka = A.unsafe_get keys a in
          let ra = Array.unsafe_get ranks (Int32.to_int ka) in
          let kprev = A.unsafe_get keys (a - 1) in
          if Array.unsafe_get ranks (Int32.to_int kprev) > ra then begin
            let va = A.unsafe_get vals a in
            A.unsafe_set keys a kprev;
            A.unsafe_set vals a (A.unsafe_get vals (a - 1));
            let j = ref (a - 2) in
            while
              !j >= lo
              && Array.unsafe_get ranks (Int32.to_int (A.unsafe_get keys !j))
                 > ra
            do
              A.unsafe_set keys (!j + 1) (A.unsafe_get keys !j);
              A.unsafe_set vals (!j + 1) (A.unsafe_get vals !j);
              decr j
            done;
            A.unsafe_set keys (!j + 1) ka;
            A.unsafe_set vals (!j + 1) va
          end
        done
    done;
    for i = 0 to nk - 1 do
      Array.unsafe_set ranks (Array.unsafe_get sorted i) (-1)
    done;
    (Column.ints owner, Column.strings dict keys, Column.strings dict vals)
  end

let member_types = Column.dictionary [| "node"; "way"; "relation" |]
let empty_dict = Column.dictionary [||]

type prepared = {
  block : Block.t;
  p_nodes : (Table.values list * Table.values list) option;
  p_ways : (Table.values list * Table.values list * Table.values list) option;
  p_relations :
    (Table.values list * Table.values list * Table.values list) option;
}

let prepare_block ?pre_intern (b : Block.t) =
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
  { block = b; p_nodes; p_ways; p_relations }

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
   When running with multiple domains, offloads all string-bearing table writes
   ([node_tags], [way_tags], [rel_members], [rel_tags]) to one dedicated FIFO writer
   domain so dictionary interning and tag table encoding overlap with PBF reading,
   decoding, and the int-only tables ([nodes], [ways], [way_nodes], [relations]) without
   head-of-line blocking behind the PBF decode pool queue. *)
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
      (* Reserve 1 domain from the pool budget for the dedicated string-writer lane when
         [d] already saturates the machine's cores so total active OCaml domains stay at
         [d] (avoiding [d + 1] STW barrier oversubscription). *)
      let prev_pool_domains = Engine_pool.Pool.domains () in
      let pool_d =
        if use_pool && d >= 3 && d >= Domain.recommended_domain_count () then
          d - 1
        else d
      in
      if use_pool && pool_d <> prev_pool_domains then
        Engine_pool.Pool.set_domains pool_d;
      Fun.protect
        ~finally:(fun () ->
          if use_pool && Engine_pool.Pool.domains () <> prev_pool_domains then
            Engine_pool.Pool.set_domains prev_pool_domains)
        (fun () ->
          let str_lock = Mutex.create () in
          let str_not_empty = Condition.create () in
          let str_not_full = Condition.create () in
          let str_queue : (unit -> unit) Queue.t = Queue.create () in
          let str_cap = max 16 (2 * d) in
          let str_done = ref false in
          let str_err : (exn * Printexc.raw_backtrace) option ref = ref None in
          let str_worker () =
            let rec loop () =
              Mutex.lock str_lock;
              while Queue.is_empty str_queue && not !str_done do
                Condition.wait str_not_empty str_lock
              done;
              if Queue.is_empty str_queue then Mutex.unlock str_lock
              else begin
                let job = Queue.pop str_queue in
                Condition.signal str_not_full;
                Mutex.unlock str_lock;
                (try job ()
                 with e ->
                   let bt = Printexc.get_raw_backtrace () in
                   Mutex.protect str_lock (fun () ->
                       if Option.is_none !str_err then str_err := Some (e, bt);
                       str_done := true;
                       Queue.clear str_queue;
                       Condition.broadcast str_not_full));
                loop ()
              end
            in
            loop ()
          in
          let str_dom =
            if use_pool then Some (Domain.spawn str_worker) else None
          in
          let push_str job =
            Mutex.lock str_lock;
            while
              Queue.length str_queue >= str_cap && Option.is_none !str_err
            do
              Condition.wait str_not_full str_lock
            done;
            match !str_err with
            | Some (e, bt) ->
                Mutex.unlock str_lock;
                Printexc.raise_with_backtrace e bt
            | None ->
                Queue.push job str_queue;
                Condition.signal str_not_empty;
                Mutex.unlock str_lock
          in
          let finish_str ~abort =
            match str_dom with
            | None -> ()
            | Some dom -> (
                Mutex.protect str_lock (fun () ->
                    str_done := true;
                    if abort then Queue.clear str_queue;
                    Condition.broadcast str_not_empty;
                    Condition.broadcast str_not_full);
                Domain.join dom;
                if not abort then
                  match !str_err with
                  | None -> ()
                  | Some (e, bt) -> Printexc.raise_with_backtrace e bt)
          in
          let write_overlapped (p : prepared) =
            (match p.p_nodes with
            | None -> ()
            | Some (ns, nts) ->
                push_str (fun () -> Db.Writer.add w.node_tags nts);
                Db.Writer.add w.nodes ns);
            (match p.p_ways with
            | None -> ()
            | Some (ws, wns, wts) ->
                push_str (fun () -> Db.Writer.add w.way_tags wts);
                Db.Writer.add w.ways ws;
                Db.Writer.add w.way_nodes wns);
            match p.p_relations with
            | None -> ()
            | Some (rs, rms, rts) ->
                push_str (fun () ->
                    Db.Writer.add w.rel_members rms;
                    Db.Writer.add w.rel_tags rts);
                Db.Writer.add w.relations rs
          in
          let consume (p : prepared) =
            if check then begin
              Osm_pbf.Order.add order p.block;
              match Osm_pbf.Order.violation order with
              | Some v -> raise (Unsorted (Osm_pbf.Order.to_string v))
              | None -> ()
            end;
            incr blocks;
            if use_pool then write_overlapped p else write_prepared w p
          in
          try
            if use_pool then begin
              let pre_intern = Db.pre_intern db in
              (try
                 Osm_pbf.Reader.map_with
                   ~window:((2 * pool_d) + 2)
                   ~async:Engine_pool.Pool.async ~await:Engine_pool.Pool.await
                   reader (prepare_block ~pre_intern) consume
               with e ->
                 let bt = Printexc.get_raw_backtrace () in
                 finish_str ~abort:true;
                 Printexc.raise_with_backtrace e bt);
              finish_str ~abort:false
            end
            else if d > 1 then
              Osm_pbf.Reader.iter ~domains:d reader (fun b ->
                  consume (prepare_block b))
            else
              Osm_pbf.Reader.iter ~domains:1 reader (fun b ->
                  consume (prepare_block b));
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
   through writers that verify the declared order and keys. The staged tables are
   dropped in every case. *)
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
        read_blocks ?domains ~db ~check:false file (create_writers ~staged:true db)
      in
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
          raise
            (Error
               (Printf.sprintf "%s (not sorted, loaded through a sort): %s" file
                  msg))
      | e ->
          List.iter Db.Writer.abort (all w);
          raise e);
      write_header db header;
      stats_of header blocks w)

let load ?domains db file =
  Config.set_memory_budget (Config.memory_budget ());
  let w = create_writers db in
  match read_blocks ?domains ~db ~check:true file w with
  | header, blocks ->
      write_header db header;
      stats_of header blocks w
  | exception Unsorted _ -> load_unsorted ?domains db file
