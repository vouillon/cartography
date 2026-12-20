open Engine_buffer
module A = Bigarray.Array1

type kind = Node | Way | Relation
type strings = { data : string; offsets : int32s }
type tags = { offsets : int32s; keys : int32s; values : int32s }
type nodes = { ids : int64s; lons : int32s; lats : int32s; tags : tags }
type ways = { ids : int64s; ref_offsets : int32s; refs : int64s; tags : tags }

type relations = {
  ids : int64s;
  member_offsets : int32s;
  member_ids : int64s;
  member_types : uint8s;
  member_roles : int32s;
  tags : tags;
}

type segment = { kind : kind; first : int; count : int }

type t = {
  strings : strings;
  nodes : nodes;
  ways : ways;
  relations : relations;
  segments : segment array;
}

let node_count b = length b.nodes.ids
let way_count b = length b.ways.ids
let relation_count b = length b.relations.ids
let string_count b = length b.strings.offsets - 1

let string b i =
  let o = b.strings.offsets in
  if i < 0 || i >= length o - 1 then invalid_arg "Block.string";
  let start = Int32.to_int o.{i} in
  String.sub b.strings.data start (Int32.to_int o.{i + 1} - start)

let member_kind = function
  | 0 -> Node
  | 1 -> Way
  | 2 -> Relation
  | _ -> invalid_arg "Block.member_kind"

let kind_name = function
  | Node -> "node"
  | Way -> "way"
  | Relation -> "relation"

(* ------------------------------------------------------------------------ *)
(* Element parsing.

   Decoding makes two passes over the block. Both parse each element's
   fields into a reusable [scratch] record (positions of its packed fields
   and its scalar fields). The first pass validates and counts, so that the
   columns can be allocated with their exact sizes; the second fills them
   using the kernels. *)

(* A packed field: [pos = -1] when absent. *)
type range = { mutable pos : int; mutable len : int }
type element = Dense | Plain_node | Way_elt | Relation_elt

(* Scalar fields: [present] has bit 0 for [id], 1 for [lat], 2 for [lon].
   Options would allocate once per element. *)
type scratch = {
  mutable element : element;
  mutable present : int;
  mutable id : int;
  mutable lat : int;
  mutable lon : int;
  keys : range;
  vals : range;
  refs : range; (* Way refs. *)
  roles : range;
  memids : range;
  types : range;
  dense_ids : range;
  dense_lats : range;
  dense_lons : range;
  keys_vals : range;
}

let range () = { pos = -1; len = 0 }

let scratch () =
  {
    element = Dense;
    present = 0;
    id = 0;
    lat = 0;
    lon = 0;
    keys = range ();
    vals = range ();
    refs = range ();
    roles = range ();
    memids = range ();
    types = range ();
    dense_ids = range ();
    dense_lats = range ();
    dense_lons = range ();
    keys_vals = range ();
  }

let reset sc element =
  sc.element <- element;
  sc.present <- 0;
  sc.keys.pos <- -1;
  sc.vals.pos <- -1;
  sc.refs.pos <- -1;
  sc.roles.pos <- -1;
  sc.memids.pos <- -1;
  sc.types.pos <- -1;
  sc.dense_ids.pos <- -1;
  sc.dense_lats.pos <- -1;
  sc.dense_lons.pos <- -1;
  sc.keys_vals.pos <- -1

let packed (c : Wire.cursor) k r =
  if Wire.wire_type k <> Wire.wt_length_delimited then
    Wire.unsupported "field %d: repeated field not packed" (Wire.field_number k);
  if r.pos >= 0 then
    Wire.unsupported "packed field %d occurs twice" (Wire.field_number k);
  let p = Wire.length_delimited c in
  r.pos <- p;
  r.len <- c.pos - p

let id_bit = 1
let lat_bit = 2
let lon_bit = 4

let scalar (c : Wire.cursor) sc k bit read =
  Wire.expect k Wire.wt_varint;
  sc.present <- sc.present lor bit;
  read c

(* The fields of each message, as numbered in osmformat.proto. *)
let parse_element c sc element =
  reset sc element;
  while not (Wire.at_end c) do
    let k = Wire.key c in
    match (element, Wire.field_number k) with
    | Dense, 1 -> packed c k sc.dense_ids
    | Dense, 8 -> packed c k sc.dense_lats
    | Dense, 9 -> packed c k sc.dense_lons
    | Dense, 10 -> packed c k sc.keys_vals
    | Plain_node, 1 -> sc.id <- scalar c sc k id_bit Wire.sint
    | Plain_node, 8 -> sc.lat <- scalar c sc k lat_bit Wire.sint
    | Plain_node, 9 -> sc.lon <- scalar c sc k lon_bit Wire.sint
    | (Way_elt | Relation_elt), 1 -> sc.id <- scalar c sc k id_bit Wire.varint
    | (Plain_node | Way_elt | Relation_elt), 2 -> packed c k sc.keys
    | (Plain_node | Way_elt | Relation_elt), 3 -> packed c k sc.vals
    | Way_elt, 8 -> packed c k sc.refs
    | Relation_elt, 8 -> packed c k sc.roles
    | Relation_elt, 9 -> packed c k sc.memids
    | Relation_elt, 10 -> packed c k sc.types
    | _ -> Wire.skip c k
  done

(* ------------------------------------------------------------------------ *)
(* Pass 1: validation and counts. *)

type way_scratch = { mutable way_buf : int64s; stats : int64s }

let way_scratch_key =
  Domain.DLS.new_key (fun () ->
      { way_buf = create int64 (8192 * 7); stats = create int64 3 })

(* Parsed elements recorded during Pass 1 so Pass 2 never re-parses the protobuf stream. *)
type parsed_node =
  | P_dense of {
      ids_pos : int;
      ids_len : int;
      lats_pos : int;
      lats_len : int;
      lons_pos : int;
      lons_len : int;
      kv_pos : int;
      kv_len : int;
    }
  | P_plain_node of {
      id : int;
      lat : int;
      lon : int;
      k_pos : int;
      k_len : int;
      v_pos : int;
      v_len : int;
    }

type parsed_rel = {
  id : int;
  k_pos : int;
  k_len : int;
  v_pos : int;
  v_len : int;
  roles_pos : int;
  roles_len : int;
  memids_pos : int;
  memids_len : int;
  types_pos : int;
  types_len : int;
}

type counts = {
  mutable nodes : int;
  mutable node_tags : int;
  mutable ways : int;
  mutable way_refs : int;
  mutable way_tags : int;
  mutable relations : int;
  mutable members : int;
  mutable relation_tags : int;
  (* Recorded parsed elements (Pass 1 -> Pass 2). Ways use a flat int64 buffer
     of 7 int64s per way: [id; k_pos; k_len; v_pos; v_len; r_pos; r_len]. *)
  mutable node_elts : parsed_node list;
  mutable way_buf : int64s;
  mutable rel_elts : parsed_rel list;
  (* Completed segments, most recent first, and the current one. *)
  mutable segments : segment list;
  mutable seg_kind : kind;
  mutable seg_first : int;
  mutable seg_count : int;
}

let count s r =
  if r.pos < 0 then 0 else Wire.packed_count s ~pos:r.pos ~len:r.len

let required sc bit what =
  if sc.present land bit = 0 then
    Wire.malformed "%s: missing required field" what

let kind_of_element = function
  | Dense | Plain_node -> Node
  | Way_elt -> Way
  | Relation_elt -> Relation

let grow_way_buf n min_ways =
  let cur_cap = A.dim n.way_buf / 7 in
  let cap' = ref (max 512 cur_cap) in
  while !cap' < min_ways do
    cap' := !cap' * 2
  done;
  let a = create int64 (!cap' * 7) in
  if n.ways > 0 then
    A.blit (A.sub n.way_buf 0 (n.ways * 7)) (A.sub a 0 (n.ways * 7));
  n.way_buf <- a

let push_way n (sc : scratch) =
  let idx = n.ways * 7 in
  let cap = A.dim n.way_buf in
  if idx + 7 > cap then grow_way_buf n (n.ways + 1);
  let a = n.way_buf in
  A.unsafe_set a idx (Int64.of_int sc.id);
  A.unsafe_set a (idx + 1) (Int64.of_int sc.keys.pos);
  A.unsafe_set a (idx + 2) (Int64.of_int sc.keys.len);
  A.unsafe_set a (idx + 3) (Int64.of_int sc.vals.pos);
  A.unsafe_set a (idx + 4) (Int64.of_int sc.vals.len);
  A.unsafe_set a (idx + 5) (Int64.of_int sc.refs.pos);
  A.unsafe_set a (idx + 6) (Int64.of_int sc.refs.len)

let close_segment n =
  if n.seg_count > 0 then
    n.segments <-
      { kind = n.seg_kind; first = n.seg_first; count = n.seg_count }
      :: n.segments

let kind_equal a b =
  match (a, b) with
  | Node, Node | Way, Way | Relation, Relation -> true
  | _ -> false

let record_segment n kind elements =
  if elements > 0 then
    if n.seg_count > 0 && kind_equal n.seg_kind kind then
      n.seg_count <- n.seg_count + elements
    else begin
      close_segment n;
      n.seg_kind <- kind;
      (* Index of the first new element in its kind's columns. *)
      n.seg_first <-
        (match kind with
          | Node -> n.nodes
          | Way -> n.ways
          | Relation -> n.relations)
        - elements;
      n.seg_count <- elements
    end

let tag_count s sc what =
  let n = count s sc.keys in
  if count s sc.vals <> n then
    Wire.malformed "%s: %d keys but %d values" what n (count s sc.vals);
  n

let count_element s n sc =
  let elements =
    match sc.element with
    | Dense ->
        let k = count s sc.dense_ids in
        if count s sc.dense_lats <> k || count s sc.dense_lons <> k then
          Wire.malformed "dense nodes: %d ids, %d lats, %d lons" k
            (count s sc.dense_lats) (count s sc.dense_lons);
        let t =
          if sc.keys_vals.pos < 0 then 0
          else
            let m = count s sc.keys_vals in
            if m < k || (m - k) land 1 <> 0 then
              Wire.malformed
                "dense nodes: keys_vals has %d entries for %d nodes" m k;
            (m - k) / 2
        in
        n.node_elts <-
          P_dense
            {
              ids_pos = sc.dense_ids.pos;
              ids_len = sc.dense_ids.len;
              lats_pos = sc.dense_lats.pos;
              lats_len = sc.dense_lats.len;
              lons_pos = sc.dense_lons.pos;
              lons_len = sc.dense_lons.len;
              kv_pos = sc.keys_vals.pos;
              kv_len = sc.keys_vals.len;
            }
          :: n.node_elts;
        n.nodes <- n.nodes + k;
        n.node_tags <- n.node_tags + t;
        k
    | Plain_node ->
        required sc id_bit "node id";
        required sc lat_bit "node lat";
        required sc lon_bit "node lon";
        let nt = tag_count s sc "node" in
        n.node_elts <-
          P_plain_node
            {
              id = sc.id;
              lat = sc.lat;
              lon = sc.lon;
              k_pos = sc.keys.pos;
              k_len = sc.keys.len;
              v_pos = sc.vals.pos;
              v_len = sc.vals.len;
            }
          :: n.node_elts;
        n.nodes <- n.nodes + 1;
        n.node_tags <- n.node_tags + nt;
        1
    | Way_elt ->
        required sc id_bit "way id";
        let wt = tag_count s sc "way" in
        let wr = count s sc.refs in
        push_way n sc;
        n.ways <- n.ways + 1;
        n.way_tags <- n.way_tags + wt;
        n.way_refs <- n.way_refs + wr;
        1
    | Relation_elt ->
        required sc id_bit "relation id";
        let m = count s sc.memids in
        if count s sc.roles <> m || count s sc.types <> m then
          Wire.malformed "relation: %d roles, %d member ids, %d types"
            (count s sc.roles) m (count s sc.types);
        let rt = tag_count s sc "relation" in
        n.rel_elts <-
          {
            id = sc.id;
            k_pos = sc.keys.pos;
            k_len = sc.keys.len;
            v_pos = sc.vals.pos;
            v_len = sc.vals.len;
            roles_pos = sc.roles.pos;
            roles_len = sc.roles.len;
            memids_pos = sc.memids.pos;
            memids_len = sc.memids.len;
            types_pos = sc.types.pos;
            types_len = sc.types.len;
          }
          :: n.rel_elts;
        n.relations <- n.relations + 1;
        n.relation_tags <- n.relation_tags + rt;
        n.members <- n.members + m;
        1
  in
  record_segment n (kind_of_element sc.element) elements

(* Scans all groups in file order, using the batched Rust Way scanner for pure-Way
   groups and falling back to the element-by-element OCaml parser otherwise. *)
let scan_groups s groups sc n stats =
  let elt_c = Wire.cursor ~pos:0 ~len:0 s in
  List.iter
    (fun (gpos, glen) ->
      let rec try_way_group () =
        let r =
          Engine_kernels.Active.pbf_scan_way_group s ~pos:gpos ~len:glen
            ~way_buf:n.way_buf ~way_off:n.ways ~stats
        in
        if r > 0 then begin
          let cur_cap = A.dim n.way_buf / 7 in
          grow_way_buf n (max (n.ways + 1) (cur_cap * 2));
          try_way_group ()
        end
        else r
      in
      if glen > 0 && try_way_group () = 0 then begin
        let nw = Int64.to_int (A.unsafe_get stats 0) in
        let nt = Int64.to_int (A.unsafe_get stats 1) in
        let nr = Int64.to_int (A.unsafe_get stats 2) in
        n.ways <- n.ways + nw;
        n.way_tags <- n.way_tags + nt;
        n.way_refs <- n.way_refs + nr;
        record_segment n Way nw
      end
      else begin
        let c = Wire.cursor ~pos:gpos ~len:glen s in
        while not (Wire.at_end c) do
          let k = Wire.key c in
          let element =
            match Wire.field_number k with
            | 1 -> Some Plain_node
            | 2 -> Some Dense
            | 3 -> Some Way_elt
            | 4 -> Some Relation_elt
            | _ -> None
          in
          match element with
          | None -> Wire.skip c k
          | Some e ->
              Wire.expect k Wire.wt_length_delimited;
              let pos = Wire.length_delimited c in
              Wire.reset elt_c ~pos ~len:(c.pos - pos);
              parse_element elt_c sc e;
              count_element s n sc
        done
      end)
    groups

(* ------------------------------------------------------------------------ *)
(* Pass 2: filling the columns directly from Pass 1's parsed records. *)

let tags_create ~elements ~tags =
  {
    offsets = create int32 (elements + 1);
    keys = create int32 tags;
    values = create int32 tags;
  }

type fill = {
  b : t;
  nstrings : int;
  granularity : int;
  lat_offset : int;
  lon_offset : int;
  (* Next free index in each column. *)
  mutable node : int;
  mutable node_tag : int;
  mutable way : int;
  mutable way_ref : int;
  mutable way_tag : int;
  mutable relation : int;
  mutable member : int;
  mutable relation_tag : int;
}

let string_ids_range s f ~pos ~len dst ~dst_pos =
  if pos < 0 then 0
  else Kernels.string_ids s ~pos ~len dst ~dst_pos ~strings:f.nstrings

let delta_zigzag_range s ~pos ~len dst ~dst_pos =
  if pos < 0 then 0 else Kernels.delta_zigzag s ~pos ~len dst ~dst_pos

let fill_tags_range s f (tags : tags) i t ~k_pos ~k_len ~v_pos ~v_len =
  A.unsafe_set tags.offsets i (Int32.of_int t);
  let n = string_ids_range s f ~pos:k_pos ~len:k_len tags.keys ~dst_pos:t in
  ignore (string_ids_range s f ~pos:v_pos ~len:v_len tags.values ~dst_pos:t);
  n

let fill_node s f = function
  | P_dense
      {
        ids_pos;
        ids_len;
        lats_pos;
        lats_len;
        lons_pos;
        lons_len;
        kv_pos;
        kv_len;
      } ->
      let nodes = f.b.nodes and first = f.node in
      let k =
        delta_zigzag_range s ~pos:ids_pos ~len:ids_len nodes.ids ~dst_pos:first
      in
      if k > 0 then begin
        ignore
          (Kernels.delta_coords s ~pos:lats_pos ~len:lats_len nodes.lats
             ~dst_pos:first ~offset:f.lat_offset ~granularity:f.granularity);
        ignore
          (Kernels.delta_coords s ~pos:lons_pos ~len:lons_len nodes.lons
             ~dst_pos:first ~offset:f.lon_offset ~granularity:f.granularity)
      end;
      let t =
        if kv_pos < 0 then begin
          for i = first to first + k - 1 do
            A.unsafe_set nodes.tags.offsets i (Int32.of_int f.node_tag)
          done;
          0
        end
        else
          Kernels.dense_tags s ~pos:kv_pos ~len:kv_len ~nodes:k
            ~offsets:nodes.tags.offsets ~offsets_pos:first ~keys:nodes.tags.keys
            ~values:nodes.tags.values ~tags_pos:f.node_tag ~strings:f.nstrings
      in
      f.node <- first + k;
      f.node_tag <- f.node_tag + t
  | P_plain_node { id; lat; lon; k_pos; k_len; v_pos; v_len } ->
      let nodes = f.b.nodes and i = f.node in
      let g = f.granularity in
      A.unsafe_set nodes.ids i (Int64.of_int id);
      A.unsafe_set nodes.lats i
        (Kernels.coord ~offset:f.lat_offset ~granularity:g lat);
      A.unsafe_set nodes.lons i
        (Kernels.coord ~offset:f.lon_offset ~granularity:g lon);
      f.node_tag <-
        f.node_tag
        + fill_tags_range s f nodes.tags i f.node_tag ~k_pos ~k_len ~v_pos
            ~v_len;
      f.node <- i + 1

let fill_ways s f (way_buf : int64s) n_ways stats =
  let ways = f.b.ways in
  if
    Engine_kernels.Active.pbf_fill_ways s ~way_buf ~n_ways ~nstrings:f.nstrings
      ~ids:ways.ids ~ref_offsets:ways.ref_offsets ~refs:ways.refs
      ~tag_offsets:ways.tags.offsets ~tag_keys:ways.tags.keys
      ~tag_vals:ways.tags.values ~totals:stats
    = 0
  then begin
    f.way <- n_ways;
    f.way_ref <- Int64.to_int (A.unsafe_get stats 0);
    f.way_tag <- Int64.to_int (A.unsafe_get stats 1)
  end
  else begin
    for i = 0 to n_ways - 1 do
      let idx = i * 7 in
      let id = Int64.to_int (A.unsafe_get way_buf idx) in
      let k_pos = Int64.to_int (A.unsafe_get way_buf (idx + 1)) in
      let k_len = Int64.to_int (A.unsafe_get way_buf (idx + 2)) in
      let v_pos = Int64.to_int (A.unsafe_get way_buf (idx + 3)) in
      let v_len = Int64.to_int (A.unsafe_get way_buf (idx + 4)) in
      let r_pos = Int64.to_int (A.unsafe_get way_buf (idx + 5)) in
      let r_len = Int64.to_int (A.unsafe_get way_buf (idx + 6)) in
      A.unsafe_set ways.ids i (Int64.of_int id);
      A.unsafe_set ways.ref_offsets i (Int32.of_int f.way_ref);
      f.way_ref <-
        f.way_ref
        + delta_zigzag_range s ~pos:r_pos ~len:r_len ways.refs
            ~dst_pos:f.way_ref;
      f.way_tag <-
        f.way_tag
        + fill_tags_range s f ways.tags i f.way_tag ~k_pos ~k_len ~v_pos ~v_len
    done;
    f.way <- n_ways
  end

let fill_rel s f (r : parsed_rel) =
  let rels = f.b.relations and i = f.relation in
  let m = f.member in
  A.unsafe_set rels.ids i (Int64.of_int r.id);
  A.unsafe_set rels.member_offsets i (Int32.of_int m);
  let n =
    delta_zigzag_range s ~pos:r.memids_pos ~len:r.memids_len rels.member_ids
      ~dst_pos:m
  in
  if n > 0 then begin
    ignore
      (Kernels.member_types s ~pos:r.types_pos ~len:r.types_len
         rels.member_types ~dst_pos:m);
    ignore
      (string_ids_range s f ~pos:r.roles_pos ~len:r.roles_len rels.member_roles
         ~dst_pos:m)
  end;
  f.member <- m + n;
  f.relation_tag <-
    f.relation_tag
    + fill_tags_range s f rels.tags i f.relation_tag ~k_pos:r.k_pos
        ~k_len:r.k_len ~v_pos:r.v_pos ~v_len:r.v_len;
  f.relation <- i + 1

(* ------------------------------------------------------------------------ *)
(* Block level. *)

let decode_strings s ~pos ~len =
  let c = Wire.cursor ~pos ~len s in
  let n = ref 0 and total = ref 0 in
  while not (Wire.at_end c) do
    let k = Wire.key c in
    if Wire.field_number k = 1 then begin
      Wire.expect k Wire.wt_length_delimited;
      let p = Wire.length_delimited c in
      incr n;
      total := !total + (c.pos - p)
    end
    else Wire.skip c k
  done;
  let data = Bytes.create !total and offsets = create int32 (!n + 1) in
  let c = Wire.cursor ~pos ~len s in
  let i = ref 0 and o = ref 0 in
  while not (Wire.at_end c) do
    let k = Wire.key c in
    if Wire.field_number k = 1 then begin
      let p = Wire.length_delimited c in
      A.set offsets !i (Int32.of_int !o);
      Bytes.blit_string s p data !o (c.pos - p);
      o := !o + (c.pos - p);
      incr i
    end
    else Wire.skip c k
  done;
  A.set offsets !n (Int32.of_int !o);
  { data = Bytes.unsafe_to_string data; offsets }

let decode s =
  let c = Wire.cursor s in
  let stringtable = ref None and groups = ref [] in
  let granularity = ref 100 and lat_offset = ref 0 and lon_offset = ref 0 in
  while not (Wire.at_end c) do
    let k = Wire.key c in
    match Wire.field_number k with
    | 1 ->
        Wire.expect k Wire.wt_length_delimited;
        let p = Wire.length_delimited c in
        stringtable := Some (p, c.pos - p)
    | 2 ->
        Wire.expect k Wire.wt_length_delimited;
        let p = Wire.length_delimited c in
        groups := (p, c.pos - p) :: !groups
    | 17 ->
        Wire.expect k Wire.wt_varint;
        granularity := Wire.varint c
    | 19 ->
        Wire.expect k Wire.wt_varint;
        lat_offset := Wire.varint c
    | 20 ->
        Wire.expect k Wire.wt_varint;
        lon_offset := Wire.varint c
    | _ -> Wire.skip c k
  done;
  let groups = List.rev !groups in
  let strings =
    match !stringtable with
    | Some (pos, len) -> decode_strings s ~pos ~len
    | None -> Wire.malformed "primitive block without string table"
  in
  (* granularity is an int32: a negative value would be a 10-byte varint,
     hence a huge one here. *)
  if !granularity <= 0 || !granularity > 0x7fff_ffff then
    Wire.malformed "granularity %d" !granularity;
  let max_offset = 1 lsl 60 in
  if abs !lat_offset > max_offset || abs !lon_offset > max_offset then
    Wire.malformed "coordinate offset out of range";
  (* Pass 1. *)
  let ws = Domain.DLS.get way_scratch_key in
  let sc = scratch () in
  let n =
    {
      nodes = 0;
      node_tags = 0;
      ways = 0;
      way_refs = 0;
      way_tags = 0;
      relations = 0;
      members = 0;
      relation_tags = 0;
      node_elts = [];
      way_buf = ws.way_buf;
      rel_elts = [];
      segments = [];
      seg_kind = Node;
      seg_first = 0;
      seg_count = 0;
    }
  in
  scan_groups s groups sc n ws.stats;
  close_segment n;
  (* Pass 2. *)
  let b =
    {
      strings;
      nodes =
        {
          ids = create int64 n.nodes;
          lons = create int32 n.nodes;
          lats = create int32 n.nodes;
          tags = tags_create ~elements:n.nodes ~tags:n.node_tags;
        };
      ways =
        {
          ids = create int64 n.ways;
          ref_offsets = create int32 (n.ways + 1);
          refs = create int64 n.way_refs;
          tags = tags_create ~elements:n.ways ~tags:n.way_tags;
        };
      relations =
        {
          ids = create int64 n.relations;
          member_offsets = create int32 (n.relations + 1);
          member_ids = create int64 n.members;
          member_types = create uint8 n.members;
          member_roles = create int32 n.members;
          tags = tags_create ~elements:n.relations ~tags:n.relation_tags;
        };
      segments = Array.of_list (List.rev n.segments);
    }
  in
  let f =
    {
      b;
      nstrings = length strings.offsets - 1;
      granularity = !granularity;
      lat_offset = !lat_offset;
      lon_offset = !lon_offset;
      node = 0;
      node_tag = 0;
      way = 0;
      way_ref = 0;
      way_tag = 0;
      relation = 0;
      member = 0;
      relation_tag = 0;
    }
  in
  if not (List.is_empty n.node_elts) then
    List.iter (fill_node s f) (List.rev n.node_elts);
  if n.ways > 0 then fill_ways s f n.way_buf n.ways ws.stats;
  if A.dim n.way_buf > A.dim ws.way_buf && A.dim n.way_buf <= 32768 * 7 then
    ws.way_buf <- n.way_buf;
  if not (List.is_empty n.rel_elts) then
    List.iter (fill_rel s f) (List.rev n.rel_elts);
  A.set b.nodes.tags.offsets n.nodes (Int32.of_int f.node_tag);
  A.set b.ways.ref_offsets n.ways (Int32.of_int f.way_ref);
  A.set b.ways.tags.offsets n.ways (Int32.of_int f.way_tag);
  A.set b.relations.member_offsets n.relations (Int32.of_int f.member);
  A.set b.relations.tags.offsets n.relations (Int32.of_int f.relation_tag);
  assert (
    f.node = n.nodes && f.node_tag = n.node_tags && f.way = n.ways
    && f.way_ref = n.way_refs && f.way_tag = n.way_tags
    && f.relation = n.relations && f.member = n.members
    && f.relation_tag = n.relation_tags);
  b
