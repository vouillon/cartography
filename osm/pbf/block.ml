open Engine_buffer
module A = Bigarray.Array1

type kind = Node | Way | Relation
type strings = { data : string; offsets : int32s }
type tags = { offsets : int32s; keys : int32s; values : int32s }
type nodes = { ids : int64s; lons : int32s; lats : int32s; tags : tags }

type ways = {
  ids : int64s;
  ref_offsets : int32s;
  refs : int64s;
  tags : tags;
}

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

let kind_name = function Node -> "node" | Way -> "way" | Relation -> "relation"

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
  refs : range;  (* Way refs. *)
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
let parse_element s ~pos ~len sc element =
  reset sc element;
  let c = Wire.cursor ~pos ~len s in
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

(* Calls [f] on each element of the groups, in file order. *)
let iter_elements s groups sc f =
  List.iter
    (fun (gpos, glen) ->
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
            parse_element s ~pos ~len:(c.pos - pos) sc e;
            f sc
      done)
    groups

let count s r = if r.pos < 0 then 0 else Wire.packed_count s ~pos:r.pos ~len:r.len

let required sc bit what =
  if sc.present land bit = 0 then
    Wire.malformed "%s: missing required field" what

let kind_of_element = function
  | Dense | Plain_node -> Node
  | Way_elt -> Way
  | Relation_elt -> Relation

(* ------------------------------------------------------------------------ *)
(* Pass 1: validation and counts. *)

type counts = {
  mutable nodes : int;
  mutable node_tags : int;
  mutable ways : int;
  mutable way_refs : int;
  mutable way_tags : int;
  mutable relations : int;
  mutable members : int;
  mutable relation_tags : int;
  (* Completed segments, most recent first, and the current one. *)
  mutable segments : segment list;
  mutable seg_kind : kind;
  mutable seg_first : int;
  mutable seg_count : int;
}

let close_segment n =
  if n.seg_count > 0 then
    n.segments <-
      { kind = n.seg_kind; first = n.seg_first; count = n.seg_count }
      :: n.segments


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
              Wire.malformed "dense nodes: keys_vals has %d entries for %d nodes"
                m k;
            (m - k) / 2
        in
        n.nodes <- n.nodes + k;
        n.node_tags <- n.node_tags + t;
        k
    | Plain_node ->
        required sc id_bit "node id";
        required sc lat_bit "node lat";
        required sc lon_bit "node lon";
        n.nodes <- n.nodes + 1;
        n.node_tags <- n.node_tags + tag_count s sc "node";
        1
    | Way_elt ->
        required sc id_bit "way id";
        n.ways <- n.ways + 1;
        n.way_tags <- n.way_tags + tag_count s sc "way";
        n.way_refs <- n.way_refs + count s sc.refs;
        1
    | Relation_elt ->
        required sc id_bit "relation id";
        let m = count s sc.memids in
        if count s sc.roles <> m || count s sc.types <> m then
          Wire.malformed "relation: %d roles, %d member ids, %d types"
            (count s sc.roles) m (count s sc.types);
        n.relations <- n.relations + 1;
        n.relation_tags <- n.relation_tags + tag_count s sc "relation";
        n.members <- n.members + m;
        1
  in
  let kind_equal a b =
    match (a, b) with Node, Node | Way, Way | Relation, Relation -> true | _ -> false
  in
  let kind = kind_of_element sc.element in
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

(* ------------------------------------------------------------------------ *)
(* Pass 2: filling the columns. *)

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

(* Plain tags of element [i]: keys and values from [sc], starting at [t];
   returns the number of tags. *)
(* Kernel calls on a field that may be absent (then empty). Pass 1 has
   checked that the fields decoded together have equal counts. *)
let string_ids s f r dst ~dst_pos =
  if r.pos < 0 then 0
  else
    Kernels.string_ids s ~pos:r.pos ~len:r.len dst ~dst_pos ~strings:f.nstrings

let delta_zigzag s r dst ~dst_pos =
  if r.pos < 0 then 0 else Kernels.delta_zigzag s ~pos:r.pos ~len:r.len dst ~dst_pos

let fill_tags s f (tags : tags) i t sc =
  A.set tags.offsets i (Int32.of_int t);
  let n = string_ids s f sc.keys tags.keys ~dst_pos:t in
  ignore (string_ids s f sc.vals tags.values ~dst_pos:t);
  n

let fill_element s f sc =
  let b = f.b in
  match sc.element with
  | Dense ->
      let nodes = b.nodes and first = f.node in
      let k = delta_zigzag s sc.dense_ids nodes.ids ~dst_pos:first in
      if k > 0 then begin
        ignore
          (Kernels.delta_coords s ~pos:sc.dense_lats.pos ~len:sc.dense_lats.len
             nodes.lats ~dst_pos:first ~offset:f.lat_offset
             ~granularity:f.granularity);
        ignore
          (Kernels.delta_coords s ~pos:sc.dense_lons.pos ~len:sc.dense_lons.len
             nodes.lons ~dst_pos:first ~offset:f.lon_offset
             ~granularity:f.granularity)
      end;
      let t =
        if sc.keys_vals.pos < 0 then begin
          for i = first to first + k - 1 do
            A.set nodes.tags.offsets i (Int32.of_int f.node_tag)
          done;
          0
        end
        else
          Kernels.dense_tags s ~pos:sc.keys_vals.pos ~len:sc.keys_vals.len
            ~nodes:k ~offsets:nodes.tags.offsets ~offsets_pos:first
            ~keys:nodes.tags.keys ~values:nodes.tags.values
            ~tags_pos:f.node_tag ~strings:f.nstrings
      in
      f.node <- first + k;
      f.node_tag <- f.node_tag + t
  | Plain_node ->
      let nodes = b.nodes and i = f.node in
      let g = f.granularity in
      A.set nodes.ids i (Int64.of_int sc.id);
      A.set nodes.lats i (Kernels.coord ~offset:f.lat_offset ~granularity:g sc.lat);
      A.set nodes.lons i (Kernels.coord ~offset:f.lon_offset ~granularity:g sc.lon);
      f.node_tag <- f.node_tag + fill_tags s f nodes.tags i f.node_tag sc;
      f.node <- i + 1
  | Way_elt ->
      let ways = b.ways and i = f.way in
      A.set ways.ids i (Int64.of_int sc.id);
      A.set ways.ref_offsets i (Int32.of_int f.way_ref);
      f.way_ref <- f.way_ref + delta_zigzag s sc.refs ways.refs ~dst_pos:f.way_ref;
      f.way_tag <- f.way_tag + fill_tags s f ways.tags i f.way_tag sc;
      f.way <- i + 1
  | Relation_elt ->
      let rels = b.relations and i = f.relation in
      let m = f.member in
      A.set rels.ids i (Int64.of_int sc.id);
      A.set rels.member_offsets i (Int32.of_int m);
      let n = delta_zigzag s sc.memids rels.member_ids ~dst_pos:m in
      if n > 0 then begin
        ignore
          (Kernels.member_types s ~pos:sc.types.pos ~len:sc.types.len
             rels.member_types ~dst_pos:m);
        ignore (string_ids s f sc.roles rels.member_roles ~dst_pos:m)
      end;
      f.member <- m + n;
      f.relation_tag <-
        f.relation_tag + fill_tags s f rels.tags i f.relation_tag sc;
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
      segments = [];
      seg_kind = Node;
      seg_first = 0;
      seg_count = 0;
    }
  in
  iter_elements s groups sc (count_element s n);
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
  iter_elements s groups sc (fill_element s f);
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
