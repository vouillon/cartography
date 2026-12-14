(* A minimal OSM PBF writer, for tests only.

   Written from osmformat.proto / fileformat.proto. It covers what the
   decoder must handle: raw and zlib blobs, DenseNodes (with or without
   keys_vals and DenseInfo), plain Nodes, Ways, Relations, non-default
   granularity and offsets, metadata to skip and unknown fields. *)

(* ------------------------------------------------------------------------ *)
(* Protobuf encoding *)

let varint b v =
  (* [v] is taken as a 64-bit two's complement value: negative ints are
     encoded in 10 bytes, as int64 fields are. *)
  let v = ref (Int64.of_int v) in
  let continue = ref true in
  while !continue do
    let low = Int64.to_int (Int64.logand !v 0x7fL) in
    v := Int64.shift_right_logical !v 7;
    if !v = 0L then begin
      Buffer.add_char b (Char.chr low);
      continue := false
    end
    else Buffer.add_char b (Char.chr (low lor 0x80))
  done

let varint_string v =
  let b = Buffer.create 10 in
  varint b v;
  Buffer.contents b

let zigzag v = (v lsl 1) lxor (v asr 62)
let key b field wt = varint b ((field lsl 3) lor wt)

let field_varint b field v =
  key b field 0;
  varint b v

let field_sint b field v = field_varint b field (zigzag v)

let field_bytes b field s =
  key b field 2;
  varint b (String.length s);
  Buffer.add_string b s

let field_fixed32 b field v =
  key b field 5;
  Buffer.add_int32_le b (Int32.of_int v)

let field_fixed64 b field v =
  key b field 1;
  Buffer.add_int64_le b v

let message f =
  let b = Buffer.create 64 in
  f b;
  Buffer.contents b

let packed b field values =
  field_bytes b field (message (fun m -> List.iter (varint m) values))

let deltas l =
  let rec go prev = function [] -> [] | x :: r -> (x - prev) :: go x r in
  go 0 l

let packed_delta b field values =
  packed b field (List.map zigzag (deltas values))

(* ------------------------------------------------------------------------ *)
(* Model *)

type tags = (string * string) list

(* [lat] and [lon] are raw values, in units of [granularity] nanodegrees
   before the block offsets are added. *)
type node = { nid : int; lat : int; lon : int; ntags : tags }
type way = { wid : int; refs : int list; wtags : tags }
type member = { mtype : int; mref : int; role : string }
type relation = { rid : int; members : member list; rtags : tags }

type group =
  | Dense of node list
  | Nodes of node list
  | Ways of way list
  | Relations of relation list

type compression = Raw | Zlib

type block = {
  granularity : int;
  lat_offset : int;
  lon_offset : int;
  groups : group list;
  metadata : bool;  (** Add Info / DenseInfo and other fields to skip. *)
  compression : compression;
}

type header = {
  required : string list;
  optional : string list;
  bbox : (int * int * int * int) option;
  program : string option;
}

let default_header =
  {
    required = [ "OsmSchema-V0.6"; "DenseNodes" ];
    optional = [ "Sort.Type_then_ID" ];
    bbox = Some (-1_800_000_000, 1_800_000_000, 900_000_000, -900_000_000);
    program = Some "pbf_encoder";
  }

(* ------------------------------------------------------------------------ *)
(* Blocks *)

(* String table: index 0 is reserved (the DenseNodes delimiter) and blank.
   Strings get indices from 1, including "" when used in a tag; an empty
   role uses index 0, to exercise it. *)
let string_table groups =
  let tbl = Hashtbl.create 16 and l = ref [] and n = ref 1 in
  let add s =
    if not (Hashtbl.mem tbl s) then begin
      Hashtbl.add tbl s !n;
      incr n;
      l := s :: !l
    end
  in
  let add_tags =
    List.iter (fun (k, v) ->
        add k;
        add v)
  in
  List.iter
    (function
      | Dense ns | Nodes ns -> List.iter (fun n -> add_tags n.ntags) ns
      | Ways ws -> List.iter (fun w -> add_tags w.wtags) ws
      | Relations rs ->
          List.iter
            (fun r ->
              add_tags r.rtags;
              List.iter (fun m -> if m.role <> "" then add m.role) r.members)
            rs)
    groups;
  ( "" :: List.rev !l,
    fun s ->
      if s = "" && not (Hashtbl.mem tbl "") then 0 else Hashtbl.find tbl s )

let info b metadata =
  if metadata then
    field_bytes b 4
      (message (fun m ->
           field_varint m 1 3;
           field_varint m 2 1_600_000_000;
           field_varint m 3 12345;
           field_varint m 4 42;
           field_varint m 5 0))

let tag_fields b sid tags =
  if tags <> [] then begin
    packed b 2 (List.map (fun (k, _) -> sid k) tags);
    packed b 3 (List.map (fun (_, v) -> sid v) tags)
  end

let dense b sid metadata nodes =
  let m = Buffer.create 256 in
  packed_delta m 1 (List.map (fun n -> n.nid) nodes);
  if metadata then
    field_bytes m 5
      (message (fun d ->
           packed d 1 (List.map (fun _ -> 1) nodes);
           packed_delta d 2 (List.map (fun _ -> 1_500_000_000) nodes);
           packed_delta d 3 (List.map (fun _ -> 7) nodes)));
  packed_delta m 8 (List.map (fun n -> n.lat) nodes);
  packed_delta m 9 (List.map (fun n -> n.lon) nodes);
  (* keys_vals may be omitted when no node has tags; written anyway (all
     zeros) when [metadata], to exercise both forms. *)
  if metadata || List.exists (fun n -> n.ntags <> []) nodes then
    packed m 10
      (List.concat_map
         (fun n ->
           List.concat_map (fun (k, v) -> [ sid k; sid v ]) n.ntags @ [ 0 ])
         nodes);
  field_bytes b 2 (Buffer.contents m)

let plain_node b sid metadata n =
  field_bytes b 1
    (message (fun m ->
         field_sint m 1 n.nid;
         tag_fields m sid n.ntags;
         info m metadata;
         field_sint m 8 n.lat;
         field_sint m 9 n.lon))

let way b sid metadata w =
  field_bytes b 3
    (message (fun m ->
         field_varint m 1 w.wid;
         tag_fields m sid w.wtags;
         info m metadata;
         if w.refs <> [] then packed_delta m 8 w.refs;
         if metadata then field_varint m 15 99 (* unknown field *)))

let relation b sid metadata r =
  field_bytes b 4
    (message (fun m ->
         field_varint m 1 r.rid;
         tag_fields m sid r.rtags;
         info m metadata;
         if r.members <> [] then begin
           packed m 8 (List.map (fun x -> sid x.role) r.members);
           packed_delta m 9 (List.map (fun x -> x.mref) r.members);
           packed m 10 (List.map (fun x -> x.mtype) r.members)
         end))

let encode_block blk =
  let strings, sid = string_table blk.groups in
  message (fun b ->
      if blk.metadata then field_fixed32 b 99 7;
      field_bytes b 1 (message (fun m -> List.iter (field_bytes m 1) strings));
      List.iter
        (fun g ->
          field_bytes b 2
            (message (fun m ->
                 match g with
                 | Dense ns -> dense m sid blk.metadata ns
                 | Nodes ns -> List.iter (plain_node m sid blk.metadata) ns
                 | Ways ws -> List.iter (way m sid blk.metadata) ws
                 | Relations rs -> List.iter (relation m sid blk.metadata) rs)))
        blk.groups;
      if blk.granularity <> 100 then field_varint b 17 blk.granularity;
      if blk.metadata then field_varint b 18 1000;
      if blk.lat_offset <> 0 then field_varint b 19 blk.lat_offset;
      if blk.lon_offset <> 0 then field_varint b 20 blk.lon_offset;
      if blk.metadata then field_fixed64 b 98 0x1234L)

let encode_header h =
  message (fun b ->
      Option.iter
        (fun (l, r, t, bo) ->
          field_bytes b 1
            (message (fun m ->
                 field_sint m 1 l;
                 field_sint m 2 r;
                 field_sint m 3 t;
                 field_sint m 4 bo)))
        h.bbox;
      List.iter (field_bytes b 4) h.required;
      List.iter (field_bytes b 5) h.optional;
      Option.iter (field_bytes b 16) h.program)

(* ------------------------------------------------------------------------ *)
(* Blobs and files *)

let deflate s =
  let zs = Zlib.deflate_init 6 true in
  let len = String.length s in
  let out = Bytes.create (len + (len / 10) + 64) in
  let finished, used_in, used_out =
    Zlib.deflate_string zs s 0 len out 0 (Bytes.length out) Zlib.Z_FINISH
  in
  Zlib.deflate_end zs;
  assert (finished && used_in = len);
  Bytes.sub_string out 0 used_out

(* A serialised Blob. [`Field n] stores the payload as-is under field [n],
   e.g. 4 for lzma. *)
let blob ?(compression = Zlib) payload =
  message (fun b ->
      match compression with
      | Raw -> field_bytes b 1 payload
      | Zlib ->
          field_varint b 2 (String.length payload);
          field_bytes b 3 (deflate payload))

let blob_with_field field payload =
  message (fun b ->
      field_varint b 2 (String.length payload);
      field_bytes b field payload)

let frame kind data =
  let h =
    message (fun b ->
        field_bytes b 1 kind;
        field_varint b 3 (String.length data))
  in
  let b = Buffer.create (String.length data + 32) in
  Buffer.add_int32_be b (Int32.of_int (String.length h));
  Buffer.add_string b h;
  Buffer.add_string b data;
  Buffer.contents b

let encode_file ?(header = default_header) blocks =
  String.concat ""
    (frame "OSMHeader" (blob (encode_header header))
    :: List.map
         (fun blk ->
           frame "OSMData"
             (blob ~compression:blk.compression (encode_block blk)))
         blocks)

let write_file path contents =
  Out_channel.with_open_bin path (fun oc ->
      Out_channel.output_string oc contents)

(* ------------------------------------------------------------------------ *)
(* Expected decoding *)

type element =
  | N of int * int * int * tags  (** id, lon, lat (1e-7 degrees), tags *)
  | W of int * int list * tags
  | R of int * (int * int * string) list * tags

let coord offset granularity raw =
  let nano = offset + (granularity * raw) in
  assert (nano mod 100 = 0);
  nano / 100

let expected blk =
  List.concat_map
    (function
      | Dense ns | Nodes ns ->
          List.map
            (fun n ->
              N
                ( n.nid,
                  coord blk.lon_offset blk.granularity n.lon,
                  coord blk.lat_offset blk.granularity n.lat,
                  n.ntags ))
            ns
      | Ways ws -> List.map (fun w -> W (w.wid, w.refs, w.wtags)) ws
      | Relations rs ->
          List.map
            (fun r ->
              R
                ( r.rid,
                  List.map (fun m -> (m.mtype, m.mref, m.role)) r.members,
                  r.rtags ))
            rs)
    blk.groups
