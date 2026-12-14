(* pbf_stats: statistics and checksums of an .osm.pbf file.

   The output, except the lines starting with "time.", is the format of the
   independent oracle test/pbf/oracle.py, and is compared with it.

   Checksums: XOR and wrapping 64-bit sum of the signed values; tag
   checksums are the wrapping sum of crc32(key ^ "\000" ^ value) per tag,
   role checksums the sum of crc32(role) per member. Coordinates are in
   units of 1e-7 degrees. *)

open Osm_pbf

(* min / max / xor / wrapping sum. Sums are int64 (native ints wrap at 63
   bits). *)
type acc = {
  mutable n : int;
  mutable min : int;
  mutable max : int;
  mutable xor : int;
  mutable sum : int64;
}

let acc () = { n = 0; min = max_int; max = min_int; xor = 0; sum = 0L }

let add_column a (col : (int64, _, _) Bigarray.Array1.t) first len =
  let mn = ref a.min and mx = ref a.max and x = ref a.xor and s = ref a.sum in
  for i = first to first + len - 1 do
    let v = col.{i} in
    let iv = Int64.to_int v in
    if iv < !mn then mn := iv;
    if iv > !mx then mx := iv;
    x := !x lxor iv;
    s := Int64.add !s v
  done;
  a.n <- a.n + len;
  a.min <- !mn;
  a.max <- !mx;
  a.xor <- !x;
  a.sum <- !s

let add_int32_column a (col : (int32, _, _) Bigarray.Array1.t) =
  let mn = ref a.min and mx = ref a.max and x = ref a.xor and s = ref a.sum in
  for i = 0 to Bigarray.Array1.dim col - 1 do
    let iv = Int32.to_int col.{i} in
    if iv < !mn then mn := iv;
    if iv > !mx then mx := iv;
    x := !x lxor iv;
    s := Int64.add !s (Int64.of_int iv)
  done;
  a.n <- a.n + Bigarray.Array1.dim col;
  a.min <- !mn;
  a.max <- !mx;
  a.xor <- !x;
  a.sum <- !s

type kind_stats = {
  ids : acc;
  mutable tagged : int;
  mutable tags : int;
  mutable tag_crc : int64;
}

let kind_stats () = { ids = acc (); tagged = 0; tags = 0; tag_crc = 0L }
let unsigned_crc c = Int64.logand (Int64.of_int32 c) 0xffff_ffffL

let crc_range o1 o2 =
  let off = Int32.to_int o1 in
  (off, Int32.to_int o2 - off)

let add_tags k (b : Block.t) (tags : Block.tags) =
  let data = b.strings.data and so = b.strings.offsets in
  let n = Bigarray.Array1.dim tags.offsets - 1 in
  for i = 0 to n - 1 do
    if tags.offsets.{i + 1} > tags.offsets.{i} then k.tagged <- k.tagged + 1
  done;
  let nt = Bigarray.Array1.dim tags.keys in
  k.tags <- k.tags + nt;
  for t = 0 to nt - 1 do
    let key = Int32.to_int tags.keys.{t} and v = Int32.to_int tags.values.{t} in
    let ko, kl = crc_range so.{key} so.{key + 1} in
    let vo, vl = crc_range so.{v} so.{v + 1} in
    let c = Zlib.update_crc_string 0l data ko kl in
    let c = Zlib.update_crc_string c "\000" 0 1 in
    let c = Zlib.update_crc_string c data vo vl in
    k.tag_crc <- Int64.add k.tag_crc (unsigned_crc c)
  done

type stats = {
  mutable blocks : int;
  nodes : kind_stats;
  ways : kind_stats;
  relations : kind_stats;
  lon : acc;
  lat : acc;
  refs : acc;
  members : acc;
  member_kinds : int array;
  mutable role_crc : int64;
  order : Order.t;
}

let add_block st (b : Block.t) =
  st.blocks <- st.blocks + 1;
  Order.add st.order b;
  let n = Block.node_count b in
  add_column st.nodes.ids b.nodes.ids 0 n;
  add_int32_column st.lon b.nodes.lons;
  add_int32_column st.lat b.nodes.lats;
  add_tags st.nodes b b.nodes.tags;
  add_column st.ways.ids b.ways.ids 0 (Block.way_count b);
  add_column st.refs b.ways.refs 0 (Bigarray.Array1.dim b.ways.refs);
  add_tags st.ways b b.ways.tags;
  let r = b.relations in
  add_column st.relations.ids r.ids 0 (Block.relation_count b);
  let m = Bigarray.Array1.dim r.member_ids in
  add_column st.members r.member_ids 0 m;
  let so = b.strings.offsets in
  for i = 0 to m - 1 do
    let t = r.member_types.{i} in
    st.member_kinds.(t) <- st.member_kinds.(t) + 1;
    let role = Int32.to_int r.member_roles.{i} in
    let o, l = crc_range so.{role} so.{role + 1} in
    st.role_crc <-
      Int64.add st.role_crc
        (unsigned_crc (Zlib.update_crc_string 0l b.strings.data o l))
  done;
  add_tags st.relations b r.tags

let print_stats (h : Header.t) st =
  let p fmt = Printf.printf (fmt ^^ "\n") in
  let opt_int a v = if a.n = 0 then "none" else string_of_int v in
  p "header.required_features: %s" (String.concat " " h.required_features);
  p "header.optional_features: %s" (String.concat " " h.optional_features);
  p "header.sort_type_then_id: %s"
    (if Header.sorted_type_then_id h then "yes" else "no");
  p "header.bbox: %s"
    (match h.bbox with
    | None -> "none"
    | Some b -> Printf.sprintf "%d %d %d %d" b.left b.right b.top b.bottom);
  p "header.writing_program: %s"
    (Option.value ~default:"none" h.writing_program);
  p "blocks: %d" st.blocks;
  let kind name k =
    p "%s.count: %d" name k.ids.n;
    p "%s.tagged: %d" name k.tagged;
    p "%s.tags: %d" name k.tags;
    p "%s.tags_crc_sum: %Ld" name k.tag_crc;
    p "%s.id_min: %s" name (opt_int k.ids k.ids.min);
    p "%s.id_max: %s" name (opt_int k.ids k.ids.max);
    p "%s.id_xor: %Ld" name (Int64.of_int k.ids.xor);
    p "%s.id_sum: %Ld" name k.ids.sum
  in
  let coord name a =
    p "nodes.%s_min: %s" name (opt_int a a.min);
    p "nodes.%s_max: %s" name (opt_int a a.max);
    p "nodes.%s_xor: %Ld" name (Int64.of_int a.xor);
    p "nodes.%s_sum: %Ld" name a.sum
  in
  kind "nodes" st.nodes;
  coord "lon" st.lon;
  coord "lat" st.lat;
  kind "ways" st.ways;
  p "ways.refs: %d" st.refs.n;
  p "ways.refs_xor: %Ld" (Int64.of_int st.refs.xor);
  p "ways.refs_sum: %Ld" st.refs.sum;
  kind "relations" st.relations;
  p "relations.members: %d" st.members.n;
  p "relations.members.node: %d" st.member_kinds.(0);
  p "relations.members.way: %d" st.member_kinds.(1);
  p "relations.members.relation: %d" st.member_kinds.(2);
  p "relations.members_xor: %Ld" (Int64.of_int st.members.xor);
  p "relations.members_sum: %Ld" st.members.sum;
  p "relations.roles_crc_sum: %Ld" st.role_crc;
  p "order: %s"
    (match Order.violation st.order with
    | None -> "ok"
    | Some v -> Order.to_string v)

let () =
  let domains = ref (Reader.default_domains ()) in
  let window = ref None in
  let mode = ref "stats" in
  let file = ref None in
  let spec =
    Arg.align
      [
        ( "-domains",
          Arg.Set_int domains,
          "N decoding domains (default: cores - 1)" );
        ( "-window",
          Arg.Int (fun w -> window := Some w),
          "N blobs read ahead (default: 2 * domains + 2)" );
        ( "-mode",
          Arg.Symbol
            ([ "stats"; "decode"; "inflate"; "read" ], fun m -> mode := m),
          " what to time: stats (default: decode and compute the statistics), \
           decode (read, inflate and decode only), inflate (read and inflate, \
           in the calling domain), read (read the blobs)" );
      ]
  in
  let usage = "Usage: pbf_stats [-domains N] [-mode M] FILE.osm.pbf" in
  Arg.parse spec (fun f -> file := Some f) usage;
  let file =
    match !file with
    | Some f -> f
    | None ->
        prerr_endline usage;
        exit 2
  in
  let t0 = Unix.gettimeofday () in
  let st =
    {
      blocks = 0;
      nodes = kind_stats ();
      ways = kind_stats ();
      relations = kind_stats ();
      lon = acc ();
      lat = acc ();
      refs = acc ();
      members = acc ();
      member_kinds = [| 0; 0; 0 |];
      role_crc = 0L;
      order = Order.create ();
    }
  in
  let blobs = ref 0 and bytes = ref 0 in
  let header =
    try
      Reader.with_file file (fun r ->
          (match !mode with
          | "stats" ->
              Reader.iter ~domains:!domains ?window:!window r (add_block st)
          | "decode" ->
              Reader.iter ~domains:!domains ?window:!window r (fun _ ->
                  incr blobs)
          | _ ->
              (* Bypasses Reader: blobs straight from the file layer. *)
              In_channel.with_open_bin file (fun ic ->
                  ignore (File.read_header ic);
                  let rec loop () =
                    match File.read_blob ic with
                    | None -> ()
                    | Some b ->
                        incr blobs;
                        if !mode = "inflate" then
                          bytes :=
                            !bytes + String.length (File.decompress b.data);
                        loop ()
                  in
                  loop ()));
          Reader.header r)
    with
    | Wire.Malformed msg ->
        Printf.eprintf "%s: malformed: %s\n" file msg;
        exit 1
    | Wire.Unsupported msg ->
        Printf.eprintf "%s: unsupported: %s\n" file msg;
        exit 1
  in
  let t1 = Unix.gettimeofday () in
  if !mode = "stats" then print_stats header st
  else
    Printf.printf "mode: %s, %d blobs, %d bytes inflated\n" !mode !blobs !bytes;
  let size = float (Unix.stat file).st_size /. 1e6 in
  Printf.printf "time.domains: %d\n" !domains;
  Printf.printf "time.wall_s: %.3f\n" (t1 -. t0);
  Printf.printf "time.mb_per_s: %.1f\n" (size /. (t1 -. t0))
