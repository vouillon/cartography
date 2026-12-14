(* base_stats FILE.osm.pbf: loads the file into a temporary database, then
   prints statistics and checksums of the base tables, every one computed by
   an engine query over the stored tables (re-opened from disk). The format
   is that of test/pbf/osmium_check.py, plus key histograms (see
   osmium_keys.py), so that run_base_check.sh can compare the two. *)

open Engine

let rec remove path =
  match (Unix.lstat path).st_kind with
  | Unix.S_DIR ->
      Array.iter (fun f -> remove (Filename.concat path f)) (Sys.readdir path);
      Unix.rmdir path
  | _ -> Sys.remove path
  | exception Unix.Unix_error _ -> ()

let p fmt = Printf.printf (fmt ^^ "\n")

(* The single row of a query without group keys. *)
let single q f =
  let seen = ref 0 in
  Q.iter_rows
    (fun r ->
      incr seen;
      f r)
    q;
  if !seen <> 1 then failwith "expected one row"

let int name = col ~ty:Type.int name

let crc32 s =
  Int64.to_int
    (Int64.logand
       (Int64.of_int32 (Zlib.update_crc_string 0l s 0 (String.length s)))
       0xffff_ffffL)

let tag_crc =
  E.func2 "crc32_tag" Type.string Type.string Type.int (fun k v ->
      crc32 (k ^ "\000" ^ v))

let role_crc = E.func1 "crc32" Type.string Type.int crc32

(* Count, min, max, xor and sum of an integer column. *)
let summary table column ~count ~prefix =
  single
    (Q.scan table
    |> Q.group_by []
         [
           Agg.count;
           Agg.min column |> as_ "min";
           Agg.max column |> as_ "max";
           Agg.xor column |> as_ "xor";
           Agg.sum column |> as_ "sum";
         ])
    (fun r ->
      let n = Row.get r (int "count") in
      (match count with Some name -> p "%s: %d" name n | None -> ());
      if n > 0 then begin
        p "%s_min: %d" prefix (Row.get r (int "min"));
        p "%s_max: %d" prefix (Row.get r (int "max"))
      end;
      p "%s_xor: %d" prefix (if n = 0 then 0 else Row.get r (int "xor"));
      p "%s_sum: %d" prefix (if n = 0 then 0 else Row.get r (int "sum")))

(* Number of tags, of tagged elements, checksum of the tags. *)
let tag_stats name table owner key value =
  single
    (Q.scan table
    |> Q.group_by [] [ Agg.count; Agg.sum (tag_crc key value) |> as_ "crc" ])
    (fun r ->
      p "%s.tags: %d" name (Row.get r (int "count"));
      p "%s.tags_crc_sum: %d" name
        (Option.value ~default:0 (Row.get_opt r (int "crc"))));
  single
    (Q.scan table |> Q.select [ owner ] |> Q.distinct
    |> Q.group_by [] [ Agg.count ])
    (fun r -> p "%s.tagged: %d" name (Row.get r (int "count")))

(* Keys printed as is when made of safe characters, else in hexadecimal. *)
let show_key k =
  let safe = function
    | 'A' .. 'Z' | 'a' .. 'z' | '0' .. '9' | ':' | '_' | '.' | '-' -> true
    | _ -> false
  in
  if k <> "" && String.for_all safe k then k
  else
    "hex:"
    ^ String.concat ""
        (List.map
           (fun c -> Printf.sprintf "%02x" (Char.code c))
           (List.of_seq (String.to_seq k)))

let key_histogram name table key =
  Q.scan table
  |> Q.group_by [ key ] [ Agg.count ]
  |> Q.iter_rows (fun r ->
      p "%s.key_count.%s: %d" name
        (show_key (Row.get r key))
        (Row.get r (int "count")))

let () =
  let file = Sys.argv.(1) in
  let dir = Filename.temp_file "base_stats" ".db" in
  Sys.remove dir;
  Fun.protect
    ~finally:(fun () -> remove dir)
    (fun () ->
      let t0 = Unix.gettimeofday () and c0 = Sys.time () in
      let s = Osm_base.load (Db.create dir) file in
      p "time.load_s: %.2f (%.2f CPU)"
        (Unix.gettimeofday () -. t0)
        (Sys.time () -. c0);
      p "order: ok";
      (match s.header.bbox with
      | Some b -> p "header.bbox: %d %d %d %d" b.left b.right b.top b.bottom
      | None -> ());
      p "header.sort_type_then_id: %s"
        (if Osm_pbf.Header.sorted_type_then_id s.header then "yes" else "no");
      let t0 = Unix.gettimeofday () and c0 = Sys.time () in
      let db = Db.open_ dir in
      let open Osm_base in
      summary (Nodes.table db) Nodes.id ~count:(Some "nodes.count")
        ~prefix:"nodes.id";
      summary (Nodes.table db) Nodes.lon ~count:None ~prefix:"nodes.lon";
      summary (Nodes.table db) Nodes.lat ~count:None ~prefix:"nodes.lat";
      summary (Ways.table db) Ways.id ~count:(Some "ways.count")
        ~prefix:"ways.id";
      summary (Relations.table db) Relations.id ~count:(Some "relations.count")
        ~prefix:"relations.id";
      tag_stats "nodes" (Node_tags.table db) Node_tags.node Node_tags.key
        Node_tags.value;
      tag_stats "ways" (Way_tags.table db) Way_tags.way Way_tags.key
        Way_tags.value;
      tag_stats "relations" (Rel_tags.table db) Rel_tags.rel Rel_tags.key
        Rel_tags.value;
      summary (Way_nodes.table db) Way_nodes.node ~count:(Some "ways.refs")
        ~prefix:"ways.refs";
      summary (Rel_members.table db) Rel_members.member
        ~count:(Some "relations.members") ~prefix:"relations.members";
      let by_type = Hashtbl.create 3 in
      Q.scan (Rel_members.table db)
      |> Q.group_by [ Rel_members.member_type ] [ Agg.count ]
      |> Q.iter_rows (fun r ->
          Hashtbl.replace by_type
            (Row.get r Rel_members.member_type)
            (Row.get r (int "count")));
      List.iter
        (fun t ->
          p "relations.members.%s: %d" t
            (Option.value ~default:0 (Hashtbl.find_opt by_type t)))
        [ "node"; "way"; "relation" ];
      single
        (Q.scan (Rel_members.table db)
        |> Q.group_by [] [ Agg.sum (role_crc Rel_members.role) |> as_ "crc" ])
        (fun r ->
          p "relations.roles_crc_sum: %d"
            (Option.value ~default:0 (Row.get_opt r (int "crc"))));
      key_histogram "nodes" (Node_tags.table db) Node_tags.key;
      key_histogram "ways" (Way_tags.table db) Way_tags.key;
      key_histogram "relations" (Rel_tags.table db) Rel_tags.key;
      p "time.queries_s: %.2f (%.2f CPU)"
        (Unix.gettimeofday () -. t0)
        (Sys.time () -. c0))
