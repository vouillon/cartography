(* osmq map-diff: what a client that holds one map fetches of another build of it (the
   chunks and index pages are fetched by content hash: web/README.md, "Offline"), and,
   given the databases of their tier tables, the share of the rows that changed. *)

open Cmdliner
open Engine
module M = Map_format.Map_manifest

type acc = {
  mutable n : int;
  mutable bytes : int;
  mutable new_n : int;
  mutable new_bytes : int;
}

let acc () = { n = 0; bytes = 0; new_n = 0; new_bytes = 0 }

let add a ~fresh bytes =
  a.n <- a.n + 1;
  a.bytes <- a.bytes + bytes;
  if fresh then begin
    a.new_n <- a.new_n + 1;
    a.new_bytes <- a.new_bytes + bytes
  end

let percent a b = 100. *. float a /. float (max 1 b)

(* ---- Rows ---- *)

(* The rows of a table, each as a digest and a weight (about its bytes in a chunk). *)
let rows db path def row =
  let out = ref [] in
  Q.scan (Db.table db path ~def)
  |> Q.iter_batches (fun b ->
      let row = row b in
      for i = 0 to Batch.length b - 1 do
        let key, weight = row i in
        out := (Digest.BLAKE128.string key, weight) :: !out
      done);
  !out

let tier_row b =
  let module T = Osm_render.Tiers.Feature in
  let int e = Slice.get (Batch.column b e)
  and ints e = Slice.get_int_array (Batch.column b e) in
  let cls = int T.cls and bucket = int T.bucket and id = int T.osm_id in
  let piece = int T.piece in
  let osm_type = Slice.get (Batch.column b T.osm_type) in
  let closed = Slice.get (Batch.column b T.closed) in
  let lons = ints T.lons and lats = ints T.lats and parts = ints T.parts in
  let polygons = ints T.polygons and fallback = ints T.fallback in
  fun i ->
    let xs = lons i in
    ( Marshal.to_string
        ( (cls i, bucket i, osm_type i, id i, piece i, closed i),
          (xs, lats i, parts i, polygons i, fallback i) )
        [ Marshal.No_sharing ],
      4 + (3 * Array.length xs) )

let label_row b =
  let module L = Osm_render.Labels.Tier in
  let int e = Slice.get (Batch.column b e)
  and ints e = Slice.get_int_array (Batch.column b e) in
  let cls = int L.cls and priority = int L.priority and id = int L.osm_id in
  let piece = int L.piece and osm_type = int L.osm_type in
  let min_zoom = Slice.get (Batch.column b L.min_zoom)
  and max_zoom = Slice.get (Batch.column b L.max_zoom)
  and text = Slice.get (Batch.column b L.text) in
  let lons = ints L.lons and lats = ints L.lats in
  fun i ->
    let xs = lons i and text = text i in
    ( Marshal.to_string
        ( (cls i, priority i, osm_type i, id i, piece i),
          (min_zoom i, max_zoom i, text, xs, lats i) )
        [ Marshal.No_sharing ],
      4 + String.length text + (3 * Array.length xs) )

(* The rows of [b] not in [a] (as multisets), and their weight. *)
let new_rows a b =
  let h = Hashtbl.create 65536 in
  List.iter
    (fun (k, _) ->
      Hashtbl.replace h k (1 + Option.value ~default:0 (Hashtbl.find_opt h k)))
    a;
  let r = acc () in
  List.iter
    (fun (k, w) ->
      let left = Option.value ~default:0 (Hashtbl.find_opt h k) in
      if left > 0 then Hashtbl.replace h k (left - 1);
      add r ~fresh:(left = 0) w)
    b;
  r

(* ---- Chunks and pages ---- *)

let map_diff old_map new_map tables =
  try
    let a = Map_sizes_cmd.read_map old_map
    and b = Map_sizes_cmd.read_map new_map in
    if a.content_hash <> b.content_hash then
      failwith "the maps have different content hashes";
    let dbs =
      match tables with
      | Some (x, y) -> Some (Db.open_ x, Db.open_ y)
      | None -> None
    in
    let floor path def row =
      match dbs with
      | Some (x, y) when Db.mem x path && Db.mem y path ->
          let r = new_rows (rows x path def row) (rows y path def row) in
          Printf.sprintf "  rows %8d, new %6d: %5.2f%% of their bytes" r.n
            r.new_n
            (percent r.new_bytes r.bytes)
      | _ -> ""
    in
    let held = Hashtbl.create 4096 in
    Array.iter
      (fun (c : M.chunk) ->
        Hashtbl.replace held c.hash ();
        Hashtbl.replace held c.tail_hash ())
      a.chunks;
    Array.iter
      (fun (p : M.page) -> Hashtbl.replace held p.hash ())
      a.paging.pages;
    let fresh h = not (Hashtbl.mem held h) in
    let line name a extra =
      Printf.printf "%-14s %6d %11d  new %6d %11d  %6.2f%%%s\n" name a.n a.bytes
        a.new_n a.new_bytes
        (percent a.new_bytes a.bytes)
        extra
    in
    let total = acc () and tails = acc () in
    let chunks name first count extra =
      let r = acc () in
      for i = first to first + count - 1 do
        let c = b.chunks.(i) in
        add r ~fresh:(fresh c.hash) c.prefix;
        add total ~fresh:(fresh c.hash) c.prefix;
        if c.length > c.prefix then
          add tails ~fresh:(fresh c.tail_hash) (c.length - c.prefix)
      done;
      line name r extra
    in
    Printf.printf "origin %.1f %.1f -> %.1f %.1f\n" a.frame.origin_x
      a.frame.origin_y b.frame.origin_x b.frame.origin_y;
    Printf.printf "%-14s %6s %11s  new %6s %11s\n" "" "chunks" "bytes" "chunks"
      "bytes";
    let nt = Array.length b.tiers in
    Array.iteri
      (fun k (t : M.tier) ->
        chunks
          (Printf.sprintf "tier %d" k)
          t.chunk_first t.chunk_count
          (floor
             (Printf.sprintf "render/tier%d" k)
             Osm_render.Tiers.Feature.def tier_row))
      b.tiers;
    Array.iteri
      (fun k (t : M.label_tier) ->
        let name, path =
          if k < nt then
            (Printf.sprintf "labels %d" k, Printf.sprintf "render/labels%d" k)
          else
            ( Printf.sprintf "label set %d" (k - nt),
              Printf.sprintf "render/poi_labels%d" (k - nt) )
        in
        chunks name t.label_first t.label_count
          (floor path Osm_render.Labels.Tier.def label_row))
      b.label_tiers;
    line "all" total "";
    line "tails" tails " (not fetched for drawing)";
    let pages = acc () in
    Array.iter
      (fun (p : M.page) -> add pages ~fresh:(fresh p.hash) p.length)
      b.paging.pages;
    line "index pages" pages "";
    0
  with
  | Map_format.Container.Format_error msg
  | Sys_error msg
  | Failure msg
  | Invalid_argument msg
  | Storage_error msg
  | Query_error msg
  ->
    prerr_endline ("osmq: " ^ msg);
    1

let cmd =
  let manifest k docv doc =
    Arg.(required & pos k (some file) None & info [] ~docv ~doc)
  in
  let tables =
    Arg.(
      value
      & opt (some (pair dir dir)) None
      & info [ "tables" ] ~docv:"OLD_DB,NEW_DB"
          ~doc:
            "The databases holding the tables render/tier<k>, render/labels<k> \
             and render/poi_labels<k> of the two maps ($(b,render-chunks \
             --work), without --drop-intermediate): also prints the rows of \
             the new map that are not in the old one, and their share of the \
             bytes (estimated: 3 per point), the least that an update can \
             cost.")
  in
  Cmd.v
    (Cmd.info "map-diff"
       ~doc:
         "Compare two builds of a chunked map: per tier, the chunks of the new \
          one (the geometry prefix, what drawing fetches), and those whose \
          content hash the old one does not have, which a client holding the \
          old map fetches; the same for the index pages.")
    Term.(
      const map_diff
      $ manifest 0 "OLD.map" "The map held."
      $ manifest 1 "NEW.map" "The map to update to."
      $ tables)
