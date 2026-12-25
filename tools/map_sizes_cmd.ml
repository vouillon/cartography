(* osmq map-sizes: where the bytes of a chunked map go (M10), and what other codings
   of its points would weigh. Reads NAME.map and its data file; nothing is written
   unless --dump is given. *)

open Cmdliner
module C = Map_format.Container
module M = Map_format.Map_manifest
module K = Map_format.Map_chunk
module Style = Osm_render.Style

(* Class groups, from the style's class names. *)
let categories =
  [|
    "buildings";
    "roads";
    "rail";
    "water";
    "boundaries";
    "landuse/natural";
    "other";
  |]

let category name =
  let has p =
    String.length name >= String.length p
    && String.sub name 0 (String.length p) = p
  in
  let any l = List.exists has l in
  if any [ "building" ] then 0
  else if
    any
      [
        "motorway";
        "trunk";
        "primary";
        "secondary";
        "tertiary";
        "unclassified";
        "residential";
        "living_street";
        "service";
        "road";
        "pedestrian";
        "track";
        "path";
        "footway";
        "cycleway";
        "bridleway";
        "steps";
        "tunnel_major";
        "tunnel_minor";
        "corridor";
        "highway";
        "minor";
        "raceway";
        "busway";
      ]
  then 1
  else if
    any
      [
        "rail";
        "light_rail";
        "subway";
        "tram";
        "narrow_gauge";
        "monorail";
        "funicular";
        "tunnel_rail";
      ]
  then 2
  else if
    any
      [
        "water";
        "river";
        "stream";
        "canal";
        "ditch";
        "drain";
        "riverbank";
        "reservoir";
        "basin";
        "dock";
        "sea";
        "coastline";
        "glacier";
      ]
  then 3
  else if any [ "admin"; "boundary" ] then 4
  else if
    any
      [
        "forest";
        "wood";
        "farmland";
        "farmyard";
        "meadow";
        "grass";
        "heath";
        "scrub";
        "orchard";
        "vineyard";
        "park";
        "residential_area";
        "landuse";
        "industrial";
        "commercial";
        "retail";
        "cemetery";
        "allotments";
        "brownfield";
        "construction";
        "quarry";
        "bare_rock";
        "rock";
        "scree";
        "sand";
        "beach";
        "shingle";
        "golf";
        "garden";
        "pitch";
        "playground";
        "recreation";
        "village_green";
        "plant_nursery";
        "greenhouse";
        "natural";
        "leisure";
        "stadium";
        "sports";
        "parking";
        "garages";
        "school";
        "university";
        "hospital";
        "military";
        "wetland";
        "flowerbed";
        "dog_park";
        "square";
        "amenity";
        "man_made";
        "pier";
        "platform";
        "breakwater";
        "groyne";
        "quay";
        "swimming_pool";
        "fountain";
        "place";
      ]
  then 5
  else 6

(* Quanta of the coding estimates, metres. *)
let quanta = [| 0.01; 0.1; 1.0; 10.0 |]
let nq = Array.length quanta

let varint_len v =
  let rec go v n = if v < 128 then n else go (v lsr 7) (n + 1) in
  go v 1

let zz v = if v >= 0 then 2 * v else (-2 * v) - 1

type acc = {
  mutable chunks : int;
  mutable bytes : int;  (** Whole chunks, headers and padding included. *)
  mutable features : int;
  mutable pieces : int;  (** Features that are a piece of a shattered one. *)
  mutable piece_points : int;
  mutable points : int;  (** Stored points, break points excluded. *)
  mutable breaks : int;
  mutable closing : int;  (** Stroke rings: the repeated first point. *)
  mutable dup : int;
      (** Points equal to an earlier point of the chunk (closings excluded). *)
  mutable point_bytes : int;  (** 8 per point, breaks included. *)
  mutable tri_bits : int;
  mutable tri_topo : int;
  mutable triangles : int;
  mutable feat_bytes : int;
      (** feat_point, feat_info, feat_id: 16 per feature. *)
  mutable id_bytes : int;  (** feat_id alone. *)
  mutable groups_bytes : int;
  mutable v3_bytes : int;
  mutable overhead : int;
      (** Container header, section table, padding, chunk section. *)
  delta : int array;  (** Per quantum: varint bytes of the points as deltas. *)
  best : int array;
      (** Per quantum: per feature, the least of deltas and the rectangle
          prediction (+ 1 bit). *)
}

let acc () =
  {
    chunks = 0;
    bytes = 0;
    features = 0;
    pieces = 0;
    piece_points = 0;
    points = 0;
    breaks = 0;
    closing = 0;
    dup = 0;
    point_bytes = 0;
    tri_bits = 0;
    tri_topo = 0;
    triangles = 0;
    feat_bytes = 0;
    id_bytes = 0;
    groups_bytes = 0;
    overhead = 0;
    v3_bytes = 0;
    delta = Array.make nq 0;
    best = Array.make nq 0;
  }

(* Tri_codec's topology stream: the bytes of each feature with triangles. *)
let topo_feature_lengths s nfeat =
  let pos = ref 0 in
  let varint () =
    let rec go shift v =
      let b = Char.code s.[!pos] in
      incr pos;
      let v = v lor ((b land 127) lsl shift) in
      if b land 128 = 0 then v else go (shift + 7) v
    in
    go 0 0
  in
  Array.init nfeat (fun _ ->
      let p0 = !pos in
      let h = varint () in
      if h = 0 || h land 3 = 0 then ()
      else if h land 3 = 2 then
        for _ = 1 to h / 4 do
          let r = varint () in
          for _ = 1 to 2 * r do
            ignore (varint ())
          done
        done
      else
        for _ = 1 to 3 * (h / 2) do
          ignore (varint ())
        done;
      !pos - p0)

let is_break (v : float) = v > 1e29

let rec dump_varint buf v =
  if v < 128 then Buffer.add_char buf (Char.chr v)
  else begin
    Buffer.add_char buf (Char.chr (v land 127 lor 128));
    dump_varint buf (v lsr 7)
  end

module V3 = Map_format.Map_chunk_v3

(* Format 3 per tier: bytes per part of the chunk (V3.sections: the header, the groups
   and section lengths, each section, the tail's length) and of its geometry prefix, and
   per layout the groups, features, parts and stored vertices. *)
type v3_stats = {
  sections : (int * string, int) Hashtbl.t;
  layouts : (int * V3.layout, int array) Hashtbl.t;
      (** groups, features, parts, stored vertices, GPU points *)
  extra : (int * string, int) Hashtbl.t;
      (** Measurements of other codings (bytes), see [variants]. *)
}

let v3_stats () =
  {
    sections = Hashtbl.create 64;
    layouts = Hashtbl.create 16;
    extra = Hashtbl.create 64;
  }

let bump h k n =
  Hashtbl.replace h k (n + Option.value ~default:0 (Hashtbl.find_opt h k))

let account_v3 _m v3s ~tier (v3 : V3.t) bytes =
  let src = C.source_of_string bytes in
  List.iter
    (fun (name, b) -> bump v3s.sections (tier, name) (String.length b))
    (V3.sections src);
  bump v3s.sections (tier, "(prefix)") (V3.geometry_length src);
  bump v3s.sections (tier, "(total)") (String.length bytes);
  let extra = Array.make (V3.features v3.head) 0 in
  Array.iter (fun (f, e) -> extra.(f) <- e) v3.multi_parts;
  let part = ref 0 and delta = ref 0 in
  Array.iter
    (fun (g : V3.group) ->
      let a =
        match Hashtbl.find_opt v3s.layouts (tier, g.layout) with
        | Some a -> a
        | None ->
            let a = Array.make 6 0 in
            Hashtbl.replace v3s.layouts (tier, g.layout) a;
            a
      in
      a.(0) <- a.(0) + 1;
      a.(1) <- a.(1) + g.feature_count;
      a.(4) <- a.(4) + g.point_count;
      for f = g.feature_first to g.feature_first + g.feature_count - 1 do
        for p = 0 to extra.(f) do
          let l = v3.part_lens.(!part) in
          a.(2) <- a.(2) + 1;
          a.(3) <- a.(3) + l;
          (* A ring kept with its closing vertex: the deltas after its first vertex sum to 0. *)
          let first = if p = 0 then !delta else !delta + 2 in
          let stop = !delta + (2 * if p = 0 then l - 1 else l) in
          let sx = ref 0 and sy = ref 0 in
          for i = first / 2 to (stop / 2) - 1 do
            sx := !sx + v3.deltas.(2 * i);
            sy := !sy + v3.deltas.((2 * i) + 1)
          done;
          if l >= 4 && !sx = 0 && !sy = 0 then a.(5) <- a.(5) + 1;
          delta := stop;
          incr part
        done
      done)
    v3.head.groups

(* One chunk into the accumulators of its tier ([by_tier]) and of its classes'
   categories ([by_cat.(tier).(category)]). [dump]: the quantised delta stream of the
   points at quantum 0.1 m (the second), for compression tests. *)
let account (m : M.t) ~tier ~len ~(by_tier : acc array)
    ~(by_cat : acc array array) ~(by_class : acc array) ~dump ~(v3s : v3_stats)
    ~variants ~triangles (src : C.source) =
  (* A chunk of format 3 is analysed as its v2 expansion (the same GPU points); one of
     format 2 converted to format 3 (its exact size). *)
  let ch, v3, v3_string, len =
    if m.chunk_format = V3.format then begin
      let v3 = V3.read src in
      let ch = V3.to_chunk v3 in
      ( ch,
        v3,
        src.sub_string ~pos:0 ~len:src.length,
        Bytes.length (K.to_bytes ch) )
    end
    else begin
      let ch = K.read src in
      let quantum = match tier with 0 | 1 -> 10. | 2 | 3 -> 1. | _ -> 0.1 in
      let v3 = V3.of_chunk ~quantum ch in
      (ch, v3, Bytes.unsafe_to_string (V3.to_bytes v3), len)
    end
  in
  let c =
    C.read ~magic:K.magic ~version:K.version
      (C.source_of_string (Bytes.unsafe_to_string (K.to_bytes ch)))
  in
  let t = by_tier.(tier) in
  t.chunks <- t.chunks + 1;
  t.bytes <- t.bytes + len;
  let payload =
    List.fold_left
      (fun a (e : C.entry) -> a + (e.count * C.dtype_size e.dtype))
      0 (C.entries c)
  in
  t.overhead <- t.overhead + (len - payload) + 64;
  t.groups_bytes <- t.groups_bytes + (32 * Array.length ch.groups);
  t.v3_bytes <- t.v3_bytes + String.length v3_string;
  account_v3 m v3s ~tier v3 v3_string;
  Option.iter
    (fun acc ->
      Map_variants.chunk acc
        ~category:(fun cls -> category m.classes.(cls))
        ~tier v3 v3_string)
    variants;
  Option.iter
    (fun acc -> Map_triangles.chunk acc ~classes:m.classes ~tier v3 ch)
    triangles;
  let pts = ch.points in
  let seen = Hashtbl.create 4096 in
  let nfilled =
    Array.fold_left
      (fun a (g : K.group) ->
        if g.index_count > 0 then a + g.feature_count else a)
      0 ch.groups
  in
  let topo = topo_feature_lengths ch.coded.topology nfilled in
  let tf = ref 0 in
  let nfeat = Bigarray.Array1.dim ch.feat_point in
  let last = Array.make nq (0, 0) in
  Array.iter
    (fun (g : K.group) ->
      let cat = category m.classes.(g.cls) in
      List.iter
        (fun (a : acc) ->
          a.features <- a.features + g.feature_count;
          a.triangles <- a.triangles + (g.index_count / 3);
          a.tri_bits <- a.tri_bits + (g.index_count / 3 * 2);
          a.feat_bytes <- a.feat_bytes + (16 * g.feature_count);
          a.id_bytes <- a.id_bytes + (8 * g.feature_count);
          a.point_bytes <- a.point_bytes + (8 * g.point_count))
        [ t; by_cat.(tier).(cat); by_class.(g.cls) ];
      for f = g.feature_first to g.feature_first + g.feature_count - 1 do
        let p0 = Int32.to_int ch.feat_point.{f} in
        let p1 =
          if f + 1 < g.feature_first + g.feature_count then
            Int32.to_int ch.feat_point.{f + 1}
          else g.point_first + g.point_count
        in
        let info = ch.feat_info.{f} in
        let piece = K.info_piece info in
        let topo_b =
          if g.index_count > 0 then (
            let b = topo.(!tf) in
            incr tf;
            b)
          else 0
        in
        (* Points, deltas, rectangle prediction. *)
        let n = ref 0 and nb = ref 0 and clo = ref 0 and dup = ref 0 in
        let part_start = ref p0 in
        let delta = Array.make nq 0 and rect = Array.make nq 0 in
        for i = p0 to p1 - 1 do
          let x = pts.{2 * i} and y = pts.{(2 * i) + 1} in
          if is_break x then begin
            incr nb;
            part_start := i + 1
          end
          else begin
            incr n;
            (* The previous points of this part. *)
            let prev k =
              if i - k >= !part_start then
                Some (pts.{2 * (i - k)}, pts.{(2 * (i - k)) + 1})
              else None
            in
            let closing =
              i > !part_start + 2
              && i + 1 < p1
              && is_break pts.{2 * (i + 1)}
              && x = pts.{2 * !part_start}
              && y = pts.{(2 * !part_start) + 1}
            in
            if closing then incr clo
            else begin
              let key = (Int32.bits_of_float x, Int32.bits_of_float y) in
              if Hashtbl.mem seen key then incr dup else Hashtbl.add seen key ()
            end;
            for q = 0 to nq - 1 do
              let s = quanta.(q) in
              let qi v = Float.to_int (Float.round (v /. s)) in
              let qx = qi x and qy = qi y in
              let lx, ly = last.(q) in
              let dd = varint_len (zz (qx - lx)) + varint_len (zz (qy - ly)) in
              if not closing then begin
                delta.(q) <- delta.(q) + dd;
                let rr =
                  match (prev 1, prev 2, prev 3) with
                  | Some (x1, y1), Some (x2, y2), Some (x3, y3) ->
                      (* Opposite edge: p_i = p_{i-1} + (p_{i-3} - p_{i-2}). *)
                      let px = qi x1 + (qi x3 - qi x2)
                      and py = qi y1 + (qi y3 - qi y2) in
                      varint_len (zz (qx - px)) + varint_len (zz (qy - py))
                  | _ -> dd
                in
                rect.(q) <- rect.(q) + rr;
                if q = 1 then
                  Option.iter
                    (fun buf ->
                      dump_varint buf (zz (qx - lx));
                      dump_varint buf (zz (qy - ly)))
                    dump
              end;
              last.(q) <- (qx, qy)
            done
          end
        done;
        ignore nfeat;
        List.iter
          (fun (a : acc) ->
            a.points <- a.points + !n;
            a.breaks <- a.breaks + !nb;
            a.closing <- a.closing + !clo;
            a.dup <- a.dup + !dup;
            a.tri_topo <- a.tri_topo + topo_b;
            if piece then begin
              a.pieces <- a.pieces + 1;
              a.piece_points <- a.piece_points + !n
            end;
            for q = 0 to nq - 1 do
              a.delta.(q) <- a.delta.(q) + delta.(q);
              a.best.(q) <- a.best.(q) + min delta.(q) rect.(q)
            done)
          [ t; by_cat.(tier).(cat); by_class.(g.cls) ]
      done)
    ch.groups;
  (* Per-chunk bit and byte rounding of the streams. *)
  t.tri_bits <- t.tri_bits;
  ()

(* A manifest with every page loaded; a version 4 manifest too. *)
let read_map manifest =
  let s = In_channel.with_open_bin manifest In_channel.input_all in
  let src = C.source_of_string s in
  let version =
    if String.length s >= 12 then Int32.to_int (String.get_int32_le s 8) else 0
  in
  let m = if version = 4 then M.read_version4 src else M.read src in
  if m.paging.index <> "" then begin
    let idx =
      In_channel.with_open_bin
        (Filename.concat (Filename.dirname manifest) m.paging.index)
        In_channel.input_all
    in
    M.load_index ~digest:Osm_render.Map_digest.digest m (C.source_of_string idx)
  end;
  m

let fmt_mb b = Printf.sprintf "%.2f" (float b /. 1e6)

let print_v3 (m : M.t) v3s =
  let get h k = Option.value ~default:0 (Hashtbl.find_opt h k) in
  let names =
    [
      "header";
      "groups and lengths";
      "part_lens";
      "multi_parts";
      "pt_anchors_rice";
      "pt_deltas_rice";
      "tri_topology";
      "tri_bits";
      "routes";
      "tail length";
      "feat_info_rle";
      "feat_id_delta";
      "(prefix)";
      "(total)";
    ]
  in
  Printf.printf
    "\n\
     Format 3 (%s; MB = 10^6 bytes), per part of the chunk in order (header: \
     magic, version and the 8 f64; (prefix): the geometry prefix, including \
     route flags when present):\n\
     | %-18s |"
    (if m.chunk_format = 3 then "the chunks as stored"
     else "the chunks converted")
    "";
  Array.iteri (fun k _ -> Printf.printf " tier %d MB |" k) m.tiers;
  Printf.printf " all MB | share |\n";
  let total = ref 0 in
  Array.iteri
    (fun k _ -> total := !total + get v3s.sections (k, "(total)"))
    m.tiers;
  List.iter
    (fun name ->
      Printf.printf "| %-18s |" name;
      let all = ref 0 in
      Array.iteri
        (fun k _ ->
          let b = get v3s.sections (k, name) in
          all := !all + b;
          Printf.printf " %9.3f |" (float b /. 1e6))
        m.tiers;
      Printf.printf " %6.3f | %4.1f%% |\n"
        (float !all /. 1e6)
        (100. *. float !all /. float (max 1 !total)))
    names;
  Printf.printf
    "\n\
     Format 3 layouts (ring parts: parts whose last stored vertex is their \
     first, closing vertex stored):\n";
  Array.iteri
    (fun k _ ->
      List.iter
        (fun (l, name) ->
          match Hashtbl.find_opt v3s.layouts (k, l) with
          | Some a ->
              Printf.printf
                "  tier %d %-6s %6d groups %9d features %9d parts %10d stored \
                 %10d GPU points %9d ring parts\n"
                k name a.(0) a.(1) a.(2) a.(3) a.(4) a.(5)
          | None -> ())
        [ (V3.Raw, "Raw"); (V3.Open, "Open"); (V3.Closed, "Closed") ])
    m.tiers

let map_sizes manifest every dump limit variants values triangles label_variants
    =
  try
    let m = read_map manifest in
    let label_variants =
      if label_variants then
        Some (Map_label_variants.create ~ntiers:(Array.length m.tiers))
      else None
    in
    let triangles = if triangles then Some (Map_triangles.create m) else None in
    let variants =
      if variants || values <> None then begin
        let a = Map_variants.create () in
        if values <> None then a.values <- Some (Buffer.create (1 lsl 20));
        Some a
      end
      else None
    in
    let data = Filename.concat (Filename.dirname manifest) m.data in
    let n_parts = Array.length m.data_parts + 1 in
    let ics = Array.make n_parts None in
    let read_span offset length =
      let p, base = Map_format.Parts.of_offset m.data_parts offset in
      let ic =
        match ics.(p) with
        | Some ic -> ic
        | None ->
            let ic = open_in_bin (Map_format.Parts.part_url data p) in
            ics.(p) <- Some ic;
            ic
      in
      Int64.of_float (offset -. base) |> LargeFile.seek_in ic;
      really_input_string ic length
    in
    let close_parts () = Array.iter (Option.iter close_in_noerr) ics in
    let ntiers = Array.length m.tiers in
    let by_tier = Array.init ntiers (fun _ -> acc ()) in
    let by_cat =
      Array.init ntiers (fun _ ->
          Array.init (Array.length categories) (fun _ -> acc ()))
    in
    let by_class = Array.init (Array.length m.classes) (fun _ -> acc ()) in
    (* Per label tier: the tiers' own, then the label sets (points of interest). *)
    let nlt = Array.length m.label_tiers in
    let label_bytes = Array.make nlt 0 and label_chunks = Array.make nlt 0 in
    let label_sections = Hashtbl.create 16 in
    let dumps = Array.init ntiers (fun _ -> Buffer.create 1024) in
    let dump_index = ref [] in
    let v3s = v3_stats () in
    let n = Array.length m.chunks in
    let sampled = ref 0 in
    (* The chunks read checked against their hashes (prefix and tail). *)
    let hashed = ref 0 and bad_hashes = ref [] in
    let check_hash i (k : M.chunk) s =
      incr hashed;
      let h = Osm_render.Map_digest.substring m.content_hash s in
      if
        h ~pos:0 ~len:k.prefix <> k.hash
        || h ~pos:k.prefix ~len:(k.length - k.prefix) <> k.tail_hash
      then bad_hashes := i :: !bad_hashes
    in
    Fun.protect ~finally:close_parts (fun () ->
        Array.iteri
          (fun i (k : M.chunk) ->
            let tier = M.tier_of_chunk m i in
            if M.is_label_chunk m i then begin
              let lt = M.label_tier_of_chunk m i in
              label_bytes.(lt) <- label_bytes.(lt) + k.length;
              label_chunks.(lt) <- label_chunks.(lt) + 1;
              if i mod every = 0 then begin
                let s = read_span k.offset k.length in
                check_hash i k s;
                let src = C.source_of_string s in
                Option.iter
                  (fun a ->
                    Map_label_variants.chunk a ~tier ~stored:k.length
                      (Map_format.Map_labels.read_any
                         ?icons:(M.icons_of_classes m)
                         ~inflate:Osm_render.Deflate.inflate_raw src))
                  label_variants;
                let add name b =
                  Hashtbl.replace label_sections name
                    (b
                    + Option.value ~default:0
                        (Hashtbl.find_opt label_sections name))
                in
                if
                  Map_format.Map_labels.stored_version src
                  = Map_format.Map_labels.version_2
                then
                  List.iter
                    (fun (name, b) -> add name b)
                    (Map_label_variants.v2_sections
                       ?icons:(M.icons_of_classes m) src)
                else
                  let c =
                    C.read ~magic:Map_format.Map_labels.magic
                      ~version:Map_format.Map_labels.version src
                  in
                  List.iter
                    (fun (e : C.entry) ->
                      add e.name (e.count * C.dtype_size e.dtype))
                    (C.entries c)
              end
            end
            else if i mod every = 0 && (limit = 0 || !sampled < limit) then begin
              incr sampled;
              let s = read_span k.offset k.length in
              check_hash i k s;
              let dump =
                match dump with
                | Some _ when i mod (every * 20) = 0 ->
                    let b = dumps.(tier) in
                    dump_index := (tier, i, Buffer.length b) :: !dump_index;
                    Some b
                | _ -> None
              in
              account m ~tier ~len:k.length ~by_tier ~by_cat ~by_class ~dump
                ~v3s ~variants ~triangles (C.source_of_string s)
            end)
          m.chunks);
    let total =
      Array.fold_left (fun a (k : M.chunk) -> a + k.length) 0 m.chunks
    in
    Printf.printf
      "%s: %d chunks (%d geometry), data %s MB, manifest; every %d-th geometry \
       chunk read (%d)\n"
      manifest n
      (Array.fold_left (fun a (t : M.tier) -> a + t.chunk_count) 0 m.tiers)
      (fmt_mb total) every !sampled;
    Printf.printf
      "content hashes %s (manifest version %d): the %d chunks read%s %s\n"
      (M.content_hash_name m.content_hash)
      (M.version_of ~extras:(M.has_extras m.extras) ~dashes:(M.has_dashes m)
         ~dash_widths:(M.has_dash_widths m)
         ~merged_sets:(M.has_merged_sets m.extras)
         ~patterns:(M.has_patterns m) ~offsets:(M.has_offsets m)
         ~label_ext:(M.has_label_ext m) ~data_parts:(M.has_data_parts m)
         ~icons_file:(M.has_icons_file m) ~chunk_format:m.chunk_format
         ~content_hash:m.content_hash ())
      !hashed
      (if m.paging.index = "" then ""
       else
         Printf.sprintf " and the %d index pages" (Array.length m.paging.pages))
      (match !bad_hashes with
      | [] -> "match the manifest"
      | l ->
          Printf.sprintf "checked: %d DIFFER from the manifest (chunks %s)"
            (List.length l)
            (String.concat ", "
               (List.map string_of_int
                  (List.filteri (fun j _ -> j < 10) (List.rev l)))));
    Array.iteri
      (fun k (t : M.tier) ->
        let b = ref 0 and pre = ref 0 and p = ref 0 and f = ref 0 in
        for i = t.chunk_first to t.chunk_first + t.chunk_count - 1 do
          let c = m.chunks.(i) in
          b := !b + c.length;
          pre := !pre + c.prefix;
          p := !p + c.points;
          f := !f + c.features
        done;
        Printf.printf
          "manifest: tier %d: %d chunks, %s MB%s, %d points (breaks included), \
           %d features, %.2f B/point\n"
          k t.chunk_count (fmt_mb !b)
          (if !pre <> !b then
             Printf.sprintf " (geometry prefixes %s MB, %.1f%%)" (fmt_mb !pre)
               (100. *. float !pre /. float (max 1 !b))
           else "")
          !p !f
          (float !b /. float (max 1 !p)))
      m.tiers;
    let header () =
      Printf.printf
        "| %-22s | %6s | %8s | %8s | %7s | %7s | %6s | %6s | %8s | %6s | %7s | \
         %6s | %6s | %6s | %6s | %5s |"
        "" "chunks" "MB" "points M" "B/point" "pts MB" "tri MB" "feat MB"
        "features" "pieces" "piecePt%" "dup%" "close%" "break%" "ovh MB" "grpMB";
      Array.iter (fun q -> Printf.printf " d%.2g MB | best%.2g |" q q) quanta;
      print_newline ()
    in
    let row name (a : acc) =
      if a.points + a.features > 0 then begin
        let pts = max 1 a.points in
        let bytes =
          if a.bytes > 0 then a.bytes
          else a.point_bytes + (a.tri_bits / 8) + a.tri_topo + a.feat_bytes
        in
        Printf.printf
          "| %-22s | %6d | %8s | %8.2f | %7.2f | %7s | %6s | %7s | %8d | %6d | \
           %7.1f | %6.1f | %6.1f | %6.1f | %6s | %5s |"
          name a.chunks (fmt_mb bytes)
          (float a.points /. 1e6)
          (float bytes /. float pts)
          (fmt_mb a.point_bytes)
          (fmt_mb ((a.tri_bits / 8) + a.tri_topo))
          (fmt_mb a.feat_bytes) a.features a.pieces
          (100. *. float a.piece_points /. float pts)
          (100. *. float a.dup /. float pts)
          (100. *. float a.closing /. float pts)
          (100. *. float a.breaks /. float pts)
          (fmt_mb a.overhead) (fmt_mb a.groups_bytes);
        Array.iteri
          (fun q _ ->
            Printf.printf " %8s | %8s |"
              (fmt_mb a.delta.(q))
              (fmt_mb a.best.(q)))
          quanta;
        print_newline ()
      end
    in
    Printf.printf "\nPer tier (sampled geometry chunks; MB = 10^6 bytes):\n";
    header ();
    Array.iteri
      (fun k (t : M.tier) ->
        row
          (Printf.sprintf "tier %d [%g, %g)" k t.min_zoom t.max_zoom)
          by_tier.(k);
        Array.iteri (fun c name -> row ("  " ^ name) by_cat.(k).(c)) categories)
      m.tiers;
    let all = acc () in
    Array.iter
      (fun (a : acc) ->
        all.chunks <- all.chunks + a.chunks;
        all.bytes <- all.bytes + a.bytes;
        all.features <- all.features + a.features;
        all.pieces <- all.pieces + a.pieces;
        all.piece_points <- all.piece_points + a.piece_points;
        all.points <- all.points + a.points;
        all.breaks <- all.breaks + a.breaks;
        all.closing <- all.closing + a.closing;
        all.dup <- all.dup + a.dup;
        all.point_bytes <- all.point_bytes + a.point_bytes;
        all.tri_bits <- all.tri_bits + a.tri_bits;
        all.tri_topo <- all.tri_topo + a.tri_topo;
        all.triangles <- all.triangles + a.triangles;
        all.feat_bytes <- all.feat_bytes + a.feat_bytes;
        all.id_bytes <- all.id_bytes + a.id_bytes;
        all.groups_bytes <- all.groups_bytes + a.groups_bytes;
        all.overhead <- all.overhead + a.overhead;
        all.v3_bytes <- all.v3_bytes + a.v3_bytes;
        Array.iteri (fun q v -> all.delta.(q) <- all.delta.(q) + v) a.delta;
        Array.iteri (fun q v -> all.best.(q) <- all.best.(q) + v) a.best)
      by_tier;
    row "all geometry" all;
    Printf.printf
      "exact v3 conversion (sampled geometry): %.2f MB vs %.2f MB v2 (%.1f%%)\n"
      (float all.v3_bytes /. 1e6)
      (float all.bytes /. 1e6)
      (100. *. float all.v3_bytes /. float (max 1 all.bytes));
    print_v3 m v3s;
    Option.iter
      (fun a -> Map_variants.print a ~tiers:ntiers ~categories)
      variants;
    Option.iter Map_triangles.print triangles;
    (match (variants, values) with
    | Some { values = Some b; _ }, Some path ->
        Out_channel.with_open_bin path (fun oc -> Buffer.output_buffer oc b)
    | _ -> ());
    Printf.printf "\nPer category, all tiers:\n";
    header ();
    Array.iteri
      (fun c name ->
        let a = acc () in
        Array.iter
          (fun cats ->
            let b = cats.(c) in
            a.features <- a.features + b.features;
            a.pieces <- a.pieces + b.pieces;
            a.piece_points <- a.piece_points + b.piece_points;
            a.points <- a.points + b.points;
            a.breaks <- a.breaks + b.breaks;
            a.closing <- a.closing + b.closing;
            a.dup <- a.dup + b.dup;
            a.point_bytes <- a.point_bytes + b.point_bytes;
            a.tri_bits <- a.tri_bits + b.tri_bits;
            a.tri_topo <- a.tri_topo + b.tri_topo;
            a.triangles <- a.triangles + b.triangles;
            a.feat_bytes <- a.feat_bytes + b.feat_bytes;
            a.id_bytes <- a.id_bytes + b.id_bytes;
            Array.iteri (fun q v -> a.delta.(q) <- a.delta.(q) + v) b.delta;
            Array.iteri (fun q v -> a.best.(q) <- a.best.(q) + v) b.best)
          by_cat;
        row name a)
      categories;
    Printf.printf "\nLargest classes (all tiers):\n";
    header ();
    let order = Array.init (Array.length m.classes) Fun.id in
    Array.sort
      (fun a b -> compare by_class.(b).point_bytes by_class.(a).point_bytes)
      order;
    Array.iteri
      (fun r i ->
        if r < 25 then
          row
            (Printf.sprintf "%s (%s)" m.classes.(i)
               categories.(category m.classes.(i)))
            by_class.(i))
      order;
    Printf.printf "\nLabel chunks: ";
    Array.iteri
      (fun k b ->
        if k < ntiers then
          Printf.printf "tier %d %d chunks %s MB; " k label_chunks.(k)
            (fmt_mb b)
        else
          Printf.printf
            "label set %d (tier %d, from zoom %g) %d chunks %s MB (%d bytes); "
            (k - ntiers) (M.label_tier_tier m k)
            (M.label_tier_min_zoom m k)
            label_chunks.(k) (fmt_mb b) b)
      label_bytes;
    print_newline ();
    Printf.printf "label sections (sampled):";
    Hashtbl.iter
      (fun k v -> Printf.printf " %s %s MB;" k (fmt_mb v))
      label_sections;
    print_newline ();
    Option.iter Map_label_variants.print label_variants;
    (match dump with
    | None -> ()
    | Some dir ->
        Array.iteri
          (fun k b ->
            let path =
              Filename.concat dir (Printf.sprintf "delta-tier%d.bin" k)
            in
            Out_channel.with_open_bin path (fun oc -> Buffer.output_buffer oc b))
          dumps;
        Out_channel.with_open_text (Filename.concat dir "delta-index.tsv")
          (fun oc ->
            List.iter
              (fun (t, i, o) -> Printf.fprintf oc "%d\t%d\t%d\n" t i o)
              (List.rev !dump_index)));
    0
  with
  | C.Format_error msg | Sys_error msg | Failure msg | Invalid_argument msg ->
    prerr_endline ("osmq: " ^ msg);
    1

let cmd =
  let manifest =
    Arg.(
      required
      & pos 0 (some file) None
      & info [] ~docv:"NAME.map" ~doc:"The map manifest.")
  in
  let every =
    Arg.(
      value & opt int 1
      & info [ "every" ] ~docv:"K" ~doc:"Read every K-th geometry chunk only.")
  in
  let limit =
    Arg.(
      value & opt int 0
      & info [ "limit" ] ~docv:"N"
          ~doc:"Read at most N geometry chunks (0: no limit).")
  in
  let dump =
    Arg.(
      value
      & opt (some dir) None
      & info [ "dump" ] ~docv:"DIR"
          ~doc:
            "Write the points of one read chunk in 20 as quantised deltas (0.1 \
             m, LEB128 zigzag) per tier, for compression tests.")
  in
  let variants =
    Arg.(
      value & flag
      & info [ "variants" ]
          ~doc:
            "Also measure other codings of the points of format 3 (BP32 block \
             variants, predictors, role streams, Rice codes, runs shared with \
             earlier features, other block sizes, split-stream Rice) and the \
             container's overhead: measurements, not formats.")
  in
  let values =
    Arg.(
      value
      & opt (some string) None
      & info [ "values" ] ~docv:"FILE"
          ~doc:
            "With --variants: write the zigzagged delta values of every read \
             chunk (u32 count, then the values, little-endian), for decoding \
             benchmarks.")
  in
  let triangles =
    Arg.(
      value & flag
      & info [ "triangles" ]
          ~doc:
            "Also measure the fill triangulations (screen tiles touched, as \
             stored and after Lawson flips; slivers; the triangle codec's \
             bytes; vertex cache misses of the drawn order and of Forsyth's) \
             and the borders shared between features by class: measurements, \
             nothing changes.")
  in
  let label_variants =
    Arg.(
      value & flag
      & info [ "label-variants" ]
          ~doc:
            "Also code the label chunks otherwise (compact fields, points on \
             the grid as varints, BP32 or Rice, grouped or by label, raw \
             deflate at several levels; tools/map_label_variants.ml): \
             measurements, not formats.")
  in
  Cmd.v
    (Cmd.info "map-sizes"
       ~doc:
         "Where the bytes of a chunked map go: per tier, class group and \
          class, the points, triangles, feature arrays and overheads, \
          duplicated points, and the bytes of the points coded as quantised \
          deltas (and with a rectangle prediction) at several quanta.")
    Term.(
      const map_sizes $ manifest $ every $ dump $ limit $ variants $ values
      $ triangles $ label_variants)

(* osmq map-index: a manifest of version 4 to 9 rewritten as version 6 (chunk format 2),
   7 (format 3, BLAKE2b-128), 8 (format 3, SHA-256/128) or 9 (8 with label sets and
   icons) (the manifest and its index file of pages), the data file untouched: the map
   keeps its content hash. *)
let map_index manifest out_dir name page_chunks =
  try
    let m = read_map manifest in
    let name =
      match name with
      | Some n -> n
      | None -> Filename.remove_extension (Filename.basename manifest)
    in
    let target = Filename.concat out_dir (name ^ ".map") in
    let m = { m with paging = M.unpaged } in
    (* The chunk hashes are the manifest's: the pages are hashed with the same function. *)
    let m, index =
      M.paginate ~page_chunks ~digest:Osm_render.Map_digest.digest m
        ~index:(name ^ ".mapidx")
    in
    M.check m;
    let path = Filename.concat out_dir (name ^ ".mapidx") in
    if m.paging.index = "" then (if Sys.file_exists path then Sys.remove path)
    else
      Out_channel.with_open_bin path (fun oc ->
          Out_channel.output_string oc index);
    let root = M.to_bytes m in
    Out_channel.with_open_bin target (fun oc ->
        Out_channel.output_bytes oc root);
    List.iter
      (fun ext ->
        let src = Filename.remove_extension manifest ^ ext in
        let dst = Filename.concat out_dir (name ^ ext) in
        if Sys.file_exists src && not (String.equal src dst) then
          let body = In_channel.with_open_bin src In_channel.input_all in
          Out_channel.with_open_bin dst (fun oc ->
              Out_channel.output_string oc body))
      Map_extras_cmd.sidecars;
    Printf.printf
      "wrote %s (%d bytes, version %d, %s) and %s; data file %s (not \
       rewritten: it must be next to the manifest)\n"
      target (Bytes.length root)
      (M.version_of ~extras:(M.has_extras m.extras) ~dashes:(M.has_dashes m)
         ~dash_widths:(M.has_dash_widths m)
         ~merged_sets:(M.has_merged_sets m.extras)
         ~patterns:(M.has_patterns m) ~offsets:(M.has_offsets m)
         ~label_ext:(M.has_label_ext m) ~data_parts:(M.has_data_parts m)
         ~icons_file:(M.has_icons_file m) ~chunk_format:m.chunk_format
         ~content_hash:m.content_hash ())
      (M.content_hash_name m.content_hash)
      (if m.paging.index = "" then "no index file (no tier has pages)"
       else
         Printf.sprintf "%s (%d bytes, %d pages)" m.paging.index
           (String.length index)
           (Array.length m.paging.pages))
      m.data;
    Array.iteri
      (fun k (t : M.tier) ->
        Printf.printf
          "  tier %d: %d chunks, page level %d, %d label chunks, page level %d\n"
          k t.chunk_count (M.page_level m k) m.label_tiers.(k).label_count
          (M.label_page_level m k))
      m.tiers;
    for j = Array.length m.tiers to Array.length m.label_tiers - 1 do
      Printf.printf
        "  label set %d (tier %d, from zoom %g): %d label chunks, page level %d\n"
        (j - Array.length m.tiers)
        (M.label_tier_tier m j)
        (M.label_tier_min_zoom m j)
        m.label_tiers.(j).label_count (M.label_page_level m j)
    done;
    0
  with
  | C.Format_error msg | Sys_error msg | Failure msg | Invalid_argument msg ->
    prerr_endline ("osmq: " ^ msg);
    1

let index_cmd =
  let manifest =
    Arg.(
      required
      & pos 0 (some file) None
      & info [] ~docv:"NAME.map" ~doc:"The map manifest (version 4 to 9).")
  in
  let out =
    Arg.(
      required
      & opt (some dir) None
      & info [ "out" ] ~docv:"DIR"
          ~doc:"Where to write the manifest and its index file.")
  in
  let name =
    Arg.(
      value
      & opt (some string) None
      & info [ "name" ] ~docv:"NAME"
          ~doc:"Base name of the files written (default: the manifest's).")
  in
  let page_chunks =
    Arg.(
      value & opt int 256
      & info [ "page-chunks" ] ~docv:"N"
          ~doc:"Chunks per page (rounded up to a power of the fanout).")
  in
  Cmd.v
    (Cmd.info "map-index"
       ~doc:
         "Rewrites a chunked map's manifest as version 6 (chunk format 2), 7 \
          (format 3, BLAKE2b-128 hashes) or 8 (format 3, SHA-256/128 hashes; 9 \
          with label sets, 10 with dashes; the map keeps its hash): a small \
          manifest and an index file of pages (NAME.mapidx) holding the chunk \
          records of the large tiers. The data file is not rewritten.")
    Term.(const map_index $ manifest $ out $ name $ page_chunks)

(* ---- osmq map-split ---- *)

let same_file a b =
  if not (Sys.file_exists a && Sys.file_exists b) then false
  else
    let sa = Unix.stat a and sb = Unix.stat b in
    sa.st_dev = sb.st_dev && sa.st_ino = sb.st_ino

let copy_file ~src ~dst =
  if same_file src dst then ()
  else
    let buf = Bytes.create (1 lsl 20) in
    In_channel.with_open_bin src (fun ic ->
        Out_channel.with_open_bin dst (fun oc ->
            let rec loop () =
              let n = In_channel.input ic buf 0 (Bytes.length buf) in
              if n > 0 then begin
                Out_channel.output oc buf 0 n;
                loop ()
              end
            in
            loop ()))

let stream_range ~ic ~oc ~length =
  let buf = Bytes.create (1 lsl 20) in
  let rem = ref length in
  while !rem > 0. do
    let want = int_of_float (Float.min (float (Bytes.length buf)) !rem) in
    let n = In_channel.input ic buf 0 want in
    if n = 0 then failwith "truncated source .chunks file";
    Out_channel.output oc buf 0 n;
    rem := !rem -. float n
  done

let map_split manifest out_dir name max_mb max_bytes icons =
  try
    let max_bytes =
      match max_bytes with Some b -> b | None -> float max_mb *. 1048576.
    in
    if not (Float.is_finite max_bytes && max_bytes > 0.) then
      failwith "max part size must be positive";
    let m = read_map manifest in
    let src_dir = Filename.dirname manifest in
    let name =
      match name with
      | Some n -> n
      | None -> Filename.remove_extension (Filename.basename manifest)
    in
    let dst_manifest = Filename.concat out_dir (name ^ ".map") in
    let dst_data_name = name ^ ".chunks" in
    let dst_data = Filename.concat out_dir dst_data_name in
    let src_data = Filename.concat src_dir m.data in
    if same_file manifest dst_manifest || same_file src_data dst_data then
      failwith "output must be in a different directory or use another --name";
    if Array.length m.data_parts > 0 then
      failwith "source map is already split; split from the unsplit .chunks";
    let src_size = Int64.to_float (Unix.LargeFile.stat src_data).st_size in
    if src_size <> m.data_length then
      failwith
        (Printf.sprintf "%s: %.0f bytes on disk, manifest says %.0f" src_data
           src_size m.data_length);
    let spans =
      List.init (Array.length m.chunks) (fun i ->
          let c = m.chunks.(i) in
          (c.offset, c.length))
    in
    let cuts =
      Map_format.Parts.plan_cuts ~max_bytes ~total:m.data_length spans
    in
    let n_parts = Array.length cuts + 1 in
    let dst_index_name =
      if String.equal m.paging.index "" then "" else name ^ ".mapidx"
    in
    (* Named after its contents: the same file for all the maps with these icons. *)
    let icon_paths = M.icon_paths m.extras in
    let icons =
      icons && Array.length m.extras.icons > 0 && not (M.has_icons_file m)
    in
    let icons_file =
      if icons then
        "icons-"
        ^ String.sub Digest.BLAKE128.(to_hex (string icon_paths)) 0 16
        ^ ".txt"
      else m.extras.icons_file
    in
    let m' =
      {
        m with
        extras = { m.extras with icons_file };
        data = dst_data_name;
        data_parts = cuts;
        paging = { m.paging with index = dst_index_name };
      }
    in
    M.check m';
    (* Stream-slice source .chunks into part files. *)
    In_channel.with_open_bin src_data (fun ic ->
        for p = 0 to n_parts - 1 do
          let start = if p = 0 then 0. else cuts.(p - 1) in
          let stop = Map_format.Parts.part_end cuts ~total:m.data_length p in
          let part_path = Map_format.Parts.part_url dst_data p in
          Out_channel.with_open_bin part_path (fun oc ->
              stream_range ~ic ~oc ~length:(stop -. start))
        done);
    if not (String.equal m.paging.index "") then
      copy_file
        ~src:(Filename.concat src_dir m.paging.index)
        ~dst:(Filename.concat out_dir dst_index_name);
    List.iter
      (fun ext ->
        let src = Filename.remove_extension manifest ^ ext in
        if Sys.file_exists src then
          copy_file ~src ~dst:(Filename.concat out_dir (name ^ ext)))
      Map_extras_cmd.sidecars;
    if icons then
      Out_channel.with_open_bin (Filename.concat out_dir icons_file) (fun oc ->
          Out_channel.output_string oc icon_paths)
    else if M.has_icons_file m then
      copy_file
        ~src:(Filename.concat src_dir icons_file)
        ~dst:(Filename.concat out_dir icons_file);
    let root = M.to_bytes m' in
    Out_channel.with_open_bin dst_manifest (fun oc ->
        Out_channel.output_bytes oc root);
    let sizes =
      Array.init n_parts (fun p ->
          let start = if p = 0 then 0. else cuts.(p - 1) in
          let stop = Map_format.Parts.part_end cuts ~total:m.data_length p in
          stop -. start)
    in
    let max_part = Array.fold_left Float.max 0. sizes in
    Printf.printf
      "wrote %s (%d bytes, version %d) and %d part(s) of %s (total %.2f MiB, \
       max part %.2f MiB)%s\n"
      dst_manifest (Bytes.length root)
      (M.version_of ~extras:(M.has_extras m'.extras) ~dashes:(M.has_dashes m')
         ~dash_widths:(M.has_dash_widths m')
         ~merged_sets:(M.has_merged_sets m'.extras)
         ~patterns:(M.has_patterns m') ~offsets:(M.has_offsets m')
         ~label_ext:(M.has_label_ext m') ~data_parts:(M.has_data_parts m')
         ~icons_file:(M.has_icons_file m') ~chunk_format:m'.chunk_format
         ~content_hash:m'.content_hash ())
      n_parts dst_data_name
      (m.data_length /. 1048576.)
      (max_part /. 1048576.)
      (if String.equal dst_index_name "" then ""
       else Printf.sprintf "; copied %s unchanged" dst_index_name);
    0
  with
  | C.Format_error msg | Sys_error msg | Failure msg | Invalid_argument msg ->
    prerr_endline ("osmq: " ^ msg);
    1

let split_cmd =
  let manifest =
    Arg.(
      required
      & pos 0 (some file) None
      & info [] ~docv:"NAME.map" ~doc:"The map manifest to split.")
  in
  let out =
    Arg.(
      required
      & opt (some dir) None
      & info [ "out" ] ~docv:"DIR"
          ~doc:"Output directory for the manifest, index, and part files.")
  in
  let name =
    Arg.(
      value
      & opt (some string) None
      & info [ "name" ] ~docv:"NAME"
          ~doc:"Base name of the files written (default: the manifest's).")
  in
  let max_mb =
    Arg.(
      value & opt int 480
      & info [ "max-mb" ] ~docv:"MIB"
          ~doc:
            "Maximum part size in MiB (default 480, below Cloudflare's 512 MB \
             cacheable limit).")
  in
  let max_bytes =
    Arg.(
      value
      & opt (some float) None
      & info [ "max-bytes" ] ~docv:"BYTES"
          ~doc:"Exact maximum part size in bytes (overrides --max-mb).")
  in
  let icons =
    Arg.(
      value & flag
      & info [ "icons-file" ]
          ~doc:
            "Move the paths of the icons of the points of interest out of the \
             manifest, to icons-HASH.txt next to it (version 16): the client \
             loads them once the map has started.")
  in
  Cmd.v
    (Cmd.info "map-split"
       ~doc:
         "Split a chunked map's .chunks file at chunk boundaries into parts of \
          at most --max-mb MiB (NAME.chunks, NAME.001.chunks, ...), recording \
          cut points in NAME.map (version 15) without rewriting NAME.mapidx.")
    Term.(const map_split $ manifest $ out $ name $ max_mb $ max_bytes $ icons)
