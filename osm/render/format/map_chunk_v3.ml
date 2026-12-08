type layout = Raw | Open | Closed

type group = {
  cls : int;
  bucket : int;
  layout : layout;
  point_first : int;
  point_count : int;
  index_first : int;
  index_count : int;
  feature_first : int;
  feature_count : int;
}

type coded = { topology : string; bits : string }

type head = {
  tier : int;
  origin_x : float;
  origin_y : float;
  box : Map_chunk.box;
  quantum : float;
  groups : group array;
}

type t = {
  head : head;
  part_lens : int array;
  multi_parts : (int * int) array;
  anchors : int array;
  deltas : int array;
  coded : coded;
  feat_info : int array;
  feat_id : int64 array;
}

let magic = "OSMCHUNK"
let version = 3
let fail fmt = Printf.ksprintf (fun s -> raise (Container.Format_error s)) fmt

let layout_code = function Raw -> 0 | Open -> 1 | Closed -> 2
let layout_of_code = function 0 -> Raw | 1 -> Open | 2 -> Closed | n -> fail "group: invalid layout %d" n

(* Unpacked points per part of [l] stored vertices. *)
let layout_extra = function Raw -> 0 | Open -> 1 | Closed -> 2
let min_part = function Raw | Closed -> 3 | Open -> 2

let features h = Array.fold_left (fun n g -> n + g.feature_count) 0 h.groups
let points h = Array.fold_left (fun n g -> n + g.point_count) 0 h.groups
let index_count h = Array.fold_left (fun n g -> n + g.index_count) 0 h.groups

(* ---- Checks ---- *)

let check_header h =
  let finite = Float.is_finite in
  if not (finite h.origin_x && finite h.origin_y && finite h.quantum && h.quantum > 0.) then
    fail "chunk: non-finite origin or quantum";
  let b = h.box in
  if not (finite b.min_x && finite b.min_y && finite b.max_x && finite b.max_y) then fail "chunk: non-finite box";
  if h.tier < 0 then fail "chunk: tier %d" h.tier

(* §4.7.3: sorted by (cls, bucket), non-negative, contiguous, index counts of whole
   triangles. *)
let check_groups groups =
  let np = ref 0 and ni = ref 0 and nf = ref 0 in
  Array.iteri
    (fun k g ->
      if k > 0 then begin
        let p = groups.(k - 1) in
        if p.cls > g.cls || (p.cls = g.cls && p.bucket >= g.bucket) then fail "group %d: not sorted" k
      end;
      if g.cls < 0 || g.bucket < 0 || g.point_first < 0 || g.point_count < 0 || g.index_first < 0 || g.index_count < 0
         || g.feature_first < 0 || g.feature_count < 0
      then fail "group %d: negative field" k;
      (* The v2 feat_info holds them in 8 and 4 bits (§4.6). *)
      if g.cls > 255 || g.bucket > 15 then fail "group %d: class %d, bucket %d" k g.cls g.bucket;
      if g.point_first <> !np || g.index_first <> !ni || g.feature_first <> !nf then fail "group %d: ranges are not contiguous" k;
      if g.index_count mod 3 <> 0 then fail "group %d: index count is not a multiple of 3" k;
      np := !np + g.point_count;
      ni := !ni + g.index_count;
      nf := !nf + g.feature_count)
    groups

(* Per feature, its extra parts (§4.7.4). *)
let extra_parts multi_parts nf =
  let a = Array.make nf 0 and previous = ref (-1) in
  Array.iter
    (fun (i, extra) ->
      if i <= !previous || i >= nf || extra < 1 then fail "invalid multi_parts entry (%d, %d)" i extra;
      a.(i) <- extra;
      previous := i)
    multi_parts;
  a

(* §4.7.5: the parts of every group, their lengths and the unpacked point counts. The
   number of stored vertices. *)
let check_parts groups extra part_lens =
  let part = ref 0 and stored = ref 0 in
  let np = Array.length part_lens in
  Array.iteri
    (fun k g ->
      let unpacked = ref 0 and min_len = min_part g.layout and add = layout_extra g.layout in
      for f = g.feature_first to g.feature_first + g.feature_count - 1 do
        let n = 1 + extra.(f) in
        if n > np - !part then fail "group %d: parts beyond part_lens" k;
        for p = !part to !part + n - 1 do
          let l = part_lens.(p) in
          if l < min_len then fail "feature %d: part of %d vertices" f l;
          unpacked := !unpacked + l + add;
          stored := !stored + l
        done;
        part := !part + n
      done;
      if !unpacked <> g.point_count then fail "group %d: %d unpacked points, %d announced" k !unpacked g.point_count)
    groups;
  if !part <> np then fail "part_lens: %d parts for %d" np !part;
  !stored

let check t =
  let h = t.head in
  check_header h;
  check_groups h.groups;
  let nf = features h in
  if Array.length t.feat_info <> nf || Array.length t.feat_id <> nf then fail "feature metadata: %d features" nf;
  if Array.length t.anchors <> 2 * nf then fail "anchors: %d values for %d features" (Array.length t.anchors) nf;
  let extra = extra_parts t.multi_parts nf in
  let parts = Array.fold_left ( + ) nf extra in
  if Array.length t.part_lens <> parts then fail "part_lens: %d values for %d parts" (Array.length t.part_lens) parts;
  let stored = check_parts h.groups extra t.part_lens in
  if Array.length t.deltas <> 2 * (stored - nf) then fail "deltas: %d values for %d" (Array.length t.deltas) (2 * (stored - nf));
  Array.iteri (fun i v -> if v < 0 || v > 7 then fail "feature info %d outside 3 bits" i) t.feat_info

(* ---- Writing ---- *)

let groups_payload groups =
  let a = Bigarray.Array1.create Bigarray.int32 Bigarray.c_layout (9 * Array.length groups) in
  Array.iteri
    (fun k g ->
      List.iteri
        (fun i v -> a.{(9 * k) + i} <- Int32.of_int v)
        [ g.cls; g.bucket; layout_code g.layout; g.point_first; g.point_count; g.index_first; g.index_count;
          g.feature_first; g.feature_count ])
    groups;
  a

let zigzag_values a = Array.map Bp32.zigzag32 a

let to_bytes t =
  check t;
  let h = t.head in
  let chunk =
    Bigarray.Array1.of_array Bigarray.float64 Bigarray.c_layout
      [| float h.tier; h.origin_x; h.origin_y; h.box.min_x; h.box.min_y; h.box.max_x; h.box.max_y; h.quantum |]
  in
  Container.to_bytes ~magic ~version
    [
      ("chunk", Container.F64 chunk);
      ("groups", Container.I32 (groups_payload h.groups));
      ("part_lens", Container.Bytes (Bp32.encode t.part_lens));
      ("multi_parts", Container.Bytes (Bp32.encode_multi_parts t.multi_parts));
      ("pt_anchors_rice", Container.Bytes (Rice32.encode (zigzag_values t.anchors)));
      ("pt_deltas_rice", Container.Bytes (Rice32.encode (zigzag_values t.deltas)));
      ("tri_topology", Container.Bytes t.coded.topology);
      ("tri_bits", Container.Bytes t.coded.bits);
      ("feat_info_rle", Container.Bytes (Bp32.encode_rle3 t.feat_info));
      ("feat_id_delta", Container.Bytes (Bp32.encode_deltas64 t.feat_id));
    ]

(* ---- Reading ---- *)

let older = "a chunk of an older map: rebuild the map with osmq render-chunks"

let sections =
  [
    ("chunk", (Container.F64 : Container.dtype)); ("groups", I32); ("part_lens", U8); ("multi_parts", U8);
    ("pt_anchors_rice", U8); ("pt_deltas_rice", U8); ("tri_topology", U8); ("tri_bits", U8); ("feat_info_rle", U8);
    ("feat_id_delta", U8);
  ]

(* The first maps of format 3 had their points in BP32 (sections pt_anchors and
   pt_deltas): refused by name, before anything is decoded. *)
let bp32_points = "a chunk of an older format-3 map (BP32 points): rebuild the map with osmq render-chunks --format-v3"

let wrap f = try f () with Bp32.Format_error m -> fail "%s" m

let head_of c =
  if Container.find c "pt_anchors" <> None || Container.find c "pt_deltas" <> None then fail "%s" bp32_points;
  List.iter
    (fun (name, dtype) ->
      match Container.find c name with
      | Some e when e.dtype = dtype -> ()
      | Some _ -> fail "%s: wrong element type" name
      | None -> fail "%s: missing" name)
    sections;
  let h = Container.f64s c "chunk" in
  if Bigarray.Array1.dim h <> 8 then fail "chunk: expected 8 values";
  let g = Container.i32s c "groups" in
  if Bigarray.Array1.dim g mod 9 <> 0 then fail "groups: values are not a multiple of 9";
  let groups =
    Array.init (Bigarray.Array1.dim g / 9) (fun k ->
        let v i = Int32.to_int g.{(9 * k) + i} in
        {
          cls = v 0;
          bucket = v 1;
          layout = layout_of_code (v 2);
          point_first = v 3;
          point_count = v 4;
          index_first = v 5;
          index_count = v 6;
          feature_first = v 7;
          feature_count = v 8;
        })
  in
  let tier = h.{0} in
  if not (Float.is_integer tier && tier >= 0. && tier < 256.) then fail "chunk: tier %g" tier;
  let head =
    {
      tier = int_of_float tier;
      origin_x = h.{1};
      origin_y = h.{2};
      box = { Map_chunk.min_x = h.{3}; min_y = h.{4}; max_x = h.{5}; max_y = h.{6} };
      quantum = h.{7};
      groups;
    }
  in
  check_header head;
  check_groups groups;
  head

let read_head src = head_of (Container.read ~older ~magic ~version src)

let metadata c head =
  let nf = features head in
  wrap (fun () ->
      ( Bp32.decode_rle3 (Container.bytes c "feat_info_rle") ~count:nf,
        Bp32.decode_deltas64 (Container.bytes c "feat_id_delta") ~count:nf ))

let read_metadata src head = metadata (Container.read ~older ~magic ~version src) head

let read src =
  let c = Container.read ~older ~magic ~version src in
  let head = head_of c in
  wrap (fun () ->
      let nf = features head in
      (* The anchors first: the decoder checks that its section can hold 2 nf values
         before allocating them, which bounds the per-feature arrays below by the
         data (nf comes from the groups, up to 2^31 in a hostile chunk). *)
      let anchors = Rice32.decode_zigzag (Container.bytes c "pt_anchors_rice") ~count:(2 * nf) in
      let multi_parts = Bp32.decode_multi_parts (Container.bytes c "multi_parts") in
      let extra = extra_parts multi_parts nf in
      let parts = Array.fold_left ( + ) nf extra in
      let part_lens = Bp32.decode (Container.bytes c "part_lens") ~count:parts in
      let stored = check_parts head.groups extra part_lens in
      let deltas = Rice32.decode_zigzag (Container.bytes c "pt_deltas_rice") ~count:(2 * (stored - nf)) in
      let feat_info, feat_id = metadata c head in
      let t =
        {
          head;
          part_lens;
          multi_parts;
          anchors;
          deltas;
          coded = { topology = Container.bytes c "tri_topology"; bits = Container.bytes c "tri_bits" };
          feat_info;
          feat_id;
        }
      in
      check t;
      t)

(* ---- From and to the v2 chunk ---- *)

module Ints = struct
  type t = { mutable a : int array; mutable n : int }

  let create () = { a = Array.make 1024 0; n = 0 }

  let add t x =
    if t.n = Array.length t.a then begin
      let b = Array.make (2 * t.n) 0 in
      Array.blit t.a 0 b 0 t.n;
      t.a <- b
    end;
    Array.unsafe_set t.a t.n x;
    t.n <- t.n + 1

  let contents t = Array.sub t.a 0 t.n
end

let type_code = function Map_chunk.Node -> 0 | Way -> 1 | Relation -> 2 | Sea -> 3
let type_of_code = function 0 -> Map_chunk.Node | 1 -> Way | 2 -> Relation | _ -> Sea

let info_code osm_type ~piece = type_code osm_type lor if piece then 4 else 0
let info_code_v2 v = info_code (Map_chunk.info_osm_type v) ~piece:(Map_chunk.info_piece v)

let info_value g code =
  Map_chunk.info ~cls:g.cls ~bucket:g.bucket ~osm_type:(type_of_code (code land 3)) ~piece:(code land 4 <> 0)

let of_chunk ~quantum (c : Map_chunk.t) =
  if not (Float.is_finite quantum && quantum > 0.) then invalid_arg "Map_chunk_v3.of_chunk: quantum";
  let bad fmt = Printf.ksprintf (fun s -> invalid_arg ("Map_chunk_v3.of_chunk: " ^ s)) fmt in
  let np = Map_chunk.points c and nf = Bigarray.Array1.dim c.feat_point in
  let pts = c.points in
  let is_break i = Map_pack.is_break pts.{2 * i} in
  (* Global quantised coordinates of the points (breaks: 0, never read). *)
  let qx = Array.make np 0 and qy = Array.make np 0 in
  let x0 = ref max_int and y0 = ref max_int and x1 = ref min_int and y1 = ref min_int in
  for i = 0 to np - 1 do
    if not (is_break i) then begin
      let x = Float.to_int (Float.round ((pts.{2 * i} +. c.origin_x) /. quantum))
      and y = Float.to_int (Float.round ((pts.{(2 * i) + 1} +. c.origin_y) /. quantum)) in
      qx.(i) <- x;
      qy.(i) <- y;
      if x < !x0 then x0 := x;
      if x > !x1 then x1 := x;
      if y < !y0 then y0 := y;
      if y > !y1 then y1 := y
    end
  done;
  let empty = !x0 > !x1 in
  let oxq = if empty then 0 else Float.to_int (Float.round (float (!x0 + !x1) /. 2.))
  and oyq = if empty then 0 else Float.to_int (Float.round (float (!y0 + !y1) /. 2.)) in
  let ox = float oxq *. quantum and oy = float oyq *. quantum in
  let box =
    if empty then Map_chunk.empty_box
    else
      {
        Map_chunk.min_x = float !x0 *. quantum;
        min_y = float !y0 *. quantum;
        max_x = float !x1 *. quantum;
        max_y = float !y1 *. quantum;
      }
  in
  let part_lens = Ints.create () and deltas = Ints.create () and multi = Ints.create () in
  let anchors = Array.make (2 * nf) 0 in
  let feat_end f (g : Map_chunk.group) =
    if f + 1 < g.feature_first + g.feature_count then Int32.to_int c.feat_point.{f + 1} else g.point_first + g.point_count
  in
  let same i j = pts.{2 * i} = pts.{2 * j} && pts.{(2 * i) + 1} = pts.{(2 * j) + 1} in
  let groups =
    Array.map
      (fun (g : Map_chunk.group) ->
        let first = g.point_first and last = g.point_first + g.point_count in
        let breaks = ref false in
        for i = first to last - 1 do
          if is_break i then breaks := true
        done;
        (* Layout: no break at all, Raw; parts all rings (the first vertex repeated
           last), Closed; else Open (closing vertices kept as vertices). *)
        let layout =
          if not !breaks then Raw
          else begin
            let rings = ref true and start = ref first in
            for i = first to last - 1 do
              if is_break i then begin
                let l = i - !start in
                if l < 4 || not (same !start (i - 1)) then rings := false;
                start := i + 1
              end
            done;
            if !rings then Closed else Open
          end
        in
        let px = ref 0 and py = ref 0 and ax = ref 0 and ay = ref 0 in
        for f = g.feature_first to g.feature_first + g.feature_count - 1 do
          let a = Int32.to_int c.feat_point.{f} and e = feat_end f g in
          if a >= e then bad "feature %d has no point" f;
          let nparts = ref 0 and first_vertex = ref true in
          let emit i =
            let x = qx.(i) - oxq and y = qy.(i) - oyq in
            if !first_vertex then begin
              anchors.(2 * f) <- x - !ax;
              anchors.((2 * f) + 1) <- y - !ay;
              ax := x;
              ay := y;
              first_vertex := false
            end
            else begin
              Ints.add deltas (x - !px);
              Ints.add deltas (y - !py)
            end;
            px := x;
            py := y
          in
          let part s l =
            if l < min_part layout then bad "feature %d: part of %d vertices in a %s group" f l
                (match layout with Raw -> "Raw" | Open -> "Open" | Closed -> "Closed");
            Ints.add part_lens l;
            for i = s to s + l - 1 do
              emit i
            done;
            incr nparts
          in
          (match layout with
          | Raw -> part a (e - a)
          | Open | Closed ->
              if not (is_break (e - 1)) then bad "feature %d does not end with a break" f;
              let start = ref a in
              for i = a to e - 1 do
                if is_break i then begin
                  let l = i - !start in
                  (* Closed: the repeated first vertex is not stored. *)
                  part !start (if layout = Closed then l - 1 else l);
                  start := i + 1
                end
              done);
          if !nparts > 1 then begin
            Ints.add multi f;
            Ints.add multi (!nparts - 1)
          end
        done;
        {
          cls = g.cls;
          bucket = g.bucket;
          layout;
          point_first = g.point_first;
          point_count = g.point_count;
          index_first = g.index_first;
          index_count = g.index_count;
          feature_first = g.feature_first;
          feature_count = g.feature_count;
        })
      c.groups
  in
  let multi = Ints.contents multi in
  let t =
    {
      head = { tier = c.tier; origin_x = ox; origin_y = oy; box; quantum; groups };
      part_lens = Ints.contents part_lens;
      multi_parts = Array.init (Array.length multi / 2) (fun k -> (multi.(2 * k), multi.((2 * k) + 1)));
      anchors;
      deltas = Ints.contents deltas;
      coded = { topology = c.coded.topology; bits = c.coded.bits };
      feat_info = Array.init nf (fun i -> info_code_v2 c.feat_info.{i});
      feat_id = Array.init nf (fun i -> Int64.of_float c.feat_id.{i});
    }
  in
  (* The metadata is lossless only when feat_info repeats its group's class and bucket. *)
  Array.iter
    (fun (g : Map_chunk.group) ->
      for f = g.feature_first to g.feature_first + g.feature_count - 1 do
        let v = c.feat_info.{f} in
        if Map_chunk.info_cls v <> g.cls || Map_chunk.info_bucket v <> g.bucket then bad "feature %d: info of another group" f
      done)
    c.groups;
  t

let v2_groups (h : head) =
  Array.map
    (fun g ->
      {
        Map_chunk.cls = g.cls;
        bucket = g.bucket;
        point_first = g.point_first;
        point_count = g.point_count;
        index_first = g.index_first;
        index_count = g.index_count;
        feature_first = g.feature_first;
        feature_count = g.feature_count;
      })
    h.groups

(* Signed 32-bit wrap of the cursors, as the Rust decoder's [i32] arithmetic (identity
   with 32-bit ints; with 31-bit ones, coordinates beyond 2{^30} cannot be held). *)
let wrap32 =
  if Sys.int_size > 32 then fun x -> (x lsl (Sys.int_size - 32)) asr (Sys.int_size - 32) else fun x -> x

let to_chunk (t : t) =
  check t;
  let h = t.head in
  let np = points h and nf = features h in
  let q = h.quantum in
  let pts = Bigarray.Array1.create Bigarray.float32 Bigarray.c_layout (2 * np) in
  let feat_point = Bigarray.Array1.create Bigarray.int32 Bigarray.c_layout nf in
  let feat_info = Bigarray.Array1.create Bigarray.int32 Bigarray.c_layout nf in
  let feat_id = Bigarray.Array1.create Bigarray.float64 Bigarray.c_layout nf in
  let extra = extra_parts t.multi_parts nf in
  let point = ref 0 and delta = ref 0 and part = ref 0 in
  let emit x y =
    Bigarray.Array1.unsafe_set pts (2 * !point) (float x *. q);
    Bigarray.Array1.unsafe_set pts ((2 * !point) + 1) (float y *. q);
    incr point
  in
  let emit_break () =
    pts.{2 * !point} <- Map_pack.break;
    pts.{(2 * !point) + 1} <- Map_pack.break;
    incr point
  in
  Array.iter
    (fun g ->
      let ax = ref 0 and ay = ref 0 in
      for f = g.feature_first to g.feature_first + g.feature_count - 1 do
        ax := wrap32 (!ax + t.anchors.(2 * f));
        ay := wrap32 (!ay + t.anchors.((2 * f) + 1));
        feat_point.{f} <- Int32.of_int !point;
        feat_info.{f} <- info_value g t.feat_info.(f);
        feat_id.{f} <- Int64.to_float t.feat_id.(f);
        let px = ref !ax and py = ref !ay in
        for p = 0 to extra.(f) do
          let length = t.part_lens.(!part) in
          incr part;
          let fx = ref 0 and fy = ref 0 in
          for v = 0 to length - 1 do
            if v > 0 || p > 0 then begin
              px := wrap32 (!px + t.deltas.(!delta));
              py := wrap32 (!py + t.deltas.(!delta + 1));
              delta := !delta + 2
            end;
            if v = 0 then begin
              fx := !px;
              fy := !py
            end;
            emit !px !py
          done;
          match g.layout with
          | Raw -> ()
          | Open -> emit_break ()
          | Closed ->
              emit !fx !fy;
              emit_break ()
        done
      done)
    h.groups;
  {
    Map_chunk.tier = h.tier;
    origin_x = h.origin_x;
    origin_y = h.origin_y;
    box = h.box;
    points = pts;
    groups = v2_groups h;
    coded = { Map_chunk.topology = t.coded.topology; bits = t.coded.bits };
    feat_point;
    feat_info;
    feat_id;
  }

