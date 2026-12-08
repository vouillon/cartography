(* Map chunk format v3 (Bp32, Map_chunk_v3): property tests of the codecs (BP32 at every
   width and length, against a bit-by-bit reference; RLE, id deltas, multi_parts), v3
   round trips (random groups of the three layouts, multi-part features, holes, large
   extents), v2 -> v3 -> v2 invariants (synthetic chunks, and every geometry chunk of
   the maps given on the command line), malformed input rejected with Format_error
   only. *)

open Map_format

let source b = Container.source_of_string (Bytes.unsafe_to_string b)
let count = ref 0

let check name ok =
  incr count;
  if not ok then begin
    Printf.printf "FAIL %s\n%!" name;
    exit 1
  end

(* ---- BP32 ---- *)

(* The reference: one bit at a time. *)
let ref_decode s ~count =
  let out = Array.make count 0 and at = ref 0 in
  let d = ref 0 in
  while !d < count do
    let n = min 32 (count - !d) in
    if !at >= String.length s then raise (Bp32.Format_error "header");
    let bw = Char.code s.[!at] in
    incr at;
    if bw > 32 then raise (Bp32.Format_error "bw");
    let bytes = ((n * bw) + 7) / 8 in
    if !at + bytes > String.length s then raise (Bp32.Format_error "payload");
    let bit k = (Char.code s.[!at + (k / 8)] lsr (k mod 8)) land 1 in
    for i = 0 to n - 1 do
      let v = ref 0 in
      for j = 0 to bw - 1 do
        v := !v lor (bit ((i * bw) + j) lsl j)
      done;
      out.(!d + i) <- !v
    done;
    for k = n * bw to (8 * bytes) - 1 do
      if bit k <> 0 then raise (Bp32.Format_error "padding")
    done;
    at := !at + bytes;
    d := !d + n
  done;
  if !at <> String.length s then raise (Bp32.Format_error "trailing");
  out

let gen_width_values =
  QCheck.Gen.(
    let* n = oneof [ int_range 0 4; int_range 0 100; int_range 31 33; int_range 60 70; int_range 0 3000 ] in
    let* widths = list_size (return ((n + 31) / 32)) (int_range 0 32) in
    let widths = Array.of_list widths in
    let* vals =
      list_size (return n)
        (let* r = int_range 0 0x3fff_ffff and* r2 = int_range 0 3 in
         return ((r lsl 2) lor r2))
    in
    return
      (Array.of_list
         (List.mapi
            (fun i v ->
              let w = widths.(i / 32) in
              if w = 0 then 0 else v land ((1 lsl w) - 1) lor (if i mod 7 = 0 then 1 lsl (w - 1) else 0))
            vals)))

let bp32_tests =
  QCheck.
    [
      Test.make ~name:"bp32: decode (encode v) = v and = reference, every width and length" ~count:2000
        (make gen_width_values) (fun v ->
          let s = Bp32.encode v in
          Bp32.decode s ~count:(Array.length v) = v && ref_decode s ~count:(Array.length v) = v);
      Test.make ~name:"bp32: decode_into at an offset of a larger string" ~count:300 (make gen_width_values) (fun v ->
          let s = Bp32.encode v in
          let big = "xyz" ^ s ^ "tail" and out = Array.make (Array.length v + 5) (-1) in
          Bp32.decode_into big ~pos:3 ~len:(String.length s) ~count:(Array.length v) out ~dst:2;
          Array.sub out 2 (Array.length v) = v && out.(0) = -1 && out.(Array.length v + 2) = -1);
      Test.make ~name:"bp32: mutated or truncated streams: same outcome as the reference" ~count:3000
        (make
           Gen.(
             let* v = gen_width_values and* k = int_range 0 1000 and* b = int_range 0 255 and* kind = int_range 0 3 in
             return (v, k, b, kind)))
        (fun (v, k, b, kind) ->
          let s = Bp32.encode v in
          let n = Array.length v in
          let s =
            match kind with
            | 0 when s <> "" -> String.sub s 0 (k mod String.length s)
            | 1 when s <> "" ->
                let by = Bytes.of_string s in
                Bytes.set by (k mod String.length s) (Char.chr b);
                Bytes.to_string by
            | 2 -> s ^ "\000"
            | _ -> s
          in
          let count = if kind = 3 then max 0 (n + (k mod 5) - 2) else n in
          let r f = match f () with x -> Ok x | exception Bp32.Format_error _ -> Error () in
          r (fun () -> Bp32.decode s ~count) = r (fun () -> ref_decode s ~count));
      Test.make ~name:"bp32: the byte and Int64 paths (forced): decode = reference, mutated streams too" ~count:1500
        (make
           Gen.(
             let* v = gen_width_values and* k = int_range 0 1000 and* b = int_range 0 255 and* path = int_range 1 2 in
             return (v, k, b, path)))
        (fun (v, k, b, path) ->
          let s = Bp32.encode v in
          let n = Array.length v in
          let m =
            if s = "" then s
            else
              let by = Bytes.of_string s in
              Bytes.set by (k mod String.length s) (Char.chr b);
              Bytes.to_string by
          in
          let r f = match f () with x -> Ok x | exception Bp32.Format_error _ -> Error () in
          Bp32.For_testing.path := path;
          Fun.protect
            ~finally:(fun () -> Bp32.For_testing.path := 0)
            (fun () ->
              Bp32.decode s ~count:n = v && r (fun () -> Bp32.decode m ~count:n) = r (fun () -> ref_decode m ~count:n)));
      Test.make ~name:"bp32: zigzag32 round trip and range" ~count:2000
        (make Gen.(oneof [ int_range (-1000) 1000; int_range (-(1 lsl 31)) ((1 lsl 31) - 1) ]))
        (fun d ->
          let z = Bp32.zigzag32 d in
          z >= 0 && z < 1 lsl 32 && Bp32.unzigzag32 z = d);
      Test.make ~name:"rle3: round trip" ~count:500
        (make Gen.(array_size (int_range 0 300) (oneof [ return 1; int_range 0 7 ])))
        (fun v -> Bp32.decode_rle3 (Bp32.encode_rle3 v) ~count:(Array.length v) = v);
      Test.make ~name:"deltas64: round trip (all of int64)" ~count:500
        (make Gen.(array_size (int_range 0 200) (oneof [ map Int64.of_int (int_range 0 100000); map Int64.of_int int; int64 ])))
        (fun v -> Bp32.decode_deltas64 (Bp32.encode_deltas64 v) ~count:(Array.length v) = v);
      Test.make ~name:"multi_parts: round trip" ~count:500
        (make Gen.(list_size (int_range 0 50) (pair (int_range 1 1000) (int_range 1 300))))
        (fun l ->
          let _, entries = List.fold_left (fun (f, acc) (d, e) -> (f + d, (f + d - 1, e) :: acc)) (0, []) l in
          let entries = Array.of_list (List.rev entries) in
          Bp32.decode_multi_parts (Bp32.encode_multi_parts entries) = entries);
    ]

let fixed_bp32 () =
  let fails f = match f () with _ -> false | exception Bp32.Format_error _ -> true in
  check "bp32: width 33 rejected" (fails (fun () -> Bp32.decode "\033\000\000\000\000\001" ~count:1));
  check "bp32: non-zero padding rejected" (fails (fun () -> Bp32.decode "\003\255" ~count:1));
  check "bp32: trailing byte rejected" (fails (fun () -> Bp32.decode "\000\000" ~count:1));
  check "bp32: missing header rejected" (fails (fun () -> Bp32.decode "" ~count:1));
  check "bp32: count 0 of an empty string" (Bp32.decode "" ~count:0 = [||]);
  check "bp32: all widths 32" (Bp32.decode (Bp32.encode (Array.make 70 ((1 lsl 32) - 1))) ~count:70 = Array.make 70 ((1 lsl 32) - 1));
  check "bp32: negative value refused"
    (match Bp32.encode [| -1 |] with _ -> false | exception Invalid_argument _ -> true);
  check "bp32: value of 33 bits refused"
    (match Bp32.encode [| 1 lsl 32 |] with _ -> false | exception Invalid_argument _ -> true);
  check "multi_parts: first entry absolute" (Bp32.decode_multi_parts (Bp32.encode_multi_parts [| (5, 2); (9, 1) |]) = [| (5, 2); (9, 1) |])

(* ---- Random v3 chunks ---- *)

let gen_delta =
  QCheck.Gen.(
    oneof_weighted
      [
        (20, int_range (-8) 8); (10, int_range (-300) 300); (4, int_range (-100_000) 100_000);
        (1, int_range (-(1 lsl 30)) (1 lsl 30));
      ])

let gen_v3 =
  QCheck.Gen.(
    let* ngroups = int_range 0 6 in
    let* specs =
      list_size (return ngroups)
        (let* layout = oneof_list [ Map_chunk_v3.Raw; Open; Closed ] and* nf = int_range 0 12 in
         let* feats =
           list_size (return nf)
             (let* nparts = oneof_weighted [ (8, return 1); (2, int_range 2 4) ] in
              list_size (return nparts) (int_range 0 9))
         in
         return (layout, feats))
    in
    let* tier = int_range 0 3 and* quantum = oneof_list [ 10.; 1.; 0.1; 0.05 ] in
    let point = ref 0 and feature = ref 0 and part_lens = ref [] and multi = ref [] in
    let groups =
      List.mapi
        (fun k (layout, feats) ->
          let p0 = !point and f0 = !feature in
          List.iter
            (fun parts ->
              if List.length parts > 1 then multi := (!feature, List.length parts - 1) :: !multi;
              List.iter
                (fun l ->
                  let l = l + Map_chunk_v3.(match layout with Raw | Closed -> 3 | Open -> 2) in
                  part_lens := l :: !part_lens;
                  point := !point + l + (match layout with Raw -> 0 | Open -> 1 | Closed -> 2))
                parts;
              incr feature)
            feats;
          {
            Map_chunk_v3.cls = k * 3;
            bucket = k mod 2;
            layout;
            point_first = p0;
            point_count = !point - p0;
            index_first = 0;
            index_count = 0;
            feature_first = f0;
            feature_count = !feature - f0;
          })
        specs
    in
    let part_lens = Array.of_list (List.rev !part_lens) in
    let nf = !feature in
    let stored = Array.fold_left ( + ) 0 part_lens in
    let* anchors = array_size (return (2 * nf)) gen_delta in
    let* deltas = array_size (return (2 * (stored - nf))) gen_delta in
    let* feat_info = array_size (return nf) (int_range 0 7) in
    let* feat_id = array_size (return nf) (oneof [ map Int64.of_int (int_range 0 1_000_000_000); int64 ]) in
    let* ox = float_range (-2e7) 2e7 and* oy = float_range (-2e7) 2e7 in
    return
      {
        Map_chunk_v3.head =
          {
            tier;
            origin_x = Float.round (ox /. quantum) *. quantum;
            origin_y = Float.round (oy /. quantum) *. quantum;
            box = { Map_chunk.min_x = ox; min_y = oy; max_x = ox +. 1.; max_y = oy +. 1. };
            quantum;
            groups = Array.of_list groups;
          };
        part_lens;
        multi_parts = Array.of_list (List.rev !multi);
        anchors;
        deltas;
        coded = { topology = ""; bits = "" };
        feat_info;
        feat_id;
      })

let v3_tests =
  QCheck.
    [
      Test.make ~name:"v3: read (to_bytes t) = t, bytes stable" ~count:500 (make gen_v3) (fun t ->
          let b = Map_chunk_v3.to_bytes t in
          let r = Map_chunk_v3.read (source b) in
          r = t && Bytes.equal b (Map_chunk_v3.to_bytes r)
          && Map_chunk_v3.read_head (source b) = t.head
          && Map_chunk_v3.read_metadata (source b) t.head = (t.feat_info, t.feat_id));
      Test.make ~name:"v3: to_chunk: GPU points, breaks and closing vertices per layout" ~count:300 (make gen_v3) (fun t ->
          let c = Map_chunk_v3.to_chunk t in
          Map_chunk.check c;
          let h = t.head in
          let ok = ref (Map_chunk.points c = Map_chunk_v3.points h) in
          let part = ref 0 and extra = Array.make (Map_chunk_v3.features h) 0 in
          Array.iter (fun (f, e) -> extra.(f) <- e) t.multi_parts;
          Array.iter
            (fun (g : Map_chunk_v3.group) ->
              for f = g.feature_first to g.feature_first + g.feature_count - 1 do
                let p = ref (Int32.to_int c.feat_point.{f}) in
                for _ = 0 to extra.(f) do
                  let l = t.part_lens.(!part) in
                  incr part;
                  let first = !p in
                  for i = first to first + l - 1 do
                    if Map_pack.is_break c.points.{2 * i} then ok := false
                  done;
                  p := !p + l;
                  (match g.layout with
                  | Raw -> ()
                  | Open ->
                      if not (Map_pack.is_break c.points.{2 * !p}) then ok := false;
                      incr p
                  | Closed ->
                      if c.points.{2 * !p} <> c.points.{2 * first} || c.points.{(2 * !p) + 1} <> c.points.{(2 * first) + 1} then
                        ok := false;
                      if not (Map_pack.is_break c.points.{2 * (!p + 1)}) then ok := false;
                      p := !p + 2)
                done;
                let info = c.feat_info.{f} in
                if Map_chunk.info_cls info <> g.cls || Map_chunk.info_bucket info <> g.bucket then ok := false
              done)
            h.groups;
          !ok);
      Test.make ~name:"v3: mutated, truncated or misdeclared chunks: Format_error or a valid chunk" ~count:3000
        (make
           Gen.(
             let* t = gen_v3 and* k = int_range 0 1_000_000 and* b = int_range 0 255 and* kind = int_range 0 3 in
             return (t, k, b, kind)))
        (fun (t, k, b, kind) ->
          let bytes = Map_chunk_v3.to_bytes t in
          let n = Bytes.length bytes in
          let m =
            match kind with
            | 0 -> Bytes.sub bytes 0 (k mod n)
            | 1 ->
                (* A byte of a payload (past the section table). *)
                let m = Bytes.copy bytes in
                let lo = min (n - 1) (32 + (48 * 10)) in
                Bytes.set m (lo + (k mod (n - lo))) (Char.chr b);
                m
            | 2 ->
                let m = Bytes.copy bytes in
                Bytes.set m (k mod n) (Char.chr b);
                m
            | _ ->
                (* A group field. *)
                let m = Bytes.copy bytes in
                let c = Container.read ~magic:"OSMCHUNK" ~version:3 (source bytes) in
                (match Container.find c "groups" with
                | Some e when e.count > 0 ->
                    let i = k mod e.count in
                    Bytes.set_int32_le m (e.offset + (4 * i)) (Int32.of_int ((b - 128) * (1 + (k mod 300))))
                | _ -> ());
                m
          in
          match Map_chunk_v3.read (source m) with
          | t' ->
              Map_chunk_v3.check t';
              ignore (Map_chunk_v3.to_chunk t');
              true
          | exception Container.Format_error _ -> true);
    ]

(* ---- v2 -> v3 -> v2 ---- *)

(* Checks a conversion: same groups, features and triangles; every GPU point within
   quantum / 2 of the v2 one (plus f32 rounding), breaks where they were. *)
let conversion_ok ?(name = "") ~quantum (c : Map_chunk.t) =
  let t = Map_chunk_v3.of_chunk ~quantum c in
  let b = Map_chunk_v3.to_bytes t in
  let r = Map_chunk_v3.read (source b) in
  let e = Map_chunk_v3.to_chunk r in
  Map_chunk.check e;
  let fail what =
    Printf.printf "conversion %s: %s\n%!" name what;
    false
  in
  if r <> t then fail "read <> of_chunk"
  else if e.groups <> c.groups then fail "groups"
  else if e.coded <> c.coded then fail "coded triangles"
  else if e.feat_point <> c.feat_point || e.feat_info <> c.feat_info || e.feat_id <> c.feat_id then fail "features"
  else begin
    let ok = ref true and worst = ref 0. in
    for i = 0 to Map_chunk.points c - 1 do
      let bx = Map_pack.is_break c.points.{2 * i} and ex = Map_pack.is_break e.points.{2 * i} in
      if bx <> ex then ok := false
      else if not bx then
        for k = 0 to 1 do
          let v2 = c.points.{(2 * i) + k} +. if k = 0 then c.origin_x else c.origin_y in
          let v3 = e.points.{(2 * i) + k} +. if k = 0 then e.origin_x else e.origin_y in
          let d = Float.abs (v3 -. v2) in
          worst := Float.max !worst d;
          (* f32 rounding of both points: relative 2^-24 of the chunk-local value. *)
          let eps = (Float.abs c.points.{(2 * i) + k} +. Float.abs e.points.{(2 * i) + k}) *. 6e-8 in
          if d > (quantum /. 2.) +. eps +. 1e-9 then ok := false
        done
    done;
    if not !ok then fail (Printf.sprintf "a point moved by %g for a quantum of %g" !worst quantum) else true
  end

(* Random v2 chunks of the shapes the builder writes: fill-only rings (no break),
   lines (each part then a break), stroked rings (the first point again, then a
   break), and groups mixing rings and lines. *)
let gen_v2 =
  QCheck.Gen.(
    let* ngroups = int_range 1 5 in
    let* kinds = list_size (return ngroups) (int_range 0 3) in
    let* extent = oneof_list [ 50.; 5000.; 75_000.; 3e6 ] in
    let* ox = float_range (-1e7) 1e7 and* oy = float_range (-1e7) 1e7 in
    let ox = Float.round ox and oy = Float.round oy in
    let* feats =
      flatten_list
        (List.map
           (fun kind ->
             list_size (int_range 1 8)
               (let* nparts = oneof_weighted [ (6, return 1); (1, int_range 2 3) ] in
                list_size (return nparts)
                  (let* ring = if kind = 3 then bool else return (kind <> 1) in
                   let* n = int_range (if ring then 3 else 2) 12 in
                   let* cx = float_range (-.extent) extent and* cy = float_range (-.extent) extent in
                   let* pts = list_size (return n) (pair (float_range (-30.) 30.) (float_range (-30.) 30.)) in
                   return (ring, List.map (fun (x, y) -> (cx +. x, cy +. y)) pts))))
           kinds)
    in
    let pts = ref [] and np = ref 0 and fp = ref [] and nf = ref 0 and groups = ref [] in
    let add (x, y) =
      pts := y :: x :: !pts;
      incr np
    in
    let brk () =
      pts := Map_pack.break :: Map_pack.break :: !pts;
      incr np
    in
    List.iteri
      (fun k (kind, fs) ->
        let p0 = !np and f0 = !nf in
        List.iter
          (fun parts ->
            fp := !np :: !fp;
            incr nf;
            List.iter
              (fun (ring, vs) ->
                List.iter add vs;
                match kind with
                | 0 -> ()
                | _ ->
                    if ring then add (List.hd vs);
                    brk ())
              parts)
          fs;
        groups :=
          {
            Map_chunk.cls = k;
            bucket = 0;
            point_first = p0;
            point_count = !np - p0;
            index_first = 0;
            index_count = 0;
            feature_first = f0;
            feature_count = !nf - f0;
          }
          :: !groups)
      (List.combine kinds feats);
    let groups = Array.of_list (List.rev !groups) in
    let* ids = array_size (return !nf) (int_range 0 1_000_000) in
    let* types = array_size (return !nf) (int_range 0 7) in
    let info = Array.make !nf 0l in
    Array.iter
      (fun (g : Map_chunk.group) ->
        for f = g.feature_first to g.feature_first + g.feature_count - 1 do
          info.(f) <-
            Map_chunk.info ~cls:g.cls ~bucket:g.bucket
              ~osm_type:(match types.(f) land 3 with 0 -> Node | 1 -> Way | 2 -> Relation | _ -> Sea)
              ~piece:(types.(f) >= 4)
        done)
      groups;
    let f32 a = Bigarray.Array1.of_array Bigarray.float32 Bigarray.c_layout a in
    let i32 a = Bigarray.Array1.of_array Bigarray.int32 Bigarray.c_layout a in
    let points = f32 (Array.of_list (List.rev !pts)) in
    let box = ref Map_chunk.empty_box in
    for i = 0 to !np - 1 do
      if not (Map_pack.is_break points.{2 * i}) then
        let x = points.{2 * i} +. ox and y = points.{(2 * i) + 1} +. oy in
        box := Map_chunk.union !box { min_x = x; min_y = y; max_x = x; max_y = y }
    done;
    return
      ( kinds,
        {
          Map_chunk.tier = 3;
          origin_x = ox;
          origin_y = oy;
          box = !box;
          points;
          groups;
          coded = { topology = ""; bits = "" };
          feat_point = i32 (Array.of_list (List.rev_map Int32.of_int !fp));
          feat_info = i32 info;
          feat_id = Bigarray.Array1.of_array Bigarray.float64 Bigarray.c_layout (Array.map Float.of_int ids);
        } ))

let conversion_tests =
  QCheck.
    [
      Test.make ~name:"v2 -> v3 -> v2: same features and triangles, points within quantum / 2, layouts" ~count:500
        (make Gen.(pair gen_v2 (oneof_list [ 0.1; 1.; 10. ])))
        (fun ((kinds, c), quantum) ->
          conversion_ok ~quantum c
          &&
          let t = Map_chunk_v3.of_chunk ~quantum c in
          List.for_all2
            (fun kind (g : Map_chunk_v3.group) ->
              match (kind, g.layout) with
              | 0, Raw | 1, Open | 2, Closed -> true
              | 3, (Open | Closed) -> true (* Closed when every part drawn was a ring *)
              | _ -> false)
            kinds (Array.to_list t.head.groups));
    ]

(* ---- Real chunks ---- *)

let real_maps maps =
  List.iter
    (fun map ->
      if not (Sys.file_exists map) then Printf.printf "SKIP %s: absent\n" map
      else begin
        let read f = In_channel.with_open_bin f In_channel.input_all in
        let m = Map_manifest.read (Container.source_of_string (read map)) in
        if m.paging.index <> "" then
          Map_manifest.load_index m (Container.source_of_string (read (Filename.concat (Filename.dirname map) m.paging.index)));
        let data = Container.source_of_string (read (Filename.concat (Filename.dirname map) m.data)) in
        let n = ref 0 and v2 = ref 0 and v3 = ref 0 and layouts = Array.make 3 0 in
        Array.iteri
          (fun i (e : Map_manifest.chunk) ->
            if not (Map_manifest.is_label_chunk m i) then begin
              let src = Container.sub_source data ~pos:(int_of_float e.offset) ~len:e.length in
              let c, quantum =
                if m.chunk_format = 3 then
                  let t = Map_chunk_v3.read src in
                  (Map_chunk_v3.to_chunk t, t.head.quantum)
                else (Map_chunk.read src, match Map_manifest.tier_of_chunk m i with 0 | 1 -> 10. | 2 -> 1. | _ -> 0.1)
              in
              let t = Map_chunk_v3.of_chunk ~quantum c in
              Array.iter
                (fun (g : Map_chunk_v3.group) ->
                  let k = match g.layout with Raw -> 0 | Open -> 1 | Closed -> 2 in
                  layouts.(k) <- layouts.(k) + 1)
                t.head.groups;
              check (Printf.sprintf "%s chunk %d: conversion" map i) (conversion_ok ~name:(string_of_int i) ~quantum c);
              check (Printf.sprintf "%s chunk %d: manifest points" map i) (Map_chunk_v3.points t.head = e.points);
              incr n;
              v2 := !v2 + Bytes.length (Map_chunk.to_bytes c);
              v3 := !v3 + Bytes.length (Map_chunk_v3.to_bytes t)
            end)
          m.chunks;
        Printf.printf
          "ok   %s: %d geometry chunks v2 -> v3 -> v2 (same features and triangles, points within quantum / 2): %d -> %d \
           bytes; groups Raw %d, Open %d, Closed %d\n%!"
          (Filename.basename map) !n !v2 !v3 layouts.(0) layouts.(1) layouts.(2)
      end)
    maps

let () =
  fixed_bp32 ();
  Printf.printf "ok   %d fixed BP32 cases\n%!" !count;
  let r = QCheck_base_runner.run_tests ~verbose:false (bp32_tests @ v3_tests @ conversion_tests) in
  if r <> 0 then exit r;
  real_maps (List.tl (Array.to_list Sys.argv))
