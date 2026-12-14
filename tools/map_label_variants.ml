(* osmq map-sizes --label-variants: the label chunks of a map (format 1) coded otherwise,
   in exact bytes, to choose the coding of label chunks of format 2 (Map_labels, "Map
   Chunk Format v3" §6). Measurements only.

   Each variant is a layout (the fields of the labels, their points and their texts) and
   a deflate level (raw deflate, zlib, as the browser's DecompressionStream inflates it):

   - fields: [fixed] as format 1 (8 i32 and 2 f64 per label, the 64-byte header);
     [compact]: a byte of class, then unsigned LEB128 of priority, zooms (x 100, 10000
     none), text length, point count, piece * 4 + type, and the id as a zigzag delta from
     the previous label's; [compact-pd]: the priority as a zigzag delta too;
     [compact-plainid]: the id as an unsigned LEB128, not a delta; [compact-zzid]: zigzag,
     not a delta;
   - points: [f32] as format 1 (relative to the origin, not quantised); the others on the
     tier's grid (Chunk_build.v3_quantum), as zigzag deltas, a label's first point from
     the previous label's first point, its others from the point before: [varint]
     (LEB128, x and y interleaved, in label order), [varint-split] (the first points,
     then the others), [bp32] and [rice] (those two streams in BP32 or split-stream
     Rice, each after its length);
   - [grouped]: every field in a column of its own, then the points, then the texts;
     [rows]: per label its fields, points and text.

   The header of format 2 (magic, version, the inflated length) and the 64-byte
   alignment in the data file are not counted (nor format 1's padding: [fixed] counts
   its header and sections unpadded). *)

module L = Map_format.Map_labels
module B = Map_format.Bp32

let zz v = if v >= 0 then 2 * v else (-2 * v) - 1

type fields = Fixed | Compact | Compact_pd | Compact_plainid | Compact_zzid
type points = F32 | Varint | Varint_split | Bp32 | Rice
type layout = Grouped | Rows

let fields_name = function
  | Fixed -> "fixed"
  | Compact -> "compact"
  | Compact_pd -> "compact-pd"
  | Compact_plainid -> "compact-plainid"
  | Compact_zzid -> "compact-zzid"

let points_name = function
  | F32 -> "f32"
  | Varint -> "varint"
  | Varint_split -> "varint-split"
  | Bp32 -> "bp32"
  | Rice -> "rice"

let layout_name = function Grouped -> "grouped" | Rows -> "rows"

let zoom_code z =
  if z = infinity then 10000 else int_of_float (Float.round (z *. 100.))

let add_i32 b v =
  let s = Bytes.create 4 in
  Bytes.set_int32_le s 0 (Int32.of_int v);
  Buffer.add_bytes b s

let add_f64 b v =
  let s = Bytes.create 8 in
  Bytes.set_int64_le s 0 (Int64.bits_of_float v);
  Buffer.add_bytes b s

let add_f32 b v =
  let s = Bytes.create 4 in
  Bytes.set_int32_le s 0 (Int32.bits_of_float v);
  Buffer.add_bytes b s

let put_u b v = B.put_uleb_int b v
let put_z b v = put_u b (zz v)

(* The points of a chunk on the grid of quantum [q], frame coordinates / q. *)
let grid q (c : L.t) =
  let n = Bigarray.Array1.dim c.points / 2 in
  ( Array.init n (fun i ->
        Float.to_int (Float.round ((c.origin_x +. c.points.{2 * i}) /. q))),
    Array.init n (fun i ->
        Float.to_int (Float.round ((c.origin_y +. c.points.{(2 * i) + 1}) /. q)))
  )

let encode ~fields ~points ~layout ~q (c : L.t) =
  let gx, gy = grid q c in
  let ox = Float.to_int (Float.round (c.origin_x /. q))
  and oy = Float.to_int (Float.round (c.origin_y /. q)) in
  let out = Buffer.create 4096 in
  (* Header. *)
  (match fields with
  | Fixed ->
      (* Format 1: the container's header and 5 section entries, and the chunk's 8 f64. *)
      Buffer.add_string out (String.make (32 + (5 * 48)) '\000');
      List.iter (add_f64 out)
        [
          float c.tier;
          c.origin_x;
          c.origin_y;
          c.box.min_x;
          c.box.min_y;
          c.box.max_x;
          c.box.max_y;
          0.;
        ]
  | _ ->
      Buffer.add_char out (Char.chr c.tier);
      put_z out ox;
      put_z out oy;
      put_u out (Array.length c.labels);
      put_u out (Array.length gx));
  (* The fields of label [i] into [b]: [col] the column (grouped layout), -1 all. *)
  let prev_id = ref 0 and prev_pr = ref 0 in
  let field_cols = match fields with Fixed -> 2 | _ -> 8 in
  let put_fields b col i (l : L.label) =
    let id = Float.to_int l.id in
    let tp = (l.piece * 4) + l.osm_type in
    (match fields with
    | Fixed ->
        if col = -1 || col = 0 then
          List.iter (add_i32 b)
            [
              l.cls;
              l.priority;
              zoom_code l.min_zoom;
              zoom_code l.max_zoom;
              0;
              String.length l.text;
              l.point_first;
              l.point_count;
            ];
        if col = -1 || col = 1 then begin
          add_f64 b l.id;
          add_f64 b (float tp)
        end
    | _ ->
        let w k f = if col = -1 || col = k then f () in
        w 0 (fun () -> Buffer.add_char b (Char.chr l.cls));
        w 1 (fun () ->
            if fields = Compact_pd then put_z b (l.priority - !prev_pr)
            else put_u b l.priority;
            prev_pr := l.priority);
        w 2 (fun () -> put_u b (zoom_code l.min_zoom));
        w 3 (fun () -> put_u b (zoom_code l.max_zoom));
        w 4 (fun () -> put_u b (String.length l.text));
        w 5 (fun () -> put_u b l.point_count);
        w 6 (fun () -> put_u b tp);
        w 7 (fun () ->
            if fields = Compact_plainid then put_u b id
            else if fields = Compact_zzid then put_z b id
            else put_z b (id - !prev_id);
            prev_id := id));
    ignore i
  in
  (* Points: the anchors' and the others' zigzag deltas. *)
  let ax = ref ox and ay = ref oy in
  let anchor_of (l : L.label) =
    let i = l.point_first in
    let dx = gx.(i) - !ax and dy = gy.(i) - !ay in
    ax := gx.(i);
    ay := gy.(i);
    (zz dx, zz dy)
  in
  let rest_of (l : L.label) =
    List.init (l.point_count - 1) (fun k ->
        let i = l.point_first + k + 1 in
        (zz (gx.(i) - gx.(i - 1)), zz (gy.(i) - gy.(i - 1))))
  in
  let put_points_f32 b (l : L.label) =
    for i = l.point_first to l.point_first + l.point_count - 1 do
      add_f32 b c.points.{2 * i};
      add_f32 b c.points.{(2 * i) + 1}
    done
  in
  let put_points_varint b (l : L.label) =
    let x, y = anchor_of l in
    put_u b x;
    put_u b y;
    List.iter
      (fun (x, y) ->
        put_u b x;
        put_u b y)
      (rest_of l)
  in
  (match layout with
  | Rows ->
      Array.iteri
        (fun i (l : L.label) ->
          put_fields out (-1) i l;
          (match points with
          | F32 -> put_points_f32 out l
          | Varint | Varint_split -> put_points_varint out l
          | Bp32 | Rice -> invalid_arg "rows: bit-packed points");
          Buffer.add_string out l.text)
        c.labels
  | Grouped ->
      for col = 0 to field_cols - 1 do
        prev_id := 0;
        prev_pr := 0;
        Array.iteri (fun i l -> put_fields out col i l) c.labels
      done;
      (match points with
      | F32 -> Array.iter (put_points_f32 out) c.labels
      | Varint -> Array.iter (put_points_varint out) c.labels
      | Varint_split | Bp32 | Rice ->
          let anchors = ref [] and rest = ref [] in
          Array.iter
            (fun l ->
              let x, y = anchor_of l in
              anchors := y :: x :: !anchors;
              List.iter (fun (x, y) -> rest := y :: x :: !rest) (rest_of l))
            c.labels;
          let a = Array.of_list (List.rev !anchors)
          and r = Array.of_list (List.rev !rest) in
          let stream v =
            match points with
            | Varint_split -> Array.iter (put_u out) v
            | Bp32 ->
                let s = B.encode v in
                put_u out (String.length s);
                Buffer.add_string out s
            | _ ->
                let s = Map_format.Rice32.encode v in
                put_u out (String.length s);
                Buffer.add_string out s
          in
          stream a;
          stream r);
      Array.iter (fun (l : L.label) -> Buffer.add_string out l.text) c.labels);
  Buffer.contents out

let variants =
  List.concat_map
    (fun (f, p, l) ->
      List.map (fun lv -> (f, p, l, lv)) [ None; Some 1; Some 6; Some 9 ])
    ([
       (Fixed, F32, Grouped);
       (Fixed, Varint, Grouped);
       (Fixed, F32, Rows);
       (Compact, F32, Grouped);
     ]
    @ List.concat_map
        (fun f ->
          List.map
            (fun p -> (f, p, Grouped))
            [ Varint; Varint_split; Bp32; Rice ])
        [ Compact; Compact_pd; Compact_plainid; Compact_zzid ]
    @ [ (Compact, F32, Rows); (Compact, Varint, Rows) ])

let name (f, p, l, lv) =
  Printf.sprintf "%-16s %-12s %-8s %s" (fields_name f) (points_name p)
    (layout_name l)
    (match lv with None -> "-" | Some n -> Printf.sprintf "deflate %d" n)

type t = {
  ntiers : int;
  sizes : (string, int array) Hashtbl.t;  (** Variant -> bytes per tier. *)
  mutable order : string list;
  stored : int array;  (** The chunks as stored (format 1), per tier. *)
  sections : int array array;
      (** Per tier: header and table, labels, label_id, points, text. *)
  counts : int array array;  (** Per tier: chunks, labels, points. *)
}

let create ~ntiers =
  {
    ntiers;
    sizes = Hashtbl.create 64;
    order = [];
    stored = Array.make ntiers 0;
    sections = Array.init ntiers (fun _ -> Array.make 5 0);
    counts = Array.init ntiers (fun _ -> Array.make 3 0);
  }

let add t name ~tier n =
  let a =
    match Hashtbl.find_opt t.sizes name with
    | Some a -> a
    | None ->
        let a = Array.make t.ntiers 0 in
        Hashtbl.replace t.sizes name a;
        t.order <- name :: t.order;
        a
  in
  a.(tier) <- a.(tier) + n

let chunk t ~tier ~stored (c : L.t) =
  let q = Osm_render.Chunk_build.v3_quantum tier in
  t.stored.(tier) <- t.stored.(tier) + stored;
  let np = Bigarray.Array1.dim c.points / 2 and nl = Array.length c.labels in
  let text =
    Array.fold_left (fun a (l : L.label) -> a + String.length l.text) 0 c.labels
  in
  let s = t.sections.(tier) in
  s.(1) <- s.(1) + (32 * nl);
  s.(2) <- s.(2) + (16 * nl);
  s.(3) <- s.(3) + (8 * np);
  s.(4) <- s.(4) + text;
  s.(0) <- s.(0) + (stored - (32 * nl) - (16 * nl) - (8 * np) - text);
  let k = t.counts.(tier) in
  k.(0) <- k.(0) + 1;
  k.(1) <- k.(1) + nl;
  k.(2) <- k.(2) + np;
  List.iter
    (fun ((f, p, l, lv) as v) ->
      let raw = encode ~fields:f ~points:p ~layout:l ~q c in
      let n =
        match lv with
        | None -> String.length raw
        | Some level ->
            String.length (Osm_render.Deflate.deflate_raw ~level raw)
      in
      add t (name v) ~tier n)
    variants

let mb n = float n /. 1e6

let print t =
  Printf.printf "\nLabel chunks (format 1 as stored; MB = 10^6 bytes):\n";
  Printf.printf "| %-44s |" "";
  for k = 0 to t.ntiers - 1 do
    Printf.printf " tier %d MB |" k
  done;
  Printf.printf "   all MB |  share |\n";
  let total = Array.fold_left ( + ) 0 t.stored in
  let row name a =
    let all = Array.fold_left ( + ) 0 a in
    Printf.printf "| %-44s |" name;
    Array.iter (fun n -> Printf.printf " %9.4f |" (mb n)) a;
    Printf.printf " %8.4f | %5.1f%% |\n" (mb all)
      (100. *. float all /. float (max 1 total))
  in
  List.iteri
    (fun j name -> row name (Array.map (fun s -> s.(j)) t.sections))
    [
      "header, table and padding";
      "labels (8 i32)";
      "label_id (2 f64)";
      "points (2 f32)";
      "text";
    ];
  row "(stored)" t.stored;
  Printf.printf "counts per tier (chunks, labels, points):";
  Array.iter (fun k -> Printf.printf " [%d %d %d]" k.(0) k.(1) k.(2)) t.counts;
  Printf.printf
    "\n\n\
     Label chunks coded otherwise (fields, points, layout, deflate level; \
     share of the stored bytes):\n";
  List.iter
    (fun name -> row name (Hashtbl.find t.sizes name))
    (List.rev t.order)

(* The parts of a label chunk of format 2 (Map_labels): the stored bytes (head and
   deflate stream), and the body once inflated, by section, its sections' sum the body's
   length. The chunk is read first (Map_labels.read_v2: checked), then walked. *)
let v2_sections ?icons (src : Map_format.Container.source) =
  let inflate = Osm_render.Deflate.inflate_raw in
  let c = L.read_v2 ?icons ~inflate src in
  let n, pos = L.deflated_v2 src in
  let s = inflate ~length:n (src.sub_string ~pos ~len:(src.length - pos)) in
  let nl = Array.length c.labels in
  let p = ref 9 in
  let u () = ignore (B.get_uleb_int s ~pos:p) in
  let span f =
    let a = !p in
    f ();
    !p - a
  in
  let head =
    9
    + span (fun () ->
        u ();
        u ();
        u ())
  in
  p := !p + nl;
  let cols =
    List.map
      (fun name ->
        ( name,
          span (fun () ->
              for _ = 1 to nl do
                if name = "body id" then ignore (B.get_uleb128 s ~pos:p)
                else u ()
              done) ))
      [
        "body priority";
        "body min_zoom";
        "body max_zoom";
        "body text_length";
        "body point_count";
        "body type_piece";
        "body id";
      ]
  in
  let stream () =
    span (fun () ->
        let l = B.get_uleb_int s ~pos:p in
        p := !p + l)
  in
  let anchors = stream () in
  let deltas = stream () in
  [
    ("stored head", pos);
    ("stored deflate", src.length - pos);
    ("body head", head);
    ("body cls", nl);
  ]
  @ cols
  @ [
      ("body anchors", anchors);
      ("body deltas", deltas);
      ("body text", String.length s - !p);
    ]
