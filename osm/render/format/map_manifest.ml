open Bigarray

type box = Map_chunk.box

type layer = {
  cls : int;
  bucket : int;
  kind : Map_pack.kind;
  pass : Map_pack.pass;
  z : int;
  paint : Map_pack.paint;
}

type tier = {
  min_zoom : float;
  max_zoom : float;
  tolerance_m : float;
  grid_m : float;
  chunk_first : int;
  chunk_count : int;
}

type page = {
  labels : bool;
  tier : int;
  first : int;
  count : int;
  offset : float;
  length : int;
  hash : string;
}

type chunk = {
  offset : float;
  length : int;
  prefix : int;
  box : box;
  features : int;
  points : int;
  hash : string;
  tail_hash : string;
}

type label_tier = { label_first : int; label_count : int }
type label_set = { set_tier : int; set_min_zoom : float; set_chunk_bytes : int }

type icon = {
  icon_name : string;
  view : box;
  mutable path : string;
  icon_px : float;
  icon_halo_px : float;
}

type label_extras = {
  sets : label_set array;
  icons : icon array;
  class_icon : int array;
  class_pass : int array;
  icons_file : string;
}

let no_extras =
  {
    sets = [||];
    icons = [||];
    class_icon = [||];
    class_pass = [||];
    icons_file = "";
  }

let has_extras e =
  Array.length e.sets > 0
  || Array.length e.icons > 0
  || Array.length e.class_icon > 0
  || not (String.equal e.icons_file "")

type content_hash = Blake2b_128 | Sha256_128

type paging = {
  level : int array;
  label_level : int array;
  pages : page array;
  loaded : bool array;
  index : string;
  index_length : float;
}

let unpaged =
  {
    level = [||];
    label_level = [||];
    pages = [||];
    loaded = [||];
    index = "";
    index_length = 0.;
  }

type t = {
  frame : Map_pack.frame;
  background : Map_pack.colour;
  classes : string array;
  layers : layer array;
  buckets : int;
  layer_step : int;
  fanout : int;
  tiers : tier array;
  chunks : chunk array;
  nodes : box array array array;
  label_classes : Map_labels.style array;
  label_tiers : label_tier array;
  label_nodes : box array array array;
  data : string;
  data_length : float;
  data_parts : float array;
  chunk_format : int;
  content_hash : content_hash;
  paging : paging;
  extras : label_extras;
}

let magic = "OSMMAP\000\000"
let version = 16
let chunk_formats = [ 2; 3 ]
let page_magic = "OSMMPAGE"
let page_version = 2

(* Format 2 is written as version 6 (its pages version 1), format 3 as version 7 (pages
   version 2): their chunk records hold the geometry prefix and the tail's hash; format 3
   with SHA-256/128 hashes as version 8 (pages version 2, as version 7's); with label
   sets or icons (points of interest) as version 9; with dashed strokes as version 10
   (the extras then optional); with dashes scaled to the width of their stroke as
   version 11; with label sets whose chunks were merged up to a stored size (their
   [set_chunk_bytes], a third value per set in [label_sets]) as version 12; with area
   patterns (the optional section [patterns]) or strokes beside their lines (the
   optional section [offsets]) as version 13; with extended label typography (uppercase,
   tracking, wrap width, line offset, road ref shields in the optional section
   [label_style_ext]) as version 14; with multi-part data cut points (the optional
   section [data_parts]) as version 15; with the paths of the icons in a file of their own
   (the section [icons_file] instead of [icon_paths]) as version 16. *)
let version_of ?(extras = false) ?(dashes = false) ?(dash_widths = false)
    ?(merged_sets = false) ?(patterns = false) ?(offsets = false)
    ?(label_ext = false) ?(data_parts = false) ?(icons_file = false)
    ~chunk_format ~content_hash () =
  match (chunk_format, content_hash) with
  | 3, Sha256_128 ->
      if icons_file then 16
      else if data_parts then 15
      else if label_ext then 14
      else if patterns || offsets then 13
      else if merged_sets then 12
      else if dash_widths then 11
      else if dashes then 10
      else if extras then 9
      else 8
  | _ when icons_file ->
      invalid_arg
        "Map_manifest: icons_file needs chunk format 3 with SHA-256/128 hashes"
  | _ when data_parts ->
      invalid_arg
        "Map_manifest: data_parts needs chunk format 3 with SHA-256/128 hashes"
  | _ when label_ext ->
      invalid_arg
        "Map_manifest: extended label styles need chunk format 3 with \
         SHA-256/128 hashes"
  | _ when extras || merged_sets ->
      invalid_arg
        "Map_manifest: label sets and icons need chunk format 3 with \
         SHA-256/128 hashes"
  | _ when patterns ->
      invalid_arg
        "Map_manifest: area patterns need chunk format 3 with SHA-256/128 \
         hashes"
  | _ when offsets ->
      invalid_arg
        "Map_manifest: offset strokes need chunk format 3 with SHA-256/128 \
         hashes"
  | _ when dashes || dash_widths ->
      invalid_arg
        "Map_manifest: dashed strokes need chunk format 3 with SHA-256/128 \
         hashes"
  | 3, Blake2b_128 -> 7
  | _, Blake2b_128 -> 6
  | f, Sha256_128 ->
      invalid_arg
        (Printf.sprintf "Map_manifest: chunk format %d with SHA-256/128 hashes"
           f)

let page_version_of_format f = if f = 3 then 2 else 1

(* The versions whose paints hold dashes (slots 10 and 11 of [paints], the flags in slot
   5 of [layers]); before, those slots were written 0 and are not read. The one place
   that knows the version number of dashes. *)
let dashes_in v = v >= 10
let has_dashes t = Array.exists (fun l -> Option.is_some l.paint.dash) t.layers

(* The versions whose dashes have least lengths in widths of their stroke (slots 6 and
   7 of [layers], in 1/256ths of a width); before, written 0 and not read: the dashes of
   a version 10 map are in pixels alone. *)
let dash_widths_in v = v >= 11
let width_unit = 256.

(* The versions whose label sets give the stored size their chunks were merged up to
   (a third value per set in [label_sets]); before, two values, and 0. *)
let set_bytes_in v = v >= 12
let has_merged_sets e = Array.exists (fun s -> s.set_chunk_bytes <> 0) e.sets

(* The versions that may have area patterns (the section [patterns], 8 values per
   layer with a pattern, present when there is one); before, no section and no
   pattern. *)
let patterns_in v = v >= 13

let has_patterns t =
  Array.exists (fun l -> Option.is_some l.paint.pattern) t.layers

let pattern_floats = 8

(* Version 13 too: strokes beside their lines (the section [offsets], 6 values per
   layer with an offset, present when there is one); before, none. *)
let offsets_in = patterns_in

let has_offsets t =
  Array.exists (fun l -> Option.is_some l.paint.offset) t.layers

let offset_floats = 6

(* Version 14: extended label typography (the optional section [label_style_ext],
   17 values per label class that uses any extended property). *)
let label_ext_in v = v >= 14
let has_label_ext t = Array.exists Map_labels.has_ext t.label_classes
let label_ext_floats = 17

(* Version 15: multi-part data file cut points (optional section [data_parts],
   f64 byte offsets where overflow parts begin). *)
let data_parts_in v = v >= 15
let has_data_parts t = Array.length t.data_parts > 0

(* Version 16: the icons drawn from another file. *)
let has_icons_file t = not (String.equal t.extras.icons_file "")

let pattern_kind_code : Map_pack.pattern_kind -> int = function
  | Hatch -> 1
  | Dots -> 2
  | Bars -> 3
  | Crosses -> 4

let has_dash_widths t =
  Array.exists
    (fun l ->
      match l.paint.dash with
      | Some d -> d.dash_w <>. 0. || d.gap_w <>. 0.
      | None -> false)
    t.layers

let record_len f = if f = 3 then 9 else 8

(* SHA-256 of "", its first 16 bytes (checked against the Rust SHA-256 by the tests). *)
let empty_hash = function
  | Blake2b_128 -> Digest.BLAKE128.string ""
  | Sha256_128 -> Digest.from_hex "e3b0c44298fc1c149afbf4c8996fb924"

let content_hash_name = function
  | Blake2b_128 -> "BLAKE2b-128"
  | Sha256_128 -> "SHA-256/128"

let page_level t k =
  if k < Array.length t.paging.level then t.paging.level.(k) else 0

let label_page_level t k =
  if k < Array.length t.paging.label_level then t.paging.label_level.(k) else 0

let rec pow b e = if e = 0 then 1 else b * pow b (e - 1)
let level b = b land 3
let oneway b = b land 4 <> 0
let fail fmt = Printf.ksprintf (fun s -> raise (Container.Format_error s)) fmt
let hash_len = 16

let levels ~fanout leaves =
  if fanout < 2 then invalid_arg "Map_manifest.levels";
  let up boxes =
    let n = (Array.length boxes + fanout - 1) / fanout in
    Array.init n (fun i ->
        let b = ref Map_chunk.empty_box in
        for j = i * fanout to min (Array.length boxes) ((i + 1) * fanout) - 1 do
          b := Map_chunk.union !b boxes.(j)
        done;
        !b)
  in
  let rec go acc boxes =
    if Array.length boxes <= fanout then List.rev acc
    else
      let l = up boxes in
      go (l :: acc) l
  in
  Array.of_list (go [] leaves)

(* ---- Writing ---- *)

let f64 a = Array1.of_array float64 c_layout a
let f32 a = Array1.of_array float32 c_layout a

let i32 l =
  Array1.of_array int32 c_layout (Array.of_list (List.map Int32.of_int l))

let box_floats (b : box) = [ b.min_x; b.min_y; b.max_x; b.max_y ]

let chunk_floats format (c : chunk) =
  [ c.offset; float c.length ]
  @ box_floats c.box
  @ [ float c.features; float c.points ]
  @ if format = 3 then [ float c.prefix ] else []

(* The pages of the tiers: geometry tiers in order, then label tiers. *)
let page_first t ~labels k =
  let n = ref 0 in
  Array.iter
    (fun (p : page) ->
      if ((not p.labels) && labels) || (Bool.equal p.labels labels && p.tier < k)
      then incr n)
    t.paging.pages;
  !n

let page_count t ~labels k =
  Array.fold_left
    (fun n (p : page) ->
      if Bool.equal p.labels labels && p.tier = k then n + 1 else n)
    0 t.paging.pages

(* Format 3: the hashes of the chunks' tails (16 bytes each). *)
let tail_hashes format cs =
  if format = 3 then begin
    List.iter
      (fun c ->
        if String.length c.tail_hash <> hash_len then
          invalid_arg "Map_manifest: tail hash")
      cs;
    [
      ( "tail_hash",
        Container.Bytes (String.concat "" (List.map (fun c -> c.tail_hash) cs))
      );
    ]
  end
  else []

(* Version 9: the label sets, the icon and pass of each label class, the icons; version
   12: a third value per label set, its chunks' stored size. *)
let lines l = String.concat "" (List.map (fun s -> s ^ "\n") (Array.to_list l))
let icon_paths e = lines (Array.map (fun i -> i.path) e.icons)

let extras_sections ~file_version e =
  [
    ( "label_sets",
      Container.F64
        (f64
           (Array.concat
              (List.map
                 (fun s ->
                   if set_bytes_in file_version then
                     [|
                       float s.set_tier; s.set_min_zoom; float s.set_chunk_bytes;
                     |]
                   else [| float s.set_tier; s.set_min_zoom |])
                 (Array.to_list e.sets)))) );
    ( "label_icons",
      I32
        (i32
           (List.concat
              (List.map2
                 (fun i p -> [ i; p ])
                 (Array.to_list e.class_icon)
                 (Array.to_list e.class_pass)))) );
    ("icon_names", Bytes (lines (Array.map (fun i -> i.icon_name) e.icons)));
    (if String.equal e.icons_file "" then ("icon_paths", Bytes (icon_paths e))
     else ("icons_file", Bytes e.icons_file));
    ( "icon_boxes",
      F32
        (f32
           (Array.concat
              (List.map
                 (fun i ->
                   [|
                     i.view.min_x;
                     i.view.min_y;
                     i.view.max_x -. i.view.min_x;
                     i.view.max_y -. i.view.min_y;
                     i.icon_px;
                     i.icon_halo_px;
                   |])
                 (Array.to_list e.icons)))) );
  ]

let to_bytes t =
  let p = t.layers in
  let v9 = has_extras t.extras in
  let file_version =
    version_of ~extras:v9 ~dashes:(has_dashes t)
      ~dash_widths:(has_dash_widths t) ~merged_sets:(has_merged_sets t.extras)
      ~patterns:(has_patterns t) ~offsets:(has_offsets t)
      ~label_ext:(has_label_ext t) ~data_parts:(has_data_parts t)
      ~icons_file:(has_icons_file t) ~chunk_format:t.chunk_format
      ~content_hash:t.content_hash ()
  in
  let dash l = if dashes_in file_version then l.paint.dash else None in
  let widths f l =
    match dash l with
    | Some d when dash_widths_in file_version ->
        let w = Float.round (f d *. width_unit) in
        if not (Float.is_finite w && Float.abs w <. 1e9) then
          invalid_arg "Map_manifest.to_bytes: dash widths";
        Float.to_int w
    | _ -> 0
  in
  let layer_ints =
    i32
      (List.concat_map
         (fun l ->
           [
             l.cls;
             Map_pack.kind_code l.kind;
             Map_pack.pass_code l.pass;
             l.z;
             l.bucket;
             (match dash l with
             | Some d ->
                 (if d.round then 1 else 0) lor if d.ornament then 2 else 0
             | None -> 0);
             widths (fun d -> d.dash_w) l;
             widths (fun d -> d.gap_w) l;
           ])
         (Array.to_list p))
  in
  let paints =
    f32
      (Array.concat
         (List.map
            (fun l ->
              let q = l.paint in
              [|
                q.colour.r;
                q.colour.g;
                q.colour.b;
                q.colour.a;
                q.width.metres;
                q.width.min_px;
                q.width.max_px;
                q.extra_px;
                q.min_zoom;
                q.fade_zoom;
                (match dash l with Some d -> d.dash_px | None -> 0.);
                (match dash l with Some d -> d.gap_px | None -> 0.);
              |])
            (Array.to_list p)))
  in
  let level_list = ref []
  and node_list = ref []
  and n_nodes = ref 0
  and n_levels = ref 0 in
  (* The levels of a tree from [from] up (level 1 is [levels.(0)]), appended to the
     levels and nodes sections: its first level and their number. *)
  let add_levels ~from levels =
    let first = !n_levels in
    Array.iteri
      (fun l level ->
        if l + 1 >= from then begin
          level_list :=
            List.rev_append [ !n_nodes; Array.length level ] !level_list;
          Array.iter
            (fun b -> node_list := List.rev_append (box_floats b) !node_list)
            level;
          n_nodes := !n_nodes + Array.length level;
          incr n_levels
        end)
      levels;
    (float first, float (!n_levels - first))
  in
  (* Inline chunks: those of the tiers without pages. *)
  let inline = ref [] and n_inline = ref 0 in
  let add_inline first count =
    let at = !n_inline in
    for i = first to first + count - 1 do
      inline := t.chunks.(i) :: !inline
    done;
    n_inline := !n_inline + count;
    float at
  in
  let tiers =
    Array.mapi
      (fun k tr ->
        let pl = page_level t k in
        let first, count = add_levels ~from:(max 1 pl) t.nodes.(k) in
        let inl =
          if pl = 0 then add_inline tr.chunk_first tr.chunk_count else -1.
        in
        [|
          tr.min_zoom;
          tr.max_zoom;
          tr.tolerance_m;
          tr.grid_m;
          float tr.chunk_first;
          float tr.chunk_count;
          first;
          count;
          float pl;
          float (page_first t ~labels:false k);
          float (page_count t ~labels:false k);
          inl;
        |])
      t.tiers
  in
  let label_tiers =
    Array.mapi
      (fun k lt ->
        let pl = label_page_level t k in
        let first, count = add_levels ~from:(max 1 pl) t.label_nodes.(k) in
        let inl =
          if pl = 0 then add_inline lt.label_first lt.label_count else -1.
        in
        [|
          float lt.label_first;
          float lt.label_count;
          first;
          count;
          float pl;
          float (page_first t ~labels:true k);
          float (page_count t ~labels:true k);
          inl;
        |])
      t.label_tiers
  in
  let inline = List.rev !inline in
  let chunks =
    Array.of_list (List.concat_map (chunk_floats t.chunk_format) inline)
  in
  List.iter
    (fun c ->
      if String.length c.hash <> hash_len then
        invalid_arg "Map_manifest.to_bytes: hash")
    inline;
  let pages = t.paging.pages in
  Array.iter
    (fun (pg : page) ->
      if String.length pg.hash <> hash_len then
        invalid_arg "Map_manifest.to_bytes: page hash")
    pages;
  Container.to_bytes ~magic ~version:file_version
    ([
       ("frame", Container.F64 (f64 (Map_pack.frame_floats t.frame)));
       ( "background",
         F32
           (f32
              [|
                t.background.r; t.background.g; t.background.b; t.background.a;
              |]) );
       ( "class_names",
         Bytes
           (String.concat ""
              (List.map (fun s -> s ^ "\n") (Array.to_list t.classes))) );
       ("layers", I32 layer_ints);
       ("paints", F32 paints);
       ( "meta",
         F64
           (f64
              [|
                float t.fanout;
                t.paging.index_length;
                float t.chunk_format;
                t.data_length;
                float t.buckets;
                float t.layer_step;
                0.;
                0.;
              |]) );
       ("data_file", Bytes t.data);
       ("index_file", Bytes t.paging.index);
       ("tiers", F64 (f64 (Array.concat (Array.to_list tiers))));
       ("chunks", F64 (f64 chunks));
       ( "chunk_hash",
         Bytes (String.concat "" (List.map (fun c -> c.hash) inline)) );
     ]
    @ tail_hashes t.chunk_format inline
    @ [
        ( "pages",
          Container.F64
            (f64
               (Array.concat
                  (List.map
                     (fun (pg : page) ->
                       [|
                         pg.offset;
                         float pg.length;
                         float pg.first;
                         float pg.count;
                       |])
                     (Array.to_list pages)))) );
        ( "page_hash",
          Bytes
            (String.concat ""
               (List.map (fun (pg : page) -> pg.hash) (Array.to_list pages))) );
        ( "label_names",
          Bytes
            (String.concat ""
               (List.map
                  (fun (s : Map_labels.style) -> s.name ^ "\n")
                  (Array.to_list t.label_classes))) );
        ( "label_styles",
          F32
            (f32
               (Array.concat
                  (List.map Map_labels.style_floats
                     (Array.to_list t.label_classes)))) );
        ("label_tiers", F64 (f64 (Array.concat (Array.to_list label_tiers))));
        ("levels", I32 (i32 (List.rev !level_list)));
        ("nodes", F64 (f64 (Array.of_list (List.rev !node_list))));
      ]
    @ (if not v9 then [] else extras_sections ~file_version t.extras)
    @ (if not (has_patterns t) then []
       else
         [
           ( "patterns",
             Container.F32
               (f32
                  (Array.concat
                     (List.filter_map Fun.id
                        (List.mapi
                           (fun i l ->
                             match l.paint.pattern with
                             | None -> None
                             | Some (q : Map_pack.pattern) ->
                                 Some
                                   [|
                                     float i;
                                     float (pattern_kind_code q.kind);
                                     q.spacing_px;
                                     q.row_px;
                                     q.size_px;
                                     q.thickness_px;
                                     q.angle;
                                     (if q.stagger then 1. else 0.);
                                   |])
                           (Array.to_list p))))) );
         ])
    @ (if not (has_offsets t) then []
       else
         [
           ( "offsets",
             Container.F32
               (f32
                  (Array.concat
                     (List.filter_map Fun.id
                        (List.mapi
                           (fun i l ->
                             match l.paint.offset with
                             | None -> None
                             | Some (o : Map_pack.offset) ->
                                 Some
                                   [|
                                     float i;
                                     o.ref_k;
                                     o.px;
                                     o.ref_width.metres;
                                     o.ref_width.min_px;
                                     o.ref_width.max_px;
                                   |])
                           (Array.to_list p))))) );
         ])
    @ (if not (has_label_ext t) then []
       else
         [
           ( "label_style_ext",
             Container.F32
               (f32
                  (Array.concat
                     (List.filter_map Fun.id
                        (List.mapi
                           (fun i (s : Map_labels.style) ->
                             if not (Map_labels.has_ext s) then None
                             else
                               let flags =
                                 (if s.uppercase then 1 else 0)
                                 lor if Option.is_some s.shield then 2 else 0
                               in
                               let ( fr,
                                     fg,
                                     fb,
                                     fa,
                                     br,
                                     bg,
                                     bb,
                                     ba,
                                     bw,
                                     px,
                                     py,
                                     rad ) =
                                 match s.shield with
                                 | None ->
                                     ( 0.,
                                       0.,
                                       0.,
                                       0.,
                                       0.,
                                       0.,
                                       0.,
                                       0.,
                                       0.,
                                       0.,
                                       0.,
                                       0. )
                                 | Some sh ->
                                     ( sh.fill.r,
                                       sh.fill.g,
                                       sh.fill.b,
                                       sh.fill.a,
                                       sh.border.r,
                                       sh.border.g,
                                       sh.border.b,
                                       sh.border.a,
                                       sh.border_px,
                                       sh.pad_x,
                                       sh.pad_y,
                                       sh.radius_px )
                               in
                               Some
                                 [|
                                   float i;
                                   float flags;
                                   s.tracking_px;
                                   float s.wrap_chars;
                                   s.offset_px;
                                   fr;
                                   fg;
                                   fb;
                                   fa;
                                   br;
                                   bg;
                                   bb;
                                   ba;
                                   bw;
                                   px;
                                   py;
                                   rad;
                                 |])
                           (Array.to_list t.label_classes))))) );
         ])
    @
    if not (has_data_parts t) then []
    else [ ("data_parts", Container.F64 (f64 t.data_parts)) ])

(* ---- Checking ---- *)

let placeholder =
  {
    offset = nan;
    length = 0;
    prefix = 0;
    box = Map_chunk.empty_box;
    features = 0;
    points = 0;
    hash = "";
    tail_hash = "";
  }

let is_label_chunk t i =
  Array.length t.label_tiers > 0 && i >= t.label_tiers.(0).label_first

let check_chunk t i c =
  if Float.rem c.offset 64. <>. 0. || c.offset <. 0. || c.length <= 0 then
    fail "chunk %d: offset %.0f" i c.offset;
  if c.offset +. float c.length >. t.data_length then
    fail "chunk %d: beyond the data (%.0f bytes)" i t.data_length;
  if
    has_data_parts t
    && not
         (Parts.check_span ~total:t.data_length t.data_parts ~offset:c.offset
            ~length:c.length)
  then fail "chunk %d: crosses a data_parts boundary" i;
  if String.length c.hash <> hash_len || String.length c.tail_hash <> hash_len
  then fail "chunk %d: hash of %d bytes" i (String.length c.hash);
  (* The geometry prefix: a format-3 geometry chunk has a tail (at least its length);
     the others are their prefix. *)
  if t.chunk_format = 3 && not (is_label_chunk t i) then
    begin if c.prefix <= 0 || c.prefix >= c.length then
      fail "chunk %d: geometry prefix of %d bytes for %d" i c.prefix c.length
    end
  else if c.prefix <> c.length then
    fail "chunk %d: prefix of %d bytes for %d" i c.prefix c.length

(* SVG path data: commands and numbers, each command with a whole number of argument
   groups (one at least but for Z), arc flags 0 or 1, beginning with a move. *)
let check_path name d =
  let n = String.length d in
  if n = 0 || n > 16384 then fail "icon %s: path of %d bytes" name n;
  let pos = ref 0 in
  let skip () =
    while
      !pos < n
      &&
      match d.[!pos] with
      | ' ' | ',' | '\t' | '\n' | '\r' -> true
      | _ -> false
    do
      incr pos
    done
  in
  let is_digit c =
    Char.code c >= Char.code '0' && Char.code c <= Char.code '9'
  in
  let number () =
    (* [sign] digits [. digits] [e [sign] digits], at least one digit before the exponent. *)
    let start = !pos in
    if !pos < n && (Char.equal d.[!pos] '-' || Char.equal d.[!pos] '+') then
      incr pos;
    let digits () =
      let s = !pos in
      while !pos < n && is_digit d.[!pos] do
        incr pos
      done;
      !pos - s
    in
    let a = digits () in
    let b =
      if !pos < n && Char.equal d.[!pos] '.' then (
        incr pos;
        digits ())
      else 0
    in
    if a + b = 0 then fail "icon %s: path: a number expected at %d" name start;
    if !pos < n && (Char.equal d.[!pos] 'e' || Char.equal d.[!pos] 'E') then begin
      incr pos;
      if !pos < n && (Char.equal d.[!pos] '-' || Char.equal d.[!pos] '+') then
        incr pos;
      if digits () = 0 then fail "icon %s: path: exponent at %d" name start
    end;
    match float_of_string_opt (String.sub d start (!pos - start)) with
    | Some f when Float.is_finite f -> ()
    | _ -> fail "icon %s: path: number at %d" name start
  in
  let arity = function
    | 'M' | 'm' | 'L' | 'l' | 'T' | 't' -> 2
    | 'H' | 'h' | 'V' | 'v' -> 1
    | 'C' | 'c' -> 6
    | 'S' | 's' | 'Q' | 'q' -> 4
    | 'A' | 'a' -> 7
    | 'Z' | 'z' -> 0
    | c -> fail "icon %s: path: command %C" name c
  in
  skip ();
  if
    !pos >= n
    || ((not (Char.equal d.[!pos] 'M')) && not (Char.equal d.[!pos] 'm'))
  then fail "icon %s: path does not begin with a move" name;
  while !pos < n do
    let c = d.[!pos] in
    let k = arity c in
    incr pos;
    skip ();
    if k > 0 then begin
      let groups = ref 0 in
      let more () =
        !pos < n
        &&
        match d.[!pos] with
        | '0' .. '9' | '-' | '+' | '.' -> true
        | _ -> false
      in
      while more () || !groups = 0 do
        for a = 0 to k - 1 do
          if (Char.equal c 'A' || Char.equal c 'a') && (a = 3 || a = 4) then begin
            if
              !pos >= n
              || (not (Char.equal d.[!pos] '0'))
                 && not (Char.equal d.[!pos] '1')
            then fail "icon %s: path: arc flag" name;
            incr pos
          end
          else number ();
          skip ()
        done;
        incr groups
      done
    end
  done

module String_tbl = Hashtbl.Make (String)

let is_sha256 = function Sha256_128 -> true | Blake2b_128 -> false

let box_equal (a : box) (b : box) =
  a.min_x =. b.min_x && a.min_y =. b.min_y && a.max_x =. b.max_x
  && a.max_y =. b.max_y

let int_array_equal (a : int array) (b : int array) =
  Array.length a = Array.length b && Array.for_all2 ( = ) a b

let box_array_equal (a : box array) (b : box array) =
  Array.length a = Array.length b && Array.for_all2 box_equal a b

let box_levels_equal (a : box array array) (b : box array array) =
  Array.length a = Array.length b && Array.for_all2 box_array_equal a b

let check_extras t =
  let e = t.extras in
  if (not (String.equal e.icons_file "")) && not (Parts.is_name e.icons_file)
  then fail "icons_file %S" e.icons_file;
  if has_extras e && not (t.chunk_format = 3 && is_sha256 t.content_hash) then
    fail "label sets and icons with chunks of format %d" t.chunk_format;
  Array.iteri
    (fun j s ->
      if s.set_tier < 0 || s.set_tier >= Array.length t.tiers then
        fail "label set %d: tier %d" j s.set_tier;
      if not (Float.is_finite s.set_min_zoom && s.set_min_zoom >=. 0.) then
        fail "label set %d: zoom %g" j s.set_min_zoom;
      (* At most 16 MB (not 1 lsl 30: ints have 31 bits with wasm_of_ocaml). *)
      if s.set_chunk_bytes < 0 || s.set_chunk_bytes > 16 * 1024 * 1024 then
        fail "label set %d: chunk bytes %d" j s.set_chunk_bytes)
    e.sets;
  let ni = Array.length e.icons and nc = Array.length t.label_classes in
  if
    has_extras e
    && (Array.length e.class_icon <> nc || Array.length e.class_pass <> nc)
  then
    fail "label icons: %d and %d for %d classes"
      (Array.length e.class_icon)
      (Array.length e.class_pass)
      nc;
  Array.iteri
    (fun k i ->
      if i < -1 || i >= ni then fail "label class %d: icon %d of %d" k i ni;
      let p = e.class_pass.(k) in
      if p <> 0 && p <> 1 then fail "label class %d: pass %d" k p)
    e.class_icon;
  let names = String_tbl.create 64 in
  Array.iteri
    (fun j i ->
      if
        String.equal i.icon_name ""
        || String.contains i.icon_name '\n'
        || String_tbl.mem names i.icon_name
      then fail "icon %d: name %S" j i.icon_name;
      String_tbl.replace names i.icon_name ();
      if String.contains i.path '\n' then fail "icon %s: path" i.icon_name;
      if not (has_icons_file t && String.equal i.path "") then
        check_path i.icon_name i.path;
      let v = i.view in
      if
        not
          (List.for_all Float.is_finite [ v.min_x; v.min_y; v.max_x; v.max_y ]
          && v.max_x >. v.min_x && v.max_y >. v.min_y)
      then fail "icon %s: view box" i.icon_name;
      if not (i.icon_px >. 0. && i.icon_px <=. 64.) then
        fail "icon %s: size %g" i.icon_name i.icon_px;
      if not (i.icon_halo_px >=. 0. && i.icon_halo_px <=. 8.) then
        fail "icon %s: halo %g" i.icon_name i.icon_halo_px)
    e.icons

let check t =
  let nc = Array.length t.classes in
  if not (List.exists (fun f -> f = t.chunk_format) chunk_formats) then
    fail
      "geometry chunks of format %d (this client reads formats 2 and 3): a \
       newer osmq built the map"
      t.chunk_format;
  if t.chunk_format <> 3 && is_sha256 t.content_hash then
    fail "chunks of format %d with SHA-256/128 hashes" t.chunk_format;
  if has_data_parts t then begin
    if not (t.chunk_format = 3 && is_sha256 t.content_hash) then
      fail "data_parts with chunks of format %d" t.chunk_format;
    match Parts.check ~total:t.data_length t.data_parts with
    | Ok () -> ()
    | Error msg -> fail "data_parts: %s" msg
  end;
  if t.fanout < 2 then fail "fanout %d" t.fanout;
  if t.buckets < 1 then fail "buckets %d" t.buckets;
  Array.iteri
    (fun i l ->
      if l.cls < 0 || l.cls >= nc then fail "layer %d: class %d" i l.cls;
      if l.bucket < 0 || l.bucket >= t.buckets then
        fail "layer %d: bucket %d" i l.bucket;
      if i > 0 && t.layers.(i - 1).z > l.z then
        fail "layer %d: z %d after %d (not sorted)" i l.z t.layers.(i - 1).z;
      (match (l.kind, l.pass) with
      | Triangles, Fill | Segments, (Outline | Casing | Inline | Arrows) -> ()
      | _ ->
          fail "layer %d: pass %s does not match its kind" i
            (Map_pack.pass_name l.pass));
      (match l.paint.pattern with
      | None -> ()
      | Some q ->
          if not (t.chunk_format = 3 && is_sha256 t.content_hash) then
            fail "layer %d: a pattern with chunks of format %d" i t.chunk_format;
          (match (l.kind, l.pass) with
          | Triangles, Fill -> ()
          | _ ->
              fail "layer %d: a pattern on a %s pass" i
                (Map_pack.pass_name l.pass));
          let within lo hi x = Float.is_finite x && x >=. lo && x <=. hi in
          let grid =
            match q.kind with Hatch -> false | Dots | Bars | Crosses -> true
          in
          let marked =
            match q.kind with Bars | Crosses -> true | Hatch | Dots -> false
          in
          if
            not
              (within 2. 256. q.spacing_px
              && (if grid then within 2. 256. q.row_px
                  else within 0. 256. q.row_px)
              && within 0. q.spacing_px q.size_px
              && q.size_px >. 0.
              && within 0. 256. q.thickness_px
              && ((not marked) || q.thickness_px >. 0.)
              && within (-360.) 360. q.angle)
          then
            fail
              "layer %d: pattern spacing %g, row %g, size %g, thickness %g, \
               angle %g"
              i q.spacing_px q.row_px q.size_px q.thickness_px q.angle);
      (match l.paint.offset with
      | None -> ()
      | Some o ->
          if not (t.chunk_format = 3 && is_sha256 t.content_hash) then
            fail "layer %d: an offset with chunks of format %d" i t.chunk_format;
          (match (l.kind, l.pass) with
          | Segments, (Outline | Casing | Inline) -> ()
          | _ ->
              fail "layer %d: an offset on a %s pass" i
                (Map_pack.pass_name l.pass));
          let within lo hi x = Float.is_finite x && x >=. lo && x <=. hi in
          let w = o.ref_width in
          if
            not
              (within (-4.) 4. o.ref_k && within (-64.) 64. o.px
             && within 0. 1000. w.metres && within 0. 256. w.min_px
              && within w.min_px 256. w.max_px)
          then
            fail "layer %d: offset %g widths of (%g m, %g to %g px) and %g px" i
              o.ref_k w.metres w.min_px w.max_px o.px);
      match l.paint.dash with
      | None -> ()
      | Some d ->
          if not (t.chunk_format = 3 && is_sha256 t.content_hash) then
            fail "layer %d: dashes with chunks of format %d" i t.chunk_format;
          (match (l.kind, l.pass) with
          | Segments, (Outline | Casing | Inline) -> ()
          | _ ->
              fail "layer %d: a dash on a %s pass" i (Map_pack.pass_name l.pass));
          if
            not
              (Float.is_finite d.dash_px && Float.is_finite d.gap_px
             && d.dash_px >=. 0. && d.gap_px >. 0.
              && d.dash_px +. d.gap_px <=. 1024.
              && (d.dash_px >. 0. || d.round))
          then fail "layer %d: dash %g, gap %g" i d.dash_px d.gap_px;
          if
            not
              (d.dash_w >=. 0. && d.dash_w <=. 64. && d.gap_w >=. 0.
             && d.gap_w <=. 64.)
          then fail "layer %d: dash %g widths, gap %g widths" i d.dash_w d.gap_w)
    t.layers;
  Array.iteri
    (fun i (s : Map_labels.style) ->
      if Map_labels.has_ext s then begin
        if not (t.chunk_format = 3 && is_sha256 t.content_hash) then
          fail "label class %d: extended style with chunks of format %d" i
            t.chunk_format;
        let within lo hi x = Float.is_finite x && x >=. lo && x <=. hi in
        if
          not
            (within 0. 64. s.tracking_px
            && s.wrap_chars >= 0 && s.wrap_chars <= 256
            && within (-64.) 64. s.offset_px)
        then
          fail "label class %d: tracking %g, wrap %d, offset %g" i s.tracking_px
            s.wrap_chars s.offset_px;
        match s.shield with
        | None -> ()
        | Some sh ->
            if
              not
                (within 0. 64. sh.border_px && within 0. 64. sh.pad_x
               && within 0. 64. sh.pad_y && within 0. 64. sh.radius_px)
            then
              fail "label class %d: shield border %g, pad (%g, %g), radius %g" i
                sh.border_px sh.pad_x sh.pad_y sh.radius_px
      end)
    t.label_classes;
  let next = ref 0 in
  let pages = t.paging.pages in
  let check_pages ~labels k ~first ~count ~levels pl =
    let pf = page_first t ~labels k and pc = page_count t ~labels k in
    if pl < 0 || pl > Array.length levels then
      fail "tier %d: page level %d" k pl;
    if pl = 0 then
      begin if pc <> 0 then fail "tier %d: pages without a page level" k
      end
    else begin
      let size = pow t.fanout pl in
      if pc <> Array.length levels.(pl - 1) then
        fail "tier %d: %d pages for %d nodes" k pc
          (Array.length levels.(pl - 1));
      for j = 0 to pc - 1 do
        let pg = pages.(pf + j) in
        if
          pg.first <> first + (j * size)
          || pg.count <> min size (count - (j * size))
        then fail "tier %d: page %d covers %d+%d" k j pg.first pg.count
      done
    end
  in
  Array.iteri
    (fun k tr ->
      if tr.chunk_first <> !next || tr.chunk_count < 0 then
        fail "tier %d: chunks %d+%d" k tr.chunk_first tr.chunk_count;
      if not (tr.min_zoom <. tr.max_zoom) then
        fail "tier %d: zooms %g..%g" k tr.min_zoom tr.max_zoom;
      if k > 0 && t.tiers.(k - 1).max_zoom <>. tr.min_zoom then
        fail "tier %d: zooms not contiguous" k;
      next := !next + tr.chunk_count;
      let expected =
        Array.map Array.length
          (levels ~fanout:t.fanout
             (Array.make tr.chunk_count Map_chunk.empty_box))
      in
      if not (int_array_equal (Array.map Array.length t.nodes.(k)) expected)
      then fail "tier %d: tree levels of the wrong sizes" k;
      check_pages ~labels:false k ~first:tr.chunk_first ~count:tr.chunk_count
        ~levels:t.nodes.(k) (page_level t k))
    t.tiers;
  if Array.length t.nodes <> Array.length t.tiers then
    fail "levels for %d tiers" (Array.length t.nodes);
  let nlt = Array.length t.tiers + Array.length t.extras.sets in
  if Array.length t.label_tiers <> nlt || Array.length t.label_nodes <> nlt then
    fail "label tiers: %d for %d tiers and %d label sets"
      (Array.length t.label_tiers)
      (Array.length t.tiers)
      (Array.length t.extras.sets);
  check_extras t;
  Array.iteri
    (fun k lt ->
      if lt.label_first <> !next || lt.label_count < 0 then
        fail "label tier %d: chunks %d+%d" k lt.label_first lt.label_count;
      next := !next + lt.label_count;
      let expected =
        Array.map Array.length
          (levels ~fanout:t.fanout
             (Array.make lt.label_count Map_chunk.empty_box))
      in
      if
        not
          (int_array_equal (Array.map Array.length t.label_nodes.(k)) expected)
      then fail "label tier %d: tree levels of the wrong sizes" k;
      check_pages ~labels:true k ~first:lt.label_first ~count:lt.label_count
        ~levels:t.label_nodes.(k) (label_page_level t k))
    t.label_tiers;
  if !next <> Array.length t.chunks then
    fail "tiers cover %d of %d chunks" !next (Array.length t.chunks);
  if Array.length t.paging.loaded <> Array.length pages then
    fail "pages: %d loaded flags" (Array.length t.paging.loaded);
  let pend = ref 0. in
  Array.iteri
    (fun j (pg : page) ->
      if Float.rem pg.offset 64. <>. 0. || pg.offset <. !pend || pg.length <= 0
      then fail "page %d: offset %.0f" j pg.offset;
      pend := pg.offset +. float pg.length;
      if !pend >. t.paging.index_length then
        fail "page %d: beyond the index (%.0f bytes)" j t.paging.index_length;
      if String.length pg.hash <> hash_len then
        fail "page %d: hash of %d bytes" j (String.length pg.hash))
    pages;
  (* Chunks known (inline, or of a page loaded): in order, without overlap. *)
  let end_ = ref 0. in
  Array.iteri
    (fun i c ->
      if c.length > 0 then begin
        check_chunk t i c;
        if c.offset <. !end_ then fail "chunk %d: offset %.0f" i c.offset;
        end_ := c.offset +. float c.length
      end
      else if (not (String.equal c.hash "")) || c.prefix <> 0 then
        fail "chunk %d: length %d" i c.length)
    t.chunks

let check_tree t =
  let full levels pl = pl = 0 || Array.for_all (fun x -> x) levels in
  Array.iteri
    (fun k tr ->
      let pl = page_level t k in
      let pf = page_first t ~labels:false k
      and pc = page_count t ~labels:false k in
      if full (Array.sub t.paging.loaded pf pc) pl then begin
        let leaves =
          Array.sub t.chunks tr.chunk_first tr.chunk_count
          |> Array.map (fun c -> c.box)
        in
        if not (box_levels_equal (levels ~fanout:t.fanout leaves) t.nodes.(k))
        then fail "tier %d: node boxes are not the unions of their children" k
      end)
    t.tiers;
  Array.iteri
    (fun k lt ->
      let pl = label_page_level t k in
      let pf = page_first t ~labels:true k
      and pc = page_count t ~labels:true k in
      if full (Array.sub t.paging.loaded pf pc) pl then begin
        let leaves =
          Array.sub t.chunks lt.label_first lt.label_count
          |> Array.map (fun c -> c.box)
        in
        if
          not
            (box_levels_equal
               (levels ~fanout:t.fanout leaves)
               t.label_nodes.(k))
        then
          fail "label tier %d: node boxes are not the unions of their children"
            k
      end)
    t.label_tiers

(* ---- Reading ---- *)

let older =
  "a map built by an older osmq (one manifest file, no index of pages; or no \
   one-way arrows nor fades; or no labels, or explicit, stencil or coded \
   fills): rebuild it with osmq render-chunks, or convert a version 4 manifest \
   with osmq map-index"

let int_of f =
  if Float.is_integer f && Float.abs f <. 1e9 then int_of_float f
  else fail "not an integer: %g" f

let box_at a i =
  {
    Map_chunk.min_x = a.{i};
    min_y = a.{i + 1};
    max_x = a.{i + 2};
    max_y = a.{i + 3};
  }

(* Record [i] of [chunks] (8 values, 9 in format 3: the prefix) and its hashes. *)
let chunk_at format kind cf hashes tails i =
  let n = record_len format in
  let v k = cf.{(i * n) + k} in
  let length = int_of (v 1) in
  {
    offset = v 0;
    length;
    prefix = (if format = 3 then int_of (v 8) else length);
    box = box_at cf ((i * n) + 2);
    features = int_of (v 6);
    points = int_of (v 7);
    hash = String.sub hashes (i * hash_len) hash_len;
    tail_hash =
      (if format = 3 then String.sub tails (i * hash_len) hash_len
       else empty_hash kind);
  }

let names_of s =
  match String.split_on_char '\n' s with
  | [] -> [||]
  | l -> Array.of_list (List.filteri (fun i _ -> i < List.length l - 1) l)

(* Version 5 is version 6 with chunks of format 2 (meta slot 2 was 0); version 7 has
   chunks of format 3 (records of 9 values, tail hashes); version 8 is version 7 with
   SHA-256/128 hashes; a version 6 map of format 3 has chunks of an older layout. *)
let older_v3 =
  "a map of chunk format 3 built before the chunks' compact layout (manifest \
   version 6): rebuild it with osmq render-chunks --format-v3"

let read src =
  let file_version =
    if src.Container.length >= 12 then
      Int32.to_int (String.get_int32_le (src.sub_string ~pos:8 ~len:4) 0)
    else 0
  in
  let c =
    Container.read ~older ~magic
      ~version:
        (if file_version >= 5 && file_version <= version then file_version
         else version)
      src
  in
  let meta = Container.f64s c "meta" in
  if Array1.dim meta < 6 then fail "meta: %d values" (Array1.dim meta);
  let chunk_format = if file_version = 5 then 2 else int_of meta.{2} in
  if file_version = 6 && chunk_format = 3 then fail "%s" older_v3;
  if file_version = 6 && chunk_format <> 2 then
    fail
      "geometry chunks of format %d (this client reads formats 2 and 3): a \
       newer osmq built the map"
      chunk_format;
  if file_version >= 7 && chunk_format <> 3 then
    fail "manifest version %d with chunks of format %d" file_version
      chunk_format;
  let content_hash = if file_version >= 8 then Sha256_128 else Blake2b_128 in
  let frame = Map_pack.frame_of_floats (Container.f64s c "frame") in
  let bg = Container.f32s c "background" in
  if Array1.dim bg <> 4 then fail "background: %d values" (Array1.dim bg);
  let classes = names_of (Container.bytes c "class_names") in
  let li = Container.i32s c "layers" and lf = Container.f32s c "paints" in
  let n = Array1.dim li / 8 in
  if Array1.dim li <> n * 8 || Array1.dim lf <> n * 12 then
    fail "layers and paints: sizes do not match";
  let kind = function
    | 0 -> Map_pack.Triangles
    | 1 -> Segments
    | k -> fail "layer kind %d" k
  in
  let pass = function
    | 0 -> Map_pack.Fill
    | 1 -> Outline
    | 2 -> Casing
    | 3 -> Inline
    | 4 -> Arrows
    | p -> fail "layer pass %d" p
  in
  let dash int fl =
    let w j =
      if dash_widths_in file_version then float (int j) /. width_unit else 0.
    in
    if not (dashes_in file_version) then None
    else
      match (fl 10, fl 11, int 5) with
      | 0., 0., 0 ->
          if w 6 <>. 0. || w 7 <>. 0. then
            fail "dash widths %d, %d without a dash" (int 6) (int 7);
          None
      | dash_px, gap_px, flags when flags land lnot 3 = 0 ->
          Some
            {
              Map_pack.dash_px;
              gap_px;
              dash_w = w 6;
              gap_w = w 7;
              round = flags land 1 <> 0;
              ornament = flags land 2 <> 0;
            }
      | _, _, flags -> fail "layer flags %d" flags
  in
  let layers =
    Array.init n (fun i ->
        let int j = Int32.to_int li.{(i * 8) + j}
        and fl j = lf.{(i * 12) + j} in
        {
          cls = int 0;
          kind = kind (int 1);
          pass = pass (int 2);
          z = int 3;
          bucket = int 4;
          paint =
            {
              colour = { r = fl 0; g = fl 1; b = fl 2; a = fl 3 };
              width = { metres = fl 4; min_px = fl 5; max_px = fl 6 };
              extra_px = fl 7;
              min_zoom = fl 8;
              fade_zoom = fl 9;
              dash = dash int fl;
              pattern = None;
              offset = None;
            };
        })
  in
  (* Version 13: the patterns, when a layer has one. *)
  let layers =
    match
      if patterns_in file_version then Container.find c "patterns" else None
    with
    | None -> layers
    | Some _ ->
        let pf = Container.f32s c "patterns" in
        let np = Array1.dim pf / pattern_floats in
        if Array1.dim pf <> np * pattern_floats || np = 0 then
          fail "patterns: %d values" (Array1.dim pf);
        let layers = Array.copy layers in
        for e = 0 to np - 1 do
          let v j = pf.{(e * pattern_floats) + j} in
          let i = int_of (v 0) in
          if
            Float.of_int i <>. v 0
            || i < 0 || i >= n
            || (e > 0 && v 0 <=. pf.{(e - 1) * pattern_floats})
          then fail "patterns: layer %g (entry %d)" (v 0) e;
          let kind : Map_pack.pattern_kind =
            match v 1 with
            | 1. -> Hatch
            | 2. -> Dots
            | 3. -> Bars
            | 4. -> Crosses
            | k -> fail "layer %d: pattern kind %g" i k
          in
          let stagger =
            match v 7 with
            | 0. -> false
            | 1. -> true
            | x -> fail "layer %d: pattern stagger %g" i x
          in
          let l = layers.(i) in
          layers.(i) <-
            {
              l with
              paint =
                {
                  l.paint with
                  pattern =
                    Some
                      {
                        kind;
                        spacing_px = v 2;
                        row_px = v 3;
                        size_px = v 4;
                        thickness_px = v 5;
                        angle = v 6;
                        stagger;
                      };
                };
            }
        done;
        layers
  in
  (* Version 13 too: the offsets, when a stroke has one. *)
  let layers =
    match
      if offsets_in file_version then Container.find c "offsets" else None
    with
    | None -> layers
    | Some _ ->
        let pf = Container.f32s c "offsets" in
        let np = Array1.dim pf / offset_floats in
        if Array1.dim pf <> np * offset_floats || np = 0 then
          fail "offsets: %d values" (Array1.dim pf);
        let layers = Array.copy layers in
        for e = 0 to np - 1 do
          let v j = pf.{(e * offset_floats) + j} in
          let i = int_of (v 0) in
          if
            Float.of_int i <>. v 0
            || i < 0 || i >= n
            || (e > 0 && v 0 <=. pf.{(e - 1) * offset_floats})
          then fail "offsets: layer %g (entry %d)" (v 0) e;
          let l = layers.(i) in
          layers.(i) <-
            {
              l with
              paint =
                {
                  l.paint with
                  offset =
                    Some
                      {
                        ref_k = v 1;
                        px = v 2;
                        ref_width = { metres = v 3; min_px = v 4; max_px = v 5 };
                      };
                };
            }
        done;
        layers
  in
  let fanout = int_of meta.{0} in
  if fanout < 2 then fail "fanout %d" fanout;
  let tf = Container.f64s c "tiers" and cf = Container.f64s c "chunks" in
  let hashes = Container.bytes c "chunk_hash" in
  let tails = if chunk_format = 3 then Container.bytes c "tail_hash" else "" in
  let pf = Container.f64s c "pages"
  and phashes = Container.bytes c "page_hash" in
  let lv = Container.i32s c "levels" and nd = Container.f64s c "nodes" in
  let rl = record_len chunk_format in
  let nt = Array1.dim tf / 12
  and ninl = Array1.dim cf / rl
  and np = Array1.dim pf / 4 in
  if
    Array1.dim tf <> nt * 12
    || Array1.dim cf <> ninl * rl
    || Array1.dim pf <> np * 4
  then fail "tiers, chunks or pages: sizes";
  if String.length hashes <> ninl * hash_len then
    fail "chunk_hash: %d bytes for %d chunks" (String.length hashes) ninl;
  if chunk_format = 3 && String.length tails <> ninl * hash_len then
    fail "tail_hash: %d bytes for %d chunks" (String.length tails) ninl;
  if String.length phashes <> np * hash_len then
    fail "page_hash: %d bytes for %d pages" (String.length phashes) np;
  if Array1.dim lv mod 2 <> 0 || Array1.dim nd mod 4 <> 0 then
    fail "levels or nodes: sizes";
  let nlev = Array1.dim lv / 2 and nnodes = Array1.dim nd / 4 in
  let level l =
    if l < 0 || l >= nlev then fail "level %d of %d" l nlev;
    let first = Int32.to_int lv.{2 * l}
    and count = Int32.to_int lv.{(2 * l) + 1} in
    if first < 0 || count < 0 || first + count > nnodes then
      fail "level %d: nodes %d+%d" l first count;
    Array.init count (fun i -> box_at nd (4 * (first + i)))
  in
  let lt = Container.f64s c "label_tiers" in
  if Array1.dim lt mod 8 <> 0 then fail "label_tiers: %d values" (Array1.dim lt);
  let nlt = Array1.dim lt / 8 in
  let total =
    if nlt > 0 then
      int_of lt.{((nlt - 1) * 8) + 0} + int_of lt.{((nlt - 1) * 8) + 1}
    else if nt > 0 then
      int_of tf.{((nt - 1) * 12) + 4} + int_of tf.{((nt - 1) * 12) + 5}
    else 0
  in
  if total < 0 || total > 1 lsl 26 then fail "%d chunks" total;
  let chunks = Array.make total placeholder in
  (* A tree: its levels of the sizes [count] leaves give, those from [pl] up stored
     (the others empty until their page is loaded); inline chunks copied. *)
  let tree ~first ~count ~level_first ~level_count ~pl ~inl =
    let sizes =
      Array.map Array.length
        (levels ~fanout (Array.make count Map_chunk.empty_box))
    in
    let from = max 1 pl in
    if level_count <> max 0 (Array.length sizes - from + 1) then
      fail "tree: %d levels stored for %d" level_count (Array.length sizes);
    if pl > Array.length sizes then
      fail "page level %d above the tree (%d levels)" pl (Array.length sizes);
    if pl = 0 then begin
      if inl < 0 || inl + count > ninl then
        fail "inline chunks %d+%d of %d" inl count ninl;
      for i = 0 to count - 1 do
        chunks.(first + i) <-
          chunk_at chunk_format content_hash cf hashes tails (inl + i)
      done
    end;
    Array.mapi
      (fun l size ->
        if l + 1 >= from then level (level_first + l + 1 - from)
        else Array.make size Map_chunk.empty_box)
      sizes
  in
  let page_levels = Array.make nt 0 and label_page_levels = Array.make nlt 0 in
  let tiers, nodes =
    Array.split
      (Array.init nt (fun k ->
           let v j = tf.{(k * 12) + j} in
           let first = int_of (v 4) and count = int_of (v 5) in
           if first < 0 || count < 0 || first + count > total then
             fail "tier %d: chunks %d+%d" k first count;
           let pl = int_of (v 8) in
           page_levels.(k) <- pl;
           ( {
               min_zoom = v 0;
               max_zoom = v 1;
               tolerance_m = v 2;
               grid_m = v 3;
               chunk_first = first;
               chunk_count = count;
             },
             tree ~first ~count
               ~level_first:(int_of (v 6))
               ~level_count:(int_of (v 7))
               ~pl
               ~inl:(int_of (v 11)) )))
  in
  let label_classes =
    let names = names_of (Container.bytes c "label_names") in
    let ls = Container.f32s c "label_styles" in
    if Array1.dim ls <> 16 * Array.length names then
      fail "label_styles: %d values for %d classes" (Array1.dim ls)
        (Array.length names);
    let styles =
      Array.mapi
        (fun i name ->
          Map_labels.style_of_floats ~name (fun j -> ls.{(16 * i) + j}))
        names
    in
    (match
       if label_ext_in file_version then Container.find c "label_style_ext"
       else None
     with
    | None -> ()
    | Some _ ->
        let ef = Container.f32s c "label_style_ext" in
        let ne = Array1.dim ef / label_ext_floats in
        if Array1.dim ef <> ne * label_ext_floats || ne = 0 then
          fail "label_style_ext: %d values" (Array1.dim ef);
        let nc = Array.length styles in
        for e = 0 to ne - 1 do
          let v j = ef.{(e * label_ext_floats) + j} in
          for j = 0 to label_ext_floats - 1 do
            if not (Float.is_finite (v j)) then
              fail "label_style_ext entry %d value %d not finite" e j
          done;
          let i = int_of (v 0) in
          if
            Float.of_int i <>. v 0
            || i < 0 || i >= nc
            || (e > 0 && v 0 <=. ef.{(e - 1) * label_ext_floats})
          then fail "label_style_ext: class %g (entry %d)" (v 0) e;
          let flags = int_of (v 1) in
          if flags land lnot 3 <> 0 then
            fail "label_style_ext class %d: flags %d" i flags;
          let tracking_px = v 2 in
          let wrap_chars = int_of (v 3) in
          let offset_px = v 4 in
          let within lo hi x = Float.is_finite x && x >=. lo && x <=. hi in
          if
            not
              (within 0. 64. tracking_px && wrap_chars >= 0 && wrap_chars <= 256
              && within (-64.) 64. offset_px)
          then fail "label_style_ext class %d: tracking/wrap/offset" i;
          let shield =
            if flags land 2 = 0 then None
            else begin
              let border_px = v 13
              and pad_x = v 14
              and pad_y = v 15
              and radius_px = v 16 in
              if
                not
                  (within 0. 64. border_px && within 0. 64. pad_x
                 && within 0. 64. pad_y && within 0. 64. radius_px)
              then fail "label_style_ext class %d: shield size" i;
              Some
                {
                  Map_labels.fill = { r = v 5; g = v 6; b = v 7; a = v 8 };
                  border = { r = v 9; g = v 10; b = v 11; a = v 12 };
                  border_px;
                  pad_x;
                  pad_y;
                  radius_px;
                }
            end
          in
          styles.(i) <-
            {
              styles.(i) with
              uppercase = flags land 1 <> 0;
              tracking_px;
              wrap_chars;
              offset_px;
              shield;
            }
        done);
    styles
  in
  let label_tiers, label_nodes =
    Array.split
      (Array.init nlt (fun k ->
           let v j = int_of lt.{(8 * k) + j} in
           let first = v 0 and count = v 1 in
           if first < 0 || count < 0 || first + count > total then
             fail "label tier %d: chunks %d+%d" k first count;
           label_page_levels.(k) <- v 4;
           ( { label_first = first; label_count = count },
             tree ~first ~count ~level_first:(v 2) ~level_count:(v 3) ~pl:(v 4)
               ~inl:(v 7) )))
  in
  let extras =
    if
      file_version < 9
      || dashes_in file_version
         && Option.is_none (Container.find c "label_sets")
    then no_extras
    else begin
      let ls = Container.f64s c "label_sets"
      and li = Container.i32s c "label_icons" in
      let nb = Container.f32s c "icon_boxes" in
      let inames = names_of (Container.bytes c "icon_names")
      and icons_file =
        if file_version >= 16 && Option.is_some (Container.find c "icons_file")
        then Container.bytes c "icons_file"
        else ""
      in
      let paths =
        if String.equal icons_file "" then
          names_of (Container.bytes c "icon_paths")
        else Array.make (Array.length inames) ""
      in
      let per_set = if set_bytes_in file_version then 3 else 2 in
      if Array1.dim ls mod per_set <> 0 then
        fail "label_sets: %d values" (Array1.dim ls);
      if Array1.dim li <> 2 * Array.length label_classes then
        fail "label_icons: %d values for %d classes" (Array1.dim li)
          (Array.length label_classes);
      let ni = Array.length inames in
      if Array.length paths <> ni || Array1.dim nb <> 6 * ni then
        fail "icons: %d names, %d paths, %d box values" ni (Array.length paths)
          (Array1.dim nb);
      {
        sets =
          Array.init
            (Array1.dim ls / per_set)
            (fun j ->
              {
                set_tier = int_of ls.{per_set * j};
                set_min_zoom = ls.{(per_set * j) + 1};
                set_chunk_bytes =
                  (if per_set = 3 then int_of ls.{(per_set * j) + 2} else 0);
              });
        icons =
          Array.init ni (fun j ->
              let b k = nb.{(6 * j) + k} in
              {
                icon_name = inames.(j);
                path = paths.(j);
                view =
                  {
                    min_x = b 0;
                    min_y = b 1;
                    max_x = b 0 +. b 2;
                    max_y = b 1 +. b 3;
                  };
                icon_px = b 4;
                icon_halo_px = b 5;
              });
        class_icon =
          Array.init (Array.length label_classes) (fun k ->
              Int32.to_int li.{2 * k});
        class_pass =
          Array.init (Array.length label_classes) (fun k ->
              Int32.to_int li.{(2 * k) + 1});
        icons_file;
      }
    end
  in
  (* Pages: per tier in order, geometry then labels; their chunk ranges are checked by
     [check]. *)
  let owner = Array.make np (false, -1) in
  let assign ~labels k pfirst pcount =
    if pfirst < 0 || pcount < 0 || pfirst + pcount > np then
      fail "tier %d: pages %d+%d" k pfirst pcount;
    for j = pfirst to pfirst + pcount - 1 do
      if snd owner.(j) >= 0 then fail "page %d in two tiers" j;
      owner.(j) <- (labels, k)
    done
  in
  Array.iteri
    (fun k _ ->
      assign ~labels:false k
        (int_of tf.{(k * 12) + 9})
        (int_of tf.{(k * 12) + 10}))
    tiers;
  Array.iteri
    (fun k _ ->
      assign ~labels:true k (int_of lt.{(8 * k) + 5}) (int_of lt.{(8 * k) + 6}))
    label_tiers;
  let pages =
    Array.init np (fun j ->
        let labels, tier = owner.(j) in
        if tier < 0 then fail "page %d in no tier" j;
        let v k = pf.{(4 * j) + k} in
        {
          labels;
          tier;
          offset = v 0;
          length = int_of (v 1);
          first = int_of (v 2);
          count = int_of (v 3);
          hash = String.sub phashes (j * hash_len) hash_len;
        })
  in
  let data_parts =
    match
      if data_parts_in file_version then Container.find c "data_parts" else None
    with
    | None -> [||]
    | Some _ ->
        let pf = Container.f64s c "data_parts" in
        let n = Array1.dim pf in
        if n = 0 then fail "data_parts: empty";
        Array.init n (fun i -> pf.{i})
  in
  let t =
    {
      frame;
      background = { r = bg.{0}; g = bg.{1}; b = bg.{2}; a = bg.{3} };
      classes;
      layers;
      fanout;
      data_length = meta.{3};
      data_parts;
      chunk_format;
      content_hash;
      buckets = int_of meta.{4};
      layer_step = int_of meta.{5};
      data = Container.bytes c "data_file";
      tiers;
      chunks;
      nodes;
      label_classes;
      label_tiers;
      label_nodes;
      paging =
        {
          level = page_levels;
          label_level = label_page_levels;
          pages;
          loaded = Array.make np false;
          index = Container.bytes c "index_file";
          index_length = meta.{1};
        };
      extras;
    }
  in
  check t;
  t

(* A version 4 manifest (one file, every chunk), for osmq map-index. *)
let read_version4 src =
  let c = Container.read ~magic ~version:4 src in
  (* The parts that did not change: read through a version 5 view of the sections. *)
  let tf = Container.f64s c "tiers"
  and cf = Container.f64s c "chunks"
  and lt4 = Container.f64s c "label_tiers" in
  let nt = Array1.dim tf / 8
  and nch = Array1.dim cf / 8
  and nlt = Array1.dim lt4 / 4 in
  if
    Array1.dim tf <> nt * 8
    || Array1.dim cf <> nch * 8
    || Array1.dim lt4 <> nlt * 4
  then fail "tiers, chunks or label tiers: sizes";
  let hashes = Container.bytes c "chunk_hash" in
  if String.length hashes <> nch * hash_len then
    fail "chunk_hash: %d bytes for %d chunks" (String.length hashes) nch;
  let tiers5 =
    Array.init nt (fun k ->
        let v j = tf.{(k * 8) + j} in
        [| v 0; v 1; v 2; v 3; v 4; v 5; v 6; v 7; 0.; 0.; 0.; v 4 |])
  in
  let label5 =
    Array.init nlt (fun k ->
        let v j = lt4.{(k * 4) + j} in
        [| v 0; v 1; v 2; v 3; 0.; 0.; 0.; v 0 |])
  in
  let sec name =
    match Container.find c name with
    | Some _ -> name
    | None -> fail "%s: missing" name
  in
  let pass_through =
    List.map
      (fun name ->
        ignore (sec name);
        match name with
        | "frame" | "meta" | "chunks" | "nodes" ->
            (name, Container.F64 (Container.f64s c name))
        | "background" | "paints" | "label_styles" ->
            (name, F32 (Container.f32s c name))
        | "layers" | "levels" -> (name, I32 (Container.i32s c name))
        | _ -> (name, Bytes (Container.bytes c name)))
      [
        "frame";
        "background";
        "class_names";
        "layers";
        "paints";
        "meta";
        "data_file";
        "chunks";
        "chunk_hash";
        "label_names";
        "label_styles";
        "levels";
        "nodes";
      ]
  in
  let b =
    Container.to_bytes ~magic ~version:5
      (pass_through
      @ [
          ("index_file", Bytes "");
          ("tiers", F64 (f64 (Array.concat (Array.to_list tiers5))));
          ("pages", F64 (f64 [||]));
          ("page_hash", Bytes "");
          ("label_tiers", F64 (f64 (Array.concat (Array.to_list label5))));
        ])
  in
  read (Container.source_of_string (Bytes.unsafe_to_string b))

(* ---- Pages ---- *)

let page_bytes t j =
  let pg = t.paging.pages.(j) in
  let pl =
    if pg.labels then label_page_level t pg.tier else page_level t pg.tier
  in
  let lv = if pg.labels then t.label_nodes.(pg.tier) else t.nodes.(pg.tier) in
  let size = pow t.fanout pl in
  let local =
    (pg.first
    -
    if pg.labels then t.label_tiers.(pg.tier).label_first
    else t.tiers.(pg.tier).chunk_first)
    / size
  in
  let nodes = ref [] in
  for l = 1 to pl - 1 do
    let per = pow t.fanout l in
    let n = (pg.count + per - 1) / per and off = local * (size / per) in
    for i = 0 to n - 1 do
      nodes := List.rev_append (box_floats lv.(l - 1).(off + i)) !nodes
    done
  done;
  let cs = Array.sub t.chunks pg.first pg.count in
  Container.to_bytes ~magic:page_magic
    ~version:(page_version_of_format t.chunk_format)
    ([
       ( "head",
         Container.F64
           (f64
              [|
                (if pg.labels then 1. else 0.);
                float pg.tier;
                float pg.first;
                float pg.count;
                float pl;
                0.;
                0.;
                0.;
              |]) );
       ( "chunks",
         F64
           (f64
              (Array.of_list
                 (List.concat_map
                    (chunk_floats t.chunk_format)
                    (Array.to_list cs)))) );
       ( "chunk_hash",
         Bytes
           (String.concat "" (List.map (fun c -> c.hash) (Array.to_list cs))) );
     ]
    @ tail_hashes t.chunk_format (Array.to_list cs)
    @ [ ("nodes", F64 (f64 (Array.of_list (List.rev !nodes)))) ])

let load_page t j src =
  if j < 0 || j >= Array.length t.paging.pages then
    invalid_arg "Map_manifest.load_page";
  let pg = t.paging.pages.(j) in
  let c =
    Container.read ~magic:page_magic
      ~version:(page_version_of_format t.chunk_format)
      src
  in
  let head = Container.f64s c "head" in
  let pl =
    if pg.labels then label_page_level t pg.tier else page_level t pg.tier
  in
  if
    Array1.dim head < 5
    || (head.{0} <>. if pg.labels then 1. else 0.)
    || head.{1} <>. float pg.tier
    || head.{2} <>. float pg.first
    || head.{3} <>. float pg.count
    || head.{4} <>. float pl
  then fail "page %d: its head does not match the manifest" j;
  let cf = Container.f64s c "chunks"
  and hashes = Container.bytes c "chunk_hash"
  and nd = Container.f64s c "nodes" in
  let tails =
    if t.chunk_format = 3 then Container.bytes c "tail_hash" else ""
  in
  if
    Array1.dim cf <> record_len t.chunk_format * pg.count
    || String.length hashes <> hash_len * pg.count
    || (t.chunk_format = 3 && String.length tails <> hash_len * pg.count)
  then fail "page %d: chunks of the wrong size" j;
  let cs =
    Array.init pg.count (fun i ->
        chunk_at t.chunk_format t.content_hash cf hashes tails i)
  in
  let prev =
    ref
      (if pg.first > 0 && t.chunks.(pg.first - 1).length > 0 then
         t.chunks.(pg.first - 1).offset +. float t.chunks.(pg.first - 1).length
       else 0.)
  in
  Array.iteri
    (fun i c ->
      check_chunk t (pg.first + i) c;
      if c.offset <. !prev then
        fail "page %d: chunk %d overlaps" j (pg.first + i);
      prev := c.offset +. float c.length)
    cs;
  (* Its subtree: the levels below the page, recomputed from the chunks' boxes, must be
     those stored, and their top the page's box in the manifest. *)
  let lv = if pg.labels then t.label_nodes.(pg.tier) else t.nodes.(pg.tier) in
  let sub = levels ~fanout:t.fanout (Array.map (fun c -> c.box) cs) in
  let size = pow t.fanout pl in
  let local =
    (pg.first
    -
    if pg.labels then t.label_tiers.(pg.tier).label_first
    else t.tiers.(pg.tier).chunk_first)
    / size
  in
  let stored = ref [] and k = ref 0 in
  for l = 1 to pl - 1 do
    let per = pow t.fanout l in
    let n = (pg.count + per - 1) / per in
    if 4 * (!k + n) > Array1.dim nd then
      fail "page %d: nodes of the wrong size" j;
    stored := (l, Array.init n (fun i -> box_at nd (4 * (!k + i)))) :: !stored;
    k := !k + n
  done;
  if 4 * !k <> Array1.dim nd then fail "page %d: nodes of the wrong size" j;
  (* The union of the page's leaves at the page level. *)
  let top =
    Array.fold_left (fun b c -> Map_chunk.union b c.box) Map_chunk.empty_box cs
  in
  if not (box_equal top lv.(pl - 1).(local)) then
    fail "page %d: its chunks' boxes do not make its box in the manifest" j;
  List.iter
    (fun (l, boxes) ->
      let mine = if l - 1 < Array.length sub then sub.(l - 1) else [| top |] in
      if not (box_array_equal mine boxes) then
        fail "page %d: level %d boxes are not the unions of their children" j l)
    !stored;
  Array.blit cs 0 t.chunks pg.first pg.count;
  List.iter
    (fun (l, boxes) ->
      let per = pow t.fanout l in
      Array.blit boxes 0 lv.(l - 1) (local * (size / per)) (Array.length boxes))
    !stored;
  t.paging.loaded.(j) <- true

let page_hash_ok ~digest t (pg : page) bytes =
  String.equal (digest t.content_hash bytes) pg.hash

(* Pages of [size] chunks (a power of the fanout) for the tiers with more chunks than
   that; the index file's bytes. *)
let paginate ?(page_chunks = 256) ?(mapi = Array.init) ~digest t ~index =
  let pl = ref 1 in
  while pow t.fanout !pl < page_chunks do
    incr pl
  done;
  let pl = !pl in
  let level_of count = if count <= pow t.fanout pl then 0 else pl in
  let level = Array.map (fun tr -> level_of tr.chunk_count) t.tiers in
  let label_level =
    Array.map (fun lt -> level_of lt.label_count) t.label_tiers
  in
  let ranges = ref [] in
  let add ~labels k first count l =
    if l > 0 then begin
      let size = pow t.fanout l in
      let j = ref 0 in
      while !j * size < count do
        ranges :=
          (labels, k, first + (!j * size), min size (count - (!j * size)))
          :: !ranges;
        incr j
      done
    end
  in
  Array.iteri
    (fun k tr -> add ~labels:false k tr.chunk_first tr.chunk_count level.(k))
    t.tiers;
  Array.iteri
    (fun k lt ->
      add ~labels:true k lt.label_first lt.label_count label_level.(k))
    t.label_tiers;
  let ranges = Array.of_list (List.rev !ranges) in
  let index = if Array.length ranges = 0 then "" else index in
  let draft =
    Array.map
      (fun (labels, tier, first, count) ->
        { labels; tier; first; count; offset = 0.; length = 0; hash = "" })
      ranges
  in
  let t' =
    {
      t with
      paging =
        {
          level;
          label_level;
          pages = draft;
          loaded = Array.make (Array.length draft) true;
          index;
          index_length = 0.;
        };
    }
  in
  let n_pages = Array.length draft in
  let built =
    mapi n_pages (fun j ->
        let b = Bytes.unsafe_to_string (page_bytes t' j) in
        (b, digest t.content_hash b))
  in
  let total_len =
    Array.fold_left
      (fun acc (b, _) -> ((acc + 63) / 64 * 64) + String.length b)
      0 built
  in
  let buf = Buffer.create (max 64 total_len) in
  let pages =
    Array.mapi
      (fun j (pg : page) ->
        let b, hash = Array.unsafe_get built j in
        let pad = ((Buffer.length buf + 63) / 64 * 64) - Buffer.length buf in
        if pad > 0 then Buffer.add_string buf (String.make pad '\000');
        let offset = float (Buffer.length buf) in
        Buffer.add_string buf b;
        { pg with offset; length = String.length b; hash })
      draft
  in
  let t'' =
    {
      t' with
      paging =
        { t'.paging with pages; index_length = float (Buffer.length buf) };
    }
  in
  (t'', Buffer.contents buf)

let load_index ~digest t src =
  Array.iteri
    (fun j (pg : page) ->
      if not t.paging.loaded.(j) then begin
        let s =
          src.Container.sub_string ~pos:(int_of_float pg.offset) ~len:pg.length
        in
        if not (page_hash_ok ~digest t pg s) then
          fail "page %d: its bytes do not hash to the manifest's" j;
        load_page t j (Container.source_of_string s)
      end)
    t.paging.pages

let complete t = Array.for_all (fun x -> x) t.paging.loaded

(* ---- Selection ---- *)

(* The chunks [first, first + count) and the levels [lv] above them. *)
let search_in t ~first ~count lv q =
  let f = t.fanout in
  let acc = ref [] in
  (* Node [i] of level [l] (level 0: the chunks); its children are [i * f ..] of level
     [l - 1]. *)
  let rec visit l i =
    if l = 0 then
      begin if Map_chunk.intersects t.chunks.(first + i).box q then
        acc := (first + i) :: !acc
      end
    else if Map_chunk.intersects lv.(l - 1).(i) q then
      let n = if l = 1 then count else Array.length lv.(l - 2) in
      for c = i * f to min n ((i + 1) * f) - 1 do
        visit (l - 1) c
      done
  in
  let top = Array.length lv in
  let n = if top = 0 then count else Array.length lv.(top - 1) in
  for i = 0 to n - 1 do
    visit top i
  done;
  List.rev !acc

let search t ~tier q =
  let tr = t.tiers.(tier) in
  search_in t ~first:tr.chunk_first ~count:tr.chunk_count t.nodes.(tier) q

(* The nodes of level [stop >= 1] meeting [q], by a walk from the top. *)
let search_level t ~count lv ~stop q =
  let f = t.fanout in
  let acc = ref [] in
  let rec visit l i =
    if Map_chunk.intersects lv.(l - 1).(i) q then
      if l = stop then acc := i :: !acc
      else
        for c = i * f to min (Array.length lv.(l - 2)) ((i + 1) * f) - 1 do
          visit (l - 1) c
        done
  in
  let top = Array.length lv in
  ignore count;
  if top >= stop then
    for i = 0 to Array.length lv.(top - 1) - 1 do
      visit top i
    done;
  List.rev !acc

let pages_in t ~labels ~tier q =
  let pl = if labels then label_page_level t tier else page_level t tier in
  if pl = 0 then []
  else
    let lv = if labels then t.label_nodes.(tier) else t.nodes.(tier) in
    let count =
      if labels then t.label_tiers.(tier).label_count
      else t.tiers.(tier).chunk_count
    in
    let first = page_first t ~labels tier in
    List.map (fun j -> first + j) (search_level t ~count lv ~stop:pl q)

let missing_pages t ~labels ~tier q =
  List.filter (fun j -> not t.paging.loaded.(j)) (pages_in t ~labels ~tier q)

let page_of_chunk t i =
  let pages = t.paging.pages in
  (* They are in the order of their chunks (check_pages). *)
  let lo = ref 0 and hi = ref (Array.length pages) in
  while !lo < !hi do
    let mid = (!lo + !hi) / 2 in
    if pages.(mid).first <= i then lo := mid + 1 else hi := mid
  done;
  let j = !lo - 1 in
  if j >= 0 && i < pages.(j).first + pages.(j).count then Some j else None

let search_labels t ~tier q =
  let lt = t.label_tiers.(tier) in
  search_in t ~first:lt.label_first ~count:lt.label_count t.label_nodes.(tier) q

let brute_force t ~tier q =
  let tr = t.tiers.(tier) in
  List.filter
    (fun i -> Map_chunk.intersects t.chunks.(i).box q)
    (List.init tr.chunk_count (fun k -> tr.chunk_first + k))

let brute_force_labels t ~tier q =
  let lt = t.label_tiers.(tier) in
  List.filter
    (fun i -> Map_chunk.intersects t.chunks.(i).box q)
    (List.init lt.label_count (fun k -> lt.label_first + k))

let label_tier_tier t j =
  if j < Array.length t.tiers then j
  else t.extras.sets.(j - Array.length t.tiers).set_tier

let label_tier_min_zoom t j =
  if j < Array.length t.tiers then 0.
  else t.extras.sets.(j - Array.length t.tiers).set_min_zoom

let label_tiers_of t ~tier =
  tier
  :: List.filter
       (fun j -> label_tier_tier t j = tier)
       (List.init (Array.length t.extras.sets) (fun s ->
            Array.length t.tiers + s))

let label_tier_of_chunk t i =
  let r = ref (-1) in
  Array.iteri
    (fun k lt ->
      if i >= lt.label_first && i < lt.label_first + lt.label_count then r := k)
    t.label_tiers;
  if !r < 0 then invalid_arg "Map_manifest.label_tier_of_chunk";
  !r

let tier_of_chunk t i =
  let r = ref (-1) in
  Array.iteri
    (fun k tr ->
      if i >= tr.chunk_first && i < tr.chunk_first + tr.chunk_count then r := k)
    t.tiers;
  Array.iteri
    (fun k lt ->
      if i >= lt.label_first && i < lt.label_first + lt.label_count then
        r := label_tier_tier t k)
    t.label_tiers;
  if !r < 0 then invalid_arg "Map_manifest.tier_of_chunk";
  !r

let class_icon t cls =
  if cls >= 0 && cls < Array.length t.extras.class_icon then
    t.extras.class_icon.(cls)
  else -1

let class_pass t cls =
  if cls >= 0 && cls < Array.length t.extras.class_pass then
    t.extras.class_pass.(cls)
  else 0

let icons_of_classes t =
  if Array.length t.extras.class_icon = 0 then None
  else Some t.extras.class_icon

let check_labels t i (l : Map_labels.t) =
  let j = label_tier_of_chunk t i in
  Map_labels.check
    ~classes:(Array.length t.label_classes)
    ?icons:(icons_of_classes t) l;
  if l.tier <> label_tier_tier t j then
    fail "label chunk %d: tier %d, not %d" i l.tier (label_tier_tier t j);
  let pass = if j < Array.length t.tiers then 0 else 1 in
  Array.iter
    (fun (lb : Map_labels.label) ->
      if class_pass t lb.cls <> pass then
        fail "label chunk %d: a label of class %d in label tier %d" i lb.cls j)
    l.labels

let scale_icons scale t =
  let scaled i = { i with icon_px = scale *. i.icon_px } in
  { t with extras = { t.extras with icons = Array.map scaled t.extras.icons } }

let set_icon_paths t text =
  let e = t.extras in
  let l = Array.of_list (String.split_on_char '\n' text) in
  (* Each followed by a newline. *)
  let n = Array.length e.icons in
  if Array.length l <> n + 1 || not (String.equal l.(n) "") then
    fail "%s: %d paths for %d icons" e.icons_file (Array.length l - 1) n;
  Array.iteri (fun j i -> check_path i.icon_name l.(j)) e.icons;
  Array.iteri (fun j i -> i.path <- l.(j)) e.icons
