open Js_of_ocaml
open Map_format

type entry = { x : int; y : int; w : int; h : int }

type shelf = {
  sy : int;
  sh : int;
  mutable sx : int;
  mutable stamp : int;  (** The last pass that used one of its images. *)
  mutable keys : (int * string) list;  (** Its images. *)
  mutable dx0 : int;
  mutable dx1 : int;
      (** Columns drawn and not uploaded yet (none when [dx1 <= dx0]). *)
  mutable gpu_dirty : bool;
      (** Evicted shelf whose GPU rows need a single clear before reuse. *)
}

type stats = {
  entries : int;
  rasterised : int;
  raster_ms : float;
  upload_ms : float;
  readback_ms : float;
  reset_ms : float;
  measured : int;
  measure_ms : float;
  resets : int;
  compactions : int;
  evictions : int;
  uploads : int;
  upload_bytes : int;
  bytes : int;
  used : float;
  predrawn : int;
}

module Int_tbl = Hashtbl.Make (Int)

module Pair_tbl = Hashtbl.Make (struct
  type t = int * string

  let equal (a, b) (c, d) = a = c && String.equal b d
  let hash (a, b) = a * 31 lxor String.hash b
end)

type t = {
  gl : Gl.ctx;
  styles : Map_labels.style array;
  icons : Map_manifest.icon array;
  paths : Js.Unsafe.any option array;
      (** The icons' [Path2D], made on first use. *)
  canvas : Dom_html.canvasElement Js.t;
  ctx : Js.Unsafe.any;
  mutable texture : WebGL.texture Js.t;
  mutable spare : WebGL.texture Js.t option;
      (** The texture before the last {!compact}, for the next one. *)
  mutable packer : packer option;
  aw : int;
  rows : int option;
  mutable ah : int;
  mutable tex_h : int;
  mutable dpr : float;
  entries : (entry * shelf) Pair_tbl.t;
  widths : float Pair_tbl.t;  (** Text width, device pixels (capped). *)
  mutable widths_old : float Pair_tbl.t;
  font_cache : string array;  (** Per-class CSS font string at current [dpr]. *)
  mutable shelves : shelf list;
  mutable bottom : int;
  mutable font : string;
      (** Of the canvas context, to set it only when it changes. *)
  mutable tracking : float;
      (** Current [letterSpacing] in device pixels (nan when reset). *)
  mutable rasterised : int;
  mutable raster_ms : float;
  mutable upload_ms : float;
  mutable readback_ms : float;
  mutable reset_ms : float;
  mutable measured : int;
  mutable measure_ms : float;
  mutable resets : int;
  mutable compactions : int;
  mutable evictions : int;
  mutable pass : int;
  mutable uploads : int;
  mutable upload_bytes : int;
  (* Drawing elsewhere (the label worker): [None], drawn here. *)
  mutable drawer : (Js.Unsafe.any -> Js.Unsafe.any array -> unit) option;
  mutable requests : request list;  (** Not sent yet, last first. *)
  waiting : int Pair_tbl.t;  (** Images asked and not uploaded: their [seq]. *)
  sent : slot Int_tbl.t;
      (** By [seq]: the key and place of each image asked. *)
  arrived : (int * img_slice) Queue.t;
      (** Images drawn, not uploaded yet: [seq] and slice in the batch strip. *)
  mutable seq : int;
  mutable remote_drawn : int;
  (* Images the drawer drew before being asked (those of a result's labels, sent after
     it): announced ([Coming]), then drawn, by key; and those a place was taken for
     while they were coming, by key: their [seq] and when. *)
  pre : pre Pair_tbl.t;
  mutable pre_bytes : int;
  promised : (int * float) Pair_tbl.t;
  mutable predrawn : int;
  mutable generation : int;  (** Times emptied. *)
  mutable theme : Map_theme.t;  (** Of the boxes of the signs. *)
  mutable zeros : Typed_array.uint8Array Js.t;
}

and packer = {
  program : WebGL.program Js.t;
  vao : WebGL2.vertexArrayObject Js.t;
  vbuf : WebGL.buffer Js.t;
  u_atlas : [ `vec2 ] WebGL.uniformLocation Js.t;
  u_old : int WebGL.uniformLocation Js.t;
}

and slot = {
  key : int * string;
  shelf : shelf;
  px : int;
  py : int;
  iw : int;
  ih : int;
  cw : int;
  ch : int;  (** The rectangle cleared: the gutter and the shelf's height. *)
}

and img_slice = {
  buf : Typed_array.arrayBuffer Js.t;
  stride : int;
  bx : int;
  by : int;
  bw : int;
  bh : int;
  strip : strip;
}

(* The images of a batch share its buffer, freed with the last of them: that is what
   those kept cost. *)
and strip = { mutable held : int; size : int }
and pre = Coming of float | Drawn of img_slice

and request = {
  r_seq : int;
  r_icon : int;  (** -1: a text. *)
  r_cls : int;
  r_text : string;
  r_font : string;
  r_halo : float;
  r_w : int;
  r_h : int;
  r_cw : int;
  r_ch : int;
}

let now () = Js.to_float Performance.performance##now
let atlas_w = 2048

let fonts =
  {|"Noto Sans", "DejaVu Sans", Roboto, "Helvetica Neue", Arial, sans-serif|}

let font_of_style (s : Map_labels.style) dpr =
  Printf.sprintf "%s%s%.2fpx %s"
    (if s.italic then "italic " else "")
    (if s.bold then "bold " else "")
    (s.size_px *. dpr) fonts

let font t cls =
  let cached = t.font_cache.(cls) in
  if not (String.equal cached "") then cached
  else begin
    let f = font_of_style t.styles.(cls) t.dpr in
    t.font_cache.(cls) <- f;
    f
  end

let set (o : Js.Unsafe.any) name v = Js.Unsafe.set o (Js.string name) v
let str s = Js.Unsafe.inject (Js.string s)
let num f = Js.Unsafe.inject (Js.number_of_float f)

let make_texture (gl : Gl.ctx) w h =
  let tex = gl##createTexture in
  gl##activeTexture gl##._TEXTURE0;
  gl##bindTexture gl##._TEXTURE_2D_ tex;
  gl##texStorage2D gl##._TEXTURE_2D_ 1 gl##._RGBA8_ w h;
  List.iter
    (fun (p, v) -> gl##texParameteri gl##._TEXTURE_2D_ p v)
    [
      (gl##._TEXTURE_MIN_FILTER_, gl##._LINEAR);
      (gl##._TEXTURE_MAG_FILTER_, gl##._LINEAR);
    ];
  List.iter
    (fun p -> gl##texParameteri gl##._TEXTURE_2D_ p gl##._CLAMP_TO_EDGE_)
    [ gl##._TEXTURE_WRAP_S_; gl##._TEXTURE_WRAP_T_ ];
  tex

let atlas_height ?rows dpr =
  match rows with Some r -> r | None -> if dpr >. 1.5 then 2048 else 1024

(* The canvas is a copy of the atlas, in CPU memory ([willReadFrequently]): texts are
   drawn in place, and the rows drawn since the last {!flush} uploaded at once (one
   [getImageData] and one [texSubImage2D], not one per text). *)
let create ?rows ?(dpr = 1.) ?(remote = false) ?(icons = [||]) gl styles =
  let dpr = if Float.is_finite dpr && dpr >. 0. then dpr else 1. in
  let h0 = atlas_height ?rows dpr in
  let canvas = Dom_html.createCanvas Dom_html.document in
  let cw, ch = if remote then (1, 1) else (atlas_w, h0) in
  canvas##.width := cw;
  canvas##.height := ch;
  let opts =
    Js.Unsafe.obj
      [|
        ("alpha", Js.Unsafe.inject Js._true);
        ("willReadFrequently", Js.Unsafe.inject Js._true);
      |]
  in
  let ctx =
    Js.Unsafe.meth_call canvas "getContext"
      [| str "2d"; Js.Unsafe.inject opts |]
  in
  {
    gl;
    styles;
    icons;
    paths = Array.make (Array.length icons) None;
    canvas;
    ctx;
    texture = make_texture gl atlas_w h0;
    spare = None;
    packer = None;
    aw = atlas_w;
    ah = h0;
    tex_h = h0;
    rows;
    font = "";
    tracking = nan;
    dpr;
    entries = Pair_tbl.create 1024;
    widths = Pair_tbl.create 4096;
    widths_old = Pair_tbl.create 16;
    font_cache = Array.make (Array.length styles) "";
    shelves = [];
    bottom = 0;
    rasterised = 0;
    raster_ms = 0.;
    upload_ms = 0.;
    readback_ms = 0.;
    reset_ms = 0.;
    measured = 0;
    measure_ms = 0.;
    resets = 0;
    compactions = 0;
    evictions = 0;
    pass = 0;
    uploads = 0;
    upload_bytes = 0;
    drawer = None;
    requests = [];
    waiting = Pair_tbl.create 64;
    sent = Int_tbl.create 64;
    arrived = Queue.create ();
    seq = 0;
    remote_drawn = 0;
    pre = Pair_tbl.create 256;
    pre_bytes = 0;
    promised = Pair_tbl.create 64;
    predrawn = 0;
    generation = 0;
    theme = Map_theme.General;
    zeros = new%js Typed_array.uint8Array 0;
  }

let clear_canvas t =
  let c = t.ctx in
  let call name args =
    ignore (Js.Unsafe.meth_call c name args : Js.Unsafe.any)
  in
  call "save" [||];
  set c "globalCompositeOperation" (str "source-over");
  set c "fillStyle" (str "#000");
  call "fillRect" [| num 0.; num 0.; num (float t.aw); num (float t.ah) |];
  call "restore" [||]

(* Emptied (not counted as a reset: {!set_drawer}). *)
let clear t =
  let empty =
    t.tex_h = t.ah
    && Pair_tbl.length t.entries = 0
    && t.bottom = 0
    && Pair_tbl.length t.waiting = 0
    && Queue.is_empty t.arrived
    && Pair_tbl.length t.promised = 0
  in
  if not empty then begin
    let t0 = now () in
    Pair_tbl.reset t.entries;
    Pair_tbl.reset t.waiting;
    Int_tbl.reset t.sent;
    Queue.clear t.arrived;
    Pair_tbl.reset t.promised;
    t.generation <- t.generation + 1;
    t.requests <- [];
    t.shelves <- [];
    t.bottom <- 0;
    if Option.is_none t.drawer then clear_canvas t;
    t.gl##deleteTexture t.texture;
    Option.iter (fun s -> t.gl##deleteTexture s) t.spare;
    t.spare <- None;
    t.texture <- make_texture t.gl t.aw t.ah;
    t.tex_h <- t.ah;
    t.reset_ms <- t.reset_ms +. (now () -. t0)
  end

let reset t =
  clear t;
  t.resets <- t.resets + 1

let forget_fonts t =
  Pair_tbl.reset t.widths;
  Pair_tbl.reset t.widths_old;
  Array.fill t.font_cache 0 (Array.length t.font_cache) "";
  t.font <- "";
  t.tracking <- nan

let restyled t =
  forget_fonts t;
  Pair_tbl.reset t.pre;
  t.pre_bytes <- 0;
  reset t

(* The texts are coloured when drawn, but not the signs of the road numbers: only the
   dark theme has others. *)
let set_theme t theme =
  let dark = function Map_theme.Dark -> true | _ -> false in
  let changed = not (Bool.equal (dark theme) (dark t.theme)) in
  t.theme <- theme;
  if changed then begin
    let had_pre = Pair_tbl.length t.pre > 0 in
    Pair_tbl.reset t.pre;
    t.pre_bytes <- 0;
    if
      had_pre
      || Pair_tbl.length t.entries > 0
      || Pair_tbl.length t.waiting > 0
      || t.bottom > 0
    then reset t
  end

(* The images drawn without them are dropped. *)
let icons_changed t =
  Array.fill t.paths 0 (Array.length t.paths) None;
  if
    Pair_tbl.length t.entries > 0
    || Pair_tbl.length t.waiting > 0
    || Pair_tbl.length t.pre > 0
    || t.bottom > 0
  then reset t

let set_dpr t dpr =
  if dpr =. t.dpr then false
  else begin
    t.dpr <- dpr;
    forget_fonts t;
    let h = atlas_height ?rows:t.rows dpr in
    if h <> t.ah then begin
      if Option.is_none t.drawer then t.canvas##.height := h;
      t.ah <- h
    end;
    Pair_tbl.reset t.pre;
    t.pre_bytes <- 0;
    reset t;
    true
  end

(* The image of a label, device pixels: the text (its widest line), the halo on both
   sides and a pixel of margin; height 1.5 times the font size (accents, descenders, CJK)
   plus the halo, and [Label_place.line_em] times it a line after the first (a point of
   interest's name of several lines, [Label_place.wrap]). Also the page's worker's. *)
let block_px (s : Map_labels.style) ~dpr ~lines text_w =
  match s.shield with
  | Some sh ->
      let bw = sh.border_px *. dpr in
      let px = sh.pad_x *. dpr and py = sh.pad_y *. dpr in
      let w = int_of_float (Float.ceil (text_w +. (2. *. (px +. bw)) +. 2.)) in
      let h =
        int_of_float
          (Float.ceil
             (s.size_px *. dpr
              *. (1.1 +. (float (lines - 1) *. Label_place.line_em))
             +. (2. *. (py +. bw))
             +. 2.))
      in
      (w, h)
  | None ->
      let halo = s.halo_px *. dpr in
      let w = int_of_float (Float.ceil (text_w +. (2. *. halo) +. 2.)) in
      let h =
        int_of_float
          (Float.ceil
             (s.size_px *. dpr
              *. (1.5 +. (float (lines - 1) *. Label_place.line_em))
             +. (2. *. halo) +. 2.))
      in
      (w, h)

let pixel_size t ~cls ?(lines = 1) text_w =
  block_px t.styles.(cls) ~dpr:t.dpr ~lines text_w

(* A text's width, its widest line's, with [f] a line's. *)
let widest f text =
  if not (String.contains text '\n') then f text
  else
    List.fold_left
      (fun a l -> Float.max a (f l))
      0.
      (String.split_on_char '\n' text)

(* A lower bound of a text's width, device pixels: every ASCII alphanumeric glyph in
   sans-serif is well above 0.18 em even in narrow fonts (Arial 'i'/'l' is 0.222 em). *)
let least_width (s : Map_labels.style) ~dpr text =
  if Option.is_some (Route_sign.kind s.name) then
    Route_sign.least_width s text *. dpr
  else
    widest
      (fun l ->
        let n = ref 0 in
        for i = 0 to String.length l - 1 do
          let c = Char.code (String.unsafe_get l i) in
          if
            (c >= 48 && c <= 57) || (c >= 65 && c <= 90) || (c >= 97 && c <= 122)
          then incr n
        done;
        float !n *. s.size_px *. dpr *. 0.18)
      text

let is_signs (s : Map_labels.style) = Option.is_some (Route_sign.kind s.name)

let measure_text ctx text =
  let m = Js.Unsafe.meth_call ctx "measureText" [| str text |] in
  Js.float_of_number (Js.Unsafe.get m (Js.string "width"))

(* The width of the signs of routes, device pixels, [f] that of the text on one. *)
let signs_width (s : Map_labels.style) ~dpr f text =
  dpr *. Route_sign.total_width s (fun t -> f t /. dpr) text

let set_tracking ctx tr =
  set ctx "letterSpacing"
    (str (if tr >. 0. then Printf.sprintf "%.2fpx" tr else "0px"))

let set_font t cls =
  let f = font t cls in
  if not (String.equal f t.font) then begin
    set t.ctx "font" (str f);
    t.font <- f
  end;
  let tr = t.styles.(cls).tracking_px *. t.dpr in
  if tr <>. t.tracking then begin
    set_tracking t.ctx tr;
    t.tracking <- tr
  end

(* Two-generation cap on [t.widths] so long panning sessions do not grow
   unboundedly while keeping hot texts cached. *)
let widths_cap = 32768

let widths_find t key =
  match Pair_tbl.find_opt t.widths key with
  | Some _ as r -> r
  | None -> (
      match Pair_tbl.find_opt t.widths_old key with
      | Some w as r ->
          Pair_tbl.replace t.widths key w;
          r
      | None -> None)

let widths_put t key w =
  if Pair_tbl.length t.widths >= widths_cap then begin
    let prev = t.widths_old in
    Pair_tbl.reset prev;
    let cur = Pair_tbl.create 4096 in
    Pair_tbl.iter (fun k v -> Pair_tbl.replace cur k v) t.widths;
    t.widths_old <- cur;
    Pair_tbl.reset t.widths
  end;
  Pair_tbl.replace t.widths key w

let rec text_width t ~cls text =
  match widths_find t (cls, text) with
  | Some w -> w
  | None when String.contains text '\n' ->
      let w = widest (text_width t ~cls) text in
      widths_put t (cls, text) w;
      w
  | None when is_signs t.styles.(cls) ->
      set_font t cls;
      let w = signs_width t.styles.(cls) ~dpr:t.dpr (measure_text t.ctx) text in
      widths_put t (cls, text) w;
      w
  | None ->
      let t0 = now () in
      set_font t cls;
      let m = Js.Unsafe.meth_call t.ctx "measureText" [| str text |] in
      let w = Js.float_of_number (Js.Unsafe.get m (Js.string "width")) in
      widths_put t (cls, text) w;
      t.measured <- t.measured + 1;
      t.measure_ms <- t.measure_ms +. (now () -. t0);
      w

let sign_at t ~cls text x =
  set_font t cls;
  Route_sign.index_at t.styles.(cls)
    (fun s -> measure_text t.ctx s /. t.dpr)
    text x

let text_px t ~cls text =
  pixel_size t ~cls
    ~lines:(Label_place.line_count text)
    (text_width t ~cls text)

let set_width t ~cls text w =
  if Option.is_none (widths_find t (cls, text)) then widths_put t (cls, text) w

let size t ~cls text =
  let w, h = text_px t ~cls text in
  (float w /. t.dpr, float h /. t.dpr)

let min_size t ~cls text =
  let lines = Label_place.line_count text in
  let tw =
    match widths_find t (cls, text) with
    | Some tw -> tw
    | None -> least_width t.styles.(cls) ~dpr:t.dpr text
  in
  let w, h = pixel_size t ~cls ~lines tw in
  (float w /. t.dpr, float h /. t.dpr)

let begin_pass t = t.pass <- t.pass + 1
let fitting h s = s.sh >= h && s.sh * 4 <= h * 5

(* A place for [w] by [h] in the shelves: a shelf of a height between [h] and 1.25 [h]
   with room, else a new shelf of [h] rounded up to 4 pixels, else (the atlas full) the
   least recently used shelf of a fitting height not used by this pass, emptied. *)
let alloc t w h =
  let put s =
    let x = s.sx in
    s.sx <- s.sx + w + 1;
    Some (s, x, s.sy)
  in
  if w > t.aw || h > t.ah then None
  else
    match
      List.find_opt (fun s -> fitting h s && s.sx + w <= t.aw) t.shelves
    with
    | Some s -> put s
    | None -> (
        let sh = (h + 3) / 4 * 4 in
        if t.bottom + sh <= t.ah then begin
          let s =
            {
              sy = t.bottom;
              sh;
              sx = 0;
              stamp = t.pass;
              keys = [];
              dx0 = max_int;
              dx1 = 0;
              gpu_dirty = false;
            }
          in
          t.bottom <- t.bottom + sh + 1;
          t.shelves <- s :: t.shelves;
          put s
        end
        else
          let lru =
            List.fold_left
              (fun best s ->
                if fitting h s && s.stamp < t.pass then
                  match best with
                  | Some b when b.stamp <= s.stamp -> best
                  | _ -> Some s
                else best)
              None t.shelves
          in
          match lru with
          | None -> None
          | Some s ->
              List.iter
                (fun k ->
                  Pair_tbl.remove t.entries k;
                  (match Pair_tbl.find_opt t.waiting k with
                  | Some seq ->
                      Int_tbl.remove t.sent seq;
                      Pair_tbl.remove t.waiting k
                  | None -> ());
                  Pair_tbl.remove t.promised k)
                s.keys;
              s.keys <- [];
              s.sx <- 0;
              s.gpu_dirty <- true;
              t.evictions <- t.evictions + 1;
              put s)

(* Into the canvas at [(x0, y0)], clipped to the entry's rectangle. Also clears the 1 px
   right gutter and any shelf height below [h] so bilinear sampling on evicted shelves
   never bleeds stale pixels. *)
(* Drawing a text into a 2D context (the atlas's canvas, or the worker's): its rectangle
   [(x0, y0, w, h)] cleared, with the gutter and the shelf's height ([cw], [ch]). *)
let css_colour (col : Map_pack.colour) =
  let ch f = max 0 (min 255 (int_of_float (Float.round (f *. 255.)))) in
  if col.a >=. 1. then
    Printf.sprintf "rgb(%d,%d,%d)" (ch col.r) (ch col.g) (ch col.b)
  else
    Printf.sprintf "rgba(%d,%d,%d,%.3f)" (ch col.r) (ch col.g) (ch col.b) col.a

let draw_shield (c : Js.Unsafe.any) ~font ~tracking ~theme
    ~(style : Map_labels.style) ~(sh : Map_labels.shield) ~dpr text ~x0 ~y0 ~w
    ~h ~cw ~ch =
  let text_colour, fill, border =
    Map_theme.shield_colours theme style.name ~text:style.colour ~fill:sh.fill
      ~border:sh.border
  in
  let call name args =
    ignore (Js.Unsafe.meth_call c name args : Js.Unsafe.any)
  in
  let rect =
    [| num (float x0); num (float y0); num (float w); num (float h) |]
  in
  call "save" [||];
  set c "globalCompositeOperation" (str "source-over");
  call "clearRect"
    [| num (float x0); num (float y0); num (float cw); num (float ch) |];
  call "beginPath" [||];
  call "rect" rect;
  call "clip" [||];
  let bw = sh.border_px *. dpr in
  let inset = 1. +. (bw /. 2.) in
  let pw = Float.max 1. (float w -. (2. *. inset))
  and ph = Float.max 1. (float h -. (2. *. inset)) in
  let rad = Float.min (sh.radius_px *. dpr) (Float.min (pw /. 2.) (ph /. 2.)) in
  let rx = float x0 +. inset and ry = float y0 +. inset in
  call "beginPath" [||];
  call "moveTo" [| num (rx +. rad); num ry |];
  call "arcTo"
    [| num (rx +. pw); num ry; num (rx +. pw); num (ry +. ph); num rad |];
  call "arcTo"
    [| num (rx +. pw); num (ry +. ph); num rx; num (ry +. ph); num rad |];
  call "arcTo" [| num rx; num (ry +. ph); num rx; num ry; num rad |];
  call "arcTo" [| num rx; num ry; num (rx +. pw); num ry; num rad |];
  call "closePath" [||];
  set c "fillStyle" (str (css_colour fill));
  call "fill" [||];
  if bw >. 0. && border.a >. 0. then begin
    set c "lineWidth" (num bw);
    set c "strokeStyle" (str (css_colour border));
    call "stroke" [||]
  end;
  set c "font" (str font);
  set_tracking c tracking;
  set c "textBaseline" (str "middle");
  set c "textAlign" (str "center");
  set c "direction" (str "inherit");
  set c "fillStyle" (str (css_colour text_colour));
  let cx = float x0 +. (float w /. 2.) and cy = float y0 +. (float h /. 2.) in
  let m : Js.Unsafe.any = Js.Unsafe.meth_call c "measureText" [| str text |] in
  let metric k =
    let v = Js.Unsafe.get m k in
    if String.equal (Js.to_string (Js.typeof v)) "number" then
      Js.float_of_number (Js.Unsafe.coerce v)
    else nan
  in
  let asc = metric "actualBoundingBoxAscent"
  and desc = metric "actualBoundingBoxDescent"
  and left = metric "actualBoundingBoxLeft"
  and right = metric "actualBoundingBoxRight" in
  let tx =
    if Float.is_finite left && Float.is_finite right then
      cx +. ((left -. right) /. 2.)
    else cx
  and ty =
    if Float.is_finite asc && Float.is_finite desc then
      cy +. ((asc -. desc) /. 2.)
    else cy
  in
  call "fillText" [| str text; num tx; num ty |];
  call "restore" [||]

(* Between two colours, from 1 to 21 (WCAG 2). *)
let contrast (a : Map_pack.colour) (b : Map_pack.colour) =
  let f v =
    if v <=. 0.04045 then v /. 12.92 else ((v +. 0.055) /. 1.055) ** 2.4
  in
  let lum (c : Map_pack.colour) =
    0.05 +. (0.2126 *. f c.r) +. (0.7152 *. f c.g) +. (0.0722 *. f c.b)
  in
  let a = lum a and b = lum b in
  Float.max a b /. Float.min a b

(* The signs of marked routes ({!Route_sign}), side by side, [h] less a pixel on each side
   high, each with a thin edge. The font is the class's. *)
let draw_signs (c : Js.Unsafe.any) ~font (s : Map_labels.style) ~dpr text ~x0
    ~y0 ~w ~h ~cw ~ch =
  let module S = Route_sign in
  let call name args =
    ignore (Js.Unsafe.meth_call c name (Array.map num args) : Js.Unsafe.any)
  in
  let paint colour = set c "fillStyle" (str (css_colour (S.colour colour))) in
  let poly l =
    call "beginPath" [||];
    List.iteri
      (fun i (x, y) -> call (if i = 0 then "moveTo" else "lineTo") [| x; y |])
      l;
    call "closePath" [||];
    call "fill" [||]
  in
  let line width l =
    call "beginPath" [||];
    List.iteri
      (fun i (x, y) -> call (if i = 0 then "moveTo" else "lineTo") [| x; y |])
      l;
    set c "lineWidth" (num width);
    call "stroke" [||]
  in
  let disc r x y =
    call "beginPath" [||];
    call "arc" [| x; y; r; 0.; 2. *. Float.pi |]
  in
  call "save" [||];
  set c "globalCompositeOperation" (str "source-over");
  call "clearRect" [| float x0; float y0; float cw; float ch |];
  set c "font" (str font);
  set_tracking c 0.;
  set c "textBaseline" (str "alphabetic");
  set c "textAlign" (str "center");
  set c "direction" (str "ltr");
  let measured t : Js.Unsafe.any =
    Js.Unsafe.meth_call c "measureText" [| str t |]
  in
  let metric m k =
    Js.float_of_number (Js.Unsafe.coerce (Js.Unsafe.get m (Js.string k)))
  in
  (* As measured: the image is no wider than that. *)
  let side = S.side s *. dpr in
  let top = float y0 +. ((float h -. side) /. 2.) in
  let draw (t : S.t) left width =
    let x f = left +. (f *. width) and y f = top +. (f *. side) in
    let cx = x 0.5 and cy = y 0.5 in
    (* In a square at the middle, whatever the width of the sign. *)
    let q f = cx +. ((f -. 0.5) *. side) in
    (* Round ends for the cycle routes, not to be taken for the numbers of roads. *)
    let radius =
      match t.ground with
      | Cycle_number _ -> 0.5 *. side
      | Colour _ | Hiking_number -> 0.18 *. side
    in
    let rounded inset =
      let l = left +. inset
      and tp = top +. inset
      and w = width -. (2. *. inset)
      and h = side -. (2. *. inset) in
      let r = Float.max 0. (radius -. inset) in
      call "beginPath" [||];
      call "moveTo" [| l +. r; tp |];
      call "arcTo" [| l +. w; tp; l +. w; tp +. h; r |];
      call "arcTo" [| l +. w; tp +. h; l; tp +. h; r |];
      call "arcTo" [| l; tp +. h; l; tp; r |];
      call "arcTo" [| l; tp; l +. w; tp; r |];
      call "closePath" [||]
    in
    let rect a b c d =
      call "fillRect" [| x a; y b; (c -. a) *. width; (d -. b) *. side |]
    in
    let ground, edge = S.ground_colours t in
    (* A text on a colour too close to its own would not be read. *)
    let hard c =
      (not (String.equal t.text "")) && contrast (S.colour t.ink) c <. 3.
    in
    (* Then a bar goes under it, whole, rather than behind. *)
    let under =
      match t.shapes with
      | [ (n, S.Bar) ] -> hard (S.colour n) && not (hard ground)
      | _ -> false
    in
    call "save" [||];
    rounded 0.;
    call "clip" [||];
    set c "fillStyle" (str (css_colour ground));
    call "fillRect" [| left; top; width; side |];
    List.iter
      (fun (colour, (shape : S.shape)) ->
        paint colour;
        set c "strokeStyle" (str (css_colour (S.colour colour)));
        let thick = 0.16 *. side in
        match shape with
        | Bar when under -> rect 0. 0.7 1. 0.9
        | Bar -> rect 0. 0.33 1. 0.67
        | Stripe -> call "fillRect" [| q 0.33; y 0.; 0.34 *. side; side |]
        | Upper -> rect 0. 0. 1. 0.5
        | Lower -> rect 0. 0.5 1. 1.
        | Left -> rect 0. 0. 0.5 1.
        | Right -> rect 0.5 0. 1. 1.
        | Frame ->
            let t = 0.15 *. side in
            call "fillRect" [| left; top; width; t |];
            call "fillRect" [| left; top +. side -. t; width; t |];
            call "fillRect" [| left; top; t; side |];
            call "fillRect" [| left +. width -. t; top; t; side |]
        | Circle ->
            disc (0.32 *. side) cx cy;
            set c "lineWidth" (num (0.14 *. side));
            call "stroke" [||]
        | Dot ->
            disc (0.34 *. side) cx cy;
            call "fill" [||]
        | Cross ->
            let a = 0.14 and b = 0.13 in
            call "fillRect"
              [|
                q a; y (0.5 -. b); (1. -. (2. *. a)) *. side; 2. *. b *. side;
              |];
            call "fillRect"
              [|
                q (0.5 -. b); y a; 2. *. b *. side; (1. -. (2. *. a)) *. side;
              |]
        | X ->
            line thick [ (q 0.18, y 0.18); (q 0.82, y 0.82) ];
            line thick [ (q 0.82, y 0.18); (q 0.18, y 0.82) ]
        | Slash -> line thick [ (q 0., y 1.); (q 1., y 0.) ]
        | Backslash -> line thick [ (q 0., y 0.); (q 1., y 1.) ]
        | Diamond ->
            poly
              [
                (q 0.5, y 0.12);
                (q 0.88, y 0.5);
                (q 0.5, y 0.88);
                (q 0.12, y 0.5);
              ]
        | Diamond_line ->
            line (0.12 *. side)
              [
                (q 0.5, y 0.15);
                (q 0.85, y 0.5);
                (q 0.5, y 0.85);
                (q 0.15, y 0.5);
                (q 0.5, y 0.15);
                (q 0.85, y 0.5);
              ]
        | Triangle -> poly [ (q 0.5, y 0.14); (q 0.9, y 0.84); (q 0.1, y 0.84) ]
        | Triangle_turned ->
            poly [ (q 0.5, y 0.86); (q 0.9, y 0.16); (q 0.1, y 0.16) ]
        | Triangle_line ->
            line (0.12 *. side)
              [
                (q 0.5, y 0.2);
                (q 0.84, y 0.8);
                (q 0.16, y 0.8);
                (q 0.5, y 0.2);
                (q 0.84, y 0.8);
              ]
        | Rectangle ->
            call "fillRect" [| q 0.2; y 0.2; 0.6 *. side; 0.6 *. side |]
        | Rectangle_line ->
            set c "lineWidth" (num (0.12 *. side));
            call "strokeRect" [| q 0.22; y 0.22; 0.56 *. side; 0.56 *. side |]
        | Corner -> poly [ (x 0., y 0.); (x 1., y 0.); (x 0., y 1.) ]
        | Hexagon ->
            poly
              (List.init 6 (fun i ->
                   let a = float i *. Float.pi /. 3. in
                   ( cx +. (0.38 *. side *. Float.cos a),
                     cy +. (0.38 *. side *. Float.sin a) )))
        | Pointer ->
            poly [ (q 0.14, y 0.14); (q 0.88, y 0.5); (q 0.14, y 0.86) ]
        | Left_pointer ->
            poly [ (q 0.86, y 0.14); (q 0.12, y 0.5); (q 0.86, y 0.86) ]
        | Arrow ->
            line thick [ (q 0.1, y 0.5); (q 0.6, y 0.5) ];
            poly [ (q 0.5, y 0.2); (q 0.92, y 0.5); (q 0.5, y 0.8) ]
        | Left_arrow ->
            line thick [ (q 0.9, y 0.5); (q 0.4, y 0.5) ];
            poly [ (q 0.5, y 0.2); (q 0.08, y 0.5); (q 0.5, y 0.8) ]
        | Fork ->
            line thick [ (q 0.1, y 0.5); (q 0.5, y 0.5); (q 0.9, y 0.2) ];
            line thick [ (q 0.5, y 0.5); (q 0.9, y 0.8) ]
        | Shell ->
            (* Rays from a point, as the scallop of the ways of St James. *)
            List.iter
              (fun (a, b) ->
                line (0.09 *. side) [ (q 0.12, y 0.5); (q a, y b) ])
              [
                (0.5, 0.1);
                (0.75, 0.2);
                (0.88, 0.36);
                (0.92, 0.5);
                (0.88, 0.64);
                (0.75, 0.8);
                (0.5, 0.9);
              ])
      t.shapes;
    call "restore" [||];
    let ew = Float.max 1. (0.8 *. dpr) in
    rounded (ew /. 2.);
    set c "lineWidth" (num ew);
    set c "strokeStyle" (str (css_colour edge));
    call "stroke" [||];
    if not (String.equal t.text "") then begin
      paint t.ink;
      let m = measured t.text in
      let asc = metric m "actualBoundingBoxAscent"
      and desc = metric m "actualBoundingBoxDescent" in
      let cy = if under then y 0.38 else cy in
      let y = cy +. ((asc -. desc) /. 2.) in
      let write name =
        ignore
          (Js.Unsafe.meth_call c name [| str t.text; num cx; num y |]
            : Js.Unsafe.any)
      in
      (* Else it is cut out of the shape. *)
      if
        hard ground
        || (not under)
           && List.exists (fun (n, _) -> hard (S.colour n)) t.shapes
      then begin
        let ink = S.colour t.ink in
        let white = S.colour "white" and black = S.colour "black" in
        let halo =
          if not (hard ground) then ground
          else if contrast ink white >. contrast ink black then white
          else black
        in
        set c "lineWidth" (num (0.2 *. side));
        set c "lineJoin" (str "round");
        set c "strokeStyle" (str (css_colour halo));
        write "strokeText"
      end;
      write "fillText"
    end
  in
  let measure t = metric (measured t) "width" /. dpr in
  let signs = S.signs text in
  let total = S.total_width s measure text *. dpr in
  ignore
    (List.fold_left
       (fun left t ->
         let width = S.width s measure t *. dpr in
         draw t left width;
         left +. width +. (S.gap s *. dpr))
       (float x0 +. Float.max 1. ((float w -. total) /. 2.))
       signs);
  call "restore" [||]

let draw_text (c : Js.Unsafe.any) ~font ~halo ?(tracking = 0.) text ~x0 ~y0 ~w
    ~h ~cw ~ch =
  let call name args =
    ignore (Js.Unsafe.meth_call c name args : Js.Unsafe.any)
  in
  let rect =
    [| num (float x0); num (float y0); num (float w); num (float h) |]
  in
  call "save" [||];
  set c "globalCompositeOperation" (str "source-over");
  set c "fillStyle" (str "#000");
  call "fillRect"
    [| num (float x0); num (float y0); num (float cw); num (float ch) |];
  call "beginPath" [||];
  call "rect" rect;
  call "clip" [||];
  set c "font" (str font);
  set_tracking c tracking;
  set c "textBaseline" (str "middle");
  set c "direction" (str "inherit");
  set c "lineJoin" (str "round");
  (* One line: from the left margin (or centred when tracked), centred vertically.
     Several: each centred, spaced by [Label_place.line_em] font sizes. *)
  let lines =
    match String.split_on_char '\n' text with
    | [ l ] when tracking <=. 0. ->
        set c "textAlign" (str "left");
        [ (l, float x0 +. halo +. 1., float y0 +. (float h /. 2.)) ]
    | [ l ] ->
        set c "textAlign" (str "center");
        [ (l, float x0 +. (float w /. 2.), float y0 +. (float h /. 2.)) ]
    | ls ->
        set c "textAlign" (str "center");
        let n = List.length ls in
        let em =
          (float h -. (2. *. halo) -. 2.)
          /. (1.5 +. (float (n - 1) *. Label_place.line_em))
        in
        List.mapi
          (fun k l ->
            ( l,
              float x0 +. (float w /. 2.),
              float y0 +. halo +. 1.
              +. (em *. (0.75 +. (float k *. Label_place.line_em))) ))
          ls
  in
  let each f = List.iter (fun (l, x, y) -> f (str l) (num x) (num y)) lines in
  if halo >. 0. then begin
    set c "lineWidth" (num (2. *. halo));
    set c "strokeStyle" (str "#0f0");
    set c "fillStyle" (str "#0f0");
    each (fun l x y -> call "strokeText" [| l; x; y |]);
    each (fun l x y -> call "fillText" [| l; x; y |])
  end;
  set c "globalCompositeOperation" (str "lighter");
  set c "fillStyle" (str "#f00");
  each (fun l x y -> call "fillText" [| l; x; y |]);
  call "restore" [||]

(* Into the canvas at [(x0, y0)], clipped to the entry's rectangle. Also clears the 1 px
   right gutter and any shelf height below [h] so bilinear sampling on evicted shelves
   never bleeds stale pixels. *)
let clear_size t ~x0 ~y0 ~sh w = (min (w + 1) (t.aw - x0), min sh (t.ah - y0))

let rasterise t ~cls text ~x0 ~y0 ~sh (w, h) =
  let s = t.styles.(cls) in
  let cw, ch = clear_size t ~x0 ~y0 ~sh w in
  let tracking = s.tracking_px *. t.dpr in
  (match s.shield with
  | Some _ when is_signs s ->
      draw_signs t.ctx ~font:(font t cls) s ~dpr:t.dpr text ~x0 ~y0 ~w ~h ~cw
        ~ch
  | Some sh ->
      draw_shield t.ctx ~font:(font t cls) ~tracking ~theme:t.theme ~style:s ~sh
        ~dpr:t.dpr text ~x0 ~y0 ~w ~h ~cw ~ch
  | None ->
      draw_text t.ctx ~font:(font t cls) ~halo:(s.halo_px *. t.dpr) ~tracking
        text ~x0 ~y0 ~w ~h ~cw ~ch);
  (* restore () resets the font and letterSpacing. *)
  t.font <- "";
  t.tracking <- nan

(* Icons (points of interest, December 12, 2026): one image per icon, whatever the class
   (the shader colours it as the class's text: coverage in red, halo in green), under the
   key [(-1 - icon, "")]. Their size: [icon_px] (CSS pixels, the view box's larger side
   scaled to it) and the halo on both sides and a pixel of margin, as texts. *)
let icon_key i = (-1 - i, "")

let icon_size ~dpr (ic : Map_manifest.icon) =
  let s =
    int_of_float
      (Float.ceil ((ic.icon_px *. dpr) +. (2. *. ic.icon_halo_px *. dpr) +. 2.))
  in
  (s, s)

let icon_pixel_size t i = icon_size ~dpr:t.dpr t.icons.(i)

let icon_path paths (icons : Map_manifest.icon array) i =
  match paths.(i) with
  | Some p -> p
  | None ->
      let p =
        Js.Unsafe.new_obj Js.Unsafe.global##._Path2D [| str icons.(i).path |]
      in
      paths.(i) <- Some p;
      p

let draw_icon (c : Js.Unsafe.any) ~path (ic : Map_manifest.icon) ~dpr ~x0 ~y0 ~w
    ~h ~cw ~ch =
  let call name args =
    ignore (Js.Unsafe.meth_call c name args : Js.Unsafe.any)
  in
  let v = ic.view in
  let vw = v.max_x -. v.min_x and vh = v.max_y -. v.min_y in
  let scale = ic.icon_px *. dpr /. Float.max vw vh in
  let halo = ic.icon_halo_px *. dpr in
  call "save" [||];
  set c "globalCompositeOperation" (str "source-over");
  set c "fillStyle" (str "#000");
  call "fillRect"
    [| num (float x0); num (float y0); num (float cw); num (float ch) |];
  call "beginPath" [||];
  call "rect" [| num (float x0); num (float y0); num (float w); num (float h) |];
  call "clip" [||];
  (* The view box centred in the image. *)
  let cx = float x0 +. (float w /. 2.) and cy = float y0 +. (float h /. 2.) in
  call "translate" [| num cx; num cy |];
  call "scale" [| num scale; num scale |];
  call "translate"
    [| num (-.(v.min_x +. (vw /. 2.))); num (-.(v.min_y +. (vh /. 2.))) |];
  set c "lineJoin" (str "round");
  if halo >. 0. then begin
    (* In view box units: the scale applies to the line width too. *)
    set c "lineWidth" (num (2. *. halo /. scale));
    set c "strokeStyle" (str "#0f0");
    set c "fillStyle" (str "#0f0");
    call "stroke" [| path |];
    call "fill" [| path |]
  end;
  set c "globalCompositeOperation" (str "lighter");
  set c "fillStyle" (str "#f00");
  call "fill" [| path |];
  call "restore" [||]

let rasterise_icon t i ~x0 ~y0 ~sh (w, h) =
  let cw, ch = clear_size t ~x0 ~y0 ~sh w in
  draw_icon t.ctx
    ~path:(icon_path t.paths t.icons i)
    t.icons.(i) ~dpr:t.dpr ~x0 ~y0 ~w ~h ~cw ~ch;
  t.font <- "";
  t.tracking <- nan

(* ---- Drawing elsewhere (the label worker) ---- *)

(* A place waiting for its image (asked, or coming): uploaded when it is there. *)
let register t key (s : shelf) ~x ~y ~w ~h =
  let cw, ch = clear_size t ~x0:x ~y0:y ~sh:s.sh w in
  t.seq <- t.seq + 1;
  Pair_tbl.replace t.waiting key t.seq;
  let sl = { key; shelf = s; px = x; py = y; iw = w; ih = h; cw; ch } in
  Int_tbl.replace t.sent t.seq sl;
  (t.seq, sl)

(* Rectangles of a texture copied elsewhere in another of the same size by one draw of
   instanced quads: a call for each ([copyTexSubImage2D]) took 2 to 4 times as long. *)
let make_packer (gl : Gl.ctx) =
  let program =
    Gl.program gl ~name:"atlas_pack"
      ~vertex:
        {|#version 300 es
in vec4 a_places; // to, from
in vec2 a_size;
uniform vec2 u_atlas;
flat out ivec2 v_from;
void main() {
  vec2 corner = vec2(gl_VertexID & 1, gl_VertexID >> 1);
  v_from = ivec2(a_places.zw - a_places.xy);
  gl_Position = vec4((a_places.xy + corner * a_size) / u_atlas * 2. - 1., 0., 1.);
}|}
      ~fragment:
        {|#version 300 es
precision highp float;
precision highp int;
uniform highp sampler2D u_old;
flat in ivec2 v_from;
out vec4 color;
void main() { color = texelFetch(u_old, ivec2(gl_FragCoord.xy) + v_from, 0); }|}
  in
  let vao = gl##createVertexArray and vbuf = gl##createBuffer in
  gl##bindVertexArray vao;
  gl##bindBuffer gl##._ARRAY_BUFFER_ vbuf;
  List.iter
    (fun (name, size, offset) ->
      let a = Gl.attrib gl program name in
      gl##enableVertexAttribArray a;
      gl##vertexAttribPointer a size gl##._FLOAT Js._false 24 offset;
      gl##vertexAttribDivisor a 1)
    [ ("a_places", 4, 0); ("a_size", 2, 16) ];
  gl##bindVertexArray_ Js.null;
  {
    program;
    vao;
    vbuf;
    u_atlas = Gl.uniform gl program "u_atlas";
    u_old = Gl.uniform gl program "u_old";
  }

let area t = t.aw * t.ah

let needed t =
  let h =
    List.fold_left
      (fun h s -> if s.stamp = t.pass then h + s.sh + 1 else h)
      0 t.shelves
  in
  float h /. float t.ah

let copy_rectangles t ~old (rects : (entry * int * int) list) =
  let gl = t.gl in
  let packer =
    match t.packer with
    | Some p -> p
    | None ->
        let p = make_packer gl in
        t.packer <- Some p;
        p
  in
  let n = List.length rects in
  let data = new%js Typed_array.float32Array (6 * n) in
  List.iteri
    (fun i ((e : entry), x, y) ->
      List.iteri
        (fun j v -> Typed_array.set data ((6 * i) + j) (Js.float (float v)))
        [ x; y; e.x; e.y; e.w; e.h ])
    rects;
  let constant name = Js.Unsafe.get gl (Js.string name) in
  let call name args = (Js.Unsafe.meth_call gl name args : Js.Unsafe.any) in
  let target = constant "FRAMEBUFFER" in
  let previous = call "getParameter" [| constant "FRAMEBUFFER_BINDING" |] in
  let mask = call "getParameter" [| constant "COLOR_WRITEMASK" |] in
  let on = Js.Unsafe.inject Js._true in
  ignore (call "colorMask" [| on; on; on; on |]);
  let enabled =
    List.filter
      (fun c -> Js.to_bool (Js.Unsafe.coerce (call "isEnabled" [| c |])))
      (List.map constant
         [ "BLEND"; "DEPTH_TEST"; "STENCIL_TEST"; "SCISSOR_TEST" ])
  in
  List.iter (fun c -> ignore (call "disable" [| c |])) enabled;
  let fbo = gl##createFramebuffer in
  gl##bindFramebuffer gl##._FRAMEBUFFER fbo;
  gl##framebufferTexture2D gl##._FRAMEBUFFER gl##._COLOR_ATTACHMENT0_
    gl##._TEXTURE_2D_ t.texture 0;
  gl##viewport 0 0 t.aw t.ah;
  (* The images it had, when it is the spare one: the gutters must be empty. *)
  ignore
    (call "clearBufferfv"
       [|
         constant "COLOR";
         num 0.;
         Js.Unsafe.inject (new%js Typed_array.float32Array 4);
       |]);
  if n > 0 then begin
    gl##useProgram packer.program;
    gl##uniform2f packer.u_atlas (Js.float (float t.aw)) (Js.float (float t.ah));
    gl##uniform1i packer.u_old 0;
    gl##activeTexture gl##._TEXTURE0;
    gl##bindTexture gl##._TEXTURE_2D_ old;
    gl##bindVertexArray packer.vao;
    gl##bindBuffer gl##._ARRAY_BUFFER_ packer.vbuf;
    gl##bufferData gl##._ARRAY_BUFFER_ data gl##._DYNAMIC_DRAW_;
    gl##drawArraysInstanced gl##._TRIANGLE_STRIP_ 0 4 n;
    gl##bindVertexArray_ Js.null
  end;
  ignore (call "bindFramebuffer" [| target; previous |]);
  gl##deleteFramebuffer fbo;
  (* That of the canvas: asking for the one there was waits for the GPU, and what draws
     next sets its own. *)
  gl##viewport 0 0 gl##.drawingBufferWidth gl##.drawingBufferHeight;
  ignore (call "colorMask" (Array.init 4 (fun i -> Js.Unsafe.get mask i)));
  List.iter (fun c -> ignore (call "enable" [| c |])) enabled

(* The images [keep] accepts packed again, into the other texture (made the first time:
   most pages never need it, and it is 16 MB on a phone), copied by the GPU; the others
   are forgotten. An image waited for keeps its request and gets a new place. Only with
   a drawer: without, the canvas would have to follow. *)
let compact t ~keep =
  let t0 = now () in
  let kept =
    Pair_tbl.fold
      (fun k (e, _) l -> if keep k then (k, e) :: l else l)
      t.entries []
    (* The highest first: the shelves are better filled. *)
    |> List.sort (fun (_, (a : entry)) (_, (b : entry)) -> Int.compare b.h a.h)
  in
  let old = t.texture in
  t.texture <-
    (match t.spare with Some s -> s | None -> make_texture t.gl t.aw t.ah);
  t.spare <- Some old;
  Pair_tbl.reset t.entries;
  t.shelves <- [];
  t.bottom <- 0;
  let waiting = Pair_tbl.copy t.waiting and slots = Int_tbl.copy t.sent in
  Pair_tbl.reset t.waiting;
  Int_tbl.reset t.sent;
  let rects = ref [] in
  List.iter
    (fun (k, (e : entry)) ->
      match alloc t e.w e.h with
      | None -> ()
      | Some (s, x, y) -> (
          Pair_tbl.replace t.entries k ({ e with x; y }, s);
          s.keys <- k :: s.keys;
          match Pair_tbl.find_opt waiting k with
          | Some seq ->
              Pair_tbl.replace t.waiting k seq;
              Option.iter
                (fun sl ->
                  let cw, ch = clear_size t ~x0:x ~y0:y ~sh:s.sh e.w in
                  Int_tbl.replace t.sent seq
                    { sl with shelf = s; px = x; py = y; cw; ch })
                (Int_tbl.find_opt slots seq)
          | None -> rects := (e, x, y) :: !rects))
    kept;
  (* Not used by a pass yet. *)
  List.iter (fun s -> s.stamp <- 0) t.shelves;
  Pair_tbl.filter_map_inplace
    (fun k p -> if Pair_tbl.mem t.waiting k then Some p else None)
    t.promised;
  copy_rectangles t ~old !rects;
  t.reset_ms <- t.reset_ms +. (now () -. t0);
  t.compactions <- t.compactions + 1

let make_room t ~keep =
  if Option.is_some t.drawer then compact t ~keep else reset t

let request t (seq, sl) =
  let cls, text = sl.key in
  let icon, font, halo =
    if cls < 0 then (-1 - cls, "", 0.)
    else (-1, font t cls, t.styles.(cls).halo_px *. t.dpr)
  in
  t.requests <-
    {
      r_seq = seq;
      r_icon = icon;
      r_cls = cls;
      r_text = text;
      r_font = font;
      r_halo = halo;
      r_w = sl.iw;
      r_h = sl.ih;
      r_cw = sl.cw;
      r_ch = sl.ch;
    }
    :: t.requests

(* An image the drawer drew in advance is [w + 1] by [h] (the gutter, not the shelf's
   height: it does not know the place). *)
let fits_pre sl bw bh = bw = sl.iw + 1 && bh = sl.ih

(* An announced [Coming] image that never arrived within [coming_max_ms] is
   dropped so a cancelled pre-draw batch never stalls a future [obtain]. *)
let coming_max_ms = 5000.

let drop_pre t key (s : img_slice) =
  Pair_tbl.remove t.pre key;
  s.strip.held <- s.strip.held - 1;
  if s.strip.held = 0 then t.pre_bytes <- t.pre_bytes - s.strip.size

let hold_pre t key (s : img_slice) =
  if s.strip.held = 0 then t.pre_bytes <- t.pre_bytes + s.strip.size;
  s.strip.held <- s.strip.held + 1;
  Pair_tbl.replace t.pre key (Drawn s)

(* The image of [key], given a place: drawn in advance (queued for upload), coming
   (waited for), else asked of the drawer. *)
let obtain t key s ~x ~y ~w ~h =
  let ((seq, sl) as r) = register t key s ~x ~y ~w ~h in
  match Pair_tbl.find_opt t.pre key with
  | Some (Drawn slice) when fits_pre sl slice.bw slice.bh ->
      drop_pre t key slice;
      t.predrawn <- t.predrawn + 1;
      Queue.add (seq, slice) t.arrived
  | Some (Coming at) when now () -. at <=. coming_max_ms ->
      Pair_tbl.remove t.pre key;
      Pair_tbl.replace t.promised key (seq, now ())
  | Some (Coming _) ->
      Pair_tbl.remove t.pre key;
      request t r
  | Some (Drawn slice) ->
      drop_pre t key slice;
      request t r
  | None -> request t r

let set_drawer t d =
  t.drawer <- d;
  (* Shrink the main-thread backing canvas to 1x1 while a worker draws (saves 8-16 MB
     CPU RAM; measureText still works on a 1x1 canvas). *)
  let cw, ch = match d with Some _ -> (1, 1) | None -> (t.aw, t.ah) in
  if t.canvas##.width <> cw then t.canvas##.width := cw;
  if t.canvas##.height <> ch then t.canvas##.height := ch;
  t.font <- "";
  t.tracking <- nan;
  clear t

let waiting t = Pair_tbl.length t.waiting
let has_arrived t = not (Queue.is_empty t.arrived)
let is_waiting t ~cls text = Pair_tbl.mem t.waiting (cls, text)

(* An image announced and not come within [promise_ms] (it should follow its result at
   once) is asked. *)
let promise_ms = 1000.

let send t =
  if Pair_tbl.length t.promised > 0 then begin
    let time = now () in
    let late =
      Pair_tbl.fold
        (fun key (seq, at) l ->
          if time -. at >. promise_ms then (key, seq) :: l else l)
        t.promised []
    in
    List.iter
      (fun (key, seq) ->
        Pair_tbl.remove t.promised key;
        match Int_tbl.find_opt t.sent seq with
        | Some sl
          when Option.equal Int.equal
                 (Pair_tbl.find_opt t.waiting key)
                 (Some seq) ->
            request t (seq, sl)
        | _ -> ())
      late
  end;
  match (t.drawer, t.requests) with
  | Some f, (_ :: _ as l) ->
      let l = Array.of_list (List.rev l) in
      t.requests <- [];
      let reqs = new%js Typed_array.float64Array (8 * Array.length l) in
      Array.iteri
        (fun i r ->
          List.iteri
            (fun j v -> Typed_array.set reqs ((8 * i) + j) (Js.float v))
            [
              float r.r_seq;
              float r.r_icon;
              r.r_halo;
              float r.r_w;
              float r.r_h;
              float r.r_cw;
              float r.r_ch;
              float r.r_cls;
            ])
        l;
      let strings a =
        Js.Unsafe.inject (Js.array (Array.map (fun x -> Js.string x) a))
      in
      f
        (Js.Unsafe.obj
           [|
             ("reqs", Js.Unsafe.inject reqs);
             ("texts", strings (Array.map (fun r -> r.r_text) l));
             ("fonts", strings (Array.map (fun r -> r.r_font) l));
             ("dpr", num t.dpr);
             ("theme", str (Map_theme.to_string t.theme));
           |])
        [| Js.Unsafe.inject reqs##.buffer |]
  | _ -> ()

(* The drawer's side: packs all items of the batch onto one compact strip on
   [canvas] and performs a single [getImageData] readback + single pixel buffer
   transfer per batch. *)
let draw_batch ~canvas ~ctx ~paths ~(icons : Map_manifest.icon array)
    ~(styles : Map_labels.style array) (d : Js.Unsafe.any) =
  let reqs : Typed_array.float64Array Js.t =
    Js.Unsafe.get d (Js.string "reqs")
  in
  let texts : Js.js_string Js.t Js.js_array Js.t =
    Js.Unsafe.get d (Js.string "texts")
  and fonts : Js.js_string Js.t Js.js_array Js.t =
    Js.Unsafe.get d (Js.string "fonts")
  in
  let dpr = Js.float_of_number (Js.Unsafe.get d (Js.string "dpr")) in
  let theme =
    Option.value ~default:Map_theme.General
      (Map_theme.of_string (Js.to_string (Js.Unsafe.get d (Js.string "theme"))))
  in
  let n = reqs##.length / 8 in
  let g i j = Js.float_of_number (Typed_array.unsafe_get reqs ((8 * i) + j)) in
  let gi i j = int_of_float (g i j) in
  let get_s a i =
    Js.to_string (Js.Optdef.get (Js.array_get a i) (fun () -> Js.string ""))
  in
  let out = new%js Typed_array.float64Array (5 * n) in
  if n = 0 then
    let empty = new%js Typed_array.arrayBuffer 0 in
    ( Js.Unsafe.obj
        [|
          ("rects", Js.Unsafe.inject out);
          ("strip", Js.Unsafe.inject empty);
          ("stripW", num 0.);
        |],
      [| Js.Unsafe.inject out##.buffer; Js.Unsafe.inject empty |] )
  else begin
    let max_w = ref 0 in
    for i = 0 to n - 1 do
      let cw = gi i 5 in
      if cw > !max_w then max_w := cw
    done;
    let limit_w = max atlas_w !max_w in
    let xs = Array.make n 0 and ys = Array.make n 0 in
    let cx = ref 0 and cy = ref 0 and rh = ref 0 and strip_w = ref 0 in
    for i = 0 to n - 1 do
      let cw = gi i 5 and ch = gi i 6 in
      if !cx > 0 && !cx + cw > limit_w then begin
        cy := !cy + !rh;
        cx := 0;
        rh := 0
      end;
      xs.(i) <- !cx;
      ys.(i) <- !cy;
      cx := !cx + cw;
      if !cx > !strip_w then strip_w := !cx;
      if ch > !rh then rh := ch
    done;
    let strip_w = !strip_w and strip_h = !cy + !rh in
    if strip_w > Js.Unsafe.get canvas (Js.string "width") then
      Js.Unsafe.set canvas (Js.string "width") (num (float strip_w));
    if strip_h > Js.Unsafe.get canvas (Js.string "height") then
      Js.Unsafe.set canvas (Js.string "height") (num (float strip_h));
    for i = 0 to n - 1 do
      let seq = g i 0 and icon = gi i 1 and halo = g i 2 in
      let w = gi i 3 and h = gi i 4 and cw = gi i 5 and ch = gi i 6 in
      let cls = gi i 7 in
      let x0 = xs.(i) and y0 = ys.(i) in
      (try
         if icon >= 0 then
           draw_icon ctx
             ~path:(icon_path paths icons icon)
             icons.(icon) ~dpr ~x0 ~y0 ~w ~h ~cw ~ch
         else
           let style =
             if cls >= 0 && cls < Array.length styles then Some styles.(cls)
             else None
           in
           let tracking =
             match style with Some s -> s.tracking_px *. dpr | None -> 0.
           in
           match style with
           | Some s when is_signs s ->
               draw_signs ctx ~font:(get_s fonts i) s ~dpr (get_s texts i) ~x0
                 ~y0 ~w ~h ~cw ~ch
           | Some ({ shield = Some sh; _ } as style : Map_labels.style) ->
               draw_shield ctx ~font:(get_s fonts i) ~tracking ~theme ~style ~sh
                 ~dpr (get_s texts i) ~x0 ~y0 ~w ~h ~cw ~ch
           | _ ->
               draw_text ctx ~font:(get_s fonts i) ~halo ~tracking
                 (get_s texts i) ~x0 ~y0 ~w ~h ~cw ~ch
       with _ ->
         ignore (Js.Unsafe.meth_call ctx "save" [||] : Js.Unsafe.any);
         set ctx "globalCompositeOperation" (str "source-over");
         ignore
           (Js.Unsafe.meth_call ctx "clearRect"
              [|
                num (float x0); num (float y0); num (float cw); num (float ch);
              |]
             : Js.Unsafe.any);
         ignore (Js.Unsafe.meth_call ctx "restore" [||] : Js.Unsafe.any));
      let o = 5 * i in
      Typed_array.set out o (Js.float seq);
      Typed_array.set out (o + 1) (Js.float (float cw));
      Typed_array.set out (o + 2) (Js.float (float ch));
      Typed_array.set out (o + 3) (Js.float (float x0));
      Typed_array.set out (o + 4) (Js.float (float y0))
    done;
    let img =
      Js.Unsafe.meth_call ctx "getImageData"
        [| num 0.; num 0.; num (float strip_w); num (float strip_h) |]
    in
    let strip =
      Js.Unsafe.get (Js.Unsafe.get img (Js.string "data")) (Js.string "buffer")
    in
    ( Js.Unsafe.obj
        [|
          ("rects", Js.Unsafe.inject out);
          ("strip", strip);
          ("stripW", num (float strip_w));
        |],
      [| Js.Unsafe.inject out##.buffer; strip |] )
  end

(* Images drawn in advance (Label_worker: a result's, after it): announced first, keys
   [ecls]/[etexts] (an icon [i]: [-1 - i], ""), then drawn, keys [icls]/[itexts] with
   [rects]/[strip]/[stripW] as {!draw_batch} gives them. An image whose place was taken
   while it was coming is queued for upload; the others are kept (at most
   [pre_max_bytes]: past that, those kept are dropped, and asked if needed). *)
let pre_max_bytes = 32 lsl 20

let keys_of (d : Js.Unsafe.any) cls_f texts_f =
  let cls : Typed_array.int32Array Js.t = Js.Unsafe.get d (Js.string cls_f)
  and texts : Js.js_string Js.t Js.js_array Js.t =
    Js.Unsafe.get d (Js.string texts_f)
  in
  Array.init cls##.length (fun i ->
      ( int_of_float (Js.float_of_number (Typed_array.unsafe_get cls i)),
        Js.to_string
          (Js.Optdef.get (Js.array_get texts i) (fun () -> Js.string "")) ))

let present (d : Js.Unsafe.any) f =
  Js.Optdef.test (Js.Unsafe.get d (Js.string f) : Js.Unsafe.any Js.Optdef.t)

let offer t (d : Js.Unsafe.any) =
  let matched = ref false in
  if Js.float_of_number (Js.Unsafe.get d (Js.string "dpr")) =. t.dpr then begin
    let time = now () in
    if present d "ecls" then
      Array.iter
        (fun key ->
          if not (Pair_tbl.mem t.entries key || Pair_tbl.mem t.pre key) then
            Pair_tbl.replace t.pre key (Coming time))
        (keys_of d "ecls" "etexts");
    if present d "icls" then begin
      let keys = keys_of d "icls" "itexts" in
      let rects : Typed_array.float64Array Js.t =
        Js.Unsafe.get d (Js.string "rects")
      and strip : Typed_array.arrayBuffer Js.t =
        Js.Unsafe.get d (Js.string "strip")
      and stride =
        int_of_float (Js.float_of_number (Js.Unsafe.get d (Js.string "stripW")))
      in
      let held = { held = 0; size = strip##.byteLength } in
      Array.iteri
        (fun i key ->
          let g j =
            int_of_float
              (Js.float_of_number (Typed_array.unsafe_get rects ((5 * i) + j)))
          in
          let bw = g 1 and bh = g 2 and bx = g 3 and by = g 4 in
          let slice = { buf = strip; stride; bx; by; bw; bh; strip = held } in
          match Pair_tbl.find_opt t.promised key with
          | Some (seq, _) -> (
              Pair_tbl.remove t.promised key;
              match Int_tbl.find_opt t.sent seq with
              | Some sl when fits_pre sl bw bh ->
                  matched := true;
                  t.predrawn <- t.predrawn + 1;
                  Queue.add (seq, slice) t.arrived
              | Some sl ->
                  matched := true;
                  request t (seq, sl)
              | None -> ())
          | None ->
              (match Pair_tbl.find_opt t.pre key with
              | Some (Drawn prev) -> drop_pre t key prev
              | _ -> ());
              if Pair_tbl.mem t.entries key then Pair_tbl.remove t.pre key
              else hold_pre t key slice)
        keys;
      if t.pre_bytes > pre_max_bytes || Pair_tbl.length t.pre > 4096 then begin
        let cutoff = time -. coming_max_ms in
        let full = t.pre_bytes > pre_max_bytes in
        Pair_tbl.filter_map_inplace
          (fun _ p ->
            match p with
            | Drawn _ -> if full then None else Some p
            | Coming at -> if at >=. cutoff then Some p else None)
          t.pre;
        if full then t.pre_bytes <- 0
      end
    end
  end;
  !matched

let receive t (d : Js.Unsafe.any) =
  let rects : Typed_array.float64Array Js.t =
    Js.Unsafe.get d (Js.string "rects")
  and strip : Typed_array.arrayBuffer Js.t = Js.Unsafe.get d (Js.string "strip")
  and stride =
    int_of_float (Js.float_of_number (Js.Unsafe.get d (Js.string "stripW")))
  in
  let held = { held = 0; size = strip##.byteLength } in
  for i = 0 to (rects##.length / 5) - 1 do
    let g j =
      int_of_float
        (Js.float_of_number (Typed_array.unsafe_get rects ((5 * i) + j)))
    in
    Queue.add
      ( g 0,
        {
          buf = strip;
          stride;
          bx = g 3;
          by = g 4;
          bw = g 1;
          bh = g 2;
          strip = held;
        } )
      t.arrived
  done

(* The images arrived, uploaded up to [max_bytes] (the rest at the next call); those
   still wanted (not evicted since, nor the atlas reset). The number uploaded. *)
let upload_arrived t ~max_bytes =
  let gl = t.gl in
  let bytes = ref 0 and n = ref 0 and cur_row_len = ref 0 in
  let t0 = now () in
  let row_length v =
    if v <> !cur_row_len then begin
      cur_row_len := v;
      ignore
        (Js.Unsafe.meth_call gl "pixelStorei"
           [| Js.Unsafe.get gl (Js.string "UNPACK_ROW_LENGTH"); num (float v) |]
          : Js.Unsafe.any)
    end
  in
  let sub x y w h (px : Typed_array.uint8Array Js.t) =
    ignore
      (Js.Unsafe.meth_call gl "texSubImage2D"
         [|
           Js.Unsafe.inject gl##._TEXTURE_2D_;
           num 0.;
           num (float x);
           num (float y);
           num (float w);
           num (float h);
           Js.Unsafe.inject gl##._RGBA;
           Js.Unsafe.inject gl##._UNSIGNED_BYTE_;
           Js.Unsafe.inject px;
         |]
        : Js.Unsafe.any)
  in
  while (not (Queue.is_empty t.arrived)) && !bytes < max_bytes do
    let seq, slice = Queue.pop t.arrived in
    match Int_tbl.find_opt t.sent seq with
    | None -> ()
    | Some sl -> (
        Int_tbl.remove t.sent seq;
        match Pair_tbl.find_opt t.waiting sl.key with
        | Some s when s = seq ->
            Pair_tbl.remove t.waiting sl.key;
            let w = min slice.bw sl.cw and h = min slice.bh sl.ch in
            if w > 0 && h > 0 then begin
              if !n = 0 then begin
                gl##activeTexture gl##._TEXTURE0;
                gl##bindTexture gl##._TEXTURE_2D_ t.texture
              end;
              (* Clear an evicted shelf's GPU rows once instead of issuing a
                 second clear per pre-drawn label. *)
              if sl.shelf.gpu_dirty then begin
                sl.shelf.gpu_dirty <- false;
                let sh = min sl.shelf.sh (t.ah - sl.shelf.sy) in
                let need = 4 * t.aw * sh in
                if t.zeros##.length < need then
                  t.zeros <- new%js Typed_array.uint8Array need;
                row_length 0;
                sub 0 sl.shelf.sy t.aw sh t.zeros;
                bytes := !bytes + need
              end;
              let byte_off = 4 * ((slice.by * slice.stride) + slice.bx) in
              let byte_len = 4 * (((h - 1) * slice.stride) + w) in
              let px =
                new%js Typed_array.uint8Array_inBuffer
                  slice.buf byte_off byte_len
              in
              row_length (if slice.stride <> w then slice.stride else 0);
              sub sl.px sl.py w h px;
              bytes := !bytes + (4 * w * h);
              t.uploads <- t.uploads + 1;
              t.upload_bytes <- t.upload_bytes + (4 * w * h)
            end;
            t.remote_drawn <- t.remote_drawn + 1;
            incr n
        | _ -> ())
  done;
  row_length 0;
  let dt = now () -. t0 in
  t.raster_ms <- t.raster_ms +. dt;
  t.upload_ms <- t.upload_ms +. dt;
  !n

let find_icon t i =
  let k = icon_key i in
  match Pair_tbl.find_opt t.entries k with
  | Some (e, s) ->
      s.stamp <- t.pass;
      if Pair_tbl.mem t.waiting k then None else Some e
  | None -> None

let is_waiting_icon t i = Pair_tbl.mem t.waiting (icon_key i)

let get_icon t i =
  match find_icon t i with
  | Some e -> Some e
  | None when is_waiting_icon t i -> None
  | None -> (
      let w, h = icon_pixel_size t i in
      match alloc t w h with
      | None -> None
      | Some (s, x, y) when Option.is_some t.drawer ->
          let k = icon_key i in
          Pair_tbl.replace t.entries k ({ x; y; w; h }, s);
          s.keys <- k :: s.keys;
          s.stamp <- t.pass;
          obtain t k s ~x ~y ~w ~h;
          None
      | Some (s, x, y) ->
          let t0 = now () in
          rasterise_icon t i ~x0:x ~y0:y ~sh:s.sh (w, h);
          s.dx0 <- min s.dx0 x;
          s.dx1 <- max s.dx1 (min t.aw (x + w + 1));
          let e = { x; y; w; h } in
          let k = icon_key i in
          Pair_tbl.replace t.entries k (e, s);
          s.keys <- k :: s.keys;
          s.stamp <- t.pass;
          t.rasterised <- t.rasterised + 1;
          t.raster_ms <- t.raster_ms +. (now () -. t0);
          Some e)

let fits t ~cls text =
  let w, h = text_px t ~cls text in
  w <= t.aw && h <= t.ah / 4

let find t ~cls text =
  match Pair_tbl.find_opt t.entries (cls, text) with
  | Some (e, s) ->
      s.stamp <- t.pass;
      if Pair_tbl.mem t.waiting (cls, text) then None else Some e
  | None -> None

let get t ~cls text =
  match find t ~cls text with
  | Some e -> Some e
  | None when is_waiting t ~cls text -> None
  | None -> (
      let w, h = text_px t ~cls text in
      match alloc t w h with
      | None -> None
      | Some (s, x, y) when Option.is_some t.drawer ->
          let k = (cls, text) in
          Pair_tbl.replace t.entries k ({ x; y; w; h }, s);
          s.keys <- k :: s.keys;
          s.stamp <- t.pass;
          obtain t k s ~x ~y ~w ~h;
          None
      | Some (s, x, y) ->
          let t0 = now () in
          rasterise t ~cls text ~x0:x ~y0:y ~sh:s.sh (w, h);
          s.dx0 <- min s.dx0 x;
          s.dx1 <- max s.dx1 (min t.aw (x + w + 1));
          let e = { x; y; w; h } in
          Pair_tbl.replace t.entries (cls, text) (e, s);
          s.keys <- (cls, text) :: s.keys;
          s.stamp <- t.pass;
          t.rasterised <- t.rasterised + 1;
          t.raster_ms <- t.raster_ms +. (now () -. t0);
          Some e)

(* Per shelf, the columns drawn since the last flush: the uploads are as large as the
   new images (their shelves' height), not whole rows of the atlas. Reading the canvas
   is also when it draws the texts asked since the last read: a caller bounding its
   time flushes every few texts (see [Label_layer]). *)
let flush t =
  let gl = t.gl in
  let bound = ref false in
  List.iter
    (fun s ->
      if s.dx1 > s.dx0 then begin
        let t0 = now () in
        let x0 = s.dx0 and w = s.dx1 - s.dx0 and h = min s.sh (t.ah - s.sy) in
        let img =
          Js.Unsafe.meth_call t.ctx "getImageData"
            [| num (float x0); num (float s.sy); num (float w); num (float h) |]
        in
        let data = Js.Unsafe.get img (Js.string "data") in
        t.readback_ms <- t.readback_ms +. (now () -. t0);
        if not !bound then begin
          gl##activeTexture gl##._TEXTURE0;
          gl##bindTexture gl##._TEXTURE_2D_ t.texture;
          bound := true
        end;
        ignore
          (Js.Unsafe.meth_call gl "texSubImage2D"
             [|
               Js.Unsafe.inject gl##._TEXTURE_2D_;
               num 0.;
               num (float x0);
               num (float s.sy);
               num (float w);
               num (float h);
               Js.Unsafe.inject gl##._RGBA;
               Js.Unsafe.inject gl##._UNSIGNED_BYTE_;
               data;
             |]
            : Js.Unsafe.any);
        s.dx0 <- max_int;
        s.dx1 <- 0;
        t.uploads <- t.uploads + 1;
        t.upload_bytes <- t.upload_bytes + (4 * w * h);
        t.raster_ms <- t.raster_ms +. (now () -. t0);
        t.upload_ms <- t.upload_ms +. (now () -. t0)
      end)
    t.shelves

let texture t = t.texture
let width t = t.aw
let height t = t.ah

let stats t =
  {
    entries = Pair_tbl.length t.entries;
    rasterised = t.rasterised;
    raster_ms = t.raster_ms;
    upload_ms = t.upload_ms;
    readback_ms = t.readback_ms;
    reset_ms = t.reset_ms;
    measured = t.measured;
    measure_ms = t.measure_ms;
    resets = t.resets;
    compactions = t.compactions;
    evictions = t.evictions;
    uploads = t.uploads;
    upload_bytes = t.upload_bytes;
    bytes = 4 * t.aw * t.ah;
    used = float t.bottom /. float t.ah;
    predrawn = t.predrawn;
  }

let generation t = t.generation
