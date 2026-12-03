open Js_of_ocaml
open Map_format

type entry = { x : int; y : int; w : int; h : int }
type shelf = { sy : int; sh : int; mutable sx : int }

type stats = {
  entries : int;
  rasterised : int;
  raster_ms : float;
  measured : int;
  measure_ms : float;
  resets : int;
  uploads : int;
  upload_bytes : int;
  bytes : int;
  used : float;
}

type t = {
  gl : Gl.ctx;
  styles : Map_labels.style array;
  canvas : Dom_html.canvasElement Js.t;
  ctx : Js.Unsafe.any;
  mutable texture : WebGL.texture Js.t;
  aw : int;
  rows : int option;
  mutable ah : int;
  mutable dpr : float;
  entries : (int * string, entry) Hashtbl.t;
  widths : (int * string, float) Hashtbl.t;  (** Text width, device pixels. *)
  mutable shelves : shelf list;
  mutable bottom : int;
  mutable font : string;  (** Of the canvas context, to set it only when it changes. *)
  mutable dirty_y0 : int;
  mutable dirty_y1 : int;  (** Rows drawn and not uploaded yet. *)
  mutable rasterised : int;
  mutable raster_ms : float;
  mutable measured : int;
  mutable measure_ms : float;
  mutable resets : int;
  mutable uploads : int;
  mutable upload_bytes : int;
}

let now () = Js.to_float (Performance.performance##now)
let atlas_w = 2048
let fonts = {|"Noto Sans", "DejaVu Sans", Roboto, "Helvetica Neue", Arial, sans-serif|}

let font t cls =
  let s = t.styles.(cls) in
  Printf.sprintf "%s%s%.2fpx %s" (if s.italic then "italic " else "") (if s.bold then "bold " else "") (s.size_px *. t.dpr)
    fonts

let set (o : Js.Unsafe.any) name v = Js.Unsafe.set o (Js.string name) v
let str s = Js.Unsafe.inject (Js.string s)
let num f = Js.Unsafe.inject (Js.number_of_float f)

let make_texture (gl : Gl.ctx) w h =
  let tex = gl##createTexture in
  gl##bindTexture gl##._TEXTURE_2D_ tex;
  gl##texStorage2D gl##._TEXTURE_2D_ 1 gl##._RGBA8_ w h;
  List.iter
    (fun (p, v) -> gl##texParameteri gl##._TEXTURE_2D_ p v)
    [ (gl##._TEXTURE_MIN_FILTER_, gl##._LINEAR); (gl##._TEXTURE_MAG_FILTER_, gl##._LINEAR) ];
  List.iter
    (fun p -> gl##texParameteri gl##._TEXTURE_2D_ p gl##._CLAMP_TO_EDGE_)
    [ gl##._TEXTURE_WRAP_S_; gl##._TEXTURE_WRAP_T_ ];
  tex

let atlas_height ?rows dpr = match rows with Some r -> r | None -> if dpr > 1.5 then 2048 else 1024

(* The canvas is a copy of the atlas, in CPU memory ([willReadFrequently]): texts are
   drawn in place, and the rows drawn since the last {!flush} uploaded at once (one
   [getImageData] and one [texSubImage2D], not one per text). *)
let create ?rows gl styles =
  let h0 = atlas_height ?rows 1. in
  let canvas = Dom_html.createCanvas Dom_html.document in
  canvas##.width := atlas_w;
  canvas##.height := h0;
  let opts =
    Js.Unsafe.obj [| ("alpha", Js.Unsafe.inject Js._false); ("willReadFrequently", Js.Unsafe.inject Js._true) |]
  in
  let ctx = Js.Unsafe.meth_call canvas "getContext" [| str "2d"; Js.Unsafe.inject opts |] in
  {
    gl;
    styles;
    canvas;
    ctx;
    texture = make_texture gl atlas_w h0;
    aw = atlas_w;
    ah = h0;
    rows;
    font = "";
    dirty_y0 = max_int;
    dirty_y1 = 0;
    dpr = 1.;
    entries = Hashtbl.create 1024;
    widths = Hashtbl.create 4096;
    shelves = [];
    bottom = 0;
    rasterised = 0;
    raster_ms = 0.;
    measured = 0;
    measure_ms = 0.;
    resets = 0;
    uploads = 0;
    upload_bytes = 0;
  }

let reset t =
  Hashtbl.reset t.entries;
  t.dirty_y0 <- max_int;
  t.dirty_y1 <- 0;
  t.shelves <- [];
  t.bottom <- 0;
  t.resets <- t.resets + 1

let set_dpr t dpr =
  if dpr = t.dpr then false
  else begin
    t.dpr <- dpr;
    Hashtbl.reset t.widths;
    reset t;
    let h = atlas_height ?rows:t.rows dpr in
    if h <> t.ah then begin
      t.gl##deleteTexture t.texture;
      t.texture <- make_texture t.gl t.aw h;
      t.canvas##.height := h;
      t.font <- "";
      t.ah <- h
    end;
    true
  end

(* The image of a label, device pixels: the text, the halo on both sides and a pixel of
   margin; height 1.5 times the font size (accents, descenders, CJK) plus the halo. *)
let pixel_size t ~cls text_w =
  let s = t.styles.(cls) in
  let halo = s.halo_px *. t.dpr in
  let w = int_of_float (Float.ceil (text_w +. (2. *. halo) +. 2.)) in
  let h = int_of_float (Float.ceil ((s.size_px *. t.dpr *. 1.5) +. (2. *. halo) +. 2.)) in
  (w, h)

let set_font t cls =
  let f = font t cls in
  if f <> t.font then begin
    set t.ctx "font" (str f);
    t.font <- f
  end

let text_width t ~cls text =
  match Hashtbl.find_opt t.widths (cls, text) with
  | Some w -> w
  | None ->
      let t0 = now () in
      set_font t cls;
      let m = Js.Unsafe.meth_call t.ctx "measureText" [| str text |] in
      let w = Js.float_of_number (Js.Unsafe.get m (Js.string "width")) in
      Hashtbl.replace t.widths (cls, text) w;
      t.measured <- t.measured + 1;
      t.measure_ms <- t.measure_ms +. (now () -. t0);
      w

let size t ~cls text =
  let w, h = pixel_size t ~cls (text_width t ~cls text) in
  (float w /. t.dpr, float h /. t.dpr)

(* A place for [w] by [h] in the shelves: a shelf of a height between [h] and 1.25 [h]
   with room, else a new shelf of [h] rounded up to 4 pixels. *)
let alloc t w h =
  if w > t.aw || h > t.ah then None
  else
    match List.find_opt (fun s -> s.sh >= h && s.sh * 4 <= h * 5 && s.sx + w <= t.aw) t.shelves with
    | Some s ->
        let x = s.sx in
        s.sx <- s.sx + w + 1;
        Some (x, s.sy)
    | None ->
        let sh = (h + 3) / 4 * 4 in
        if t.bottom + sh > t.ah then None
        else begin
          let s = { sy = t.bottom; sh; sx = w + 1 } in
          t.bottom <- t.bottom + sh + 1;
          t.shelves <- s :: t.shelves;
          Some (0, s.sy)
        end

(* Into the canvas at [(x0, y0)], clipped to the entry's rectangle. *)
let rasterise t ~cls text ~x0 ~y0 (w, h) =
  let s = t.styles.(cls) in
  let c = t.ctx in
  let call name args = ignore (Js.Unsafe.meth_call c name args : Js.Unsafe.any) in
  let halo = s.halo_px *. t.dpr in
  let rect = [| num (float x0); num (float y0); num (float w); num (float h) |] in
  call "save" [||];
  call "beginPath" [||];
  call "rect" rect;
  call "clip" [||];
  set c "globalCompositeOperation" (str "source-over");
  set c "fillStyle" (str "#000");
  call "fillRect" rect;
  t.font <- "";
  set_font t cls;
  set c "textBaseline" (str "middle");
  set c "textAlign" (str "left");
  set c "direction" (str "inherit");
  set c "lineJoin" (str "round");
  let x = num (float x0 +. halo +. 1.) and y = num (float y0 +. (float h /. 2.)) in
  if halo > 0. then begin
    set c "lineWidth" (num (2. *. halo));
    set c "strokeStyle" (str "#0f0");
    set c "fillStyle" (str "#0f0");
    call "strokeText" [| str text; x; y |];
    call "fillText" [| str text; x; y |]
  end;
  set c "globalCompositeOperation" (str "lighter");
  set c "fillStyle" (str "#f00");
  call "fillText" [| str text; x; y |];
  call "restore" [||];
  (* restore () resets the font. *)
  t.font <- ""

let fits t ~cls text =
  let w, h = pixel_size t ~cls (text_width t ~cls text) in
  w <= t.aw && h <= t.ah / 4

let find t ~cls text = Hashtbl.find_opt t.entries (cls, text)

let get t ~cls text =
  match Hashtbl.find_opt t.entries (cls, text) with
  | Some e -> Some e
  | None -> (
      let w, h = pixel_size t ~cls (text_width t ~cls text) in
      match alloc t w h with
      | None -> None
      | Some (x, y) ->
          let t0 = now () in
          rasterise t ~cls text ~x0:x ~y0:y (w, h);
          t.dirty_y0 <- min t.dirty_y0 y;
          t.dirty_y1 <- max t.dirty_y1 (y + h);
          let e = { x; y; w; h } in
          Hashtbl.replace t.entries (cls, text) e;
          t.rasterised <- t.rasterised + 1;
          t.raster_ms <- t.raster_ms +. (now () -. t0);
          Some e)

let flush t =
  if t.dirty_y1 > t.dirty_y0 then begin
    let t0 = now () in
    let y0 = t.dirty_y0 and h = t.dirty_y1 - t.dirty_y0 in
    let img = Js.Unsafe.meth_call t.ctx "getImageData" [| num 0.; num (float y0); num (float t.aw); num (float h) |] in
    let data = Js.Unsafe.get img (Js.string "data") in
    let gl = t.gl in
    gl##bindTexture gl##._TEXTURE_2D_ t.texture;
    ignore
      (Js.Unsafe.meth_call gl "texSubImage2D"
         [|
           Js.Unsafe.inject gl##._TEXTURE_2D_; num 0.; num 0.; num (float y0); num (float t.aw); num (float h);
           Js.Unsafe.inject gl##._RGBA; Js.Unsafe.inject gl##._UNSIGNED_BYTE_; data;
         |]
        : Js.Unsafe.any);
    t.dirty_y0 <- max_int;
    t.dirty_y1 <- 0;
    t.uploads <- t.uploads + 1;
    t.upload_bytes <- t.upload_bytes + (4 * t.aw * h);
    t.raster_ms <- t.raster_ms +. (now () -. t0)
  end

let texture t = t.texture
let width t = t.aw
let height t = t.ah

let stats t =
  {
    entries = Hashtbl.length t.entries;
    rasterised = t.rasterised;
    raster_ms = t.raster_ms;
    measured = t.measured;
    measure_ms = t.measure_ms;
    resets = t.resets;
    uploads = t.uploads;
    upload_bytes = t.upload_bytes;
    bytes = 4 * t.aw * t.ah;
    used = float t.bottom /. float t.ah;
  }
