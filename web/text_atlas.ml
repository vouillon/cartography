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
}

type stats = {
  entries : int;
  rasterised : int;
  raster_ms : float;
  measured : int;
  measure_ms : float;
  resets : int;
  evictions : int;
  uploads : int;
  upload_bytes : int;
  bytes : int;
  used : float;
}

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
  aw : int;
  rows : int option;
  mutable ah : int;
  mutable dpr : float;
  entries : (entry * shelf) Pair_tbl.t;
  widths : float Pair_tbl.t;  (** Text width, device pixels. *)
  mutable shelves : shelf list;
  mutable bottom : int;
  mutable font : string;
      (** Of the canvas context, to set it only when it changes. *)
  mutable rasterised : int;
  mutable raster_ms : float;
  mutable measured : int;
  mutable measure_ms : float;
  mutable resets : int;
  mutable evictions : int;
  mutable pass : int;
  mutable uploads : int;
  mutable upload_bytes : int;
}

let now () = Js.to_float Performance.performance##now
let atlas_w = 2048

let fonts =
  {|"Noto Sans", "DejaVu Sans", Roboto, "Helvetica Neue", Arial, sans-serif|}

let font t cls =
  let s = t.styles.(cls) in
  Printf.sprintf "%s%s%.2fpx %s"
    (if s.italic then "italic " else "")
    (if s.bold then "bold " else "")
    (s.size_px *. t.dpr) fonts

let set (o : Js.Unsafe.any) name v = Js.Unsafe.set o (Js.string name) v
let str s = Js.Unsafe.inject (Js.string s)
let num f = Js.Unsafe.inject (Js.number_of_float f)

let make_texture (gl : Gl.ctx) w h =
  let tex = gl##createTexture in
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
let create ?rows ?(icons = [||]) gl styles =
  let h0 = atlas_height ?rows 1. in
  let canvas = Dom_html.createCanvas Dom_html.document in
  canvas##.width := atlas_w;
  canvas##.height := h0;
  let opts =
    Js.Unsafe.obj
      [|
        ("alpha", Js.Unsafe.inject Js._false);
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
    aw = atlas_w;
    ah = h0;
    rows;
    font = "";
    dpr = 1.;
    entries = Pair_tbl.create 1024;
    widths = Pair_tbl.create 4096;
    shelves = [];
    bottom = 0;
    rasterised = 0;
    raster_ms = 0.;
    measured = 0;
    measure_ms = 0.;
    resets = 0;
    evictions = 0;
    pass = 0;
    uploads = 0;
    upload_bytes = 0;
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

let reset t =
  Pair_tbl.reset t.entries;
  t.shelves <- [];
  t.bottom <- 0;
  clear_canvas t;
  t.gl##deleteTexture t.texture;
  t.texture <- make_texture t.gl t.aw t.ah;
  t.resets <- t.resets + 1

let set_dpr t dpr =
  if dpr =. t.dpr then false
  else begin
    t.dpr <- dpr;
    Pair_tbl.reset t.widths;
    let h = atlas_height ?rows:t.rows dpr in
    if h <> t.ah then begin
      t.canvas##.height := h;
      t.font <- "";
      t.ah <- h
    end;
    reset t;
    true
  end

(* The image of a label, device pixels: the text, the halo on both sides and a pixel of
   margin; height 1.5 times the font size (accents, descenders, CJK) plus the halo. *)
let pixel_size t ~cls text_w =
  let s = t.styles.(cls) in
  let halo = s.halo_px *. t.dpr in
  let w = int_of_float (Float.ceil (text_w +. (2. *. halo) +. 2.)) in
  let h =
    int_of_float
      (Float.ceil ((s.size_px *. t.dpr *. 1.5) +. (2. *. halo) +. 2.))
  in
  (w, h)

let set_font t cls =
  let f = font t cls in
  if not (String.equal f t.font) then begin
    set t.ctx "font" (str f);
    t.font <- f
  end

let text_width t ~cls text =
  match Pair_tbl.find_opt t.widths (cls, text) with
  | Some w -> w
  | None ->
      let t0 = now () in
      set_font t cls;
      let m = Js.Unsafe.meth_call t.ctx "measureText" [| str text |] in
      let w = Js.float_of_number (Js.Unsafe.get m (Js.string "width")) in
      Pair_tbl.replace t.widths (cls, text) w;
      t.measured <- t.measured + 1;
      t.measure_ms <- t.measure_ms +. (now () -. t0);
      w

let set_width t ~cls text w =
  if not (Pair_tbl.mem t.widths (cls, text)) then
    Pair_tbl.replace t.widths (cls, text) w

let size t ~cls text =
  let w, h = pixel_size t ~cls (text_width t ~cls text) in
  (float w /. t.dpr, float h /. t.dpr)

let min_size t ~cls text =
  match Pair_tbl.find_opt t.widths (cls, text) with
  | Some tw ->
      let w, h = pixel_size t ~cls tw in
      (float w /. t.dpr, float h /. t.dpr)
  | None ->
      let s = t.styles.(cls) in
      let n = ref 0 in
      for i = 0 to String.length text - 1 do
        let c = Char.code (String.unsafe_get text i) in
        if (c >= 48 && c <= 57) || (c >= 65 && c <= 90) || (c >= 97 && c <= 122)
        then incr n
      done;
      (* Conservative lower bound: every ASCII alphanumeric glyph in sans-serif is well
         above 0.18 em even in narrow fonts (Arial 'i'/'l' is 0.222 em). *)
      let min_tw = float !n *. s.size_px *. t.dpr *. 0.18 in
      let w, h = pixel_size t ~cls min_tw in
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
              List.iter (Pair_tbl.remove t.entries) s.keys;
              s.keys <- [];
              s.sx <- 0;
              t.evictions <- t.evictions + 1;
              put s)

(* Into the canvas at [(x0, y0)], clipped to the entry's rectangle. Also clears the 1 px
   right gutter and any shelf height below [h] so bilinear sampling on evicted shelves
   never bleeds stale pixels. *)
let rasterise t ~cls text ~x0 ~y0 ~sh (w, h) =
  let s = t.styles.(cls) in
  let c = t.ctx in
  let call name args =
    ignore (Js.Unsafe.meth_call c name args : Js.Unsafe.any)
  in
  let halo = s.halo_px *. t.dpr in
  let clear_w = min (w + 1) (t.aw - x0) and clear_h = min sh (t.ah - y0) in
  let rect =
    [| num (float x0); num (float y0); num (float w); num (float h) |]
  in
  call "save" [||];
  set c "globalCompositeOperation" (str "source-over");
  set c "fillStyle" (str "#000");
  call "fillRect"
    [|
      num (float x0); num (float y0); num (float clear_w); num (float clear_h);
    |];
  call "beginPath" [||];
  call "rect" rect;
  call "clip" [||];
  t.font <- "";
  set_font t cls;
  set c "textBaseline" (str "middle");
  set c "textAlign" (str "left");
  set c "direction" (str "inherit");
  set c "lineJoin" (str "round");
  let x = num (float x0 +. halo +. 1.)
  and y = num (float y0 +. (float h /. 2.)) in
  if halo >. 0. then begin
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

(* Icons (points of interest, December 12, 2026): one image per icon, whatever the class
   (the shader colours it as the class's text: coverage in red, halo in green), under the
   key [(-1 - icon, "")]. Their size: [icon_px] (CSS pixels, the view box's larger side
   scaled to it) and the halo on both sides and a pixel of margin, as texts. *)
let icon_key i = (-1 - i, "")

let icon_pixel_size t i =
  let ic = t.icons.(i) in
  let s =
    int_of_float
      (Float.ceil
         ((ic.icon_px *. t.dpr) +. (2. *. ic.icon_halo_px *. t.dpr) +. 2.))
  in
  (s, s)

let rasterise_icon t i ~x0 ~y0 ~sh (w, h) =
  let ic = t.icons.(i) in
  let c = t.ctx in
  let call name args =
    ignore (Js.Unsafe.meth_call c name args : Js.Unsafe.any)
  in
  let path =
    match t.paths.(i) with
    | Some p -> p
    | None ->
        let p =
          Js.Unsafe.new_obj Js.Unsafe.global##._Path2D [| str ic.path |]
        in
        t.paths.(i) <- Some p;
        p
  in
  let v = ic.view in
  let vw = v.max_x -. v.min_x and vh = v.max_y -. v.min_y in
  let scale = ic.icon_px *. t.dpr /. Float.max vw vh in
  let halo = ic.icon_halo_px *. t.dpr in
  let clear_w = min (w + 1) (t.aw - x0) and clear_h = min sh (t.ah - y0) in
  call "save" [||];
  set c "globalCompositeOperation" (str "source-over");
  set c "fillStyle" (str "#000");
  call "fillRect"
    [|
      num (float x0); num (float y0); num (float clear_w); num (float clear_h);
    |];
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
  call "restore" [||];
  t.font <- ""

let find_icon t i =
  match Pair_tbl.find_opt t.entries (icon_key i) with
  | Some (e, s) ->
      s.stamp <- t.pass;
      Some e
  | None -> None

let get_icon t i =
  match find_icon t i with
  | Some e -> Some e
  | None -> (
      let w, h = icon_pixel_size t i in
      match alloc t w h with
      | None -> None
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
  let w, h = pixel_size t ~cls (text_width t ~cls text) in
  w <= t.aw && h <= t.ah / 4

let find t ~cls text =
  match Pair_tbl.find_opt t.entries (cls, text) with
  | Some (e, s) ->
      s.stamp <- t.pass;
      Some e
  | None -> None

let get t ~cls text =
  match find t ~cls text with
  | Some e -> Some e
  | None -> (
      let w, h = pixel_size t ~cls (text_width t ~cls text) in
      match alloc t w h with
      | None -> None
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
        if not !bound then begin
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
        t.raster_ms <- t.raster_ms +. (now () -. t0)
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
    measured = t.measured;
    measure_ms = t.measure_ms;
    resets = t.resets;
    evictions = t.evictions;
    uploads = t.uploads;
    upload_bytes = t.upload_bytes;
    bytes = 4 * t.aw * t.ah;
    used = float t.bottom /. float t.ah;
  }
