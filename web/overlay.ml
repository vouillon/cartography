open Js_of_ocaml
open Map_format

type style = Stroke | Shadow of float | Chevrons of float | Ramp

type layer = {
  mutable texture : WebGL.texture Js.t;
  width : int;
  mutable capacity : int;
  mutable distances : WebGL.texture Js.t option;
  mutable ramp : WebGL.texture Js.t option;
  mutable batches : batch list;
  mutable select : (view -> batch list) option;
  mutable lod : Polyline_lod.t option;  (** Of a route. *)
  mutable alignment : Route_alignment.t option;
  mutable on_align : unit -> unit;
}

and view = {
  min_x : float;
  min_y : float;
  max_x : float;
  max_y : float;
  px_per_unit : float;
}

and batch = {
  first : int;
  count : int;
  colour : Map_format.Map_pack.colour;
  width_px : float;
  style : style;
}

type t = {
  gl : Gl.ctx;
  smoother : Tri_wasm.t option;
  mutable layers : layer list;
}

let create ?smoother gl = { gl; smoother; layers = [] }

let layer t ~capacity =
  let gl = t.gl in
  let capacity = max 1 capacity in
  let width = Line_program.max_width gl in
  gl##activeTexture gl##._TEXTURE0;
  let l =
    {
      texture = Line_program.storage gl ~width ~capacity;
      width;
      capacity;
      distances = None;
      ramp = None;
      batches = [];
      select = None;
      lod = None;
      alignment = None;
      on_align = ignore;
    }
  in
  Gl.check gl "creating an overlay";
  t.layers <- t.layers @ [ l ];
  l

(* A layer's texture grows when more points come (doubling): sized for the largest
   possible route from the start, France's (126 million shape points) asked for a texture
   larger than WebGL allows, and no route was drawn. *)
let set_points t l view ~points =
  if points > 0 then begin
    let gl = t.gl in
    gl##activeTexture gl##._TEXTURE0;
    if points > l.capacity then begin
      let capacity = max points (2 * l.capacity) in
      Option.iter (fun tex -> gl##deleteTexture tex) l.distances;
      l.distances <- None;
      gl##deleteTexture l.texture;
      l.texture <- Line_program.storage gl ~width:l.width ~capacity;
      l.capacity <- capacity
    end;
    gl##bindTexture gl##._TEXTURE_2D_ l.texture;
    Line_program.upload gl ~width:l.width view points
  end

(* [xy] may be a larger buffer than the [n] points in use. *)
let upload_route t l xy distances ~points:n =
  set_points t l xy ~points:n;
  (match l.distances with
  | Some tex -> t.gl##bindTexture t.gl##._TEXTURE_2D_ tex
  | None ->
      l.distances <-
        Some (Line_program.storage t.gl ~width:l.width ~capacity:l.capacity));
  Line_program.upload t.gl ~width:l.width distances n

(* Far enough from a line not to be seen on it, in CSS pixels. *)
let max_error = 0.3

(* What a line shows around its points: half its width, a shadow, a chevron. *)
let line_margin = 12.

let line_batches lod ~first v styles =
  let m = line_margin /. v.px_per_unit in
  let runs =
    Polyline_lod.runs lod ~min_x:(v.min_x -. m) ~min_y:(v.min_y -. m)
      ~max_x:(v.max_x +. m) ~max_y:(v.max_y +. m)
      ~tolerance:(max_error /. v.px_per_unit)
  in
  List.concat_map
    (fun (colour, width_px, style) ->
      List.map
        (fun (i, count) ->
          { first = first + i; count; colour; width_px; style })
        runs)
    styles

(* The simplified versions of a route are those of the line before it is aligned with the
   roads of the map: chunks bring these at the last tier only, from zoom 14 on, and the
   line moves by 2 metres at most, the curves being within 1.1 metres of the same points.
   With this least tolerance they are drawn below zoom 13.5 (0.3 pixels are 4 metres),
   where that is a sixth of a pixel; above, the whole line is. *)
let route_finest = 4.

let show_route t l lod =
  let points = Polyline_lod.size lod in
  let xy = new%js Typed_array.float32Array (2 * points)
  and distances = new%js Typed_array.float32Array (2 * points) in
  let ba a = Bigarray.array1_of_genarray (Typed_array.to_genarray a) in
  Polyline_lod.write lod ~xy:(ba xy) ~distances:(ba distances) ~first:0;
  upload_route t l xy distances ~points;
  l.lod <- Some lod

let clear_route l =
  l.lod <- None;
  l.alignment <- None;
  l.select <- None

let set_route t l view ~points ~smooth ~on_align styles =
  l.on_align <- on_align;
  l.alignment <- None;
  let ba a = Bigarray.array1_of_genarray (Typed_array.to_genarray a) in
  let smoothed =
    if smooth then
      Option.bind t.smoother (fun w -> Tri_wasm.smooth_line w view ~points)
    else None
  in
  let xy, arcs, points =
    match smoothed with
    | None -> (view, None, points)
    | Some (xy, arcs) ->
        l.alignment <- Route_alignment.create (ba view) ~points (ba xy);
        (xy, Some arcs, xy##.length / 2)
  in
  (* Copies: these may be in the decoder's memory, or used again for the next route. *)
  let copy (a : Typed_array.float32Array Js.t) =
    ba
      (new%js Typed_array.float32Array_fromTypedArray
         (a##subarray 0 (2 * points)))
  in
  show_route t l
    (Polyline_lod.create ~finest:route_finest ?arcs:(Option.map copy arcs)
       (copy xy) ~points);
  l.select <-
    Some
      (fun v ->
        match l.lod with
        | None -> []
        | Some lod -> line_batches lod ~first:0 v styles)

let set_ramp t l colours =
  let gl = t.gl in
  Option.iter (fun tex -> gl##deleteTexture tex) l.ramp;
  l.ramp <- None;
  Option.iter
    (fun (a : Typed_array.uint8Array Js.t) ->
      let tex = gl##createTexture in
      gl##activeTexture gl##._TEXTURE4;
      gl##bindTexture gl##._TEXTURE_2D_ tex;
      let i = Js.Unsafe.inject in
      ignore
        (Js.Unsafe.meth_call gl "texImage2D"
           [|
             i gl##._TEXTURE_2D_;
             i 0;
             i gl##._RGBA;
             i (a##.length / 4);
             i 1;
             i 0;
             i gl##._RGBA;
             i gl##._UNSIGNED_BYTE_;
             i a;
           |]);
      let p k v = gl##texParameteri gl##._TEXTURE_2D_ k v in
      p gl##._TEXTURE_MIN_FILTER_ gl##._LINEAR;
      p gl##._TEXTURE_MAG_FILTER_ gl##._LINEAR;
      p gl##._TEXTURE_WRAP_S_ gl##._CLAMP_TO_EDGE_;
      p gl##._TEXTURE_WRAP_T_ gl##._CLAMP_TO_EDGE_;
      gl##activeTexture gl##._TEXTURE0;
      l.ramp <- Some tex)
    colours

let set_batches l b = l.batches <- b
let set_lines = upload_route
let set_select l f = l.select <- Some f

let matched l =
  match l.alignment with None -> 0 | Some a -> Route_alignment.matched a

let endpoint l slot =
  Option.bind l.alignment (fun a -> Route_alignment.endpoint a slot)

let align t iter_chunks =
  List.iter
    (fun l ->
      Option.iter
        (fun a ->
          let changed = ref false in
          iter_chunks (fun ~index ~origin_x ~origin_y roads ->
              if Route_alignment.add_chunk a ~index ~origin_x ~origin_y roads
              then changed := true);
          if !changed then begin
            let xy, arcs = Route_alignment.polyline a in
            let points = Bigarray.Array1.dim xy / 2 in
            Option.iter
              (fun lod ->
                show_route t l (Polyline_lod.with_whole lod xy ~arcs ~points))
              l.lod;
            l.on_align ()
          end)
        l.alignment)
    t.layers

let draw t lp (cam : Camera.t) ~ppu ~w ~h =
  let cx = cam.cx and cy = cam.cy and dpr = cam.dpr in
  let view =
    let x, y = Camera.extent cam (w /. (2. *. ppu)) (h /. (2. *. ppu)) in
    {
      min_x = cx -. x;
      min_y = cy -. y;
      max_x = cx +. x;
      max_y = cy +. y;
      px_per_unit = ppu /. dpr;
    }
  in
  let calls = ref 0 and segments = ref 0 and used = ref false in
  List.iter
    (fun l ->
      List.iter
        (fun b ->
          if b.count > 1 then begin
            if not !used then begin
              Line_program.use lp ~ppu ~rotation:(cam.cos, cam.sin) ~w ~h;
              Line_program.set_centre lp cx cy;
              used := true
            end;
            Line_program.bind_points lp ~texture:l.texture ~width:l.width;
            let hw = b.width_px *. dpr /. 2. in
            (match b.style with
            | Ramp when Option.is_some l.ramp && Option.is_some l.distances ->
                let gl = t.gl in
                gl##activeTexture gl##._TEXTURE4;
                gl##bindTexture gl##._TEXTURE_2D_ (Option.get l.ramp);
                gl##activeTexture gl##._TEXTURE0;
                Line_program.bind_distances lp ~texture:(Option.get l.distances)
                  ~width:l.width;
                Line_program.draw lp ~ramp:true ~first:b.first ~count:b.count
                  ~colour:b.colour ~half_width:hw
            | Stroke | Ramp ->
                Line_program.draw lp ~first:b.first ~count:b.count
                  ~colour:b.colour ~half_width:hw
            | Shadow spread ->
                Line_program.draw lp ~bridge_shadow:(spread *. dpr)
                  ~first:b.first ~count:b.count ~colour:b.colour ~half_width:hw
            | Chevrons spacing ->
                Option.iter
                  (fun texture ->
                    Line_program.bind_distances lp ~texture ~width:l.width;
                    Line_program.draw lp
                      ~chevrons:(spacing *. dpr, dpr)
                      ~first:b.first ~count:b.count ~colour:b.colour
                      ~half_width:hw)
                  l.distances);
            incr calls;
            segments := !segments + b.count - 1
          end)
        (match l.select with None -> l.batches | Some f -> f view))
    t.layers;
  (!calls, !segments)
