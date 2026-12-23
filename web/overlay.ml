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

let set_track t l view ~points =
  let n = 2 * points in
  let out = new%js Typed_array.float32Array n in
  let ba a = Bigarray.array1_of_genarray (Typed_array.to_genarray a) in
  Dash.arc_lengths (ba view) ~first:0 ~count:points (ba out) ~pos:0;
  l.alignment <- None;
  upload_route t l view out ~points

let set_route t l view ~points ~smooth ~on_align =
  l.on_align <- on_align;
  l.alignment <- None;
  let result =
    if smooth then
      Option.bind t.smoother (fun w -> Tri_wasm.smooth_line w view ~points)
    else None
  in
  match result with
  | None ->
      set_track t l view ~points;
      points
  | Some (xy, distances) ->
      let ba a = Bigarray.array1_of_genarray (Typed_array.to_genarray a) in
      l.alignment <- Route_alignment.create (ba view) ~points (ba xy);
      let points = xy##.length / 2 in
      upload_route t l xy distances ~points;
      points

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

let set_batches l b =
  if List.is_empty b then l.alignment <- None;
  l.batches <- b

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
            let xy, dist = Route_alignment.polyline a in
            let view = Gl.typed_array Typed_array.Float32 in
            let count = Bigarray.Array1.dim xy / 2 in
            upload_route t l (view xy) (view dist) ~points:count;
            l.batches <- List.map (fun b -> { b with count }) l.batches;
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
