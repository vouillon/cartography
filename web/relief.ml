open Js_of_ocaml
open Map_format

(* Draw the native tile directly, including when overzoomed. Adjacent quads
   share endpoints computed in double precision before conversion to clip space. *)
let vertex =
  {|#version 300 es
uniform vec4 u_bounds;
uniform vec3 u_uv; // offset and scale within the resident ancestor
out vec2 uv;
void main() {
  vec2 corner = vec2(gl_VertexID & 1, gl_VertexID >> 1);
  uv = u_uv.xy + u_uv.z * corner;
  gl_Position = vec4(mix(u_bounds.xy, u_bounds.zw, corner), 0., 1.);
}
|}

let fragment =
  {|#version 300 es
precision highp float;
precision highp int;
uniform highp usampler2DArray u_grid;
uniform highp sampler2D u_gaps; // one label per 32 CSS pixel cell
uniform int u_slot;
uniform vec2 u_height;          // base, step in metres
uniform vec3 u_scale;           // top Mercator ordinate (radians), span, texels/equatorial metre
uniform vec3 u_style;           // exaggeration, minor interval, device pixel ratio
uniform float u_texelsPerPx;    // texels per device pixel
uniform vec2 u_phase;           // CPU float64: fract(u_height.x / vec2(minor, major))
uniform vec4 u_stepSplit;       // CPU float64: (minorHi, minorLo, majorHi, majorLo)
uniform int u_hasGaps;
in vec2 uv;
out vec4 colour;

void weights(float t, out vec4 w, out vec4 dw) {
  float s = 1. - t, t2 = t*t, t3 = t2*t;
  w = vec4(s*s*s, 3.*t3 - 6.*t2 + 4., -3.*t3 + 3.*t2 + 3.*t + 1., t3) / 6.;
  dw = 0.5 * vec4(-s*s, 3.*t2 - 4.*t, -3.*t2 + 2.*t + 1., t2);
}

// Evaluate the cubic B-spline relative to a local anchor h0 (in raw texels)
// to prevent catastrophic cancellation in the derivatives.
// At p=258 the last cell has t=1, so even the zero-weight tap stays in bounds.
vec3 surface(vec2 p, out float h0) {
  ivec2 i = clamp(ivec2(floor(p)), ivec2(2), ivec2(257));
  vec2 f = p - vec2(i);
  vec4 wx, dx, wy, dy, rows, slopes;
  weights(f.x, wx, dx);
  weights(f.y, wy, dy);
  h0 = float(texelFetch(u_grid, ivec3(i + ivec2(-1, -1), u_slot), 0).r);
  for (int j = 0; j < 4; j++) {
    vec4 h;
    for (int k = 0; k < 4; k++) {
      h[k] = (j == 0 && k == 0)
        ? 0.
        : float(texelFetch(u_grid, ivec3(i + ivec2(k-1, j-1), u_slot), 0).r) - h0;
    }
    rows[j] = dot(h, wx);
    slopes[j] = dot(h, dx);
  }
  return u_height.y * vec3(dot(rows, wy), dot(slopes, wy), dot(rows, dy));
}

vec4 shade(vec3 n) {
  // SW, W, NW and N, weighted by the squared slope in each direction.
  vec4 d = vec4(-0.707107*(n.x+n.y), -n.x, 0.707107*(n.y-n.x), n.y);
  vec4 w = d*d * vec4(0.85, 1., 1.15, 1.) + 1e-6;
  const float alt = 0.65;
  vec4 light = clamp(d*cos(alt) + n.z*sin(alt), 0., 1.);
  float delta = dot(light, w)/dot(w, vec4(1.)) - sin(alt);
  float lit = 0.34 * max(0., delta/(1.-sin(alt)));
  float dark = 0.45 * max(0., -delta/sin(alt));
  const vec3 shadow = vec3(0.16, 0.20, 0.29);
  vec4 relief = vec4(lit*vec3(1., 0.98, 0.89) + dark*shadow, lit+dark);
  float cliff = 0.22 * smoothstep(0.08, 0.72, 1.-n.z);
  return cliff*vec4(shadow*0.55, 1.) + (1.-cliff)*relief;
}

float line(float h0, float relH, float grad, float worldSlope,
           float interval, float phaseBase, vec2 stepSplit,
           float width, vec2 cliff) {
  // Reciprocal line spacing in CSS pixels. Keep antialiasing in device pixels.
  float density = grad * u_style.z / interval;
  // Fade out on truly flat terrain (0.5% to 2% grade) regardless of zoom,
  // and fade out when lines crowd together on steep cliffs.
  float flatFade = smoothstep(0.005, 0.02, worldSlope);
  float fade = flatFade * (1.-smoothstep(cliff.x, cliff.y, density));
  // Phase-reduced contour distance to avoid float32 mantissa loss at high elevation.
  float h0Phase = fract(fract(h0 * stepSplit.x) + fract(h0 * stepSplit.y));
  float phase = fract(phaseBase + h0Phase + (relH / interval) + 0.5) - 0.5;
  float dist = abs(phase) * interval / max(grad, 1e-7);
  float radius = 0.5 * width * u_style.z;
  return fade * (1.-smoothstep(radius-0.5, radius+0.5, dist));
}

// Soft ends on a capsule aligned with the actual text quad. The mask
// only affects ink, leaving relief, landcover and vector overlays intact.
float inkMask() {
  vec2 p = gl_FragCoord.xy / u_style.z;
  ivec2 cell = ivec2(p / 32.);
  vec4 gap = texelFetch(u_gaps, cell, 0);
  float len2 = dot(gap.zw, gap.zw);
  if (len2 == 0.) return 1.;
  vec2 d = p - gap.xy;
  d -= gap.zw * clamp(dot(d, gap.zw)/len2, -1., 1.);
  return smoothstep(5.5, 7., length(d));
}

void main() {
  vec2 p = 2. + 256.*uv;
  float h0;
  vec3 h = surface(p, h0);
  float invMetres = u_scale.z * cosh(u_scale.x - u_scale.y * uv.y);
  vec2 rawSlope = h.yz * invMetres;
  vec2 slope = rawSlope * u_style.x;
  colour = shade(normalize(vec3(-slope.x, slope.y, 1.)));
  if (u_style.y > 0.) {
    float grad = length(h.yz) * u_texelsPerPx;
    float worldSlope = length(rawSlope);
    // Thin out minor strokes as spacing falls from 8 to 4 CSS px.
    // The heavier fifth line survives until it too is crowded (6 to 3 px).
    float major = line(h0, h.x, grad, worldSlope, 5.*u_style.y, u_phase.y, u_stepSplit.zw, 1.45, vec2(1./6., 1./3.));
    float minor = line(h0, h.x, grad, worldSlope,    u_style.y, u_phase.x, u_stepSplit.xy, 0.85, vec2(1./8., 1./4.));
    float a = major*0.66 + (1.-major)*minor*0.40;
    if (u_hasGaps != 0) a *= inkMask();
    colour = vec4(vec3(0.43, 0.26, 0.13)*a, a) + (1.-a)*colour;
  }
}
|}

module Lru = Chunk_policy.Lru
module Int_tbl = Hashtbl.Make (Int)

type resident = {
  slot : int;
  base : float;
  step : float;
  anchors : Typed_array.float32Array Js.t;
}

type status =
  | Missing
  | Pending
  | Queued of Dem_source.decoded
  | Resident of resident
  | Failed

type contour = {
  x : float;
  y : float;
  tx : float;
  ty : float;
  metres : int;
  span : float;  (** Straight half-span in CSS pixels. *)
  priority : int;
}

type layer = {
  source : Dem_source.t;
  program : WebGL.program Js.t;
  texture : WebGL.texture Js.t;
  mask : WebGL.texture Js.t;
  mutable gaps : (contour * float) list;
  mutable mask_view : Camera.t option;
  bounds : [ `vec4 ] WebGL.uniformLocation Js.t;
  uv : [ `vec3 ] WebGL.uniformLocation Js.t;
  height : [ `vec2 ] WebGL.uniformLocation Js.t;
  scale : [ `vec3 ] WebGL.uniformLocation Js.t;
  style : [ `vec3 ] WebGL.uniformLocation Js.t;
  texels_per_px : Js.number_t WebGL.uniformLocation Js.t;
  phase : [ `vec2 ] WebGL.uniformLocation Js.t;
  step_split : [ `vec4 ] WebGL.uniformLocation Js.t;
  slot : int WebGL.uniformLocation Js.t;
  capacity : int;
  lru : int Lru.t;
  states : status Int_tbl.t;
  wanted : unit Int_tbl.t;
  lookup : int Int_tbl.t array;
  mutable pending : int;
  mutable visible : Dem_source.tile list;
  mutable evictions : int;
  mutable fallbacks : int;
  mutable cached : (Camera.t * contour list) option;
  has_gaps : int WebGL.uniformLocation Js.t;
  mutable mask_cols : int;
  mutable mask_rows : int;
  mutable mask_buf : Typed_array.float32Array Js.t;
}

type state = Loading | Loaded of layer | Empty

type t = {
  gl : Gl.ctx;
  mutable state : state;
  directory : Dem_source.t option Promise.t;
  on_change : unit -> unit;
  mutable settled : bool;
}

let directory t = t.directory
let settled t = t.settled

let ready t =
  match t.state with Loaded l -> not (List.is_empty l.visible) | _ -> false

(* z <= 15: the packed x,y pair fits a 31-bit OCaml int. *)
let key x y = (y lsl 15) lor x
let fract x = x -. Float.floor x

let split_step step interval =
  let s = fract (step /. interval) in
  let hi = Float.floor (s *. 256.) /. 256. in
  (hi, s -. hi)

let make_layer (gl : Gl.ctx) source capacity =
  let count = Dem_source.count source in
  let capacity = min count capacity in
  let lookup = Array.init 16 (fun _ -> Int_tbl.create 16) in
  Array.iter
    (fun (t : Dem_source.tile) ->
      Int_tbl.add lookup.(t.z) (key t.x t.y) t.index)
    (Dem_source.tiles source);
  let program = Gl.program gl ~name:"relief" ~vertex ~fragment in
  let uniform name = Gl.uniform gl program name in
  gl##useProgram program;
  gl##uniform1i (uniform "u_grid") 0;
  gl##uniform1i (uniform "u_gaps") 1;
  let mask = gl##createTexture in
  gl##activeTexture gl##._TEXTURE1;
  gl##bindTexture gl##._TEXTURE_2D_ mask;
  List.iter
    (fun p -> gl##texParameteri gl##._TEXTURE_2D_ p gl##._NEAREST)
    [ gl##._TEXTURE_MIN_FILTER_; gl##._TEXTURE_MAG_FILTER_ ];
  let texture = gl##createTexture in
  let target = gl##._TEXTURE_2D_ARRAY_ in
  gl##activeTexture gl##._TEXTURE0;
  gl##bindTexture target texture;
  gl##texStorage3D target 1 gl##._R16UI_ 260 260 capacity;
  List.iter
    (fun (p, v) -> gl##texParameteri target p v)
    [
      (gl##._TEXTURE_MIN_FILTER_, gl##._NEAREST);
      (gl##._TEXTURE_MAG_FILTER_, gl##._NEAREST);
    ];
  List.iter
    (fun p -> gl##texParameteri target p gl##._CLAMP_TO_EDGE_)
    [ gl##._TEXTURE_WRAP_S_; gl##._TEXTURE_WRAP_T_ ];
  {
    program;
    mask;
    gaps = [];
    mask_view = None;
    texture;
    source;
    bounds = uniform "u_bounds";
    uv = uniform "u_uv";
    height = uniform "u_height";
    scale = uniform "u_scale";
    style = uniform "u_style";
    texels_per_px = uniform "u_texelsPerPx";
    phase = uniform "u_phase";
    step_split = uniform "u_stepSplit";
    slot = uniform "u_slot";
    capacity;
    lookup;
    states = Int_tbl.create capacity;
    wanted = Int_tbl.create capacity;
    lru = Lru.create ();
    pending = 0;
    visible = [];
    evictions = 0;
    fallbacks = 0;
    cached = None;
    has_gaps = uniform "u_hasGaps";
    mask_cols = 0;
    mask_rows = 0;
    mask_buf = new%js Typed_array.float32Array 0;
  }

let status l i =
  match Int_tbl.find_opt l.states i with None -> Missing | Some s -> s

let wanted l i = Int_tbl.mem l.wanted i

let create gl ~labels ~store ~url ~capacity ~on_change =
  let directory, resolve, _ = Promise.with_resolvers () in
  let t = { gl; state = Loading; on_change; settled = false; directory } in
  let empty () =
    t.state <- Empty;
    t.settled <- true;
    on_change ()
  in
  let on_error reason =
    resolve None;
    Gl.report ("relief: " ^ reason);
    empty ()
  in
  let on_ready source =
    resolve (Some source);
    if Dem_source.count source = 0 then empty ()
    else
      try
        t.state <- Loaded (make_layer gl source capacity);
        on_change ()
      with Failure s -> on_error s
  in
  let finish index result =
    match t.state with
    | Loaded l ->
        l.pending <- l.pending - 1;
        if wanted l index then Int_tbl.replace l.states index result
        else Int_tbl.remove l.states index;
        on_change ()
    | _ -> ()
  in
  Dem_source.open_pack ~labels ~store ~url ~on_ready ~on_error
    ~on_tile:(fun d -> finish d.index (Queued d))
    ~on_failure:(fun i -> finish i Failed);
  t

let geometry (frame : Map_pack.frame) (cam : Camera.t) z =
  let n = float (1 lsl z) in
  let size = Mercator.radius *. 2. *. Float.pi /. n in
  let cx = ((cam.cx +. frame.origin_x) /. size) +. (n /. 2.)
  and cy = (n /. 2.) -. ((cam.cy +. frame.origin_y) /. size) in
  let px = size *. Camera.pixels_per_unit cam *. cam.dpr in
  let sx = 2. *. px /. Float.round (cam.width *. cam.dpr)
  and sy = 2. *. px /. Float.round (cam.height *. cam.dpr) in
  let bounds c s =
    ( max 0 (int_of_float (floor (c -. (1. /. s)))),
      min (1 lsl z) (int_of_float (ceil (c +. (1. /. s)))) )
  in
  ( (fun i -> (float i -. cx) *. sx),
    (fun j -> (cy -. float j) *. sy),
    bounds cx sx,
    bounds cy sy )

(* Choose a uniform zoom that fits the cache, even on a large display.
   A pack with no sufficiently coarse overview stays hidden at that scale. *)
let visible l frame (cam : Camera.t) ~on_change =
  let lo, hi = Dem_source.levels l.source in
  let rec select z =
    if z < lo then ([], true)
    else
      let _, _, (left, right), (top, bottom) = geometry frame cam z in
      let level = l.lookup.(z) in
      if Dem_source.paged l.source then (
        (* Bound directory queries even far below the lowest stored zoom.
           Keep the last viewport per level for resident ancestor fallback. *)
        let cells = float (right - left) *. float (bottom - top) in
        if left >= right || top >= bottom then ([], true)
          (* Flat and duplicate cells cost no extra slots. Bound work for a
           far zoom-out independently of the number of GPU slots. *)
        else if cells >. 1024. then select (z - 1)
        else
          match
            Dem_source.window l.source z left top right bottom ~on_change
          with
          | Some (_, count) when count > l.capacity -> select (z - 1)
          | Some (tiles, _) ->
              if tiles != l.visible then (
                l.cached <- None;
                Int_tbl.clear level;
                List.iter
                  (fun (v : Dem_source.tile) ->
                    Int_tbl.replace level (key v.x v.y) v.index)
                  tiles);
              (tiles, true)
          | None ->
              let pending = ref [] in
              for y = top to bottom - 1 do
                for x = left to right - 1 do
                  let index =
                    Option.value ~default:(-1)
                      (Int_tbl.find_opt level (key x y))
                  in
                  pending := { Dem_source.z; x; y; index } :: !pending
                done
              done;
              (!pending, false))
      else
        let found = ref [] in
        let add x y index = found := { Dem_source.z; x; y; index } :: !found in
        (* Probe only the viewport, unless it spans more cells than the
         entire level (e.g. zoomed far out of a small regional pack). *)
        if
          float (right - left) *. float (bottom - top)
          >. float (Int_tbl.length level)
        then
          Int_tbl.iter
            (fun k i ->
              let x = k land 32767 and y = k lsr 15 in
              if left <= x && x < right && top <= y && y < bottom then add x y i)
            level
        else
          for y = top to bottom - 1 do
            for x = left to right - 1 do
              Option.iter (add x y) (Int_tbl.find_opt level (key x y))
            done
          done;
        let tiles = !found in
        let distinct =
          List.map (fun (t : Dem_source.tile) -> t.index) tiles
          |> List.sort_uniq compare
        in
        if List.length distinct <= l.capacity then (tiles, true)
        else select (z - 1)
  in
  select (max lo (min hi (int_of_float cam.zoom)))

let upload (gl : Gl.ctx) l (d : Dem_source.decoded) =
  let slot =
    if Lru.length l.lru < l.capacity then Lru.length l.lru
    else
      match Lru.victims l.lru ~limit:(l.capacity - 1) ~keep:(wanted l) with
      | i :: _ -> (
          match status l i with
          | Resident r ->
              Lru.remove l.lru i;
              Int_tbl.remove l.states i;
              l.evictions <- l.evictions + 1;
              r.slot
          | _ -> assert false)
      | [] -> assert false
  in
  let target = gl##._TEXTURE_2D_ARRAY_ in
  gl##activeTexture gl##._TEXTURE0;
  gl##bindTexture target l.texture;
  let ushort : WebGL.pixelType =
    Js.Unsafe.get gl (Js.string "UNSIGNED_SHORT")
  in
  gl##texSubImage3D_fromView target 0 0 0 slot 260 260 1 gl##._RED_INTEGER_
    ushort d.samples;
  l.cached <- None;
  Lru.add l.lru d.index ~bytes:1;
  Int_tbl.replace l.states d.index
    (Resident { slot; base = d.base; step = d.step; anchors = d.labels })

(* A frame first protects its entire target set, then uploads, then resolves
   fallbacks. No asynchronous callback changes texture contents during drawing. *)
let update t frame cam =
  match t.state with
  | Loading | Empty -> ()
  | Loaded l ->
      let previous = l.visible in
      let tiles, ready = visible l frame cam ~on_change:t.on_change in
      l.visible <- tiles;
      Int_tbl.clear l.wanted;
      List.iter
        (fun (v : Dem_source.tile) ->
          if v.index >= 0 then Int_tbl.replace l.wanted v.index ())
        tiles;
      List.iter
        (fun (v : Dem_source.tile) ->
          if not (wanted l v.index) then
            match status l v.index with
            | Queued _ | Failed -> Int_tbl.remove l.states v.index
            | _ -> ())
        previous;
      let budget = ref 4 and missing = ref [] in
      t.settled <- ready;
      if ready then
        List.iter
          (fun (v : Dem_source.tile) ->
            let i = v.index in
            match status l i with
            | Queued d when !budget > 0 ->
                decr budget;
                upload t.gl l d
            | Queued _ ->
                t.settled <- false;
                t.on_change ()
            | Pending -> t.settled <- false
            | Missing ->
                t.settled <- false;
                if l.pending < 12 then (
                  Int_tbl.replace l.states i Pending;
                  l.pending <- l.pending + 1;
                  missing := i :: !missing)
            | Resident _ | Failed -> ())
          l.visible;
      if not (List.is_empty !missing) then
        Dem_source.request l.source ~wanted:(wanted l) !missing

let resolve l (tile : Dem_source.tile) =
  let lo, _ = Dem_source.levels l.source in
  let rec find z x y =
    if z < lo then None
    else
      match Int_tbl.find_opt l.lookup.(z) (key x y) with
      | Some i when Lru.mem l.lru i -> (
          Lru.touch l.lru i;
          match status l i with
          | Resident r -> Some (r, z, x, y)
          | _ -> assert false)
      | _ -> find (z - 1) (x lsr 1) (y lsr 1)
  in
  find tile.z tile.x tile.y

let style (cam : Camera.t) =
  match int_of_float cam.zoom with
  | n when n < 9 -> (1.5, 0.)
  | 9 | 10 -> (1.5, 100.)
  | 11 | 12 -> (1.3, 50.)
  | 13 | 14 -> (1.15, 20.)
  | _ -> (1., 10.)

let same_view (a : Camera.t) (b : Camera.t) =
  a.cx =. b.cx && a.cy =. b.cy && a.zoom =. b.zoom && a.dpr =. b.dpr
  && a.width =. b.width && a.height =. b.height

(* Keep numbers on the target grid only. An ancestor can cover several
   disjoint quads and is temporary. Do not duplicate its labels. *)
let contours t (frame : Map_pack.frame) (cam : Camera.t) =
  let interval = int_of_float (5. *. snd (style cam)) in
  match t.state with
  | Loaded { cached = Some (c, items); _ } when same_view c cam -> items
  | Loaded ({ visible = first :: _; _ } as l) when interval > 0 ->
      let world = Mercator.radius *. 2. *. Float.pi in
      let size = world /. float (1 lsl first.z) in
      let cell = size /. 256. in
      let ppu = Camera.pixels_per_unit cam in
      let labels = ref [] in
      List.iter
        (fun (v : Dem_source.tile) ->
          match status l v.index with
          | Resident r ->
              let x0 = (float v.x *. size) -. (world /. 2.) -. frame.origin_x
              and y0 = (world /. 2.) -. (float v.y *. size) -. frame.origin_y in
              let get i =
                Js.float_of_number (Typed_array.unsafe_get r.anchors i)
              in
              for k = 0 to (r.anchors##.length / 7) - 1 do
                let i = k * 7 in
                let metres = int_of_float (get (i + 4)) in
                let grad_per_texel = get (i + 5) in
                let density =
                  grad_per_texel /. (cell *. ppu *. float interval)
                in
                if metres mod interval = 0 && density <. 0.075 then
                  let y = y0 -. (cell *. get (i + 1)) in
                  let merc_y = (y +. frame.origin_y) /. Mercator.radius in
                  let world_slope =
                    grad_per_texel /. cell *. Float.cosh merc_y
                  in
                  if world_slope >. 0.02 then
                    let x = x0 +. (cell *. get i) in
                    let px, py = Camera.to_screen cam (x, y) in
                    if
                      px >. 24.
                      && px <. cam.width -. 24.
                      && py >. 24.
                      && py <. cam.height -. 24.
                    then
                      (* A stable order independent of the worker and the pan direction. *)
                      let priority =
                        v.x * 73856093 lxor (v.y * 19349663) lxor (k * 83492791)
                        land 0xffffff
                      in
                      labels :=
                        {
                          x;
                          y;
                          tx = get (i + 2);
                          ty = get (i + 3);
                          metres;
                          span = get (i + 6) *. cell *. ppu;
                          priority;
                        }
                        :: !labels
              done
          | _ -> ())
        l.visible;
      let items =
        (* Give longer straight sections first choice. Cap the preference
           once both sides comfortably fit a number. *)
        List.sort
          (fun a b ->
            let rank c = Float.min 30. c.span in
            let order = Float.compare (rank b) (rank a) in
            if order = 0 then compare a.priority b.priority else order)
          !labels
      in
      l.cached <- Some ({ cam with cx = cam.cx }, items);
      items
  | _ -> []

let set_gaps t gaps =
  match t.state with
  | Loaded l when gaps != l.gaps ->
      l.gaps <- gaps;
      l.mask_view <- None
  | _ -> ()

(* One texel per 32 CSS pixels. Every cell intersecting the bounding square
   stores the centre and half-axis of the same capsule. The 110 px minimum
   centre spacing exceeds the diagonal of (32 + 2*22) px, so two squares
   cannot occupy the same cell. Use bottom-up screen coordinates like GL. *)
let bind_mask (gl : Gl.ctx) l (cam : Camera.t) =
  gl##activeTexture gl##._TEXTURE1;
  gl##bindTexture gl##._TEXTURE_2D_ l.mask;
  if not (Option.fold ~none:false ~some:(same_view cam) l.mask_view) then begin
    let dpr = cam.dpr in
    let w = Float.round (cam.width *. dpr) /. dpr
    and h = Float.round (cam.height *. dpr) /. dpr in
    let cells n = max 1 (int_of_float (ceil (n /. 32.))) in
    let cols = cells w and rows = cells h in
    let resized = cols <> l.mask_cols || rows <> l.mask_rows in
    let data =
      if resized then (
        let buf = new%js Typed_array.float32Array (4 * cols * rows) in
        l.mask_cols <- cols;
        l.mask_rows <- rows;
        l.mask_buf <- buf;
        buf)
      else
        let buf = l.mask_buf in
        for i = 0 to buf##.length - 1 do
          Typed_array.set buf i (Js.float 0.)
        done;
        buf
    in
    let ppu = Camera.pixels_per_unit cam in
    let cell x = int_of_float (floor (x /. 32.)) in
    List.iter
      (fun ((a : contour), half) ->
        let x = (w /. 2.) +. ((a.x -. cam.cx) *. ppu)
        and y = (h /. 2.) +. ((a.y -. cam.cy) *. ppu) in
        let length = Float.min 15. (Float.max 1. (half -. 4.)) in
        let r = length +. 7. in
        for j = max 0 (cell (y -. r)) to min (rows - 1) (cell (y +. r)) do
          for i = max 0 (cell (x -. r)) to min (cols - 1) (cell (x +. r)) do
            let k = 4 * ((j * cols) + i) in
            Typed_array.set data k (Js.float x);
            Typed_array.set data (k + 1) (Js.float y);
            Typed_array.set data (k + 2) (Js.float (length *. a.tx));
            Typed_array.set data (k + 3) (Js.float (-.length *. a.ty))
          done
        done)
      l.gaps;
    let float_texels : WebGL.pixelType = Js.Unsafe.get gl (Js.string "FLOAT") in
    if resized then
      gl##texImage2D_fromView gl##._TEXTURE_2D_ 0 gl##._RGBA32F_ cols rows 0
        gl##._RGBA float_texels data
    else
      gl##texSubImage2D_fromView gl##._TEXTURE_2D_ 0 0 0 cols rows gl##._RGBA
        float_texels data;
    l.mask_view <- Some { cam with cx = cam.cx }
  end

let draw t frame (cam : Camera.t) =
  match t.state with
  | Loaded ({ visible = first :: _; _ } as l) ->
      let gl = t.gl in
      let x, y, _, _ = geometry frame cam first.z in
      let ex, interval = style cam in
      let dev_ppu = Camera.pixels_per_unit cam *. cam.dpr in
      gl##useProgram l.program;
      gl##bindVertexArray_ Js.null;
      let has_gaps = not (List.is_empty l.gaps) in
      gl##uniform1i l.has_gaps (if has_gaps then 1 else 0);
      if has_gaps then bind_mask gl l cam;
      gl##activeTexture gl##._TEXTURE0;
      gl##bindTexture gl##._TEXTURE_2D_ARRAY_ l.texture;
      gl##uniform3f l.style (Js.float ex) (Js.float interval) (Js.float cam.dpr);
      l.fallbacks <- 0;
      let calls = ref 0 in
      List.iter
        (fun (tile : Dem_source.tile) ->
          match resolve l tile with
          | None -> ()
          | Some (r, z, ax, ay) ->
              let span = 2. *. Float.pi /. float (1 lsl z) in
              let dz = tile.z - z in
              if dz > 0 then l.fallbacks <- l.fallbacks + 1;
              let scale = 1. /. float (1 lsl dz) in
              let offset v a = Js.float (float (v - (a lsl dz)) *. scale) in
              let texels_per_m = 256. /. (Mercator.radius *. span) in
              let texels_per_px = texels_per_m /. dev_ppu in
              let phase_x, phase_y, min_hi, min_lo, maj_hi, maj_lo =
                if interval >. 0. then
                  let major = 5. *. interval in
                  let min_hi, min_lo = split_step r.step interval in
                  let maj_hi, maj_lo = split_step r.step major in
                  ( fract (r.base /. interval),
                    fract (r.base /. major),
                    min_hi,
                    min_lo,
                    maj_hi,
                    maj_lo )
                else (0., 0., 0., 0., 0., 0.)
              in
              gl##uniform3f l.uv (offset tile.x ax) (offset tile.y ay)
                (Js.float scale);
              gl##uniform4f l.bounds
                (Js.float (x tile.x))
                (Js.float (y tile.y))
                (Js.float (x (tile.x + 1)))
                (Js.float (y (tile.y + 1)));
              gl##uniform2f l.height (Js.float r.base) (Js.float r.step);
              gl##uniform3f l.scale
                (Js.float (Float.pi -. (float ay *. span)))
                (Js.float span) (Js.float texels_per_m);
              gl##uniform1f l.texels_per_px (Js.float texels_per_px);
              gl##uniform2f l.phase (Js.float phase_x) (Js.float phase_y);
              gl##uniform4f l.step_split (Js.float min_hi) (Js.float min_lo)
                (Js.float maj_hi) (Js.float maj_lo);
              gl##uniform1i l.slot r.slot;
              gl##drawArrays gl##._TRIANGLE_STRIP_ 0 4;
              incr calls)
        l.visible;
      !calls
  | _ -> 0

let stats t ~labels =
  let resident, evictions, visible, fallbacks =
    match t.state with
    | Loaded l ->
        ( Lru.length l.lru,
          l.evictions,
          List.length l.visible,
          if List.is_empty l.visible then 0 else l.fallbacks )
    | _ -> (0, 0, 0, 0)
  in
  let pages, requests =
    match t.state with Loaded l -> Dem_source.stats l.source | _ -> (0, 0)
  in
  let n i = Js.Unsafe.inject (Js.number_of_float (float i)) in
  Js.Unsafe.obj
    [|
      ("resident", n resident);
      ("directoryPages", n pages);
      ("pageRequests", n requests);
      ("labels", n labels);
      ("gaps", n (match t.state with Loaded l -> List.length l.gaps | _ -> 0));
      ("evictions", n evictions);
      ("visible", n visible);
      ("fallbacks", n fallbacks);
    |]
