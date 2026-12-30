open Js_of_ocaml
open Map_format

type kind = Aerialway | Power_line
type polyline = { kind : kind; pts : float array }

let aerialway_from_zoom = 12.0
let power_from_zoom = 14.0

let vertex =
  {|#version 300 es
precision highp float;
uniform highp mat4 u_tilt;
layout(location = 0) in vec3 a_pos;    // dx_merc, dy_merc, h_abs (metres)
layout(location = 1) in vec3 a_other;  // other endpoint of segment
layout(location = 2) in vec4 a_side;   // (side {-1,+1}, core_hw_css, along_m (<0 pylon), signed seg_len_m)
uniform vec2 u_centre;
uniform mat2 u_scale;
uniform float u_h0;
uniform vec2 u_half_px;                // half viewport in device pixels
uniform mediump float u_dpr;
uniform mediump float u_tick_alpha;
uniform vec2 u_haze_d;                 // eye_d, 1 / haze_dist
out float v_across;                    // signed across distance, device pixels
out highp float v_along;
out float v_px_per_m;                  // device pixels per metre along segment
out float v_core_hw;                   // effective core half-width, device pixels
out float v_core_ink;                  // ink-conserving scale when filtered wider than true width
out mediump float v_haze;
out float v_is_pylon;
out highp vec2 v_ground;               // in the clip space of the view from above
void main() {
  vec2 p0 = u_scale * (a_pos.xy - u_centre);
  vec2 p1 = u_scale * (a_other.xy - u_centre);
  vec4 c0 = u_tilt * vec4(p0, a_pos.z - u_h0, 1.0);
  vec4 c1 = u_tilt * vec4(p1, a_other.z - u_h0, 1.0);
  float w_min = 0.02;
  if (c0.w <= w_min && c1.w <= w_min) {
    gl_Position = vec4(2.0, 2.0, 2.0, 1.0);
    v_across = 0.0; v_along = 0.0; v_px_per_m = 0.0;
    v_core_hw = 0.0; v_core_ink = 0.0; v_haze = 0.0; v_is_pylon = 0.0; v_ground = vec2(0.0);
    return;
  }
  float clip_f = 1.0;
  if (c0.w <= w_min) {
    clip_f = (c1.w - w_min) / max(1e-6, c1.w - c0.w);
    c0 = mix(c1, c0, clip_f);
    p0 = mix(p1, p0, clip_f);
  } else if (c1.w <= w_min) {
    clip_f = (c0.w - w_min) / max(1e-6, c0.w - c1.w);
    c1 = mix(c0, c1, clip_f);
  }
  vec2 s0 = (c0.xy / c0.w) * u_half_px;
  vec2 s1 = (c1.xy / c1.w) * u_half_px;
  vec2 d = s1 - s0;
  float slen = length(d);
  vec2 dir = slen > 1e-4 ? (d / slen) : vec2(1.0, 0.0);
  if (a_side.w < 0.0) dir = -dir;
  vec2 perp = vec2(-dir.y, dir.x);
  bool is_pylon = a_side.z < -0.5;
  float true_hw = a_side.y * u_dpr;
  // Minimum 0.95 device-px filter half-width with ink-conserving opacity
  // eliminates subpixel roping/beading on thin shallow-angle cables.
  float core_hw = max(true_hw, 0.95);
  float core_ink = true_hw < core_hw ? pow(true_hw / core_hw, 0.8) : 1.0;
  float tick_hw = 3.6 * u_dpr;
  float expand_hw = ((!is_pylon && u_tick_alpha > 0.0) ? max(core_hw, tick_hw) : core_hw) + 1.0;
  vec2 off_ndc = (perp * (a_side.x * expand_hw)) / u_half_px;
  gl_Position = vec4(c0.xy + off_ndc * c0.w, c0.z, c0.w);
  v_across = a_side.x * expand_hw;
  v_along = a_side.z;
  v_px_per_m = slen / max(0.01, abs(a_side.w) * clip_f);
  v_core_hw = core_hw;
  v_core_ink = core_ink;
  v_haze = 1.0 - exp(-pow(max(0.0, c0.w - u_haze_d.x) * u_haze_d.y, 1.3));
  v_is_pylon = is_pylon ? 1.0 : 0.0;
  v_ground = p0;
}
|}

let fragment =
  {|#version 300 es
precision mediump float;
in float v_across;
in highp float v_along;
in float v_px_per_m;
in float v_core_hw;
in float v_core_ink;
in float v_haze;
in float v_is_pylon;
uniform vec4 u_col;
uniform mediump float u_dpr;
uniform mediump float u_tick_alpha;
uniform highp float u_tick_step_m;
uniform vec3 u_haze;
out vec4 o;
in highp vec2 v_ground;
uniform highp vec3 u_cover[4];   // to the clip space of the two finest pictures
float inside(highp vec3 x, highp vec3 y) {
  highp vec3 at = vec3(v_ground, 1.0);
  return 1.0 - smoothstep(0.90, 0.98, float(max(abs(dot(at, x)), abs(dot(at, y)))));
}
void main() {
  float d_across = abs(v_across);
  // Exact 1-device-pixel box-filter coverage (matches Line_program).
  float core_a = clamp(v_core_hw + 0.5 - d_across, 0.0, 1.0) * v_core_ink;
  float cov = core_a;
  if (v_is_pylon < 0.5 && u_tick_alpha > 0.0) {
    // Power-of-2 octave selection in perspective: coarse ticks stay full strength
    // while intermediate odd ticks fade smoothly as the cable recedes uphill.
    float base_px = float(u_tick_step_m) * v_px_per_m;
    float oct_f = max(0.0, log2((15.0 * u_dpr) / max(1e-3, base_px)));
    float oct = floor(oct_f);
    float frac = oct_f - oct;
    highp float step_lo = u_tick_step_m * exp2(oct);
    highp float step_hi = step_lo * 2.0;
    float t_hw = max(0.75 * u_dpr, 0.85);
    float t_across = clamp(3.6 * u_dpr + 0.5 - d_across, 0.0, 1.0);
    highp float dm_hi = abs(mod(v_along + 0.5 * step_hi, step_hi) - 0.5 * step_hi);
    float t_hi = clamp(t_hw + 0.5 - float(dm_hi) * v_px_per_m, 0.0, 1.0);
    highp float dm_lo = abs(mod(v_along + 0.5 * step_lo, step_lo) - 0.5 * step_lo);
    float odd_w = 1.0 - smoothstep(0.15, 0.85, frac);
    float t_lo = clamp(t_hw + 0.5 - float(dm_lo) * v_px_per_m, 0.0, 1.0) * odd_w;
    float nyq = smoothstep(4.0 * u_dpr, 7.0 * u_dpr, float(step_hi) * v_px_per_m);
    cov = max(cov, max(t_hi, t_lo) * t_across * u_tick_alpha * nyq);
  }
  float a = cov * u_col.a * (v_is_pylon > 0.5 ? 0.72 : 1.0);
  // As the ground (Terrain_view): further, the pictures have the lines, flat.
  a *= 1.0 - (1.0 - inside(u_cover[0], u_cover[1])) * (1.0 - inside(u_cover[2], u_cover[3]));
  if (a <= 0.005) discard;
  vec3 c = mix(u_col.rgb, u_haze, v_haze);
  o = vec4(c * a, a);
}
|}

module Cell_tbl = Hashtbl.Make (struct
  type t = int * int

  let equal (a1, b1) (a2, b2) = a1 = a2 && b1 = b2
  let hash (a, b) = a * 73856093 lxor (b * 19349663) land max_int
end)

type cache_key = { chunk_ids : int list; ground_stamp : int }

type prog = {
  program : WebGL.program Js.t;
  persp : Perspective.locs;
  u_centre : [ `vec2 ] WebGL.uniformLocation Js.t;
  u_scale : [ `mat2 ] WebGL.uniformLocation Js.t;
  u_h0 : Js.number_t WebGL.uniformLocation Js.t;
  u_half_px : [ `vec2 ] WebGL.uniformLocation Js.t;
  u_dpr : Js.number_t WebGL.uniformLocation Js.t;
  u_col : [ `vec4 ] WebGL.uniformLocation Js.t;
  u_tick_alpha : Js.number_t WebGL.uniformLocation Js.t;
  u_tick_step_m : Js.number_t WebGL.uniformLocation Js.t;
  u_haze : [ `vec3 ] WebGL.uniformLocation Js.t;
  u_haze_d : [ `vec2 ] WebGL.uniformLocation Js.t;
  u_cover : [ `vec3 ] WebGL.uniformLocation Js.t array;
}

type t = {
  gl : Gl.ctx;
  frame : Map_pack.frame;
  prog : prog Lazy.t;
  vao : WebGL2.vertexArrayObject Js.t;
  vbo : WebGL.buffer Js.t;
  mutable ref_x : float;
  mutable ref_y : float;
  mutable aerial_verts : int;
  mutable power_verts : int;
  mutable cached : cache_key option;
  mutable power_pylons : (float * float) list Cell_tbl.t;
  mutable pylons : (float * float) list;  (** The same. *)
  mutable pylon_g_scale : float;
  mutable power_drawn : bool;
  mutable pylon_version : int;
  rebuild : Rebuild.t;
  mutable stale : bool;  (** A build was put off, as the view moved. *)
}

let create (gl : Gl.ctx) frame =
  let prog =
    lazy
      (let program = Gl.program gl ~name:"cables 3d" ~vertex ~fragment in
       let persp = Perspective.locs gl program in
       let u name = Gl.uniform gl program name in
       {
         program;
         persp;
         u_centre = u "u_centre";
         u_scale = u "u_scale";
         u_h0 = u "u_h0";
         u_half_px = u "u_half_px";
         u_dpr = u "u_dpr";
         u_col = u "u_col";
         u_tick_alpha = u "u_tick_alpha";
         u_tick_step_m = u "u_tick_step_m";
         u_haze = u "u_haze";
         u_haze_d = u "u_haze_d";
         u_cover = Array.init 4 (fun i -> u (Printf.sprintf "u_cover[%d]" i));
       })
  in
  let vao = gl##createVertexArray in
  let vbo = gl##createBuffer in
  gl##bindVertexArray vao;
  gl##bindBuffer gl##._ARRAY_BUFFER_ vbo;
  let stride = 10 * 4 in
  gl##enableVertexAttribArray 0;
  gl##vertexAttribPointer 0 3 gl##._FLOAT Js._false stride 0;
  gl##enableVertexAttribArray 1;
  gl##vertexAttribPointer 1 3 gl##._FLOAT Js._false stride (3 * 4);
  gl##enableVertexAttribArray 2;
  gl##vertexAttribPointer 2 4 gl##._FLOAT Js._false stride (6 * 4);
  gl##bindVertexArray_ Js.null;
  {
    gl;
    frame;
    prog;
    vao;
    vbo;
    ref_x = 0.;
    ref_y = 0.;
    aerial_verts = 0;
    power_verts = 0;
    cached = None;
    power_pylons = Cell_tbl.create 16;
    pylons = [];
    pylon_g_scale = 0.;
    power_drawn = false;
    pylon_version = 0;
    rebuild = Rebuild.make ();
    stale = false;
  }

let is_break x = (not (Float.is_finite x)) || Float.abs x >. 1e29

let extract ~kind ~origin_x ~origin_y ~read ~first ~count =
  if count < 2 then []
  else
    let acc = ref [] in
    let i = ref first in
    let stop = first + count in
    while !i < stop do
      while !i < stop && is_break (read (2 * !i)) do
        incr i
      done;
      let start = !i in
      while !i < stop && not (is_break (read (2 * !i))) do
        incr i
      done;
      let n = !i - start in
      if n >= 2 then begin
        let pts = Array.make (2 * n) 0. in
        let len = ref 0. in
        let px = ref 0. and py = ref 0. in
        for k = 0 to n - 1 do
          let idx = start + k in
          let x = origin_x +. read (2 * idx)
          and y = origin_y +. read ((2 * idx) + 1) in
          pts.(2 * k) <- x;
          pts.((2 * k) + 1) <- y;
          if k > 0 then len := !len +. Float.hypot (x -. !px) (y -. !py);
          px := x;
          py := y
        done;
        if !len >. 1.0 then acc := { kind; pts } :: !acc
      end
    done;
    List.rev !acc

type f32_ba = (float, Bigarray.float32_elt, Bigarray.c_layout) Bigarray.Array1.t
type buf = { mutable data : f32_ba; mutable len : int }

let make_buf cap =
  {
    data = Bigarray.Array1.create Bigarray.float32 Bigarray.c_layout cap;
    len = 0;
  }

let ensure b extra =
  let need = b.len + extra in
  let dim = Bigarray.Array1.dim b.data in
  if need > dim then begin
    let cap = ref (max 1024 dim) in
    while !cap < need do
      cap := !cap * 2
    done;
    let next = Bigarray.Array1.create Bigarray.float32 Bigarray.c_layout !cap in
    if b.len > 0 then
      Bigarray.Array1.blit
        (Bigarray.Array1.sub b.data 0 b.len)
        (Bigarray.Array1.sub next 0 b.len);
    b.data <- next
  end

let push_v b x y z ox oy oz side hw along slen =
  ensure b 10;
  let o = b.len in
  let a = b.data in
  Bigarray.Array1.unsafe_set a o x;
  Bigarray.Array1.unsafe_set a (o + 1) y;
  Bigarray.Array1.unsafe_set a (o + 2) z;
  Bigarray.Array1.unsafe_set a (o + 3) ox;
  Bigarray.Array1.unsafe_set a (o + 4) oy;
  Bigarray.Array1.unsafe_set a (o + 5) oz;
  Bigarray.Array1.unsafe_set a (o + 6) side;
  Bigarray.Array1.unsafe_set a (o + 7) hw;
  Bigarray.Array1.unsafe_set a (o + 8) along;
  Bigarray.Array1.unsafe_set a (o + 9) slen;
  b.len <- o + 10

(* Emits a screen-space quad for 3D segment (x0,y0,z0) -> (x1,y1,z1). *)
let emit_seg b ~x0 ~y0 ~z0 ~x1 ~y1 ~z1 ~hw ~along0 ~along1 ~seg_len_m =
  let sl = Float.max 0.01 seg_len_m in
  let nsl = -.sl in
  (* Triangle 1: A-, A+, B+ ; Triangle 2: A-, B+, B- *)
  push_v b x0 y0 z0 x1 y1 z1 (-1.) hw along0 sl;
  push_v b x0 y0 z0 x1 y1 z1 1. hw along0 sl;
  push_v b x1 y1 z1 x0 y0 z0 1. hw along1 nsl;
  push_v b x0 y0 z0 x1 y1 z1 (-1.) hw along0 sl;
  push_v b x1 y1 z1 x0 y0 z0 1. hw along1 nsl;
  push_v b x1 y1 z1 x0 y0 z0 (-1.) hw along1 nsl

type chain = {
  mutable alive : bool;
  mutable cid_start : int;
  mutable cid_end : int;
  mutable pts : float array;
}

let rev_pts (pts : float array) =
  let n = Array.length pts / 2 in
  let out = Array.make (2 * n) 0. in
  for i = 0 to n - 1 do
    let j = n - 1 - i in
    out.(2 * i) <- pts.(2 * j);
    out.((2 * i) + 1) <- pts.((2 * j) + 1)
  done;
  out

(* Stitches polylines cut across chunk boundaries (or split mid-span across
   an abyss in OSM) back into continuous pylon-to-pylon chains, dropping
   collinear artificial cut vertices so long alpine spans never dip. *)
let stitch_chains ~g_scale ~h0 ~ground (items : (int * float array) list) =
  let arr =
    Array.of_list
      (List.map
         (fun (cid, pts) ->
           { alive = true; cid_start = cid; cid_end = cid; pts })
         items)
  in
  let m = Array.length arr in
  if m <= 1 then Array.to_list arr
  else begin
    let snap_r = 3.0 *. g_scale in
    let snap_r2 = snap_r *. snap_r in
    let cell_sz = 4.5 *. g_scale in
    let inv_cell = 1. /. cell_sz in
    let grid : (int * bool) list Cell_tbl.t =
      Cell_tbl.create (max 16 (2 * m))
    in
    let cell_of x y =
      ( int_of_float (Float.floor (x *. inv_cell)),
        int_of_float (Float.floor (y *. inv_cell)) )
    in
    let end_xy c is_end =
      let n = Array.length c.pts / 2 in
      let k = if is_end then n - 1 else 0 in
      (c.pts.(2 * k), c.pts.((2 * k) + 1))
    in
    let end_cid c is_end = if is_end then c.cid_end else c.cid_start in
    let add_end idx is_end =
      let x, y = end_xy arr.(idx) is_end in
      let key = cell_of x y in
      let prev = Option.value ~default:[] (Cell_tbl.find_opt grid key) in
      Cell_tbl.replace grid key ((idx, is_end) :: prev)
    in
    for i = 0 to m - 1 do
      add_end i false;
      add_end i true
    done;
    let should_drop_joint ~cross_chunk (p1 : float array) (p2 : float array) =
      let n1 = Array.length p1 / 2 and n2 = Array.length p2 / 2 in
      if n1 < 2 || n2 < 2 then false
      else
        let jx = p1.(2 * (n1 - 1)) and jy = p1.((2 * (n1 - 1)) + 1) in
        let px = p1.(2 * (n1 - 2)) and py = p1.((2 * (n1 - 2)) + 1) in
        let nx = p2.(2) and ny = p2.(3) in
        let ax = jx -. px and ay = jy -. py in
        let bx = nx -. jx and by = ny -. jy in
        let la = Float.hypot ax ay and lb = Float.hypot bx by in
        if la <=. 1e-4 || lb <=. 1e-4 then false
        else
          let dot = ((ax *. bx) +. (ay *. by)) /. (la *. lb) in
          if cross_chunk then dot >=. 0.995
          else if dot >=. 0.998 then
            (* Same-chunk collinear split: drop only if the joint sits far
               below the straight chord between its neighbours (e.g. an OSM
               way split mid-span across a glacier or gorge). *)
            let gp = h0 +. ground px py
            and gj = h0 +. ground jx jy
            and gn = h0 +. ground nx ny in
            let f = la /. (la +. lb) in
            let z_chord = ((1. -. f) *. gp) +. (f *. gn) in
            z_chord -. gj >. 20.
          else false
    in
    let find_match idx is_end =
      let c = arr.(idx) in
      let x, y = end_xy c is_end in
      let cid = end_cid c is_end in
      let gx, gy = cell_of x y in
      let best = ref None in
      let best_d2 = ref snap_r2 in
      for dy = -1 to 1 do
        for dx = -1 to 1 do
          match Cell_tbl.find_opt grid (gx + dx, gy + dy) with
          | None -> ()
          | Some entries ->
              List.iter
                (fun (j, j_end) ->
                  if j <> idx && arr.(j).alive then begin
                    let x2, y2 = end_xy arr.(j) j_end in
                    let ddx = x2 -. x and ddy = y2 -. y in
                    let d2 = (ddx *. ddx) +. (ddy *. ddy) in
                    if d2 <=. !best_d2 then begin
                      let cross = end_cid arr.(j) j_end <> cid in
                      (* Allow cross-chunk merges unconditionally, or same-chunk
                         merges when the joint is a mid-span collinear split. *)
                      let ok =
                        if cross then true
                        else
                          let p1 = if is_end then c.pts else rev_pts c.pts
                          and p2 =
                            if not j_end then arr.(j).pts
                            else rev_pts arr.(j).pts
                          in
                          should_drop_joint ~cross_chunk:false p1 p2
                      in
                      if ok then begin
                        best_d2 := d2;
                        best := Some (j, j_end, cross)
                      end
                    end
                  end)
                entries
        done
      done;
      !best
    in
    let try_extend idx is_end =
      let rec loop () =
        if arr.(idx).alive then
          match find_match idx is_end with
          | None -> ()
          | Some (j, j_end, cross_chunk) ->
              let c1 = arr.(idx) and c2 = arr.(j) in
              if is_end then begin
                (* Append c2 onto the back of c1. *)
                let p1 = c1.pts in
                let p2, cid2_e =
                  if not j_end then (c2.pts, c2.cid_end)
                  else (rev_pts c2.pts, c2.cid_start)
                in
                let n1 = Array.length p1 / 2 and n2 = Array.length p2 / 2 in
                let drop = should_drop_joint ~cross_chunk p1 p2 in
                let keep1 = if drop then n1 - 1 else n1 in
                let total = keep1 + (n2 - 1) in
                let merged = Array.make (2 * total) 0. in
                Array.blit p1 0 merged 0 (2 * keep1);
                Array.blit p2 2 merged (2 * keep1) (2 * (n2 - 1));
                c1.pts <- merged;
                c1.cid_end <- cid2_e;
                c2.alive <- false;
                add_end idx true
              end
              else begin
                (* Prepend c2 onto the front of c1 so cid_start stays at index 0. *)
                let p1 = c1.pts in
                let p2, cid2_s =
                  if j_end then (c2.pts, c2.cid_start)
                  else (rev_pts c2.pts, c2.cid_end)
                in
                let n2 = Array.length p2 / 2 and n1 = Array.length p1 / 2 in
                let drop = should_drop_joint ~cross_chunk p2 p1 in
                let keep2 = if drop then n2 - 1 else n2 in
                let total = keep2 + (n1 - 1) in
                let merged = Array.make (2 * total) 0. in
                Array.blit p2 0 merged 0 (2 * keep2);
                Array.blit p1 2 merged (2 * keep2) (2 * (n1 - 1));
                c1.pts <- merged;
                c1.cid_start <- cid2_s;
                c2.alive <- false;
                add_end idx false
              end;
              loop ()
      in
      loop ()
    in
    for i = 0 to m - 1 do
      if arr.(i).alive then begin
        try_extend i true;
        try_extend i false
      end
    done;
    let out = ref [] in
    for i = m - 1 downto 0 do
      if arr.(i).alive then out := arr.(i) :: !out
    done;
    !out
  end

let emit_kind b ~rx ~ry ~g_scale ~h0 ~ground ~kind ?(on_pylon = fun _ _ -> ())
    (chains : chain list) =
  let ( pylon_h_mid,
        pylon_h_end,
        min_clear,
        sag_k,
        max_sag_frac,
        cable_hw,
        pylon_hw ) =
    match kind with
    | Aerialway -> (13.0, 9.5, 5.0, 9_000., 0.085, 0.7, 0.65)
    | Power_line -> (24.0, 24.0, 8.5, 7_500., 0.085, 0.55, 0.65)
  in
  (* Deduplicate pylons at shared tower/junction vertices across chains. *)
  let pylon_cell = 3.0 *. g_scale in
  let inv_pcell = 1. /. pylon_cell in
  let emitted_pylons : (float * float) list Cell_tbl.t = Cell_tbl.create 64 in
  let pylon_r2 = 2.2 *. g_scale *. (2.2 *. g_scale) in
  let emit_pylon x y g ph =
    let gx = int_of_float (Float.floor (x *. inv_pcell))
    and gy = int_of_float (Float.floor (y *. inv_pcell)) in
    let dup = ref false in
    for dy = -1 to 1 do
      for dx = -1 to 1 do
        if not !dup then
          match Cell_tbl.find_opt emitted_pylons (gx + dx, gy + dy) with
          | None -> ()
          | Some pts ->
              List.iter
                (fun (px, py) ->
                  let ddx = px -. x and ddy = py -. y in
                  if (ddx *. ddx) +. (ddy *. ddy) <=. pylon_r2 then dup := true)
                pts
      done
    done;
    if not !dup then begin
      let prev =
        Option.value ~default:[] (Cell_tbl.find_opt emitted_pylons (gx, gy))
      in
      Cell_tbl.replace emitted_pylons (gx, gy) ((x, y) :: prev);
      on_pylon x y;
      let dx = x -. rx and dy = y -. ry in
      emit_seg b ~x0:dx ~y0:dy ~z0:(g -. 1.5) ~x1:dx ~y1:dy ~z1:(g +. ph)
        ~hw:pylon_hw ~along0:(-1.) ~along1:(-1.) ~seg_len_m:(ph +. 1.5)
    end
  in
  List.iter
    (fun (ch : chain) ->
      let pts = ch.pts in
      let nv = Array.length pts / 2 in
      if nv >= 2 then begin
        let vg =
          Array.init nv (fun i -> h0 +. ground pts.(2 * i) pts.((2 * i) + 1))
        in
        let vh =
          Array.init nv (fun i ->
              if i = 0 || i = nv - 1 then pylon_h_end else pylon_h_mid)
        in
        for i = 0 to nv - 1 do
          emit_pylon pts.(2 * i) pts.((2 * i) + 1) vg.(i) vh.(i)
        done;
        let along_acc = ref 0. in
        for i = 0 to nv - 2 do
          let x0 = pts.(2 * i) and y0 = pts.((2 * i) + 1) in
          let x1 = pts.(2 * (i + 1)) and y1 = pts.((2 * (i + 1)) + 1) in
          let span_merc = Float.hypot (x1 -. x0) (y1 -. y0) in
          let span_m = span_merc /. g_scale in
          if span_m >. 1.0 then begin
            let n_sub =
              max 1 (min 40 (int_of_float (Float.ceil (span_m /. 24.0))))
            in
            let xs = Array.make (n_sub + 1) 0.
            and ys = Array.make (n_sub + 1) 0.
            and gs = Array.make (n_sub + 1) 0. in
            for s = 0 to n_sub do
              let f = float s /. float n_sub in
              let x = x0 +. (f *. (x1 -. x0)) and y = y0 +. (f *. (y1 -. y0)) in
              xs.(s) <- x;
              ys.(s) <- y;
              gs.(s) <-
                (if s = 0 then vg.(i)
                 else if s = n_sub then vg.(i + 1)
                 else h0 +. ground x y)
            done;
            let z0 = vg.(i) +. vh.(i) and z1 = vg.(i + 1) +. vh.(i + 1) in
            (* Parabolic catenary sag (scaling with inclined 3D span length),
               clamped so the cable stays at least [min_clear] above terrain. *)
            let span_3d = Float.hypot span_m (z1 -. z0) in
            let d_free =
              Float.min (max_sag_frac *. span_m) (span_m *. span_3d /. sag_k)
            in
            let d_max = ref d_free in
            for s = 1 to n_sub - 1 do
              let f = float s /. float n_sub in
              let w = 4. *. f *. (1. -. f) in
              let z_chord = ((1. -. f) *. z0) +. (f *. z1) in
              let avail = z_chord -. (gs.(s) +. min_clear) in
              if avail <=. 0. then d_max := 0.
              else
                let lim = avail /. w in
                if lim <. !d_max then d_max := lim
            done;
            let d = Float.max 0. !d_max in
            let zs = Array.make (n_sub + 1) 0. in
            zs.(0) <- z0;
            zs.(n_sub) <- z1;
            let lifted_mid = ref false in
            for s = 1 to n_sub - 1 do
              let f = float s /. float n_sub in
              let z_chord = ((1. -. f) *. z0) +. (f *. z1) in
              let z_cat = z_chord -. (d *. 4. *. f *. (1. -. f)) in
              let floor_z = gs.(s) +. min_clear in
              if floor_z >. z_cat then begin
                zs.(s) <- floor_z;
                lifted_mid := true
              end
              else zs.(s) <- z_cat
            done;
            (* Smooth only if intermediate terrain forced the cable upward. *)
            if !lifted_mid && n_sub >= 3 then begin
              let tmp = Array.copy zs in
              for _ = 1 to 2 do
                for s = 1 to n_sub - 1 do
                  let avg =
                    (0.25 *. zs.(s - 1))
                    +. (0.5 *. zs.(s))
                    +. (0.25 *. zs.(s + 1))
                  in
                  tmp.(s) <- Float.max avg (gs.(s) +. min_clear)
                done;
                Array.blit tmp 1 zs 1 (n_sub - 1)
              done
            end;
            let sub_xy_m = span_m /. float n_sub in
            for s = 0 to n_sub - 1 do
              let dz = zs.(s + 1) -. zs.(s) in
              let seg_m = Float.hypot sub_xy_m dz in
              let a0 = !along_acc in
              let a1 = a0 +. seg_m in
              along_acc := a1;
              emit_seg b
                ~x0:(xs.(s) -. rx)
                ~y0:(ys.(s) -. ry)
                ~z0:zs.(s)
                ~x1:(xs.(s + 1) -. rx)
                ~y1:(ys.(s + 1) -. ry)
                ~z1:zs.(s + 1)
                ~hw:cable_hw ~along0:a0 ~along1:a1 ~seg_len_m:seg_m
            done
          end
        done
      end)
    chains

let pylon_match_m = 10.0

let build t (cam : Camera.t) ~h0 ~ground ~chunks =
  let g_scale = Tree_layer.ground t.frame cam.cy in
  let aerial_in = ref [] and power_in = ref [] in
  List.iter
    (fun (cid, pls) ->
      List.iter
        (fun (pl : polyline) ->
          match pl.kind with
          | Aerialway -> aerial_in := (cid, pl.pts) :: !aerial_in
          | Power_line -> power_in := (cid, pl.pts) :: !power_in)
        pls)
    chunks;
  let had_pylons = Cell_tbl.length t.power_pylons > 0 in
  let next_pylons = Cell_tbl.create 64 in
  if List.is_empty !aerial_in && List.is_empty !power_in then begin
    t.aerial_verts <- 0;
    t.power_verts <- 0;
    t.power_pylons <- next_pylons;
    t.pylons <- [];
    t.pylon_g_scale <- g_scale;
    if had_pylons then t.pylon_version <- t.pylon_version + 1
  end
  else begin
    t.ref_x <- cam.cx;
    t.ref_y <- cam.cy;
    let b = make_buf 2048 in
    let aerial_chains = stitch_chains ~g_scale ~h0 ~ground !aerial_in in
    emit_kind b ~rx:t.ref_x ~ry:t.ref_y ~g_scale ~h0 ~ground ~kind:Aerialway
      aerial_chains;
    let aerial_verts = b.len / 10 in
    let inv_cell = 1. /. (pylon_match_m *. g_scale) in
    let pylons = ref [] in
    let record_pylon x y =
      pylons := (x, y) :: !pylons;
      let key =
        ( int_of_float (Float.floor (x *. inv_cell)),
          int_of_float (Float.floor (y *. inv_cell)) )
      in
      let prev = Option.value ~default:[] (Cell_tbl.find_opt next_pylons key) in
      Cell_tbl.replace next_pylons key ((x, y) :: prev)
    in
    let power_chains = stitch_chains ~g_scale ~h0 ~ground !power_in in
    emit_kind b ~rx:t.ref_x ~ry:t.ref_y ~g_scale ~h0 ~ground ~kind:Power_line
      ~on_pylon:record_pylon power_chains;
    let total_verts = b.len / 10 in
    let power_verts = total_verts - aerial_verts in
    let floats = b.len in
    if floats > 0 then begin
      let arr =
        Gl.typed_array Typed_array.Float32 (Bigarray.Array1.sub b.data 0 floats)
      in
      let gl = t.gl in
      gl##bindBuffer gl##._ARRAY_BUFFER_ t.vbo;
      gl##bufferData gl##._ARRAY_BUFFER_ arr gl##._DYNAMIC_DRAW_
    end;
    t.aerial_verts <- aerial_verts;
    t.power_verts <- power_verts;
    (* The labels are laid out again for other pylons, not for other heights. *)
    let changed =
      not
        (List.equal
           (fun (x, y) (x', y') -> x =. x' && y =. y')
           !pylons t.pylons)
    in
    t.pylons <- !pylons;
    t.power_pylons <- next_pylons;
    t.pylon_g_scale <- g_scale;
    if changed then t.pylon_version <- t.pylon_version + 1
  end

let hide t =
  t.stale <- false;
  if t.power_drawn then begin
    t.power_drawn <- false;
    t.pylon_version <- t.pylon_version + 1
  end

let version t = t.pylon_version

let has_pylon t ~x ~y =
  if (not t.power_drawn) || t.pylon_g_scale <=. 0. then false
  else
    let r = pylon_match_m *. t.pylon_g_scale in
    let r2 = r *. r in
    let inv = 1. /. r in
    let gx = int_of_float (Float.floor (x *. inv))
    and gy = int_of_float (Float.floor (y *. inv)) in
    let found = ref false in
    for dy = -1 to 1 do
      for dx = -1 to 1 do
        if not !found then
          match Cell_tbl.find_opt t.power_pylons (gx + dx, gy + dy) with
          | None -> ()
          | Some pts ->
              List.iter
                (fun (px, py) ->
                  let ddx = px -. x and ddy = py -. y in
                  if (ddx *. ddx) +. (ddy *. ddy) <=. r2 then found := true)
                pts
      done
    done;
    !found

let smoothstep e0 e1 x =
  if e1 <=. e0 then 1.
  else
    let t = Float.max 0. (Float.min 1. ((x -. e0) /. (e1 -. e0))) in
    t *. t *. (3. -. (2. *. t))

let stale t = t.stale

let draw_3d ?(fast = false) t (cam : Camera.t) ~view_zoom ~tilt ~cover
    ~(theme : Map_theme.t) ~h0 ~ground ~ground_stamp ~chunks =
  t.stale <- false;
  if view_zoom <. aerialway_from_zoom then begin
    hide t;
    (0, 0)
  end
  else begin
    let key = { chunk_ids = List.map fst chunks; ground_stamp } in
    let same =
      match t.cached with
      | Some c ->
          c.ground_stamp = key.ground_stamp
          && List.equal Int.equal c.chunk_ids key.chunk_ids
      | None -> false
    in
    if not same then
      (* As the bridges: not at each frame of a move. *)
      if Option.is_some t.cached && not (Rebuild.due t.rebuild ~fast) then
        t.stale <- true
      else begin
        Rebuild.run t.rebuild (fun () -> build t cam ~h0 ~ground ~chunks);
        t.cached <- Some key
      end;
    let draw_aerial = t.aerial_verts > 0 in
    let draw_power = t.power_verts > 0 && view_zoom >=. power_from_zoom in
    if not (Bool.equal draw_power t.power_drawn) then begin
      t.power_drawn <- draw_power;
      t.pylon_version <- t.pylon_version + 1
    end;
    if (not draw_aerial) && not draw_power then (0, 0)
    else begin
      let gl = t.gl in
      let pr = Lazy.force t.prog in
      let w = float gl##.drawingBufferWidth
      and h = float gl##.drawingBufferHeight in
      let ppu = Camera.pixels_per_unit cam *. cam.dpr in
      let sx = 2. *. ppu /. w and sy = 2. *. ppu /. h in
      let g = Tree_layer.ground t.frame cam.cy in
      gl##useProgram pr.program;
      Perspective.set gl pr.persp (Some tilt);
      Gl.turned_scale gl pr.u_scale ~cos:cam.cos ~sin:cam.sin ~sx ~sy;
      gl##uniform2f pr.u_centre
        (Js.float (cam.cx -. t.ref_x))
        (Js.float (cam.cy -. t.ref_y));
      gl##uniform1f pr.u_h0 (Js.float h0);
      gl##uniform2f pr.u_half_px (Js.float (0.5 *. w)) (Js.float (0.5 *. h));
      gl##uniform1f pr.u_dpr (Js.float cam.dpr);
      let dark = theme == Map_theme.Dark in
      let eye_d = 0.75 *. cam.height in
      let px_per_metre = g *. Camera.pixels_per_unit cam in
      let haze_dist = Float.max (14_000. *. px_per_metre) (2.4 *. eye_d) in
      let hz_r, hz_g, hz_b =
        if dark then (0.09, 0.11, 0.15) else (0.80, 0.87, 0.93)
      in
      gl##uniform3f pr.u_haze (Js.float hz_r) (Js.float hz_g) (Js.float hz_b);
      gl##uniform2f pr.u_haze_d (Js.float eye_d) (Js.float (1. /. haze_dist));
      Array.iteri
        (fun i (x, y, z) ->
          gl##uniform3f pr.u_cover.(i) (Js.float x) (Js.float y) (Js.float z))
        cover;
      gl##enable gl##._DEPTH_TEST_;
      gl##depthFunc gl##._LESS;
      gl##depthMask Js._false;
      gl##disable gl##._CULL_FACE_;
      gl##enable gl##._BLEND;
      gl##blendFunc gl##._ONE gl##._ONE_MINUS_SRC_ALPHA_;
      gl##bindVertexArray t.vao;
      let view_ppu = Camera.pixels_per_unit { cam with zoom = view_zoom } in
      let view_px_per_m = g *. view_ppu in
      let calls = ref 0 and tris = ref 0 in
      if draw_aerial then begin
        let r, gr, bl, a =
          if dark then (0.74, 0.76, 0.80, 0.94) else (0.24, 0.24, 0.26, 0.96)
        in
        let tick_alpha = smoothstep 13.7 14.2 view_zoom in
        (* Ground-pinned power-of-2 tick spacing (~16 CSS px at the camera
           centre) so aerialway ticks never slide as you pan or orbit. *)
        let target_m = 16.0 /. Float.max 1e-4 view_px_per_m in
        let step_m = Float.pow 2. (Float.round (Float.log2 target_m)) in
        gl##uniform4f pr.u_col (Js.float r) (Js.float gr) (Js.float bl)
          (Js.float a);
        gl##uniform1f pr.u_tick_alpha (Js.float tick_alpha);
        gl##uniform1f pr.u_tick_step_m (Js.float step_m);
        gl##drawArrays gl##._TRIANGLES 0 t.aerial_verts;
        incr calls;
        tris := !tris + (t.aerial_verts / 3)
      end;
      if draw_power then begin
        let r, gr, bl, a =
          if dark then (0.58, 0.61, 0.67, 0.82) else (0.44, 0.44, 0.46, 0.84)
        in
        gl##uniform4f pr.u_col (Js.float r) (Js.float gr) (Js.float bl)
          (Js.float a);
        gl##uniform1f pr.u_tick_alpha (Js.float 0.);
        gl##uniform1f pr.u_tick_step_m (Js.float 16.);
        gl##drawArrays gl##._TRIANGLES t.aerial_verts t.power_verts;
        incr calls;
        tris := !tris + (t.power_verts / 3)
      end;
      gl##bindVertexArray_ Js.null;
      gl##depthMask Js._true;
      gl##disable gl##._DEPTH_TEST_;
      (!calls, !tris)
    end
  end
