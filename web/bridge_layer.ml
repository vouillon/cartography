open Js_of_ocaml
open Map_format

let from_zoom = 11.5

type span = {
  cls : int;
  bucket : int;
  level : int;
  pt_first : int;
  pt_count : int;
  pts : float array;
  length : float;
  min_x : float;
  min_y : float;
  max_x : float;
  max_y : float;
}

type style = {
  width_merc : float;
  inline : Map_pack.colour;
  casing : Map_pack.colour;
  is_rail : bool;
}

let vertex =
  {|#version 300 es
precision highp float;
uniform highp mat4 u_tilt;
layout(location = 0) in vec3 a_pos;   // dx_merc, dy_merc, h_abs (metres)
layout(location = 1) in vec3 a_norm;  // world-space outward normal
layout(location = 2) in vec3 a_col;   // rgb
uniform vec2 u_centre;
uniform mat2 u_scale;
uniform float u_h0;
uniform vec2 u_haze_d;                // eye_d, 1 / haze_dist
out vec3 v_norm;
out vec3 v_col;
out mediump float v_haze;
void main() {
  vec2 p = u_scale * (a_pos.xy - u_centre);
  gl_Position = u_tilt * vec4(p, a_pos.z - u_h0, 1.0);
  v_norm = a_norm;
  v_col = a_col;
  v_haze = 1.0 - exp(-pow(max(0.0, gl_Position.w - u_haze_d.x) * u_haze_d.y, 1.3));
}
|}

let fragment =
  {|#version 300 es
precision mediump float;
in vec3 v_norm;
in vec3 v_col;
in float v_haze;
uniform vec3 u_light;
uniform mediump float u_dark;
uniform vec3 u_haze;
out vec4 o;
void main() {
  vec3 n = normalize(v_norm);
  float ndl = dot(n, u_light);
  float wrap = clamp((ndl + 0.45) * 0.6896552, 0.0, 1.0);
  float hemi = 0.5 + 0.5 * n.z;
  // Top deck faces stay close to true road colour; vertical sides & piers get crisp 3D shading.
  float top = smoothstep(0.65, 0.95, n.z);
  float side_shade = 0.64 + 0.34 * wrap + 0.14 * hemi;
  float top_shade = 0.92 + 0.10 * wrap;
  float shade = mix(side_shade, top_shade, top);
  vec3 tint = mix(vec3(0.93, 0.96, 1.04), vec3(1.03, 1.01, 0.96), wrap);
  vec3 c = v_col * shade * mix(tint, vec3(1.0), top * 0.7 + 0.35 * u_dark);
  c = clamp(c, 0.0, 1.0);
  o = vec4(mix(c, u_haze, v_haze), 1.0);
}
|}

type cache_key = {
  chunk_ids : int list;
  ground_stamp : int;
  zoom_q : int;
  theme : Map_theme.t;
  routes_shown : int;
}

type built_span = {
  b_min_x : float;
  b_min_y : float;
  b_max_x : float;
  b_max_y : float;
  b_half_w : float;
  b_xs : float array;
  b_ys : float array;
  b_hs : float array;
  b_dx : float array;
  b_dy : float array;
}

module Pair_tbl = Hashtbl.Make (struct
  type t = int * int

  let equal (a1, b1) (a2, b2) = a1 = a2 && b1 = b2
  let hash (a, b) = a * 65599 lxor b land max_int
end)

type prog = {
  program : WebGL.program Js.t;
  persp : Perspective.locs;
  u_centre : [ `vec2 ] WebGL.uniformLocation Js.t;
  u_scale : [ `mat2 ] WebGL.uniformLocation Js.t;
  u_h0 : Js.number_t WebGL.uniformLocation Js.t;
  u_light : [ `vec3 ] WebGL.uniformLocation Js.t;
  u_dark : Js.number_t WebGL.uniformLocation Js.t;
  u_haze : [ `vec3 ] WebGL.uniformLocation Js.t;
  u_haze_d : [ `vec2 ] WebGL.uniformLocation Js.t;
}

type t = {
  gl : Gl.ctx;
  frame : Map_pack.frame;
  prog : prog Lazy.t;
  vao : WebGL2.vertexArrayObject Js.t;
  vbo : WebGL.buffer Js.t;
  mutable ref_x : float;
  mutable ref_y : float;
  mutable vert_count : int;
  mutable cached : cache_key option;
  mutable built_spans : built_span array;
  mutable built_g_scale : float;
  mutable version : int;
  skip_ranges : (int * int) list Pair_tbl.t;
  mutable skip_sig : (int * int * int * int) list;
  mutable ground_version : int;
  rebuild : Rebuild.t;
  mutable stale : bool;  (** A build put off: another frame must come. *)
  mutable unstyled : (int * int) list;
      (** Classes and buckets left out of the last build, having no style. *)
}

let create (gl : Gl.ctx) frame =
  let prog =
    lazy
      (let program = Gl.program gl ~name:"bridges 3d" ~vertex ~fragment in
       let persp = Perspective.locs gl program in
       let u name = Gl.uniform gl program name in
       {
         program;
         persp;
         u_centre = u "u_centre";
         u_scale = u "u_scale";
         u_h0 = u "u_h0";
         u_light = u "u_light";
         u_dark = u "u_dark";
         u_haze = u "u_haze";
         u_haze_d = u "u_haze_d";
       })
  in
  let vao = gl##createVertexArray in
  let vbo = gl##createBuffer in
  gl##bindVertexArray vao;
  gl##bindBuffer gl##._ARRAY_BUFFER_ vbo;
  let stride = 9 * 4 in
  gl##enableVertexAttribArray 0;
  gl##vertexAttribPointer 0 3 gl##._FLOAT Js._false stride 0;
  gl##enableVertexAttribArray 1;
  gl##vertexAttribPointer 1 3 gl##._FLOAT Js._false stride (3 * 4);
  gl##enableVertexAttribArray 2;
  gl##vertexAttribPointer 2 3 gl##._FLOAT Js._false stride (6 * 4);
  gl##bindVertexArray_ Js.null;
  {
    gl;
    frame;
    prog;
    vao;
    vbo;
    ref_x = 0.;
    ref_y = 0.;
    vert_count = 0;
    cached = None;
    built_spans = [||];
    built_g_scale = 1.;
    version = 0;
    skip_ranges = Pair_tbl.create 16;
    skip_sig = [];
    ground_version = 0;
    rebuild = Rebuild.make ();
    stale = false;
    unstyled = [];
  }

let is_break x = (not (Float.is_finite x)) || Float.abs x >. 1e29

let extract ~cls ~bucket ~level ~origin_x ~origin_y ~read ~first ~count =
  if count < 2 then []
  else
    let spans = ref [] in
    let i = ref first in
    let stop = first + count in
    while !i < stop do
      (* Skip break markers (|x| > 1e29 or non-finite). *)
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
        let min_x = ref Float.infinity
        and min_y = ref Float.infinity
        and max_x = ref Float.neg_infinity
        and max_y = ref Float.neg_infinity
        and length = ref 0. in
        let px = ref 0. and py = ref 0. in
        for k = 0 to n - 1 do
          let idx = start + k in
          let x = origin_x +. read (2 * idx)
          and y = origin_y +. read ((2 * idx) + 1) in
          pts.(2 * k) <- x;
          pts.((2 * k) + 1) <- y;
          if x <. !min_x then min_x := x;
          if x >. !max_x then max_x := x;
          if y <. !min_y then min_y := y;
          if y >. !max_y then max_y := y;
          if k > 0 then length := !length +. Float.hypot (x -. !px) (y -. !py);
          px := x;
          py := y
        done;
        if !length >. 1.5 then
          spans :=
            {
              cls;
              bucket;
              level;
              pt_first = start;
              pt_count = n;
              pts;
              length = !length;
              min_x = !min_x;
              min_y = !min_y;
              max_x = !max_x;
              max_y = !max_y;
            }
            :: !spans
      end
    done;
    List.rev !spans

let smoothstep e0 e1 x =
  if e1 <=. e0 then 1.
  else
    let t = Float.max 0. (Float.min 1. ((x -. e0) /. (e1 -. e0))) in
    t *. t *. (3. -. (2. *. t))

(* Growable Float32 Bigarray buffer for zero-copy WebGL uploads. *)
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

let push_v b x y z nx ny nz r g bl =
  ensure b 9;
  let o = b.len in
  let a = b.data in
  Bigarray.Array1.unsafe_set a o x;
  Bigarray.Array1.unsafe_set a (o + 1) y;
  Bigarray.Array1.unsafe_set a (o + 2) z;
  Bigarray.Array1.unsafe_set a (o + 3) nx;
  Bigarray.Array1.unsafe_set a (o + 4) ny;
  Bigarray.Array1.unsafe_set a (o + 5) nz;
  Bigarray.Array1.unsafe_set a (o + 6) r;
  Bigarray.Array1.unsafe_set a (o + 7) g;
  Bigarray.Array1.unsafe_set a (o + 8) bl;
  b.len <- o + 9

(* Emits a CCW outward-facing quad (p0, p1, p2, p3) where (p1-p0) x (p2-p0)
   points along the given outward normal (nx, ny, nz). *)
let push_quad b (x0, y0, z0) (x1, y1, z1) (x2, y2, z2) (x3, y3, z3) (nx, ny, nz)
    (r, g, bl) =
  let ux = x1 -. x0 and uy = y1 -. y0 and uz = z1 -. z0 in
  let vx = x2 -. x0 and vy = y2 -. y0 and vz = z2 -. z0 in
  let cx = (uy *. vz) -. (uz *. vy)
  and cy = (uz *. vx) -. (ux *. vz)
  and cz = (ux *. vy) -. (uy *. vx) in
  let dot = (cx *. nx) +. (cy *. ny) +. (cz *. nz) in
  if dot >=. 0. then begin
    push_v b x0 y0 z0 nx ny nz r g bl;
    push_v b x1 y1 z1 nx ny nz r g bl;
    push_v b x2 y2 z2 nx ny nz r g bl;
    push_v b x0 y0 z0 nx ny nz r g bl;
    push_v b x2 y2 z2 nx ny nz r g bl;
    push_v b x3 y3 z3 nx ny nz r g bl
  end
  else begin
    push_v b x0 y0 z0 nx ny nz r g bl;
    push_v b x2 y2 z2 nx ny nz r g bl;
    push_v b x1 y1 z1 nx ny nz r g bl;
    push_v b x0 y0 z0 nx ny nz r g bl;
    push_v b x3 y3 z3 nx ny nz r g bl;
    push_v b x2 y2 z2 nx ny nz r g bl
  end

(* Emits a quad with separate top/bottom vertex colours for subtle vertical AO. *)
let push_quad_grad b (x0, y0, z0) (x1, y1, z1) (x2, y2, z2) (x3, y3, z3)
    (nx, ny, nz) (r0, g0, b0) (r1, g1, b1) =
  let ux = x1 -. x0 and uy = y1 -. y0 and uz = z1 -. z0 in
  let vx = x2 -. x0 and vy = y2 -. y0 and vz = z2 -. z0 in
  let cx = (uy *. vz) -. (uz *. vy)
  and cy = (uz *. vx) -. (ux *. vz)
  and cz = (ux *. vy) -. (uy *. vx) in
  let dot = (cx *. nx) +. (cy *. ny) +. (cz *. nz) in
  if dot >=. 0. then begin
    push_v b x0 y0 z0 nx ny nz r0 g0 b0;
    push_v b x1 y1 z1 nx ny nz r0 g0 b0;
    push_v b x2 y2 z2 nx ny nz r1 g1 b1;
    push_v b x0 y0 z0 nx ny nz r0 g0 b0;
    push_v b x2 y2 z2 nx ny nz r1 g1 b1;
    push_v b x3 y3 z3 nx ny nz r1 g1 b1
  end
  else begin
    push_v b x0 y0 z0 nx ny nz r0 g0 b0;
    push_v b x2 y2 z2 nx ny nz r1 g1 b1;
    push_v b x1 y1 z1 nx ny nz r0 g0 b0;
    push_v b x0 y0 z0 nx ny nz r0 g0 b0;
    push_v b x3 y3 z3 nx ny nz r1 g1 b1;
    push_v b x2 y2 z2 nx ny nz r1 g1 b1
  end

let norm3 x y z =
  let l = Float.sqrt ((x *. x) +. (y *. y) +. (z *. z)) in
  if l >. 1e-6 then (x /. l, y /. l, z /. l) else (0., 0., 1.)

(* Subdivide a polyline so no segment exceeds [max_step] Mercator units,
   returning [(xs, ys, dists, total_len)]. *)
let subdivide (pts : float array) max_step =
  let n = Array.length pts / 2 in
  let xs = ref [] and ys = ref [] and ds = ref [] in
  let acc = ref 0. in
  let add x y d =
    xs := x :: !xs;
    ys := y :: !ys;
    ds := d :: !ds
  in
  add pts.(0) pts.(1) 0.;
  for i = 0 to n - 2 do
    let x0 = pts.(2 * i) and y0 = pts.((2 * i) + 1) in
    let x1 = pts.(2 * (i + 1)) and y1 = pts.((2 * (i + 1)) + 1) in
    let seg = Float.hypot (x1 -. x0) (y1 -. y0) in
    if seg >. 1e-4 then begin
      let pieces = max 1 (int_of_float (Float.ceil (seg /. max_step))) in
      for k = 1 to pieces do
        let f = float k /. float pieces in
        add
          (x0 +. (f *. (x1 -. x0)))
          (y0 +. (f *. (y1 -. y0)))
          (!acc +. (f *. seg))
      done;
      acc := !acc +. seg
    end
  done;
  ( Array.of_list (List.rev !xs),
    Array.of_list (List.rev !ys),
    Array.of_list (List.rev !ds),
    !acc )

(* Ground elevation at an abutment: exact terrain elevation right where the
   approach road meets the bridge end, so the deck joins flush with zero step. *)
let abutment_height ~h0 ~ground x y = h0 +. ground x y

let emit_pier b ~rx ~ry ~px ~py ~dx ~dy ~rx_dir ~ry_dir ~z_top ~z_bot ~pw_top
    ~pw_bot ~pt_top ~pt_bot ~col_top ~col_bot =
  let corner sx sy w_half t_half z =
    ( px -. rx +. (sx *. w_half *. rx_dir) +. (sy *. t_half *. dx),
      py -. ry +. (sx *. w_half *. ry_dir) +. (sy *. t_half *. dy),
      z )
  in
  let t0 = corner (-1.) (-1.) pw_top pt_top z_top
  and t1 = corner 1. (-1.) pw_top pt_top z_top
  and t2 = corner 1. 1. pw_top pt_top z_top
  and t3 = corner (-1.) 1. pw_top pt_top z_top
  and b0 = corner (-1.) (-1.) pw_bot pt_bot z_bot
  and b1 = corner 1. (-1.) pw_bot pt_bot z_bot
  and b2 = corner 1. 1. pw_bot pt_bot z_bot
  and b3 = corner (-1.) 1. pw_bot pt_bot z_bot in
  push_quad_grad b t0 t1 b1 b0 (norm3 (-.dx) (-.dy) 0.05) col_top col_bot;
  push_quad_grad b t1 t2 b2 b1 (norm3 rx_dir ry_dir 0.05) col_top col_bot;
  push_quad_grad b t2 t3 b3 b2 (norm3 dx dy 0.05) col_top col_bot;
  push_quad_grad b t3 t0 b0 b3
    (norm3 (-.rx_dir) (-.ry_dir) 0.05)
    col_top col_bot

type node = {
  nx : float;
  ny : float;
  mutable deg : int;
  mutable h : float;
  mutable abut_h : float;
  mutable pinned : bool;
}

let same_skip_sig a b =
  List.equal
    (fun (c1, k1, f1, n1) (c2, k2, f2, n2) ->
      c1 = c2 && k1 = k2 && f1 = f2 && n1 = n2)
    a b

let update_skip_ranges t entries =
  let sorted =
    List.sort_uniq
      (fun (c1, k1, f1, n1) (c2, k2, f2, n2) ->
        let d = Int.compare c1 c2 in
        if d <> 0 then d
        else
          let d = Int.compare k1 k2 in
          if d <> 0 then d
          else
            let d = Int.compare f1 f2 in
            if d <> 0 then d else Int.compare n1 n2)
      entries
  in
  if not (same_skip_sig sorted t.skip_sig) then begin
    Pair_tbl.clear t.skip_ranges;
    (* Insert in reverse so each (chunk, key) bucket holds ranges sorted
       ascending by pt_first. *)
    List.iter
      (fun (c, k, f, n) ->
        let key = (c, k) in
        let prev =
          Option.value ~default:[] (Pair_tbl.find_opt t.skip_ranges key)
        in
        Pair_tbl.replace t.skip_ranges key ((f, n) :: prev))
      (List.rev sorted);
    t.skip_sig <- sorted;
    t.ground_version <- t.ground_version + 1
  end

module Cell_tbl = Hashtbl.Make (struct
  type t = int * int

  let equal (a1, b1) (a2, b2) = a1 = a2 && b1 = b2
  let hash (a, b) = a * 73856093 lxor (b * 19349663) land max_int
end)

(* No viaduct: the labels are only placed again if there was one. *)
let build_nothing t =
  if t.vert_count > 0 || Array.length t.built_spans > 0 then
    t.version <- t.version + 1;
  t.vert_count <- 0;
  t.built_spans <- [||]

(* The road surface across a deck, from -[inner] to [inner]: the marked routes along it, a
   band each, side by side in the middle. *)
let bands ~inner ~colour routes =
  let rgb (c : Map_pack.colour) =
    (* Translucent, as on the ground. *)
    let mix a b = (a *. c.a) +. (b *. (1. -. c.a)) in
    (mix c.r colour.Map_pack.r, mix c.g colour.g, mix c.b colour.b)
  in
  let plain = (colour.Map_pack.r, colour.g, colour.b) in
  let total = List.fold_left (fun a (_, w) -> a +. w) 0. routes in
  if total <=. 0. then [ (-.inner, inner, plain) ]
  else
    let k = Float.min 1. (2. *. inner /. total) in
    let half = 0.5 *. total *. k in
    let at = ref (-.half) in
    let middle =
      List.map
        (fun (c, w) ->
          let from = !at in
          at := from +. (w *. k);
          (from, !at, rgb c))
        routes
    in
    if half >=. inner -. 1e-6 then middle
    else ((-.inner, -.half, plain) :: middle) @ [ (half, inner, plain) ]

let build t (cam : Camera.t) ~(theme : Map_theme.t) ~h0 ~ground ~style ~routes
    ~chunks =
  let dark = theme == Map_theme.Dark in
  let g_scale = Tree_layer.ground t.frame cam.cy in
  (* Gather all styled spans across the visible chunks along with their chunk
     index so we can skip only viaduct groups on the ground layer. *)
  let active = ref [] in
  t.unstyled <- [];
  List.iter
    (fun (chunk_idx, spans) ->
      List.iter
        (fun (sp : span) ->
          match style ~cls:sp.cls ~bucket:sp.bucket with
          | Some st when st.width_merc >. 0. ->
              active := (chunk_idx, sp, st) :: !active
          | _ ->
              if
                not
                  (List.exists
                     (fun (c, b) -> c = sp.cls && b = sp.bucket)
                     t.unstyled)
              then t.unstyled <- (sp.cls, sp.bucket) :: t.unstyled)
        spans)
    chunks;
  let items = Array.of_list !active in
  let m = Array.length items in
  if m = 0 then begin
    build_nothing t;
    update_skip_ranges t []
  end
  else begin
    t.ref_x <- cam.cx;
    t.ref_y <- cam.cy;
    t.built_g_scale <- g_scale;
    let built_acc = ref [] in
    (* Stitch coincident bridge endpoints (within 3.2 Mercator units) using an
       O(1) spatial hash grid so dense urban maps (thousands of bridges) stay fast. *)
    let snap_r = 3.2 *. g_scale in
    let snap_r2 = snap_r *. snap_r in
    let cell_sz = 4.0 *. g_scale in
    let inv_cell = 1. /. cell_sz in
    let grid : (int * node) list Cell_tbl.t =
      Cell_tbl.create (max 16 (2 * m))
    in
    let nodes = ref [] in
    let node_count = ref 0 in
    let find_or_add x y =
      let gx = int_of_float (Float.floor (x *. inv_cell))
      and gy = int_of_float (Float.floor (y *. inv_cell)) in
      let found = ref (-1) in
      for dy = -1 to 1 do
        if !found < 0 then
          for dx = -1 to 1 do
            if !found < 0 then
              match Cell_tbl.find_opt grid (gx + dx, gy + dy) with
              | None -> ()
              | Some bucket ->
                  let rec scan = function
                    | [] -> ()
                    | (id, nd) :: rest ->
                        let ddx = x -. nd.nx and ddy = y -. nd.ny in
                        if (ddx *. ddx) +. (ddy *. ddy) <=. snap_r2 then begin
                          nd.deg <- nd.deg + 1;
                          found := id
                        end
                        else scan rest
                  in
                  scan bucket
          done
      done;
      if !found >= 0 then !found
      else begin
        let id = !node_count in
        incr node_count;
        let nd =
          { nx = x; ny = y; deg = 1; h = 0.; abut_h = 0.; pinned = false }
        in
        nodes := (id, nd) :: !nodes;
        let prev = Option.value ~default:[] (Cell_tbl.find_opt grid (gx, gy)) in
        Cell_tbl.replace grid (gx, gy) ((id, nd) :: prev);
        id
      end
    in
    let edges =
      Array.init m (fun i ->
          let _, sp, _ = items.(i) in
          let np = Array.length sp.pts / 2 in
          let x0 = sp.pts.(0) and y0 = sp.pts.(1) in
          let x1 = sp.pts.(2 * (np - 1)) and y1 = sp.pts.((2 * (np - 1)) + 1) in
          let u = find_or_add x0 y0 and v = find_or_add x1 y1 in
          (u, v))
    in
    let num_nodes = !node_count in
    let node_arr =
      Array.make num_nodes
        { nx = 0.; ny = 0.; deg = 0; h = 0.; abut_h = 0.; pinned = false }
    in
    List.iter (fun (id, nd) -> node_arr.(id) <- nd) !nodes;
    (* Connected components of stitched bridge spans. *)
    let parent = Array.init num_nodes (fun i -> i) in
    let rec find x =
      let p = parent.(x) in
      if p = x then x
      else begin
        let r = find p in
        parent.(x) <- r;
        r
      end
    in
    for i = 0 to m - 1 do
      let u, v = edges.(i) in
      let ru = find u and rv = find v in
      if ru <> rv then parent.(ru) <- rv
    done;
    let roots = Array.init num_nodes (fun k -> find k) in
    (* Fast terrain pre-filter: sample 1 DEM point per node + one every 30 m to
       skip flat urban bridge components (relief < 6 m) before running the
       5-sample abutment search, harmonic relaxation, and dense subdivision. *)
    let comp_max_g = Array.make num_nodes Float.neg_infinity
    and comp_min_g = Array.make num_nodes Float.infinity
    and comp_len = Array.make num_nodes 0. in
    for k = 0 to num_nodes - 1 do
      let nd = node_arr.(k) in
      let g = h0 +. ground nd.nx nd.ny in
      nd.h <- g;
      nd.abut_h <- g;
      let r = roots.(k) in
      if g >. comp_max_g.(r) then comp_max_g.(r) <- g;
      if g <. comp_min_g.(r) then comp_min_g.(r) <- g
    done;
    for i = 0 to m - 1 do
      let _, sp, _ = items.(i) in
      let u, _ = edges.(i) in
      let r = roots.(u) in
      comp_len.(r) <- comp_len.(r) +. sp.length;
      let check_pt x y =
        let g = h0 +. ground x y in
        if g >. comp_max_g.(r) then comp_max_g.(r) <- g;
        if g <. comp_min_g.(r) then comp_min_g.(r) <- g
      in
      (* Along the deck itself, however it turns, close enough for a narrow gorge; no
         further once there is relief enough. *)
      let pieces =
        max 2 (int_of_float (Float.ceil (sp.length /. (30. *. g_scale))))
      in
      let step = sp.length /. float pieces in
      let next = ref step and at = ref 0. in
      let np = Array.length sp.pts / 2 in
      for k = 0 to np - 2 do
        let x0 = sp.pts.(2 * k) and y0 = sp.pts.((2 * k) + 1) in
        let x1 = sp.pts.(2 * (k + 1)) and y1 = sp.pts.((2 * (k + 1)) + 1) in
        let seg = Float.hypot (x1 -. x0) (y1 -. y0) in
        while
          !next <=. !at +. seg
          && !next <. sp.length -. (0.5 *. step)
          && comp_max_g.(r) -. comp_min_g.(r) <. 6.0
        do
          let f = (!next -. !at) /. seg in
          check_pt (x0 +. (f *. (x1 -. x0))) (y0 +. (f *. (y1 -. y0)));
          next := !next +. step
        done;
        at := !at +. seg
      done
    done;
    let min_cand_len = 20. *. g_scale in
    let comp_cand =
      Array.init num_nodes (fun r ->
          comp_len.(r) >=. min_cand_len
          && comp_max_g.(r) -. comp_min_g.(r) >=. 6.0)
    in
    let any_cand = ref false in
    for i = 0 to m - 1 do
      let u, _ = edges.(i) in
      if comp_cand.(roots.(u)) then any_cand := true
    done;
    if not !any_cand then begin
      build_nothing t;
      update_skip_ranges t []
    end
    else begin
      (* Compute exact ground abutment elevations only for candidate components. *)
      for k = 0 to num_nodes - 1 do
        if comp_cand.(roots.(k)) && node_arr.(k).deg = 1 then begin
          let nd = node_arr.(k) in
          let ha = abutment_height ~h0 ~ground nd.nx nd.ny in
          nd.abut_h <- ha;
          nd.h <- ha;
          nd.pinned <- true
        end
      done;
      (* Harmonic relaxation across interior bridge joints of candidate components. *)
      let w_sum = Array.make num_nodes 0.
      and wh_sum = Array.make num_nodes 0. in
      let cand_edges = ref [] in
      for i = 0 to m - 1 do
        let u, _ = edges.(i) in
        if comp_cand.(roots.(u)) then cand_edges := i :: !cand_edges
      done;
      let cand_edges = Array.of_list !cand_edges in
      let n_ce = Array.length cand_edges in
      for _ = 1 to 24 do
        for ci = 0 to n_ce - 1 do
          let u, v = edges.(cand_edges.(ci)) in
          w_sum.(u) <- 0.;
          wh_sum.(u) <- 0.;
          w_sum.(v) <- 0.;
          wh_sum.(v) <- 0.
        done;
        for ci = 0 to n_ce - 1 do
          let i = cand_edges.(ci) in
          let _, sp, _ = items.(i) in
          let u, v = edges.(i) in
          let w = 1. /. Float.max 1. sp.length in
          w_sum.(u) <- w_sum.(u) +. w;
          wh_sum.(u) <- wh_sum.(u) +. (w *. node_arr.(v).h);
          w_sum.(v) <- w_sum.(v) +. w;
          wh_sum.(v) <- wh_sum.(v) +. (w *. node_arr.(u).h)
        done;
        for ci = 0 to n_ce - 1 do
          let u, v = edges.(cand_edges.(ci)) in
          if (not node_arr.(u).pinned) && w_sum.(u) >. 0. then
            node_arr.(u).h <-
              Float.max node_arr.(u).abut_h (wh_sum.(u) /. w_sum.(u));
          if (not node_arr.(v).pinned) && w_sum.(v) >. 0. then
            node_arr.(v).h <-
              Float.max node_arr.(v).abut_h (wh_sum.(v) /. w_sum.(v))
        done
      done;
      (* Pass 1: subdivide candidate spans and identify genuine valley/gorge
       viaducts (sag >= 12 m across a real terrain drop, length >= 22 m). *)
      let max_step = 45. *. g_scale in
      let sub_info = Array.make m None in
      let comp_viaduct = Array.make num_nodes false in
      for ci = 0 to n_ce - 1 do
        let i = cand_edges.(ci) in
        let _, sp, _ = items.(i) in
        let u, v = edges.(i) in
        let h_start = node_arr.(u).h and h_end = node_arr.(v).h in
        let xs, ys, ds, total_len = subdivide sp.pts max_step in
        let n = Array.length xs in
        if n >= 2 && total_len >. 1.5 then begin
          let gs = Array.init n (fun k -> h0 +. ground xs.(k) ys.(k)) in
          let max_sag = ref 0. in
          for k = 0 to n - 1 do
            let frac = ds.(k) /. total_len in
            let h_lin = ((1. -. frac) *. h_start) +. (frac *. h_end) in
            let sag = h_lin -. gs.(k) in
            if sag >. !max_sag then max_sag := sag
          done;
          let real_len = total_len /. g_scale in
          let is_viaduct = !max_sag >=. 12.0 && real_len >=. 22.0 in
          sub_info.(i) <- Some (xs, ys, ds, total_len, gs, is_viaduct);
          if is_viaduct then comp_viaduct.(roots.(u)) <- true
        end
      done;
      let skip_entries = ref [] in
      for ci = 0 to n_ce - 1 do
        let i = cand_edges.(ci) in
        let chunk_idx, sp, _ = items.(i) in
        let u, _ = edges.(i) in
        if comp_viaduct.(roots.(u)) && Option.is_some sub_info.(i) then
          let key = (sp.cls lsl 16) lor sp.bucket in
          skip_entries :=
            (chunk_idx, key, sp.pt_first, sp.pt_count) :: !skip_entries
      done;
      update_skip_ranges t !skip_entries;
      if List.is_empty !skip_entries then begin
        build_nothing t
      end
      else begin
        (* Pass 2: build 3D geometry only for lifted viaduct components. *)
        let b = make_buf (max 256 (List.length !skip_entries * 512)) in
        let rx = t.ref_x and ry = t.ref_y in
        let side_col = if dark then (0.36, 0.39, 0.44) else (0.87, 0.86, 0.83)
        and under_col = if dark then (0.20, 0.22, 0.26) else (0.52, 0.54, 0.58)
        and pier_top_col =
          if dark then (0.32, 0.35, 0.40) else (0.86, 0.85, 0.82)
        and pier_bot_col =
          if dark then (0.24, 0.26, 0.31) else (0.72, 0.72, 0.70)
        and parapet_col (st : style) =
          if dark then
            ( Float.max 0.30 (st.casing.r *. 1.15),
              Float.max 0.32 (st.casing.g *. 1.15),
              Float.max 0.36 (st.casing.b *. 1.15) )
          else if st.is_rail then (0.56, 0.56, 0.58)
          else (0.72, 0.71, 0.69)
        in
        for ci = 0 to n_ce - 1 do
          let i = cand_edges.(ci) in
          let chunk_idx, sp, st = items.(i) in
          let u, v = edges.(i) in
          if comp_viaduct.(roots.(u)) then
            match sub_info.(i) with
            | None -> ()
            | Some (xs, ys, ds, total_len, gs, is_viaduct) ->
                let h_start = node_arr.(u).h and h_end = node_arr.(v).h in
                let start_abut = node_arr.(u).pinned
                and end_abut = node_arr.(v).pinned in
                let n = Array.length xs in
                let ramp_d = Float.min (18. *. g_scale) (0.25 *. total_len) in
                let hs = Array.make n 0. in
                let max_clear = ref 0. in
                for k = 0 to n - 1 do
                  let frac = ds.(k) /. total_len in
                  let h_lin = ((1. -. frac) *. h_start) +. (frac *. h_end) in
                  let rs =
                    if start_abut then smoothstep 0. ramp_d ds.(k) else 1.
                  in
                  let re =
                    if end_abut then smoothstep 0. ramp_d (total_len -. ds.(k))
                    else 1.
                  in
                  let ramp = rs *. re in
                  let min_c =
                    if is_viaduct then 0.8 *. ramp
                    else Float.min 2.4 ((1.0 *. float sp.level) +. 0.4) *. ramp
                  in
                  let h_top = Float.max h_lin (gs.(k) +. min_c) +. 0.15 in
                  hs.(k) <- h_top;
                  let cl = h_top -. gs.(k) in
                  if cl >. !max_clear then max_clear := cl
                done;
                (* Smooth vertex right-vectors (with clamped miter at bends). *)
                let seg_dx = Array.make (n - 1) 1.
                and seg_dy = Array.make (n - 1) 0. in
                for k = 0 to n - 2 do
                  let dx = xs.(k + 1) -. xs.(k) and dy = ys.(k + 1) -. ys.(k) in
                  let l = Float.hypot dx dy in
                  if l >. 1e-5 then begin
                    seg_dx.(k) <- dx /. l;
                    seg_dy.(k) <- dy /. l
                  end
                  else if k > 0 then begin
                    seg_dx.(k) <- seg_dx.(k - 1);
                    seg_dy.(k) <- seg_dy.(k - 1)
                  end
                done;
                let rxs = Array.make n 0. and rys = Array.make n 0. in
                for k = 0 to n - 1 do
                  if k = 0 then begin
                    rxs.(0) <- seg_dy.(0);
                    rys.(0) <- -.seg_dx.(0)
                  end
                  else if k = n - 1 then begin
                    rxs.(k) <- seg_dy.(n - 2);
                    rys.(k) <- -.seg_dx.(n - 2)
                  end
                  else begin
                    let rx0 = seg_dy.(k - 1) and ry0 = -.seg_dx.(k - 1) in
                    let rx1 = seg_dy.(k) and ry1 = -.seg_dx.(k) in
                    let mx = rx0 +. rx1 and my = ry0 +. ry1 in
                    let ml = Float.hypot mx my in
                    if ml >. 1e-4 then begin
                      let ux = mx /. ml and uy = my /. ml in
                      let proj = Float.max 0.7 ((ux *. rx0) +. (uy *. ry0)) in
                      let s = Float.min 1.35 (1. /. proj) in
                      rxs.(k) <- ux *. s;
                      rys.(k) <- uy *. s
                    end
                    else begin
                      rxs.(k) <- rx0;
                      rys.(k) <- ry0
                    end
                  end
                done;
                let half_w = 0.5 *. st.width_merc in
                built_acc :=
                  {
                    b_min_x = sp.min_x;
                    b_min_y = sp.min_y;
                    b_max_x = sp.max_x;
                    b_max_y = sp.max_y;
                    b_half_w = half_w;
                    b_xs = xs;
                    b_ys = ys;
                    b_hs = hs;
                    b_dx = seg_dx;
                    b_dy = seg_dy;
                  }
                  :: !built_acc;
                let real_len = total_len /. g_scale in
                let deck_w_m = st.width_merc /. g_scale in
                let inner_w = 0.84 *. half_w in
                let under_w = 0.88 *. half_w in
                let thick_raw =
                  Float.max 1.1
                    (Float.min 5.5
                       (Float.min (0.045 *. real_len)
                          ((0.025 *. !max_clear) +. 1.3)))
                in
                let thick =
                  if is_viaduct then Float.max 1.2 thick_raw
                  else
                    Float.max 0.65
                      (Float.min (Float.max 0.9 (0.38 *. deck_w_m)) thick_raw)
                in
                let parapet_h =
                  if is_viaduct then Float.min 0.65 ((0.14 *. deck_w_m) +. 0.25)
                  else Float.min 0.45 (0.15 *. deck_w_m)
                in
                let surface =
                  bands ~inner:inner_w ~colour:st.inline
                    (routes ~chunk:chunk_idx sp)
                in
                let para_c = parapet_col st in
                (* Emit watertight road deck, solid parapets (top + inner + outer
               walls), concrete girder walls, and underside. *)
                for k = 0 to n - 2 do
                  let x0 = xs.(k) -. rx and y0 = ys.(k) -. ry and z0 = hs.(k) in
                  let x1 = xs.(k + 1) -. rx
                  and y1 = ys.(k + 1) -. ry
                  and z1 = hs.(k + 1) in
                  let rx0 = rxs.(k) and ry0 = rys.(k) in
                  let rx1 = rxs.(k + 1) and ry1 = rys.(k + 1) in
                  let pt0 off dz =
                    (x0 +. (off *. rx0), y0 +. (off *. ry0), z0 +. dz)
                  and pt1 off dz =
                    (x1 +. (off *. rx1), y1 +. (off *. ry1), z1 +. dz)
                  in
                  let sx = seg_dy.(k) and sy = -.seg_dx.(k) in
                  (* Inner road surface *)
                  List.iter
                    (fun (l, r, colour) ->
                      push_quad b (pt0 l 0.) (pt0 r 0.) (pt1 r 0.) (pt1 l 0.)
                        (0., 0., 1.) colour)
                    surface;
                  (* Left & right parapet top strips *)
                  push_quad b (pt0 (-.half_w) parapet_h)
                    (pt0 (-.inner_w) parapet_h)
                    (pt1 (-.inner_w) parapet_h)
                    (pt1 (-.half_w) parapet_h) (0., 0., 1.) para_c;
                  push_quad b (pt0 inner_w parapet_h) (pt0 half_w parapet_h)
                    (pt1 half_w parapet_h) (pt1 inner_w parapet_h) (0., 0., 1.)
                    para_c;
                  (* Left & right parapet INNER vertical walls (keeps parapet solid
                 from side views, no air gap above the road!) *)
                  push_quad b
                    (pt0 (-.inner_w) parapet_h)
                    (pt0 (-.inner_w) 0.) (pt1 (-.inner_w) 0.)
                    (pt1 (-.inner_w) parapet_h)
                    (norm3 sx sy 0.1) para_c;
                  push_quad b (pt0 inner_w 0.) (pt0 inner_w parapet_h)
                    (pt1 inner_w parapet_h) (pt1 inner_w 0.)
                    (norm3 (-.sx) (-.sy) 0.1) para_c;
                  (* Left & right outer concrete girder walls *)
                  let nl = norm3 (-.sx) (-.sy) (-0.12)
                  and nr = norm3 sx sy (-0.12) in
                  push_quad b (pt0 (-.half_w) parapet_h)
                    (pt1 (-.half_w) parapet_h)
                    (pt1 (-.under_w) (-.thick))
                    (pt0 (-.under_w) (-.thick))
                    nl side_col;
                  push_quad b (pt0 half_w parapet_h) (pt0 under_w (-.thick))
                    (pt1 under_w (-.thick)) (pt1 half_w parapet_h) nr side_col;
                  (* Deck underside *)
                  push_quad b
                    (pt0 (-.under_w) (-.thick))
                    (pt1 (-.under_w) (-.thick))
                    (pt1 under_w (-.thick)) (pt0 under_w (-.thick))
                    (0., 0., -1.) under_col
                done;
                (* End caps (tucked down into the rock slope at ground abutments). *)
                let cap k sign =
                  let x = xs.(k) -. rx and y = ys.(k) -. ry and z = hs.(k) in
                  let rxi = rxs.(k) and ryi = rys.(k) in
                  let dx = seg_dx.(if k = 0 then 0 else n - 2) *. sign
                  and dy = seg_dy.(if k = 0 then 0 else n - 2) *. sign in
                  let depth =
                    if (k = 0 && start_abut) || (k = n - 1 && end_abut) then
                      thick +. 6.
                    else thick
                  in
                  push_quad b
                    (x -. (half_w *. rxi), y -. (half_w *. ryi), z +. parapet_h)
                    (x +. (half_w *. rxi), y +. (half_w *. ryi), z +. parapet_h)
                    (x +. (under_w *. rxi), y +. (under_w *. ryi), z -. depth)
                    (x -. (under_w *. rxi), y -. (under_w *. ryi), z -. depth)
                    (norm3 dx dy 0.) side_col
                in
                cap 0 (-1.);
                cap (n - 1) 1.;
                (* Tapered concrete piers only for multi-span viaducts (length >=
               95 m and clearance >= 14 m); short gorge bridges stay single-span
               without blocking the stream below. *)
                if is_viaduct && real_len >=. 95.0 && !max_clear >=. 14.0 then begin
                  let spacing_m =
                    Float.max 55. (Float.min 320. (1.15 *. !max_clear))
                  in
                  let n_spans =
                    int_of_float (Float.round (real_len /. spacing_m))
                  in
                  if n_spans >= 2 then begin
                    let seg_idx = ref 0 in
                    for p = 1 to n_spans - 1 do
                      let target_d = total_len *. float p /. float n_spans in
                      while !seg_idx < n - 2 && ds.(!seg_idx + 1) <. target_d do
                        incr seg_idx
                      done;
                      let k = !seg_idx in
                      let seg_len = Float.max 1e-4 (ds.(k + 1) -. ds.(k)) in
                      let f =
                        Float.max 0.
                          (Float.min 1. ((target_d -. ds.(k)) /. seg_len))
                      in
                      let px = xs.(k) +. (f *. (xs.(k + 1) -. xs.(k)))
                      and py = ys.(k) +. (f *. (ys.(k + 1) -. ys.(k))) in
                      let h_deck = hs.(k) +. (f *. (hs.(k + 1) -. hs.(k))) in
                      let g_pier = h0 +. ground px py in
                      let clear = h_deck -. g_pier in
                      if clear >=. 10.0 then begin
                        let z_top = h_deck -. thick +. 0.6 in
                        let z_bot = g_pier -. 14.0 in
                        let pier_h = Float.max 1. (z_top -. g_pier) in
                        let dx = seg_dx.(k) and dy = seg_dy.(k) in
                        let rx_dir = dy and ry_dir = -.dx in
                        let pw_top =
                          Float.max (0.68 *. half_w) (2.5 *. g_scale)
                        in
                        let pw_bot =
                          Float.min
                            ((1.25 *. half_w) +. (4. *. g_scale))
                            (pw_top *. (1. +. (0.0022 *. pier_h)))
                        in
                        let pt_top =
                          Float.max (0.30 *. half_w)
                            (Float.min (5.5 *. g_scale)
                               ((2.2 *. g_scale) +. (0.012 *. pier_h *. g_scale)))
                        in
                        let pt_bot = pt_top *. (1. +. (0.0035 *. pier_h)) in
                        emit_pier b ~rx ~ry ~px ~py ~dx ~dy ~rx_dir ~ry_dir
                          ~z_top ~z_bot ~pw_top ~pw_bot ~pt_top ~pt_bot
                          ~col_top:pier_top_col ~col_bot:pier_bot_col
                      end
                    done
                  end
                end
        done;
        let gl = t.gl in
        let floats = b.len in
        if floats > 0 then begin
          let arr =
            Gl.typed_array Typed_array.Float32
              (Bigarray.Array1.sub b.data 0 floats)
          in
          gl##bindBuffer gl##._ARRAY_BUFFER_ t.vbo;
          gl##bufferData gl##._ARRAY_BUFFER_ arr gl##._DYNAMIC_DRAW_
        end;
        t.vert_count <- floats / 9;
        t.built_spans <- Array.of_list !built_acc;
        t.version <- t.version + 1
      end
    end
  end

let version t = t.version
let ground_version t = t.ground_version

let skip_ground_ranges t ~chunk ~key =
  match Pair_tbl.find_opt t.skip_ranges (chunk, key) with
  | Some rs -> rs
  | None -> []

let seg_hits_box ~ax ~ay ~bx ~by ~x0 ~y0 ~x1 ~y1 =
  let dx = bx -. ax and dy = by -. ay in
  let t0 = ref 0. and t1 = ref 1. in
  let clip p q =
    if Float.abs p <. 1e-9 then q >=. 0.
    else
      let r = q /. p in
      if p <. 0. then
        begin if r >. !t1 then false
        else begin
          if r >. !t0 then t0 := r;
          true
        end
        end
      else if r <. !t0 then false
      else begin
        if r <. !t1 then t1 := r;
        true
      end
  in
  clip (-.dx) (ax -. x0)
  && clip dx (x1 -. ax)
  && clip (-.dy) (ay -. y0)
  && clip dy (y1 -. ay)

let skip_ground_deck t ~min_x ~min_y ~max_x ~max_y =
  let spans = t.built_spans in
  let n = Array.length spans in
  let rec loop i =
    if i >= n then false
    else
      let s = Array.unsafe_get spans i in
      let pad = s.b_half_w +. (10. *. t.built_g_scale) in
      if
        max_x >=. s.b_min_x -. pad
        && min_x <=. s.b_max_x +. pad
        && max_y >=. s.b_min_y -. pad
        && min_y <=. s.b_max_y +. pad
      then
        let x0 = min_x -. pad
        and y0 = min_y -. pad
        and x1 = max_x +. pad
        and y1 = max_y +. pad in
        let xs = s.b_xs and ys = s.b_ys in
        let segs = Array.length xs - 1 in
        let rec seg k =
          if k >= segs then false
          else if
            seg_hits_box ~ax:xs.(k) ~ay:ys.(k)
              ~bx:xs.(k + 1)
              ~by:ys.(k + 1)
              ~x0 ~y0 ~x1 ~y1
          then true
          else seg (k + 1)
        in
        if seg 0 then true else loop (i + 1)
      else loop (i + 1)
  in
  loop 0

let deck_height_at t ~x ~y ~tx ~ty =
  let spans = t.built_spans in
  let n_spans = Array.length spans in
  if n_spans = 0 then None
  else begin
    let best = ref Float.neg_infinity in
    let pad_min = 12. *. t.built_g_scale in
    for i = 0 to n_spans - 1 do
      let s = Array.unsafe_get spans i in
      let tol = Float.max (s.b_half_w +. (4. *. t.built_g_scale)) pad_min in
      if
        x >=. s.b_min_x -. tol
        && x <=. s.b_max_x +. tol
        && y >=. s.b_min_y -. tol
        && y <=. s.b_max_y +. tol
      then begin
        let tol2 = tol *. tol in
        let xs = s.b_xs and ys = s.b_ys and hs = s.b_hs in
        let dxs = s.b_dx and dys = s.b_dy in
        let segs = Array.length dxs in
        for k = 0 to segs - 1 do
          let dx = dxs.(k) and dy = dys.(k) in
          if Float.abs ((tx *. dx) +. (ty *. dy)) >=. 0.72 then begin
            let x0 = xs.(k) and y0 = ys.(k) in
            let vx = xs.(k + 1) -. x0 and vy = ys.(k + 1) -. y0 in
            let l2 = (vx *. vx) +. (vy *. vy) in
            if l2 >. 1e-6 then begin
              let wx = x -. x0 and wy = y -. y0 in
              let f =
                Float.max 0. (Float.min 1. (((wx *. vx) +. (wy *. vy)) /. l2))
              in
              let px = x0 +. (f *. vx) and py = y0 +. (f *. vy) in
              let rx = x -. px and ry = y -. py in
              if (rx *. rx) +. (ry *. ry) <=. tol2 then begin
                let h = hs.(k) +. (f *. (hs.(k + 1) -. hs.(k))) in
                if h >. !best then best := h
              end
            end
          end
        done
      end
    done;
    if Float.is_finite !best then Some (!best +. 0.9) else None
  end

let prepare ?(fast = false) t (cam : Camera.t) ~(theme : Map_theme.t) ~h0
    ~ground ~ground_stamp ~style ~routes ~routes_shown ~chunks =
  t.stale <- false;
  if cam.zoom <. from_zoom then
    begin if t.vert_count > 0 || not (List.is_empty t.skip_sig) then begin
      build_nothing t;
      t.cached <- None;
      update_skip_ranges t []
    end
    end
  else begin
    let key =
      {
        chunk_ids = List.map fst chunks;
        ground_stamp;
        zoom_q = int_of_float (Float.round (cam.zoom *. 5.));
        theme;
        routes_shown;
      }
    in
    let same =
      match t.cached with
      | Some c ->
          c.ground_stamp = key.ground_stamp
          && (if t.vert_count > 0 then
                c.zoom_q = key.zoom_q && c.theme == key.theme
                && c.routes_shown = key.routes_shown
              else
                (* Without a viaduct, only one of a class not drawn yet can come. *)
                (c.zoom_q = key.zoom_q && c.theme == key.theme)
                || List.for_all
                     (fun (cls, bucket) ->
                       match style ~cls ~bucket with
                       | Some (st : style) -> st.width_merc <=. 0.
                       | None -> true)
                     t.unstyled)
          && List.equal Int.equal c.chunk_ids key.chunk_ids
      | None -> false
    in
    if not same then
      if Option.is_some t.cached && not (Rebuild.due t.rebuild ~fast) then
        t.stale <- true
      else begin
        Rebuild.run t.rebuild (fun () ->
            build t cam ~theme ~h0 ~ground ~style ~routes ~chunks);
        t.cached <- Some key
      end
  end

let stale t = t.stale

let draw_3d ?(fast = false) t (cam : Camera.t) ~tilt ~(theme : Map_theme.t) ~h0
    ~ground ~ground_stamp ~style ~routes ~routes_shown ~chunks =
  if cam.zoom <. from_zoom then (0, 0)
  else begin
    prepare ~fast t cam ~theme ~h0 ~ground ~ground_stamp ~style ~routes
      ~routes_shown ~chunks;
    if t.vert_count = 0 then (0, 0)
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
      let lx, ly = Camera.unturn cam (-0.5) 0.58 in
      gl##uniform3f pr.u_light (Js.float lx) (Js.float ly) (Js.float 0.643);
      let dark = theme == Map_theme.Dark in
      gl##uniform1f pr.u_dark (Js.float (if dark then 1. else 0.));
      let eye_d = 0.75 *. cam.height in
      let px_per_metre = g *. Camera.pixels_per_unit cam in
      let haze_dist = Float.max (14_000. *. px_per_metre) (2.4 *. eye_d) in
      let hz_r, hz_g, hz_b =
        if dark then (0.09, 0.11, 0.15) else (0.80, 0.87, 0.93)
      in
      gl##uniform3f pr.u_haze (Js.float hz_r) (Js.float hz_g) (Js.float hz_b);
      gl##uniform2f pr.u_haze_d (Js.float eye_d) (Js.float (1. /. haze_dist));
      gl##enable gl##._DEPTH_TEST_;
      gl##depthMask Js._true;
      gl##depthFunc gl##._LESS;
      gl##enable gl##._CULL_FACE_;
      gl##cullFace gl##._BACK;
      gl##disable gl##._BLEND;
      gl##bindVertexArray t.vao;
      gl##drawArrays gl##._TRIANGLES 0 t.vert_count;
      gl##bindVertexArray_ Js.null;
      gl##disable gl##._CULL_FACE_;
      gl##disable gl##._DEPTH_TEST_;
      gl##enable gl##._BLEND;
      (1, t.vert_count / 3)
    end
  end
