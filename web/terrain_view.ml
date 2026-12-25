open Js_of_ocaml

(* The map seen from above is drawn several times, as pictures laid on the ground: near the
   centre, around it at half the resolution, afar from the zoom below, and when the view
   goes further, twice as far as the horizon, each a few times wider than the last. *)

type contents = { chunks : int list; tiles : Relief.shown list }

(* What was not there before. What has gone is no matter: the picture still has it. *)
let news now before =
  List.exists (fun i -> not (List.exists (Int.equal i) before.chunks)) now.chunks
  || List.exists
       (fun i -> not (List.exists (Relief.same_shown i) before.tiles))
       now.tiles

type target = {
  tex : WebGL.texture Js.t;
  tw : int;
  th : int;
  mutable drawn : (Camera.t * int) option;
      (** The view from above, and the version of what it shows. *)
  mutable contents : contents;
  mutable kinds : WebGL.texture Js.t option;
      (** What the ground is made of, half as wide, for the steep sides. *)
  mutable slopes : WebGL.texture Js.t option;  (** {!draw_slopes} *)
  mutable interval : float;
      (** Between its contour lines, that are left for {!draw} on the steep sides. *)
}

type t = {
  gl : Gl.ctx;
  program : WebGL.program Js.t;
  vao : WebGL2.vertexArrayObject Js.t;
  meshes : (WebGL.buffer Js.t * int) array;
      (** Whole, then with the hole of the square inside, at its four places. *)
  heights : WebGL.texture Js.t;
  heights_fbo : WebGL.framebuffer Js.t;
  slopes_fbo : WebGL.framebuffer Js.t;
  no_slopes : WebGL.texture Js.t;
  no_kinds : WebGL.texture Js.t;
  mutable pictures : target array;
  mutable turn : int;
  height_views : Camera.t option array;
      (** North up; of the layers, of the pictures from the third. *)
  waiting : float array;  (** Since when each waits for its heights, or [nan]. *)
  mutable cell : float;
  stamps : int array;  (** Of what each layer of the heights shows. *)
  mutable last : Camera.t option;
  mutable moved : float;  (** When the view did last. *)
  drawn_h0 : float array;  (** Of the heights, drawn with their picture. *)
  anisotropy : (int * float) option;
}

(* The mesh is fixed to the ground, as the points where the heights are: moving with the
   view, it would meet other points of the ridges at every frame, that would tremble. It
   is made of squares of [cells] cells a side around each other, each of cells twice as
   large; near its edge, a square takes the shape of the next one. *)
let cells = 96
let squares = 7 (* Two more for each picture further. *)
let heights_size = 1024

(* The units before are those of the map, some of them bound once. *)
let first_unit = Perspective.unit_ + 1
let slopes_unit = first_unit + 7

let vertex =
  "#version 300 es\n" ^ Perspective.glsl
  ^ Printf.sprintf
      {|
uniform vec4 u_square; // its centre from that of the view, its middle; east, north, CSS pixels
uniform float u_cell;
uniform vec2 u_rot;    // cosine and sine of the bearing
uniform vec4 u_far;    // of the view from above: half sizes, ordinate
out vec2 v_at;         // CSS pixels from the centre of the view
out float v_away;
out highp float v_height;
void main() {
  ivec2 i = ivec2(gl_VertexID %% %d, gl_VertexID / %d);
  vec2 g = u_square.xy + vec2(i - %d) * u_cell;
  vec2 r = abs(g - u_square.zw) / (%d.0 * u_cell);
  g -= vec2(i & 1) * u_cell * smoothstep(0.70, 0.92, max(r.x, r.y));
  v_at = vec2(g.x * u_rot.x - g.y * u_rot.y, g.x * u_rot.y + g.y * u_rot.x);
  vec2 p = vec2(v_at.x, v_at.y - u_far.z) / u_far.xy;
  v_height = ground(p);
  gl_Position = u_tilt * vec4(p, v_height, 1.0);
  v_away = gl_Position.w;
}
|}
      (cells + 1) (cells + 1) (cells / 2) (cells / 2)

(* A contour line of the pictures would go up and down with the triangles of a steep side,
   where the least error of place is a large one of height. There, the lines are those of
   the heights of the mesh itself. Not where the ground is less steep: the heights are
   too coarse for it. *)
let fragment =
  {|#version 300 es
precision highp float;
uniform sampler2D u_near;
uniform sampler2D u_middle;
uniform sampler2D u_afar;
uniform sampler2D u_far1;
uniform sampler2D u_far2;
uniform int u_count;
uniform vec3 u_views[10];  // to the clip space of each picture
uniform highp sampler2D u_slopes[5]; // the way down, east and north, in each picture
uniform vec2 u_shade;     // height of the centre, contrast
uniform vec2 u_turn;      // cosine and sine of the bearing
uniform vec4 u_haze;      // colour, distance it takes
uniform vec4 u_lines[3];   // of the first pictures: interval, phases, pixels of the view for one
uniform vec4 u_line;       // CSS pixels for a metre, their device pixels, distance of the eye, dark
in vec2 v_at;
in float v_away;
in highp float v_height;
out vec4 o_colour;
uniform sampler2D u_kinds1;       // what the ground is made of, in the second and third pictures
uniform sampler2D u_kinds2;
uniform vec4 u_textures;          // of the woods and the rock, of the scree; whether there
uniform highp vec4 u_paper;       // its place at the centre, east, north and up; units for a pixel
uniform highp vec4 u_paper_at;    // units for a metre up; levels above the coarsest; rotation
|} ^ Relief.light_glsl ^ Relief.shade_glsl ^ Relief.cliffs_glsl ^ Chunk_renderer.noise_glsl ^ {|
// The grain of the paper laid on a steep side: along it, and up.
float paper(vec2 q, float level, vec3 kinds) {
  float n = floor(level), t = level - n;
  q *= exp2(n);
  float mid = noiseGrid(q * 2.0, 0, false) - 0.5;
  float a = 0.70 * (noiseGrid(q, 0, false) - 0.5) + 0.30 * mid;
  float b = 0.70 * mid + 0.30 * (noiseGrid(q * 4.0, 0, false) - 0.5);
  float g = 0.068 * mix(a, b, t);
  // The textures of the pictures: rock, woods, scree
  vec3 much = kinds * u_textures.xxy;
  float over = 0.0;
  if (much.r > 0.01) over += much.r * mix(landcover(q, a, 3.0), landcover(q * 2.0, b, 3.0), t);
  if (much.g > 0.01) over += much.g * mix(landcover(q, a, 2.0), landcover(q * 2.0, b, 2.0), t);
  if (much.b > 0.01) over += much.b * mix(landcover(q, a, 4.0), landcover(q * 2.0, b, 4.0), t);
  return g + over * (u_line.w > 0.0 ? 0.6 : 1.0);
}
float side(vec2 slope, vec3 kinds) {
  vec2 r = u_paper_at.zw;
  mat2 back = mat2(r.x, -r.y, r.y, r.x);
  vec3 q = vec3(back * v_at * u_paper.w, v_height * u_paper_at.x) + u_paper.xyz;
  vec2 s = back * slope;
  float m = max(abs(s.x), abs(s.y));
  s /= max(m, 1e-9);
  float east = smoothstep(0.35, 0.65, s.x * s.x / dot(s, s));
  // As fine on the screen near and far
  float level = clamp(u_paper_at.y + log2(u_line.z / v_away), 0.0, 7.0);
  float g = 0.0;
  if (east > 0.0) g += east * paper(q.yz, level, kinds);
  if (east < 1.0) g += (1.0 - east) * paper(q.xz, level, kinds);
  // Not where it is seen edge-on
  vec3 wide = fwidth(q) * exp2(level);
  return g * (1.0 - smoothstep(1.0, 2.0, max(max(wide.x, wide.y), wide.z)));
}
float line(float interval, float phase, float grad, float width, vec2 crowded) {
  float density = grad * u_line.y / interval;
  float fade = 1.0 - smoothstep(crowded.x, crowded.y, density);
  float from = abs(fract(phase + v_height / interval + 0.5) - 0.5) * interval;
  float radius = 0.5 * width * u_line.y;
  return fade * (1.0 - smoothstep(radius - 0.5, radius + 0.5, from / max(grad, 1e-7)));
}
// As in the relief
float lines(vec4 l, float grad) {
  if (l.x <= 0.0) return 0.0;
  float wide = l.w * min(1.5, u_line.z / v_away);
  float major = line(5.0 * l.x, l.z, grad, 1.25 * wide, vec2(1.0 / 6.0, 1.0 / 3.0));
  float minor = line(l.x, l.y, grad, 0.80 * wide, vec2(1.0 / 8.0, 1.0 / 4.0));
  return major * 0.44 + (1.0 - major) * minor * 0.28;
}
vec2 ax, ay;     // from this pixel to the next ones
vec2 down;
vec3 sum;        // what is seen, and what is left for the next pictures
float left;
float look(sampler2D s, highp sampler2D slopes, vec3 vx, vec3 vy) {
  if (left <= 0.0) return 0.0;
  vec3 at = vec3(v_at, 1.0);
  vec2 q = vec2(dot(at, vx), dot(at, vy));
  vec2 e = abs(q);
  float inside = 1.0 - smoothstep(0.90, 0.98, max(e.x, e.y));
  if (inside > 0.0) {
    vec2 dx = 0.5 * vec2(dot(ax, vx.xy), dot(ax, vy.xy));
    vec2 dy = 0.5 * vec2(dot(ay, vx.xy), dot(ay, vy.xy));
    sum += left * inside * textureGrad(s, 0.5 + 0.5 * q, dx, dy).rgb;
    down += left * inside * textureGrad(slopes, 0.5 + 0.5 * q, dx, dy).rg;
    left *= 1.0 - inside;
  }
  return inside;
}
void main() {
  ax = dFdx(v_at);
  ay = dFdy(v_at);
  vec2 dh = vec2(dFdx(v_height), dFdy(v_height));
  sum = vec3(0.0);
  down = vec2(0.0);
  left = 1.0;
  float a = look(u_near, u_slopes[0], u_views[0], u_views[1]);
  float b = look(u_middle, u_slopes[1], u_views[2], u_views[3]);
  float c = look(u_afar, u_slopes[2], u_views[4], u_views[5]);
  if (u_count >= 4) look(u_far1, u_slopes[3], u_views[6], u_views[7]);
  if (u_count >= 5) look(u_far2, u_slopes[4], u_views[8], u_views[9]);
  // None around what is looked at.
  float haze = 1.0 - exp(-pow(max(0.0, v_away - u_line.z) / u_haze.w, 1.3));
  float seen = 1.0 - left;
  if (seen <= 0.0) discard;
  vec3 colour = sum / seen;
  // Without its shade, the ground is pale, or dark on a dark map: what is not is a line.
  // It is not shaded as much, or a path would be lost.
  float level = dot(colour, vec3(0.30, 0.59, 0.11));
  float ink = u_line.w > 0.0 ? smoothstep(0.42, 0.58, level) : 1.0 - smoothstep(0.55, 0.74, level);
  // The slope, from what changes to the next pixels.
  float det = ax.x * ay.y - ax.y * ay.x;
  vec2 slope = abs(det) < 1e-9 ? vec2(0.0)
    : vec2(dh.x * ay.y - dh.y * ax.y, dh.y * ax.x - dh.x * ay.x)
      * (u_line.x / det);
  float steep = cliffs(length(slope));
  float upright = sides(length(slope)) * max(max(a, b), c);
  float grain = 0.0;
  if (upright > 0.0) {
    vec3 at = vec3(v_at, 1.0);
    vec3 k1 = u_textures.z > 0.0
      ? u_textures.z * textureLod(u_kinds1,
          0.5 + 0.5 * vec2(dot(at, u_views[2]), dot(at, u_views[3])), 0.0).rgb
      : vec3(0.0);
    vec3 k2 = u_textures.w > 0.0
      ? u_textures.w * textureLod(u_kinds2,
          0.5 + 0.5 * vec2(dot(at, u_views[4]), dot(at, u_views[5])), 0.0).rgb
      : vec3(0.0);
    grain = upright * side(slope, mix(c * k2, k1, b));
  }
  // The light stays at the top left of the screen, however old the pictures.
  down /= seen;
  down = vec2(down.x * u_turn.x - down.y * u_turn.y, down.x * u_turn.y + down.y * u_turn.x);
  float light;
  vec4 lit = shade(normalize(vec3(down, 1.0)), u_shade.x + v_height, u_shade.y, light);
  lit *= 1.0 - 0.85 * ink;
  colour = lit.rgb + (1.0 - lit.a) * colour + grain;
  if (steep > 0.0) {
    float grad = length(dh);
    float l = 0.0;
    if (a > 0.0) l += a * lines(u_lines[0], grad);
    if (a < 1.0 && b > 0.0) l += (1.0 - a) * b * lines(u_lines[1], grad);
    if ((1.0 - a) * (1.0 - b) * c > 0.0) l += (1.0 - a) * (1.0 - b) * c * lines(u_lines[2], grad);
    l *= steep;
    if (u_line.w > 0.0) light = abs(light);
    colour = mix(colour, line_ink * (1.0 + 0.7 * light), l);
  }
  o_colour = vec4(mix(u_haze.rgb, colour, (1.0 - haze) * seen), 1.0);
}
|}

let create (gl : Gl.ctx) =
  match Js.Opt.to_option (gl##getExtension (Js.string "EXT_color_buffer_float")) with
  | None -> None
  | Some _ -> (
      try
        let program = Gl.program gl ~name:"terrain view" ~vertex ~fragment in
        let vao = gl##createVertexArray in
        gl##bindVertexArray vao;
        let mesh hole =
          let l = ref [] and n = ref 0 in
          let q = cells / 4 in
          for j = cells - 1 downto 0 do
            for i = cells - 1 downto 0 do
              let inside =
                match hole with
                | None -> false
                | Some (x, y) ->
                    i >= q + x && i < (3 * q) + x && j >= q + y && j < (3 * q) + y
              in
              if not inside then begin
                let a = (j * (cells + 1)) + i in
                let b = a + cells + 1 in
                l := a :: (a + 1) :: b :: b :: (a + 1) :: (b + 1) :: !l;
                n := !n + 6
              end
            done
          done;
          let index = new%js Typed_array.uint16Array !n in
          List.iteri (fun k v -> Typed_array.set index k v) !l;
          let buf = gl##createBuffer in
          gl##bindBuffer gl##._ELEMENT_ARRAY_BUFFER_ buf;
          gl##bufferData gl##._ELEMENT_ARRAY_BUFFER_ index gl##._STATIC_DRAW_;
          (buf, !n)
        in
        let meshes =
          Array.map mesh
            [| None; Some (0, 0); Some (1, 0); Some (0, 1); Some (1, 1) |]
        in
        gl##bindVertexArray_ Js.null;
        let heights = gl##createTexture in
        gl##activeTexture gl##._TEXTURE0;
        let target = gl##._TEXTURE_2D_ARRAY_ in
        gl##bindTexture target heights;
        let set k v = gl##texParameteri target k v in
        set gl##._TEXTURE_MIN_FILTER_ gl##._LINEAR;
        set gl##._TEXTURE_MAG_FILTER_ gl##._LINEAR;
        set gl##._TEXTURE_WRAP_S_ gl##._CLAMP_TO_EDGE_;
        set gl##._TEXTURE_WRAP_T_ gl##._CLAMP_TO_EDGE_;
        let rg16f = Js.Unsafe.get gl (Js.string "RG16F") in
        gl##texStorage3D target 1 rg16f heights_size heights_size 4;
        let heights_fbo = gl##createFramebuffer in
        gl##bindFramebuffer gl##._FRAMEBUFFER heights_fbo;
        gl##framebufferTextureLayer gl##._FRAMEBUFFER gl##._COLOR_ATTACHMENT0_
          heights 0 0;
        let ok =
          gl##checkFramebufferStatus gl##._FRAMEBUFFER
          == gl##._FRAMEBUFFER_COMPLETE_
        in
        gl##bindFramebuffer_ gl##._FRAMEBUFFER Js.null;
        if not ok then failwith "no target for the heights";
        let slopes_fbo = gl##createFramebuffer in
        let blank fmt =
          let tex = gl##createTexture in
          gl##bindTexture gl##._TEXTURE_2D_ tex;
          let set k v = gl##texParameteri gl##._TEXTURE_2D_ k v in
          set gl##._TEXTURE_MIN_FILTER_ gl##._NEAREST;
          set gl##._TEXTURE_MAG_FILTER_ gl##._NEAREST;
          set gl##._TEXTURE_WRAP_S_ gl##._CLAMP_TO_EDGE_;
          set gl##._TEXTURE_WRAP_T_ gl##._CLAMP_TO_EDGE_;
          gl##texStorage2D gl##._TEXTURE_2D_ 1 fmt 1 1;
          gl##bindFramebuffer gl##._FRAMEBUFFER slopes_fbo;
          gl##framebufferTexture2D gl##._FRAMEBUFFER gl##._COLOR_ATTACHMENT0_
            gl##._TEXTURE_2D_ tex 0;
          gl##viewport 0 0 1 1;
          gl##clearColor (Js.float 0.) (Js.float 0.) (Js.float 0.) (Js.float 1.);
          gl##clear gl##._COLOR_BUFFER_BIT_;
          gl##bindFramebuffer_ gl##._FRAMEBUFFER Js.null;
          tex
        in
        let no_slopes = blank rg16f in
        let no_kinds = blank gl##._RGBA8_ in
        let anisotropy =
          Js.Opt.to_option
            (gl##getExtension (Js.string "EXT_texture_filter_anisotropic"))
          |> Option.map (fun e ->
              ( (Js.Unsafe.get e (Js.string "TEXTURE_MAX_ANISOTROPY_EXT") : int),
                8. ))
        in
        Some
          { gl; program; vao; meshes; heights; heights_fbo; slopes_fbo; no_slopes; no_kinds; pictures = [||]; turn = 0; height_views = Array.make 4 None; cell = 0.; drawn_h0 = Array.make 4 0.; stamps = Array.make 4 (-1); last = None; moved = 0.; waiting = Array.make 5 Float.nan; anisotropy }
      with Failure e ->
        Gl.report e;
        None)

(* ---- The three views ---- *)

type views = {
  pictures : Camera.t array;
  (* Half sizes and ordinate of the centre, CSS pixels at the zoom of the view. *)
  middle_box : float * float * float;
  afar_box : float * float * float;
}

(* How many are needed, the lowest ground being perhaps so many pixels below the
   centre. *)
let count (cam : Camera.t) ~below =
  let s = Camera.pixels_per_unit cam in
  let most =
    List.fold_left
      (fun m p ->
        let x, y = Camera.on_plane cam (-.below) p in
        let x, y = Camera.turn cam ((x -. cam.cx) *. s) ((y -. cam.cy) *. s) in
        Float.max m
          (Float.max (y /. (2.6 *. cam.height))
             (Float.abs x /. (1.8 *. cam.width))))
      0.
      [ (0., 0.); (cam.width, 0.) ]
  in
  (* One more than needed, there already when the map is zoomed out. *)
  if cam.zoom <. 7. then 3
  else if most <=. 4. || cam.zoom <. 9. then 4
  else 5

let views (cam : Camera.t) ~below =
  let w = cam.width and h = cam.height in
  let s = Camera.pixels_per_unit cam in
  let flat ~up ~size ~dzoom =
    let ex, ny = Camera.unturn cam 0. (up /. s) in
    let c =
      {
        cam with
        cx = cam.cx +. ex;
        cy = cam.cy +. ny;
        zoom = cam.zoom -. dzoom;
        width = w *. size;
        height = h *. size;
        dpr = cam.dpr /. size;
      }
    in
    Camera.set_pitch c 0.;
    c
  in
  let k = Float.min 1. (cam.pitch /. 45.) in
  let y1 = 0.2 *. h *. k and y2 = 1. *. h *. k in
  let all =
    [|
      flat ~up:(-0.13 *. h *. k) ~size:1. ~dzoom:0.;
      flat ~up:y1 ~size:2. ~dzoom:0.;
      flat ~up:y2 ~size:2. ~dzoom:1.;
      flat ~up:(5.5 *. h) ~size:2. ~dzoom:2.8;
      flat ~up:(22. *. h) ~size:2. ~dzoom:4.6;
    |]
  in
  {
    pictures = Array.sub all 0 (count cam ~below);
    middle_box = (w, h, y1);
    afar_box = (2. *. w, 2. *. h, y2);
  }

(* From (x, y, 1), CSS pixels from the centre of the view, to the clip space of a view
   from above, that may be of a moment before. *)
let affine (cam : Camera.t) (c : Camera.t) =
  let s = Camera.pixels_per_unit cam and s' = Camera.pixels_per_unit c in
  let at x y =
    let e, n = Camera.unturn cam (x /. s) (y /. s) in
    let x, y =
      Camera.turn c ((cam.cx +. e -. c.cx) *. s') ((cam.cy +. n -. c.cy) *. s')
    in
    (2. *. x /. c.width, 2. *. y /. c.height)
  in
  let x0, y0 = at 0. 0. and x1, y1 = at 1000. 0. and x2, y2 = at 0. 1000. in
  ( ((x1 -. x0) /. 1000., (x2 -. x0) /. 1000., x0),
    ((y1 -. y0) /. 1000., (y2 -. y0) /. 1000., y0) )

let ahead (cam : Camera.t) up =
  let e, n = Camera.unturn cam 0. (up /. Camera.pixels_per_unit cam) in
  (cam.cx +. e, cam.cy +. n)

(* The first layer is of the near picture, from the same relief: its contour lines would
   zigzag on a steep side of other heights. The next are of the pictures from the third. *)
let picture_of layer = if layer = 0 then 0 else layer + 1

(* Where the middle of each layer of the heights is, screens before the centre. *)
let heights_ahead = [| 0.25; 0.9; 2.5; 10. |]

(* The pictures that are there: the further ones wait for their heights. *)
let shown (t : t) (v : views) =
  let n = min (Array.length v.pictures) (Array.length t.pictures) in
  let rec go i =
    if i < n && Option.is_some t.pictures.(i).drawn then go (i + 1) else i
  in
  max 3 (go 0)

let perspective (t : t) (cam : Camera.t) (v : views) ~h0 ~px_per_metre
    (half_width, half_height, y) =
  let of_box (a, b, c) =
    ( 0.5 *. a *. half_width,
      0.5 *. b *. half_height,
      0.5 +. (0.5 *. (c +. (b *. y))) )
  in
  let layers =
    List.init (shown t v - 1) (fun i ->
        let c =
          match t.height_views.(i) with
          | Some c -> c
          | None -> v.pictures.(picture_of i)
        in
        let mx, my = affine cam c in
        let bx, by = affine cam v.pictures.(picture_of i) in
        let middle =
          let x, y = Camera.offset c (ahead cam (heights_ahead.(i) *. cam.height)) in
          let at v =
            0.5 +. Float.max (-0.05) (Float.min 0.05 (v /. float heights_size))
          in
          (at x, at y)
        in
        {
          Perspective.map = (of_box mx, of_box my);
          above = t.drawn_h0.(i) -. h0;
          box = (of_box bx, of_box by);
          middle;
        })
  in
  Perspective.make cam ~half_width ~half_height ~y ~px_per_metre
    ~flat:(Extrude.flat_rate ~zoom:cam.zoom)
    ~heights:t.heights ~layers

(* Where there is no height, the level of the sea, that counts very little against the
   heights of another layer. *)
let draw_heights t layer ~h0 f =
  let gl = t.gl in
  gl##bindFramebuffer gl##._FRAMEBUFFER t.heights_fbo;
  gl##framebufferTextureLayer gl##._FRAMEBUFFER gl##._COLOR_ATTACHMENT0_
    t.heights 0 layer;
  gl##viewport 0 0 heights_size heights_size;
  gl##disable gl##._BLEND;
  gl##disable gl##._DEPTH_TEST_;
  gl##clearColor
    (Js.float (-0.001 *. h0))
    (Js.float 0.001) (Js.float 0.) (Js.float 1.);
  gl##clear gl##._COLOR_BUFFER_BIT_;
  f ();
  gl##bindFramebuffer_ gl##._FRAMEBUFFER Js.null;
  gl##enable gl##._BLEND

let mip_levels cap w h =
  let m = max 1 (max w h) in
  min cap (1 + int_of_float (Float.floor (Float.log2 (float m))))

let make_pictures t n =
  let gl = t.gl in
  let w = max 1 gl##.drawingBufferWidth and h = max 1 gl##.drawingBufferHeight in
  gl##activeTexture gl##._TEXTURE0;
  let fits p = p.tw = w && p.th = h in
  if Array.length t.pictures > 0 && not (fits t.pictures.(0)) then begin
    Array.iter
      (fun p ->
        gl##deleteTexture p.tex;
        Option.iter (fun k -> gl##deleteTexture k) p.kinds;
        Option.iter (fun k -> gl##deleteTexture k) p.slopes)
      t.pictures;
    t.pictures <- [||]
  end;
  let had = Array.length t.pictures in
  if had < n then begin
    let levels = mip_levels 5 w h in
    t.pictures <-
      Array.append t.pictures
      @@ Array.init (n - had) (fun _ ->
          let tex = gl##createTexture in
          gl##bindTexture gl##._TEXTURE_2D_ tex;
          let set k v = gl##texParameteri gl##._TEXTURE_2D_ k v in
          set gl##._TEXTURE_MIN_FILTER_ gl##._LINEAR_MIPMAP_LINEAR_;
          set gl##._TEXTURE_MAG_FILTER_ gl##._LINEAR;
          set gl##._TEXTURE_WRAP_S_ gl##._CLAMP_TO_EDGE_;
          set gl##._TEXTURE_WRAP_T_ gl##._CLAMP_TO_EDGE_;
          Option.iter
            (fun (name, v) ->
              ignore
                (Js.Unsafe.meth_call gl "texParameterf"
                   [|
                     Js.Unsafe.inject gl##._TEXTURE_2D_;
                     Js.Unsafe.inject name;
                     Js.Unsafe.inject (Js.float v);
                   |]
                  : Js.Unsafe.any))
            t.anisotropy;
          gl##texStorage2D gl##._TEXTURE_2D_ levels gl##._RGB8_ w h;
          { tex; tw = w; th = h; drawn = None; contents = { chunks = []; tiles = [] }; kinds = None; slopes = None; interval = 0. })
  end

(* Keeps what was just drawn. *)
let take t i =
  let gl = t.gl in
  let p = t.pictures.(i) in
  gl##activeTexture gl##._TEXTURE0;
  gl##bindTexture gl##._TEXTURE_2D_ p.tex;
  gl##copyTexSubImage2D gl##._TEXTURE_2D_ 0 0 0 0 0 p.tw p.th;
  gl##generateMipmap gl##._TEXTURE_2D_

(* The slopes of the ground of a picture, half as fine: the light is that of the view when
   it is seen, not when it was drawn. *)
let draw_slopes t i f =
  let gl = t.gl in
  let p = t.pictures.(i) in
  let w = max 1 (p.tw / 2) and h = max 1 (p.th / 2) in
  gl##activeTexture gl##._TEXTURE0;
  let tex =
    match p.slopes with
    | Some s -> s
    | None ->
        let s = gl##createTexture in
        gl##bindTexture gl##._TEXTURE_2D_ s;
        let set k v = gl##texParameteri gl##._TEXTURE_2D_ k v in
        set gl##._TEXTURE_MIN_FILTER_ gl##._LINEAR_MIPMAP_LINEAR_;
        set gl##._TEXTURE_MAG_FILTER_ gl##._LINEAR;
        set gl##._TEXTURE_WRAP_S_ gl##._CLAMP_TO_EDGE_;
        set gl##._TEXTURE_WRAP_T_ gl##._CLAMP_TO_EDGE_;
        gl##texStorage2D gl##._TEXTURE_2D_ (mip_levels 4 w h)
          (Js.Unsafe.get gl (Js.string "RG16F"))
          w h;
        p.slopes <- Some s;
        s
  in
  gl##bindFramebuffer gl##._FRAMEBUFFER t.slopes_fbo;
  gl##framebufferTexture2D gl##._FRAMEBUFFER gl##._COLOR_ATTACHMENT0_
    gl##._TEXTURE_2D_ tex 0;
  gl##viewport 0 0 w h;
  gl##disable gl##._BLEND;
  gl##disable gl##._DEPTH_TEST_;
  gl##clearColor (Js.float 0.) (Js.float 0.) (Js.float 0.) (Js.float 1.);
  gl##clear gl##._COLOR_BUFFER_BIT_;
  let some = f () in
  gl##bindFramebuffer_ gl##._FRAMEBUFFER Js.null;
  gl##enable gl##._BLEND;
  gl##activeTexture gl##._TEXTURE0;
  if some then begin
    gl##bindTexture gl##._TEXTURE_2D_ tex;
    gl##generateMipmap gl##._TEXTURE_2D_
  end
  else begin
    gl##deleteTexture tex;
    p.slopes <- None
  end

(* The same for the kinds of ground. *)
let take_kinds t i =
  let gl = t.gl in
  let p = t.pictures.(i) in
  let w = max 1 (p.tw / 2) and h = max 1 (p.th / 2) in
  gl##activeTexture gl##._TEXTURE0;
  (match p.kinds with
  | Some k -> gl##bindTexture gl##._TEXTURE_2D_ k
  | None ->
      let k = gl##createTexture in
      gl##bindTexture gl##._TEXTURE_2D_ k;
      let set k v = gl##texParameteri gl##._TEXTURE_2D_ k v in
      set gl##._TEXTURE_MIN_FILTER_ gl##._LINEAR;
      set gl##._TEXTURE_MAG_FILTER_ gl##._LINEAR;
      set gl##._TEXTURE_WRAP_S_ gl##._CLAMP_TO_EDGE_;
      set gl##._TEXTURE_WRAP_T_ gl##._CLAMP_TO_EDGE_;
      gl##texStorage2D gl##._TEXTURE_2D_ 1 gl##._RGB8_ w h;
      p.kinds <- Some k);
  gl##copyTexSubImage2D gl##._TEXTURE_2D_ 0 0 0 0 0 w h

(* The size of the cells of the first square and of the heights, Mercator metres: a power of
   2, so the same places as the view moves. The heights reach from under the eye to
   almost three screens away. *)
let cell (t : t) (cam : Camera.t) =
  let px = Float.hypot (1.4 *. cam.width) (1.9 *. cam.height) in
  let least =
    2. *. px /. float (heights_size - 32) /. Camera.pixels_per_unit cam
  in
  (* The same for some zoom around: over a relief the zoom changes a little as the view
     moves, and the ridges would go up and down with the size. *)
  if not (t.cell >=. least && t.cell <=. 2.7 *. least) then
    t.cell <- Float.pow 2. (Float.ceil (Float.log2 (1.15 *. least)));
  t.cell

let snap x step = step *. Float.round (x /. step)

let heights_from_above t (cam : Camera.t) layer =
  let size = cell t cam *. Float.pow 4. (float (layer - 1)) in
  let x, y = ahead cam (heights_ahead.(layer) *. cam.height) in
  let c =
    {
      cam with
      (* The middles of the texels are at the corners of the cells. *)
      cx = snap x (16. *. size) +. (size /. 2.);
      cy = snap y (16. *. size) +. (size /. 2.);
      zoom = Map_format.Mercator.zoom_of_pixels_per_unit (1. /. size);
      width = float heights_size;
      height = float heights_size;
      dpr = 1.;
    }
  in
  Camera.set_pitch c 0.;
  Camera.set_bearing c 0.;
  c

(* The pictures lie on the ground: they stay right as the view moves, as far as they
   reach. So at most one is drawn a frame, the near one every other time, but for those
   that would be missed. *)
let update (t : t) (cam : Camera.t) (v : views) ~version ~contents ~h0 ~ground
    ~ready
    ~stamp ~heights ~slopes ~kinds ~picture =
  let wanted = v.pictures in
  let n = Array.length wanted in
  make_pictures t n;
  (* After a jump or a large zoom change, a picture from elsewhere cannot stand in: drop
     it so near ones redraw at once and far ones wait for their heights instead of showing
     stale terrain. *)
  let overlaps (c : Camera.t) (w : Camera.t) =
    Float.abs (c.zoom -. w.zoom) <=. 2.5
    &&
    let min_x, min_y, max_x, max_y = Camera.view_box c ~margin:0. in
    Camera.meets w ~margin:0. ~min_x ~min_y ~max_x ~max_y
  in
  for i = 0 to n - 1 do
    match t.pictures.(i).drawn with
    | Some (c, _) when not (overlaps c wanted.(i)) ->
        t.pictures.(i).drawn <- None;
        if i <> 1 then t.height_views.(max 0 (i - 1)) <- None
    | _ -> ()
  done;
  (* The farthest are drawn again only for a visible change. *)
  let close i (c : Camera.t) (w : Camera.t) =
    let x, y = Camera.offset w (c.cx, c.cy) in
    let reach, zoom, turn =
      if i < 3 then (0., 0., 0.) else (0.02 *. w.width, 0.04, 4.)
    in
    Float.abs x <=. reach && Float.abs y <=. reach
    && Float.abs (c.zoom -. w.zoom) <=. zoom
    && Float.abs (Camera.difference c.bearing w.bearing) <=. turn
  in
  let time = Js.to_float Performance.performance##now in
  (match t.last with
  | Some c
    when c.cx =. cam.cx && c.cy =. cam.cy && c.zoom =. cam.zoom
         && c.bearing =. cam.bearing && c.pitch =. cam.pitch ->
      ()
  | _ ->
      t.last <- Some { cam with cx = cam.cx };
      t.moved <- time);
  (* As the view moves, a picture drawn a little before will do; they are all as they
     should be shortly after it stops. *)
  let moving = time -. t.moved <. 120. in
  (* When the map turns, a wider picture under it fills the corners, a little less sharp.
     Nothing is under the last one. *)
  let slack i =
    if i = 0 then (0.07, 35.)
    else if i = n - 1 then (0.09, 8.)
    else if i = 1 then (0.09, 25.)
    else (0.18, 20.)
  in
  let near_enough i (c : Camera.t) (w : Camera.t) =
    let x, y = Camera.offset w (c.cx, c.cy) in
    let reach, turn = slack i in
    Float.abs x <=. reach *. w.width
    && Float.abs y <=. reach *. w.height
    && Float.abs (c.zoom -. w.zoom) <=. (if i = 0 then 0.06 else 0.1)
    && Float.abs (Camera.difference c.bearing w.bearing) <=. turn
  in
  let same i c n =
    n = version && not (news (contents i c) t.pictures.(i).contents)
  in
  let exact i =
    match t.pictures.(i).drawn with
    | Some (c, n) -> close i c wanted.(i) && same i c n
    | None -> false
  in
  let fresh i =
    exact i
    || moving
       &&
       match t.pictures.(i).drawn with
       | Some (c, n) -> near_enough i c wanted.(i) && same i c n
       | None -> false
  and missed i =
    match t.pictures.(i).drawn with
    | None -> true
    | Some (c, _) ->
        let w = wanted.(i) in
        let x, y = Camera.offset w (c.cx, c.cy) in
        let reach =
          if i = 0 then 0.45 else if i = 1 || i = n - 1 then 0.12 else 0.24
        in
        Float.abs (c.zoom -. w.zoom) >. 0.5
        || Float.abs x >. reach *. w.width
        || Float.abs y >. reach *. w.height
        || Float.abs (Camera.difference c.bearing w.bearing)
           >. if i = 0 then 60. else if i = n - 1 then 15. else 35.
  in
  (* Drawn without its relief, the ground would be flat for a moment: rather what was drawn
     before, or what is under it. Not for ever, should the heights never come. *)
  let can i =
    if ready i then begin
      t.waiting.(i) <- Float.nan;
      true
    end
    else begin
      if Float.is_nan t.waiting.(i) then t.waiting.(i) <- time;
      (i < 3 && Option.is_none t.pictures.(i).drawn)
      || time -. t.waiting.(i) >. 4000.
    end
  in
  let draw i =
    if i <> 1 then begin
      let layer = max 0 (i - 1) in
      let above = heights_from_above t cam layer in
      let kept =
        (* They are of a wider place, fixed to the ground. *)
        t.stamps.(layer) = stamp i
        &&
        match t.height_views.(layer) with
        | Some c ->
            let x, y = Camera.offset c (above.cx, above.cy) in
            c.zoom =. above.zoom && Float.abs x <=. 50. && Float.abs y <=. 50.
        | None -> false
      in
      if not kept then begin
        draw_heights t layer ~h0 (fun () -> heights i above);
        t.height_views.(layer) <- Some above;
        t.drawn_h0.(layer) <- h0;
        t.stamps.(layer) <- stamp i
      end
    end;
    let sides =
      let layer = max 0 (i - 1) in
      let layer = if Option.is_some t.height_views.(layer) then layer else 0 in
      match t.height_views.(layer) with
      | Some above when i < 3 ->
          let c = wanted.(i) in
          let of_pixels (a, b, k) =
            let half = float heights_size /. 2. in
            (half *. a /. c.dpr, half *. b /. c.dpr, half *. (1. +. k))
          in
          let x, y = affine c above in
          Some
            {
              Chunk_renderer.heights = t.heights;
              layer;
              metres = 1. /. (Camera.pixels_per_unit above *. ground);
              to_x = of_pixels x;
              to_y = of_pixels y;
            }
      | _ -> None
    in
    (let c = wanted.(i) in
     draw_slopes t i (fun () ->
         slopes i { c with cx = c.cx; dpr = c.dpr /. 2. }));
    (* That of the second is good enough for the first. *)
    if i = 1 || i = 2 then begin
      let c = wanted.(i) in
      if kinds i { c with cx = c.cx; dpr = c.dpr /. 2. } then take_kinds t i
      else begin
        Option.iter (fun k -> t.gl##deleteTexture k) t.pictures.(i).kinds;
        t.pictures.(i).kinds <- None
      end
    end;
    t.pictures.(i).interval <- picture i ?sides wanted.(i);
    take t i;
    let c = wanted.(i) in
    t.pictures.(i).contents <- contents i c;
    t.pictures.(i).drawn <- Some ({ c with cx = c.cx }, version)
  in
  let all = List.filter can (List.init n (fun i -> n - 1 - i)) in
  (match List.filter missed all with
  | [] ->
      let order = [| 0; 1; 0; 2; 0; 1; 3; 2; 0; 1; 4; 2 |] in
      let len = Array.length order in
      let rec next k =
        if k < len then
          let i = order.((t.turn + k) mod len) in
          if i >= n || fresh i || not (List.memq i all) then next (k + 1)
          else begin
            t.turn <- (t.turn + k + 1) mod len;
            draw i
          end
      in
      next 0
  | l -> List.iter draw l);
  not (List.for_all exact all)

let draw (t : t) (cam : Camera.t) (v : views) tilt ~h0 ~px_per_metre ~contrast
    ~dark ~haze:(r, g, b) =
  let gl = t.gl in
  gl##viewport 0 0 gl##.drawingBufferWidth gl##.drawingBufferHeight;
  gl##disable gl##._BLEND;
  gl##enable gl##._DEPTH_TEST_;
  gl##depthMask Js._true;
  gl##depthFunc gl##._LESS;
  gl##clearColor (Js.float r) (Js.float g) (Js.float b) (Js.float 1.);
  gl##clearDepth (Js.float 1.);
  gl##clear (gl##._COLOR_BUFFER_BIT_ lor gl##._DEPTH_BUFFER_BIT_);
  gl##useProgram t.program;
  Perspective.set gl t.program (Some tilt);
  let u name = Gl.uniform_if_used gl t.program name in
  let four name x y z w =
    gl##uniform4f (u name) (Js.float x) (Js.float y) (Js.float z) (Js.float w)
  in
  let three name (x, y, z) =
    gl##uniform3f (u name) (Js.float x) (Js.float y) (Js.float z)
  in
  let d = Camera.eye_distance cam in
  let hw, hh, y = v.afar_box in
  four "u_far" hw hh y 0.;
  let n = shown t v in
  gl##uniform1i (u "u_count") n;
  List.iteri
    (fun i name ->
      gl##activeTexture (gl##._TEXTURE0 + first_unit + i);
      gl##uniform1i (u name) (first_unit + i);
      let p = t.pictures.(min i (n - 1)) in
      gl##bindTexture gl##._TEXTURE_2D_ p.tex;
      let c =
        match p.drawn with
        | Some (c, _) -> c
        | None -> v.pictures.(min i (n - 1))
      in
      let mx, my = affine cam c in
      three (Printf.sprintf "u_views[%d]" (2 * i)) mx;
      three (Printf.sprintf "u_views[%d]" ((2 * i) + 1)) my;
      if i < 3 then
        let interval = p.interval in
        let phase every =
          if interval <=. 0. then 0.
          else
            let x = h0 /. (every *. interval) in
            x -. Float.floor x
        in
        four
          (Printf.sprintf "u_lines[%d]" i)
          interval (phase 1.) (phase 5.)
          (Camera.pixels_per_unit cam /. Camera.pixels_per_unit c))
    [ "u_near"; "u_middle"; "u_afar"; "u_far1"; "u_far2" ];
  (* Units above 16: a shader may read 16 textures, of at least 32 units. *)
  gl##uniform1iv (u "u_slopes")
    (Js.array (Array.init 5 (fun i -> slopes_unit + i)));
  for i = 0 to 4 do
    gl##activeTexture (gl##._TEXTURE0 + slopes_unit + i);
    match t.pictures.(min i (n - 1)).slopes with
    | Some s -> gl##bindTexture gl##._TEXTURE_2D_ s
    | None -> gl##bindTexture gl##._TEXTURE_2D_ t.no_slopes
  done;
  gl##uniform2f (u "u_shade") (Js.float h0) (Js.float contrast);
  gl##uniform2f (u "u_turn") (Js.float cam.cos) (Js.float cam.sin);
  (* In the mountains, one sees tens of kilometres away. *)
  four "u_haze" r g b (Float.max (14_000. *. px_per_metre) (2.4 *. d));
  (let from = Float.floor cam.zoom -. 4. in
   let units = 0.32 *. Map_format.Mercator.pixels_per_unit ~zoom:from in
   let up = units *. px_per_metre /. Camera.pixels_per_unit cam in
   let place x =
     let r = Float.rem x 256. in
     if r <. 0. then r +. 256. else r
   in
   gl##uniform1i (u "u_noise") 2;
   let kinds i =
     let unit_ = first_unit + 4 + i in
     gl##activeTexture (gl##._TEXTURE0 + unit_);
     gl##uniform1i (u (Printf.sprintf "u_kinds%d" i)) unit_;
     match t.pictures.(i).kinds with
     | Some k ->
         gl##bindTexture gl##._TEXTURE_2D_ k;
         1.
     | None ->
         gl##bindTexture gl##._TEXTURE_2D_ t.no_kinds;
         0.
   in
   let one = kinds 1 in
   let two = kinds 2 in
   let cover, stones = Chunk_renderer.texture_strength ~zoom:cam.zoom in
   four "u_textures" cover stones one two;
   four "u_paper"
     (place (cam.cx *. units))
     (place (cam.cy *. units))
     (place (h0 *. up))
     (units /. Camera.pixels_per_unit cam);
   four "u_paper_at" up (cam.zoom -. from) cam.cos cam.sin);
  four "u_line" px_per_metre cam.dpr d (if dark then 1. else 0.);
  gl##bindVertexArray t.vao;
  gl##uniform2f (u "u_rot") (Js.float cam.cos) (Js.float cam.sin);
  let scale = Camera.pixels_per_unit cam in
  let mx, my = ahead cam (0.3 *. cam.height) in
  let first = cell t cam /. 2. in
  let centre k =
    let step = 2. *. first *. Float.pow 2. (float k) in
    (step *. Float.floor (mx /. step), step *. Float.floor (my /. step))
  in
  for k = 0 to squares + (2 * (n - 3)) - 1 do
    let size = first *. Float.pow 2. (float k) in
    let x, y = centre k in
    let mesh =
      if k = 0 then 0
      else
        (* The square inside may be a cell further on. *)
        let x', y' = centre (k - 1) in
        let off a a' = int_of_float (Float.round ((a' -. a) /. size)) in
        let ox = off x x' and oy = off y y' in
        1 + ox + (2 * oy)
    in
    four "u_square"
      ((x -. cam.cx) *. scale)
      ((y -. cam.cy) *. scale)
      ((mx -. cam.cx) *. scale)
      ((my -. cam.cy) *. scale);
    gl##uniform1f (u "u_cell") (Js.float (size *. scale));
    let buf, n = t.meshes.(mesh) in
    gl##bindBuffer gl##._ELEMENT_ARRAY_BUFFER_ buf;
    gl##drawElements gl##._TRIANGLES n gl##._UNSIGNED_SHORT_ 0
  done;
  gl##bindVertexArray_ Js.null;
  List.iter
    (fun i ->
      gl##activeTexture (gl##._TEXTURE0 + first_unit + i);
      gl##bindTexture_ gl##._TEXTURE_2D_ Js.null)
    [ 11; 10; 9; 8; 7; 6; 5; 4; 3; 2; 1; 0 ];
  gl##activeTexture gl##._TEXTURE0;
  gl##disable gl##._DEPTH_TEST_;
  gl##enable gl##._BLEND
