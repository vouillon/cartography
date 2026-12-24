open Js_of_ocaml

(* The map seen from above is drawn three times, as pictures laid on the ground: near the
   centre, around it at half the resolution, and afar from the zoom below. *)

type target = {
  tex : WebGL.texture Js.t;
  tw : int;
  th : int;
  mutable drawn : (Camera.t * int) option;
      (** The view from above, and the version of what it shows. *)
}

type t = {
  gl : Gl.ctx;
  program : WebGL.program Js.t;
  vao : WebGL2.vertexArrayObject Js.t;
  heights : WebGL.texture Js.t;
  heights_fbo : WebGL.framebuffer Js.t;
  mutable pictures : target array;
  mutable turn : int;
  mutable drawn_h0 : float;  (** Of the heights, drawn with the last picture. *)
  anisotropy : (int * float) option;
}

let columns = 160
let rows = 220
let heights_size = 512

(* The units before are those of the map, some of them bound once. *)
let first_unit = Perspective.unit_ + 1

let vertex =
  "#version 300 es\n" ^ Perspective.glsl
  ^ Printf.sprintf
      {|
uniform vec4 u_grid;   // half the width of the view, the least and the most ordinate; slope of the sides
uniform vec4 u_far;    // of the view from above: half sizes, ordinate
out vec2 v_at;         // CSS pixels from the centre of the view
out float v_away;
void main() {
  float u = float(gl_VertexID %% %d) / %d.0 * 2.0 - 1.0;
  float t = float(gl_VertexID / %d) / %d.0;
  float y = mix(u_grid.y, u_grid.z, t * (0.35 + 0.65 * t));
  float x = u * u_grid.x * max(0.7, 1.0 + y * u_grid.w) * 1.35;
  v_at = vec2(x, y);
  gl_Position = tilted(vec2(x, y - u_far.z) / u_far.xy, 0.0);
  v_away = gl_Position.w;
}
|}
      (columns + 1) columns (columns + 1) rows

let fragment =
  {|#version 300 es
precision highp float;
uniform sampler2D u_near;
uniform sampler2D u_middle;
uniform sampler2D u_afar;
uniform vec3 u_views[6];  // to the clip space of each picture
uniform vec4 u_haze;      // colour, distance
in vec2 v_at;
in float v_away;
out vec4 o_colour;
vec3 look(sampler2D s, vec3 vx, vec3 vy, out float inside) {
  vec3 at = vec3(v_at, 1.0);
  vec2 q = vec2(dot(at, vx), dot(at, vy));
  vec2 e = abs(q);
  inside = 1.0 - smoothstep(0.90, 0.98, max(e.x, e.y));
  return texture(s, 0.5 + 0.5 * q).rgb;
}
void main() {
  float a, b, c;
  vec3 near = look(u_near, u_views[0], u_views[1], a);
  vec3 middle = look(u_middle, u_views[2], u_views[3], b);
  vec3 afar = look(u_afar, u_views[4], u_views[5], c);
  vec3 colour = mix(mix(afar, middle, b), near, a);
  float haze = 1.0 - exp(-pow(max(0.0, v_away / u_haze.w - 1.0) * 0.45, 1.6));
  o_colour = vec4(mix(colour, u_haze.rgb, haze), 1.0);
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
        let index = new%js Typed_array.uint32Array (6 * columns * rows) in
        let n = ref 0 in
        let add i =
          Typed_array.set index !n (Js.number_of_float (float i));
          incr n
        in
        for j = 0 to rows - 1 do
          for i = 0 to columns - 1 do
            let a = (j * (columns + 1)) + i in
            let b = a + columns + 1 in
            List.iter add [ a; a + 1; b; b; a + 1; b + 1 ]
          done
        done;
        let buf = gl##createBuffer in
        gl##bindBuffer gl##._ELEMENT_ARRAY_BUFFER_ buf;
        gl##bufferData gl##._ELEMENT_ARRAY_BUFFER_ index gl##._STATIC_DRAW_;
        gl##bindVertexArray_ Js.null;
        let heights = gl##createTexture in
        gl##activeTexture gl##._TEXTURE0;
        gl##bindTexture gl##._TEXTURE_2D_ heights;
        let set k v = gl##texParameteri gl##._TEXTURE_2D_ k v in
        set gl##._TEXTURE_MIN_FILTER_ gl##._LINEAR;
        set gl##._TEXTURE_MAG_FILTER_ gl##._LINEAR;
        set gl##._TEXTURE_WRAP_S_ gl##._CLAMP_TO_EDGE_;
        set gl##._TEXTURE_WRAP_T_ gl##._CLAMP_TO_EDGE_;
        let r16f = Js.Unsafe.get gl (Js.string "R16F") in
        gl##texStorage2D gl##._TEXTURE_2D_ 1 r16f heights_size heights_size;
        let heights_fbo = gl##createFramebuffer in
        gl##bindFramebuffer gl##._FRAMEBUFFER heights_fbo;
        gl##framebufferTexture2D gl##._FRAMEBUFFER gl##._COLOR_ATTACHMENT0_
          gl##._TEXTURE_2D_ heights 0;
        let ok =
          gl##checkFramebufferStatus gl##._FRAMEBUFFER
          == gl##._FRAMEBUFFER_COMPLETE_
        in
        gl##bindFramebuffer_ gl##._FRAMEBUFFER Js.null;
        if not ok then failwith "no target for the heights";
        let anisotropy =
          Js.Opt.to_option
            (gl##getExtension (Js.string "EXT_texture_filter_anisotropic"))
          |> Option.map (fun e ->
              ( (Js.Unsafe.get e (Js.string "TEXTURE_MAX_ANISOTROPY_EXT") : int),
                8. ))
        in
        Some
          { gl; program; vao; heights; heights_fbo; pictures = [||]; turn = 0; drawn_h0 = 0.; anisotropy }
      with Failure e ->
        Gl.report e;
        None)

(* ---- The three views ---- *)

type views = {
  near : Camera.t;
  middle : Camera.t;
  afar : Camera.t;
  (* Half sizes and ordinate of the centre, CSS pixels at the zoom of the view. *)
  near_box : float * float * float;
  middle_box : float * float * float;
  afar_box : float * float * float;
}

let views (cam : Camera.t) =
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
  let y0 = -0.13 *. h *. k and y1 = 0.2 *. h *. k and y2 = 1. *. h *. k in
  {
    near = flat ~up:y0 ~size:1. ~dzoom:0.;
    middle = flat ~up:y1 ~size:2. ~dzoom:0.;
    afar = flat ~up:y2 ~size:2. ~dzoom:1.;
    near_box = (w /. 2., h /. 2., y0);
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

let perspective t (cam : Camera.t) v ~h0 ~px_per_metre
    (half_width, half_height, y) =
  let drawn =
    match t.pictures.(2).drawn with Some (c, _) -> c | None -> v.afar
  in
  let mx, my = affine cam drawn in
  let of_box (a, b, c) =
    ( 0.5 *. a *. half_width,
      0.5 *. b *. half_height,
      0.5 +. (0.5 *. (c +. (b *. y))) )
  in
  Perspective.make cam ~half_width ~half_height ~y ~px_per_metre
    ~heights:t.heights
    ~map:(of_box mx, of_box my)
    ~above:(t.drawn_h0 -. h0)

let draw_heights t f =
  let gl = t.gl in
  gl##bindFramebuffer gl##._FRAMEBUFFER t.heights_fbo;
  gl##viewport 0 0 heights_size heights_size;
  gl##disable gl##._BLEND;
  gl##disable gl##._DEPTH_TEST_;
  gl##clearColor (Js.float 0.) (Js.float 0.) (Js.float 0.) (Js.float 1.);
  gl##clear gl##._COLOR_BUFFER_BIT_;
  f ();
  gl##bindFramebuffer_ gl##._FRAMEBUFFER Js.null;
  gl##enable gl##._BLEND

let make_pictures t =
  let gl = t.gl in
  let w = gl##.drawingBufferWidth and h = gl##.drawingBufferHeight in
  gl##activeTexture gl##._TEXTURE0;
  let fits p = p.tw = w && p.th = h in
  if Array.length t.pictures <> 3 || not (fits t.pictures.(0)) then begin
    Array.iter (fun p -> gl##deleteTexture p.tex) t.pictures;
    let levels = 5 in
    t.pictures <-
      Array.init 3 (fun _ ->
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
          { tex; tw = w; th = h; drawn = None })
  end

(* Keeps what was just drawn. *)
let take t i =
  let gl = t.gl in
  let p = t.pictures.(i) in
  gl##activeTexture gl##._TEXTURE0;
  gl##bindTexture gl##._TEXTURE_2D_ p.tex;
  gl##copyTexSubImage2D gl##._TEXTURE_2D_ 0 0 0 0 0 p.tw p.th;
  gl##generateMipmap gl##._TEXTURE_2D_

(* The pictures lie on the ground: they stay right as the view moves, as far as they
   reach. So at most one is drawn a frame, the near one every other time, but for those
   that would be missed. *)
let update t v ~version ~h0 ~heights ~picture =
  make_pictures t;
  let wanted = [| v.near; v.middle; v.afar |] in
  let same (a : Camera.t) (b : Camera.t) =
    a.cx =. b.cx && a.cy =. b.cy && a.zoom =. b.zoom && a.bearing =. b.bearing
  in
  let fresh i =
    match t.pictures.(i).drawn with
    | Some (c, n) -> n = version && same c wanted.(i)
    | None -> false
  and missed i =
    match t.pictures.(i).drawn with
    | None -> true
    | Some (c, _) ->
        let w = wanted.(i) in
        let x, y = Camera.offset w (c.cx, c.cy) in
        let reach = if i = 0 then 0.45 else 0.12 in
        Float.abs (c.zoom -. w.zoom) >. 0.5
        || Float.abs x >. reach *. w.width
        || Float.abs y >. reach *. w.height
        || i > 0
           && Float.abs (Camera.difference c.bearing w.bearing) >. 15.
  in
  let draw i =
    if i = 2 then begin
      draw_heights t (fun () -> heights v.afar);
      t.drawn_h0 <- h0
    end;
    picture i wanted.(i);
    take t i;
    let c = wanted.(i) in
    t.pictures.(i).drawn <- Some ({ c with cx = c.cx }, version)
  in
  let all = [ 2; 1; 0 ] in
  (match List.filter missed all with
  | [] ->
      let order = [| 0; 1; 0; 2 |] in
      let rec next n =
        if n < 4 then
          let i = order.((t.turn + n) land 3) in
          if fresh i then next (n + 1)
          else begin
            t.turn <- (t.turn + n + 1) land 3;
            draw i
          end
      in
      next 0
  | l -> List.iter draw l);
  not (List.for_all fresh all)

let draw t (cam : Camera.t) v tilt ~haze:(r, g, b) =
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
  let _, hh, y = v.afar_box in
  four "u_grid" (cam.width /. 2.) (y -. hh) (y +. hh) (cam.tsin /. d);
  let hw, hh, y = v.afar_box in
  four "u_far" hw hh y 0.;
  List.iteri
    (fun i (name, wanted) ->
      gl##activeTexture (gl##._TEXTURE0 + first_unit + i);
      gl##bindTexture gl##._TEXTURE_2D_ t.pictures.(i).tex;
      gl##uniform1i (u name) (first_unit + i);
      let c =
        match t.pictures.(i).drawn with Some (c, _) -> c | None -> wanted
      in
      let mx, my = affine cam c in
      three (Printf.sprintf "u_views[%d]" (2 * i)) mx;
      three (Printf.sprintf "u_views[%d]" ((2 * i) + 1)) my)
    [ ("u_near", v.near); ("u_middle", v.middle); ("u_afar", v.afar) ];
  four "u_haze" r g b (1.25 *. d);
  gl##bindVertexArray t.vao;
  gl##drawElements gl##._TRIANGLES (6 * columns * rows) gl##._UNSIGNED_INT_ 0;
  gl##bindVertexArray_ Js.null;
  List.iter
    (fun i ->
      gl##activeTexture (gl##._TEXTURE0 + first_unit + i);
      gl##bindTexture_ gl##._TEXTURE_2D_ Js.null)
    [ 2; 1; 0 ];
  gl##activeTexture gl##._TEXTURE0;
  gl##disable gl##._DEPTH_TEST_;
  gl##enable gl##._BLEND
