open Js_of_ocaml
open Map_format

let vertex ~picture =
  {|#version 300 es
uniform vec4 u_rect;   // the bounds around the point, device pixels: left, top, right, bottom
uniform vec4 u_place;  // the point, and the cosine and sine of the turn
uniform vec2 u_scale;  // device pixels to clip units
|}
  ^ (if picture then "out highp vec2 v_uv;\n" else "out mediump vec2 v_at;\n")
  ^ {|void main() {
  vec2 uv = vec2(gl_VertexID & 1, gl_VertexID >> 1);
  vec2 at = mix(u_rect.xy, u_rect.zw, uv);
  vec2 p = u_place.xy + vec2(at.x * u_place.z - at.y * u_place.w,
                             at.x * u_place.w + at.y * u_place.z);
  gl_Position = vec4(p.x * u_scale.x - 1.0, 1.0 - p.y * u_scale.y, 0.0, 1.0);
|}
  ^ (if picture then "  v_uv = uv;\n" else "  v_at = at;\n")
  ^ "}\n"

let picture =
  {|#version 300 es
precision mediump float;
uniform sampler2D u_tex;
in highp vec2 v_uv;
out vec4 o_colour;
void main() { o_colour = texture(u_tex, v_uv); }
|}

let round =
  {|#version 300 es
precision mediump float;
uniform vec4 u_fill;     // both premultiplied
uniform vec4 u_stroke;
uniform vec2 u_radius;   // and half the width of the outline
in vec2 v_at;
out vec4 o_colour;
void main() {
  float d = length(v_at) - u_radius.x;
  vec4 c = u_fill * clamp(0.5 - d, 0.0, 1.0);
  vec4 s = u_stroke * clamp(0.5 + u_radius.y - abs(d), 0.0, 1.0);
  o_colour = s + c * (1.0 - s.a);
}
|}

type path = Js.Unsafe.any

type image = {
  left : float;
  top : float;
  right : float;
  bottom : float;
  paint : Dom_html.canvasRenderingContext2D Js.t -> dpr:float -> unit;
  mutable made : (Gl.ctx * WebGL.texture Js.t * float) option;
      (** For that context and dpr. *)
}

type item =
  | Picture of image * float * float * float
  | Disc of {
      fill : Map_pack.colour;
      stroke : Map_pack.colour;
      width : float;
      x : float;
      y : float;
      r : float;
    }

type places = {
  program : WebGL.program Js.t;
  rect : [ `vec4 ] WebGL.uniformLocation Js.t;
  place : [ `vec4 ] WebGL.uniformLocation Js.t;
  scale : [ `vec2 ] WebGL.uniformLocation Js.t;
}

type gpu = {
  picture : places;
  round : places;
  fill : [ `vec4 ] WebGL.uniformLocation Js.t;
  stroke : [ `vec4 ] WebGL.uniformLocation Js.t;
  radius : [ `vec2 ] WebGL.uniformLocation Js.t;
}

type t = {
  gl : Gl.ctx;
  cam : Camera.t;
  request : unit -> unit;
  gpu : gpu Lazy.t;
  mutable items : item list;  (** The last first. *)
}

let hidden =
  List.exists
    (fun (k, v) -> String.equal k "hud" && String.equal v "0")
    Url.Current.arguments

let dark () =
  Js.to_bool
    (Dom_html.document##.body##.classList##contains (Js.string "theme-dark"))

let create gl cam ~request =
  let finish_places pend =
    let program = Gl.finish_program gl pend in
    {
      program;
      rect = Gl.uniform gl program "u_rect";
      place = Gl.uniform gl program "u_place";
      scale = Gl.uniform gl program "u_scale";
    }
  in
  let gpu =
    lazy
      (let p0 =
         Gl.start_program gl ~name:"marks" ~vertex:(vertex ~picture:true)
           ~fragment:picture
       and p1 =
         Gl.start_program gl ~name:"disc" ~vertex:(vertex ~picture:false)
           ~fragment:round
       in
       let picture = finish_places p0 and round = finish_places p1 in
       gl##useProgram picture.program;
       gl##uniform1i (Gl.uniform gl picture.program "u_tex") 0;
       {
         picture;
         round;
         fill = Gl.uniform gl round.program "u_fill";
         stroke = Gl.uniform gl round.program "u_stroke";
         radius = Gl.uniform gl round.program "u_radius";
       })
  in
  { gl; cam; request; gpu; items = [] }

let changed t = t.request ()

let image ~left ~top ~right ~bottom paint =
  { left; top; right; bottom; paint; made = None }

let free i =
  match i.made with
  | None -> ()
  | Some (gl, tex, _) ->
      gl##deleteTexture tex;
      i.made <- None

let shadow (c : Dom_html.canvasRenderingContext2D Js.t) ~dpr ~dy ~sigma a =
  (* In device pixels, whatever the transform. *)
  c##.shadowColor := Js.string (Printf.sprintf "rgba(0,0,0,%.2f)" a);
  c##.shadowBlur := Js.float (2. *. sigma *. dpr);
  c##.shadowOffsetX := Js.float 0.;
  c##.shadowOffsetY := Js.float (dy *. dpr)

let path d : path =
  Js.Unsafe.new_obj
    (Js.Unsafe.pure_js_expr "Path2D")
    [| Js.Unsafe.inject (Js.string d) |]

let stroke (c : Dom_html.canvasRenderingContext2D Js.t) (p : path) =
  ignore (Js.Unsafe.meth_call c "stroke" [| p |])

let fill (c : Dom_html.canvasRenderingContext2D Js.t) (p : path) =
  ignore (Js.Unsafe.meth_call c "fill" [| p |])

(* The bounds in whole device pixels. *)
let bounds i ~dpr =
  ( Float.floor (i.left *. dpr),
    Float.floor (i.top *. dpr),
    Float.ceil (i.right *. dpr),
    Float.ceil (i.bottom *. dpr) )

let texture t i =
  let gl = t.gl and dpr = t.cam.dpr in
  match i.made with
  | Some (g, tex, d) when g == gl && d =. dpr -> tex
  | made ->
      let l, u, r, b = bounds i ~dpr in
      let canvas = Dom_html.createCanvas Dom_html.document in
      canvas##.width := int_of_float (r -. l);
      canvas##.height := int_of_float (b -. u);
      let c = canvas##getContext Dom_html._2d_ in
      c##setTransform (Js.float dpr) (Js.float 0.) (Js.float 0.) (Js.float dpr)
        (Js.float (-.l)) (Js.float (-.u));
      i.paint c ~dpr;
      let tex =
        match made with
        | Some (g, tex, _) when g == gl -> tex
        | _ -> gl##createTexture
      in
      gl##activeTexture gl##._TEXTURE0;
      gl##bindTexture gl##._TEXTURE_2D_ tex;
      let premultiply v =
        gl##pixelStorei gl##._UNPACK_PREMULTIPLY_ALPHA_WEBGL_ v
      in
      premultiply Js._true;
      gl##texImage2D_fromCanvas gl##._TEXTURE_2D_ 0 gl##._RGBA gl##._RGBA
        gl##._UNSIGNED_BYTE_ canvas;
      premultiply Js._false;
      let p k v = gl##texParameteri gl##._TEXTURE_2D_ k v in
      p gl##._TEXTURE_MIN_FILTER_ gl##._LINEAR;
      p gl##._TEXTURE_MAG_FILTER_ gl##._LINEAR;
      p gl##._TEXTURE_WRAP_S_ gl##._CLAMP_TO_EDGE_;
      p gl##._TEXTURE_WRAP_T_ gl##._CLAMP_TO_EDGE_;
      i.made <- Some (gl, tex, dpr);
      tex

let put t i ?(angle = 0.) ~x ~y () =
  let reach =
    Float.max (Float.max (-.i.left) i.right) (Float.max (-.i.top) i.bottom)
  in
  if
    (not hidden) && x >. -.reach && y >. -.reach
    && x <. t.cam.width +. reach
    && y <. t.cam.height +. reach
  then t.items <- Picture (i, angle, x, y) :: t.items

let disc t ~fill ~stroke ~width ~x ~y r =
  let reach = r +. (width /. 2.) +. 1. in
  if
    (not hidden) && x >. -.reach && y >. -.reach
    && x <. t.cam.width +. reach
    && y <. t.cam.height +. reach
  then t.items <- Disc { fill; stroke; width; x; y; r } :: t.items

let draw t =
  if not (List.is_empty t.items) then begin
    let gpu = Lazy.force t.gpu in
    let gl = t.gl and dpr = t.cam.dpr in
    let items = List.rev t.items in
    t.items <- [];
    let w = float gl##.drawingBufferWidth
    and h = float gl##.drawingBufferHeight in
    let draw p (l, u, r, b) ~x ~y ~angle =
      let a = angle *. Float.pi /. 180. in
      gl##uniform4f p.rect (Js.float l) (Js.float u) (Js.float r) (Js.float b);
      gl##uniform4f p.place (Js.float x) (Js.float y)
        (Js.float (Float.cos a))
        (Js.float (Float.sin a));
      gl##uniform2f p.scale (Js.float (2. /. w)) (Js.float (2. /. h));
      gl##drawArrays gl##._TRIANGLE_STRIP_ 0 4
    in
    gl##bindVertexArray_ Js.null;
    gl##enable gl##._BLEND;
    gl##blendFunc gl##._ONE gl##._ONE_MINUS_SRC_ALPHA_;
    List.iter
      (function
        | Picture (i, angle, x, y) ->
            let tex = texture t i in
            gl##useProgram gpu.picture.program;
            gl##activeTexture gl##._TEXTURE0;
            gl##bindTexture gl##._TEXTURE_2D_ tex;
            (* On whole pixels, or it would be blurred. *)
            draw gpu.picture (bounds i ~dpr)
              ~x:(Float.round (x *. dpr))
              ~y:(Float.round (y *. dpr))
              ~angle
        | Disc d ->
            gl##useProgram gpu.round.program;
            Line_program.set_colour gl gpu.fill d.fill;
            Line_program.set_colour gl gpu.stroke d.stroke;
            let r = d.r *. dpr and hw = d.width *. dpr /. 2. in
            gl##uniform2f gpu.radius (Js.float r) (Js.float hw);
            let e = r +. hw +. 1. in
            draw gpu.round (-.e, -.e, e, e) ~x:(d.x *. dpr) ~y:(d.y *. dpr)
              ~angle:0.)
      items
  end
