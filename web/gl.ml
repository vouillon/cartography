open Js_of_ocaml

type ctx = WebGL2.renderingContext Js.t

exception Error of string

let lost (gl : ctx) = Js.to_bool (Js.Unsafe.meth_call gl "isContextLost" [||])
let max_recorded = 256
let recorded = ref []
let recorded_count = ref 0

let report msg =
  if !recorded_count < max_recorded then begin
    recorded := msg :: !recorded;
    incr recorded_count
  end;
  Console.console##error (Js.string msg)

let errors () = List.rev !recorded

let nullable_string (v : Js.Unsafe.any) ~default =
  if Js.Unsafe.equals v Js.null || Js.Unsafe.equals v Js.undefined then default
  else Js.to_string (Js.Unsafe.coerce v)

let create ?(msaa = true) ?(depth = false) canvas =
  let attrs = WebGL.defaultContextAttributes in
  attrs##.antialias := Js.bool msaa;
  attrs##.alpha := Js._false;
  attrs##.depth := Js.bool depth;
  attrs##.stencil := Js.bool depth;
  attrs##.premultipliedAlpha := Js._true;
  match Js.Opt.to_option (WebGL2.getContextWithAttributes canvas attrs) with
  | Some gl -> gl
  | None -> failwith "WebGL2 is not available"

let hand_over (canvas : Dom_html.canvasElement Js.t) :
    Dom_html.canvasElement Js.t =
  if
    Js.Optdef.test
      (Js.Unsafe.get canvas (Js.string "transferControlToOffscreen"))
  then Js.Unsafe.meth_call canvas "transferControlToOffscreen" [||]
  else failwith "no transferControlToOffscreen"

let surface (gl : ctx) : Dom_html.canvasElement Js.t =
  Js.Unsafe.get gl (Js.string "canvas")

let error_name (gl : ctx) e =
  if e == gl##._INVALID_ENUM_ then "INVALID_ENUM"
  else if e == gl##._INVALID_VALUE_ then "INVALID_VALUE"
  else if e == gl##._INVALID_OPERATION_ then "INVALID_OPERATION"
  else if e == gl##._INVALID_FRAMEBUFFER_OPERATION_ then
    "INVALID_FRAMEBUFFER_OPERATION"
  else if e == gl##._OUT_OF_MEMORY_ then "OUT_OF_MEMORY"
  else if e == gl##._CONTEXT_LOST_WEBGL_ then "CONTEXT_LOST_WEBGL"
  else
    Printf.sprintf "GL error %s"
      (Js.to_string
         (Js.Unsafe.fun_call Js.Unsafe.global##._String
            [| Js.Unsafe.inject e |]))

let check (gl : ctx) where =
  let e = gl##getError in
  if e != gl##._NO_ERROR_ then
    report (Printf.sprintf "WebGL %s after %s" (error_name gl e) where)

let compile (gl : ctx) kind source =
  let s = gl##createShader kind in
  gl##shaderSource s (Js.string source);
  gl##compileShader s;
  s

type pending_program = {
  name : string;
  p : WebGL.program Js.t;
  vs : WebGL.shader Js.t;
  fs : WebGL.shader Js.t;
}

let start_program (gl : ctx) ~name ~vertex ~fragment =
  let vs = compile gl gl##._VERTEX_SHADER_ vertex in
  let fs = compile gl gl##._FRAGMENT_SHADER_ fragment in
  let p = gl##createProgram in
  gl##attachShader p vs;
  gl##attachShader p fs;
  gl##linkProgram p;
  { name; p; vs; fs }

let finish_program (gl : ctx) { name; p; vs; fs } =
  let linked = Js.to_bool (gl##getProgramParameter p gl##._LINK_STATUS_) in
  let err =
    if linked then None
    else
      let shader_err tag s =
        if Js.to_bool (gl##getShaderParameter s gl##._COMPILE_STATUS_) then None
        else
          Some
            (Printf.sprintf "shader %s (%s): %s" name tag
               (nullable_string
                  (Js.Unsafe.inject (gl##getShaderInfoLog s))
                  ~default:"(context lost)"))
      in
      match shader_err "vertex" vs with
      | Some e -> Some e
      | None -> (
          match shader_err "fragment" fs with
          | Some e -> Some e
          | None ->
              Some
                (Printf.sprintf "program %s: %s" name
                   (nullable_string
                      (Js.Unsafe.inject (gl##getProgramInfoLog p))
                      ~default:"(context lost)")))
  in
  gl##detachShader p vs;
  gl##detachShader p fs;
  gl##deleteShader vs;
  gl##deleteShader fs;
  match err with
  | None -> p
  | Some msg ->
      gl##deleteProgram p;
      raise (Error msg)

let program (gl : ctx) ~name ~vertex ~fragment =
  start_program gl ~name ~vertex ~fragment |> finish_program gl

let attrib (gl : ctx) p name =
  let a = gl##getAttribLocation p (Js.string name) in
  if a < 0 then raise (Error ("no attribute " ^ name));
  a

let uniform (gl : ctx) p name =
  let u : 'a WebGL.uniformLocation Js.t Js.opt =
    Js.Unsafe.meth_call gl "getUniformLocation"
      [| Js.Unsafe.inject p; Js.Unsafe.inject (Js.string name) |]
  in
  Js.Opt.get u (fun () -> raise (Error ("no uniform " ^ name)))

(* Null, that setting ignores, when the program does without it. *)
let uniform_if_used (gl : ctx) p name : 'a WebGL.uniformLocation Js.t =
  Js.Unsafe.meth_call gl "getUniformLocation"
    [| Js.Unsafe.inject p; Js.Unsafe.inject (Js.string name) |]

let typed_array kind ba =
  Typed_array.from_genarray kind (Bigarray.genarray_of_array1 ba)

let static_buffer (gl : ctx) target data =
  let b = gl##createBuffer in
  gl##bindBuffer target b;
  gl##bufferData target data gl##._STATIC_DRAW_;
  b

let renderer_name (gl : ctx) =
  match
    Js.Opt.to_option (gl##getExtension (Js.string "WEBGL_debug_renderer_info"))
  with
  | Some ext ->
      let code : int =
        Js.Unsafe.get ext (Js.string "UNMASKED_RENDERER_WEBGL")
      in
      nullable_string
        (Js.Unsafe.meth_call gl "getParameter" [| Js.Unsafe.inject code |])
        ~default:"unknown"
  | None ->
      nullable_string
        (Js.Unsafe.meth_call gl "getParameter"
           [| Js.Unsafe.inject gl##._RENDERER |])
        ~default:"unknown"

let mat2_buf = new%js Typed_array.float32Array 4

(* From metres to clip units on the turned map: [sx] and [sy] clip units per metre along
   the screen's axes. *)
let turned_scale (gl : ctx) loc ~cos ~sin ~sx ~sy =
  Typed_array.set mat2_buf 0 (Js.float (cos *. sx));
  Typed_array.set mat2_buf 1 (Js.float (sin *. sy));
  Typed_array.set mat2_buf 2 (Js.float (-.sin *. sx));
  Typed_array.set mat2_buf 3 (Js.float (cos *. sy));
  ignore
    (Js.Unsafe.meth_call gl "uniformMatrix2fv"
       [|
         Js.Unsafe.inject loc;
         Js.Unsafe.inject Js._false;
         Js.Unsafe.inject mat2_buf;
       |]
      : Js.Unsafe.any)
