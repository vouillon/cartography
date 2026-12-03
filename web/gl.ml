open Js_of_ocaml

type ctx = WebGL2.renderingContext Js.t

let recorded = ref []

let report msg =
  recorded := msg :: !recorded;
  Console.console##error (Js.string msg)

let errors () = List.rev !recorded

let create ?(msaa = true) ?(stencil = false) canvas =
  let attrs = WebGL.defaultContextAttributes in
  attrs##.antialias := Js.bool msaa;
  attrs##.alpha := Js._false;
  attrs##.depth := Js._false;
  attrs##.stencil := Js.bool stencil;
  attrs##.premultipliedAlpha := Js._true;
  match Js.Opt.to_option (WebGL2.getContextWithAttributes canvas attrs) with
  | Some gl -> gl
  | None -> failwith "WebGL2 is not available"

let error_name (gl : ctx) e =
  if e = gl##._INVALID_ENUM_ then "INVALID_ENUM"
  else if e = gl##._INVALID_VALUE_ then "INVALID_VALUE"
  else if e = gl##._INVALID_OPERATION_ then "INVALID_OPERATION"
  else if e = gl##._OUT_OF_MEMORY_ then "OUT_OF_MEMORY"
  else "GL error"

let check (gl : ctx) where =
  let e = gl##getError in
  if e <> gl##._NO_ERROR_ then report (Printf.sprintf "WebGL %s after %s" (error_name gl e) where)

let shader (gl : ctx) ~name kind source =
  let s = gl##createShader kind in
  gl##shaderSource s (Js.string source);
  gl##compileShader s;
  if not (Js.to_bool (gl##getShaderParameter s gl##._COMPILE_STATUS_)) then
    failwith (Printf.sprintf "shader %s: %s" name (Js.to_string (gl##getShaderInfoLog s)));
  s

let program (gl : ctx) ~name ~vertex ~fragment =
  let p = gl##createProgram in
  gl##attachShader p (shader gl ~name:(name ^ " (vertex)") gl##._VERTEX_SHADER_ vertex);
  gl##attachShader p (shader gl ~name:(name ^ " (fragment)") gl##._FRAGMENT_SHADER_ fragment);
  gl##linkProgram p;
  if not (Js.to_bool (gl##getProgramParameter p gl##._LINK_STATUS_)) then
    failwith (Printf.sprintf "program %s: %s" name (Js.to_string (gl##getProgramInfoLog p)));
  p

let attrib (gl : ctx) p name =
  let a = gl##getAttribLocation p (Js.string name) in
  if a < 0 then failwith ("no attribute " ^ name);
  a

let uniform (gl : ctx) p name = gl##getUniformLocation p (Js.string name)
let typed_array kind ba = Typed_array.from_genarray kind (Bigarray.genarray_of_array1 ba)

let static_buffer (gl : ctx) target data =
  let b = gl##createBuffer in
  gl##bindBuffer target b;
  gl##bufferData target data gl##._STATIC_DRAW_;
  b

let renderer_name (gl : ctx) =
  match Js.Opt.to_option (gl##getExtension (Js.string "WEBGL_debug_renderer_info")) with
  | Some ext ->
      let code : int = Js.Unsafe.get ext (Js.string "UNMASKED_RENDERER_WEBGL") in
      Js.to_string (Js.Unsafe.meth_call gl "getParameter" [| Js.Unsafe.inject code |])
  | None -> Js.to_string (Js.Unsafe.meth_call gl "getParameter" [| Js.Unsafe.inject gl##._RENDERER |])
