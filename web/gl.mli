(** A thin layer over WebGL2: context creation, shader programs, buffers
    uploaded from Bigarrays, error collection. Everything else is called
    directly on the context. *)

open Js_of_ocaml

type ctx = WebGL2.renderingContext Js.t

exception Error of string
(** A shader program which cannot be used: refused by the driver, or without
    what the code asks of it. *)

val lost : ctx -> bool
(** The context is lost: then every program fails. *)

val create : ?msaa:bool -> ?depth:bool -> Dom_html.canvasElement Js.t -> ctx
(** A WebGL2 context with MSAA ([antialias], unless [~msaa:false]), optional
    depth buffer ([~depth:true], default [false]), no alpha channel nor stencil
    buffer.
    @raise Failure if WebGL2 is not available. *)

val hand_over : Dom_html.canvasElement Js.t -> Dom_html.canvasElement Js.t
(** The canvas out of the page ([OffscreenCanvas]) whose picture this one shows
    from now on: that to make the context of, see {!Frame_clock}. Of the type of
    a canvas for [width], [height] and the events of the context only. There is
    no way back.
    @raise Failure if the browser cannot. *)

val surface : ctx -> Dom_html.canvasElement Js.t
(** The canvas the context was made of: that has its size and its events. *)

type pending_program
(** A shader program whose compile and link have been submitted to the driver
    without yet querying [LINK_STATUS]. *)

val start_program :
  ctx -> name:string -> vertex:string -> fragment:string -> pending_program
(** Submits vertex/fragment compilation and [linkProgram] without stalling. Pair
    with {!finish_program} after submitting a batch so the driver can compile
    multiple programs in parallel. *)

val finish_program : ctx -> pending_program -> WebGL.program Js.t
(** Checks link status, detaches/deletes the shader objects, and returns the
    linked program.
    @raise Error with the info log. *)

val program :
  ctx -> name:string -> vertex:string -> fragment:string -> WebGL.program Js.t
(** Compiles and links.
    @raise Error with the info log. *)

val attrib : ctx -> WebGL.program Js.t -> string -> int
(** @raise Error if the program has no such active attribute. *)

val uniform :
  ctx -> WebGL.program Js.t -> string -> 'a WebGL.uniformLocation Js.t
(** @raise Error if the program has no such active uniform. *)

val uniform_if_used :
  ctx -> WebGL.program Js.t -> string -> 'a WebGL.uniformLocation Js.t
(** The same, but to set it does nothing when the program does not use it: a
    driver removes those whose value cannot matter. *)

val typed_array :
  ('t, 'b, 'e) Typed_array.kind ->
  ('b, 'e, Bigarray.c_layout) Bigarray.Array1.t ->
  ('t, 'b, 'e) Typed_array.typedArray Js.t
(** The typed array behind a Bigarray: the same memory, no copy (with
    wasm_of_ocaml and js_of_ocaml, a Bigarray is a typed array plus a header).
*)

val static_buffer :
  ctx ->
  WebGL.bufferTarget ->
  #Typed_array.arrayBufferView Js.t ->
  WebGL.buffer Js.t
(** A buffer with [STATIC_DRAW] contents, left bound to the target. *)

val check : ctx -> string -> unit
(** Records [getError] (if any) with a context message: see {!errors}. *)

val errors : unit -> string list
(** GL errors and failures recorded so far, oldest first; each is also logged
    with [console.error]. *)

val report : string -> unit
(** Records an error message. *)

val renderer_name : ctx -> string
(** The GPU, from [WEBGL_debug_renderer_info] when available (it tells a real
    GPU from SwiftShader), else [RENDERER]. *)

val turned_scale :
  ctx ->
  [ `mat2 ] WebGL.uniformLocation Js.t ->
  cos:float ->
  sin:float ->
  sx:float ->
  sy:float ->
  unit
(** Sets the matrix from metres (east, north) to clip units on the map turned by
    a bearing, [sx] and [sy] being the clip units per metre along the screen's
    axes. *)
