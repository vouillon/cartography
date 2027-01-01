(** What draws a map without the viewer: its renderer, its names, the workers
    that decode and place them, and the lines over it. *)

open Js_of_ocaml

type files = {
  data : string;  (** The address of the manifest. *)
  assets : string;  (** That of the directory of the programs. *)
  manifest : Typed_array.arrayBuffer Js.t;
  pages : Map_pages.t;
  icons : Map_icons.t option Promise.t;
  font : Map_font.t option;
  icon_scale : float;  (** Applied in the manifest of these pages already. *)
  decoder : Tri_wasm.t * Tri_wasm.module_;
}
(** All that is fetched only once. *)

val fetch :
  data:string ->
  assets:string ->
  font:Map_font.t option Promise.t ->
  icon_scale:float ->
  files Promise.t

type t = {
  gl : Gl.ctx;
  renderer : Chunk_renderer.t;
  loader : Chunk_loader.t;
  labels : Label_layer.t;
  route_layer : Overlay.layer;
  alternative_layers : Overlay.layer list;  (** Under the route. *)
  decode_worker : Decode_worker.t option;
  label_worker : Label_remote.t;
}
(** All that is lost with the WebGL context. *)

val create :
  files -> Dom_html.canvasElement Js.t -> on_change:(unit -> unit) -> t
(** [on_change]: there is something new to draw.
    @raise Failure without WebGL2. *)

val stop : t -> unit
(** Its requests and its workers. *)
