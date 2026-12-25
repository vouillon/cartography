(** A coverage drawn at a fraction of the resolution, then blurred: a soft
    distance to its edges, for the shade of the shores ({!Shore}) and of the
    buildings ({!Extrude}). *)

open Js_of_ocaml

type t

val quad : string
(** A vertex shader that covers the target with 3 vertices. *)

val create : Gl.ctx -> name:string -> t

val start : t -> w:int -> h:int -> unit
(** Binds and clears a coverage of [w] by [h] texels, antialiased. *)

val finish : t -> sigma:float -> WebGL.texture Js.t
(** The coverage blurred, by a Gaussian of [sigma] texels: valid until the next
    {!start}. Leaves the blending disabled, a target bound with its viewport,
    and the unit 0 active. A vertex array must be bound. *)

val spare : t -> WebGL.framebuffer Js.t * WebGL.texture Js.t
(** Another target of that size, that is written by the next {!finish}. *)
