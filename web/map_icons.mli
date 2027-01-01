(** The drawings of the icons of a map that has them in a file of their own
    ({!Map_format.Map_manifest.has_icons_file}). *)

open Js_of_ocaml

type t = { url : string;  (** Of the file. *) drawings : string }

val load : Map_format.Map_manifest.t -> url:string -> t option Promise.t
(** [url]: that of the manifest. [None] for a map without such a file. Tried
    again, later and later, until it is there. *)

val fill : t -> Label_layer.t -> bool
(** The icons of these labels are blank until then. [false], and a message on
    the console, when the file is not that of these icons. *)
