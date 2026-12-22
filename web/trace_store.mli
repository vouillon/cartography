(** The GPX traces kept in the browser (IndexedDB), one record each, and the
    files they come from. *)

open Js_of_ocaml

type record = Js.Unsafe.any
(** [{ id, added, name, seconds, colour, active, segs, wpts }]: [segs] has the
    [lon, lat, height or NaN, ...] of each segment ([Float64Array]), [wpts] the
    [[name, lon, lat]]. Checked when read: safe to convert. *)

val load : unit -> record list Promise.t
(** Oldest first; none if the browser refuses. Moves here the track that
    versions with a single one kept in [localStorage]. *)

val write : record -> bool Promise.t
(** Adds or replaces the record; [false] if the browser refused. *)

val remove : string -> unit Promise.t

type file = { name : string; trace : (record, string) result }
(** A trace read, without [id], [added], [colour] and [active], or what is
    wrong. *)

val read : File.fileList Js.t -> file list Promise.t
(** In a worker: the page goes on meanwhile. *)

val shared : unit -> file list Promise.t
(** The files other apps shared with this one, received by the service worker
    ([sw.js]); each is given once. *)

val on_launch : (file list -> unit) -> unit
(** Files opened with the installed app from the system's file manager. *)
