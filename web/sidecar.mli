(** Optional files beside a chunked map: [<stem>.<kind>.json]. *)

val url : map_url:string -> string -> string

val probe : string -> (unit -> unit) -> unit
(** Calls back once if the file is there, without reading it; also without a
    network, since it may be in the page's cache. *)
