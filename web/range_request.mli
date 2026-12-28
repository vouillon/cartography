(** Requests for a range of a data file. *)

open Js_of_ocaml

val fetch :
  ?signal:Js.Unsafe.any ->
  ?browser_cache:bool ->
  string ->
  first:float ->
  last:float ->
  Fetch.response Js.t Promise.t
(** Bytes [first] to [last], included, of a URL. They do not go through the
    browser's cache, unless [browser_cache]: Chrome locks the entry of a URL
    there until the answer starts, so that the ranges of a file asked for
    together would be sent one at a time, each a round trip after the one
    before. What is worth keeping is in the store. *)
