(** The routes between two points, without drawing anything. Several can be
    asked at the same time from the same runtime, but not from that of a
    {!Route_ui}, which relies on what it has put there. *)

type route = {
  duration : float;  (** Seconds. *)
  length : float;  (** Metres. *)
  line : (float * float) array;  (** In the frame of the pack. *)
}

type t = { route : route;  (** The best. *) alternatives : route list }
type failure = No_route | Data_unavailable

val find :
  Routing.t ->
  metric:int ->
  origin:float * float ->
  destination:float * float ->
  (t, failure) result Js_of_ocaml.Promise.t
(** Between two points of the frame of the pack ({!Routing.header}). [metric]:
    the index of the profile. Without the data for the alternatives, only the
    best route is given. *)

val max_alternatives : int

val max_search_m : Routing.t -> metric:int -> float
(** The length of the longest route whose alternatives are looked for: the
    search holds the page. *)
