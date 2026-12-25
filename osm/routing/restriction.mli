(** Turn restrictions (the relations [type=restriction]), for the car.

    Read:
    - the value of [restriction:motorcar], else [restriction:motor_vehicle],
      [restriction:vehicle], [restriction]: the first one present. [no_...]
      forbids a turn, [only_...] every other one. Those with a condition
      ([restriction:conditional], ...) or for other vehicles are not read;
    - [except]: a list of vehicles; with [motorcar], [motor_vehicle] or
      [vehicle] the restriction is not for cars;
    - the members [from] and [to] (ways), and [via] (a node, or ways). A
      relation that lacks one of the three, or a way of the graph, is ignored.
      Several [from] or [to] give all the pairs. *)

val tag_keys : string array
(** The keys read. *)

val kind_of_tags : (string -> string option) -> bool option
(** From the tags of a relation (a function of the key), whether it restricts
    the turns of cars: [Some only], [only] telling [only_...] from [no_...]. *)

type role = From | To | Via_node | Via_way

val role_of : member_type:string -> role:string -> role option

type edge = {
  way : int;
  piece : int;
  source : int;
  target : int;
  forward : bool;  (** Open to cars from source to target. *)
  backward : bool;
}
(** An edge of the graph, its ends as nodes or vertices. *)

type step = { edge : edge; reversed : bool }
(** An edge followed from its source, or [reversed]. *)

val sequences : members:(role * int) list -> edges:edge list -> step list list
(** The turns of a restriction, each as the edges followed: one of [from], those
    between, one of [to]; all of them open. [members] in the order of the
    relation; [edges]: those of its ways (each once).

    Via a node: every edge of [from] that arrives there with every edge of [to]
    that leaves it; when both are one way that goes on past the node, only with
    itself, turning round. A node inside an edge is no junction of the graph:
    nothing. Via ways: from an end of an edge of [from] that is one of the first
    [via] to an end of [to] that is one of the last, by the shortest path of
    their edges (the fewest edges, then the least ways, pieces and directions,
    in the order of the path). *)
