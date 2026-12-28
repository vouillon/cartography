(** The length of whole rivers, from those of their ways: what tells the few
    long rivers drawn on the map of a country from the many ways with
    [waterway=river] (14,600 rivers in France, 127 of them of 100 km or more).

    A river is a relation [type=waterway] that is not a canal, a drain or a
    ditch, with its members that are rivers or canals (the canalised stretches),
    but for the side channels, told by their roles. The rivers
    ([waterway=river]) that are in no such relation are grouped by name, from
    end to end. *)

open Engine

val compute : Db.t -> lines:Table.t -> int Hashtbl.Make(Int).t
(** The ways of the rivers of {!least} metres or more, each with the length in
    metres of its river: the longest of them for a way on two. *)

val least : int
(** The least length of a river with a class of its own ({!Style.long_river}).
*)
