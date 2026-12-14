(** Specialized in-place sorts on [int] arrays without comparator closures.

    Uses insertion sort for small ranges ([n <= 24]) and median-of-three
    introsort (Hoare partition + heapsort fallback) for larger ranges. *)

val sort_range : int array -> int -> int -> unit
(** [sort_range a lo hi] sorts [a.(lo .. hi - 1)] in ascending order. *)

val sort : int array -> unit
(** [sort a] sorts [a] in ascending order. *)

val sort_by_key : int array -> int array -> int -> unit
(** [sort_by_key order keys n] sorts [order.(0 .. n - 1)] by ascending
    [keys.(order.(i))]. *)

val sort_by_key2 : int array -> int array -> int array -> int -> unit
(** [sort_by_key2 order k1 k2 n] sorts [order.(0 .. n - 1)] lexicographically by
    ascending [(k1.(order.(i)), k2.(order.(i)))]. *)
