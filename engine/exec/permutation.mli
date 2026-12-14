(** Sort permutations of in-memory columns.

    Keys of [int], [bool] and [string] columns are turned into order-preserving
    unsigned integers (ints offset by their minimum, strings ranked among the
    codes present, a null as 0), packed into as few 64-bit words as their ranges
    allow, and sorted by LSD radix sort ({!Engine_kernels.Active.radix_sort}),
    least significant word first. An input already in order is detected in one
    pass. Keys with a [float] or list column take a stable comparison sort. *)

type order = Identity of int | I32 of Engine_buffer.int32s | Arr of int array

val sort_order : Column.any array -> int list -> order
(** [sort_order columns keys]: the sort permutation, kept off-heap in [I32] for
    radix sort or as [Identity n] when already sorted, avoiding an [n]-element
    OCaml array. *)

val sort : Column.any array -> int list -> int array
(** [sort columns keys]: the row indices in the order of the columns at
    positions [keys] (lexicographic, nulls first), equal rows in their original
    order. *)

val sort_by_comparison : Column.any array -> int list -> int array
(** The same, by comparison sort only: the oracle of {!sort}. *)

val bit_width : int64 -> int
(** Number of significant bits of the value read as unsigned. *)
