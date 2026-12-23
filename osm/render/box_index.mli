(** The boxes nearest to another, in logarithmic time: what {!Route_patch} looks
    for among all the chunks of an old pack.

    The distance of two boxes is the sum of those of their four sides, so a box
    is a point in dimension 4; a k-d tree on these points gives the very answer
    of a comparison with every box, ties included. *)

type box = { x0 : int; y0 : int; x1 : int; y1 : int }
(** Empty if [x0 > x1]. *)

val nothing : box
val is_empty : box -> bool

val distance : box -> box -> int
(** 0 between two empty boxes, [max_int] between an empty one and another. *)

type t

val create : box array -> int array -> t
(** [create boxes items]: of the boxes of [items], positions in [boxes] in
    increasing order. Some 35 bytes per item, [items] included. The searches do
    not modify it: several domains can make some at once.
    @raise Invalid_argument
      if a coordinate or an item does not fit in 32 bits, or the items are not
      in order. *)

val nearest : t -> int -> box -> int list
(** [nearest t n box]: the [n] items (all, if there are fewer) whose boxes are
    the least distant from [box], the nearest first, those at a same distance in
    increasing order. *)
