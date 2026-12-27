(** String dictionaries: the storage of [string] columns.

    A dictionary maps each distinct string to a dense code. It only grows, so a
    code, once given, stays valid, and no string has two codes. Codes carry no
    order: comparing two strings for order always compares the strings. Two
    columns can compare codes for equality only when they share the same
    dictionary.

    A dictionary may start from a read-only base held in off-heap buffers
    (typically a memory-mapped file): its strings are then read in place, and
    the hash index used by {!find} and {!add} is built on first use. {!find} and
    {!add} may be called from several domains (they take a lock); {!get} and
    {!compare} read without locking, which is safe for codes obtained before. *)

type t

type chars =
  (char, Bigarray.int8_unsigned_elt, Bigarray.c_layout) Bigarray.Array1.t

val create : unit -> t

val of_array : string array -> t * int array * bool
(** Builds a dictionary from [table] in a single unlocked pass, returning
    [(dict, codes, identity)] where [codes.(i)] is the code of [table.(i)] and
    [identity] is [true] iff [codes.(i) = i] for all [i]. *)

val of_buffers : data:chars -> ends:Engine_buffer.int64s -> t
(** A dictionary whose first strings are
    [String.sub data ends.{i-1} (ends.{i} - ends.{i-1})] ([ends.{-1}] being 0),
    followed by those added later. The buffers are shared, not copied, and must
    not change. A duplicated string raises [Invalid_argument] when the index is
    built.
    @raise Invalid_argument if the ends decrease or go past [data]. *)

val of_packed_strings : data:string -> offsets:Engine_buffer.int32s -> t
(** A read-mostly off-heap dictionary built directly from a packed string table
    [data] and increasing [n + 1] byte offsets [offsets.{0} .. offsets.{n}],
    without allocating per-string OCaml values or building a hash index. *)

val add : t -> string -> int
(** The code of the string, adding it if needed. *)

val can_defer_intern : dst:t -> src:t -> bool
(** Whether [src] can be pre-interned into [dst] via {!intern_codes} so
    subsequent {!remap_codes} calls run lock-free in parallel without touching
    [dst.lock]. *)

val pre_intern : dst:t -> src:t -> unit
(** Lock-free parallel pre-interning: probes [src]'s strings against [dst]'s
    latest frozen hot-prefix snapshot and populates hits in [src]'s cached remap
    table without acquiring [dst.lock] or modifying [dst]. Misses remain [-1]
    and are resolved in exact order by {!intern_codes}. Caller must hold
    exclusive ownership of [src]. *)

val intern_codes :
  dst:t ->
  src:t ->
  src_codes:Engine_buffer.int32s ->
  pos:int ->
  len:int ->
  ?validity:Engine_buffer.uint8s ->
  unit ->
  unit
(** Interns every distinct string referenced by [src_codes] in
    [\[pos, pos + len)] into [dst] in exact first-seen order and caches the
    resulting code map on [src] so later {!remap_codes} calls translate codes
    lock-free in parallel. *)

val remap_codes :
  dst:t ->
  src:t ->
  src_codes:Engine_buffer.int32s ->
  pos:int ->
  dst_codes:Engine_buffer.int32s ->
  dpos:int ->
  len:int ->
  ?validity:Engine_buffer.uint8s ->
  unit ->
  unit
(** Translates [len] codes from [src] (starting at [pos]) into [dst] (written at
    [dpos]), interning each distinct string into [dst] in exact first-seen order
    under a single lock. Null rows (where [validity] is 0) write [0l] without
    interning. *)

val remap_rows :
  dst:t ->
  src:t ->
  src_codes:Engine_buffer.int32s ->
  rows:int array ->
  dst_codes:Engine_buffer.int32s ->
  dpos:int ->
  len:int ->
  ?validity:Engine_buffer.uint8s ->
  unit ->
  unit
(** Like {!remap_codes}, but gathers scattered rows [rows.(0 .. len - 1)] under
    a single lock and shared remap table. *)

val remap_list_rows :
  dst:t ->
  src:t ->
  src_offsets:Engine_buffer.int64s ->
  src_codes:Engine_buffer.int32s ->
  rows:int array ->
  dst_codes:Engine_buffer.int32s ->
  dpos:int ->
  len:int ->
  total_elems:int ->
  unit
(** Translates the concatenated list slices of [rows.(0 .. len - 1)] from [src]
    into [dst] under a single lock and shared remap table. *)

val remap_chunks :
  dst:t ->
  uniq_dicts:t array ->
  dict_idx:int array ->
  chunk_codes:Engine_buffer.int32s array ->
  validities:Engine_buffer.uint8s option array ->
  no_validity:bool ->
  nulls:bool ->
  ids:int array ->
  offsets:int array ->
  dst_codes:Engine_buffer.int32s ->
  unit
(** Translates scattered multi-chunk string rows into [dst] in exact row order
    under a single lock. Rows with [ids.(k) < 0] or null validity write [0l]
    without interning. *)

val remap_list_chunks :
  dst:t ->
  uniq_dicts:t array ->
  dict_idx:int array ->
  chunk_offs:Engine_buffer.int64s array ->
  chunk_codes:Engine_buffer.int32s array ->
  validities:Engine_buffer.uint8s option array ->
  no_validity:bool ->
  nulls:bool ->
  ids:int array ->
  offsets:int array ->
  dst_codes:Engine_buffer.int32s ->
  total_elems:int ->
  unit
(** Translates scattered multi-chunk [string list] rows into [dst] in exact
    row/element order under a single lock. *)

val find : t -> string -> int option

val get : t -> int -> string
(** @raise Invalid_argument if the code is not in the dictionary. *)

val byte_length : t -> int -> int
(** Byte length of string [code], without allocating a string. *)

val blit_bytes : t -> int -> bytes -> int -> unit
(** Copy the bytes of string [code] into [dst] starting at [dst_pos], without
    allocating an intermediate OCaml string. *)

val compare : t -> int -> t -> int -> int
(** [compare d1 c1 d2 c2] compares string [c1] of [d1] with string [c2] of [d2],
    in byte order (as [String.compare]), without copying the strings. *)

val check_sorted_i64 :
  Engine_buffer.int64s ->
  Engine_buffer.int32s ->
  t ->
  pos:int ->
  len:int ->
  strict:bool ->
  int
(** Checks that [(x0, dict[codes])] is sorted (and strictly increasing when
    [strict]) over [\[pos, pos + len)]. Returns [0] if valid, [+i] for an order
    violation at [i], or [-i] for a duplicate at [i]. *)

val check_sorted_i32 :
  Engine_buffer.int32s ->
  Engine_buffer.int32s ->
  t ->
  pos:int ->
  len:int ->
  strict:bool ->
  int

val id : t -> int
(** Unique monotonic identifier for this dictionary (usable as a cache key
    without pinning the dictionary in memory). *)

val size : t -> int

val payload_bytes : t -> int
(** Approximate byte size of the strings and end offsets held by the dictionary.
*)

val snapshot_buffers : t -> chars * int * Engine_buffer.int64s * int
(** Returns [(data, data_bytes, ends, n)] containing the packed bytes and end
    offsets of all [n] strings currently in the dictionary. *)

val base_size : t -> int
(** Number of strings in the base given to {!of_buffers} (0 for {!create}). *)

val set_persistent : t -> unit
(** Marks the dictionary as one whose codes are stored (a database's): the order
    in which strings are added to it must not depend on scheduling. *)

val persistent : t -> bool
