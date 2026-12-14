(** Pages: the encoding of one row group of one column, as 64-bit words.

    Layout (every field one word, little-endian):
    {v
    page      := rows null_count [validity: packed_words(rows, 1)] data
    data(int) := ints(rows)
    data(float)  := rows words (IEEE bits)
    data(bool)   := packed_words(rows, 1) words
    data(string) := ints(rows)                       (codes in the database dictionary)
    data(T list) := ints(rows) page(T)               (element counts, then the elements)
    ints(n)   := 0 (plain) n words
               | 1 (frame of reference) block*        blocks of 128 values
               | 2 (delta) first block*               blocks of 128 of the n - 1 deltas
               | 3 (runs) r ints(r) ints(r)           run values, then run lengths
    block     := base width packed_words(m, width)    (m <= 128 values: base + bits)
    v}
    Validity bits are 1 for a value, 0 for a null; the value under a null is
    unspecified. For each [ints], the encoder picks the smallest encoding (runs
    are not nested): a column of small or slowly increasing integers takes a few
    bits per value, a sorted column with repeated values (the owner column of a
    tag table) a few bits per run. Arithmetic wraps modulo 2{^ 64}, so every
    value round-trips. *)

val encode : ?fast:bool -> Words.t -> 'a Column.t -> unit
(** Appends the page of the whole column. When [~fast:true] (for ephemeral
    scratch spills), integers are written plain without compression trials so
    both write and zero-copy mmap read do minimal CPU work. *)

val encode_with_stats :
  ?fast:bool -> Words.t -> 'a Column.t -> int * (int64 * int64) option
(** Like {!encode}, also returning [(null_count, zone)] computed during encoding
    without re-scanning non-null integer columns. When [~fast:true], returns
    [(0, None)]. *)

val decode :
  ?zone:int64 * int64 ->
  'a Type.t ->
  dict:Dict.t ->
  Engine_buffer.int64s ->
  pos:int ->
  len:int ->
  rows:int ->
  'a Column.t
(** Decodes the page held in words [\[pos, pos + len)], which must have [rows]
    rows. Plain integers are not copied: the column shares the words. String
    codes must be below [Dict.size dict].
    @raise Storage_error.Error if the page is malformed. *)

val zone : 'a Column.t -> (int64 * int64) option
(** Minimum and maximum of the non-null values of an [int], [float] (as bits) or
    [bool] column; [None] for other types or when every value is null. *)
