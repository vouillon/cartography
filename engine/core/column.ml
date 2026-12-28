module B = Engine_buffer
module A = Bigarray.Array1
module K = Engine_kernels.Active
module CP = Engine_kernels.Chunk_ptrs

type _ data =
  | Ints : B.int64s -> int data
  | Ints32 : B.int32s -> int data
  | Floats : B.float64s -> float data
  | Bools : B.uint8s -> bool data
  | Strings : { codes : B.int32s; dict : Dict.t } -> string data
  | Lists : { offsets : B.int64s; values : 'a t } -> 'a list data

and 'a t = {
  ty : 'a Type.t;
  length : int;
  data : 'a data;
  validity : B.uint8s option;
}

type any = Any : 'a t -> any

let ty c = c.ty
let length c = c.length
let data c = c.data
let validity c = c.validity

let is_null c i =
  match c.validity with None -> false | Some v -> A.get v i = 0

let rec get : type a. a t -> int -> a =
 fun c i ->
  match c.data with
  | Ints b -> Int64.to_int (A.get b i)
  | Ints32 b -> Int32.to_int (A.get b i)
  | Floats b -> A.get b i
  | Bools b -> A.get b i <> 0
  | Strings { codes; dict } -> Dict.get dict (Int32.to_int (A.get codes i))
  | Lists { offsets; values } -> (
      let lo = Int64.to_int (A.get offsets i)
      and hi = Int64.to_int (A.get offsets (i + 1)) in
      match values.data with
      | Ints b ->
          let rec loop k acc =
            if k < lo then acc
            else loop (k - 1) (Int64.to_int (A.unsafe_get b k) :: acc)
          in
          loop (hi - 1) []
      | Ints32 b ->
          let rec loop k acc =
            if k < lo then acc
            else loop (k - 1) (Int32.to_int (A.unsafe_get b k) :: acc)
          in
          loop (hi - 1) []
      | Floats b ->
          let rec loop k acc =
            if k < lo then acc else loop (k - 1) (A.unsafe_get b k :: acc)
          in
          loop (hi - 1) []
      | Bools b ->
          let rec loop k acc =
            if k < lo then acc else loop (k - 1) ((A.unsafe_get b k <> 0) :: acc)
          in
          loop (hi - 1) []
      | Strings { codes; dict } ->
          let rec loop k acc =
            if k < lo then acc
            else
              loop (k - 1)
                (Dict.get dict (Int32.to_int (A.unsafe_get codes k)) :: acc)
          in
          loop (hi - 1) []
      | Lists _ ->
          let rec loop k acc =
            if k < lo then acc else loop (k - 1) (get values k :: acc)
          in
          loop (hi - 1) [])

let rec getter : type a. a t -> int -> a =
 fun c ->
  match c.data with
  | Ints b -> fun i -> Int64.to_int (A.unsafe_get b i)
  | Ints32 b -> fun i -> Int32.to_int (A.unsafe_get b i)
  | Floats b -> fun i -> A.unsafe_get b i
  | Bools b -> fun i -> A.unsafe_get b i <> 0
  | Strings { codes; dict } ->
      fun i -> Dict.get dict (Int32.to_int (A.unsafe_get codes i))
  | Lists { offsets; values } -> (
      match values.data with
      | Ints b ->
          fun i ->
            let lo = Int64.to_int (A.unsafe_get offsets i)
            and hi = Int64.to_int (A.unsafe_get offsets (i + 1)) in
            let rec loop k acc =
              if k < lo then acc
              else loop (k - 1) (Int64.to_int (A.unsafe_get b k) :: acc)
            in
            loop (hi - 1) []
      | Ints32 b ->
          fun i ->
            let lo = Int64.to_int (A.unsafe_get offsets i)
            and hi = Int64.to_int (A.unsafe_get offsets (i + 1)) in
            let rec loop k acc =
              if k < lo then acc
              else loop (k - 1) (Int32.to_int (A.unsafe_get b k) :: acc)
            in
            loop (hi - 1) []
      | Floats b ->
          fun i ->
            let lo = Int64.to_int (A.unsafe_get offsets i)
            and hi = Int64.to_int (A.unsafe_get offsets (i + 1)) in
            let rec loop k acc =
              if k < lo then acc else loop (k - 1) (A.unsafe_get b k :: acc)
            in
            loop (hi - 1) []
      | Bools b ->
          fun i ->
            let lo = Int64.to_int (A.unsafe_get offsets i)
            and hi = Int64.to_int (A.unsafe_get offsets (i + 1)) in
            let rec loop k acc =
              if k < lo then acc
              else loop (k - 1) ((A.unsafe_get b k <> 0) :: acc)
            in
            loop (hi - 1) []
      | Strings { codes; dict } ->
          fun i ->
            let lo = Int64.to_int (A.unsafe_get offsets i)
            and hi = Int64.to_int (A.unsafe_get offsets (i + 1)) in
            let rec loop k acc =
              if k < lo then acc
              else
                loop (k - 1)
                  (Dict.get dict (Int32.to_int (A.unsafe_get codes k)) :: acc)
            in
            loop (hi - 1) []
      | Lists _ ->
          let gv = getter values in
          fun i ->
            let lo = Int64.to_int (A.unsafe_get offsets i)
            and hi = Int64.to_int (A.unsafe_get offsets (i + 1)) in
            let rec loop k acc =
              if k < lo then acc else loop (k - 1) (gv k :: acc)
            in
            loop (hi - 1) [])

let get_int_array (c : int list t) i =
  let (Lists { offsets; values }) = c.data in
  let lo = Int64.to_int (A.get offsets i)
  and hi = Int64.to_int (A.get offsets (i + 1)) in
  let len = hi - lo in
  if len = 0 then [||]
  else
    match values.data with
    | Ints b -> K.slice_i64_to_int_array b ~pos:lo ~len
    | Ints32 b -> K.slice_i32_to_int_array b ~pos:lo ~len

let list_length (c : 'a list t) i =
  let (Lists { offsets; _ }) = c.data in
  Int64.to_int (Int64.sub (A.get offsets (i + 1)) (A.get offsets i))

let int_list_min_max_opt (c : int list t) i =
  if i < 0 || i >= c.length then invalid_arg "Column.int_list_min_max_opt";
  match c.validity with
  | Some v when A.unsafe_get v i = 0 -> None
  | _ -> (
      let (Lists { offsets; values }) = c.data in
      let lo = Int64.to_int (A.unsafe_get offsets i)
      and hi = Int64.to_int (A.unsafe_get offsets (i + 1)) in
      let len = hi - lo in
      if len <= 0 then None
      else
        match values.data with
        | Ints b ->
            if len >= 16 then
              let mn, mx = K.min_max_int64 b ~pos:lo ~len in
              Some (Int64.to_int mn, Int64.to_int mx)
            else
              let v0 = Int64.to_int (A.unsafe_get b lo) in
              let rec go k mn mx =
                if k >= hi then Some (mn, mx)
                else
                  let v = Int64.to_int (A.unsafe_get b k) in
                  go (k + 1)
                    (if v < mn then v else mn)
                    (if v > mx then v else mx)
              in
              go (lo + 1) v0 v0
        | Ints32 b ->
            if len >= 16 then
              let mn, mx = K.min_max_int32 b ~pos:lo ~len in
              Some (Int32.to_int mn, Int32.to_int mx)
            else
              let v0 = Int32.to_int (A.unsafe_get b lo) in
              let rec go k mn mx =
                if k >= hi then Some (mn, mx)
                else
                  let v = Int32.to_int (A.unsafe_get b k) in
                  go (k + 1)
                    (if v < mn then v else mn)
                    (if v > mx then v else mx)
              in
              go (lo + 1) v0 v0)

let get_opt c i = if is_null c i then None else Some (get c i)

let value c i =
  if is_null c i then Value.Null else Value.of_typed c.ty (get c i)

let sub (type a) (c : a t) ~pos ~len : a t =
  if pos < 0 || len < 0 || pos + len > c.length then invalid_arg "Column.sub";
  let data : a data =
    match c.data with
    | Ints b -> Ints (B.sub b ~pos ~len)
    | Ints32 b -> Ints32 (B.sub b ~pos ~len)
    | Floats b -> Floats (B.sub b ~pos ~len)
    | Bools b -> Bools (B.sub b ~pos ~len)
    | Strings { codes; dict } -> Strings { codes = B.sub codes ~pos ~len; dict }
    | Lists { offsets; values } ->
        Lists { offsets = B.sub offsets ~pos ~len:(len + 1); values }
  in
  {
    c with
    length = len;
    data;
    validity = Option.map (B.sub ~pos ~len) c.validity;
  }

let rec bytes : type a. a t -> int =
 fun c ->
  let v = match c.validity with None -> 0 | Some _ -> c.length in
  v
  +
  match c.data with
  | Ints _ | Floats _ -> 8 * c.length
  | Ints32 _ -> 4 * c.length
  | Bools _ -> c.length
  | Strings _ -> 4 * c.length
  | Lists { offsets; values } ->
      (* Only the elements of these rows: a slice of a list column shares all the
         elements of the column it was cut from. *)
      let lo = Int64.to_int (A.get offsets 0)
      and hi = Int64.to_int (A.get offsets c.length) in
      (8 * (c.length + 1))
      +
      if lo = 0 && hi = values.length then bytes values
      else bytes (sub values ~pos:lo ~len:(hi - lo))

let cast (type a) (ty : a Type.t) (Any c) : a t =
  match Type.equal c.ty ty with
  | Some Equal -> c
  | None ->
      invalid_arg
        (Printf.sprintf "Column.cast: %s column used as %s"
           (Type.to_string c.ty) (Type.to_string ty))

let rec dict : type a. a t -> Dict.t option =
 fun c ->
  match c.data with
  | Strings { dict; _ } -> Some dict
  | Lists { values; _ } -> dict values
  | _ -> None

let compare_at (type a) (a : a t) i (b : a t) j =
  match (is_null a i, is_null b j) with
  | true, true -> 0
  | true, false -> -1
  | false, true -> 1
  | false, false -> (
      match (a.data, b.data) with
      | Strings x, Strings y ->
          let cx = Int32.to_int (A.get x.codes i)
          and cy = Int32.to_int (A.get y.codes j) in
          if x.dict == y.dict && cx = cy then 0
          else Dict.compare x.dict cx y.dict cy
      | _ -> Type.compare a.ty (get a i) (get b j))

(* ---- Columns over existing buffers ---- *)

let check_validity name n = function
  | Some v when B.length v <> n ->
      invalid_arg
        (Printf.sprintf "Column.%s: %d validity bytes for %d rows" name
           (B.length v) n)
  | _ -> ()

let of_ints ?validity b =
  check_validity "of_ints" (B.length b) validity;
  { ty = Type.Int; length = B.length b; data = Ints b; validity }

let of_ints32 ?validity b =
  check_validity "of_ints32" (B.length b) validity;
  { ty = Type.Int; length = B.length b; data = Ints32 b; validity }

let to_int64s (c : int t) =
  match c.data with
  | Ints b -> b
  | Ints32 b ->
      let n = c.length in
      let out = B.create B.int64 n in
      for i = 0 to n - 1 do
        A.unsafe_set out i (Int64.of_int32 (A.unsafe_get b i))
      done;
      out

let of_floats ?validity b =
  check_validity "of_floats" (B.length b) validity;
  { ty = Type.Float; length = B.length b; data = Floats b; validity }

let of_bools ?validity b =
  check_validity "of_bools" (B.length b) validity;
  { ty = Type.Bool; length = B.length b; data = Bools b; validity }

let of_codes ?validity dict codes =
  let n = B.length codes in
  check_validity "of_codes" n validity;
  let size = Dict.size dict in
  let valid i = match validity with None -> true | Some v -> A.get v i <> 0 in
  for i = 0 to n - 1 do
    let c = Int32.to_int (A.unsafe_get codes i) in
    if (c < 0 || c >= size) && valid i then
      invalid_arg
        (Printf.sprintf
           "Column.of_codes: code %d at row %d, dictionary of %d strings" c i
           size)
  done;
  { ty = Type.String; length = n; data = Strings { codes; dict }; validity }

let of_codes_unchecked ?validity dict codes =
  let n = B.length codes in
  check_validity "of_codes" n validity;
  { ty = Type.String; length = n; data = Strings { codes; dict }; validity }

let of_offsets ?validity offsets values =
  let n = B.length offsets - 1 in
  if n < 0 then invalid_arg "Column.of_offsets: no offsets";
  check_validity "of_offsets" n validity;
  if Option.is_some values.validity then
    invalid_arg "Column.of_offsets: elements with nulls";
  for i = 0 to n - 1 do
    if Int64.compare (A.get offsets i) (A.get offsets (i + 1)) > 0 then
      invalid_arg "Column.of_offsets: decreasing offsets"
  done;
  if
    Int64.compare (A.get offsets 0) 0L < 0
    || Int64.to_int (A.get offsets n) > values.length
  then invalid_arg "Column.of_offsets: offsets out of the elements";
  {
    ty = Type.List values.ty;
    length = n;
    data = Lists { offsets; values };
    validity;
  }

let of_offsets_unchecked ?validity offsets values =
  let n = B.length offsets - 1 in
  if n < 0 then invalid_arg "Column.of_offsets: no offsets";
  check_validity "of_offsets" n validity;
  {
    ty = Type.List values.ty;
    length = n;
    data = Lists { offsets; values };
    validity;
  }

(* ---- Builders ---- *)

let dummy_any_column = Any (of_bools (B.create B.uint8 0))

module Builder = struct
  type 'col column = 'col t
  type any_column = any

  (* Growable buffers: inline capacity check on the hot path, cold in-place realloc helper. *)
  let[@inline never] grow_i32_slow (buf : B.int32s) needed : B.int32s =
    let cap = A.dim buf in
    let cap' = max needed (2 * cap) in
    if cap > 0 then B.unsafe_realloc buf cap' else B.create B.int32 cap'

  let[@inline never] grow_i64_slow (buf : B.int64s) needed : B.int64s =
    let cap = A.dim buf in
    let cap' = max needed (2 * cap) in
    if cap > 0 then B.unsafe_realloc buf cap' else B.create B.int64 cap'

  let[@inline never] grow_f64_slow (buf : B.float64s) needed : B.float64s =
    let cap = A.dim buf in
    let cap' = max needed (2 * cap) in
    if cap > 0 then B.unsafe_realloc buf cap' else B.create B.float64 cap'

  let[@inline never] grow_u8_slow (buf : B.uint8s) needed : B.uint8s =
    let cap = A.dim buf in
    let cap' = max needed (2 * cap) in
    if cap > 0 then B.unsafe_realloc buf cap' else B.create B.uint8 cap'

  let[@inline always] grow_i32 (buf : B.int32s) needed =
    if needed <= A.dim buf then buf else grow_i32_slow buf needed

  let[@inline always] grow_i64 (buf : B.int64s) needed =
    if needed <= A.dim buf then buf else grow_i64_slow buf needed

  let[@inline always] grow_f64 (buf : B.float64s) needed =
    if needed <= A.dim buf then buf else grow_f64_slow buf needed

  let[@inline always] grow_u8 (buf : B.uint8s) needed =
    if needed <= A.dim buf then buf else grow_u8_slow buf needed

  let empty_i32 = B.create B.int32 0
  let empty_i64 = B.create B.int64 0
  let[@inline always] fits_i32 v = (v + 0x8000_0000) land lnot 0xffff_ffff = 0

  type int_store = {
    mutable is32 : bool;
    init_cap : int;
    mutable cap32 : int;
    mutable cap64 : int;
    mutable buf32 : B.int32s;
    mutable buf64 : B.int64s;
  }

  let[@inline never] ensure_i32_slow (s : int_store) needed =
    let cap = s.cap32 in
    let cap' = max needed (if cap = 0 then s.init_cap else 2 * cap) in
    let b' =
      if cap > 0 then B.unsafe_realloc s.buf32 cap' else B.create B.int32 cap'
    in
    s.buf32 <- b';
    s.cap32 <- cap'

  let[@inline always] ensure_i32 (s : int_store) needed =
    if needed > s.cap32 then ensure_i32_slow s needed

  let[@inline never] ensure_i64_slow (s : int_store) needed =
    let cap = s.cap64 in
    let cap' = max needed (if cap = 0 then s.init_cap else 2 * cap) in
    let b' =
      if cap > 0 then B.unsafe_realloc s.buf64 cap' else B.create B.int64 cap'
    in
    s.buf64 <- b';
    s.cap64 <- cap'

  let[@inline always] ensure_i64 (s : int_store) needed =
    if needed > s.cap64 then ensure_i64_slow s needed

  let[@inline never] promote_i64 (s : int_store) ~len ~needed =
    let cap = max needed (max s.init_cap (max 16 (2 * len))) in
    let b64 = B.create B.int64 cap in
    let b32 = s.buf32 in
    if len > 0 then
      begin if len > 8 then
        K.widen_i32_to_i64 ~src:b32 ~pos:0 ~dst:b64 ~dpos:0 ~len
      else
        for i = 0 to len - 1 do
          A.unsafe_set b64 i (Int64.of_int32 (A.unsafe_get b32 i))
        done
      end;
    if s.cap32 > 0 then ignore (B.try_destroy b32 : bool);
    s.is32 <- false;
    s.buf64 <- b64;
    s.cap64 <- cap;
    s.buf32 <- empty_i32;
    s.cap32 <- 0

  type float_store = { mutable buf : B.float64s; mutable fcap : int }
  type bool_store = { mutable buf : B.uint8s; mutable bcap : int }

  type string_store = {
    mutable codes : B.int32s;
    mutable scap : int;
    dict : Dict.t;
  }

  type _ store =
    | Ints : int_store -> int store
    | Floats : float_store -> float store
    | Bools : bool_store -> bool store
    | Strings : string_store -> string store
    | Lists : 'a list_store -> 'a list store

  and 'a list_store = {
    mutable offsets : B.int64s;
    mutable ocap : int;
    values : 'a t;
  }

  and 'a t = {
    ty : 'a Type.t;
    store : 'a store;
    mutable length : int;
    mutable validity : B.uint8s;
    mutable has_null : bool;
    nullable : bool;
  }

  type any = Any : 'a t -> any

  let initial = 16
  let empty_validity = B.create B.uint8 0

  let[@inline] ensure_f64 (s : float_store) needed =
    if needed > s.fcap then begin
      let nb = grow_f64 s.buf needed in
      s.buf <- nb;
      s.fcap <- A.dim nb
    end

  let[@inline] ensure_u8 (s : bool_store) needed =
    if needed > s.bcap then begin
      let nb = grow_u8 s.buf needed in
      s.buf <- nb;
      s.bcap <- A.dim nb
    end

  let[@inline] ensure_str (s : string_store) needed =
    if needed > s.scap then begin
      let nb = grow_i32 s.codes needed in
      s.codes <- nb;
      s.scap <- A.dim nb
    end

  let[@inline] ensure_offsets (s : _ list_store) needed =
    if needed > s.ocap then begin
      let nb = grow_i64 s.offsets needed in
      s.offsets <- nb;
      s.ocap <- A.dim nb
    end

  let rec create_gen : type a.
      nullable:bool -> ?capacity:int -> ?dict:Dict.t -> a Type.t -> a t =
   fun ~nullable ?(capacity = initial) ?dict ty ->
    let capacity = max 1 capacity in
    let store : a store =
      match ty with
      | Type.Int ->
          Ints
            {
              is32 = true;
              init_cap = capacity;
              cap32 = 0;
              cap64 = 0;
              buf32 = empty_i32;
              buf64 = empty_i64;
            }
      | Type.Float ->
          Floats { buf = B.create B.float64 capacity; fcap = capacity }
      | Type.Bool -> Bools { buf = B.create B.uint8 capacity; bcap = capacity }
      | Type.String ->
          let dict = match dict with Some d -> d | None -> Dict.create () in
          Strings { codes = B.create B.int32 capacity; scap = capacity; dict }
      | Type.List elt ->
          let ocap = capacity + 1 in
          let offsets = B.create B.int64 ocap in
          A.set offsets 0 0L;
          Lists
            {
              offsets;
              ocap;
              values = create_gen ~nullable:false ~capacity ?dict elt;
            }
    in
    {
      ty;
      store;
      length = 0;
      validity = empty_validity;
      has_null = false;
      nullable;
    }

  let create ?capacity ?dict ty = create_gen ~nullable:true ?capacity ?dict ty
  let ty b = b.ty
  let length b = b.length

  let materialize_validity b needed =
    let n = b.length in
    if B.length b.validity < needed then
      b.validity <- B.create B.uint8 (max needed (max initial (2 * n)));
    if n > 0 then B.unsafe_fill_u8 b.validity 0 n 1;
    b.has_null <- true

  let[@inline always] reserve_valid b =
    if b.has_null then begin
      let n = b.length in
      b.validity <- grow_u8 b.validity (n + 1);
      A.unsafe_set b.validity n 1
    end

  (* Makes room for one more row and records its validity. *)
  let[@inline always] reserve b ~valid =
    if valid then reserve_valid b
    else if not b.nullable then
      invalid_arg "Builder: null element in non-nullable column"
    else begin
      let n = b.length in
      if not b.has_null then materialize_validity b (n + 1)
      else b.validity <- grow_u8 b.validity (n + 1);
      A.unsafe_set b.validity n 0
    end

  let[@inline never] add_int_slow (b : int t) (s : int_store) (n : int)
      (v : int) =
    if b.has_null then reserve_valid b;
    if s.is32 then
      if fits_i32 v then begin
        ensure_i32 s (n + 1);
        A.unsafe_set s.buf32 n (Int32.of_int v)
      end
      else begin
        promote_i64 s ~len:n ~needed:(n + 1);
        A.unsafe_set s.buf64 n (Int64.of_int v)
      end
    else begin
      ensure_i64 s (n + 1);
      A.unsafe_set s.buf64 n (Int64.of_int v)
    end;
    b.length <- n + 1

  let[@inline] add_int (b : int t) (v : int) =
    let n = b.length in
    let (Ints s) = b.store in
    if not b.has_null then
      if s.is32 then
        if fits_i32 v && n < s.cap32 then begin
          A.unsafe_set s.buf32 n (Int32.of_int v);
          b.length <- n + 1
        end
        else add_int_slow b s n v
      else if n < s.cap64 then begin
        A.unsafe_set s.buf64 n (Int64.of_int v);
        b.length <- n + 1
      end
      else add_int_slow b s n v
    else add_int_slow b s n v

  let[@inline never] add_float_slow (b : float t) (s : float_store) (n : int)
      (v : float) =
    if b.has_null then reserve_valid b;
    ensure_f64 s (n + 1);
    A.unsafe_set s.buf n v;
    b.length <- n + 1

  let[@inline] add_float (b : float t) (v : float) =
    let n = b.length in
    let (Floats s) = b.store in
    if (not b.has_null) && n < s.fcap then begin
      A.unsafe_set s.buf n v;
      b.length <- n + 1
    end
    else add_float_slow b s n v

  let[@inline never] add_bool_slow (b : bool t) (s : bool_store) (n : int)
      (v : bool) =
    if b.has_null then reserve_valid b;
    ensure_u8 s (n + 1);
    A.unsafe_set s.buf n (if v then 1 else 0);
    b.length <- n + 1

  let[@inline] add_bool (b : bool t) (v : bool) =
    let n = b.length in
    let (Bools s) = b.store in
    if (not b.has_null) && n < s.bcap then begin
      A.unsafe_set s.buf n (if v then 1 else 0);
      b.length <- n + 1
    end
    else add_bool_slow b s n v

  let[@inline never] add_string_slow (b : string t) (s : string_store) (n : int)
      (v : string) =
    if b.has_null then reserve_valid b;
    ensure_str s (n + 1);
    A.unsafe_set s.codes n (Int32.of_int (Dict.add s.dict v));
    b.length <- n + 1

  let[@inline] add_string (b : string t) (v : string) =
    let n = b.length in
    let (Strings s) = b.store in
    if (not b.has_null) && n < s.scap then begin
      A.unsafe_set s.codes n (Int32.of_int (Dict.add s.dict v));
      b.length <- n + 1
    end
    else add_string_slow b s n v

  let rec add : type a. a t -> a -> unit =
   fun b v ->
    reserve_valid b;
    let n = b.length in
    (match b.store with
    | Ints s ->
        if s.is32 then
          if fits_i32 v then begin
            ensure_i32 s (n + 1);
            A.unsafe_set s.buf32 n (Int32.of_int v)
          end
          else begin
            promote_i64 s ~len:n ~needed:(n + 1);
            A.unsafe_set s.buf64 n (Int64.of_int v)
          end
        else begin
          ensure_i64 s (n + 1);
          A.unsafe_set s.buf64 n (Int64.of_int v)
        end
    | Floats s ->
        ensure_f64 s (n + 1);
        A.unsafe_set s.buf n v
    | Bools s ->
        ensure_u8 s (n + 1);
        A.unsafe_set s.buf n (if v then 1 else 0)
    | Strings s ->
        ensure_str s (n + 1);
        A.unsafe_set s.codes n (Int32.of_int (Dict.add s.dict v))
    | Lists s ->
        (match (s.values.nullable, s.values.store) with
        | false, Ints vs ->
            let m = List.length v in
            if m > 0 then begin
              let base = s.values.length in
              if vs.is32 then begin
                ensure_i32 vs (base + m);
                let rec go idx = function
                  | [] -> ()
                  | x :: xs ->
                      if fits_i32 x then begin
                        A.unsafe_set vs.buf32 idx (Int32.of_int x);
                        go (idx + 1) xs
                      end
                      else begin
                        promote_i64 vs ~len:idx ~needed:(base + m);
                        let buf64 = vs.buf64 in
                        let rec go64 idx = function
                          | [] -> ()
                          | y :: ys ->
                              A.unsafe_set buf64 idx (Int64.of_int y);
                              go64 (idx + 1) ys
                        in
                        go64 idx (x :: xs)
                      end
                in
                go base v
              end
              else begin
                ensure_i64 vs (base + m);
                let buf64 = vs.buf64 in
                let rec go64 idx = function
                  | [] -> ()
                  | x :: xs ->
                      A.unsafe_set buf64 idx (Int64.of_int x);
                      go64 (idx + 1) xs
                in
                go64 base v
              end;
              s.values.length <- base + m
            end
        | false, Floats vs ->
            let m = List.length v in
            if m > 0 then begin
              let base = s.values.length in
              ensure_f64 vs (base + m);
              let buf = vs.buf in
              let rec go idx = function
                | [] -> ()
                | x :: xs ->
                    A.unsafe_set buf idx x;
                    go (idx + 1) xs
              in
              go base v;
              s.values.length <- base + m
            end
        | false, Strings vs ->
            let m = List.length v in
            if m > 0 then begin
              let base = s.values.length in
              ensure_str vs (base + m);
              let codes = vs.codes and dict = vs.dict in
              let rec go idx = function
                | [] -> ()
                | x :: xs ->
                    A.unsafe_set codes idx (Int32.of_int (Dict.add dict x));
                    go (idx + 1) xs
              in
              go base v;
              s.values.length <- base + m
            end
        | _ -> List.iter (add s.values) v);
        ensure_offsets s (n + 2);
        A.unsafe_set s.offsets (n + 1) (Int64.of_int s.values.length));
    b.length <- n + 1

  let[@inline never] add_int_subarray_slow (b : int list t) (s : int list_store)
      (arr : int array) (pos : int) (len : int) =
    if pos < 0 || len < 0 || pos + len > Array.length arr then
      invalid_arg "Column.Builder.add_int_subarray";
    if b.has_null then reserve_valid b;
    let n = b.length in
    let base = s.values.length in
    if len > 0 then begin
      let (Ints vs) = s.values.store in
      if vs.is32 then begin
        ensure_i32 vs (base + len);
        if len <= 16 then begin
          let buf32 = vs.buf32 in
          let rec go k =
            if k < len then
              let x = Array.unsafe_get arr (pos + k) in
              if fits_i32 x then begin
                A.unsafe_set buf32 (base + k) (Int32.of_int x);
                go (k + 1)
              end
              else begin
                promote_i64 vs ~len:(base + k) ~needed:(base + len);
                let buf64 = vs.buf64 in
                for j = k to len - 1 do
                  A.unsafe_set buf64 (base + j)
                    (Int64.of_int (Array.unsafe_get arr (pos + j)))
                done
              end
          in
          go 0
        end
        else begin
          let copied =
            K.try_copy_int_array_to_i32 arr ~pos ~dst:vs.buf32 ~dpos:base ~len
          in
          if copied < len then begin
            promote_i64 vs ~len:(base + copied) ~needed:(base + len);
            K.copy_int_array_to_i64 arr ~pos:(pos + copied) ~dst:vs.buf64
              ~dpos:(base + copied) ~len:(len - copied)
          end
        end
      end
      else begin
        ensure_i64 vs (base + len);
        if len <= 16 then begin
          let buf64 = vs.buf64 in
          for k = 0 to len - 1 do
            A.unsafe_set buf64 (base + k)
              (Int64.of_int (Array.unsafe_get arr (pos + k)))
          done
        end
        else K.copy_int_array_to_i64 arr ~pos ~dst:vs.buf64 ~dpos:base ~len
      end;
      s.values.length <- base + len
    end;
    ensure_offsets s (n + 2);
    A.unsafe_set s.offsets (n + 1) (Int64.of_int (base + len));
    b.length <- n + 1

  let copy_i32 (src : B.int32s) spos (dst : B.int32s) dpos len =
    if len <= 16 then
      for k = 0 to len - 1 do
        A.unsafe_set dst (dpos + k) (A.unsafe_get src (spos + k))
      done
    else B.unsafe_blit_i32 src spos dst dpos len

  let add_int32_subarray (b : int list t) (ba : B.int32s) ~pos ~len =
    if pos < 0 || len < 0 || pos + len > A.dim ba then
      invalid_arg "Column.Builder.add_int32_subarray";
    let n = b.length in
    let (Lists s) = b.store in
    if n + 1 >= s.ocap then ensure_offsets s (n + 2);
    if b.has_null then reserve_valid b;
    let (Ints vs) = s.values.store in
    if vs.is32 then begin
      let base = s.values.length in
      if len > 0 then begin
        if base + len > vs.cap32 then ensure_i32_slow vs (base + len);
        copy_i32 ba pos vs.buf32 base len;
        s.values.length <- base + len
      end;
      A.unsafe_set s.offsets (n + 1) (Int64.of_int (base + len));
      b.length <- n + 1
    end
    else begin
      for i = 0 to len - 1 do
        add_int s.values (Int32.to_int (A.unsafe_get ba (pos + i)))
      done;
      A.unsafe_set s.offsets (n + 1) (Int64.of_int s.values.length);
      b.length <- n + 1
    end

  let add_int_subarray (b : int list t) (arr : int array) ~pos ~len =
    let n = b.length in
    let (Lists s) = b.store in
    if len = 0 then
      begin if
        (not b.has_null)
        && n + 1 < s.ocap
        && pos >= 0
        && pos <= Array.length arr
      then begin
        A.unsafe_set s.offsets (n + 1) (Int64.of_int s.values.length);
        b.length <- n + 1
      end
      else add_int_subarray_slow b s arr pos 0
      end
    else if
      (not b.has_null)
      && n + 1 < s.ocap
      && pos >= 0 && len > 0
      && pos + len <= Array.length arr
    then begin
      let (Ints vs) = s.values.store in
      let base = s.values.length in
      if vs.is32 && base + len <= vs.cap32 then begin
        let buf32 = vs.buf32 in
        if len = 1 then begin
          let x0 = Array.unsafe_get arr pos in
          if fits_i32 x0 then begin
            A.unsafe_set buf32 base (Int32.of_int x0);
            s.values.length <- base + 1;
            A.unsafe_set s.offsets (n + 1) (Int64.of_int (base + 1));
            b.length <- n + 1
          end
          else add_int_subarray_slow b s arr pos 1
        end
        else if len = 2 then begin
          let x0 = Array.unsafe_get arr pos
          and x1 = Array.unsafe_get arr (pos + 1) in
          if (x0 + 0x80000000) lor (x1 + 0x80000000) land lnot 0xffffffff = 0
          then begin
            A.unsafe_set buf32 base (Int32.of_int x0);
            A.unsafe_set buf32 (base + 1) (Int32.of_int x1);
            s.values.length <- base + 2;
            A.unsafe_set s.offsets (n + 1) (Int64.of_int (base + 2));
            b.length <- n + 1
          end
          else add_int_subarray_slow b s arr pos 2
        end
        else if len = 3 then begin
          let x0 = Array.unsafe_get arr pos
          and x1 = Array.unsafe_get arr (pos + 1)
          and x2 = Array.unsafe_get arr (pos + 2) in
          if
            (x0 + 0x80000000) lor (x1 + 0x80000000) lor (x2 + 0x80000000)
            land lnot 0xffffffff
            = 0
          then begin
            A.unsafe_set buf32 base (Int32.of_int x0);
            A.unsafe_set buf32 (base + 1) (Int32.of_int x1);
            A.unsafe_set buf32 (base + 2) (Int32.of_int x2);
            s.values.length <- base + 3;
            A.unsafe_set s.offsets (n + 1) (Int64.of_int (base + 3));
            b.length <- n + 1
          end
          else add_int_subarray_slow b s arr pos 3
        end
        else if len = 4 then begin
          let x0 = Array.unsafe_get arr pos
          and x1 = Array.unsafe_get arr (pos + 1)
          and x2 = Array.unsafe_get arr (pos + 2)
          and x3 = Array.unsafe_get arr (pos + 3) in
          if
            (x0 + 0x80000000) lor (x1 + 0x80000000) lor (x2 + 0x80000000)
            lor (x3 + 0x80000000) land lnot 0xffffffff
            = 0
          then begin
            A.unsafe_set buf32 base (Int32.of_int x0);
            A.unsafe_set buf32 (base + 1) (Int32.of_int x1);
            A.unsafe_set buf32 (base + 2) (Int32.of_int x2);
            A.unsafe_set buf32 (base + 3) (Int32.of_int x3);
            s.values.length <- base + 4;
            A.unsafe_set s.offsets (n + 1) (Int64.of_int (base + 4));
            b.length <- n + 1
          end
          else add_int_subarray_slow b s arr pos 4
        end
        else if len = 5 then begin
          let x0 = Array.unsafe_get arr pos
          and x1 = Array.unsafe_get arr (pos + 1)
          and x2 = Array.unsafe_get arr (pos + 2)
          and x3 = Array.unsafe_get arr (pos + 3)
          and x4 = Array.unsafe_get arr (pos + 4) in
          if
            (x0 + 0x80000000) lor (x1 + 0x80000000) lor (x2 + 0x80000000)
            lor (x3 + 0x80000000) lor (x4 + 0x80000000) land lnot 0xffffffff
            = 0
          then begin
            A.unsafe_set buf32 base (Int32.of_int x0);
            A.unsafe_set buf32 (base + 1) (Int32.of_int x1);
            A.unsafe_set buf32 (base + 2) (Int32.of_int x2);
            A.unsafe_set buf32 (base + 3) (Int32.of_int x3);
            A.unsafe_set buf32 (base + 4) (Int32.of_int x4);
            s.values.length <- base + 5;
            A.unsafe_set s.offsets (n + 1) (Int64.of_int (base + 5));
            b.length <- n + 1
          end
          else add_int_subarray_slow b s arr pos 5
        end
        else if len <= 16 then begin
          let rec go k =
            if k = len then true
            else
              let x = Array.unsafe_get arr (pos + k) in
              if fits_i32 x then begin
                A.unsafe_set buf32 (base + k) (Int32.of_int x);
                go (k + 1)
              end
              else false
          in
          if go 0 then begin
            s.values.length <- base + len;
            A.unsafe_set s.offsets (n + 1) (Int64.of_int (base + len));
            b.length <- n + 1
          end
          else add_int_subarray_slow b s arr pos len
        end
        else begin
          let copied =
            K.try_copy_int_array_to_i32 arr ~pos ~dst:buf32 ~dpos:base ~len
          in
          if copied = len then begin
            s.values.length <- base + len;
            A.unsafe_set s.offsets (n + 1) (Int64.of_int (base + len));
            b.length <- n + 1
          end
          else add_int_subarray_slow b s arr pos len
        end
      end
      else add_int_subarray_slow b s arr pos len
    end
    else add_int_subarray_slow b s arr pos len

  let add_int_array (b : int list t) (arr : int array) =
    add_int_subarray b arr ~pos:0 ~len:(Array.length arr)

  let add_float_array (b : float list t) (arr : float array) =
    reserve_valid b;
    let n = b.length in
    let (Lists s) = b.store in
    let (Floats vs) = s.values.store in
    let len = Array.length arr in
    let base = s.values.length in
    if len > 0 then begin
      ensure_f64 vs (base + len);
      let buf = vs.buf in
      for k = 0 to len - 1 do
        A.unsafe_set buf (base + k) (Array.unsafe_get arr k)
      done;
      s.values.length <- base + len
    end;
    ensure_offsets s (n + 2);
    A.unsafe_set s.offsets (n + 1) (Int64.of_int (base + len));
    b.length <- n + 1

  let add_null (type a) (b : a t) =
    reserve b ~valid:false;
    let n = b.length in
    (match b.store with
    | Ints s ->
        if s.is32 then begin
          ensure_i32 s (n + 1);
          A.unsafe_set s.buf32 n 0l
        end
        else begin
          ensure_i64 s (n + 1);
          A.unsafe_set s.buf64 n 0L
        end
    | Floats s ->
        ensure_f64 s (n + 1);
        A.unsafe_set s.buf n 0.
    | Bools s ->
        ensure_u8 s (n + 1);
        A.unsafe_set s.buf n 0
    | Strings s ->
        ensure_str s (n + 1);
        A.unsafe_set s.codes n 0l
    | Lists s ->
        ensure_offsets s (n + 2);
        A.unsafe_set s.offsets (n + 1) (A.unsafe_get s.offsets n));
    b.length <- n + 1

  (* [dst.{dpos + k} <- src.{spos + k}]: inline loop for tiny ranges (avoids C/memmove
     call and size-dispatch overhead on 2..16-element lists); zero-alloc C memmove above. *)
  let copy_i64 (src : B.int64s) spos (dst : B.int64s) dpos len =
    if len <= 8 then
      for k = 0 to len - 1 do
        A.unsafe_set dst (dpos + k) (A.unsafe_get src (spos + k))
      done
    else B.unsafe_blit_i64 src spos dst dpos len

  let copy_f64 (src : B.float64s) spos (dst : B.float64s) dpos len =
    if len <= 8 then
      for k = 0 to len - 1 do
        A.unsafe_set dst (dpos + k) (A.unsafe_get src (spos + k))
      done
    else B.unsafe_blit_f64 src spos dst dpos len

  let copy_u8 (src : B.uint8s) spos (dst : B.uint8s) dpos len =
    if len <= 16 then
      for k = 0 to len - 1 do
        A.unsafe_set dst (dpos + k) (A.unsafe_get src (spos + k))
      done
    else B.unsafe_blit_u8 src spos dst dpos len

  let has_zero_u8 (v : B.uint8s) ~pos ~len =
    if len <= 16 then
      let rec go i stop =
        if i >= stop then false
        else if A.unsafe_get v i = 0 then true
        else go (i + 1) stop
      in
      go pos (pos + len)
    else K.count_zero_bytes v ~pos ~len > 0

  let rec append : type a. a t -> a column -> pos:int -> len:int -> unit =
   fun b c ~pos ~len ->
    if pos < 0 || len < 0 || pos + len > c.length then
      invalid_arg "Builder.append";
    let n = b.length in
    if b.nullable then
      begin match c.validity with
      | None ->
          if b.has_null then begin
            b.validity <- grow_u8 b.validity (n + len);
            let bv = b.validity in
            if len <= 16 then
              for k = 0 to len - 1 do
                A.unsafe_set bv (n + k) 1
              done
            else B.unsafe_fill_u8 bv n len 1
          end
      | Some v ->
          if b.has_null then begin
            b.validity <- grow_u8 b.validity (n + len);
            copy_u8 v pos b.validity n len
          end
          else if has_zero_u8 v ~pos ~len then begin
            materialize_validity b (n + len);
            copy_u8 v pos b.validity n len
          end
      end
    else if Option.is_some c.validity then
      invalid_arg "Builder.append: nulls in non-nullable column";
    (match (b.store, c.data) with
    | Ints s, Ints src ->
        if s.is32 then promote_i64 s ~len:n ~needed:(n + len)
        else ensure_i64 s (n + len);
        copy_i64 src pos s.buf64 n len
    | Ints s, Ints32 src ->
        if s.is32 then begin
          ensure_i32 s (n + len);
          copy_i32 src pos s.buf32 n len
        end
        else begin
          ensure_i64 s (n + len);
          let dst = s.buf64 in
          if len > 8 then K.widen_i32_to_i64 ~src ~pos ~dst ~dpos:n ~len
          else
            for k = 0 to len - 1 do
              A.unsafe_set dst (n + k)
                (Int64.of_int32 (A.unsafe_get src (pos + k)))
            done
        end
    | Floats s, Floats src ->
        ensure_f64 s (n + len);
        copy_f64 src pos s.buf n len
    | Bools s, Bools src ->
        ensure_u8 s (n + len);
        let dst = s.buf in
        for k = 0 to len - 1 do
          A.unsafe_set dst (n + k)
            (if A.unsafe_get src (pos + k) <> 0 then 1 else 0)
        done
    | Strings s, Strings src ->
        ensure_str s (n + len);
        if s.dict == src.dict then copy_i32 src.codes pos s.codes n len
        else
          Dict.remap_codes ~dst:s.dict ~src:src.dict ~src_codes:src.codes ~pos
            ~dst_codes:s.codes ~dpos:n ~len ?validity:c.validity ()
    | Lists s, Lists src ->
        ensure_offsets s (n + len + 1);
        let first = Int64.to_int (A.unsafe_get src.offsets pos) in
        let last = Int64.to_int (A.unsafe_get src.offsets (pos + len)) in
        let shift = Int64.of_int (s.values.length - first) in
        let dst_offs = s.offsets in
        if len > 8 then
          K.shift_offsets_i64 ~src:src.offsets ~pos:(pos + 1) ~dst:dst_offs
            ~dpos:(n + 1) ~len ~shift
        else
          for k = 1 to len do
            A.unsafe_set dst_offs (n + k)
              (Int64.add (A.unsafe_get src.offsets (pos + k)) shift)
          done;
        append s.values src.values ~pos:first ~len:(last - first));
    b.length <- n + len

  let append_rows : type a. a t -> a column -> int array -> int -> unit =
   fun b c rows len ->
    if len > 0 then
      let is_nested_list =
        match c.data with
        | Lists src -> (
            Option.is_some src.values.validity
            || match src.values.data with Lists _ -> true | _ -> false)
        | _ -> false
      in
      if is_nested_list then
        for k = 0 to len - 1 do
          append b c ~pos:(Array.unsafe_get rows k) ~len:1
        done
      else begin
        let n = b.length in
        if b.nullable then
          begin match c.validity with
          | None ->
              if b.has_null then begin
                b.validity <- grow_u8 b.validity (n + len);
                let bv = b.validity in
                if len <= 16 then
                  for k = 0 to len - 1 do
                    A.unsafe_set bv (n + k) 1
                  done
                else B.unsafe_fill_u8 bv n len 1
              end
          | Some v ->
              if b.has_null then begin
                b.validity <- grow_u8 b.validity (n + len);
                ignore
                  (K.gather_validity ~src:v ~rows ~dst:b.validity ~dpos:n ~len
                     ~missing:false
                    : bool)
              end
              else begin
                if B.length b.validity < n + len then
                  b.validity <-
                    B.create B.uint8 (max (n + len) (max initial (2 * n)));
                if
                  K.gather_validity ~src:v ~rows ~dst:b.validity ~dpos:n ~len
                    ~missing:false
                then begin
                  if n > 0 then B.unsafe_fill_u8 b.validity 0 n 1;
                  b.has_null <- true
                end
              end
          end
        else if Option.is_some c.validity then
          invalid_arg "Builder.append_rows: nulls in non-nullable column";
        (match (b.store, c.data) with
        | Ints s, Ints src ->
            if s.is32 then promote_i64 s ~len:n ~needed:(n + len)
            else ensure_i64 s (n + len);
            K.gather_i64 ~src ~rows ~dst:s.buf64 ~dpos:n ~len ~missing:false
        | Ints s, Ints32 src ->
            if s.is32 then begin
              ensure_i32 s (n + len);
              K.gather_i32 ~src ~rows ~dst:s.buf32 ~dpos:n ~len ~missing:false
            end
            else begin
              ensure_i64 s (n + len);
              K.gather_i32_to_i64 ~src ~rows ~dst:s.buf64 ~dpos:n ~len
                ~missing:false
            end
        | Floats s, Floats src ->
            ensure_f64 s (n + len);
            K.gather_f64 ~src ~rows ~dst:s.buf ~dpos:n ~len ~missing:false
        | Bools s, Bools src ->
            ensure_u8 s (n + len);
            K.gather_bool ~src ~rows ~dst:s.buf ~dpos:n ~len ~missing:false
        | Strings s, Strings src ->
            ensure_str s (n + len);
            if s.dict == src.dict then
              K.gather_i32 ~src:src.codes ~rows ~dst:s.codes ~dpos:n ~len
                ~missing:false
            else
              Dict.remap_rows ~dst:s.dict ~src:src.dict ~src_codes:src.codes
                ~rows ~dst_codes:s.codes ~dpos:n ~len ?validity:c.validity ()
        | Lists s, Lists src ->
            ensure_offsets s (n + len + 1);
            let dst_offs = s.offsets and src_offs = src.offsets in
            let base = s.values.length in
            let last =
              K.gather_list_offsets ~src_offs ~rows ~dst_offs ~dpos:n ~len
                ~missing:false
            in
            let total = last - base in
            if total > 0 then begin
              (match (s.values.store, src.values.data) with
              | Ints vs, Ints sv ->
                  if vs.is32 then promote_i64 vs ~len:base ~needed:(base + total)
                  else ensure_i64 vs (base + total);
                  K.gather_list_i64 ~src_offs ~src_vals:sv ~rows ~dst:vs.buf64
                    ~dpos:base ~len ~missing:false
              | Ints vs, Ints32 sv ->
                  if vs.is32 then begin
                    ensure_i32 vs (base + total);
                    K.gather_list_i32 ~src_offs ~src_vals:sv ~rows ~dst:vs.buf32
                      ~dpos:base ~len ~missing:false
                  end
                  else begin
                    ensure_i64 vs (base + total);
                    K.gather_list_i32_to_i64 ~src_offs ~src_vals:sv ~rows
                      ~dst:vs.buf64 ~dpos:base ~len ~missing:false
                  end
              | Floats vs, Floats sv ->
                  ensure_f64 vs (base + total);
                  K.gather_list_f64 ~src_offs ~src_vals:sv ~rows ~dst:vs.buf
                    ~dpos:base ~len ~missing:false
              | Bools vs, Bools sv ->
                  ensure_u8 vs (base + total);
                  K.gather_list_bool ~src_offs ~src_vals:sv ~rows ~dst:vs.buf
                    ~dpos:base ~len ~missing:false
              | Strings vs, Strings sv ->
                  ensure_str vs (base + total);
                  if vs.dict == sv.dict then
                    K.gather_list_i32 ~src_offs ~src_vals:sv.codes ~rows
                      ~dst:vs.codes ~dpos:base ~len ~missing:false
                  else
                    Dict.remap_list_rows ~dst:vs.dict ~src:sv.dict
                      ~src_offsets:src_offs ~src_codes:sv.codes ~rows
                      ~dst_codes:vs.codes ~dpos:base ~len ~total_elems:total
              | Lists _, Lists _ -> assert false);
              s.values.length <- base + total
            end);
        b.length <- n + len
      end

  (* One row: the common case of gathers and [Record.copy_from], without the range
     machinery of [append]. *)
  let add_list_from_column (b : 'a list t) (c : 'a column) ~pos ~len =
    reserve_valid b;
    let n = b.length in
    let (Lists s) = b.store in
    if len > 0 then append s.values c ~pos ~len;
    ensure_offsets s (n + 2);
    A.unsafe_set s.offsets (n + 1) (Int64.of_int s.values.length);
    b.length <- n + 1

  let add_list_from_rows (b : 'a list t) (c : 'a column) rows len =
    reserve_valid b;
    let n = b.length in
    let (Lists s) = b.store in
    if len > 0 then append_rows s.values c rows len;
    ensure_offsets s (n + 2);
    A.unsafe_set s.offsets (n + 1) (Int64.of_int s.values.length);
    b.length <- n + 1

  let add_from : type a. a t -> a column -> int -> unit =
   fun b c i ->
    if i < 0 || i >= c.length then invalid_arg "Builder.add_from";
    match (b.store, c.data) with
    | Strings s, Strings src ->
        if s.dict != src.dict then append b c ~pos:i ~len:1
        else begin
          let valid =
            match c.validity with
            | None -> true
            | Some v -> A.unsafe_get v i <> 0
          in
          reserve b ~valid;
          let n = b.length in
          ensure_str s (n + 1);
          A.unsafe_set s.codes n (A.unsafe_get src.codes i);
          b.length <- n + 1
        end
    | Ints s, Ints32 src ->
        let valid =
          match c.validity with None -> true | Some v -> A.unsafe_get v i <> 0
        in
        reserve b ~valid;
        let n = b.length in
        if s.is32 then begin
          ensure_i32 s (n + 1);
          A.unsafe_set s.buf32 n (A.unsafe_get src i)
        end
        else begin
          ensure_i64 s (n + 1);
          A.unsafe_set s.buf64 n (Int64.of_int32 (A.unsafe_get src i))
        end;
        b.length <- n + 1
    | Ints s, Ints src ->
        let valid =
          match c.validity with None -> true | Some v -> A.unsafe_get v i <> 0
        in
        reserve b ~valid;
        let n = b.length in
        if s.is32 then promote_i64 s ~len:n ~needed:(n + 1)
        else ensure_i64 s (n + 1);
        A.unsafe_set s.buf64 n (A.unsafe_get src i);
        b.length <- n + 1
    | Floats s, Floats src ->
        let valid =
          match c.validity with None -> true | Some v -> A.unsafe_get v i <> 0
        in
        reserve b ~valid;
        let n = b.length in
        ensure_f64 s (n + 1);
        A.unsafe_set s.buf n (A.unsafe_get src i);
        b.length <- n + 1
    | Bools s, Bools src ->
        let valid =
          match c.validity with None -> true | Some v -> A.unsafe_get v i <> 0
        in
        reserve b ~valid;
        let n = b.length in
        ensure_u8 s (n + 1);
        A.unsafe_set s.buf n (if A.unsafe_get src i <> 0 then 1 else 0);
        b.length <- n + 1
    | Lists s, Lists src ->
        let valid =
          match c.validity with None -> true | Some v -> A.unsafe_get v i <> 0
        in
        reserve b ~valid;
        let n = b.length in
        let lo = Int64.to_int (A.unsafe_get src.offsets i) in
        let hi = Int64.to_int (A.unsafe_get src.offsets (i + 1)) in
        let m = hi - lo in
        if m > 0 then begin
          let base = s.values.length in
          match (s.values.store, src.values.data, src.values.validity) with
          | Ints vs, Ints32 sv, None ->
              if vs.is32 then begin
                ensure_i32 vs (base + m);
                copy_i32 sv lo vs.buf32 base m
              end
              else begin
                ensure_i64 vs (base + m);
                let dst = vs.buf64 in
                if m > 8 then
                  K.widen_i32_to_i64 ~src:sv ~pos:lo ~dst ~dpos:base ~len:m
                else
                  for k = 0 to m - 1 do
                    A.unsafe_set dst (base + k)
                      (Int64.of_int32 (A.unsafe_get sv (lo + k)))
                  done
              end;
              s.values.length <- base + m
          | Ints vs, Ints sv, None ->
              if vs.is32 then promote_i64 vs ~len:base ~needed:(base + m)
              else ensure_i64 vs (base + m);
              copy_i64 sv lo vs.buf64 base m;
              s.values.length <- base + m
          | Floats vs, Floats sv, None ->
              ensure_f64 vs (base + m);
              copy_f64 sv lo vs.buf base m;
              s.values.length <- base + m
          | Strings vs, Strings sv, None when vs.dict == sv.dict ->
              ensure_str vs (base + m);
              copy_i32 sv.codes lo vs.codes base m;
              s.values.length <- base + m
          | _ -> append s.values src.values ~pos:lo ~len:m
        end;
        ensure_offsets s (n + 2);
        A.unsafe_set s.offsets (n + 1) (Int64.of_int s.values.length);
        b.length <- n + 1

  type 'a slice_cache = {
    mutable sc_any : any_column;
    mutable sc_col : 'a column option;
    mutable sc_fast_offs : B.int64s;
    mutable sc_fast_i32 : B.int32s;
    mutable sc_is_fast_il32 : bool;
  }

  type any_slice_cache = Any_slice_cache : 'a slice_cache -> any_slice_cache

  let make_slice_cache () =
    {
      sc_any = dummy_any_column;
      sc_col = None;
      sc_fast_offs = empty_i64;
      sc_fast_i32 = empty_i32;
      sc_is_fast_il32 = false;
    }

  let clear_slice_cache (Any_slice_cache c) =
    c.sc_any <- dummy_any_column;
    c.sc_col <- None;
    c.sc_fast_offs <- empty_i64;
    c.sc_fast_i32 <- empty_i32;
    c.sc_is_fast_il32 <- false

  let[@inline never] update_slice_cache (type a) (ty : a Type.t)
      (cache : a slice_cache) (any : any_column) : a column =
    let (Any c : any_column) = any in
    match Type.equal c.ty ty with
    | Some Equal ->
        cache.sc_any <- any;
        cache.sc_col <- Some c;
        (match (c.validity, c.data) with
        | ( None,
            Lists { offsets; values = { validity = None; data = Ints32 sv; _ } }
          ) ->
            cache.sc_fast_offs <- offsets;
            cache.sc_fast_i32 <- sv;
            cache.sc_is_fast_il32 <- true
        | _ ->
            cache.sc_fast_offs <- empty_i64;
            cache.sc_fast_i32 <- empty_i32;
            cache.sc_is_fast_il32 <- false);
        c
    | None -> assert false

  let[@inline always] add_from_cached (type a) (ty : a Type.t) (b : a t)
      (cache : a slice_cache) (slice_cols : any_column array)
      (slice_rows : int array) (k : int) =
    let any = Array.unsafe_get slice_cols k in
    let col =
      match cache.sc_col with
      | Some c when any == cache.sc_any -> c
      | _ -> update_slice_cache ty cache any
    in
    add_from b col (Array.unsafe_get slice_rows k)

  let commit_ints (blds : int t array) (ks : int array) (tags : int array)
      (vals : int array) (n_cols : int) (caches : int slice_cache array)
      (slice_cols : any_column array) (slice_rows : int array) =
    for j = 0 to n_cols - 1 do
      let k = Array.unsafe_get ks j in
      let t = Array.unsafe_get tags k in
      let b = Array.unsafe_get blds j in
      if t = 1 then begin
        Array.unsafe_set tags k 0;
        let n = b.length in
        let (Ints s) = b.store in
        let v = Array.unsafe_get vals k in
        if not b.has_null then
          if s.is32 then
            if fits_i32 v && n < s.cap32 then begin
              A.unsafe_set s.buf32 n (Int32.of_int v);
              b.length <- n + 1
            end
            else add_int_slow b s n v
          else if n < s.cap64 then begin
            A.unsafe_set s.buf64 n (Int64.of_int v);
            b.length <- n + 1
          end
          else add_int_slow b s n v
        else add_int_slow b s n v
      end
      else if t = 0 then add_null b
      else if t = 6 then begin
        Array.unsafe_set tags k 0;
        add_from_cached Type.Int b
          (Array.unsafe_get caches j)
          slice_cols slice_rows k
      end
      else assert false
    done

  let commit_bools (blds : bool t array) (ks : int array) (tags : int array)
      (vals : int array) (n_cols : int) (caches : bool slice_cache array)
      (slice_cols : any_column array) (slice_rows : int array) =
    for j = 0 to n_cols - 1 do
      let k = Array.unsafe_get ks j in
      let t = Array.unsafe_get tags k in
      let b = Array.unsafe_get blds j in
      if t = 3 then begin
        Array.unsafe_set tags k 0;
        let n = b.length in
        let (Bools s) = b.store in
        let v = Array.unsafe_get vals k <> 0 in
        if (not b.has_null) && n < s.bcap then begin
          A.unsafe_set s.buf n (if v then 1 else 0);
          b.length <- n + 1
        end
        else add_bool_slow b s n v
      end
      else if t = 0 then add_null b
      else if t = 6 then begin
        Array.unsafe_set tags k 0;
        add_from_cached Type.Bool b
          (Array.unsafe_get caches j)
          slice_cols slice_rows k
      end
      else assert false
    done

  let commit_floats (blds : float t array) (ks : int array) (tags : int array)
      (vals : float array) (n_cols : int) (caches : float slice_cache array)
      (slice_cols : any_column array) (slice_rows : int array) =
    for j = 0 to n_cols - 1 do
      let k = Array.unsafe_get ks j in
      let t = Array.unsafe_get tags k in
      let b = Array.unsafe_get blds j in
      if t = 2 then begin
        Array.unsafe_set tags k 0;
        let n = b.length in
        let (Floats s) = b.store in
        let v = Array.unsafe_get vals k in
        if (not b.has_null) && n < s.fcap then begin
          A.unsafe_set s.buf n v;
          b.length <- n + 1
        end
        else add_float_slow b s n v
      end
      else if t = 0 then add_null b
      else if t = 6 then begin
        Array.unsafe_set tags k 0;
        add_from_cached Type.Float b
          (Array.unsafe_get caches j)
          slice_cols slice_rows k
      end
      else assert false
    done

  let commit_strings (blds : string t array) (ks : int array) (tags : int array)
      (vals : string array) (n_cols : int) (caches : string slice_cache array)
      (slice_cols : any_column array) (slice_rows : int array) =
    for j = 0 to n_cols - 1 do
      let k = Array.unsafe_get ks j in
      let t = Array.unsafe_get tags k in
      let b = Array.unsafe_get blds j in
      if t = 4 then begin
        Array.unsafe_set tags k 0;
        let n = b.length in
        let (Strings s) = b.store in
        let v = Array.unsafe_get vals k in
        if (not b.has_null) && n < s.scap then begin
          A.unsafe_set s.codes n (Int32.of_int (Dict.add s.dict v));
          b.length <- n + 1
        end
        else add_string_slow b s n v
      end
      else if t = 0 then add_null b
      else if t = 6 then begin
        Array.unsafe_set tags k 0;
        add_from_cached Type.String b
          (Array.unsafe_get caches j)
          slice_cols slice_rows k
      end
      else assert false
    done

  let commit_int_lists (blds : int list t array) (ks : int array)
      (tags : int array) (arr_vals : int array array)
      (ba32_vals : B.int32s array) (arr_pos : int array) (arr_len : int array)
      (fbs : (unit -> unit) array) (n_cols : int)
      (caches : int list slice_cache array) (slice_cols : any_column array)
      (slice_rows : int array) =
    for j = 0 to n_cols - 1 do
      let k = Array.unsafe_get ks j in
      let t = Array.unsafe_get tags k in
      let b = Array.unsafe_get blds j in
      if t = 8 then begin
        Array.unsafe_set tags k 0;
        add_int32_subarray b
          (Array.unsafe_get ba32_vals k)
          ~pos:(Array.unsafe_get arr_pos k)
          ~len:(Array.unsafe_get arr_len k)
      end
      else if t = 5 then begin
        Array.unsafe_set tags k 0;
        add_int_subarray b
          (Array.unsafe_get arr_vals k)
          ~pos:(Array.unsafe_get arr_pos k)
          ~len:(Array.unsafe_get arr_len k)
      end
      else if t = 6 then begin
        Array.unsafe_set tags k 0;
        let cache = Array.unsafe_get caches j in
        let any = Array.unsafe_get slice_cols k in
        let r = Array.unsafe_get slice_rows k in
        if any == cache.sc_any && cache.sc_is_fast_il32 && not b.has_null then begin
          let n = b.length in
          let (Lists s) = b.store in
          let (Ints vs) = s.values.store in
          let src_offs = cache.sc_fast_offs in
          let lo = Int64.to_int (A.unsafe_get src_offs r) in
          let hi = Int64.to_int (A.unsafe_get src_offs (r + 1)) in
          let m = hi - lo in
          if vs.is32 then begin
            let base = s.values.length in
            if m > 0 then begin
              if base + m > vs.cap32 then ensure_i32_slow vs (base + m);
              copy_i32 cache.sc_fast_i32 lo vs.buf32 base m;
              s.values.length <- base + m
            end;
            if n + 2 > s.ocap then ensure_offsets s (n + 2);
            A.unsafe_set s.offsets (n + 1) (Int64.of_int (base + m));
            b.length <- n + 1
          end
          else
            add_from_cached (Type.List Type.Int) b cache slice_cols slice_rows k
        end
        else
          add_from_cached (Type.List Type.Int) b cache slice_cols slice_rows k
      end
      else if t = 0 then add_null b
      else (Array.unsafe_get fbs j) ()
    done

  let rec finish : type a. a t -> a column =
   fun b ->
    let len = b.length in
    let data : a data =
      match b.store with
      | Ints s ->
          if s.is32 then Ints32 (B.sub s.buf32 ~pos:0 ~len)
          else Ints (B.sub s.buf64 ~pos:0 ~len)
      | Floats s -> Floats (B.sub s.buf ~pos:0 ~len)
      | Bools s -> Bools (B.sub s.buf ~pos:0 ~len)
      | Strings s ->
          Strings { codes = B.sub s.codes ~pos:0 ~len; dict = s.dict }
      | Lists s ->
          Lists
            {
              offsets = B.sub s.offsets ~pos:0 ~len:(len + 1);
              values = finish s.values;
            }
    in
    let validity =
      if b.has_null then Some (B.sub b.validity ~pos:0 ~len) else None
    in
    { ty = b.ty; length = len; data; validity }
end

(* ---- Gather ---- *)

let rec gather_unchecked : type a.
    missing:bool -> ?len:int -> a t -> int array -> a t =
 fun ~missing ?len c rows ->
  let n = match len with Some l -> l | None -> Array.length rows in
  let validity =
    match c.validity with
    | None when not missing -> None
    | None ->
        let v = B.create B.uint8 n in
        if K.validity_from_rows ~rows ~dst:v ~dpos:0 ~len:n then Some v
        else None
    | Some v ->
        let g = B.create B.uint8 n in
        if K.gather_validity ~src:v ~rows ~dst:g ~dpos:0 ~len:n ~missing then
          Some g
        else None
  in
  let data : a data =
    match c.data with
    | Ints src ->
        let dst = B.create B.int64 n in
        K.gather_i64 ~src ~rows ~dst ~dpos:0 ~len:n ~missing;
        Ints dst
    | Ints32 src ->
        let dst = B.create B.int32 n in
        K.gather_i32 ~src ~rows ~dst ~dpos:0 ~len:n ~missing;
        Ints32 dst
    | Floats src ->
        let dst = B.create B.float64 n in
        K.gather_f64 ~src ~rows ~dst ~dpos:0 ~len:n ~missing;
        Floats dst
    | Bools src ->
        let dst = B.create B.uint8 n in
        K.gather_bool ~src ~rows ~dst ~dpos:0 ~len:n ~missing;
        Bools dst
    | Strings { codes; dict } ->
        let dst = B.create B.int32 n in
        K.gather_i32 ~src:codes ~rows ~dst ~dpos:0 ~len:n ~missing;
        Strings { codes = dst; dict }
    | Lists { offsets; values } -> (
        let off = B.create B.int64 (n + 1) in
        A.unsafe_set off 0 0L;
        let tot =
          K.gather_list_offsets ~src_offs:offsets ~rows ~dst_offs:off ~dpos:0
            ~len:n ~missing
        in
        match (values.validity, values.data) with
        | None, Ints src ->
            let dst = B.create B.int64 tot in
            if tot > 0 then
              K.gather_list_i64 ~src_offs:offsets ~src_vals:src ~rows ~dst
                ~dpos:0 ~len:n ~missing;
            Lists
              {
                offsets = off;
                values =
                  { values with length = tot; data = Ints dst; validity = None };
              }
        | None, Ints32 src ->
            let dst = B.create B.int32 tot in
            if tot > 0 then
              K.gather_list_i32 ~src_offs:offsets ~src_vals:src ~rows ~dst
                ~dpos:0 ~len:n ~missing;
            Lists
              {
                offsets = off;
                values =
                  {
                    values with
                    length = tot;
                    data = Ints32 dst;
                    validity = None;
                  };
              }
        | None, Floats src ->
            let dst = B.create B.float64 tot in
            if tot > 0 then
              K.gather_list_f64 ~src_offs:offsets ~src_vals:src ~rows ~dst
                ~dpos:0 ~len:n ~missing;
            Lists
              {
                offsets = off;
                values =
                  {
                    values with
                    length = tot;
                    data = Floats dst;
                    validity = None;
                  };
              }
        | None, Bools src ->
            let dst = B.create B.uint8 tot in
            if tot > 0 then
              K.gather_list_bool ~src_offs:offsets ~src_vals:src ~rows ~dst
                ~dpos:0 ~len:n ~missing;
            Lists
              {
                offsets = off;
                values =
                  {
                    values with
                    length = tot;
                    data = Bools dst;
                    validity = None;
                  };
              }
        | None, Strings { codes; dict } ->
            let dst = B.create B.int32 tot in
            if tot > 0 then
              K.gather_list_i32 ~src_offs:offsets ~src_vals:codes ~rows ~dst
                ~dpos:0 ~len:n ~missing;
            Lists
              {
                offsets = off;
                values =
                  {
                    values with
                    length = tot;
                    data = Strings { codes = dst; dict };
                    validity = None;
                  };
              }
        | _ ->
            let elements = Array.make tot 0 in
            let p = ref 0 in
            for k = 0 to n - 1 do
              let i = Array.unsafe_get rows k in
              if i >= 0 then
                for
                  e = Int64.to_int (A.unsafe_get offsets i)
                  to Int64.to_int (A.unsafe_get offsets (i + 1)) - 1
                do
                  Array.unsafe_set elements !p e;
                  incr p
                done
            done;
            Lists
              {
                offsets = off;
                values = gather_unchecked ~missing:false values elements;
              })
  in
  { c with length = n; data; validity }

let validate_gather_rows ~length (rows : int array) =
  let n = Array.length rows in
  let missing = ref false in
  for k = 0 to n - 1 do
    let i = Array.unsafe_get rows k in
    if i < -1 || i >= length then
      invalid_arg "Column.gather: index out of bounds";
    if i < 0 then missing := true
  done;
  !missing

let gather (type a) (c : a t) (rows : int array) : a t =
  let missing = validate_gather_rows ~length:c.length rows in
  gather_unchecked ~missing c rows

let dedup_dicts (dicts : Dict.t array) =
  let n = Array.length dicts in
  let idx = Array.make n 0 in
  let uniq = ref [] in
  let count = ref 0 in
  for i = 0 to n - 1 do
    let d = Array.unsafe_get dicts i in
    let rec find k = function
      | [] ->
          let u = !count in
          uniq := d :: !uniq;
          incr count;
          u
      | x :: rest -> if x == d then k else find (k - 1) rest
    in
    let u =
      if !count < 64 then find (!count - 1) !uniq
      else begin
        let u = !count in
        uniq := d :: !uniq;
        incr count;
        u
      end
    in
    Array.unsafe_set idx i u
  done;
  (Array.of_list (List.rev !uniq), idx)

(* Rows [offsets.(k)] of [chunks.(ids.(k))]: pre-extracted chunk pointer tables + Rust
   [@@noalloc] gather kernels when every chunk has a uniform representation (and dictionary),
   a builder otherwise. *)
(* What depends only on the chunks is computed once: the returned function is called per
   batch (a lookup join over thousands of chunks). *)
let chunk_gatherer_unchecked (type a) (chunks : a t array) :
    nulls:bool -> ?len:int -> int array -> int array -> a t =
  let nchunks = Array.length chunks in
  let validities = Array.map (fun c -> c.validity) chunks in
  let no_validity = Array.for_all Option.is_none validities in
  let val_ptrs = CP.of_u8_opt validities in
  let validity n nulls ids offsets =
    if (not nulls) && no_validity then None
    else
      let v = B.create B.uint8 n in
      let has_null =
        if no_validity then K.validity_from_rows ~rows:ids ~dst:v ~dpos:0 ~len:n
        else
          K.gather_chunks_validity ~chunks:val_ptrs ~ids ~offsets ~dst:v ~len:n
            ~nulls
      in
      if has_null then Some v else None
  in
  if nchunks = 1 then fun ~nulls ?len ids offsets ->
    let n = match len with Some l -> l | None -> Array.length offsets in
    if nulls then
      let rows =
        Array.init n (fun k ->
            if Array.unsafe_get ids k < 0 then -1
            else Array.unsafe_get offsets k)
      in
      gather_unchecked ~missing:true ~len:n chunks.(0) rows
    else gather_unchecked ~missing:false ~len:n chunks.(0) offsets
  else if nchunks = 0 then fun ~nulls:_ ?len:_ _ _ ->
    invalid_arg "Column.gather_chunks: no chunk"
  else
    let same_dict =
      match chunks.(0).data with
      | Strings { dict; _ } ->
          Array.for_all
            (fun (c : string t) ->
              match c.data with Strings s -> s.dict == dict)
            chunks
      | _ -> false
    in
    let gather_int_chunks (chunks : int t array) :
        nulls:bool -> ?len:int -> int array -> int array -> int t =
      let all32 =
        Array.for_all
          (fun (c : int t) ->
            match c.data with Ints32 _ -> true | Ints _ -> false)
          chunks
      in
      if all32 then (
        let ptrs =
          CP.of_i32
            (Array.map
               (fun (c : int t) ->
                 match c.data with Ints32 x -> x | Ints _ -> assert false)
               chunks)
        in
        fun ~nulls ?len ids offsets ->
          let n = match len with Some l -> l | None -> Array.length ids in
          let dst = B.create B.int32 n in
          K.gather_chunks_i32 ~chunks:ptrs ~ids ~offsets ~dst ~len:n ~nulls;
          {
            (chunks.(0)) with
            length = n;
            data = Ints32 dst;
            validity = validity n nulls ids offsets;
          })
      else
        let all64 =
          Array.for_all
            (fun (c : int t) ->
              match c.data with Ints _ -> true | Ints32 _ -> false)
            chunks
        in
        if all64 then (
          let ptrs =
            CP.of_i64
              (Array.map
                 (fun (c : int t) ->
                   match c.data with Ints x -> x | Ints32 _ -> assert false)
                 chunks)
          in
          fun ~nulls ?len ids offsets ->
            let n = match len with Some l -> l | None -> Array.length ids in
            let dst = B.create B.int64 n in
            K.gather_chunks_i64 ~chunks:ptrs ~ids ~offsets ~dst ~len:n ~nulls;
            {
              (chunks.(0)) with
              length = n;
              data = Ints dst;
              validity = validity n nulls ids offsets;
            })
        else
          let ptrs =
            CP.of_mixed_int
              (Array.map
                 (fun (c : int t) ->
                   match c.data with Ints x -> CP.B64 x | Ints32 x -> CP.B32 x)
                 chunks)
          in
          fun ~nulls ?len ids offsets ->
            let n = match len with Some l -> l | None -> Array.length ids in
            let dst = B.create B.int64 n in
            K.gather_chunks_int_mixed ~chunks:ptrs ~ids ~offsets ~dst ~len:n
              ~nulls;
            {
              (chunks.(0)) with
              length = n;
              data = Ints dst;
              validity = validity n nulls ids offsets;
            }
    in
    let gather_list_chunks (type e) (chunks : e list t array) :
        nulls:bool -> ?len:int -> int array -> int array -> e list t =
      let chunk_offs =
        Array.map
          (fun (c : e list t) -> match c.data with Lists l -> l.offsets)
          chunks
      in
      let off_ptrs = CP.of_i64 chunk_offs in
      let chunk_vals =
        Array.map
          (fun (c : e list t) -> match c.data with Lists l -> l.values)
          chunks
      in
      let no_val_nulls =
        Array.for_all (fun v -> Option.is_none v.validity) chunk_vals
      in
      let build_offsets n nulls ids offsets =
        let off = B.create B.int64 (n + 1) in
        let tot =
          K.build_list_offsets_chunks ~chunk_offs:off_ptrs ~validities:val_ptrs
            ~no_validity ~ids ~offsets ~dst_offs:off ~len:n ~nulls
        in
        (off, tot)
      in
      let fallback () =
        let d = dict chunks.(0) in
        let shared =
          Array.for_all
            (fun c ->
              match (dict c, d) with
              | Some a, Some b -> a == b
              | None, None -> true
              | _ -> false)
            chunks
        in
        fun ~nulls:_ ?len ids offsets ->
          let n = match len with Some l -> l | None -> Array.length ids in
          let b =
            Builder.create ~capacity:n
              ?dict:(if shared then d else None)
              chunks.(0).ty
          in
          for k = 0 to n - 1 do
            let c = Array.unsafe_get ids k in
            if c < 0 then Builder.add_null b
            else
              Builder.add_from b
                (Array.unsafe_get chunks c)
                (Array.unsafe_get offsets k)
          done;
          Builder.finish b
      in
      if not no_val_nulls then fallback ()
      else
        let v0 = chunk_vals.(0) in
        let gather_list_ints (chunks : int list t array)
            (chunk_vals : int t array) :
            nulls:bool -> ?len:int -> int array -> int array -> int list t =
          let all32 =
            Array.for_all
              (fun (v : int t) ->
                match v.data with Ints32 _ -> true | Ints _ -> false)
              chunk_vals
          in
          let all64 =
            (not all32)
            && Array.for_all
                 (fun (v : int t) ->
                   match v.data with Ints _ -> true | Ints32 _ -> false)
                 chunk_vals
          in
          if all32 then (
            let val_bufs =
              CP.of_i32
                (Array.map
                   (fun (v : int t) ->
                     match v.data with Ints32 b -> b | Ints _ -> assert false)
                   chunk_vals)
            in
            fun ~nulls ?len ids offsets ->
              let n = match len with Some l -> l | None -> Array.length ids in
              let off, tot = build_offsets n nulls ids offsets in
              let dst = B.create B.int32 tot in
              if tot > 0 then
                K.gather_list_chunks_i32 ~chunk_offs:off_ptrs
                  ~chunk_vals:val_bufs ~validities:val_ptrs ~no_validity ~ids
                  ~offsets ~dst ~len:n ~nulls;
              {
                (chunks.(0)) with
                length = n;
                data =
                  Lists
                    {
                      offsets = off;
                      values =
                        {
                          (chunk_vals.(0)) with
                          length = tot;
                          data = Ints32 dst;
                          validity = None;
                        };
                    };
                validity = validity n nulls ids offsets;
              })
          else if all64 then (
            let val_bufs =
              CP.of_i64
                (Array.map
                   (fun (v : int t) ->
                     match v.data with Ints b -> b | Ints32 _ -> assert false)
                   chunk_vals)
            in
            fun ~nulls ?len ids offsets ->
              let n = match len with Some l -> l | None -> Array.length ids in
              let off, tot = build_offsets n nulls ids offsets in
              let dst = B.create B.int64 tot in
              if tot > 0 then
                K.gather_list_chunks_i64 ~chunk_offs:off_ptrs
                  ~chunk_vals:val_bufs ~validities:val_ptrs ~no_validity ~ids
                  ~offsets ~dst ~len:n ~nulls;
              {
                (chunks.(0)) with
                length = n;
                data =
                  Lists
                    {
                      offsets = off;
                      values =
                        {
                          (chunk_vals.(0)) with
                          length = tot;
                          data = Ints dst;
                          validity = None;
                        };
                    };
                validity = validity n nulls ids offsets;
              })
          else
            let val_bufs =
              CP.of_mixed_int
                (Array.map
                   (fun (v : int t) ->
                     match v.data with
                     | Ints32 b -> CP.B32 b
                     | Ints b -> CP.B64 b)
                   chunk_vals)
            in
            fun ~nulls ?len ids offsets ->
              let n = match len with Some l -> l | None -> Array.length ids in
              let off, tot = build_offsets n nulls ids offsets in
              let dst = B.create B.int64 tot in
              if tot > 0 then
                K.gather_list_chunks_int_mixed ~chunk_offs:off_ptrs
                  ~chunk_vals:val_bufs ~validities:val_ptrs ~no_validity ~ids
                  ~offsets ~dst ~len:n ~nulls;
              {
                (chunks.(0)) with
                length = n;
                data =
                  Lists
                    {
                      offsets = off;
                      values =
                        {
                          (chunk_vals.(0)) with
                          length = tot;
                          data = Ints dst;
                          validity = None;
                        };
                    };
                validity = validity n nulls ids offsets;
              }
        in
        match v0.data with
        | Ints _ -> gather_list_ints chunks chunk_vals
        | Ints32 _ -> gather_list_ints chunks chunk_vals
        | Floats _ ->
            let val_bufs =
              CP.of_f64
                (Array.map
                   (fun (v : float t) -> match v.data with Floats b -> b)
                   chunk_vals)
            in
            fun ~nulls ?len ids offsets ->
              let n = match len with Some l -> l | None -> Array.length ids in
              let off, tot = build_offsets n nulls ids offsets in
              let dst = B.create B.float64 tot in
              if tot > 0 then
                K.gather_list_chunks_f64 ~chunk_offs:off_ptrs
                  ~chunk_vals:val_bufs ~validities:val_ptrs ~no_validity ~ids
                  ~offsets ~dst ~len:n ~nulls;
              {
                (chunks.(0)) with
                length = n;
                data =
                  Lists
                    {
                      offsets = off;
                      values =
                        {
                          v0 with
                          length = tot;
                          data = Floats dst;
                          validity = None;
                        };
                    };
                validity = validity n nulls ids offsets;
              }
        | Bools _ ->
            let val_bufs =
              CP.of_u8
                (Array.map
                   (fun (v : bool t) -> match v.data with Bools b -> b)
                   chunk_vals)
            in
            fun ~nulls ?len ids offsets ->
              let n = match len with Some l -> l | None -> Array.length ids in
              let off, tot = build_offsets n nulls ids offsets in
              let dst = B.create B.uint8 tot in
              if tot > 0 then
                K.gather_list_chunks_bool ~chunk_offs:off_ptrs
                  ~chunk_vals:val_bufs ~validities:val_ptrs ~no_validity ~ids
                  ~offsets ~dst ~len:n ~nulls;
              {
                (chunks.(0)) with
                length = n;
                data =
                  Lists
                    {
                      offsets = off;
                      values =
                        {
                          v0 with
                          length = tot;
                          data = Bools dst;
                          validity = None;
                        };
                    };
                validity = validity n nulls ids offsets;
              }
        | Strings { dict; _ } ->
            let val_same_dict =
              Array.for_all
                (fun (v : string t) ->
                  match v.data with Strings s -> s.dict == dict)
                chunk_vals
            in
            let chunk_codes =
              Array.map
                (fun (v : string t) -> match v.data with Strings s -> s.codes)
                chunk_vals
            in
            if val_same_dict then (
              let code_ptrs = CP.of_i32 chunk_codes in
              fun ~nulls ?len ids offsets ->
                let n =
                  match len with Some l -> l | None -> Array.length ids
                in
                let off, tot = build_offsets n nulls ids offsets in
                let dst = B.create B.int32 tot in
                if tot > 0 then
                  K.gather_list_chunks_i32 ~chunk_offs:off_ptrs
                    ~chunk_vals:code_ptrs ~validities:val_ptrs ~no_validity ~ids
                    ~offsets ~dst ~len:n ~nulls;
                {
                  (chunks.(0)) with
                  length = n;
                  data =
                    Lists
                      {
                        offsets = off;
                        values =
                          {
                            v0 with
                            length = tot;
                            data = Strings { codes = dst; dict };
                            validity = None;
                          };
                      };
                  validity = validity n nulls ids offsets;
                })
            else
              let dicts =
                Array.map
                  (fun (v : string t) ->
                    match v.data with Strings s -> s.dict)
                  chunk_vals
              in
              let uniq_dicts, dict_idx = dedup_dicts dicts in
              fun ~nulls ?len ids offsets ->
                let n =
                  match len with Some l -> l | None -> Array.length ids
                in
                let ids_sub =
                  if n = Array.length ids then ids else Array.sub ids 0 n
                in
                let offs_sub =
                  if n = Array.length offsets then offsets
                  else Array.sub offsets 0 n
                in
                let off, tot = build_offsets n nulls ids_sub offs_sub in
                let dst_dict = Dict.create () in
                let dst = B.create B.int32 tot in
                Dict.remap_list_chunks ~dst:dst_dict ~uniq_dicts ~dict_idx
                  ~chunk_offs ~chunk_codes ~validities ~no_validity ~nulls
                  ~ids:ids_sub ~offsets:offs_sub ~dst_codes:dst ~total_elems:tot;
                {
                  (chunks.(0)) with
                  length = n;
                  data =
                    Lists
                      {
                        offsets = off;
                        values =
                          {
                            v0 with
                            length = tot;
                            data = Strings { codes = dst; dict = dst_dict };
                            validity = None;
                          };
                      };
                  validity = validity n nulls ids_sub offs_sub;
                }
        | Lists _ -> fallback ()
    in
    match chunks.(0).data with
    | Ints _ -> gather_int_chunks chunks
    | Ints32 _ -> gather_int_chunks chunks
    | Floats _ ->
        let ptrs =
          CP.of_f64
            (Array.map
               (fun (c : float t) -> match c.data with Floats x -> x)
               chunks)
        in
        fun ~nulls ?len ids offsets ->
          let n = match len with Some l -> l | None -> Array.length ids in
          let dst = B.create B.float64 n in
          K.gather_chunks_f64 ~chunks:ptrs ~ids ~offsets ~dst ~len:n ~nulls;
          {
            (chunks.(0)) with
            length = n;
            data = Floats dst;
            validity = validity n nulls ids offsets;
          }
    | Bools _ ->
        let ptrs =
          CP.of_u8
            (Array.map
               (fun (c : bool t) -> match c.data with Bools x -> x)
               chunks)
        in
        fun ~nulls ?len ids offsets ->
          let n = match len with Some l -> l | None -> Array.length ids in
          let dst = B.create B.uint8 n in
          K.gather_chunks_bool ~chunks:ptrs ~ids ~offsets ~dst ~len:n ~nulls;
          {
            (chunks.(0)) with
            length = n;
            data = Bools dst;
            validity = validity n nulls ids offsets;
          }
    | Strings { dict; _ } when same_dict ->
        let ptrs =
          CP.of_i32
            (Array.map
               (fun (c : string t) -> match c.data with Strings s -> s.codes)
               chunks)
        in
        fun ~nulls ?len ids offsets ->
          let n = match len with Some l -> l | None -> Array.length ids in
          let dst = B.create B.int32 n in
          K.gather_chunks_i32 ~chunks:ptrs ~ids ~offsets ~dst ~len:n ~nulls;
          {
            (chunks.(0)) with
            length = n;
            data = Strings { codes = dst; dict };
            validity = validity n nulls ids offsets;
          }
    | Strings _ ->
        let dicts =
          Array.map
            (fun (c : string t) -> match c.data with Strings s -> s.dict)
            chunks
        in
        let chunk_codes =
          Array.map
            (fun (c : string t) -> match c.data with Strings s -> s.codes)
            chunks
        in
        let uniq_dicts, dict_idx = dedup_dicts dicts in
        fun ~nulls ?len ids offsets ->
          let n = match len with Some l -> l | None -> Array.length ids in
          let ids_sub =
            if n = Array.length ids then ids else Array.sub ids 0 n
          in
          let offs_sub =
            if n = Array.length offsets then offsets else Array.sub offsets 0 n
          in
          let dst_dict = Dict.create () in
          let dst_codes = B.create B.int32 n in
          Dict.remap_chunks ~dst:dst_dict ~uniq_dicts ~dict_idx ~chunk_codes
            ~validities ~no_validity ~nulls ~ids:ids_sub ~offsets:offs_sub
            ~dst_codes;
          {
            (chunks.(0)) with
            length = n;
            data = Strings { codes = dst_codes; dict = dst_dict };
            validity = validity n nulls ids_sub offs_sub;
          }
    | Lists _ -> gather_list_chunks chunks

let chunk_gatherer (type a) (chunks : a t array) : int array -> int array -> a t
    =
  let nchunks = Array.length chunks in
  let lengths = Array.map (fun c -> c.length) chunks in
  let unchecked = chunk_gatherer_unchecked chunks in
  fun ids offsets ->
    let n = Array.length ids in
    if Array.length offsets <> n then invalid_arg "Column.gather_chunks";
    let nulls = ref false in
    for k = 0 to n - 1 do
      let c = Array.unsafe_get ids k in
      if c = -1 then nulls := true
      else
        let o = Array.unsafe_get offsets k in
        if c < 0 || c >= nchunks || o < 0 || o >= Array.unsafe_get lengths c
        then invalid_arg "Column.gather_chunks: index out of bounds"
    done;
    unchecked ~nulls:!nulls ids offsets

let gather_chunks chunks ids offsets = chunk_gatherer chunks ids offsets

(* ---- Typed comparisons ---- *)

let null_aware a b f =
  match (a.validity, b.validity) with
  | None, None -> f
  | _ -> (
      fun i j ->
        match (is_null a i, is_null b j) with
        | true, true -> 0
        | true, false -> -1
        | false, true -> 1
        | false, false -> f i j)

let comparator (type a) (a : a t) (b : a t) : int -> int -> int =
  match (a.data, b.data) with
  | Ints x, Ints y ->
      null_aware a b (fun i j ->
          Int.compare (Int64.to_int (A.get x i)) (Int64.to_int (A.get y j)))
  | Ints32 x, Ints32 y ->
      null_aware a b (fun i j ->
          Int.compare (Int32.to_int (A.get x i)) (Int32.to_int (A.get y j)))
  | Ints x, Ints32 y ->
      null_aware a b (fun i j ->
          Int.compare (Int64.to_int (A.get x i)) (Int32.to_int (A.get y j)))
  | Ints32 x, Ints y ->
      null_aware a b (fun i j ->
          Int.compare (Int32.to_int (A.get x i)) (Int64.to_int (A.get y j)))
  | Floats x, Floats y ->
      null_aware a b (fun i j -> Float.compare (A.get x i) (A.get y j))
  | Bools x, Bools y ->
      null_aware a b (fun i j -> Bool.compare (A.get x i <> 0) (A.get y j <> 0))
  | Strings x, Strings y ->
      null_aware a b (fun i j ->
          let cx = Int32.to_int (A.get x.codes i)
          and cy = Int32.to_int (A.get y.codes j) in
          if x.dict == y.dict && cx = cy then 0
          else Dict.compare x.dict cx y.dict cy)
  | _ -> fun i j -> compare_at a i b j

let equality (type a) (a : a t) (b : a t) : int -> int -> bool =
  match (a.data, b.data) with
  | Ints x, Ints y -> (
      match (a.validity, b.validity) with
      | None, None -> fun i j -> Int64.equal (A.get x i) (A.get y j)
      | _ ->
          fun i j ->
            let ni = is_null a i and nj = is_null b j in
            if ni || nj then ni && nj else Int64.equal (A.get x i) (A.get y j))
  | Ints32 x, Ints32 y -> (
      match (a.validity, b.validity) with
      | None, None -> fun i j -> Int32.equal (A.get x i) (A.get y j)
      | _ ->
          fun i j ->
            let ni = is_null a i and nj = is_null b j in
            if ni || nj then ni && nj else Int32.equal (A.get x i) (A.get y j))
  | Ints x, Ints32 y -> (
      match (a.validity, b.validity) with
      | None, None ->
          fun i j -> Int64.equal (A.get x i) (Int64.of_int32 (A.get y j))
      | _ ->
          fun i j ->
            let ni = is_null a i and nj = is_null b j in
            if ni || nj then ni && nj
            else Int64.equal (A.get x i) (Int64.of_int32 (A.get y j)))
  | Ints32 x, Ints y -> (
      match (a.validity, b.validity) with
      | None, None ->
          fun i j -> Int64.equal (Int64.of_int32 (A.get x i)) (A.get y j)
      | _ ->
          fun i j ->
            let ni = is_null a i and nj = is_null b j in
            if ni || nj then ni && nj
            else Int64.equal (Int64.of_int32 (A.get x i)) (A.get y j))
  | Strings x, Strings y when x.dict == y.dict -> (
      match (a.validity, b.validity) with
      | None, None -> fun i j -> Int32.equal (A.get x.codes i) (A.get y.codes j)
      | _ ->
          fun i j ->
            let ni = is_null a i and nj = is_null b j in
            if ni || nj then ni && nj
            else Int32.equal (A.get x.codes i) (A.get y.codes j))
  | _ ->
      let c = comparator a b in
      fun i j -> c i j = 0

let can_defer_intern dst c =
  match dict c with None -> true | Some src -> Dict.can_defer_intern ~dst ~src

let rec intern_dict : type a. Dict.t -> a t -> pos:int -> len:int -> unit =
 fun dst c ~pos ~len ->
  if len > 0 then
    match c.data with
    | Strings { codes; dict } ->
        if dict != dst then
          Dict.intern_codes ~dst ~src:dict ~src_codes:codes ~pos ~len
            ?validity:c.validity ()
    | Lists { offsets; values } ->
        let first = Int64.to_int (A.unsafe_get offsets pos) in
        let last = Int64.to_int (A.unsafe_get offsets (pos + len)) in
        intern_dict dst values ~pos:first ~len:(last - first)
    | Ints _ | Ints32 _ | Floats _ | Bools _ -> ()

let with_dict d c =
  match dict c with
  | None -> c
  | Some d' when d' == d -> c
  | Some _ ->
      let b = Builder.create ~capacity:c.length ~dict:d c.ty in
      Builder.append b c ~pos:0 ~len:c.length;
      Builder.finish b

let rec try_destroy : type a. a t -> unit =
 fun c ->
  (match c.validity with
  | Some v -> ignore (B.try_destroy v : bool)
  | None -> ());
  match c.data with
  | Ints b -> ignore (B.try_destroy b : bool)
  | Ints32 b -> ignore (B.try_destroy b : bool)
  | Floats b -> ignore (B.try_destroy b : bool)
  | Bools b -> ignore (B.try_destroy b : bool)
  | Strings { codes; _ } -> ignore (B.try_destroy codes : bool)
  | Lists { offsets; values } ->
      ignore (B.try_destroy offsets : bool);
      try_destroy values

let of_list ty l =
  let b = Builder.create ty in
  List.iter (Builder.add b) l;
  Builder.finish b

let of_options ty l =
  let b = Builder.create ty in
  List.iter
    (function Some v -> Builder.add b v | None -> Builder.add_null b)
    l;
  Builder.finish b
