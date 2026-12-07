module B = Engine_buffer
module A = Bigarray.Array1

let max (a : int) (b : int) = if a >= b then a else b

type _ data =
  | Ints : B.int64s -> int data
  | Ints32 : B.int32s -> int data
  | Floats : B.float64s -> float data
  | Bools : B.uint8s -> bool data
  | Strings : { codes : B.int32s; dict : Dict.t } -> string data
  | Lists : { offsets : B.int64s; values : 'a t } -> 'a list data

and 'a t = { ty : 'a Type.t; length : int; data : 'a data; validity : B.uint8s option }

type any = Any : 'a t -> any

let ty c = c.ty
let length c = c.length
let data c = c.data
let validity c = c.validity
let is_null c i = match c.validity with None -> false | Some v -> A.get v i = 0

let rec get : type a. a t -> int -> a =
 fun c i ->
  match c.data with
  | Ints b -> Int64.to_int (A.get b i)
  | Ints32 b -> Int32.to_int (A.get b i)
  | Floats b -> A.get b i
  | Bools b -> A.get b i <> 0
  | Strings { codes; dict } -> Dict.get dict (Int32.to_int (A.get codes i))
  | Lists { offsets; values } ->
      let lo = Int64.to_int (A.get offsets i)
      and hi = Int64.to_int (A.get offsets (i + 1)) in
      List.init (hi - lo) (fun k -> get values (lo + k))

let get_int_array (c : int list t) i =
  let (Lists { offsets; values }) = c.data in
  let lo = Int64.to_int (A.get offsets i)
  and hi = Int64.to_int (A.get offsets (i + 1)) in
  let len = hi - lo in
  if len = 0 then [||]
  else
    let out = Array.make len 0 in
    (match values.data with
    | Ints b ->
        for k = 0 to len - 1 do
          Array.unsafe_set out k (Int64.to_int (A.unsafe_get b (lo + k)))
        done
    | Ints32 b ->
        for k = 0 to len - 1 do
          Array.unsafe_set out k (Int32.to_int (A.unsafe_get b (lo + k)))
        done);
    out

let list_length (c : 'a list t) i =
  let (Lists { offsets; _ }) = c.data in
  Int64.to_int (Int64.sub (A.get offsets (i + 1)) (A.get offsets i))

let int_list_min_max_opt (c : int list t) i =
  if is_null c i then None
  else
    let (Lists { offsets; values }) = c.data in
    let lo = Int64.to_int (A.get offsets i)
    and hi = Int64.to_int (A.get offsets (i + 1)) in
    if lo >= hi then None
    else
      match values.data with
      | Ints b ->
          let v0 = Int64.to_int (A.unsafe_get b lo) in
          let mn = ref v0 and mx = ref v0 in
          for k = lo + 1 to hi - 1 do
            let v = Int64.to_int (A.unsafe_get b k) in
            if v < !mn then mn := v;
            if v > !mx then mx := v
          done;
          Some (!mn, !mx)
      | Ints32 b ->
          let v0 = Int32.to_int (A.unsafe_get b lo) in
          let mn = ref v0 and mx = ref v0 in
          for k = lo + 1 to hi - 1 do
            let v = Int32.to_int (A.unsafe_get b k) in
            if v < !mn then mn := v;
            if v > !mx then mx := v
          done;
          Some (!mn, !mx)

let get_opt c i = if is_null c i then None else Some (get c i)
let value c i = if is_null c i then Value.Null else Value.of_typed c.ty (get c i)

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
  { c with length = len; data; validity = Option.map (B.sub ~pos ~len) c.validity }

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
      let lo = Int64.to_int (A.get offsets 0) and hi = Int64.to_int (A.get offsets c.length) in
      (8 * (c.length + 1))
      + if lo = 0 && hi = values.length then bytes values else bytes (sub values ~pos:lo ~len:(hi - lo))

let cast (type a) (ty : a Type.t) (Any c) : a t =
  match Type.equal c.ty ty with
  | Some Equal -> c
  | None ->
      invalid_arg
        (Printf.sprintf "Column.cast: %s column used as %s" (Type.to_string c.ty)
           (Type.to_string ty))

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
          if x.dict == y.dict && cx = cy then 0 else Dict.compare x.dict cx y.dict cy
      | _ -> Type.compare a.ty (get a i) (get b j))

(* ---- Columns over existing buffers ---- *)

let check_validity name n = function
  | Some v when B.length v <> n ->
      invalid_arg
        (Printf.sprintf "Column.%s: %d validity bytes for %d rows" name (B.length v) n)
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
        (Printf.sprintf "Column.of_codes: code %d at row %d, dictionary of %d strings" c i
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
  if values.validity <> None then invalid_arg "Column.of_offsets: elements with nulls";
  for i = 0 to n - 1 do
    if A.get offsets i > A.get offsets (i + 1) then
      invalid_arg "Column.of_offsets: decreasing offsets"
  done;
  if A.get offsets 0 < 0L || Int64.to_int (A.get offsets n) > values.length then
    invalid_arg "Column.of_offsets: offsets out of the elements";
  { ty = Type.List values.ty; length = n; data = Lists { offsets; values }; validity }

let of_offsets_unchecked ?validity offsets values =
  let n = B.length offsets - 1 in
  if n < 0 then invalid_arg "Column.of_offsets: no offsets";
  check_validity "of_offsets" n validity;
  { ty = Type.List values.ty; length = n; data = Lists { offsets; values }; validity }

(* ---- Builders ---- *)

module Builder = struct
  type 'col column = 'col t

  (* Growable buffers: the capacity is the buffer's length. *)
  let grow kind buf needed =
    let cap = B.length buf in
    if needed <= cap then buf
    else begin
      let buf' = B.create kind (max needed (2 * cap)) in
      A.blit buf (B.sub buf' ~pos:0 ~len:cap);
      buf'
    end

  let empty_i32 = B.create B.int32 0
  let empty_i64 = B.create B.int64 0
  let fits_i32 v = v >= -0x8000_0000 && v <= 0x7fff_ffff

  type int_store = {
    mutable is32 : bool;
    init_cap : int;
    mutable buf32 : B.int32s;
    mutable buf64 : B.int64s;
  }

  let ensure_i32 (s : int_store) needed =
    let cap = B.length s.buf32 in
    if needed > cap then begin
      let cap' = max needed (if cap = 0 then s.init_cap else 2 * cap) in
      let b' = B.create B.int32 cap' in
      if cap > 0 then A.blit s.buf32 (B.sub b' ~pos:0 ~len:cap);
      s.buf32 <- b'
    end

  let ensure_i64 (s : int_store) needed =
    let cap = B.length s.buf64 in
    if needed > cap then begin
      let cap' = max needed (if cap = 0 then s.init_cap else 2 * cap) in
      let b' = B.create B.int64 cap' in
      if cap > 0 then A.blit s.buf64 (B.sub b' ~pos:0 ~len:cap);
      s.buf64 <- b'
    end

  let promote_i64 (s : int_store) ~len ~needed =
    let cap = max needed (max s.init_cap (max 16 (2 * len))) in
    let b64 = B.create B.int64 cap in
    if len > 0 then begin
      let b32 = s.buf32 in
      for i = 0 to len - 1 do
        A.unsafe_set b64 i (Int64.of_int32 (A.unsafe_get b32 i))
      done
    end;
    s.is32 <- false;
    s.buf64 <- b64;
    s.buf32 <- empty_i32

  type _ store =
    | Ints : int_store -> int store
    | Floats : { mutable buf : B.float64s } -> float store
    | Bools : { mutable buf : B.uint8s } -> bool store
    | Strings : { mutable codes : B.int32s; dict : Dict.t } -> string store
    | Lists : { mutable offsets : B.int64s; values : 'a t } -> 'a list store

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

  let rec create_gen : type a. nullable:bool -> ?capacity:int -> ?dict:Dict.t -> a Type.t -> a t =
   fun ~nullable ?(capacity = initial) ?dict ty ->
    let capacity = max 1 capacity in
    let store : a store =
      match ty with
      | Type.Int -> Ints { is32 = true; init_cap = capacity; buf32 = empty_i32; buf64 = empty_i64 }
      | Type.Float -> Floats { buf = B.create B.float64 capacity }
      | Type.Bool -> Bools { buf = B.create B.uint8 capacity }
      | Type.String ->
          let dict = match dict with Some d -> d | None -> Dict.create () in
          Strings { codes = B.create B.int32 capacity; dict }
      | Type.List elt ->
          let offsets = B.create B.int64 (capacity + 1) in
          A.set offsets 0 0L;
          Lists { offsets; values = create_gen ~nullable:false ?dict elt }
    in
    let validity = if nullable then B.create B.uint8 capacity else empty_validity in
    { ty; store; length = 0; validity; has_null = false; nullable }

  let create ?capacity ?dict ty = create_gen ~nullable:true ?capacity ?dict ty

  let ty b = b.ty
  let length b = b.length

  (* Makes room for one more row and records its validity. *)
  let reserve b ~valid =
    if b.nullable then begin
      let n = b.length in
      b.validity <- grow B.uint8 b.validity (n + 1);
      A.unsafe_set b.validity n (if valid then 1 else 0);
      if not valid then b.has_null <- true
    end
    else if not valid then invalid_arg "Builder: null element in non-nullable column"

  let rec add : type a. a t -> a -> unit =
   fun b v ->
    reserve b ~valid:true;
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
        s.buf <- grow B.float64 s.buf (n + 1);
        A.set s.buf n v
    | Bools s ->
        s.buf <- grow B.uint8 s.buf (n + 1);
        A.set s.buf n (if v then 1 else 0)
    | Strings s ->
        s.codes <- grow B.int32 s.codes (n + 1);
        A.set s.codes n (Int32.of_int (Dict.add s.dict v))
    | Lists s ->
        List.iter (add s.values) v;
        s.offsets <- grow B.int64 s.offsets (n + 2);
        A.set s.offsets (n + 1) (Int64.of_int s.values.length));
    b.length <- n + 1

  let add_int_array (b : int list t) (arr : int array) =
    reserve b ~valid:true;
    let n = b.length in
    let (Lists s) = b.store in
    let (Ints vs) = s.values.store in
    let m = Array.length arr in
    let base = s.values.length in
    if m > 0 then begin
      if vs.is32 then begin
        ensure_i32 vs (base + m);
        let buf = vs.buf32 in
        let k = ref 0 in
        while !k < m && vs.is32 do
          let v = Array.unsafe_get arr !k in
          if fits_i32 v then begin
            A.unsafe_set buf (base + !k) (Int32.of_int v);
            incr k
          end
          else begin
            promote_i64 vs ~len:(base + !k) ~needed:(base + m);
            let buf64 = vs.buf64 in
            for j = !k to m - 1 do
              A.unsafe_set buf64 (base + j) (Int64.of_int (Array.unsafe_get arr j))
            done
          end
        done
      end
      else begin
        ensure_i64 vs (base + m);
        let buf = vs.buf64 in
        for k = 0 to m - 1 do
          A.unsafe_set buf (base + k) (Int64.of_int (Array.unsafe_get arr k))
        done
      end;
      s.values.length <- base + m
    end;
    s.offsets <- grow B.int64 s.offsets (n + 2);
    A.unsafe_set s.offsets (n + 1) (Int64.of_int (base + m));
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
        s.buf <- grow B.float64 s.buf (n + 1);
        A.set s.buf n 0.
    | Bools s ->
        s.buf <- grow B.uint8 s.buf (n + 1);
        A.set s.buf n 0
    | Strings s ->
        s.codes <- grow B.int32 s.codes (n + 1);
        A.set s.codes n 0l
    | Lists s ->
        s.offsets <- grow B.int64 s.offsets (n + 2);
        A.set s.offsets (n + 1) (A.get s.offsets n));
    b.length <- n + 1

  (* [dst.{dpos + k} <- src.{spos + k}]: a loop for short ranges, where
     creating sub-arrays for a blit costs more than the copy. One function per
     element kind: a loop polymorphic in the kind compiles to a C call and an
     allocation per element. *)
  let copy_i64 (src : B.int64s) spos (dst : B.int64s) dpos len =
    if len < 32 then
      for k = 0 to len - 1 do
        A.unsafe_set dst (dpos + k) (A.unsafe_get src (spos + k))
      done
    else A.blit (A.sub src spos len) (A.sub dst dpos len)

  let copy_f64 (src : B.float64s) spos (dst : B.float64s) dpos len =
    if len < 32 then
      for k = 0 to len - 1 do
        A.unsafe_set dst (dpos + k) (A.unsafe_get src (spos + k))
      done
    else A.blit (A.sub src spos len) (A.sub dst dpos len)

  let copy_u8 (src : B.uint8s) spos (dst : B.uint8s) dpos len =
    if len < 32 then
      for k = 0 to len - 1 do
        A.unsafe_set dst (dpos + k) (A.unsafe_get src (spos + k))
      done
    else A.blit (A.sub src spos len) (A.sub dst dpos len)

  let copy_i32 (src : B.int32s) spos (dst : B.int32s) dpos len =
    if len < 32 then
      for k = 0 to len - 1 do
        A.unsafe_set dst (dpos + k) (A.unsafe_get src (spos + k))
      done
    else A.blit (A.sub src spos len) (A.sub dst dpos len)

  let rec append : type a. a t -> a column -> pos:int -> len:int -> unit =
   fun b c ~pos ~len ->
    if pos < 0 || len < 0 || pos + len > c.length then invalid_arg "Builder.append";
    let n = b.length in
    if b.nullable then begin
      b.validity <- grow B.uint8 b.validity (n + len);
      match c.validity with
      | None ->
          if len < 32 then
            for k = 0 to len - 1 do
              A.unsafe_set b.validity (n + k) 1
            done
          else A.fill (A.sub b.validity n len) 1
      | Some v ->
          copy_u8 v pos b.validity n len;
          for k = 0 to len - 1 do
            if A.unsafe_get v (pos + k) = 0 then b.has_null <- true
          done
    end
    else if c.validity <> None then invalid_arg "Builder.append: nulls in non-nullable column";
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
          for k = 0 to len - 1 do
            A.unsafe_set dst (n + k) (Int64.of_int32 (A.unsafe_get src (pos + k)))
          done
        end
    | Floats s, Floats src ->
        s.buf <- grow B.float64 s.buf (n + len);
        copy_f64 src pos s.buf n len
    | Bools s, Bools src ->
        s.buf <- grow B.uint8 s.buf (n + len);
        for k = 0 to len - 1 do
          A.unsafe_set s.buf (n + k) (if A.unsafe_get src (pos + k) <> 0 then 1 else 0)
        done
    | Strings s, Strings src ->
        s.codes <- grow B.int32 s.codes (n + len);
        if s.dict == src.dict then copy_i32 src.codes pos s.codes n len
        else
          Dict.remap_codes ~dst:s.dict ~src:src.dict ~src_codes:src.codes ~pos
            ~dst_codes:s.codes ~dpos:n ~len ?validity:c.validity ()
    | Lists s, Lists src ->
        s.offsets <- grow B.int64 s.offsets (n + len + 1);
        let first = Int64.to_int (A.get src.offsets pos) in
        let last = Int64.to_int (A.get src.offsets (pos + len)) in
        let shift = Int64.of_int (s.values.length - first) in
        for k = 1 to len do
          A.unsafe_set s.offsets (n + k)
            (Int64.add (A.unsafe_get src.offsets (pos + k)) shift)
        done;
        append s.values src.values ~pos:first ~len:(last - first));
    b.length <- n + len

  let append_rows : type a. a t -> a column -> int array -> int -> unit =
   fun b c rows len ->
    if len > 0 then
      match (b.store, c.data) with
      | Lists _, _ ->
          for k = 0 to len - 1 do
            append b c ~pos:(Array.unsafe_get rows k) ~len:1
          done
      | Strings s, Strings src when s.dict != src.dict ->
          for k = 0 to len - 1 do
            append b c ~pos:(Array.unsafe_get rows k) ~len:1
          done
      | _ ->
          let n = b.length in
          if b.nullable then begin
            b.validity <- grow B.uint8 b.validity (n + len);
            let bv = b.validity in
            match c.validity with
            | None ->
                if len < 32 then
                  for k = 0 to len - 1 do
                    A.unsafe_set bv (n + k) 1
                  done
                else A.fill (A.sub bv n len) 1
            | Some v ->
                for k = 0 to len - 1 do
                  let ok = A.unsafe_get v (Array.unsafe_get rows k) in
                  A.unsafe_set bv (n + k) ok;
                  if ok = 0 then b.has_null <- true
                done
          end
          else if c.validity <> None then
            invalid_arg "Builder.append_rows: nulls in non-nullable column";
          (match (b.store, c.data) with
          | Ints s, Ints src ->
              if s.is32 then promote_i64 s ~len:n ~needed:(n + len)
              else ensure_i64 s (n + len);
              let dst = s.buf64 in
              for k = 0 to len - 1 do
                A.unsafe_set dst (n + k) (A.unsafe_get src (Array.unsafe_get rows k))
              done
          | Ints s, Ints32 src ->
              if s.is32 then begin
                ensure_i32 s (n + len);
                let dst = s.buf32 in
                for k = 0 to len - 1 do
                  A.unsafe_set dst (n + k) (A.unsafe_get src (Array.unsafe_get rows k))
                done
              end
              else begin
                ensure_i64 s (n + len);
                let dst = s.buf64 in
                for k = 0 to len - 1 do
                  A.unsafe_set dst (n + k)
                    (Int64.of_int32 (A.unsafe_get src (Array.unsafe_get rows k)))
                done
              end
          | Floats s, Floats src ->
              s.buf <- grow B.float64 s.buf (n + len);
              let dst = s.buf in
              for k = 0 to len - 1 do
                A.unsafe_set dst (n + k) (A.unsafe_get src (Array.unsafe_get rows k))
              done
          | Bools s, Bools src ->
              s.buf <- grow B.uint8 s.buf (n + len);
              let dst = s.buf in
              for k = 0 to len - 1 do
                A.unsafe_set dst (n + k)
                  (if A.unsafe_get src (Array.unsafe_get rows k) <> 0 then 1 else 0)
              done
          | Strings s, Strings src ->
              s.codes <- grow B.int32 s.codes (n + len);
              let dst = s.codes and sc = src.codes in
              for k = 0 to len - 1 do
                A.unsafe_set dst (n + k) (A.unsafe_get sc (Array.unsafe_get rows k))
              done
          | Lists _, _ -> assert false);
          b.length <- n + len

  (* One row: the common case of gathers, without the range machinery of [append]. *)
  let add_from : type a. a t -> a column -> int -> unit =
   fun b c i ->
    if i < 0 || i >= c.length then invalid_arg "Builder.add_from";
    match (b.store, c.data) with
    | Lists _, _ -> append b c ~pos:i ~len:1
    | Strings s, Strings src when s.dict != src.dict -> append b c ~pos:i ~len:1
    | _ ->
        let valid =
          match c.validity with None -> true | Some v -> A.unsafe_get v i <> 0
        in
        reserve b ~valid;
        let n = b.length in
        (match (b.store, c.data) with
        | Ints s, Ints src ->
            if s.is32 then promote_i64 s ~len:n ~needed:(n + 1)
            else ensure_i64 s (n + 1);
            A.unsafe_set s.buf64 n (A.unsafe_get src i)
        | Ints s, Ints32 src ->
            if s.is32 then begin
              ensure_i32 s (n + 1);
              A.unsafe_set s.buf32 n (A.unsafe_get src i)
            end
            else begin
              ensure_i64 s (n + 1);
              A.unsafe_set s.buf64 n (Int64.of_int32 (A.unsafe_get src i))
            end
        | Floats s, Floats src ->
            s.buf <- grow B.float64 s.buf (n + 1);
            A.unsafe_set s.buf n (A.unsafe_get src i)
        | Bools s, Bools src ->
            s.buf <- grow B.uint8 s.buf (n + 1);
            A.unsafe_set s.buf n (if A.unsafe_get src i <> 0 then 1 else 0)
        | Strings s, Strings src ->
            s.codes <- grow B.int32 s.codes (n + 1);
            A.unsafe_set s.codes n (A.unsafe_get src.codes i)
        | Lists _, _ -> assert false);
        b.length <- n + 1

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
      | Strings s -> Strings { codes = B.sub s.codes ~pos:0 ~len; dict = s.dict }
      | Lists s ->
          Lists
            { offsets = B.sub s.offsets ~pos:0 ~len:(len + 1); values = finish s.values }
    in
    let validity = if b.has_null then Some (B.sub b.validity ~pos:0 ~len) else None in
    { ty = b.ty; length = len; data; validity }
end

(* ---- Gather ---- *)

(* Typed loops (see [Builder.copy_i64]); [-1] gives 0. *)
let gather_i64 (src : B.int64s) (rows : int array) =
  let n = Array.length rows in
  let dst = B.create B.int64 n in
  for k = 0 to n - 1 do
    let i = Array.unsafe_get rows k in
    if i >= 0 then A.unsafe_set dst k (A.unsafe_get src i) else A.unsafe_set dst k 0L
  done;
  dst

let gather_f64 (src : B.float64s) (rows : int array) =
  let n = Array.length rows in
  let dst = B.create B.float64 n in
  for k = 0 to n - 1 do
    let i = Array.unsafe_get rows k in
    if i >= 0 then A.unsafe_set dst k (A.unsafe_get src i) else A.unsafe_set dst k 0.
  done;
  dst

let gather_u8 (src : B.uint8s) (rows : int array) =
  let n = Array.length rows in
  let dst = B.create B.uint8 n in
  for k = 0 to n - 1 do
    let i = Array.unsafe_get rows k in
    A.unsafe_set dst k (if i >= 0 then A.unsafe_get src i else 0)
  done;
  dst

let gather_i32 (src : B.int32s) (rows : int array) =
  let n = Array.length rows in
  let dst = B.create B.int32 n in
  for k = 0 to n - 1 do
    let i = Array.unsafe_get rows k in
    if i >= 0 then A.unsafe_set dst k (A.unsafe_get src i) else A.unsafe_set dst k 0l
  done;
  dst

let rec gather : type a. a t -> int array -> a t =
 fun c rows ->
  let n = Array.length rows in
  let missing = ref false in
  for k = 0 to n - 1 do
    let i = Array.unsafe_get rows k in
    if i < -1 || i >= c.length then invalid_arg "Column.gather: index out of bounds";
    if i < 0 then missing := true
  done;
  let validity =
    match c.validity with
    | None when not !missing -> None
    | None ->
        let v = B.create B.uint8 n in
        for k = 0 to n - 1 do
          A.unsafe_set v k (if Array.unsafe_get rows k < 0 then 0 else 1)
        done;
        Some v
    | Some v ->
        let g = gather_u8 v rows in
        let nulls = ref false in
        for k = 0 to n - 1 do
          if A.unsafe_get g k = 0 then nulls := true
        done;
        if !nulls then Some g else None
  in
  let data : a data =
    match c.data with
    | Ints src -> Ints (gather_i64 src rows)
    | Ints32 src -> Ints32 (gather_i32 src rows)
    | Floats src -> Floats (gather_f64 src rows)
    | Bools src ->
        let g = gather_u8 src rows in
        for k = 0 to n - 1 do
          if A.unsafe_get g k <> 0 then A.unsafe_set g k 1
        done;
        Bools g
    | Strings { codes; dict } -> Strings { codes = gather_i32 codes rows; dict }
    | Lists { offsets; values } ->
        let off = B.create B.int64 (n + 1) in
        A.unsafe_set off 0 0L;
        let total = ref 0 in
        for k = 0 to n - 1 do
          let i = Array.unsafe_get rows k in
          if i >= 0 then
            total :=
              !total
              + Int64.to_int (A.unsafe_get offsets (i + 1))
              - Int64.to_int (A.unsafe_get offsets i);
          A.unsafe_set off (k + 1) (Int64.of_int !total)
        done;
        let elements = Array.make !total 0 in
        let p = ref 0 in
        for k = 0 to n - 1 do
          let i = Array.unsafe_get rows k in
          if i >= 0 then
            for e = Int64.to_int (A.unsafe_get offsets i)
                to Int64.to_int (A.unsafe_get offsets (i + 1)) - 1 do
              Array.unsafe_set elements !p e;
              incr p
            done
        done;
        Lists { offsets = off; values = gather values elements }
  in
  { c with length = n; data; validity }

(* Typed multi-chunk gatherers: monomorphic in the Bigarray element kind so ocamlopt
   inlines element loads/stores instead of calling caml_ba_get_1 / caml_ba_set_1. *)
let gather_chunks_i64 (src : B.int64s array) n nulls (ids : int array) (offsets : int array) =
  let dst = B.create B.int64 n in
  if not nulls then
    for k = 0 to n - 1 do
      let s = Array.unsafe_get src (Array.unsafe_get ids k) in
      A.unsafe_set dst k (A.unsafe_get s (Array.unsafe_get offsets k))
    done
  else
    for k = 0 to n - 1 do
      let c = Array.unsafe_get ids k in
      if c >= 0 then
        A.unsafe_set dst k
          (A.unsafe_get (Array.unsafe_get src c) (Array.unsafe_get offsets k))
      else A.unsafe_set dst k 0L
    done;
  dst

let gather_chunks_f64 (src : B.float64s array) n nulls (ids : int array) (offsets : int array) =
  let dst = B.create B.float64 n in
  if not nulls then
    for k = 0 to n - 1 do
      let s = Array.unsafe_get src (Array.unsafe_get ids k) in
      A.unsafe_set dst k (A.unsafe_get s (Array.unsafe_get offsets k))
    done
  else
    for k = 0 to n - 1 do
      let c = Array.unsafe_get ids k in
      if c >= 0 then
        A.unsafe_set dst k
          (A.unsafe_get (Array.unsafe_get src c) (Array.unsafe_get offsets k))
      else A.unsafe_set dst k 0.
    done;
  dst

let gather_chunks_i32 (src : B.int32s array) n nulls (ids : int array) (offsets : int array) =
  let dst = B.create B.int32 n in
  if not nulls then
    for k = 0 to n - 1 do
      let s = Array.unsafe_get src (Array.unsafe_get ids k) in
      A.unsafe_set dst k (A.unsafe_get s (Array.unsafe_get offsets k))
    done
  else
    for k = 0 to n - 1 do
      let c = Array.unsafe_get ids k in
      if c >= 0 then
        A.unsafe_set dst k
          (A.unsafe_get (Array.unsafe_get src c) (Array.unsafe_get offsets k))
      else A.unsafe_set dst k 0l
    done;
  dst

let gather_chunks_bool (src : B.uint8s array) n nulls (ids : int array) (offsets : int array) =
  let dst = B.create B.uint8 n in
  if not nulls then
    for k = 0 to n - 1 do
      let s = Array.unsafe_get src (Array.unsafe_get ids k) in
      A.unsafe_set dst k
        (if A.unsafe_get s (Array.unsafe_get offsets k) <> 0 then 1 else 0)
    done
  else
    for k = 0 to n - 1 do
      let c = Array.unsafe_get ids k in
      if c >= 0 then
        A.unsafe_set dst k
          (if A.unsafe_get (Array.unsafe_get src c) (Array.unsafe_get offsets k) <> 0 then 1
           else 0)
      else A.unsafe_set dst k 0
    done;
  dst

(* Rows [offsets.(k)] of [chunks.(ids.(k))]: typed loops when every chunk has the same
   representation (and dictionary), a builder otherwise. *)
(* What depends only on the chunks is computed once: the returned function is called per
   batch (a lookup join over thousands of chunks). *)
let chunk_gatherer_unchecked (type a) (chunks : a t array) :
    nulls:bool -> int array -> int array -> a t =
  let nchunks = Array.length chunks in
  let validities = Array.map (fun c -> c.validity) chunks in
  let no_validity = Array.for_all Option.is_none validities in
  let validity n nulls ids offsets =
    if (not nulls) && no_validity then None
    else
      let v = B.create B.uint8 n in
      let has_null = ref false in
      if no_validity then
        for k = 0 to n - 1 do
          if Array.unsafe_get ids k < 0 then begin
            has_null := true;
            A.unsafe_set v k 0
          end
          else A.unsafe_set v k 1
        done
      else
        for k = 0 to n - 1 do
          let c = Array.unsafe_get ids k in
          let ok =
            if c < 0 then 0
            else
              match Array.unsafe_get validities c with
              | None -> 1
              | Some cv -> A.unsafe_get cv (Array.unsafe_get offsets k)
          in
          if ok = 0 then has_null := true;
          A.unsafe_set v k ok
        done;
      if !has_null then Some v else None
  in
  if nchunks = 1 then fun ~nulls ids offsets ->
    gather chunks.(0)
      (if nulls then Array.mapi (fun k o -> if Array.unsafe_get ids k < 0 then -1 else o) offsets
       else offsets)
  else if nchunks = 0 then fun ~nulls:_ _ _ ->
    invalid_arg "Column.gather_chunks: no chunk"
  else
    let same_dict =
      match chunks.(0).data with
      | Strings { dict; _ } ->
          Array.for_all (fun (c : string t) -> match c.data with Strings s -> s.dict == dict) chunks
      | _ -> false
    in
    let gather_int_chunks (chunks : int t array) =
      let all32 =
        Array.for_all (fun (c : int t) -> match c.data with Ints32 _ -> true | Ints _ -> false) chunks
      in
      if all32 then
        let src = Array.map (fun (c : int t) -> match c.data with Ints32 x -> x | Ints _ -> assert false) chunks in
        fun ~nulls ids offsets ->
          let n = Array.length ids in
          {
            (chunks.(0)) with
            length = n;
            data = Ints32 (gather_chunks_i32 src n nulls ids offsets);
            validity = validity n nulls ids offsets;
          }
      else
        let src = Array.map to_int64s chunks in
        fun ~nulls ids offsets ->
          let n = Array.length ids in
          {
            (chunks.(0)) with
            length = n;
            data = Ints (gather_chunks_i64 src n nulls ids offsets);
            validity = validity n nulls ids offsets;
          }
    in
    match chunks.(0).data with
    | Ints _ -> gather_int_chunks chunks
    | Ints32 _ -> gather_int_chunks chunks
    | Floats _ ->
        let src = Array.map (fun (c : float t) -> match c.data with Floats x -> x) chunks in
        fun ~nulls ids offsets ->
          let n = Array.length ids in
          {
            (chunks.(0)) with
            length = n;
            data = Floats (gather_chunks_f64 src n nulls ids offsets);
            validity = validity n nulls ids offsets;
          }
    | Bools _ ->
        let src = Array.map (fun (c : bool t) -> match c.data with Bools x -> x) chunks in
        fun ~nulls ids offsets ->
          let n = Array.length ids in
          {
            (chunks.(0)) with
            length = n;
            data = Bools (gather_chunks_bool src n nulls ids offsets);
            validity = validity n nulls ids offsets;
          }
    | Strings { dict; _ } when same_dict ->
        let src = Array.map (fun (c : string t) -> match c.data with Strings s -> s.codes) chunks in
        fun ~nulls ids offsets ->
          let n = Array.length ids in
          {
            (chunks.(0)) with
            length = n;
            data = Strings { codes = gather_chunks_i32 src n nulls ids offsets; dict };
            validity = validity n nulls ids offsets;
          }
    | _ ->
        (* The chunks' dictionary if they share one; otherwise a fresh one, never adding
           to a shared dictionary (this may run on several domains). *)
        let d = dict chunks.(0) in
        let shared = Array.for_all (fun c -> match (dict c, d) with Some a, Some b -> a == b | None, None -> true | _ -> false) chunks in
        fun ~nulls:_ ids offsets ->
          let n = Array.length ids in
          let b = Builder.create ~capacity:n ?dict:(if shared then d else None) chunks.(0).ty in
          for k = 0 to n - 1 do
            let c = Array.unsafe_get ids k in
            if c < 0 then Builder.add_null b
            else Builder.add_from b (Array.unsafe_get chunks c) (Array.unsafe_get offsets k)
          done;
          Builder.finish b

let chunk_gatherer (type a) (chunks : a t array) : int array -> int array -> a t =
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
        if c < 0 || c >= nchunks || o < 0 || o >= Array.unsafe_get lengths c then
          invalid_arg "Column.gather_chunks: index out of bounds"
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
  | Floats x, Floats y -> null_aware a b (fun i j -> Float.compare (A.get x i) (A.get y j))
  | Bools x, Bools y ->
      null_aware a b (fun i j -> Bool.compare (A.get x i <> 0) (A.get y j <> 0))
  | Strings x, Strings y ->
      null_aware a b (fun i j ->
          let cx = Int32.to_int (A.get x.codes i) and cy = Int32.to_int (A.get y.codes j) in
          if x.dict == y.dict && cx = cy then 0 else Dict.compare x.dict cx y.dict cy)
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
      | None, None -> fun i j -> Int64.equal (A.get x i) (Int64.of_int32 (A.get y j))
      | _ ->
          fun i j ->
            let ni = is_null a i and nj = is_null b j in
            if ni || nj then ni && nj else Int64.equal (A.get x i) (Int64.of_int32 (A.get y j)))
  | Ints32 x, Ints y -> (
      match (a.validity, b.validity) with
      | None, None -> fun i j -> Int64.equal (Int64.of_int32 (A.get x i)) (A.get y j)
      | _ ->
          fun i j ->
            let ni = is_null a i and nj = is_null b j in
            if ni || nj then ni && nj else Int64.equal (Int64.of_int32 (A.get x i)) (A.get y j))
  | Strings x, Strings y when x.dict == y.dict -> (
      match (a.validity, b.validity) with
      | None, None -> fun i j -> Int32.equal (A.get x.codes i) (A.get y.codes j)
      | _ ->
          fun i j ->
            let ni = is_null a i and nj = is_null b j in
            if ni || nj then ni && nj else Int32.equal (A.get x.codes i) (A.get y.codes j))
  | _ ->
      let c = comparator a b in
      fun i j -> c i j = 0

let with_dict d c =
  match dict c with
  | None -> c
  | Some d' when d' == d -> c
  | Some _ ->
      let b = Builder.create ~dict:d c.ty in
      Builder.append b c ~pos:0 ~len:c.length;
      Builder.finish b

let of_list ty l =
  let b = Builder.create ty in
  List.iter (Builder.add b) l;
  Builder.finish b

let of_options ty l =
  let b = Builder.create ty in
  List.iter (function Some v -> Builder.add b v | None -> Builder.add_null b) l;
  Builder.finish b
