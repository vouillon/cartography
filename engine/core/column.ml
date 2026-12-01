module B = Engine_buffer
module A = Bigarray.Array1

type _ data =
  | Ints : B.int64s -> int data
  | Floats : B.float64s -> float data
  | Bools : B.uint8s -> bool data
  | Strings : { codes : B.int32s; dict : Dict.t } -> string data
  | Lists : { offsets : B.int64s; values : 'a t } -> 'a list data

and 'a t = { ty : 'a Type.t; length : int; data : 'a data; validity : B.uint8s option }

type any = Any : 'a t -> any

let ty c = c.ty
let length c = c.length
let data c = c.data
let is_null c i = match c.validity with None -> false | Some v -> A.get v i = 0

let rec get : type a. a t -> int -> a =
 fun c i ->
  match c.data with
  | Ints b -> Int64.to_int (A.get b i)
  | Floats b -> A.get b i
  | Bools b -> A.get b i <> 0
  | Strings { codes; dict } -> Dict.get dict (Int32.to_int (A.get codes i))
  | Lists { offsets; values } ->
      let lo = Int64.to_int (A.get offsets i)
      and hi = Int64.to_int (A.get offsets (i + 1)) in
      List.init (hi - lo) (fun k -> get values (lo + k))

let get_opt c i = if is_null c i then None else Some (get c i)
let value c i = if is_null c i then Value.Null else Value.of_typed c.ty (get c i)

let sub (type a) (c : a t) ~pos ~len : a t =
  if pos < 0 || len < 0 || pos + len > c.length then invalid_arg "Column.sub";
  let data : a data =
    match c.data with
    | Ints b -> Ints (B.sub b ~pos ~len)
    | Floats b -> Floats (B.sub b ~pos ~len)
    | Bools b -> Bools (B.sub b ~pos ~len)
    | Strings { codes; dict } -> Strings { codes = B.sub codes ~pos ~len; dict }
    | Lists { offsets; values } ->
        Lists { offsets = B.sub offsets ~pos ~len:(len + 1); values }
  in
  { c with length = len; data; validity = Option.map (B.sub ~pos ~len) c.validity }

let cast (type a) (ty : a Type.t) (Any c) : a t =
  match Type.equal c.ty ty with
  | Some Equal -> c
  | None ->
      invalid_arg
        (Printf.sprintf "Column.cast: %s column used as %s" (Type.to_string c.ty)
           (Type.to_string ty))

let compare_at (type a) (a : a t) i (b : a t) j =
  match (is_null a i, is_null b j) with
  | true, true -> 0
  | true, false -> -1
  | false, true -> 1
  | false, false -> (
      match (a.data, b.data) with
      | Strings x, Strings y when x.dict == y.dict && A.get x.codes i = A.get y.codes j ->
          0
      | _ -> Type.compare a.ty (get a i) (get b j))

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

  type _ store =
    | Ints : { mutable buf : B.int64s } -> int store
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
  }

  type any = Any : 'a t -> any

  let initial = 16

  let rec create : type a. ?dict:Dict.t -> a Type.t -> a t =
   fun ?dict ty ->
    let store : a store =
      match ty with
      | Type.Int -> Ints { buf = B.create B.int64 initial }
      | Type.Float -> Floats { buf = B.create B.float64 initial }
      | Type.Bool -> Bools { buf = B.create B.uint8 initial }
      | Type.String ->
          let dict = match dict with Some d -> d | None -> Dict.create () in
          Strings { codes = B.create B.int32 initial; dict }
      | Type.List elt ->
          let offsets = B.create B.int64 initial in
          A.set offsets 0 0L;
          Lists { offsets; values = create elt }
    in
    { ty; store; length = 0; validity = B.create B.uint8 initial; has_null = false }

  let ty b = b.ty
  let length b = b.length

  (* Makes room for one more row and records its validity. *)
  let reserve b ~valid =
    let n = b.length in
    b.validity <- grow B.uint8 b.validity (n + 1);
    A.set b.validity n (if valid then 1 else 0);
    if not valid then b.has_null <- true

  let rec add : type a. a t -> a -> unit =
   fun b v ->
    reserve b ~valid:true;
    let n = b.length in
    (match b.store with
    | Ints s ->
        s.buf <- grow B.int64 s.buf (n + 1);
        A.set s.buf n (Int64.of_int v)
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

  let add_null (type a) (b : a t) =
    reserve b ~valid:false;
    let n = b.length in
    (match b.store with
    | Ints s ->
        s.buf <- grow B.int64 s.buf (n + 1);
        A.set s.buf n 0L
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

  let add_from (type a) (b : a t) (c : a column) i =
    if is_null c i then add_null b
    else
      match (b.store, c.data) with
      | Strings s, Strings src when s.dict == src.dict ->
          reserve b ~valid:true;
          let n = b.length in
          s.codes <- grow B.int32 s.codes (n + 1);
          A.set s.codes n (A.get src.codes i);
          b.length <- n + 1
      | _ -> add b (get c i)

  let rec finish : type a. a t -> a column =
   fun b ->
    let len = b.length in
    let data : a data =
      match b.store with
      | Ints s -> Ints (B.sub s.buf ~pos:0 ~len)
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

let dict_of (type a) (c : a t) : Dict.t option =
  match c.data with Strings { dict; _ } -> Some dict | _ -> None

let gather c rows =
  let b = Builder.create ?dict:(dict_of c) c.ty in
  Array.iter (fun i -> if i < 0 then Builder.add_null b else Builder.add_from b c i) rows;
  Builder.finish b

let of_list ty l =
  let b = Builder.create ty in
  List.iter (Builder.add b) l;
  Builder.finish b

let of_options ty l =
  let b = Builder.create ty in
  List.iter (function Some v -> Builder.add b v | None -> Builder.add_null b) l;
  Builder.finish b
