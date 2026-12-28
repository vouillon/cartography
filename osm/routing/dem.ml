module A1 = Bigarray.Array1
module Int_tbl = Hashtbl.Make (Int)

type grid = (float, Bigarray.float32_elt, Bigarray.c_layout) A1.t

(* ---- O(1) LRU cache with sharded concurrent in-flight deduplication ---- *)

module Recent = struct
  type 'a node = {
    key : int;
    value : 'a;
    mutable prev : 'a node option;
    mutable next : 'a node option;
  }

  type 'a t = {
    cap : int;
    table : 'a node Int_tbl.t;
    mutable head : 'a node option;
    mutable tail : 'a node option;
  }

  let create cap =
    { cap = max 1 cap; table = Int_tbl.create cap; head = None; tail = None }

  let detach t node =
    (match node.prev with
    | None -> t.head <- node.next
    | Some p -> p.next <- node.next);
    (match node.next with
    | None -> t.tail <- node.prev
    | Some n -> n.prev <- node.prev);
    node.prev <- None;
    node.next <- None

  let push_front t node =
    node.prev <- None;
    node.next <- t.head;
    (match t.head with
    | None -> t.tail <- Some node
    | Some h -> h.prev <- Some node);
    t.head <- Some node

  let find_opt t key =
    match Int_tbl.find_opt t.table key with
    | None -> None
    | Some node ->
        detach t node;
        push_front t node;
        Some node.value

  let replace t key value =
    (match Int_tbl.find_opt t.table key with
    | None -> ()
    | Some node ->
        detach t node;
        Int_tbl.remove t.table key);
    while Int_tbl.length t.table >= t.cap do
      match t.tail with
      | None -> ()
      | Some old ->
          detach t old;
          Int_tbl.remove t.table old.key
    done;
    let node = { key; value; prev = None; next = None } in
    push_front t node;
    Int_tbl.replace t.table key node
end

module Sharded_lru = struct
  type 'a shard = {
    lock : Mutex.t;
    cond : Condition.t;
    lru : 'a Recent.t;
    inflight : unit Int_tbl.t;
  }

  type 'a t = { mask : int; shards : 'a shard array }

  (* [shards] must be a power of two. *)
  let create ~shards ~total =
    let per = max 1 ((total + shards - 1) / shards) in
    {
      mask = shards - 1;
      shards =
        Array.init shards (fun _ ->
            {
              lock = Mutex.create ();
              cond = Condition.create ();
              lru = Recent.create per;
              inflight = Int_tbl.create 4;
            });
    }

  let find t key make =
    let s = t.shards.(Int.hash key land t.mask) in
    let rec lookup () =
      match Recent.find_opt s.lru key with
      | Some v -> Some v
      | None ->
          if Int_tbl.mem s.inflight key then begin
            Condition.wait s.cond s.lock;
            lookup ()
          end
          else begin
            Int_tbl.replace s.inflight key ();
            None
          end
    in
    match Mutex.protect s.lock lookup with
    | Some v -> v
    | None -> (
        let res = try Ok (make ()) with exn -> Error exn in
        Mutex.protect s.lock (fun () ->
            Int_tbl.remove s.inflight key;
            (match res with
            | Ok v -> Recent.replace s.lru key v
            | Error _ -> ());
            Condition.broadcast s.cond);
        match res with Ok v -> v | Error exn -> raise exn)
end

(* ---- Packs ---- *)

type pack = {
  file : string;
  cuts : int array;  (** Where the parts after the first begin. *)
  min_z : int;
  max_z : int;
  pages : string;  (** 32 bytes each: first id, end, first run, runs, key. *)
  leaves : int;
  data : int;
  recent : string Sharded_lru.t;  (** Pages of runs. *)
  ch_lock : Mutex.t;
  ch_pool : in_channel array Queue.t;
  mutable all_channels : in_channel array list;
}

let u32 s i = Int32.to_int (String.get_int32_le s i) land 0xFFFF_FFFF
let u64 s i = Int64.to_int (String.get_int64_le s i)

(* As [part_path] in dempack.py. *)
let part_path file p =
  if p = 0 then file
  else
    Printf.sprintf "%s.%03d%s"
      (Filename.remove_extension file)
      p (Filename.extension file)

let open_parts_from ?first file cuts =
  let n = 1 + Array.length cuts in
  let opened = ref [] in
  let open_one p =
    let ic = open_in_bin (part_path file p) in
    opened := ic :: !opened;
    ic
  in
  try
    Array.init n (fun p ->
        if p = 0 then
          match first with
          | Some ic ->
              opened := ic :: !opened;
              ic
          | None -> open_one 0
        else open_one p)
  with exn ->
    List.iter close_in_noerr !opened;
    raise exn

let with_channels p f =
  let chs =
    Mutex.protect p.ch_lock (fun () ->
        if Queue.is_empty p.ch_pool then None else Some (Queue.pop p.ch_pool))
  in
  let chs =
    match chs with
    | Some c -> c
    | None ->
        let c = open_parts_from p.file p.cuts in
        Mutex.protect p.ch_lock (fun () ->
            p.all_channels <- c :: p.all_channels);
        c
  in
  Fun.protect
    ~finally:(fun () ->
      Mutex.protect p.ch_lock (fun () -> Queue.push chs p.ch_pool))
    (fun () -> f chs)

let read p ~at ~len =
  let k = ref 0 in
  Array.iteri (fun i cut -> if cut <= at then k := i + 1) p.cuts;
  let base = if !k = 0 then 0 else p.cuts.(!k - 1) in
  with_channels p (fun chs ->
      let ic = chs.(!k) in
      LargeFile.seek_in ic (Int64.of_int (at - base));
      really_input_string ic len)

let open_pack file =
  let fail () = failwith (file ^ ": not a terrain pack (DEMPACK2)") in
  let ic = try open_in_bin file with Sys_error m -> failwith m in
  let h, pages, cuts =
    try
      let h = really_input_string ic 64 in
      if
        (not (String.starts_with ~prefix:"DEMPACK2" h))
        || String.get_uint16_le h 10 <> 256
        || Char.code h.[12] <> 2
      then fail ();
      let pages = really_input_string ic (32 * u32 h 16) in
      let cuts =
        if Char.code h.[13] land 1 = 0 then [||]
        else
          let n = u64 (really_input_string ic 8) 0 in
          let s = really_input_string ic (8 * n) in
          Array.init n (fun i -> u64 s (8 * i))
      in
      (h, pages, cuts)
    with
    | End_of_file ->
        close_in_noerr ic;
        fail ()
    | exn ->
        close_in_noerr ic;
        raise exn
  in
  let channels = open_parts_from ~first:ic file cuts in
  let ch_pool = Queue.create () in
  Queue.push channels ch_pool;
  {
    file;
    cuts;
    min_z = Char.code h.[8];
    max_z = Char.code h.[9];
    pages;
    leaves = u64 h 24;
    data = u64 h 32;
    recent = Sharded_lru.create ~shards:8 ~total:256;
    ch_lock = Mutex.create ();
    ch_pool;
    all_channels = [ channels ];
  }

let close_pack p =
  Mutex.protect p.ch_lock (fun () ->
      List.iter (Array.iter close_in_noerr) p.all_channels;
      p.all_channels <- [];
      Queue.clear p.ch_pool)

(* The tiles of all zooms in one numbering, along a Hilbert curve ([tile_id] in
   dempack.py). *)
let tile_id z x y =
  let rec go bit x y d =
    if bit < 0 then d
    else
      let s = 1 lsl bit in
      let rx = (x lsr bit) land 1 and ry = (y lsr bit) land 1 in
      let d = d + (s * s * (3 * rx lxor ry)) in
      let x = x land (s - 1) and y = y land (s - 1) in
      if ry = 1 then go (bit - 1) x y d
      else if rx = 1 then go (bit - 1) (s - 1 - y) (s - 1 - x) d
      else go (bit - 1) y x d
  in
  go (z - 1) x y (((1 lsl (2 * z)) - 1) / 3)

(* The last of [n] sorted items at most [key], -1 if none. *)
let last_at_most n item key =
  let lo = ref (-1) and hi = ref n in
  while !hi - !lo > 1 do
    let mid = (!lo + !hi) / 2 in
    if item mid <= key then lo := mid else hi := mid
  done;
  !lo

type payload = Flat of float | Blob of string

let find_tile p ~z ~x ~y =
  if z < p.min_z || z > p.max_z then None
  else
    let id = tile_id z x y in
    let n = String.length p.pages / 32 in
    let page = last_at_most n (fun i -> u32 p.pages (32 * i)) id in
    if page < 0 || id >= u32 p.pages ((32 * page) + 4) then None
    else
      let runs = u32 p.pages ((32 * page) + 12) in
      let leaf =
        Sharded_lru.find p.recent page (fun () ->
            read p
              ~at:(p.leaves + (36 * u32 p.pages ((32 * page) + 8)))
              ~len:(36 * runs))
      in
      let run = last_at_most runs (fun i -> u32 leaf (36 * i)) id in
      if run < 0 || id >= u32 leaf (36 * run) + u32 leaf ((36 * run) + 4) then
        None
      else
        let ref_ = String.get_int64_le leaf ((36 * run) + 8) in
        if Int64.compare ref_ 0L < 0 then
          Some (Flat (Int32.float_of_bits (Int64.to_int32 ref_)))
        else
          let ref_ = Int64.to_int ref_ in
          Some
            (Blob
               (read p
                  ~at:(p.data + (ref_ land ((1 lsl 44) - 1)))
                  ~len:(ref_ lsr 44)))

(* ---- Tiles ---- *)

type t = {
  tile : z:int -> x:int -> y:int -> grid option;
  close : unit -> unit;
  decoded : int Atomic.t;
  coarse : grid option Sharded_lru.t;
  raw : grid option Sharded_lru.t;
  smooth : grid option Sharded_lru.t;
}

let zoom = 12
let side = 1 lsl zoom

(* Samples in a tile of the packs: from -2 to 257 in both directions. *)
let n = 260

let grid size f : grid =
  let g = A1.create Bigarray.float32 Bigarray.c_layout (size * size) in
  for j = 0 to size - 1 do
    for i = 0 to size - 1 do
      A1.unsafe_set g ((j * size) + i) (f i j)
    done
  done;
  g

let make ~close ~decoded tile =
  {
    tile;
    close;
    decoded;
    coarse = Sharded_lru.create ~shards:8 ~total:256;
    raw = Sharded_lru.create ~shards:32 ~total:1024;
    smooth = Sharded_lru.create ~shards:32 ~total:2048;
  }

let of_tiles f =
  let decoded = Atomic.make 0 in
  make ~close:ignore ~decoded (fun ~z ~x ~y ->
      Option.map
        (fun h ->
          Atomic.incr decoded;
          grid n (fun i j -> h (i - 2) (j - 2)))
        (f ~z ~x ~y))

let default_tool () =
  match Sys.getenv_opt "OSM_NG_DEM" with
  | Some b -> b
  | None ->
      let local = "dem-rs/target/release/dem" in
      if Sys.file_exists local then local else "dem"

let open_packs ?tool files =
  Sys.set_signal Sys.sigpipe Sys.Signal_ignore;
  let packs =
    let opened = ref [] in
    try
      List.map
        (fun file ->
          let p = open_pack file in
          opened := p :: !opened;
          p)
        files
    with exn ->
      List.iter close_pack !opened;
      raise exn
  in
  let tool = match tool with Some t -> t | None -> default_tool () in
  let decoded = Atomic.make 0 in
  let worker_lock = Mutex.create () in
  let worker_pool : (in_channel * out_channel * bytes) Queue.t =
    Queue.create ()
  in
  let all_workers = ref [] in
  let acquire_worker () =
    match
      Mutex.protect worker_lock (fun () ->
          if Queue.is_empty worker_pool then None
          else Some (Queue.pop worker_pool))
    with
    | Some w -> w
    | None ->
        let ic, oc =
          Unix.open_process_args tool [| tool; "--decode-stream" |]
        in
        let bytes = Bytes.create (4 * n * n) in
        Mutex.protect worker_lock (fun () ->
            all_workers := (ic, oc) :: !all_workers);
        (ic, oc, bytes)
  in
  let release_worker w =
    Mutex.protect worker_lock (fun () -> Queue.push w worker_pool)
  in
  let decode blob =
    let ((ic, oc, bytes) as w) = acquire_worker () in
    try
      let len = Bytes.create 4 in
      Bytes.set_int32_le len 0 (Int32.of_int (String.length blob));
      output_bytes oc len;
      output_string oc blob;
      flush oc;
      really_input ic bytes 0 (Bytes.length bytes);
      Atomic.incr decoded;
      let g = A1.create Bigarray.float32 Bigarray.c_layout (n * n) in
      for idx = 0 to (n * n) - 1 do
        A1.unsafe_set g idx
          (Int32.float_of_bits (Bytes.get_int32_le bytes (4 * idx)))
      done;
      release_worker w;
      g
    with End_of_file | Sys_error _ ->
      failwith
        (tool
       ^ " --decode-stream failed (build it with: cd dem-rs && cargo build \
          --offline --release; or pass --dem-tool)")
  in
  let tile ~z ~x ~y =
    List.find_map (fun p -> find_tile p ~z ~x ~y) packs
    |> Option.map (function
      | Flat h -> grid n (fun _ _ -> h)
      | Blob b -> decode b)
  in
  let close () =
    List.iter close_pack packs;
    let workers =
      Mutex.protect worker_lock (fun () ->
          let ws = !all_workers in
          all_workers := [];
          Queue.clear worker_pool;
          ws)
    in
    List.iter
      (fun proc -> ignore (Unix.close_process proc : Unix.process_status))
      workers
  in
  make ~close ~decoded tile

let close t = t.close ()
let decoded t = Atomic.get t.decoded

let bilinear (g : grid) ~row ~x ~y =
  let hi = row - 2 in
  let i = max 0 (min hi (Float.to_int (Float.floor x)))
  and j = max 0 (min hi (Float.to_int (Float.floor y))) in
  let u = Float.max 0. (Float.min 1. (x -. float i))
  and v = Float.max 0. (Float.min 1. (y -. float j)) in
  let idx0 = (j * row) + i in
  let idx1 = idx0 + row in
  let a00 = A1.unsafe_get g idx0
  and a10 = A1.unsafe_get g (idx0 + 1)
  and a01 = A1.unsafe_get g idx1
  and a11 = A1.unsafe_get g (idx1 + 1) in
  let r0 = a00 +. (u *. (a10 -. a00)) and r1 = a01 +. (u *. (a11 -. a01)) in
  r0 +. (v *. (r1 -. r0))

let coarse_tile t ~z ~x ~y =
  let key = (z lsl 24) lor (y lsl 12) lor x in
  Sharded_lru.find t.coarse key (fun () -> t.tile ~z ~x ~y)

(* A tile of zoom 12, if needed from a coarser one. *)
let raw t x y =
  if y < 0 || y >= side then None
  else
    let x = x land (side - 1) in
    Sharded_lru.find t.raw
      ((y * side) + x)
      (fun () ->
        let rec from z =
          if z < 0 then None
          else
            let d = zoom - z in
            let loaded =
              if d = 0 then t.tile ~z ~x ~y
              else coarse_tile t ~z ~x:(x lsr d) ~y:(y lsr d)
            in
            match loaded with
            | None -> from (z - 1)
            | Some g when d = 0 -> Some g
            | Some g ->
                let scale = float (1 lsl d) in
                let x0 = 256 * (x land ((1 lsl d) - 1))
                and y0 = 256 * (y land ((1 lsl d) - 1)) in
                Some
                  (grid n (fun i j ->
                       bilinear g ~row:n
                         ~x:((float (x0 + i - 2) /. scale) +. 2.)
                         ~y:((float (y0 + j - 2) /. scale) +. 2.)))
        in
        from zoom)

(* ---- The average ---- *)

let sigma_m = 45.
let smooth_row = 257

(* The samples 0 to 256 of a tile, averaged over what is known around them. *)
let smoothed t x y =
  Sharded_lru.find t.smooth
    ((y * side) + x)
    (fun () ->
      match raw t x y with
      | None -> None
      | Some own ->
          let lat =
            Float.atan
              (Float.sinh
                 (Float.pi *. (1. -. (2. *. (float y +. 0.5) /. float side))))
          in
          let metres = 40_075_016.7 *. cos lat /. float (256 * side) in
          let sigma = sigma_m /. metres in
          let r = min 64 (Float.to_int (Float.ceil (2.5 *. sigma))) in
          let klen = (2 * r) + 1 in
          let kernel =
            Float.Array.init klen (fun k ->
                exp (-0.5 *. ((float (k - r) /. sigma) ** 2.)))
          in
          let kernel_sum = ref 0. in
          for k = 0 to klen - 1 do
            kernel_sum := !kernel_sum +. Float.Array.unsafe_get kernel k
          done;
          let ksum = !kernel_sum in
          let around =
            Array.init 9 (fun k ->
                if k = 4 then Some own
                else raw t (x + (k mod 3) - 1) (y + (k / 3) - 1))
          in
          (* The tile's own samples first, beyond its edges too. *)
          let sample i j =
            if i >= -2 && i <= 257 && j >= -2 && j <= 257 then
              A1.unsafe_get own (((j + 2) * n) + i + 2)
            else
              let side v = if v < 0 then 0 else if v > 256 then 2 else 1 in
              match around.((3 * side j) + side i) with
              | None -> nan
              | Some g ->
                  A1.get g
                    (((j - (256 * (side j - 1)) + 2) * n)
                    + i
                    - (256 * (side i - 1))
                    + 2)
          in
          let rows = smooth_row + (2 * r) in
          let sums = Float.Array.make (smooth_row * rows) 0.
          and weights = Float.Array.make (smooth_row * rows) 0. in
          let line = Float.Array.make rows 0. in
          let any_nan = ref false in
          for j = 0 to rows - 1 do
            let row_nan = ref false in
            for i = 0 to rows - 1 do
              let h = sample (i - r) (j - r) in
              if Float.is_nan h then row_nan := true;
              Float.Array.unsafe_set line i h
            done;
            let row_off = j * smooth_row in
            if not !row_nan then
              for i = 0 to smooth_row - 1 do
                let s = ref 0. in
                for k = 0 to klen - 1 do
                  s :=
                    !s
                    +. Float.Array.unsafe_get kernel k
                       *. Float.Array.unsafe_get line (i + k)
                done;
                Float.Array.unsafe_set sums (row_off + i) !s;
                Float.Array.unsafe_set weights (row_off + i) ksum
              done
            else begin
              any_nan := true;
              for i = 0 to smooth_row - 1 do
                let s = ref 0. and w = ref 0. in
                for k = 0 to klen - 1 do
                  let h = Float.Array.unsafe_get line (i + k) in
                  if not (Float.is_nan h) then begin
                    let wk = Float.Array.unsafe_get kernel k in
                    s := !s +. (wk *. h);
                    w := !w +. wk
                  end
                done;
                Float.Array.unsafe_set sums (row_off + i) !s;
                Float.Array.unsafe_set weights (row_off + i) !w
              done
            end
          done;
          let g =
            A1.create Bigarray.float32 Bigarray.c_layout
              (smooth_row * smooth_row)
          in
          let row_s = Float.Array.make smooth_row 0. in
          if not !any_nan then begin
            let total_w = ref 0. in
            for k = 0 to klen - 1 do
              total_w := !total_w +. (Float.Array.unsafe_get kernel k *. ksum)
            done;
            let denom = !total_w in
            for j = 0 to smooth_row - 1 do
              for i = 0 to smooth_row - 1 do
                Float.Array.unsafe_set row_s i 0.
              done;
              for k = 0 to klen - 1 do
                let wk = Float.Array.unsafe_get kernel k in
                let src = (j + k) * smooth_row in
                for i = 0 to smooth_row - 1 do
                  Float.Array.unsafe_set row_s i
                    (Float.Array.unsafe_get row_s i
                    +. (wk *. Float.Array.unsafe_get sums (src + i)))
                done
              done;
              let dst = j * smooth_row in
              for i = 0 to smooth_row - 1 do
                A1.unsafe_set g (dst + i)
                  (Float.Array.unsafe_get row_s i /. denom)
              done
            done
          end
          else begin
            let row_w = Float.Array.make smooth_row 0. in
            for j = 0 to smooth_row - 1 do
              for i = 0 to smooth_row - 1 do
                Float.Array.unsafe_set row_s i 0.;
                Float.Array.unsafe_set row_w i 0.
              done;
              for k = 0 to klen - 1 do
                let wk = Float.Array.unsafe_get kernel k in
                let src = (j + k) * smooth_row in
                for i = 0 to smooth_row - 1 do
                  Float.Array.unsafe_set row_s i
                    (Float.Array.unsafe_get row_s i
                    +. (wk *. Float.Array.unsafe_get sums (src + i)));
                  Float.Array.unsafe_set row_w i
                    (Float.Array.unsafe_get row_w i
                    +. (wk *. Float.Array.unsafe_get weights (src + i)))
                done
              done;
              let dst = j * smooth_row in
              for i = 0 to smooth_row - 1 do
                A1.unsafe_set g (dst + i)
                  (Float.Array.unsafe_get row_s i
                  /. Float.Array.unsafe_get row_w i)
              done
            done
          end;
          Some g)

let reader t =
  let key = ref (-1) and tile = ref None in
  let size = float (256 * side) in
  fun ~lon ~lat ->
    let phi = float lat *. 1e-7 *. Float.pi /. 180. in
    let y =
      size
      *. (1. -. (Float.log (Float.tan phi +. (1. /. cos phi)) /. Float.pi))
      /. 2.
    in
    let x = size *. ((float lon *. 1e-7) +. 180.) /. 360. in
    if not (y >=. 0. && y <. size) then nan
    else begin
      let tx = (Float.to_int (Float.floor x) asr 8) land (side - 1)
      and ty = Float.to_int y lsr 8 in
      let k = (ty * side) + tx in
      if k <> !key then begin
        tile := smoothed t tx ty;
        key := k
      end;
      match !tile with
      | None -> nan
      | Some g ->
          let x = x -. (256. *. Float.floor (x /. 256.)) in
          bilinear g ~row:smooth_row ~x ~y:(y -. float (256 * ty))
    end
