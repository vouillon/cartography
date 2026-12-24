module A1 = Bigarray.Array1
module Int_tbl = Hashtbl.Make (Int)

type grid = (float, Bigarray.float32_elt, Bigarray.c_layout) A1.t

(* ---- The last used values ---- *)

module Recent = struct
  type 'a entry = { value : 'a; mutable used : int }
  type 'a t = { size : int; table : 'a entry Int_tbl.t; mutable clock : int }

  let create size = { size; table = Int_tbl.create size; clock = 0 }

  let find t key make =
    t.clock <- t.clock + 1;
    match Int_tbl.find_opt t.table key with
    | Some e ->
        e.used <- t.clock;
        e.value
    | None ->
        let value = make () in
        if Int_tbl.length t.table >= t.size then begin
          let oldest, _ =
            Int_tbl.fold
              (fun k e (k', used) ->
                if e.used < used then (k, e.used) else (k', used))
              t.table (0, max_int)
          in
          Int_tbl.remove t.table oldest
        end;
        Int_tbl.replace t.table key { value; used = t.clock };
        value
end

(* ---- Packs ---- *)

type pack = {
  channels : in_channel array;  (** Of the parts. *)
  cuts : int array;  (** Where the parts after the first begin. *)
  min_z : int;
  max_z : int;
  pages : string;  (** 32 bytes each: first id, end, first run, runs, key. *)
  leaves : int;
  data : int;
  recent : string Recent.t;  (** Pages of runs. *)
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

let read p ~at ~len =
  let k = ref 0 in
  Array.iteri (fun i cut -> if cut <= at then k := i + 1) p.cuts;
  let base = if !k = 0 then 0 else p.cuts.(!k - 1) in
  let ic = p.channels.(!k) in
  LargeFile.seek_in ic (Int64.of_int (at - base));
  really_input_string ic len

let open_pack file =
  let fail () = failwith (file ^ ": not a terrain pack (DEMPACK2)") in
  let ic = try open_in_bin file with Sys_error m -> failwith m in
  match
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
  | exception End_of_file -> fail ()
  | h, pages, cuts ->
      let part i = open_in_bin (part_path file (i + 1)) in
      {
        channels = Array.append [| ic |] (Array.init (Array.length cuts) part);
        cuts;
        min_z = Char.code h.[8];
        max_z = Char.code h.[9];
        pages;
        leaves = u64 h 24;
        data = u64 h 32;
        recent = Recent.create 64;
      }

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
        Recent.find p.recent page (fun () ->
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
  raw : grid option Recent.t;
  smooth : grid option Recent.t;
  lock : Mutex.t;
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
    raw = Recent.create 64;
    smooth = Recent.create 128;
    lock = Mutex.create ();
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
  let packs = List.map open_pack files in
  let tool = match tool with Some t -> t | None -> default_tool () in
  let decoded = Atomic.make 0 in
  let filter =
    lazy (Unix.open_process_args tool [| tool; "--decode-stream" |])
  in
  let bytes = Bytes.create (4 * n * n) in
  let decode blob =
    let ic, oc = Lazy.force filter in
    try
      let len = Bytes.create 4 in
      Bytes.set_int32_le len 0 (Int32.of_int (String.length blob));
      output_bytes oc len;
      output_string oc blob;
      flush oc;
      really_input ic bytes 0 (Bytes.length bytes);
      Atomic.incr decoded;
      grid n (fun i j ->
          Int32.float_of_bits (Bytes.get_int32_le bytes (4 * ((j * n) + i))))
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
    List.iter (fun p -> Array.iter close_in_noerr p.channels) packs;
    if Lazy.is_val filter then
      ignore (Unix.close_process (Lazy.force filter) : Unix.process_status)
  in
  make ~close ~decoded tile

let close t = t.close ()
let decoded t = Atomic.get t.decoded

let bilinear (g : grid) ~row ~x ~y =
  let i = Float.to_int (Float.floor x) and j = Float.to_int (Float.floor y) in
  let u = x -. float i and v = y -. float j in
  let at i j = A1.get g ((j * row) + i) in
  let mix q a b = a +. (q *. (b -. a)) in
  mix v
    (mix u (at i j) (at (i + 1) j))
    (mix u (at i (j + 1)) (at (i + 1) (j + 1)))

(* A tile of zoom 12, if needed from a coarser one. *)
let raw t x y =
  if y < 0 || y >= side then None
  else
    let x = x land (side - 1) in
    Recent.find t.raw
      ((y * side) + x)
      (fun () ->
        let rec from z =
          if z < 0 then None
          else
            let d = zoom - z in
            match t.tile ~z ~x:(x lsr d) ~y:(y lsr d) with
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
  Recent.find t.smooth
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
          let kernel =
            Array.init
              ((2 * r) + 1)
              (fun k -> exp (-0.5 *. ((float (k - r) /. sigma) ** 2.)))
          in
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
          for j = 0 to rows - 1 do
            for i = 0 to rows - 1 do
              Float.Array.set line i (sample (i - r) (j - r))
            done;
            for i = 0 to smooth_row - 1 do
              let s = ref 0. and w = ref 0. in
              for k = 0 to 2 * r do
                let h = Float.Array.get line (i + k) in
                if not (Float.is_nan h) then begin
                  s := !s +. (kernel.(k) *. h);
                  w := !w +. kernel.(k)
                end
              done;
              Float.Array.set sums ((j * smooth_row) + i) !s;
              Float.Array.set weights ((j * smooth_row) + i) !w
            done
          done;
          Some
            (grid smooth_row (fun i j ->
                 let s = ref 0. and w = ref 0. in
                 for k = 0 to 2 * r do
                   let at = ((j + k) * smooth_row) + i in
                   s := !s +. (kernel.(k) *. Float.Array.get sums at);
                   w := !w +. (kernel.(k) *. Float.Array.get weights at)
                 done;
                 !s /. !w)))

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
        tile := Mutex.protect t.lock (fun () -> smoothed t tx ty);
        key := k
      end;
      match !tile with
      | None -> nan
      | Some g ->
          let x = x -. (256. *. Float.floor (x /. 256.)) in
          bilinear g ~row:smooth_row ~x ~y:(y -. float (256 * ty))
    end
