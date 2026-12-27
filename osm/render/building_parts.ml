open Engine
module F = Osm_geometry.Feature_tables
module P = F.Polygons
module C = Slice.String_list_codes
module H = Map_format.Building_height
module Int_tbl = Hashtbl.Make (Int)
module String_tbl = Hashtbl.Make (String)

(* Compact read-only open-addressed hash map for non-negative int keys:
   golden-ratio multiply-shift hash, linear probing, zero allocation on lookup. *)
module Flat_int_map = struct
  type t = { keys : int array; vals : int array; mask : int; count : int }

  let empty =
    { keys = [| min_int |]; vals = [| min_int |]; mask = 0; count = 0 }

  let is_empty m = m.count = 0

  let of_tbl (tbl : int Int_tbl.t) =
    let n = Int_tbl.length tbl in
    if n = 0 then empty
    else
      let cap =
        let rec go c = if c >= n * 2 then c else go (c lsl 1) in
        go 16
      in
      let mask = cap - 1 in
      let keys = Array.make cap min_int and vals = Array.make cap min_int in
      Int_tbl.iter
        (fun k v ->
          let rec ins i =
            if Array.unsafe_get keys i = min_int then begin
              Array.unsafe_set keys i k;
              Array.unsafe_set vals i v
            end
            else ins ((i + 1) land mask)
          in
          ins (((k * 0x4f1bbcdcbfa53e0b) lsr 31) land mask))
        tbl;
      { keys; vals; mask; count = n }

  let[@inline always] find_or m k ~default =
    let keys = m.keys and mask = m.mask in
    let rec go i =
      let ck = Array.unsafe_get keys i in
      if ck = k then Array.unsafe_get m.vals i
      else if ck = min_int then default
      else go ((i + 1) land mask)
    in
    go (((k * 0x4f1bbcdcbfa53e0b) lsr 31) land mask)
end

type step = {
  cls : int;
  bucket : int;
  sx : int array;
  sy : int array;
  srings : int array;
  spolygons : int array;
}

type step_store =
  | Mem of (int * step list) array
  | Disk of { path : string option ref; blocks : int array }

(* By feature: packed (cls, bucket) (-1: by its parts; bucket -1 = 0xffff);
   places maps feature key -> roof hilbert centre; step_store holds the roof
   steps in memory for small extracts or in a block-indexed temporary file for
   large/Planet builds. *)
type t = { parts : Flat_int_map.t; places : Flat_int_map.t; steps : step_store }

let none =
  { parts = Flat_int_map.empty; places = Flat_int_map.empty; steps = Mem [||] }

let[@inline] pack_part cls bucket =
  if cls < 0 then -1 else (cls lsl 16) lor (bucket land 0xffff)

let[@inline] unpack_cls v = if v < 0 then -1 else v asr 16

let[@inline] unpack_bucket v =
  if v < 0 then -1
  else
    let b = v land 0xffff in
    if b = 0xffff then -1 else b

let write_i32_arr buf (a : int array) =
  let n = Array.length a in
  Buffer.add_int32_le buf (Int32.of_int n);
  for i = 0 to n - 1 do
    Buffer.add_int32_le buf (Int32.of_int (Array.unsafe_get a i))
  done

let encode_entry buf k (l : step list) =
  Buffer.add_int64_le buf (Int64.of_int k);
  Buffer.add_int32_le buf (Int32.of_int (List.length l));
  List.iter
    (fun (s : step) ->
      Buffer.add_int32_le buf (Int32.of_int s.cls);
      Buffer.add_int32_le buf (Int32.of_int s.bucket);
      write_i32_arr buf s.sx;
      write_i32_arr buf s.sy;
      write_i32_arr buf s.srings;
      write_i32_arr buf s.spolygons)
    l

let read_i32_arr s pos =
  let n = Int32.to_int (String.get_int32_le s !pos) in
  pos := !pos + 4;
  let a = Array.make n 0 in
  for i = 0 to n - 1 do
    Array.unsafe_set a i (Int32.to_int (String.get_int32_le s !pos));
    pos := !pos + 4
  done;
  a

let decode_block s f =
  let len = String.length s in
  let pos = ref 0 in
  while !pos < len do
    let k = Int64.to_int (String.get_int64_le s !pos) in
    pos := !pos + 8;
    let ns = Int32.to_int (String.get_int32_le s !pos) in
    pos := !pos + 4;
    let steps = ref [] in
    for _ = 1 to ns do
      let cls = Int32.to_int (String.get_int32_le s !pos) in
      pos := !pos + 4;
      let bucket = Int32.to_int (String.get_int32_le s !pos) in
      pos := !pos + 4;
      let sx = read_i32_arr s pos in
      let sy = read_i32_arr s pos in
      let srings = read_i32_arr s pos in
      let spolygons = read_i32_arr s pos in
      steps := { cls; bucket; sx; sy; srings; spolygons } :: !steps
    done;
    f k (List.rev !steps)
  done

type step_writer = {
  spill_threshold : int;
  mutable total_steps : int;
  mutable mem : (int * step list) list;
  mutable disk :
    (string option ref * Out_channel.t * Buffer.t * int ref * int list ref)
    option;
}

let create_step_writer spill_threshold =
  { spill_threshold; total_steps = 0; mem = []; disk = None }

let flush_disk_block oc buf block_entries blocks =
  if Buffer.length buf > 0 then begin
    Buffer.output_buffer oc buf;
    Buffer.clear buf;
    block_entries := 0;
    blocks := Int64.to_int (Out_channel.pos oc) :: !blocks
  end

let add_steps w k l =
  let ns = List.length l in
  w.total_steps <- w.total_steps + ns;
  let write_to_disk oc buf block_entries blocks k l =
    encode_entry buf k l;
    incr block_entries;
    if !block_entries >= 1024 || Buffer.length buf >= 1 lsl 20 then
      flush_disk_block oc buf block_entries blocks
  in
  match w.disk with
  | Some (_, oc, buf, block_entries, blocks) ->
      write_to_disk oc buf block_entries blocks k l
  | None ->
      w.mem <- (k, l) :: w.mem;
      if w.total_steps > w.spill_threshold then begin
        let path = Filename.temp_file "osmq_bp_steps_" ".bin" in
        let path_ref = ref (Some path) in
        let oc = Out_channel.open_bin path in
        let buf = Buffer.create 65536 in
        let block_entries = ref 0 in
        let blocks = ref [ 0 ] in
        w.disk <- Some (path_ref, oc, buf, block_entries, blocks);
        let prev = List.rev w.mem in
        w.mem <- [];
        List.iter
          (fun (pk, pl) -> write_to_disk oc buf block_entries blocks pk pl)
          prev
      end

let abort_step_writer w =
  match w.disk with
  | None -> ()
  | Some (path_ref, oc, _, _, _) -> (
      w.disk <- None;
      (try Out_channel.close_noerr oc with _ -> ());
      match !path_ref with
      | Some p -> (
          path_ref := None;
          try Sys.remove p with _ -> ())
      | None -> ())

let finish_step_writer w =
  match w.disk with
  | None ->
      let entries = Array.of_list w.mem in
      w.mem <- [];
      Array.sort (fun (a, _) (b, _) -> Int.compare a b) entries;
      Mem entries
  | Some (path_ref, oc, buf, block_entries, blocks) ->
      flush_disk_block oc buf block_entries blocks;
      Out_channel.close oc;
      w.disk <- None;
      let cleanup () =
        match !path_ref with
        | Some p -> (
            path_ref := None;
            try Sys.remove p with _ -> ())
        | None -> ()
      in
      let store =
        Disk { path = path_ref; blocks = Array.of_list (List.rev !blocks) }
      in
      at_exit cleanup;
      Gc.finalise (fun _ -> cleanup ()) store;
      store

let key osm_type osm_id =
  (osm_id lsl 1) lor if String.equal osm_type "relation" then 1 else 0

type shape = {
  xs : int array;
  ys : int array;
  rings : int array;
  polygons : int array;
  x0 : int;
  y0 : int;
  x1 : int;
  y1 : int;
}

type roof =
  | Slope of float  (** Down to this azimuth, degrees. *)
  | Point
  | Dome

type part = {
  key : int;
  shape : shape;
  base : float;
  top : float option;
  roof : (roof * float) option; (* Its height. *)
  glass : bool;
  glass_roof : bool;
  metal_roof : H.metal option;
  no_walls : bool; (* Only its roof, if that is a slope. *)
  whole : bool; (* A building without parts, drawn as if it were one. *)
  mutable around : float option; (* The height of its building. *)
  mutable carried : bool; (* By its building, drawn too. *)
}

(* Even-odd over all the rings at a single point. *)
let inside s x y =
  x >= s.x0 && x <= s.x1 && y >= s.y0 && y <= s.y1
  &&
  let xs = s.xs and ys = s.ys and rings = s.rings in
  let nr = Array.length rings - 1 in
  let r = ref false in
  for k = 0 to nr - 1 do
    let lo = Array.unsafe_get rings k
    and hi = Array.unsafe_get rings (k + 1) - 1 in
    if lo <= hi then begin
      let xj = ref (Array.unsafe_get xs hi)
      and yj = ref (Array.unsafe_get ys hi) in
      for i = lo to hi do
        let xi = Array.unsafe_get xs i and yi = Array.unsafe_get ys i in
        let yjv = !yj in
        if yi > y != (yjv > y) then begin
          let xjv = !xj in
          let xlo = if xi <= xjv then xi else xjv
          and xhi = if xi <= xjv then xjv else xi in
          if x < xlo then r := not !r
          else if
            x <= xhi
            && float (x - xi)
               <. float (xjv - xi) *. float (y - yi) /. float (yjv - yi)
          then r := not !r
        end;
        xj := xi;
        yj := yi
      done
    end
  done;
  !r

(* Even-odd over all rings for a vertical column of [samples] ascending [y]
   values [ys.(0..samples-1)] at fixed [x], returning a bitmask (bit j = inside
   at (x, ys.(j))). Visits each edge once instead of [samples] times and skips
   edges wholly left of [x] or outside [ys.(0)..ys.(samples-1)]. *)
let inside_col s x (ys : int array) n_ys =
  let y_first = Array.unsafe_get ys 0
  and y_last = Array.unsafe_get ys (n_ys - 1) in
  if x < s.x0 || x > s.x1 || y_last < s.y0 || y_first > s.y1 then 0
  else
    let xs = s.xs and sy = s.ys and rings = s.rings in
    let nr = Array.length rings - 1 in
    let mask = ref 0 in
    for k = 0 to nr - 1 do
      let lo = Array.unsafe_get rings k
      and hi = Array.unsafe_get rings (k + 1) - 1 in
      if lo <= hi then begin
        let xj = ref (Array.unsafe_get xs hi)
        and yj = ref (Array.unsafe_get sy hi) in
        for i = lo to hi do
          let xi = Array.unsafe_get xs i and yi = Array.unsafe_get sy i in
          let yjv = !yj in
          if yi <> yjv then begin
            let ylo, yhi = if yi < yjv then (yi, yjv) else (yjv, yi) in
            if yhi > y_first && ylo <= y_last then begin
              let xjv = !xj in
              let xlo, xhi = if xi <= xjv then (xi, xjv) else (xjv, xi) in
              if x < xlo then begin
                for j = 0 to n_ys - 1 do
                  let y = Array.unsafe_get ys j in
                  if y >= ylo && y < yhi then mask := !mask lxor (1 lsl j)
                done
              end
              else if x <= xhi then begin
                let fx = float (x - xi)
                and fdx = float (xjv - xi)
                and fdy = float (yjv - yi) in
                for j = 0 to n_ys - 1 do
                  let y = Array.unsafe_get ys j in
                  if y >= ylo && y < yhi && fx <. fdx *. float (y - yi) /. fdy
                  then mask := !mask lxor (1 lsl j)
                done
              end
            end
          end;
          xj := xi;
          yj := yi
        done
      end
    done;
    !mask

let[@inline always] popcount16 m =
  let m = m - ((m lsr 1) land 0x5555) in
  let m = (m land 0x3333) + ((m lsr 2) land 0x3333) in
  let m = (m + (m lsr 4)) land 0x0f0f in
  (m + (m lsr 8)) land 0x1f

(* Of about 200 m. *)
let cell v = v asr 14

let iter_cells s f =
  let i0 = cell s.x0 and i1 = cell s.x1 in
  let j0 = cell s.y0 and j1 = cell s.y1 in
  if
    i0 <= i1 && j0 <= j1
    && i1 - i0 < 4096
    && j1 - j0 < 4096
    && (i1 - i0 + 1) * (j1 - j0 + 1) <= 4096
  then
    for i = i0 to i1 do
      for j = j0 to j1 do
        f ((i lsl 24) lxor (j land 0xffffff))
      done
    done

let metres s =
  let s = String.trim s in
  Option.map
    (fun h ->
      if String.contains s '\'' || String.ends_with ~suffix:"ft" s then
        0.3048 *. h
      else h)
    (H.number s)

(* [f find shape key] on the polygons with the tag [name], but [no], those that are [near]
   or have one of the [tags]. *)
let iter ~table name ?(tags = []) ~near f =
  Q.scan table
  |> Q.select
       [
         P.tag_keys;
         P.tag_values;
         P.osm_type;
         P.osm_id;
         P.lons;
         P.lats;
         P.rings;
         P.polygons;
         P.min_lon;
         P.min_lat;
         P.max_lon;
         P.max_lat;
       ]
  |> Q.iter_batches (fun b ->
      let kc = C.of_slice (Batch.column b P.tag_keys)
      and vc = C.of_slice (Batch.column b P.tag_values) in
      let k = C.find_code kc name in
      let tags =
        List.filter (fun c -> c >= 0) (List.map (C.find_code kc) tags)
      in
      if k >= 0 then
        let key_codes = String_tbl.create 16 in
        let code_of name =
          match String_tbl.find_opt key_codes name with
          | Some c -> c
          | None ->
              let c = C.find_code kc name in
              String_tbl.add key_codes name c;
              c
        in
        let int c = Slice.Int.of_slice (Batch.column b c) in
        let x0 = int P.min_lon
        and y0 = int P.min_lat
        and x1 = int P.max_lon
        and y1 = int P.max_lat
        and id = int P.osm_id in
        let types = Batch.column b P.osm_type
        and lons = Batch.column b P.lons
        and lats = Batch.column b P.lats
        and rings = Batch.column b P.rings
        and polygons = Batch.column b P.polygons in
        for row = 0 to Batch.length b - 1 do
          let k0 = C.row_start kc row and k1 = C.row_end kc row in
          let v0 = C.row_start vc row in
          let find k =
            let rec go j =
              if j >= k1 then None
              else if C.code kc j = k then
                Some (C.get_string vc (C.code vc (v0 + j - k0)))
              else go (j + 1)
            in
            if k < 0 then None else go k0
          in
          match find k with
          | None | Some "no" -> ()
          | Some _ ->
              let g c = Slice.Int.get c row in
              let box =
                {
                  xs = [||];
                  ys = [||];
                  rings = [||];
                  polygons = [||];
                  x0 = g x0;
                  y0 = g y0;
                  x1 = g x1;
                  y1 = g y1;
                }
              in
              if near box || List.exists (fun k -> Option.is_some (find k)) tags
              then
                let a c = Slice.get_int_array c row in
                f
                  (fun name -> find (code_of name))
                  {
                    box with
                    xs = a lons;
                    ys = a lats;
                    rings = a rings;
                    polygons = a polygons;
                  }
                  (key (Slice.get types row) (g id))
        done)

let yes = function Some ("glass" | "mirror") -> true | _ -> false

let of_glass find =
  match find "building:facade:material" with
  | Some _ as m -> yes m
  | None -> yes (find "building:material")

let glass_roof find =
  match find "roof:material" with Some _ as m -> yes m | None -> of_glass find

(* Hue (degrees), saturation, value of #rrggbb. *)
let hsv s =
  if String.length s <> 7 || not (Char.equal s.[0] '#') then None
  else
    Option.map
      (fun c ->
        let part k = float ((c lsr k) land 255) /. 255. in
        let r = part 16 and g = part 8 and b = part 0 in
        let v = Float.max r (Float.max g b) in
        let d = v -. Float.min r (Float.min g b) in
        let h =
          if d <=. 0. then 0.
          else if v =. r then 60. *. ((g -. b) /. d)
          else if v =. g then 60. *. (2. +. ((b -. r) /. d))
          else 60. *. (4. +. ((r -. g) /. d))
        in
        ((if h <. 0. then h +. 360. else h), (if v >. 0. then d /. v else 0.), v))
      (int_of_string_opt ("0x" ^ String.sub s 1 6))

(* Most often only the colour tells: that of gold, or of old copper, a pale green. Not a
   stronger green, of a paint, nor the colours of a known material. *)
let metal_roof find =
  let within (a, b) x = x >=. a && x <=. b in
  let coloured () =
    match Option.map String.lowercase_ascii (find "roof:colour") with
    | None -> None
    | Some ("gold" | "golden") -> Some H.Gold
    | Some c -> (
        match hsv c with
        | Some (h, s, v)
          when within (36., 60.) h
               && s >=. 0.4 && v >=. 0.6
               && not
                    (match find "roof:shape" with
                    | Some "skillion" -> true
                    | _ -> false) ->
            Some H.Gold
        | Some (h, s, v)
          when within (135., 185.) h && within (0.12, 0.6) s && v >=. 0.5 ->
            Some H.Copper
        | _ -> None)
  in
  match find "roof:material" with
  | Some "gold" -> Some H.Gold
  (* New copper is brown. *)
  | Some "copper" when Option.is_none (find "roof:colour") -> Some H.Copper
  | None | Some ("copper" | "metal" | "metal_sheet") -> coloured ()
  | Some _ -> None

(* Of the parts only: most of the buildings with this tag, from the French cadastre, are
   sheds and other light ones, that are drawn with walls. *)
let no_walls find = match find "wall" with Some "no" -> true | _ -> false

(* As the classes of the style: not drawn. *)
let underground find =
  (match find "location" with Some "underground" -> true | _ -> false)
  ||
  match find "layer" with
  | Some l -> String.starts_with ~prefix:"-" l
  | None -> false

let height find =
  match Option.bind (find "height") metres with
  | Some _ as h -> h
  | None ->
      Option.map
        (fun n -> (3. *. n) +. 1.)
        (Option.bind (find "building:levels") H.number)

(* The roofs that are not flat, of the shapes that are simple. *)
let roof ?(whole = false) find ~size =
  let filter f o = Option.bind o (fun v -> if f v then Some v else None) in
  let explicit =
    match Option.bind (find "roof:height") metres with
    | Some _ as h -> h
    | None ->
        Option.map
          (fun n -> 3. *. n)
          (Option.bind (find "roof:levels") H.number)
  in
  let given =
    match explicit with
    | Some _ -> explicit
    | None -> if whole then Some 3. else None
  in
  let high h = h >=. 1.5 in
  match find "roof:shape" with
  | Some ("pyramidal" | "cone") ->
      Option.map (fun h -> (Point, h)) (filter high given)
  | Some ("dome" | "onion") ->
      (* Half a ball when neither roof:height nor roof:levels is given. *)
      let h = Option.value explicit ~default:(size /. 2.) in
      if high h then Some (Dome, h) else None
  | Some "skillion" -> (
      match
        ( filter high given,
          Option.bind (find "roof:direction") float_of_string_opt )
      with
      | Some h, Some d -> Some (Slope d, h)
      | _ -> None)
  | _ -> None

let ring points =
  let rec go = function
    | (a : int * int) :: (b :: _ as l) when fst a = fst b && snd a = snd b ->
        go l
    | a :: l -> a :: go l
    | [] -> []
  in
  match go points with
  | first :: rest as l -> (
      match List.rev rest with
      | z :: back
        when fst z = fst first && snd z = snd first && not (List.is_empty rest)
        ->
          first :: List.rev back
      | _ -> l)
  | [] -> []

let polygon points =
  match ring points with
  | [] | [ _ ] | [ _; _ ] -> None
  | l ->
      let xs = Array.of_list (List.map fst l)
      and ys = Array.of_list (List.map snd l) in
      let m = Array.length xs in
      let area = ref 0 in
      for i = 0 to m - 1 do
        let j = (i + 1) mod m in
        area :=
          !area
          + ((xs.(i) - xs.(0)) * (ys.(j) - ys.(0)))
          - ((xs.(j) - xs.(0)) * (ys.(i) - ys.(0)))
      done;
      if !area > 0 then Some (xs, ys) else None

let round x = Float.to_int (Float.round x)

let across lat =
  Float.max 1e-4 (Float.cos (float lat *. 1e-7 *. Float.pi /. 180.))

let dome_size s =
  0.5 *. 1e-7 *. 111_200.
  *. ((float (s.x1 - s.x0) *. across s.y0) +. float (s.y1 - s.y0))

(* The direction up a slope that goes down to [azimuth]: across the edge of the outline
   that is the nearest to its eaves, for the direction given is rounded. *)
let up_slope s azimuth =
  let a = azimuth *. Float.pi /. 180. in
  let ux = -.Float.sin a and uy = -.Float.cos a in
  let kx = across s.y0 and n = Array.length s.xs in
  let best = ref (ux, uy)
  and closest = ref (Float.cos (25. *. Float.pi /. 180.)) in
  let longest = ref 0. in
  for i = 0 to n - 1 do
    let j = (i + 1) mod n in
    let dx = float (s.xs.(j) - s.xs.(i)) *. kx
    and dy = float (s.ys.(j) - s.ys.(i)) in
    let l = Float.hypot dx dy in
    if l >. 0. then begin
      let nx = -.dy /. l and ny = dx /. l in
      if (nx *. ux) +. (ny *. uy) >. !closest && l >. !longest then begin
        longest := l;
        best := (nx, ny)
      end
    end
  done;
  !best

(* What is left of a simple ring where [h], linear, is at least [from]: a ring for each
   of its pieces, for those of an arch must not be joined over the gap. *)
let clip ~along h from points =
  let p = Array.of_list points in
  let n = Array.length p in
  let above = Array.map (fun q -> h q >=. from) p in
  let starts =
    List.filter
      (fun i -> above.(i) && not above.((i + n - 1) mod n))
      (List.init n Fun.id)
  in
  match starts with
  | [] -> if n > 0 && above.(0) then [ points ] else []
  | _ ->
      let crossing i j =
        let k = (from -. h p.(i)) /. (h p.(j) -. h p.(i)) in
        ( fst p.(i) +. (k *. (fst p.(j) -. fst p.(i))),
          snd p.(i) +. (k *. (snd p.(j) -. snd p.(i))) )
      in
      (* Each of the runs above, from where it enters to where it leaves. *)
      let runs =
        Array.of_list
          (List.map
             (fun i ->
               let rec go k =
                 let a = (i + k) mod n and b = (i + k + 1) mod n in
                 if above.(b) then p.(a) :: go (k + 1)
                 else [ p.(a); crossing a b ]
               in
               let enters = crossing ((i + n - 1) mod n) i in
               let points = enters :: go 0 in
               (enters, List.nth points (List.length points - 1), points))
             starts)
      in
      (* Along the clip line, the inside is between crossings 0 and 1, 2 and 3... *)
      let ends =
        List.concat
          (List.init (Array.length runs) (fun r ->
               let a, b, _ = runs.(r) in
               [ (along a, r, true); (along b, r, false) ]))
        |> List.sort (fun (a, _, _) (b, _, _) -> Float.compare a b)
        |> Array.of_list
      in
      let next = Array.make (Array.length runs) (-1) in
      for k = 0 to (Array.length ends / 2) - 1 do
        match (ends.(2 * k), ends.((2 * k) + 1)) with
        | (_, a, false), (_, b, true) | (_, b, true), (_, a, false) ->
            next.(a) <- b
        | _ -> ()
      done;
      let seen = Array.make (Array.length runs) false in
      List.filter_map
        (fun r ->
          let rec go k =
            if k < 0 || seen.(k) then []
            else begin
              seen.(k) <- true;
              let _, _, points = runs.(k) in
              points @ go next.(k)
            end
          in
          match go r with [] -> None | l -> Some l)
        (List.init (Array.length runs) Fun.id)

let rounded l = List.map (fun (x, y) -> (round x, round y)) l

(* The slope of [s] between two parts of its height, from its low edge. *)
let between s (ux, uy) =
  let kx = across s.y0 in
  let h (x, y) = ((x -. float s.x0) *. kx *. ux) +. ((y -. float s.y0) *. uy) in
  let along (x, y) =
    -.((x -. float s.x0) *. kx *. uy) +. ((y -. float s.y0) *. ux)
  in
  let points =
    List.init (Array.length s.xs) (fun i -> (float s.xs.(i), float s.ys.(i)))
  in
  let lo = List.fold_left (fun m p -> Float.min m (h p)) infinity points
  and hi = List.fold_left (fun m p -> Float.max m (h p)) neg_infinity points in
  let at f = lo +. (f *. (hi -. lo)) in
  let above f = if f <=. 0. then [ points ] else clip ~along h (at f) points in
  let from_low l =
    (* The longest edge along the level, at the foot of the piece: that under an arch is
       higher. *)
    let p = Array.of_list l in
    let n = Array.length p in
    let foot = Array.fold_left (fun m q -> Float.min m (h q)) infinity p
    and head = Array.fold_left (fun m q -> Float.max m (h q)) neg_infinity p in
    let foot = foot +. Float.max 2. (0.03 *. (head -. foot)) in
    let best = ref (-1) and longest = ref 0. in
    for i = 0 to n - 1 do
      let x, y = p.(i) and x', y' = p.((i + 1) mod n) in
      let dx = (x' -. x) *. kx and dy = y' -. y in
      let l = Float.hypot dx dy in
      if
        l >. !longest
        && Float.min (h (x, y)) (h (x', y')) <=. foot
        && ((-.dy *. ux) +. (dx *. uy)) /. l >. 0.998
      then begin
        best := i;
        longest := l
      end
    done;
    if !best < 0 then None
    else Some (List.init n (fun k -> p.((!best + k) mod n)))
  in
  let band f f' =
    let cut from =
      let l = above from in
      if f' >=. 1. then l
      else
        List.concat_map
          (clip ~along:(fun p -> -.along p) (fun p -> -.h p) (-.at f'))
          l
    in
    List.concat_map
      (fun piece ->
        match from_low piece with
        | Some l -> [ l ]
        | None ->
            (* It starts with a corner: without its tip. *)
            let lowest =
              List.fold_left (fun m p -> Float.min m (h p)) infinity piece
            in
            clip ~along h (lowest +. (0.03 *. (at f' -. lowest))) piece
            |> List.filter_map from_low)
      (cut f)
  in
  let polygons = List.filter_map (fun l -> polygon (rounded l)) in
  ((fun f f' -> polygons (band f f')), fun f -> polygons (above f))

(* At most as many faces around a pointed or a round roof. *)
let most_faces = 40

(* The sides of a round one: enough for the light to turn evenly around its top. *)
let round_faces radius = if radius >. 3. then 48 else 24

(* Between two scales of its outline, a face by edge. A circle is drawn as such, for it is
   often mapped with few sides. *)
let faces s =
  let kx = across s.y0 in
  let n = Array.length s.xs in
  let cx = (s.x0 + s.x1) / 2 and cy = (s.y0 + s.y1) / 2 in
  let points =
    Array.init n (fun i -> (float (s.xs.(i) - cx), float (s.ys.(i) - cy)))
  in
  let radii = Array.map (fun (x, y) -> Float.hypot (x *. kx) y) points in
  let least = Array.fold_left Float.min infinity radii
  and most = Array.fold_left Float.max 0. radii in
  (* The point that closes the ring is one of them. *)
  let corners =
    if n > 12 && least >=. 0.93 *. most then begin
      let m = round_faces (most *. 0.0111) in
      Array.init m (fun i ->
          let a = 2. *. Float.pi *. float i /. float m in
          (most *. Float.cos a /. kx, most *. Float.sin a))
    end
    else begin
      let len i j =
        let x, y = points.(i) and x', y' = points.(j) in
        Float.hypot ((x' -. x) *. kx) (y' -. y)
      in
      let around = ref 0. in
      for i = 0 to n - 1 do
        around := !around +. len i ((i + 1) mod n)
      done;
      let least = !around /. float most_faces in
      if n <= most_faces then points
      else begin
        let l = ref [ 0 ] in
        for i = 1 to n - 1 do
          if len (List.hd !l) i >=. least && len i 0 >=. least then l := i :: !l
        done;
        Array.of_list (List.rev_map (fun i -> points.(i)) !l)
      end
    end
  in
  let m = Array.length corners in
  let at k i =
    let x, y = corners.(i mod m) in
    (cx + round (k *. x), cy + round (k *. y))
  in
  fun k k' ->
    List.init m (fun i ->
        polygon [ at k i; at k (i + 1); at k' (i + 1); at k' i ])
    |> List.filter_map Fun.id

(* The part itself, up to its eaves ([None]: nothing of it), and the pieces of its roof. *)
let shape_up p ~top =
  let b, t = H.part_levels ~base:p.base ~top in
  let flat = (Some (b, t), []) in
  match p.roof with
  | Some (kind, height) when Array.length p.shape.rings = 2 ->
      let eaves = Float.max p.base (top -. height) in
      let e =
        if eaves <. 1.5 then b else max b (min (t - 1) (H.nearest eaves))
      in
      let whole = H.heights.(t) -. H.heights.(e) in
      let f h = (h -. H.heights.(e)) /. whole in
      let made ~piece ~level (sx, sy) =
        let name, bucket = H.slope ~piece ~level in
        let name =
          if p.glass_roof then H.glass name
          else
            match p.metal_roof with Some m -> H.of_metal m name | None -> name
        in
        {
          cls = Style.index name;
          bucket;
          sx;
          sy;
          srings = [| 0; Array.length sx |];
          spolygons = [| 0; 1 |];
        }
      in
      let levels = List.init (t - e) (fun k -> e + 1 + k) in
      let around ~n scale =
        let faces = faces p.shape in
        List.concat_map
          (fun level ->
            let lo = H.heights.(level - 1) and hi = H.heights.(level) in
            List.concat
              (List.init n (fun i ->
                   let at i =
                     scale (f (lo +. (float i /. float n *. (hi -. lo))))
                   in
                   faces (at i) (at (i + 1))
                   |> List.map (made ~piece:(H.piece ~n i) ~level))))
          levels
      in
      let steps =
        match kind with
        | Point -> around ~n:1 (fun f -> 1. -. f)
        | Dome ->
            let n = if t - e >= 6 then 1 else if t - e >= 3 then 2 else 4 in
            around ~n (fun f -> Float.sqrt (Float.max 0. (1. -. (f *. f))))
        | Slope azimuth when p.no_walls ->
            let band, _ = between p.shape (up_slope p.shape azimuth) in
            List.concat_map
              (fun level ->
                let cls, bucket = H.open_slope ~level in
                List.map
                  (fun ring ->
                    {
                      (made ~piece:0 ~level ring) with
                      cls = Style.index cls;
                      bucket;
                    })
                  (band (f H.heights.(level - 1)) (f H.heights.(level))))
              levels
        | Slope azimuth ->
            let band, above = between p.shape (up_slope p.shape azimuth) in
            List.concat_map
              (fun level ->
                let lo = f H.heights.(level - 1) and hi = f H.heights.(level) in
                List.map (made ~piece:0 ~level) (band lo hi)
                @
                if level = t then []
                else List.map (made ~piece:H.filling ~level) (above hi))
              levels
      in
      if List.is_empty steps then flat
      else
        let bare =
          p.no_walls
          && match kind with Slope _ -> true | Point | Dome -> false
        in
        ((if e > b && not bare then Some (b, e) else None), steps)
  | _ -> flat

(* Points across a building, a side; the part of those in it that its parts must cover. *)
let samples = 16
let covered_from = 0.75

(* As the key of the tiers (Tiers.box_key). *)
let centre s =
  let deg v = float v *. 1e-7 in
  let mid a b = (a +. b) /. 2. in
  let module M = Map_format.Mercator in
  Spatial.Hilbert.of_mercator
    (mid (M.x_of_lon (deg s.x0)) (M.x_of_lon (deg s.x1)))
    (mid (M.y_of_lat (deg s.y0)) (M.y_of_lat (deg s.y1)))

let find_with ?(band_limit = 250_000) ?(step_spill = 65_536) (t : Build.tables)
    : t =
  let out = Int_tbl.create 1024
  and places = Int_tbl.create 64
  and sw = create_step_writer step_spill in
  Fun.protect
    ~finally:(fun () -> abort_step_writer sw)
    (fun () ->
      let detail_table =
        match Build.cached_polygon_flags t.polygons with
        | Some flags ->
            fst
              (Table.with_int8_column t.polygons ~name:"bp_detail" flags
                 ~decode:Fun.id
                 ~keep:(fun f -> f land Build.poly_flag_building_detail <> 0)
                 ())
        | None -> t.polygons
      in
      (* Lightweight metadata scan of [detail_table] (no geometry decoded) to
         decide whether to partition into longitude bands. *)
      let n_bins = 36_000 in
      let bin_width = 100_000 in
      let hist = Array.make n_bins 0 in
      let n_bp = ref 0 and max_part_w = ref 0 in
      Q.scan detail_table
      |> Q.select [ P.tag_keys; P.tag_values; P.min_lon; P.max_lon ]
      |> Q.iter_batches (fun b ->
          let kc = C.of_slice (Batch.column b P.tag_keys)
          and vc = C.of_slice (Batch.column b P.tag_values) in
          let k_bp = C.find_code kc "building:part" in
          if k_bp >= 0 then
            let k_b = C.find_code kc "building"
            and k_loc = C.find_code kc "location"
            and k_lay = C.find_code kc "layer" in
            let x0v = Slice.Int.of_slice (Batch.column b P.min_lon)
            and x1v = Slice.Int.of_slice (Batch.column b P.max_lon) in
            for row = 0 to Batch.length b - 1 do
              let k0 = C.row_start kc row and k1 = C.row_end kc row in
              let v0 = C.row_start vc row in
              let find k =
                let rec go j =
                  if j >= k1 then None
                  else if C.code kc j = k then
                    Some (C.get_string vc (C.code vc (v0 + j - k0)))
                  else go (j + 1)
                in
                if k < 0 then None else go k0
              in
              match find k_bp with
              | None | Some "no" -> ()
              | Some _ ->
                  let ug =
                    (match find k_loc with
                      | Some "underground" -> true
                      | _ -> false)
                    ||
                    match find k_lay with
                    | Some l -> String.starts_with ~prefix:"-" l
                    | None -> false
                  in
                  if not ug then
                    let skip_b =
                      match find k_b with
                      | Some v when not (String.equal v "no") -> true
                      | _ -> false
                    in
                    if not skip_b then begin
                      let x0 = Slice.Int.get x0v row
                      and x1 = Slice.Int.get x1v row in
                      incr n_bp;
                      let w = x1 - x0 in
                      if w > !max_part_w && w < 4096 lsl 14 then max_part_w := w;
                      let bin =
                        max 0
                          (min (n_bins - 1) ((x0 + 1_800_000_000) / bin_width))
                      in
                      Array.unsafe_set hist bin (Array.unsafe_get hist bin + 1)
                    end
            done);
      let bands, max_bldg_w =
        if !n_bp <= band_limit || band_limit <= 0 then
          ([| (min_int, max_int) |], 0)
        else begin
          (* Compute exact max building width for halo-exact band partitioning. *)
          let mbw = ref 0 in
          let b_tbl =
            match Build.cached_polygon_classes t.polygons with
            | Some cls_ba ->
                fst
                  (Table.with_int8_column t.polygons ~name:"bp_bldg" cls_ba
                     ~decode:Build.poly_decode_style ~keep:Style.is_building ())
            | None -> t.polygons
          in
          Q.scan b_tbl
          |> Q.select [ P.min_lon; P.max_lon ]
          |> Q.iter_batches (fun b ->
              let x0v = Slice.Int.of_slice (Batch.column b P.min_lon)
              and x1v = Slice.Int.of_slice (Batch.column b P.max_lon) in
              for r = 0 to Batch.length b - 1 do
                let w = Slice.Int.get x1v r - Slice.Int.get x0v r in
                if w > !mbw && w < 4096 lsl 14 then mbw := w
              done);
          let acc = ref [] and cur_lo = ref min_int and cur_n = ref 0 in
          for bin = 0 to n_bins - 1 do
            let c = hist.(bin) in
            if c > 0 then
              begin if !cur_n > 0 && !cur_n + c > band_limit then begin
                let b_hi = (bin * bin_width) - 1_800_000_000 in
                acc := (!cur_lo, b_hi) :: !acc;
                cur_lo := b_hi;
                cur_n := c
              end
              else cur_n := !cur_n + c
              end
          done;
          acc := (!cur_lo, max_int) :: !acc;
          (Array.of_list (List.rev !acc), !mbw)
        end
      in
      let emit_part (p : part) =
        let top =
          match (p.top, p.around) with
          | Some h, _ | None, Some h -> h
          | None, None -> p.base +. 7.
        in
        (* A dome whose height is not said is on the roof, not in the building. *)
        let top =
          match (p.top, p.roof) with
          | None, Some (_, height) when p.carried ->
              (* As the building is drawn; a major one of unknown height is the
                 highest of those. *)
              let floor =
                match p.around with
                | Some h -> Float.max h (H.metres (H.level h))
                | None -> 12.
              in
              Float.max (floor +. height)
                H.heights.(min (Array.length H.heights - 1) (H.nearest floor + 1))
          | None, Some (_, height) when p.whole -> p.base +. 7. +. height
          | _ -> top
        in
        let levels, over = shape_up p ~top in
        let name, bucket =
          match levels with
          | Some l -> H.part_of_levels ~glass:p.glass l
          | None -> (H.hidden_part, 0)
        in
        let cls = Style.index name in
        let over =
          if p.whole && Option.is_some levels then
            {
              cls;
              bucket;
              sx = p.shape.xs;
              sy = p.shape.ys;
              srings = p.shape.rings;
              spolygons = p.shape.polygons;
            }
            :: over
          else over
        in
        if not (List.is_empty over) then begin
          Int_tbl.replace places p.key (centre p.shape);
          add_steps sw p.key over
        end;
        Int_tbl.replace out p.key (if p.whole then -1 else pack_part cls bucket)
      in
      let meets a b =
        a.x0 <= b.x1 && b.x0 <= a.x1 && a.y0 <= b.y1 && b.y0 <= a.y1
      in
      let meets_box (b : shape) x0 y0 x1 y1 =
        x0 <= b.x1 && b.x0 <= x1 && y0 <= b.y1 && b.y0 <= y1
      in
      Array.iter
        (fun (b_lo, b_hi) ->
          let in_band x = x >= b_lo && (b_hi = max_int || x < b_hi) in
          let load_lo = if b_lo = min_int then min_int else b_lo - max_bldg_w in
          let load_hi =
            if b_hi = max_int then max_int else b_hi + !max_part_w + max_bldg_w
          in
          let in_load x0 x1 = x1 >= load_lo && x0 <= load_hi in
          let cells = Int_tbl.create 1024 in
          let owned_parts = ref [] in
          iter ~table:detail_table "building:part"
            ~near:(fun box -> in_load box.x0 box.x1)
            (fun find shape key ->
              if not (underground find) then
                match find "building" with
                | Some v when not (String.equal v "no") -> ()
                | None | Some _ ->
                    let base =
                      match Option.bind (find "min_height") metres with
                      | Some h -> h
                      | None -> (
                          match
                            Option.bind (find "building:min_level") H.number
                          with
                          | Some n -> 3. *. n
                          | None -> 0.)
                    in
                    let p =
                      {
                        key;
                        shape;
                        base;
                        top = height find;
                        glass = of_glass find;
                        glass_roof = glass_roof find;
                        metal_roof = metal_roof find;
                        no_walls = no_walls find;
                        whole = false;
                        roof = roof find ~size:(dome_size shape);
                        around = None;
                        carried = false;
                      }
                    in
                    if in_band shape.x0 then owned_parts := p :: !owned_parts;
                    iter_cells shape (fun c ->
                        Int_tbl.replace cells c
                          (p
                          :: Option.value (Int_tbl.find_opt cells c) ~default:[]
                          )));
          let has_candidate x0 y0 x1 y1 =
            let i0 = cell x0 and i1 = cell x1 in
            let j0 = cell y0 and j1 = cell y1 in
            if
              not
                (i0 <= i1 && j0 <= j1
                && i1 - i0 < 4096
                && j1 - j0 < 4096
                && (i1 - i0 + 1) * (j1 - j0 + 1) <= 4096)
            then false
            else
              let hit = ref false in
              let i = ref i0 in
              while (not !hit) && !i <= i1 do
                let j = ref j0 in
                while (not !hit) && !j <= j1 do
                  (match
                     Int_tbl.find_opt cells ((!i lsl 24) lxor (!j land 0xffffff))
                   with
                  | None -> ()
                  | Some l ->
                      if List.exists (fun p -> meets_box p.shape x0 y0 x1 y1) l
                      then hit := true);
                  incr j
                done;
                incr i
              done;
              !hit
          in
          let candidates s =
            if Int_tbl.length cells = 0 then []
            else begin
              let seen = Int_tbl.create 16 and l = ref [] in
              iter_cells s (fun c ->
                  match Int_tbl.find_opt cells c with
                  | None -> ()
                  | Some ps ->
                      List.iter
                        (fun p ->
                          if meets p.shape s && not (Int_tbl.mem seen p.key)
                          then begin
                            Int_tbl.add seen p.key ();
                            l := p :: !l
                          end)
                        ps);
              !l
            end
          in
          let pass2_table, pass2_mask =
            if Int_tbl.length cells = 0 && Array.length bands = 1 then
              (detail_table, None)
            else
              match
                ( Build.cached_polygon_classes t.polygons,
                  Build.cached_polygon_flags t.polygons )
              with
              | Some cls_ba, Some flg_ba ->
                  let n = Table.length t.polygons in
                  let mask = Engine_buffer.create Engine_buffer.uint8 n in
                  let row_idx = ref 0 in
                  Q.scan t.polygons
                  |> Q.select [ P.min_lon; P.min_lat; P.max_lon; P.max_lat ]
                  |> Q.iter_batches (fun b ->
                      let int c = Slice.Int.of_slice (Batch.column b c) in
                      let x0v = int P.min_lon
                      and y0v = int P.min_lat
                      and x1v = int P.max_lon
                      and y1v = int P.max_lat in
                      for r = 0 to Batch.length b - 1 do
                        let idx = !row_idx in
                        incr row_idx;
                        let x0 = Slice.Int.get x0v r in
                        let keep =
                          if
                            in_band x0
                            && flg_ba.{idx} land Build.poly_flag_building_detail
                               <> 0
                          then 1
                          else if
                            Int_tbl.length cells > 0
                            && Style.is_building
                                 (Build.poly_decode_style cls_ba.{idx})
                            && has_candidate x0 (Slice.Int.get y0v r)
                                 (Slice.Int.get x1v r) (Slice.Int.get y1v r)
                          then 1
                          else 0
                        in
                        mask.{idx} <- keep
                      done);
                  ( fst
                      (Table.with_int8_column t.polygons ~name:"bp_hit" mask
                         ~decode:Fun.id
                         ~keep:(fun v -> v <> 0)
                         ()),
                    Some mask )
              | _ -> (t.polygons, None)
          in
          Fun.protect
            ~finally:(fun () ->
              Option.iter
                (fun m -> ignore (Engine_buffer.try_destroy m))
                pass2_mask;
              Int_tbl.reset cells)
            (fun () ->
              iter ~table:pass2_table "building"
                ~tags:
                  [
                    "roof:shape";
                    "building:material";
                    "building:facade:material";
                  ]
                ~near:(fun box -> has_candidate box.x0 box.y0 box.x1 box.y1)
                (fun find s key ->
                  if
                    (in_band s.x0 || has_candidate s.x0 s.y0 s.x1 s.y1)
                    && not (underground find)
                  then begin
                    let near = candidates s in
                    let own = height find in
                    let n = ref 0 and covered = ref 0 and on = ref [] in
                    if not (List.is_empty near) then begin
                      let ys = Array.make samples 0 in
                      for j = 0 to samples - 1 do
                        Array.unsafe_set ys j
                          (s.y0
                          + ((s.y1 - s.y0) * ((2 * j) + 1) / (2 * samples)))
                      done;
                      for i = 0 to samples - 1 do
                        let x =
                          s.x0 + ((s.x1 - s.x0) * ((2 * i) + 1) / (2 * samples))
                        in
                        let s_mask = inside_col s x ys samples in
                        if s_mask <> 0 then begin
                          n := !n + popcount16 s_mask;
                          let cov_mask = ref 0 in
                          List.iter
                            (fun p ->
                              let ps = p.shape in
                              if x >= ps.x0 && x <= ps.x1 then begin
                                let pm =
                                  inside_col ps x ys samples land s_mask
                                in
                                if pm <> 0 then begin
                                  cov_mask := !cov_mask lor pm;
                                  if Option.is_none p.around then
                                    p.around <- own;
                                  if not (List.memq p !on) then on := p :: !on
                                end
                              end)
                            near;
                          if !cov_mask <> 0 then
                            covered := !covered + popcount16 !cov_mask
                        end
                      done;
                      (* The small ones, between the samples. *)
                      List.iter
                        (fun p ->
                          let b = p.shape in
                          if
                            (not (List.memq p !on))
                            && inside s ((b.x0 + b.x1) / 2) ((b.y0 + b.y1) / 2)
                          then begin
                            on := p :: !on;
                            if Option.is_none p.around then p.around <- own
                          end)
                        near
                    end;
                    let whole =
                      (* Said by the mapper: all of it is in its parts. *)
                      match find "building:part" with
                      | Some "no" -> !covered > 0
                      | _ -> false
                    in
                    if
                      whole
                      || (!n > 0 && float !covered >=. covered_from *. float !n)
                    then (if in_band s.x0 then Int_tbl.replace out key (-1))
                    else begin
                      List.iter (fun p -> p.carried <- true) !on;
                      if in_band s.x0 then begin
                        let roof = roof ~whole:true find ~size:(dome_size s)
                        and glass = of_glass find in
                        if
                          glass
                          || (Option.is_some roof && Array.length s.rings = 2)
                        then
                          (* The levels said are those under the roof. *)
                          let top =
                            match (own, roof) with
                            | Some h, Some (_, r)
                              when Option.is_none (find "height") ->
                                Some (h +. r)
                            | _ -> own
                          in
                          emit_part
                            {
                              key;
                              shape = s;
                              base = 0.;
                              top;
                              roof;
                              glass;
                              glass_roof = glass_roof find;
                              metal_roof = metal_roof find;
                              no_walls = false;
                              whole = true;
                              around = None;
                              carried = false;
                            }
                      end
                    end
                  end));
          List.iter emit_part !owned_parts)
        bands;
      let steps = finish_step_writer sw in
      {
        parts = Flat_int_map.of_tbl out;
        places = Flat_int_map.of_tbl places;
        steps;
      })

let find t = find_with t

module Seed = struct
  let def = Table.define "bp_steps_seed"
  let chunk = Table.int def "chunk"
end

let steps (_t : Build.tables) by_parts =
  let module M = Markings in
  let bounds a =
    Array.fold_left
      (fun ((lo : int), (hi : int)) x ->
        ((if x < lo then x else lo), if x > hi then x else hi))
      (max_int, min_int) a
  in
  let emit_entry out k l =
    let osm_type = if k land 1 = 1 then "relation" else "way"
    and osm_id = k lsr 1 in
    List.iter
      (fun ({ cls; bucket; sx; sy; srings; spolygons } : step) ->
        let x0, x1 = bounds sx and y0, y1 = bounds sy in
        let o = Rows.record out in
        Record.set_int o M.cls cls;
        Record.set_int o M.bucket bucket;
        Record.set_string o M.osm_type osm_type;
        Record.set_int o M.osm_id osm_id;
        Record.set_int_array o M.lons sx;
        Record.set_int_array o M.lats sy;
        Record.set_int_array o M.parts srings;
        Record.set_int_array o M.polygons spolygons;
        Record.set_int o M.min_lon x0;
        Record.set_int o M.min_lat y0;
        Record.set_int o M.max_lon x1;
        Record.set_int o M.max_lat y1;
        Record.set_int o M.hilbert
          (Spatial.Hilbert.of_lon_lat ((x0 + x1) / 2) ((y0 + y1) / 2));
        Rows.commit out)
      l
  in
  match by_parts.steps with
  | Mem entries ->
      let n = Array.length entries in
      if n = 0 then M.empty ()
      else
        let chunk_size = 2048 in
        let n_chunks = (n + chunk_size - 1) / chunk_size in
        let seed =
          Table.build Seed.def
            [ Table.values Seed.chunk (List.init n_chunks Fun.id) ]
        in
        Q.scan seed
        |> Q.flat_map_batch "building_steps" M.def [ Seed.chunk ] (fun b out ->
            let chunk_c = Slice.Int.of_slice (Batch.column b Seed.chunk) in
            fun row ->
              let c = Slice.Int.get chunk_c row in
              let lo = c * chunk_size in
              let hi = min n (lo + chunk_size) in
              for idx = lo to hi - 1 do
                let k, l = entries.(idx) in
                emit_entry out k l
              done)
  | Disk { path; blocks } as store ->
      let n_blocks = Array.length blocks - 1 in
      if n_blocks <= 0 then M.empty ()
      else
        let seed =
          Table.build Seed.def
            [ Table.values Seed.chunk (List.init n_blocks Fun.id) ]
        in
        Q.scan seed
        |> Q.flat_map_batch "building_steps" M.def [ Seed.chunk ] (fun b out ->
            let chunk_c = Slice.Int.of_slice (Batch.column b Seed.chunk) in
            fun row ->
              let c = Slice.Int.get chunk_c row in
              let off = blocks.(c) and len = blocks.(c + 1) - blocks.(c) in
              if len > 0 then
                match !path with
                | None -> failwith "building_parts: spilled steps already freed"
                | Some p ->
                    let data =
                      In_channel.with_open_bin p (fun ic ->
                          In_channel.seek ic (Int64.of_int off);
                          match In_channel.really_input_string ic len with
                          | Some s -> s
                          | None ->
                              failwith
                                "building_parts: unexpected EOF in spilled \
                                 steps")
                    in
                    (* The file goes with [store]: kept until the last block is read, for
                       this runs long after [by_parts] was last seen. *)
                    ignore (Sys.opaque_identity store);
                    decode_block data (fun k l -> emit_entry out k l))

(* All the pieces of a roof at one place, that of the roof: they stay in order, in the same
   chunk (but for a cut between them), where the light of each needs its neighbours. *)
let[@inline always] key_bool is_rel osm_id =
  (osm_id lsl 1) lor if is_rel then 1 else 0

let place by_parts =
  let col c = E.col ~ty:Type.int c in
  if Flat_int_map.is_empty by_parts.places then col "hilbert"
  else
    let places = by_parts.places in
    E.func "roof_place" Type.int
      [
        (Type.int, col "hilbert");
        (Type.bool, E.(col ~ty:Type.string "osm_type" = string "relation"));
        (Type.int, col "osm_id");
      ]
      (fun own is_rel id ->
        Flat_int_map.find_or places (key_bool is_rel id) ~default:own)

let with_parts =
  Array.init Style.count (fun c ->
      match Style.name c with
      | ("building" | "building_major" | "building_light") as n ->
          Style.index (H.with_parts n)
      | _ -> c)

let is_part =
  Array.init Style.count (fun c ->
      List.exists (String.equal (Style.name c)) H.part_classes)

let concerned c = c >= 0 && (is_part.(c) || with_parts.(c) <> c)

let cls t c =
  if Flat_int_map.is_empty t.parts then c
  else
    let parts = t.parts in
    E.func "building_parts_cls" Type.int
      [
        (Type.int, c);
        (Type.bool, E.(P.osm_type = string "relation"));
        (Type.int, P.osm_id);
      ]
      (fun c is_rel id ->
        if not (concerned c) then c
        else
          let v =
            Flat_int_map.find_or parts (key_bool is_rel id) ~default:min_int
          in
          if v = min_int then c
          else
            let p = unpack_cls v in
            if p < 0 then with_parts.(c) else if is_part.(c) then p else c)

let bucket t ~cls b =
  if Flat_int_map.is_empty t.parts then b
  else
    let parts = t.parts in
    E.func "building_parts_bucket" Type.int
      [
        (Type.int, cls);
        (Type.int, b);
        (Type.bool, E.(P.osm_type = string "relation"));
        (Type.int, P.osm_id);
      ]
      (fun c b is_rel id ->
        if c < 0 || not is_part.(c) then b
        else
          let v =
            Flat_int_map.find_or parts (key_bool is_rel id) ~default:min_int
          in
          if v = min_int then b
          else
            let bucket = unpack_bucket v in
            if bucket >= 0 then bucket else b)

module Remap_out = struct
  let def = Table.define "bp_remap_out"
  let cls = Table.int def "bp_cls"
  let bucket = Table.int def "bp_bucket"
end

let remap_poly t ~cls ~bucket q =
  if Flat_int_map.is_empty t.parts then (q, cls, bucket)
  else
    let parts = t.parts in
    let q' =
      q
      |> Q.flat_map_batch ~at_most_one:true "building_parts_remap" Remap_out.def
           [ cls; bucket; P.osm_type; P.osm_id ] (fun b out ->
             let cls_v = Slice.Int.of_slice (Batch.column b cls) in
             let bucket_v = Slice.Int.of_slice (Batch.column b bucket) in
             let type_c =
               Slice.String_codes.of_slice (Batch.column b P.osm_type)
             in
             let rel_code = Slice.String_codes.find_code type_c "relation" in
             let id_v = Slice.Int.of_slice (Batch.column b P.osm_id) in
             fun row ->
               let c = Slice.Int.get cls_v row
               and bk = Slice.Int.get bucket_v row in
               let c', bk' =
                 if not (concerned c) then (c, bk)
                 else
                   let is_rel =
                     rel_code >= 0
                     && Slice.String_codes.code type_c row = rel_code
                   in
                   let k =
                     (Slice.Int.get id_v row lsl 1) lor if is_rel then 1 else 0
                   in
                   let v = Flat_int_map.find_or parts k ~default:min_int in
                   if v = min_int then (c, bk)
                   else
                     let p = unpack_cls v in
                     let c' =
                       if p < 0 then Array.unsafe_get with_parts c
                       else if Array.unsafe_get is_part c then p
                       else c
                     in
                     let bk' =
                       if Array.unsafe_get is_part c then
                         let bb = unpack_bucket v in
                         if bb >= 0 then bb else bk
                       else bk
                     in
                     (c', bk')
               in
               let o = Rows.record out in
               Record.set_int o Remap_out.cls c';
               Record.set_int o Remap_out.bucket bk';
               Rows.commit out)
    in
    (q', Remap_out.cls, Remap_out.bucket)
