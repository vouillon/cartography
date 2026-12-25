open Engine
module F = Osm_geometry.Feature_tables
module P = F.Polygons
module C = Slice.String_list_codes
module H = Map_format.Building_height
module Int_tbl = Hashtbl.Make (Int)
module String_tbl = Hashtbl.Make (String)

type step = {
  cls : int;
  bucket : int;
  sx : int array;
  sy : int array;
  srings : int array;
  spolygons : int array;
}

(* By feature: its class and its bucket (-1: that of its tags); the steps of its roof,
   over it. *)
type t = { parts : (int * int) Int_tbl.t; steps : (int * step list) Int_tbl.t }

let none = { parts = Int_tbl.create 1; steps = Int_tbl.create 1 }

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
  whole : bool; (* A building without parts, drawn as if it were one. *)
  mutable around : float option; (* The height of its building. *)
  mutable carried : bool; (* By its building, drawn too. *)
}

(* Even-odd over all the rings. *)
let inside s x y =
  x >= s.x0 && x <= s.x1 && y >= s.y0 && y <= s.y1
  &&
  let r = ref false in
  for k = 0 to Array.length s.rings - 2 do
    let lo = s.rings.(k) and hi = s.rings.(k + 1) - 1 in
    let j = ref hi in
    for i = lo to hi do
      let yi = s.ys.(i) and yj = s.ys.(!j) in
      if
        Bool.not (Bool.equal (yi > y) (yj > y))
        && float (x - s.xs.(i))
           <. float (s.xs.(!j) - s.xs.(i)) *. float (y - yi) /. float (yj - yi)
      then r := not !r;
      j := i
    done
  done;
  !r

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
      else ((if e > b then Some (b, e) else None), steps)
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

let find (t : Build.tables) : t =
  let out = Int_tbl.create 1024
  and steps = Int_tbl.create 64
  and cells = Int_tbl.create 1024 in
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
  let parts = ref [] in
  iter ~table:detail_table "building:part"
    ~near:(fun _ -> true)
    (fun find shape key ->
      if not (underground find) then
        match find "building" with
        | Some v when not (String.equal v "no") -> ()
        | None | Some _ ->
            let base =
              match Option.bind (find "min_height") metres with
              | Some h -> h
              | None -> (
                  match Option.bind (find "building:min_level") H.number with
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
                whole = false;
                roof = roof find ~size:(dome_size shape);
                around = None;
                carried = false;
              }
            in
            parts := p :: !parts;
            iter_cells shape (fun c ->
                Int_tbl.replace cells c
                  (p :: Option.value (Int_tbl.find_opt cells c) ~default:[])));
  let meets a b =
    a.x0 <= b.x1 && b.x0 <= a.x1 && a.y0 <= b.y1 && b.y0 <= a.y1
  in
  let meets_box (b : shape) x0 y0 x1 y1 =
    x0 <= b.x1 && b.x0 <= x1 && y0 <= b.y1 && b.y0 <= y1
  in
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
              if List.exists (fun p -> meets_box p.shape x0 y0 x1 y1) l then
                hit := true);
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
                  if meets p.shape s && not (Int_tbl.mem seen p.key) then begin
                    Int_tbl.add seen p.key ();
                    l := p :: !l
                  end)
                ps);
      !l
    end
  in
  let pass2_table, pass2_mask =
    if Int_tbl.length cells = 0 then (detail_table, None)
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
              let x0 = int P.min_lon
              and y0 = int P.min_lat
              and x1 = int P.max_lon
              and y1 = int P.max_lat in
              for r = 0 to Batch.length b - 1 do
                let idx = !row_idx in
                incr row_idx;
                let keep =
                  if flg_ba.{idx} land Build.poly_flag_building_detail <> 0 then
                    1
                  else if
                    Style.is_building (Build.poly_decode_style cls_ba.{idx})
                    && has_candidate (Slice.Int.get x0 r) (Slice.Int.get y0 r)
                         (Slice.Int.get x1 r) (Slice.Int.get y1 r)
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
  let buildings = ref [] in
  iter ~table:pass2_table "building"
    ~tags:[ "roof:shape"; "building:material"; "building:facade:material" ]
    ~near:(fun box -> has_candidate box.x0 box.y0 box.x1 box.y1)
    (fun find s key ->
      if not (underground find) then begin
        let near = candidates s in
        let own = height find in
        let n = ref 0 and covered = ref 0 and on = ref [] in
        if not (List.is_empty near) then begin
          for i = 0 to samples - 1 do
            for j = 0 to samples - 1 do
              let at a b k = a + ((b - a) * ((2 * k) + 1) / (2 * samples)) in
              let x = at s.x0 s.x1 i and y = at s.y0 s.y1 j in
              if inside s x y then begin
                incr n;
                match List.filter (fun p -> inside p.shape x y) near with
                | [] -> ()
                | over ->
                    incr covered;
                    List.iter
                      (fun p ->
                        if Option.is_none p.around then p.around <- own;
                        if not (List.memq p !on) then on := p :: !on)
                      over
              end
            done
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
        if whole || (!n > 0 && float !covered >=. covered_from *. float !n) then
          buildings := key :: !buildings
        else begin
          List.iter (fun p -> p.carried <- true) !on;
          let roof = roof ~whole:true find ~size:(dome_size s)
          and glass = of_glass find in
          if glass || (Option.is_some roof && Array.length s.rings = 2) then
            (* The levels said are those under the roof. *)
            let top =
              match (own, roof) with
              | Some h, Some (_, r) when Option.is_none (find "height") ->
                  Some (h +. r)
              | _ -> own
            in
            parts :=
              {
                key;
                shape = s;
                base = 0.;
                top;
                roof;
                glass;
                glass_roof = glass_roof find;
                metal_roof = metal_roof find;
                whole = true;
                around = None;
                carried = false;
              }
              :: !parts
        end
      end);
  Option.iter (fun m -> ignore (Engine_buffer.try_destroy m)) pass2_mask;
  Int_tbl.reset cells;
  (* -1: by its parts, whatever its class. *)
  List.iter (fun k -> Int_tbl.replace out k (-1, -1)) !buildings;
  List.iter
    (fun p ->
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
      if not (List.is_empty over) then
        Int_tbl.replace steps p.key (centre p.shape, over);
      Int_tbl.replace out p.key (if p.whole then (-1, -1) else (cls, bucket)))
    !parts;
  { parts = out; steps }

module Seed = struct
  let def = Table.define "bp_steps_seed"
  let chunk = Table.int def "chunk"
end

let steps (_t : Build.tables) by_parts =
  let module M = Markings in
  let entries =
    Int_tbl.fold (fun k (_, l) acc -> (k, l) :: acc) by_parts.steps []
    |> Array.of_list
  in
  Array.sort (fun (a, _) (b, _) -> Int.compare a b) entries;
  let n = Array.length entries in
  if n = 0 then Table.build M.def [] |> Q.scan
  else
    let chunk_size = 2048 in
    let n_chunks = (n + chunk_size - 1) / chunk_size in
    let seed =
      Table.build Seed.def
        [ Table.values Seed.chunk (List.init n_chunks Fun.id) ]
    in
    let bounds a =
      Array.fold_left
        (fun ((lo : int), (hi : int)) x ->
          ((if x < lo then x else lo), if x > hi then x else hi))
        (max_int, min_int) a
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
          done)

(* All the pieces of a roof at one place, that of the roof: they stay in order, in the same
   chunk (but for a cut between them), where the light of each needs its neighbours. *)
let place by_parts =
  let col c = E.col ~ty:Type.int c in
  E.func "roof_place" Type.int
    [
      (Type.int, col "hilbert");
      (Type.string, E.col ~ty:Type.string "osm_type");
      (Type.int, col "osm_id");
    ]
    (fun own ty id ->
      match Int_tbl.find_opt by_parts.steps (key ty id) with
      | Some (place, _) -> place
      | None -> own)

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
  if Int_tbl.length t.parts = 0 then c
  else
    E.func "building_parts_cls" Type.int
      [ (Type.int, c); (Type.string, P.osm_type); (Type.int, P.osm_id) ]
      (fun c ty id ->
        if not (concerned c) then c
        else
          match Int_tbl.find_opt t.parts (key ty id) with
          | Some (-1, _) -> with_parts.(c)
          | Some (p, _) when is_part.(c) -> p
          | _ -> c)

let bucket t ~cls b =
  if Int_tbl.length t.parts = 0 then b
  else
    E.func "building_parts_bucket" Type.int
      [
        (Type.int, cls);
        (Type.int, b);
        (Type.string, P.osm_type);
        (Type.int, P.osm_id);
      ]
      (fun c b ty id ->
        if c < 0 || not is_part.(c) then b
        else
          match Int_tbl.find_opt t.parts (key ty id) with
          | Some (_, bucket) when bucket >= 0 -> bucket
          | _ -> b)
