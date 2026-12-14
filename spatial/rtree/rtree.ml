open Engine
module P = Engine_plan
module Col = Engine_core.Column
module Ty = Engine_core.Type
module A = Bigarray.Array1
module Geom = Spatial_geom.Geom
module Ints = Spatial_geom.Geom.Ints
module Pred = Spatial_geom.Predicates
module Dist = Spatial_geom.Distance
module Int_tbl = Hashtbl.Make (Int)

type box_columns =
  | Box of { min_x : string; min_y : string; max_x : string; max_y : string }
  | Point of { x : string; y : string }

type geometry =
  | Points of { x : string; y : string }
  | Lines of { xs : string; ys : string }
  | Polygons of { xs : string; ys : string; rings : string; polygons : string }

type box = { min_x : int; min_y : int; max_x : int; max_y : int }

type oversize =
  | No_tiers
  | Tiers of { factor : float; ratio : int; count : int }

let default_oversize = Tiers { factor = 4.; ratio = 16; count = 2 }

type info = {
  rows : int;
  leaf_rows : int;
  fanout : int;
  threshold : int;
  tiers : (int * int list) array;
  bytes : int;
}

exception Invalid_index of string

(* ---- Description of the table, stored in the index as text ---- *)

let box_names = function
  | Box { min_x; min_y; max_x; max_y } -> [ min_x; min_y; max_x; max_y ]
  | Point { x; y } -> [ x; y ]

let geometry_names = function
  | Points { x; y } -> [ x; y ]
  | Lines { xs; ys } -> [ xs; ys ]
  | Polygons { xs; ys; rings; polygons } -> [ xs; ys; rings; polygons ]

let spec_string box geometry =
  let b = match box with Box _ -> "box" | Point _ -> "point" in
  let g =
    match geometry with
    | Points _ -> "points"
    | Lines _ -> "lines"
    | Polygons _ -> "polygons"
  in
  String.concat " " (b :: box_names box)
  ^ "\n"
  ^ String.concat " " (g :: geometry_names geometry)
  ^ "\n"

let parse_spec s =
  match List.map (String.split_on_char ' ') (String.split_on_char '\n' s) with
  | [ b; g; [ "" ] ] ->
      let box =
        match b with
        | [ "box"; min_x; min_y; max_x; max_y ] ->
            Some (Box { min_x; min_y; max_x; max_y })
        | [ "point"; x; y ] -> Some (Point { x; y })
        | _ -> None
      in
      let geometry =
        match g with
        | [ "points"; x; y ] -> Some (Points { x; y })
        | [ "lines"; xs; ys ] -> Some (Lines { xs; ys })
        | [ "polygons"; xs; ys; rings; polygons ] ->
            Some (Polygons { xs; ys; rings; polygons })
        | _ -> None
      in
      Option.bind box (fun b -> Option.map (fun g -> (b, g)) geometry)
  | _ -> None

(* Positions of columns, checking their types. *)
let position ~fail table name (expected : Ty.any list) =
  let schema = P.Table.schema table in
  let rec find i =
    if i = Array.length schema then
      fail
        (Printf.sprintf "table %s has no column %s" (P.Table.name table) name)
    else
      let n, Ty.Any ty = schema.(i) in
      if not (String.equal n name) then find (i + 1)
      else if
        List.exists (fun (Ty.Any e) -> Option.is_some (Ty.equal ty e)) expected
      then i
      else
        fail
          (Printf.sprintf "column %s of table %s has type %s" name
             (P.Table.name table) (Ty.to_string ty))
  in
  find 0

let int_ty = Ty.Any Ty.Int
let list_ty = Ty.Any (Ty.List Ty.Int)

let box_positions ~fail table box =
  Array.of_list
    (List.map (fun n -> position ~fail table n [ int_ty ]) (box_names box))

let geometry_positions ~fail table geometry =
  let tys = match geometry with Points _ -> [ int_ty ] | _ -> [ list_ty ] in
  Array.of_list
    (List.map (fun n -> position ~fail table n tys) (geometry_names geometry))

(* ---- Reading rows ---- *)

let ranges_of_ids ids =
  let r = ref [] in
  Array.iter
    (fun i ->
      match !r with
      | (a, b) :: rest when b = i -> r := (a, b + 1) :: rest
      | l -> r := (i, i + 1) :: l)
    ids;
  List.rev !r

(* Reads some columns of a table by row ranges, chunk (row group) by chunk, keeping
   the last chunks read: a query decodes each row group it touches once, whether it
   reads its boxes, then geometries, or leaf pages of the same group in any order. *)
type reader = {
  rtable : Table.t;
  positions : int list;
  mutable cache : (int * Col.any array) list;  (** Most recent first. *)
  mutable decoded : int;  (** Chunks decoded. *)
}

let cache_size = 8

let reader table positions =
  {
    rtable = table;
    positions = Array.to_list positions;
    cache = [];
    decoded = 0;
  }

let chunk_cols r c =
  match List.assq_opt c r.cache with
  | Some cols ->
      r.cache <- (c, cols) :: List.remove_assq c r.cache;
      cols
  | None ->
      let cols = P.Table.read_chunk ~columns:r.positions r.rtable c in
      r.decoded <- r.decoded + 1;
      r.cache <-
        (c, cols) :: List.filteri (fun i _ -> i < cache_size - 1) r.cache;
      cols

let chunk_of table row =
  let lo = ref 0 and hi = ref (P.Table.chunk_count table - 1) in
  while !lo < !hi do
    let mid = (!lo + !hi + 1) / 2 in
    if P.Table.chunk_start table mid <= row then lo := mid else hi := mid - 1
  done;
  !lo

(* [f cols pos len row0] for each piece of the [ranges] (increasing) within one chunk:
   rows [row0 .. row0 + len - 1] are at [pos .. pos + len - 1] in [cols] (the columns
   of the reader, in its order). *)
let iter_ranges r ranges f =
  List.iter
    (fun (a, b) ->
      let rec go a =
        if a < b then begin
          let c = chunk_of r.rtable a in
          let s = P.Table.chunk_start r.rtable c
          and e = P.Table.chunk_start r.rtable (c + 1) in
          let stop = min b e in
          f (chunk_cols r c) (a - s) (stop - a) a;
          go stop
        end
      in
      go a)
    ranges

let ints (c : Col.any) =
  let c = Col.cast Ty.Int c in
  (Col.to_int64s c, c)

(* The boxes of a chunk. *)
type chunk_boxes = {
  x0 : Engine_buffer.int64s;
  y0 : Engine_buffer.int64s;
  x1 : Engine_buffer.int64s;
  y1 : Engine_buffer.int64s;
  nulls : (int -> bool) option;
}

(* [idx]: indices in [cols] of the box columns. *)
let chunk_boxes (cols : Col.any array) idx =
  let col k = ints cols.(idx.(k)) in
  let get4 a b c d =
    let (x0, c0), (y0, c1), (x1, c2), (y1, c3) = (col a, col b, col c, col d) in
    let cs =
      List.filter (fun c -> Option.is_some (Col.validity c)) [ c0; c1; c2; c3 ]
    in
    {
      x0;
      y0;
      x1;
      y1;
      nulls =
        (if List.is_empty cs then None
         else Some (fun i -> List.exists (fun c -> Col.is_null c i) cs));
    }
  in
  if Array.length idx = 4 then get4 0 1 2 3 else get4 0 1 0 1

let[@inline] gx0 b i = Int64.to_int (A.unsafe_get b.x0 i)
let[@inline] gy0 b i = Int64.to_int (A.unsafe_get b.y0 i)
let[@inline] gx1 b i = Int64.to_int (A.unsafe_get b.x1 i)
let[@inline] gy1 b i = Int64.to_int (A.unsafe_get b.y1 i)

let valid b i =
  (match b.nulls with None -> true | Some f -> not (f i))
  && gx0 b i <= gx1 b i
  && gy0 b i <= gy1 b i

let extent b i = max (gx1 b i - gx0 b i) (gy1 b i - gy0 b i)

(* ---- Building ---- *)

let max_coordinate = 0x7ffffffe

let build ?(leaf_rows = 256) ?(fanout = 16) ?(oversize = default_oversize) ~file
    table ~box ~geometry =
  let fail s = invalid_arg ("Rtree.build: " ^ s) in
  if leaf_rows < 1 then fail "leaf_rows";
  if fanout < 2 || fanout > Boxes.per_page || fanout land (fanout - 1) <> 0 then
    fail "fanout (a power of 2 from 2 to 256)";
  (match oversize with
  | Tiers { factor; ratio; count } ->
      if factor <. 0. || ratio < 2 || count < 1 || count > 7 then
        fail "oversize"
  | No_tiers -> ());
  let positions = box_positions ~fail table box in
  ignore (geometry_positions ~fail table geometry : int array);
  let n = P.Table.length table in
  if n >= 1 lsl 31 then fail "more than 2^31 rows";
  let npages = (n + leaf_rows - 1) / leaf_rows in
  let all = [ (0, n) ] in
  (* [f row boxes i] for every row with a valid box. *)
  let scan f =
    let r = reader table positions in
    iter_ranges r all (fun cols pos len row0 ->
        let b = chunk_boxes cols (Array.init (Array.length positions) Fun.id) in
        for i = pos to pos + len - 1 do
          if valid b i then begin
            if
              abs (gx0 b i) > max_coordinate
              || abs (gy0 b i) > max_coordinate
              || abs (gx1 b i) > max_coordinate
              || abs (gy1 b i) > max_coordinate
            then fail "coordinate out of the int32 range";
            f (row0 + i - pos) b i
          end
        done;
        (* Sequential: no chunk is read twice. *)
        r.cache <- [])
  in
  let empty_level m : Index_file.level_boxes =
    {
      x0 = Array.make m Boxes.empty_min;
      y0 = Array.make m Boxes.empty_min;
      x1 = Array.make m Boxes.empty_max;
      y1 = Array.make m Boxes.empty_max;
    }
  in
  let add (l : Index_file.level_boxes) p b i =
    l.x0.(p) <- min l.x0.(p) (gx0 b i);
    l.y0.(p) <- min l.y0.(p) (gy0 b i);
    l.x1.(p) <- max l.x1.(p) (gx1 b i);
    l.y1.(p) <- max l.y1.(p) (gy1 b i)
  in
  (* Threshold: a factor times the median extent of the leaf pages, all rows in. *)
  let threshold, tiers, ratio =
    match oversize with
    | No_tiers -> (Index_file.no_threshold, 0, 16)
    | Tiers { factor; ratio; count } ->
        let leaves = empty_level npages in
        scan (fun row b i -> add leaves (row / leaf_rows) b i);
        let extents =
          List.filter_map
            (fun p ->
              if leaves.x0.(p) > leaves.x1.(p) then None
              else
                Some
                  (max
                     (leaves.x1.(p) - leaves.x0.(p))
                     (leaves.y1.(p) - leaves.y0.(p))))
            (List.init npages Fun.id)
          |> Array.of_list
        in
        Array.sort Int.compare extents;
        let median =
          if Array.length extents = 0 then 0
          else extents.(Array.length extents / 2)
        in
        let t = Float.to_int (Float.min 2e9 (factor *. float_of_int median)) in
        (min t (Index_file.no_threshold - 1), count, ratio)
  in
  (* Tier of an oversized extent: 1 up to threshold * ratio, 2 up to * ratio^2, ... *)
  let tier_of e =
    let rec go k bound =
      if k = tiers || e <= bound then k
      else go (k + 1) (min max_int (bound * ratio))
    in
    go 1 (min max_int (max 1 threshold * ratio))
  in
  let leaves = empty_level npages in
  let extra =
    Array.init tiers (fun _ -> Array.init 5 (fun _ -> Ints.create ()))
  in
  scan (fun row b i ->
      let e = extent b i in
      if e <= threshold then add leaves (row / leaf_rows) b i
      else begin
        let v = extra.(tier_of e - 1) in
        Ints.add v.(0) row;
        Ints.add v.(1) (gx0 b i);
        Ints.add v.(2) (gy0 b i);
        Ints.add v.(3) (gx1 b i);
        Ints.add v.(4) (gy1 b i)
      end);
  (* Levels above level 0, up to a single node. *)
  let levels (l0 : Index_file.level_boxes) =
    let rec up (l : Index_file.level_boxes) acc =
      let m = Array.length l.x0 in
      if m <= fanout then List.rev (l :: acc)
      else begin
        let parent = empty_level ((m + fanout - 1) / fanout) in
        for c = 0 to m - 1 do
          let p = c / fanout in
          parent.x0.(p) <- min parent.x0.(p) l.x0.(c);
          parent.y0.(p) <- min parent.y0.(p) l.y0.(c);
          parent.x1.(p) <- max parent.x1.(p) l.x1.(c);
          parent.y1.(p) <- max parent.y1.(p) l.y1.(c)
        done;
        up parent (l :: acc)
      end
    in
    if Array.length l0.x0 = 0 then [||] else Array.of_list (up l0 [])
  in
  let data =
    Array.append
      [|
        {
          Index_file.tier_explicit = false;
          tier_levels = levels leaves;
          ids = [||];
        };
      |]
      (Array.map
         (fun v ->
           let a k = Ints.to_array v.(k) in
           {
             Index_file.tier_explicit = true;
             tier_levels = levels { x0 = a 1; y0 = a 2; x1 = a 3; y1 = a 4 };
             ids = a 0;
           })
         extra)
  in
  let bytes =
    Index_file.write file ~leaf_rows ~fanout ~table_rows:n ~threshold ~ratio
      ~spec:(spec_string box geometry) data
  in
  let explicit =
    Array.fold_left (fun acc v -> acc + Ints.length v.(0)) 0 extra
  in
  {
    rows = n;
    leaf_rows;
    fanout;
    threshold;
    tiers =
      Array.mapi
        (fun t (d : Index_file.tier_data) ->
          ( (if t = 0 then n - explicit else Array.length d.ids),
            Array.to_list
              (Array.map
                 (fun (l : Index_file.level_boxes) -> Array.length l.x0)
                 d.tier_levels) ))
        data;
    bytes;
  }

(* ---- Opening ---- *)

type t = {
  file : Index_file.t;
  table : Table.t;
  box : box_columns;
  geometry : geometry;
  box_pos : int array;
  geometry_pos : int array;
}

let open_ ~file table =
  let invalid s = raise (Invalid_index s) in
  let f = try Index_file.open_ file with Index_file.Invalid s -> invalid s in
  let h = f.header in
  if h.table_rows <> P.Table.length table then
    invalid
      (Printf.sprintf "%s: index of a table of %d rows, table %s has %d" file
         h.table_rows (P.Table.name table) (P.Table.length table));
  match parse_spec h.spec with
  | None ->
      invalid (Printf.sprintf "%s: invalid column description %S" file h.spec)
  | Some (box, geometry) ->
      let fail s = invalid (file ^ ": " ^ s) in
      {
        file = f;
        table;
        box;
        geometry;
        box_pos = box_positions ~fail table box;
        geometry_pos = geometry_positions ~fail table geometry;
      }

let table t = t.table
let columns t = (t.box, t.geometry)

let info t =
  let h = t.file.header in
  let explicit = ref 0 in
  Array.iteri
    (fun i (tr : Index_file.tier) ->
      if i > 0 then explicit := !explicit + tr.entries)
    h.tiers;
  {
    rows = h.table_rows;
    leaf_rows = h.leaf_rows;
    fanout = h.fanout;
    threshold = h.threshold;
    tiers =
      Array.mapi
        (fun i (tr : Index_file.tier) ->
          ( (if i = 0 then h.table_rows - !explicit else tr.entries),
            Array.to_list
              (Array.map (fun (l : Index_file.level) -> l.count) tr.levels) ))
        h.tiers;
    bytes = Index_file.bytes t.file;
  }

let level t ~tier l =
  let w = t.file.words in
  let lv = t.file.header.tiers.(tier).levels.(l) in
  let page = lv.first_page in
  Array.init lv.count (fun i ->
      {
        min_x = Boxes.min_x w ~page i;
        min_y = Boxes.min_y w ~page i;
        max_x = Boxes.max_x w ~page i;
        max_y = Boxes.max_y w ~page i;
      })

let build_in_db ?leaf_rows ?fanout ?oversize ?(name = "rtree") db path ~box
    ~geometry =
  build ?leaf_rows ?fanout ?oversize
    ~file:(Db.attachment db path name)
    (Db.table db path) ~box ~geometry

let load ?def ?(name = "rtree") db path =
  let table = Db.table ?def db path in
  open_ ~file:(Db.attachment db path name) table

(* ---- Traversal ---- *)

type stats = {
  mutable nodes : int;
  mutable boxes : int;
  mutable index_pages : int;
  mutable leaf_pages : int;
  mutable rows_scanned : int;
  mutable features : int;
  mutable row_groups : int;
  mutable results : int;
}

let stats () =
  {
    nodes = 0;
    boxes = 0;
    index_pages = 0;
    leaf_pages = 0;
    rows_scanned = 0;
    features = 0;
    row_groups = 0;
    results = 0;
  }

(* Distinct index pages, when counting. *)
let page_counter stats =
  match stats with
  | None -> fun _ -> ()
  | Some s ->
      let seen = Int_tbl.create 16 in
      fun page ->
        if not (Int_tbl.mem seen page) then begin
          Int_tbl.add seen page ();
          s.index_pages <- s.index_pages + 1
        end

(* Calls [on_leaf i] for each level-0 box [i] of the tier intersecting [q]. *)
let traverse ?stats ~count_page t (tier : Index_file.tier) q on_leaf =
  let w = t.file.words and fanout = t.file.header.fanout in
  let lv = tier.levels in
  let nlev = Array.length lv in
  if nlev > 0 then begin
    let bufs = Array.init nlev (fun _ -> Array.make fanout 0) in
    let rec visit l first count =
      let level = lv.(l) and out = bufs.(l) in
      let k =
        Boxes.intersecting w ~page:level.first_page ~first ~count q.min_x
          q.min_y q.max_x q.max_y out
      in
      (match stats with
      | Some s ->
          s.nodes <- s.nodes + 1;
          s.boxes <- s.boxes + count;
          count_page (level.first_page + (first / Boxes.per_page))
      | None -> ());
      for j = 0 to k - 1 do
        let i = out.(j) in
        if l = 0 then on_leaf i
        else
          let c = i * fanout in
          visit (l - 1) c (min fanout (lv.(l - 1).count - c))
      done
    in
    visit (nlev - 1) 0 lv.(nlev - 1).count
  end

let valid_query q = q.min_x <= q.max_x && q.min_y <= q.max_y

let leaf_pages ?stats t q =
  let pages = Ints.create () and extra = Ints.create () in
  if valid_query q then begin
    let count_page = page_counter stats in
    Array.iteri
      (fun k (tier : Index_file.tier) ->
        if k = 0 then traverse ?stats ~count_page t tier q (Ints.add pages)
        else
          traverse ?stats ~count_page t tier q (fun i ->
              Ints.add extra (Index_file.id t.file tier i)))
      t.file.header.tiers
  end;
  (Ints.to_array pages, Ints.to_array extra)

let page_ranges t pages =
  let r = t.file.header.leaf_rows and n = t.file.header.table_rows in
  let l = ref [] in
  Array.iter
    (fun p ->
      let a = p * r and b = min n ((p + 1) * r) in
      match !l with
      | (a', b') :: rest when b' = a -> l := (a', b) :: rest
      | l' -> l := (a, b) :: l')
    pages;
  List.rev !l

let in_tier0 t b i = extent b i <= t.file.header.threshold
let identity n = Array.init n Fun.id

(* Separate readers of the box columns and of the geometry columns: a query decodes
   the geometry only of the row groups holding candidates. *)
let box_reader t = reader t.table t.box_pos
let geometry_reader t = reader t.table t.geometry_pos
let box_idx t = identity (Array.length t.box_pos)
let geometry_idx t = identity (Array.length t.geometry_pos)

let count_decoded stats r =
  match stats with
  | Some s -> s.row_groups <- s.row_groups + r.decoded
  | None -> ()

(* [r] reads at least the box columns, first. *)
let search_with ?stats t r q =
  let pages, extra = leaf_pages ?stats t q in
  let out = Ints.create () in
  let scanned = ref 0 in
  let bidx = box_idx t in
  iter_ranges r (page_ranges t pages) (fun cols pos n row0 ->
      let b = chunk_boxes cols bidx in
      scanned := !scanned + n;
      for i = pos to pos + n - 1 do
        if
          valid b i
          && gx0 b i <= q.max_x
          && gy0 b i <= q.max_y
          && q.min_x <= gx1 b i
          && q.min_y <= gy1 b i
          && in_tier0 t b i
        then Ints.add out (row0 + i - pos)
      done);
  (* Rows of the leaf pages come in increasing order, those of each other tier too. *)
  let result =
    let a = Ints.to_array out in
    if Array.length extra = 0 then a
    else begin
      (* Few rows are in the other tiers: sort them, then merge. *)
      let b = Array.copy extra in
      Array.sort Int.compare b;
      let r = Array.make (Array.length a + Array.length b) 0 in
      let i = ref 0 and j = ref 0 in
      for k = 0 to Array.length r - 1 do
        if !j >= Array.length b || (!i < Array.length a && a.(!i) < b.(!j)) then begin
          r.(k) <- a.(!i);
          incr i
        end
        else begin
          r.(k) <- b.(!j);
          incr j
        end
      done;
      r
    end
  in
  (match stats with
  | Some s ->
      s.leaf_pages <- s.leaf_pages + Array.length pages;
      s.rows_scanned <- s.rows_scanned + !scanned;
      s.results <- s.results + Array.length result
  | None -> ());
  result

let search ?stats t q =
  let r = box_reader t in
  let result = search_with ?stats t r q in
  count_decoded stats r;
  result

let rows t ids = Table.slice t.table (ranges_of_ids ids)
let within ?stats t q = Q.scan (rows t (search ?stats t q))

(* ---- Geometry ---- *)

type feature =
  | Point_feature of int * int
  | Line_feature of Geom.Coords.t
  | Polygon_feature of Geom.Multi_polygon.t

let distance2 ~kx x y = function
  | Point_feature (x', y') -> Dist.point_point2 ~kx x y x' y'
  | Line_feature c ->
      if Geom.Coords.length c = 0 then infinity else Dist.point_line2 ~kx x y c
  | Polygon_feature m -> Dist.point_multi_polygon2 ~kx x y m

(* The elements of row [i] of an int list column, as [(buffer, first, length)]. *)
let list_row (c : Col.any) i =
  let c = Col.cast (Ty.List Ty.Int) c in
  if Col.is_null c i then None
  else
    match Col.data c with
    | Col.Lists { offsets; values } ->
        let first = Int64.to_int (A.get offsets i) in
        let len = Int64.to_int (A.get offsets (i + 1)) - first in
        Some (Col.to_int64s values, first, len)

let int32s ((b : Engine_buffer.int64s), first, len) =
  let out = Engine_buffer.create Engine_buffer.int32 len in
  for k = 0 to len - 1 do
    A.unsafe_set out k (Int64.to_int32 (A.unsafe_get b (first + k)))
  done;
  out

let int_array ((b : Engine_buffer.int64s), first, len) =
  Array.init len (fun k -> Int64.to_int (A.get b (first + k)))

(* The geometry of row [i] of a chunk whose geometry columns are [cols.(idx.(k))]. *)
let feature_of t (cols : Col.any array) idx i =
  let empty = Line_feature Geom.Coords.empty in
  match t.geometry with
  | Points _ ->
      let x, cx = ints cols.(idx.(0)) and y, cy = ints cols.(idx.(1)) in
      if Col.is_null cx i || Col.is_null cy i then empty
      else Point_feature (Int64.to_int (A.get x i), Int64.to_int (A.get y i))
  | Lines _ -> (
      match (list_row cols.(idx.(0)) i, list_row cols.(idx.(1)) i) with
      | Some xs, Some ys -> (
          try Line_feature (Geom.Coords.make (int32s xs) (int32s ys))
          with Invalid_argument _ -> empty)
      | _ -> empty)
  | Polygons _ -> (
      match
        ( list_row cols.(idx.(0)) i,
          list_row cols.(idx.(1)) i,
          list_row cols.(idx.(2)) i,
          list_row cols.(idx.(3)) i )
      with
      | Some xs, Some ys, Some rings, Some polygons -> (
          try
            let coords = Geom.Coords.make (int32s xs) (int32s ys) in
            let rings = int_array rings and polygons = int_array polygons in
            (* Offsets must be consistent with the vertices and rings. *)
            let ok_offsets a limit =
              Array.length a >= 1
              && a.(0) = 0
              && a.(Array.length a - 1) = limit
              && Array.for_all (fun v -> v >= 0 && v <= limit) a
            in
            if
              ok_offsets rings (Geom.Coords.length coords)
              && ok_offsets polygons (Array.length rings - 1)
            then Polygon_feature { Geom.Multi_polygon.coords; rings; polygons }
            else empty
          with Invalid_argument _ -> empty)
      | _ -> empty)

(* [f row feature] for the rows of [ranges], read by a geometry reader. *)
let iter_features t r ranges f =
  let gidx = geometry_idx t in
  iter_ranges r ranges (fun cols pos n row0 ->
      for i = pos to pos + n - 1 do
        f (row0 + i - pos) (feature_of t cols gidx i)
      done)

let feature_with t r row =
  let f = ref (Line_feature Geom.Coords.empty) in
  iter_ranges r
    [ (row, row + 1) ]
    (fun cols pos _ _ -> f := feature_of t cols (geometry_idx t) pos);
  !f

let feature t row = feature_with t (geometry_reader t) row

let contains x y = function
  | Point_feature (x', y') -> x = x' && y = y'
  | Line_feature c ->
      let n = Geom.Coords.length c in
      let cx = Geom.Coords.x c and cy = Geom.Coords.y c in
      (n = 1 && cx 0 = x && cy 0 = y)
      || List.exists
           (fun i ->
             Pred.on_segment x y (cx i) (cy i) (cx (i + 1)) (cy (i + 1)))
           (List.init (max 0 (n - 1)) Fun.id)
  | Polygon_feature m ->
      List.exists
        (fun p ->
          match Pred.point_in_polygon (Geom.Multi_polygon.polygon m p) x y with
          | Pred.Outside -> false
          | Pred.Inside | Pred.Boundary -> true)
        (List.init (Geom.Multi_polygon.num_polygons m) Fun.id)

let at ?stats t (x, y) =
  let rb = box_reader t and r = geometry_reader t in
  let candidates =
    search_with ?stats t rb { min_x = x; min_y = y; max_x = x; max_y = y }
  in
  count_decoded stats rb;
  let out = Ints.create () in
  iter_features t r (ranges_of_ids candidates) (fun row feature ->
      (match stats with Some s -> s.features <- s.features + 1 | None -> ());
      if contains x y feature then Ints.add out row);
  let result = Ints.to_array out in
  (match stats with
  | Some s ->
      s.results <- s.results - Array.length candidates + Array.length result
  | None -> ());
  count_decoded stats r;
  result

(* ---- Nearest ---- *)

(* A binary heap of entries ordered by (key, tag, c): at equal keys, index boxes
   (tag 0: tier a, level b, box c) first, then rows keyed by their box (tag 1: row c),
   then rows keyed by their exact distance (tag 2: row c), by row. *)
module Heap = struct
  type t = {
    mutable key : float array;
    mutable tag : int array;
    mutable a : int array;
    mutable b : int array;
    mutable c : int array;
    mutable size : int;
  }

  let create () =
    let n = 64 in
    {
      key = Array.make n 0.;
      tag = Array.make n 0;
      a = Array.make n 0;
      b = Array.make n 0;
      c = Array.make n 0;
      size = 0;
    }

  let less h i j =
    let ki = h.key.(i) and kj = h.key.(j) in
    ki <. kj
    || ki =. kj
       && (h.tag.(i) < h.tag.(j) || (h.tag.(i) = h.tag.(j) && h.c.(i) < h.c.(j)))

  let swap h i j =
    let sw a =
      let x = a.(i) in
      a.(i) <- a.(j);
      a.(j) <- x
    in
    let k = h.key.(i) in
    h.key.(i) <- h.key.(j);
    h.key.(j) <- k;
    sw h.tag;
    sw h.a;
    sw h.b;
    sw h.c

  let push h key tag a b c =
    if h.size = Array.length h.key then begin
      let grow arr d = Array.append arr (Array.make (Array.length arr) d) in
      h.key <- grow h.key 0.;
      h.tag <- grow h.tag 0;
      h.a <- grow h.a 0;
      h.b <- grow h.b 0;
      h.c <- grow h.c 0
    end;
    let i = h.size in
    h.key.(i) <- key;
    h.tag.(i) <- tag;
    h.a.(i) <- a;
    h.b.(i) <- b;
    h.c.(i) <- c;
    h.size <- i + 1;
    let rec up i =
      if i > 0 then
        let p = (i - 1) / 2 in
        if less h i p then begin
          swap h i p;
          up p
        end
    in
    up i

  (* Removes the minimum, which is then at index [size]. *)
  let pop h =
    h.size <- h.size - 1;
    swap h 0 h.size;
    let rec down i =
      let l = (2 * i) + 1 in
      if l < h.size then begin
        let m = if l + 1 < h.size && less h (l + 1) l then l + 1 else l in
        if less h m i then begin
          swap h m i;
          down m
        end
      end
    in
    down 0
end

let nearest ?stats ?(kx = 1.) ?distance t ~k (x, y) =
  let distance = match distance with Some d -> d | None -> distance2 ~kx in
  let w = t.file.words and h = t.file.header in
  let heap = Heap.create () in
  let count_page = page_counter stats in
  let rb = box_reader t and r = geometry_reader t in
  let box_key ~page i =
    let b : Pred.bbox =
      {
        xmin = Boxes.min_x w ~page i;
        ymin = Boxes.min_y w ~page i;
        xmax = Boxes.max_x w ~page i;
        ymax = Boxes.max_y w ~page i;
      }
    in
    Dist.lower_bound (Dist.point_box2 ~kx x y b)
  in
  (* Pushes boxes [first, first + count) of a level. *)
  let push_node tier l first count =
    let level = h.tiers.(tier).levels.(l) in
    (match stats with
    | Some s ->
        s.nodes <- s.nodes + 1;
        s.boxes <- s.boxes + count;
        count_page (level.first_page + (first / Boxes.per_page))
    | None -> ());
    for i = first to first + count - 1 do
      if not (Boxes.is_empty w ~page:level.first_page i) then
        Heap.push heap (box_key ~page:level.first_page i) 0 tier l i
    done
  in
  let push_feature row f =
    (match stats with Some s -> s.features <- s.features + 1 | None -> ());
    let d = distance x y f in
    if d <. infinity then Heap.push heap d 2 0 0 row
  in
  let bidx = box_idx t in
  Array.iteri
    (fun tier (tr : Index_file.tier) ->
      let nlev = Array.length tr.levels in
      if nlev > 0 then push_node tier (nlev - 1) 0 tr.levels.(nlev - 1).count)
    h.tiers;
  let result = ref [] and found = ref 0 in
  while !found < k && heap.size > 0 do
    Heap.pop heap;
    let i = heap.size in
    let key = heap.key.(i)
    and a = heap.a.(i)
    and l = heap.b.(i)
    and c = heap.c.(i) in
    if heap.tag.(i) = 2 then begin
      result := (c, key) :: !result;
      incr found
    end
    else if heap.tag.(i) = 1 then
      (* A row, the nearest by box: its exact distance (its row group is cached). *)
      push_feature c (feature_with t r c)
    else if l > 0 then begin
      let first = c * h.fanout in
      push_node a (l - 1) first
        (min h.fanout (h.tiers.(a).levels.(l - 1).count - first))
    end
    else if a = 0 then begin
      (* A leaf page: the features of its tier-0 rows. *)
      let r0 = c * h.leaf_rows in
      let r1 = min h.table_rows (r0 + h.leaf_rows) in
      (match stats with
      | Some s ->
          s.leaf_pages <- s.leaf_pages + 1;
          s.rows_scanned <- s.rows_scanned + (r1 - r0)
      | None -> ());
      (* A leaf page: its tier-0 rows, keyed by their boxes. *)
      iter_ranges rb
        [ (r0, r1) ]
        (fun cols pos n row0 ->
          let b = chunk_boxes cols bidx in
          for j = pos to pos + n - 1 do
            if valid b j && in_tier0 t b j then
              let box : Pred.bbox =
                {
                  xmin = gx0 b j;
                  ymin = gy0 b j;
                  xmax = gx1 b j;
                  ymax = gy1 b j;
                }
              in
              Heap.push heap
                (Dist.lower_bound (Dist.point_box2 ~kx x y box))
                1 0 0
                (row0 + j - pos)
          done)
    end
    else
      (* A feature of an explicit tier. *)
      push_feature
        (Index_file.id t.file h.tiers.(a) c)
        (feature_with t r (Index_file.id t.file h.tiers.(a) c))
  done;
  (match stats with Some s -> s.results <- s.results + !found | None -> ());
  count_decoded stats rb;
  count_decoded stats r;
  List.rev !result
