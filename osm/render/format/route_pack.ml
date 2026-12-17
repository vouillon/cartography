open Bigarray

type float32s = Container.float32s
type int32s = Container.int32s

type t = {
  frame : Map_pack.frame;
  profiles : string array;
  graph : string;
  groups : int array;
  cchs : string array;
  arc_edge : int32s;
  shape_first : int32s;
  shape_xy : float32s;
  snap_seg : int32s;
}

let magic = "OSMROUTE"
let version = 3

let older =
  "an older routing pack (format 1: one topology for every profile; 2: its \
   cells); rebuild it with osmq routing-pack (format 3: one topology per \
   profile group)"

let fail fmt = Printf.ksprintf (fun s -> raise (Container.Format_error s)) fmt

let to_bytes t =
  let names =
    String.concat "" (Array.to_list (Array.map (fun s -> s ^ "\n") t.profiles))
  in
  Container.to_bytes ~magic ~version
    ([
       ( "frame",
         Container.F64
           (Array1.of_array float64 c_layout (Map_pack.frame_floats t.frame)) );
       ("profiles", Bytes names);
       ("graph", Bytes t.graph);
       ( "groups",
         U32 (Array1.of_array int32 c_layout (Array.map Int32.of_int t.groups))
       );
     ]
    @ List.mapi
        (fun g c -> (Printf.sprintf "cch:%d" g, Container.Bytes c))
        (Array.to_list t.cchs)
    @ [
        ("arc_edge", Container.U32 t.arc_edge);
        ("shape_first", U32 t.shape_first);
        ("shape_xy", F32 t.shape_xy);
        ("snap_seg", U32 t.snap_seg);
      ])

type header = {
  h_frame : Map_pack.frame;
  h_profiles : string array;
  h_groups : int array;
  h_bytes : int;
  h_arcs : int;
  h_edges : int;
  h_shape_points : int;
  h_segments : int;
}

let count c name dtype =
  match Container.find c name with
  | None -> fail "missing section %s" name
  | Some e when Container.dtype_code e.dtype <> Container.dtype_code dtype ->
      fail "section %s: element type %s" name (Container.dtype_name e.dtype)
  | Some e -> e.count

let profiles_of c =
  match String.split_on_char '\n' (Container.bytes c "profiles") with
  | [] -> [||]
  | l -> Array.of_list (List.filteri (fun i _ -> i < List.length l - 1) l)

let groups_of c profiles =
  let n = Array.length profiles in
  let a = Container.u32s c "groups" in
  if Array1.dim a <> n + 1 then
    fail "groups: %d values for %d metrics" (Array1.dim a) (n + 1);
  let g = Array.init (n + 1) (fun i -> Container.to_u32 a.{i}) in
  let ng = Array.fold_left max (-1) (Array.sub g 0 n) + 1 in
  for i = 0 to ng - 1 do
    if not (Array.exists (( = ) i) (Array.sub g 0 n)) then
      fail "groups: group %d has no profile" i
  done;
  if g.(n) >= max ng 1 then fail "groups: the length metric in no group";
  g

let group_count groups =
  Array.fold_left max (-1) (Array.sub groups 0 (Array.length groups - 1)) + 1

let read_header (src : Container.source) =
  let c = Container.read ~older ~magic ~version src in
  let frame = Map_pack.frame_of_floats (Container.f64s c "frame") in
  let profiles = profiles_of c in
  let groups = groups_of c profiles in
  ignore (count c "graph" Container.U8);
  for g = 0 to group_count groups - 1 do
    ignore (count c (Printf.sprintf "cch:%d" g) Container.U8)
  done;
  let edges = count c "shape_first" U32 - 1
  and points = count c "shape_xy" F32 in
  if edges < 0 then fail "shape_first: empty";
  if points mod 2 <> 0 then fail "shape_xy: odd length";
  {
    h_frame = frame;
    h_profiles = profiles;
    h_groups = groups;
    h_bytes = src.length;
    h_arcs = count c "arc_edge" U32;
    h_edges = edges;
    h_shape_points = points / 2;
    h_segments = count c "snap_seg" U32;
  }

let read (src : Container.source) =
  let h = read_header src in
  let c = Container.read ~older ~magic ~version src in
  let t =
    {
      frame = h.h_frame;
      profiles = h.h_profiles;
      graph = Container.bytes c "graph";
      groups = h.h_groups;
      cchs =
        Array.init (group_count h.h_groups) (fun g ->
            Container.bytes c (Printf.sprintf "cch:%d" g));
      arc_edge = Container.u32s c "arc_edge";
      shape_first = Container.u32s c "shape_first";
      shape_xy = Container.f32s c "shape_xy";
      snap_seg = Container.u32s c "snap_seg";
    }
  in
  let get a i = Container.to_u32 a.{i} in
  if get t.shape_first 0 <> 0 || get t.shape_first h.h_edges <> h.h_shape_points
  then fail "shape_first: does not span shape_xy";
  for e = 0 to h.h_edges - 1 do
    if get t.shape_first (e + 1) - get t.shape_first e < 2 then
      fail "edge %d: fewer than 2 points" e
  done;
  for a = 0 to h.h_arcs - 1 do
    if get t.arc_edge a >= 2 * h.h_edges then
      fail "arc_edge.{%d}: no such edge" a
  done;
  t

let parse_groups spec profiles =
  let n = Array.length profiles in
  let groups = Array.make (n + 1) (-1) in
  let parts =
    List.filter
      (fun s -> not (String.equal s ""))
      (String.split_on_char ';' spec)
  in
  List.iteri
    (fun g names ->
      List.iter
        (fun name ->
          let k =
            if String.equal name "length" then n
            else
              match Array.find_index (String.equal name) profiles with
              | Some k -> k
              | None -> failwith (Printf.sprintf "--groups: no profile %s" name)
          in
          if groups.(k) >= 0 then
            failwith (Printf.sprintf "--groups: %s twice" name);
          groups.(k) <- g)
        (String.split_on_char ',' names))
    parts;
  if groups.(n) < 0 then groups.(n) <- max 0 (List.length parts - 1);
  Array.iteri
    (fun k g ->
      if k < n && g < 0 then
        failwith
          (Printf.sprintf "--groups: profile %s in no group" profiles.(k)))
    groups;
  List.iteri
    (fun g _ ->
      if not (Array.exists (( = ) g) (Array.sub groups 0 n)) then
        failwith "--groups: a group without a profile")
    parts;
  groups

(* ---- The pack in cells ---- *)

let cells_magic = "OSMRCMAN"
let cells_version = 6

let cells_older =
  "an older routing pack in cells (format 2: one topology for every profile; \
   3: geometry shared between groups, no cell boxes; 4: a copy of each \
   geometry chunk per group; 5: float32 shapes and a segment index in each \
   geometry chunk); rebuild it with osmq routing-pack --cells, or osmq \
   routing-pack then cch cells (format 6)"

(* The versions of the chunks a format 6 manifest names (its [sizes] 10 to 12):
   geometry chunks 6, cells, skeletons and defaults 6 (compact sections: 5
   before), manifest revision 1. *)
let cells_chunk_versions = [| 6; 6; 1 |]

type cells_manifest = {
  c_frame : Map_pack.frame;
  c_profiles : string array;
  c_metric_group : int array;
  c_groups : int;
  c_group_t_part : int array;
  c_group_first_cell : int array;
  c_group_cells : int array;
  c_cells : int;
  c_edges : int;
  c_points : int;
  c_max_edge_points : int;
  c_hybrid : bool;
  c_offsets : float array;
  c_part_chunk : int array;
  c_part_geom : int array array;
  c_geom_chunk : int array;
  c_defaults_chunk : int array;
  c_bbox : float array;
  c_box_first : int array;
  c_boxes : float array;
  c_mask : int array;
  c_cell_nodes : int array;
  c_cell_boundary : int array;
  c_bytes : int;
}

let read_cells_manifest (src : Container.source) =
  let c =
    Container.read ~older:cells_older ~magic:cells_magic ~version:cells_version
      src
  in
  let frame = Map_pack.frame_of_floats (Container.f64s c "frame") in
  let profiles = profiles_of c in
  let get_u32 name n =
    let a = Container.u32s c name in
    if n >= 0 && Array1.dim a <> n then
      fail "section %s: %d elements, expected %d" name (Array1.dim a) n;
    Array.init (Array1.dim a) (fun i -> Container.to_u32 a.{i})
  in
  let sizes = get_u32 "sizes" 16 in
  Array.iteri
    (fun i v ->
      if sizes.(10 + i) <> v then
        fail "sizes: %s version %d, expected %d (%s)"
          [| "geometry chunk"; "cell chunk"; "manifest revision" |].(i)
          sizes.(10 + i)
          v
          (if sizes.(10 + i) < v then
             "an older cell pack: cut it again with cch cells"
           else "a newer cell pack: update the viewer"))
    cells_chunk_versions;
  let ng = sizes.(6) and m = sizes.(7) and nq = sizes.(8) and nc = sizes.(9) in
  let metrics = Array.length profiles + 1 in
  if sizes.(3) <> metrics then fail "sizes: metric count";
  let metric_group = get_u32 "metric_group" metrics in
  let group = get_u32 "group" (6 * ng) in
  let np = ng + m in
  let part_chunk = get_u32 "part_chunk" np in
  let pg_first = get_u32 "part_geom_first" (np + 1)
  and pg = get_u32 "part_geom" (-1) in
  if pg_first.(np) <> Array.length pg then
    fail "part_geom_first: does not span part_geom";
  let part_geom =
    Array.init np (fun p ->
        if pg_first.(p) > pg_first.(p + 1) then
          fail "part_geom_first: decreasing";
        Array.sub pg pg_first.(p) (pg_first.(p + 1) - pg_first.(p)))
  in
  (* Per geometry chunk and group, its chunk (-1: the group does not need it; format 5: the
     same chunk for every group needing it). *)
  let geom_chunk =
    let a = Container.u32s c "geom_chunk" in
    if Array1.dim a <> nq * ng then
      fail "section geom_chunk: %d elements, expected %d" (Array1.dim a)
        (nq * ng);
    Array.init (nq * ng) (fun i ->
        if Int32.equal a.{i} (-1l) then -1 else Container.to_u32 a.{i})
  in
  let offsets = Container.f64s c "chunk_offset" in
  if Array1.dim offsets <> nc + 1 then fail "chunk_offset: wrong length";
  let check_chunk name x =
    if x < 0 || x >= nc then fail "%s: no chunk %d" name x
  in
  Array.iter (check_chunk "part_chunk") part_chunk;
  Array.iter (fun x -> if x >= 0 then check_chunk "geom_chunk" x) geom_chunk;
  for q = 0 to nq - 1 do
    if
      not
        (Array.exists
           (fun g -> geom_chunk.((q * ng) + g) >= 0)
           (Array.init ng Fun.id))
    then fail "geom_chunk: geometry chunk %d in no group" q
  done;
  (* Per group, its T part then its cells' parts. *)
  let part_group p =
    let g = ref (-1) in
    for i = 0 to ng - 1 do
      let t = group.((6 * i) + 5) in
      if t <= p && p <= t + group.((6 * i) + 4) then g := i
    done;
    !g
  in
  Array.iteri
    (fun p qs ->
      let g = part_group p in
      Array.iter
        (fun q ->
          if q >= nq then fail "part_geom: no geometry chunk %d" q;
          if g < 0 || geom_chunk.((q * ng) + g) < 0 then
            fail "part_geom: part %d without its copy of %d" p q)
        qs)
    part_geom;
  let defaults =
    (* 0xFFFFFFFF: none (read as an int32, which fits on every platform). *)
    let a = Container.u32s c "defaults_chunk" in
    if Array1.dim a <> metrics then
      fail "section defaults_chunk: %d elements, expected %d" (Array1.dim a)
        metrics;
    Array.init metrics (fun i ->
        if Int32.equal a.{i} (-1l) then -1 else Container.to_u32 a.{i})
  in
  Array.iter (fun x -> if x >= 0 then check_chunk "defaults_chunk" x) defaults;
  let bbox = Container.f32s c "cell_bbox" in
  if Array1.dim bbox <> 4 * m then fail "cell_bbox: wrong length";
  let stats = get_u32 "cell_stats" (4 * m) in
  let box_first = get_u32 "cell_box_first" (m + 1) in
  let boxes = Container.f32s c "cell_boxes" in
  if Array1.dim boxes <> 4 * box_first.(m) then
    fail "cell_box_first: does not span cell_boxes";
  for i = 0 to m - 1 do
    if box_first.(i) > box_first.(i + 1) then fail "cell_box_first: decreasing"
  done;
  {
    c_frame = frame;
    c_profiles = profiles;
    c_metric_group = metric_group;
    c_groups = ng;
    c_group_t_part = Array.init ng (fun g -> group.((6 * g) + 5));
    c_group_first_cell = Array.init ng (fun g -> group.((6 * g) + 3));
    c_group_cells = Array.init ng (fun g -> group.((6 * g) + 4));
    c_cells = m;
    c_edges = sizes.(0);
    c_points = sizes.(1);
    c_max_edge_points = sizes.(5);
    c_hybrid = sizes.(4) = 1;
    c_offsets = Array.init (nc + 1) (fun i -> offsets.{i});
    c_part_chunk = part_chunk;
    c_part_geom = part_geom;
    c_geom_chunk = geom_chunk;
    c_defaults_chunk = defaults;
    c_bbox = Array.init (4 * m) (fun i -> bbox.{i});
    c_box_first = box_first;
    c_boxes = Array.init (Array1.dim boxes) (fun i -> boxes.{i});
    c_mask = get_u32 "cell_mask" m;
    c_cell_nodes = Array.init m (fun i -> stats.(4 * i));
    c_cell_boundary = Array.init m (fun i -> stats.((4 * i) + 1));
    c_bytes = src.length;
  }

let chunk_count m = Array.length m.c_offsets - 1

let chunk_range m chunk =
  let b = m.c_offsets.(chunk) and e = m.c_offsets.(chunk + 1) in
  (b, int_of_float (e -. b))

let t_part m g = m.c_group_t_part.(g)

let cell_group m c =
  let g = ref 0 in
  for i = 0 to m.c_groups - 1 do
    if m.c_group_first_cell.(i) <= c then g := i
  done;
  !g

let cell_part m c =
  let g = cell_group m c in
  m.c_group_t_part.(g) + 1 + c - m.c_group_first_cell.(g)

let part_group m p =
  let g = ref 0 in
  for i = 0 to m.c_groups - 1 do
    if m.c_group_t_part.(i) <= p then g := i
  done;
  !g

let part_chunks m p =
  let g = part_group m p in
  Array.to_list
    (Array.map
       (fun q -> m.c_geom_chunk.((q * m.c_groups) + g))
       m.c_part_geom.(p))
  @ [ m.c_part_chunk.(p) ]

let defaults_chunk m k =
  let c = m.c_defaults_chunk.(k) in
  if m.c_hybrid && c >= 0 then Some c else None

let cells_in_box m g x0 y0 x1 y1 =
  let meets a i =
    a.(i) <=. x1 && a.(i + 2) >=. x0 && a.(i + 1) <=. y1 && a.(i + 3) >=. y0
  in
  List.filter
    (fun c ->
      (* Its bounding box, then one of its leaf boxes. *)
      m.c_bbox.(4 * c) <=. m.c_bbox.((4 * c) + 2)
      && meets m.c_bbox (4 * c)
      &&
      let rec any b =
        b < m.c_box_first.(c + 1) && (meets m.c_boxes (4 * b) || any (b + 1))
      in
      any m.c_box_first.(c))
    (List.init m.c_group_cells.(g) (fun i -> m.c_group_first_cell.(g) + i))
