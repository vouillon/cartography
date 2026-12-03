open Bigarray

type float32s = Container.float32s
type int32s = Container.int32s

type t = {
  frame : Map_pack.frame;
  profiles : string array;
  graph : string;
  cch : string;
  arc_edge : int32s;
  shape_first : int32s;
  shape_xy : float32s;
  snap_seg : int32s;
}

let magic = "OSMROUTE"
let version = 1
let fail fmt = Printf.ksprintf (fun s -> raise (Container.Format_error s)) fmt

let to_bytes t =
  let names = String.concat "" (Array.to_list (Array.map (fun s -> s ^ "\n") t.profiles)) in
  Container.to_bytes ~magic ~version
    [
      ("frame", F64 (Array1.of_array float64 c_layout (Map_pack.frame_floats t.frame)));
      ("profiles", Bytes names);
      ("graph", Bytes t.graph);
      ("cch", Bytes t.cch);
      ("arc_edge", U32 t.arc_edge);
      ("shape_first", U32 t.shape_first);
      ("shape_xy", F32 t.shape_xy);
      ("snap_seg", U32 t.snap_seg);
    ]

type header = {
  h_frame : Map_pack.frame;
  h_profiles : string array;
  h_bytes : int;
  h_arcs : int;
  h_edges : int;
  h_shape_points : int;
  h_segments : int;
}

let count c name dtype =
  match Container.find c name with
  | None -> fail "missing section %s" name
  | Some e when e.dtype <> dtype -> fail "section %s: element type %s" name (Container.dtype_name e.dtype)
  | Some e -> e.count

let read_header (src : Container.source) =
  let c = Container.read ~magic ~version src in
  let frame = Map_pack.frame_of_floats (Container.f64s c "frame") in
  let profiles =
    match String.split_on_char '\n' (Container.bytes c "profiles") with
    | [] -> [||]
    | l -> Array.of_list (List.filteri (fun i _ -> i < List.length l - 1) l)
  in
  List.iter (fun (n, d) -> ignore (count c n d)) [ ("graph", Container.U8); ("cch", U8) ];
  let edges = count c "shape_first" U32 - 1 and points = count c "shape_xy" F32 in
  if edges < 0 then fail "shape_first: empty";
  if points mod 2 <> 0 then fail "shape_xy: odd length";
  {
    h_frame = frame;
    h_profiles = profiles;
    h_bytes = src.length;
    h_arcs = count c "arc_edge" U32;
    h_edges = edges;
    h_shape_points = points / 2;
    h_segments = count c "snap_seg" U32;
  }

let read (src : Container.source) =
  let h = read_header src in
  let c = Container.read ~magic ~version src in
  let t =
    {
      frame = h.h_frame;
      profiles = h.h_profiles;
      graph = Container.bytes c "graph";
      cch = Container.bytes c "cch";
      arc_edge = Container.u32s c "arc_edge";
      shape_first = Container.u32s c "shape_first";
      shape_xy = Container.f32s c "shape_xy";
      snap_seg = Container.u32s c "snap_seg";
    }
  in
  let get a i = Container.to_u32 a.{i} in
  if get t.shape_first 0 <> 0 || get t.shape_first h.h_edges <> h.h_shape_points then
    fail "shape_first: does not span shape_xy";
  for e = 0 to h.h_edges - 1 do
    if get t.shape_first (e + 1) - get t.shape_first e < 2 then fail "edge %d: fewer than 2 points" e
  done;
  for a = 0 to h.h_arcs - 1 do
    if get t.arc_edge a >= 2 * h.h_edges then fail "arc_edge.{%d}: no such edge" a
  done;
  t

(* ---- Version 2: cells ---- *)

let cells_magic = "OSMRCMAN"

type cells_manifest = {
  c_frame : Map_pack.frame;
  c_profiles : string array;
  c_ranks : int;
  c_cells : int;
  c_t_nodes : int;
  c_t_arcs : int;
  c_edges : int;
  c_points : int;
  c_max_edge_points : int;
  c_hybrid : bool;
  c_offsets : float array;
  c_bbox : float array;
  c_mask : int array;
  c_cell_nodes : int array;
  c_cell_boundary : int array;
  c_bytes : int;
}

let read_cells_manifest (src : Container.source) =
  let c = Container.read ~magic:cells_magic ~version:2 src in
  let frame = Map_pack.frame_of_floats (Container.f64s c "frame") in
  let profiles =
    match String.split_on_char '\n' (Container.bytes c "profiles") with
    | [] -> [||]
    | l -> Array.of_list (List.filteri (fun i _ -> i < List.length l - 1) l)
  in
  let sizes = Container.u32s c "sizes" in
  if Bigarray.Array1.dim sizes < 16 then fail "sizes: too short";
  let size i = Container.to_u32 sizes.{i} in
  let m = size 1 in
  let get_u32 name n =
    let a = Container.u32s c name in
    if Bigarray.Array1.dim a <> n then fail "section %s: %d elements, expected %d" name (Bigarray.Array1.dim a) n;
    Array.init n (fun i -> Container.to_u32 a.{i})
  in
  let offsets = Container.f64s c "chunk_offset" in
  let chunks = m + 1 + if size 8 = 1 then Array.length profiles + 1 else 0 in
  if Bigarray.Array1.dim offsets <> chunks + 1 then fail "chunk_offset: wrong length";
  let bbox = Container.f32s c "cell_bbox" in
  if Bigarray.Array1.dim bbox <> 4 * m then fail "cell_bbox: wrong length";
  let stats = get_u32 "cell_stats" (4 * m) in
  if size 7 <> Array.length profiles + 1 then fail "sizes: metric count";
  {
    c_frame = frame;
    c_profiles = profiles;
    c_ranks = size 0;
    c_cells = m;
    c_t_nodes = size 2;
    c_t_arcs = size 3;
    c_edges = size 4;
    c_points = size 5;
    c_max_edge_points = size 9;
    c_hybrid = size 8 = 1;
    c_offsets = Array.init (chunks + 1) (fun i -> offsets.{i});
    c_bbox = Array.init (4 * m) (fun i -> bbox.{i});
    c_mask = get_u32 "cell_mask" m;
    c_cell_nodes = Array.init m (fun i -> stats.(4 * i));
    c_cell_boundary = Array.init m (fun i -> stats.((4 * i) + 1));
    c_bytes = src.length;
  }

let chunk_range m part =
  let b = m.c_offsets.(part) and e = m.c_offsets.(part + 1) in
  (int_of_float b, int_of_float (e -. b))

let defaults_part m k =
  let p = m.c_cells + 1 + k in
  if m.c_hybrid && p < Array.length m.c_offsets - 1 then Some p else None

let cells_in_box m x0 y0 x1 y1 =
  List.filter
    (fun c ->
      let b i = m.c_bbox.((4 * c) + i) in
      b 0 <= b 2 && b 0 <= x1 && b 2 >= x0 && b 1 <= y1 && b 3 >= y0)
    (List.init m.c_cells Fun.id)
