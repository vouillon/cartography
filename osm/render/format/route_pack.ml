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
