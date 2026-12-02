open Engine
open Route_tables

type stats = { nodes : int; arcs : int; length_dm : int; open_arcs : (string * int) list }

let inf = 0xFFFF_FFFF

(* ---- The flat container: header, section table, 64-byte aligned payloads ---- *)

type section = { name : string; dtype : int; data : int array }

let u32 = 4
let i32 = 5

let container magic version sections =
  let align x = (x + 63) / 64 * 64 in
  let table_end = 32 + (48 * List.length sections) in
  let offsets, file_len =
    let pos = ref (align table_end) and offsets = ref [] and last_end = ref table_end in
    List.iter
      (fun s ->
        offsets := !pos :: !offsets;
        last_end := !pos + (4 * Array.length s.data);
        pos := align !last_end)
      sections;
    (List.rev !offsets, !last_end)
  in
  let b = Bytes.make file_len '\000' in
  Bytes.blit_string magic 0 b 0 8;
  Bytes.set_int32_le b 8 (Int32.of_int version);
  Bytes.set_int32_le b 12 (Int32.of_int (List.length sections));
  Bytes.set_int64_le b 16 (Int64.of_int file_len);
  List.iteri
    (fun k (s, off) ->
      let e = 32 + (48 * k) in
      assert (String.length s.name <= 24);
      Bytes.blit_string s.name 0 b e (String.length s.name);
      Bytes.set_int32_le b (e + 24) (Int32.of_int s.dtype);
      Bytes.set_int64_le b (e + 32) (Int64.of_int off);
      Bytes.set_int64_le b (e + 40) (Int64.of_int (Array.length s.data));
      Array.iteri (fun i x -> Bytes.set_int32_le b (off + (4 * i)) (Int32.of_int x)) s.data)
    (List.combine sections offsets);
  b

(* ---- Graph ---- *)

type t = {
  lon : int array;
  lat : int array;
  first_out : int array;
  head : int array;
  length : int array;
  metrics : (string * int array) list;
  arc_edge : int array;
  edge_rows : int array;
  total_length_dm : int;
}

let build ~vertices ~edges =
  let n = Table.length vertices in
  let lon = Array.make n 0 and lat = Array.make n 0 in
  Q.scan vertices
  |> Q.iter_rows (fun r ->
      let v = Row.get r Vertices.vertex in
      lon.(v) <- Row.get r Vertices.lon;
      lat.(v) <- Row.get r Vertices.lat);
  (* Directed edges: tail, head, length, one weight per profile, 2 e + r. *)
  let arcs = Dynarray.create () and total = ref 0 in
  let rows = Dynarray.create () and row = ref 0 in
  Q.scan edges
  |> Q.iter_rows (fun r ->
      let s = Row.get r Edges.source and t = Row.get r Edges.target in
      let len = Row.get r Edges.length_dm in
      total := !total + len;
      let e = Dynarray.length rows and kept = ref false in
      List.iter
        (fun (d, tail, head, rev) ->
          let w =
            List.map
              (fun p -> Option.value (Row.get_opt r (Edges.time p d)) ~default:inf)
              Profile.all
          in
          if List.exists (fun w -> w <> inf) w then begin
            kept := true;
            Dynarray.add_last arcs (tail, head, len, w, (2 * e) + rev)
          end)
        [ (Profile.Forward, s, t, 0); (Profile.Backward, t, s, 1) ];
      if !kept then Dynarray.add_last rows !row;
      incr row);
  (* CSR: arcs grouped by tail, in input order within a tail (counting sort). *)
  let m = Dynarray.length arcs in
  let first_out = Array.make (n + 1) 0 in
  Dynarray.iter (fun (u, _, _, _, _) -> first_out.(u + 1) <- first_out.(u + 1) + 1) arcs;
  for u = 0 to n - 1 do
    first_out.(u + 1) <- first_out.(u + 1) + first_out.(u)
  done;
  let next = Array.sub first_out 0 (max n 1) in
  let head = Array.make m 0 and length = Array.make m 0 and arc_edge = Array.make m 0 in
  let weights = List.map (fun _ -> Array.make m 0) Profile.all in
  Dynarray.iter
    (fun (u, v, len, w, ae) ->
      let e = next.(u) in
      next.(u) <- e + 1;
      head.(e) <- v;
      length.(e) <- len;
      arc_edge.(e) <- ae;
      List.iter2 (fun a x -> a.(e) <- x) weights w)
    arcs;
  {
    lon;
    lat;
    first_out;
    head;
    length;
    metrics = List.map2 (fun (p : Profile.t) a -> (p.name, a)) Profile.all weights;
    arc_edge;
    edge_rows = Dynarray.to_array rows;
    total_length_dm = !total;
  }

let to_bytes g =
  let sections =
    [
      { name = "first_out"; dtype = u32; data = g.first_out };
      { name = "head"; dtype = u32; data = g.head };
      { name = "lon"; dtype = i32; data = g.lon };
      { name = "lat"; dtype = i32; data = g.lat };
      { name = "edge:length_dm"; dtype = u32; data = g.length };
    ]
    @ List.map (fun (name, a) -> { name = "edge:" ^ name; dtype = u32; data = a }) g.metrics
  in
  container "OSMGRAPH" 1 sections

let stats g =
  {
    nodes = Array.length g.lon;
    arcs = Array.length g.head;
    length_dm = g.total_length_dm;
    open_arcs =
      List.map
        (fun (name, a) -> (name, Array.fold_left (fun k w -> if w <> inf then k + 1 else k) 0 a))
        g.metrics;
  }

let write file ~vertices ~edges =
  let g = build ~vertices ~edges in
  Out_channel.with_open_bin file (fun oc -> Out_channel.output_bytes oc (to_bytes g));
  stats g
