open Engine
open Route_tables

type stats = { nodes : int; arcs : int; length_dm : int; open_arcs : (string * int) list }

let inf = 0xFFFF_FFFF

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

(* Two passes over the edges: the first counts the arcs of each tail (and the kept rows),
   the second puts each arc in its place. No list of arcs is built: at the scale of a
   country (tens of millions of arcs) a boxed tuple per arc would take several times
   the arrays themselves. *)
let build ~vertices ~edges =
  let n = Table.length vertices in
  let lon = Array.make n 0 and lat = Array.make n 0 in
  Q.scan vertices
  |> Q.iter_rows (fun r ->
      let v = Row.get r Vertices.vertex in
      lon.(v) <- Row.get r Vertices.lon;
      lat.(v) <- Row.get r Vertices.lat);
  let profiles = Array.of_list Profile.all in
  let np = Array.length profiles in
  let w = Array.make np inf in
  (* The weights of an edge in direction [d] into [w]; whether any is open. *)
  let weights r d =
    let any = ref false in
    Array.iteri
      (fun k p ->
        let x = Option.value (Row.get_opt r (Edges.time p d)) ~default:inf in
        w.(k) <- x;
        if x <> inf then any := true)
      profiles;
    !any
  in
  let directions = [ (Profile.Forward, 0); (Profile.Backward, 1) ] in
  (* Only the columns used: a scan of the whole table decoded the shapes too (France:
     the graph took 8 GB to build, near the cap of the routing pack's cgroup). *)
  let scan_edges () =
    let ints =
      [ Edges.source; Edges.target; Edges.length_dm ]
      @ List.concat_map (fun p -> List.map (fun (d, _) -> Edges.time p d) directions) Profile.all
    in
    Q.scan edges |> Q.select (List.fold_right (fun e acc -> Exprs.(e :: acc)) ints Exprs.[])
  in
  let ends r rev =
    let s = Row.get r Edges.source and t = Row.get r Edges.target in
    if rev = 0 then (s, t) else (t, s)
  in
  (* Pass 1: out-degrees, kept rows, total length. *)
  let first_out = Array.make (n + 1) 0 and total = ref 0 and kept_rows = ref 0 in
  scan_edges ()
  |> Q.iter_rows (fun r ->
      total := !total + Row.get r Edges.length_dm;
      let kept = ref false in
      List.iter
        (fun (d, rev) ->
          if weights r d then begin
            kept := true;
            let tail, _ = ends r rev in
            first_out.(tail + 1) <- first_out.(tail + 1) + 1
          end)
        directions;
      if !kept then incr kept_rows);
  for u = 0 to n - 1 do
    first_out.(u + 1) <- first_out.(u + 1) + first_out.(u)
  done;
  (* Pass 2: arcs grouped by tail, in input order within a tail (counting sort). *)
  let m = first_out.(n) in
  let next = Array.sub first_out 0 (max n 1) in
  let head = Array.make m 0 and length = Array.make m 0 and arc_edge = Array.make m 0 in
  let metrics = Array.init np (fun _ -> Array.make m 0) in
  let edge_rows = Array.make !kept_rows 0 in
  let row = ref 0 and e = ref 0 in
  scan_edges ()
  |> Q.iter_rows (fun r ->
      let len = Row.get r Edges.length_dm in
      let kept = ref false in
      List.iter
        (fun (d, rev) ->
          if weights r d then begin
            kept := true;
            let tail, h = ends r rev in
            let a = next.(tail) in
            next.(tail) <- a + 1;
            head.(a) <- h;
            length.(a) <- len;
            arc_edge.(a) <- (2 * !e) + rev;
            Array.iteri (fun k x -> metrics.(k).(a) <- x) w
          end)
        directions;
      if !kept then begin
        edge_rows.(!e) <- !row;
        incr e
      end;
      incr row);
  {
    lon;
    lat;
    first_out;
    head;
    length;
    metrics = List.mapi (fun k (p : Profile.t) -> (p.name, metrics.(k))) Profile.all;
    arc_edge;
    edge_rows;
    total_length_dm = !total;
  }

let output oc g =
  let u32 name a = { Flat_out.name; dtype = 4; count = Array.length a; write = Flat_out.ints_u32 a } in
  let i32 name a = { (u32 name a) with dtype = 5 } in
  let sections =
    [ u32 "first_out" g.first_out; u32 "head" g.head; i32 "lon" g.lon; i32 "lat" g.lat; u32 "edge:length_dm" g.length ]
    @ List.map (fun (name, a) -> u32 ("edge:" ^ name) a) g.metrics
  in
  ignore (Flat_out.write oc ~magic:"OSMGRAPH" ~version:1 sections : int)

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
  Out_channel.with_open_bin file (fun oc -> output oc g);
  stats g
