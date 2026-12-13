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
  |> Q.iter_batches (fun b ->
      let vv = Slice.Int.of_slice (Batch.column b Vertices.vertex) in
      let lonv = Slice.Int.of_slice (Batch.column b Vertices.lon) in
      let latv = Slice.Int.of_slice (Batch.column b Vertices.lat) in
      for i = 0 to Batch.length b - 1 do
        let v = Slice.Int.get vv i in
        lon.(v) <- Slice.Int.get lonv i;
        lat.(v) <- Slice.Int.get latv i
      done);
  let profiles = Array.of_list Profile.all in
  let np = Array.length profiles in
  let fwd_exprs = Array.map (fun p -> Edges.time p Profile.Forward) profiles in
  let bwd_exprs = Array.map (fun p -> Edges.time p Profile.Backward) profiles in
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
  let w = Array.make np inf in
  let[@inline] any_open (cols : Slice.Int.view array) i =
    let any = ref false in
    for k = 0 to np - 1 do
      let c = Array.unsafe_get cols k in
      if (not (Slice.Int.is_null c i)) && Slice.Int.get c i <> inf then any := true
    done;
    !any
  in
  let[@inline] load_weights (cols : Slice.Int.view array) i =
    let any = ref false in
    for k = 0 to np - 1 do
      let c = Array.unsafe_get cols k in
      let x = if Slice.Int.is_null c i then inf else Slice.Int.get c i in
      Array.unsafe_set w k x;
      if x <> inf then any := true
    done;
    !any
  in
  (* Pass 1: out-degrees, kept rows, total length. *)
  let first_out = Array.make (n + 1) 0 and total = ref 0 and kept_rows = ref 0 in
  scan_edges ()
  |> Q.iter_batches (fun b ->
      let srcv = Slice.Int.of_slice (Batch.column b Edges.source) in
      let dstv = Slice.Int.of_slice (Batch.column b Edges.target) in
      let lenv = Slice.Int.of_slice (Batch.column b Edges.length_dm) in
      let fwd = Array.map (fun e -> Slice.Int.of_slice (Batch.column b e)) fwd_exprs in
      let bwd = Array.map (fun e -> Slice.Int.of_slice (Batch.column b e)) bwd_exprs in
      let len_b = Batch.length b in
      let tot = ref !total and kr = ref !kept_rows in
      for i = 0 to len_b - 1 do
        tot := !tot + Slice.Int.get lenv i;
        let open_f = any_open fwd i in
        let open_b = any_open bwd i in
        if open_f then begin
          let tail = Slice.Int.get srcv i in
          first_out.(tail + 1) <- first_out.(tail + 1) + 1
        end;
        if open_b then begin
          let tail = Slice.Int.get dstv i in
          first_out.(tail + 1) <- first_out.(tail + 1) + 1
        end;
        if open_f || open_b then incr kr
      done;
      total := !tot;
      kept_rows := !kr);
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
  |> Q.iter_batches (fun b ->
      let srcv = Slice.Int.of_slice (Batch.column b Edges.source) in
      let dstv = Slice.Int.of_slice (Batch.column b Edges.target) in
      let lenv = Slice.Int.of_slice (Batch.column b Edges.length_dm) in
      let fwd = Array.map (fun expr -> Slice.Int.of_slice (Batch.column b expr)) fwd_exprs in
      let bwd = Array.map (fun expr -> Slice.Int.of_slice (Batch.column b expr)) bwd_exprs in
      let len_b = Batch.length b in
      for i = 0 to len_b - 1 do
        let len = Slice.Int.get lenv i in
        let kept = ref false in
        if load_weights fwd i then begin
          kept := true;
          let tail = Slice.Int.get srcv i and h = Slice.Int.get dstv i in
          let a = next.(tail) in
          next.(tail) <- a + 1;
          Array.unsafe_set head a h;
          Array.unsafe_set length a len;
          Array.unsafe_set arc_edge a (2 * !e);
          for k = 0 to np - 1 do
            Array.unsafe_set (Array.unsafe_get metrics k) a (Array.unsafe_get w k)
          done
        end;
        if load_weights bwd i then begin
          kept := true;
          let tail = Slice.Int.get dstv i and h = Slice.Int.get srcv i in
          let a = next.(tail) in
          next.(tail) <- a + 1;
          Array.unsafe_set head a h;
          Array.unsafe_set length a len;
          Array.unsafe_set arc_edge a ((2 * !e) + 1);
          for k = 0 to np - 1 do
            Array.unsafe_set (Array.unsafe_get metrics k) a (Array.unsafe_get w k)
          done
        end;
        if !kept then begin
          Array.unsafe_set edge_rows !e !row;
          incr e
        end;
        incr row
      done);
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
