(* Statistics of the reference routing graph of PBF files. *)

let () =
  let names = [| "car"; "bicycle"; "foot" |] in
  for a = 1 to Array.length Sys.argv - 1 do
    let path = Sys.argv.(a) in
    let t0 = Sys.time () in
    let g = Routing_reference.of_pbf path in
    let t1 = Sys.time () in
    let total =
      List.fold_left
        (fun acc (e : Routing_reference.edge) -> acc + e.length_dm)
        0 g.edges
    in
    Printf.printf "%s\n" path;
    Printf.printf "  vertices: %d\n" (List.length g.vertices);
    Printf.printf "  edges: %d\n" (List.length g.edges);
    Printf.printf "  total length_dm: %d\n" total;
    Array.iteri
      (fun i name ->
        let count f =
          List.length
            (List.filter
               (fun (e : Routing_reference.edge) ->
                 Option.is_some (f e.times.(i)))
               g.edges)
        in
        Printf.printf "  %s: forward open %d, backward open %d\n" name
          (count fst) (count snd))
      names;
    (* sanity checks *)
    let vtx = Hashtbl.create 1024 in
    List.iter
      (fun (id, lon, lat) -> Hashtbl.replace vtx id (lon, lat))
      g.vertices;
    let loops = ref 0 and zero = ref 0 and bad = ref 0 and hops = ref 0 in
    List.iter
      (fun (e : Routing_reference.edge) ->
        if e.source = e.target then incr loops;
        if e.length_dm = 0 then incr zero;
        let n = List.length e.shape in
        hops := !hops + n - 1;
        if
          n < 2
          || List.hd e.shape <> Hashtbl.find vtx e.source
          || List.nth e.shape (n - 1) <> Hashtbl.find vtx e.target
          || e.length_dm < 0
        then incr bad)
      g.edges;
    Printf.printf
      "  hops: %d, loop edges (source=target): %d, zero-length edges: %d, \
       malformed: %d\n"
      !hops !loops !zero !bad;
    Printf.printf "  cpu: %.2f s\n%!" (t1 -. t0)
  done
