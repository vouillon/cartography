(* Benchmark of the OCaml v3 decoding (process CPU time, the best of the passes), on
   the geometry chunks of a map:

     bench_v3 MAP.map [PASSES]

   Chunk format 3: the streams of each chunk, part_lens (BP32, Bp32.decode_into) and
   the points (pt_anchors_rice and pt_deltas_rice, Rice32.decode_into; or, in a map of
   the first format-3 chunks, pt_anchors and pt_deltas in BP32, Bp32.decode_into); then
   whole chunks (Map_chunk_v3.read, then to_chunk), for the current format only. Chunk
   format 2: whole chunks (Map_chunk.read). *)

open Map_format

let best passes f =
  let b = ref infinity in
  for _ = 1 to passes do
    Gc.full_major ();
    let t0 = Sys.time () in
    f ();
    b := Float.min !b (Sys.time () -. t0)
  done;
  !b

let () =
  let map, passes =
    match Sys.argv with
    | [| _; map |] -> (map, 7)
    | [| _; map; p |] -> (map, int_of_string p)
    | _ ->
        prerr_endline "usage: bench_v3 MAP.map [PASSES]";
        exit 2
  in
  let read f = In_channel.with_open_bin f In_channel.input_all in
  let m = Map_manifest.read (Container.source_of_string (read map)) in
  if m.paging.index <> "" then
    Map_manifest.load_index m (Container.source_of_string (read (Filename.concat (Filename.dirname map) m.paging.index)));
  let data = read (Filename.concat (Filename.dirname map) m.data) in
  let src = Container.source_of_string data in
  let chunks =
    List.filter_map
      (fun i ->
        if Map_manifest.is_label_chunk m i then None
        else
          let e = m.chunks.(i) in
          Some (Container.sub_source src ~pos:(int_of_float e.offset) ~len:e.length))
      (List.init (Array.length m.chunks) Fun.id)
  in
  let n = List.length chunks in
  let name = Filename.remove_extension (Filename.basename map) in
  if m.chunk_format = 3 then begin
    let rice = ref true in
    (* Per chunk: part_lens and its count; the two point streams and their counts. *)
    let streams =
      List.map
        (fun s ->
          let c = Container.read ~magic:Map_chunk_v3.magic ~version:Map_chunk_v3.version s in
          let g = Container.i32s c "groups" in
          let nf = ref 0 in
          for k = 0 to (Bigarray.Array1.dim g / 9) - 1 do
            nf := !nf + Int32.to_int g.{(9 * k) + 8}
          done;
          let nf = !nf in
          let extra = Array.fold_left (fun a (_, e) -> a + e) 0 (Bp32.decode_multi_parts (Container.bytes c "multi_parts")) in
          let pl = Container.bytes c "part_lens" in
          let stored = Array.fold_left ( + ) 0 (Bp32.decode pl ~count:(nf + extra)) in
          let a, d =
            match Container.find c "pt_anchors_rice" with
            | Some _ -> (Container.bytes c "pt_anchors_rice", Container.bytes c "pt_deltas_rice")
            | None ->
                rice := false;
                (Container.bytes c "pt_anchors", Container.bytes c "pt_deltas")
          in
          ((pl, nf + extra), [ (a, 2 * nf); (d, 2 * (stored - nf)) ]))
        chunks
    in
    let coding = if !rice then "Rice32" else "BP32" in
    let sum f = List.fold_left (fun (a, b) x -> let c, d = f x in (a + c, b + d)) (0, 0) streams in
    let pl_ints, pl_bytes = sum (fun ((s, k), _) -> (k, String.length s)) in
    let pt_ints, pt_bytes =
      sum (fun (_, l) -> List.fold_left (fun (a, b) (s, k) -> (a + k, b + String.length s)) (0, 0) l)
    in
    Printf.printf "%s: %d geometry chunks; part_lens %d integers in %d bytes; points (%s) %d integers in %d bytes\n" name n
      pl_ints pl_bytes coding pt_ints pt_bytes;
    let out = Array.make (List.fold_left (fun a ((_, k), l) -> List.fold_left (fun a (_, k) -> max a k) (max a k) l) 0 streams) 0 in
    let dec_pt s k =
      if !rice then Rice32.decode_into s ~pos:0 ~len:(String.length s) ~count:k out ~dst:0
      else Bp32.decode_into s ~pos:0 ~len:(String.length s) ~count:k out ~dst:0
    in
    List.iter
      (fun (label, ints, bytes, f) ->
        let t = best passes (fun () -> List.iter f streams) in
        Printf.printf "  %-34s: %7.1f ms, %6.2f ns/integer, %5.0f MB/s decoded (u32), %4.0f MB/s coded\n" label
          (1e3 *. t)
          (1e9 *. t /. float ints)
          (4. *. float ints /. t /. 1e6)
          (float bytes /. t /. 1e6))
      [
        ( "part_lens, Bp32.decode_into", pl_ints, pl_bytes,
          fun ((s, k), _) -> Bp32.decode_into s ~pos:0 ~len:(String.length s) ~count:k out ~dst:0 );
        ( Printf.sprintf "points, %s.decode_into" coding, pt_ints, pt_bytes,
          fun (_, l) -> List.iter (fun (s, k) -> dec_pt s k) l );
      ];
    if !rice then begin
      let points = List.fold_left (fun a s -> a + Map_chunk_v3.points (Map_chunk_v3.read_head s)) 0 chunks in
      List.iter
        (fun (label, f) ->
          let t = best passes (fun () -> List.iter f chunks) in
          Printf.printf "  %-34s: %7.1f ms, %6.3f ms/chunk, %5.1f ns/point\n" label (1e3 *. t)
            (1e3 *. t /. float n)
            (1e9 *. t /. float points))
        [
          ("Map_chunk_v3.read_head", fun s -> ignore (Sys.opaque_identity (Map_chunk_v3.read_head s)));
          ("Map_chunk_v3.read", fun s -> ignore (Sys.opaque_identity (Map_chunk_v3.read s)));
          ( "read + to_chunk",
            fun s -> ignore (Sys.opaque_identity (Map_chunk_v3.to_chunk (Map_chunk_v3.read s))) );
        ]
    end
  end
  else begin
    let t = best passes (fun () -> List.iter (fun s -> ignore (Sys.opaque_identity (Map_chunk.read s))) chunks) in
    Printf.printf "%s: %d geometry chunks (format 2), Map_chunk.read: %.1f ms, %.3f ms/chunk\n" name n (1e3 *. t)
      (1e3 *. t /. float n)
  end
