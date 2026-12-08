(* Benchmark of the OCaml v3 decoding (process CPU time, the best of the passes), on
   the geometry chunks of a map:

     bench_v3 MAP.map [PASSES]

   Chunk format 3: the BP32 streams of each chunk (part_lens, pt_anchors, pt_deltas)
   with the first decoder of Bp32 (Int64 accumulator, copied below) and with
   Bp32.decode; then whole chunks (Map_chunk_v3.read, then to_chunk). Chunk format 2:
   whole chunks (Map_chunk.read). *)

open Map_format

(* Bp32.decode of commit bc42cb6. *)
let decode_int64 s ~count =
  let fail = failwith in
  let out = Array.make count 0 in
  let pos = ref 0 and dst = ref 0 in
  while !dst < count do
    if !pos >= String.length s then fail "truncated block header";
    let n = min 32 (count - !dst) in
    let bw = Char.code (String.unsafe_get s !pos) in
    incr pos;
    if bw > 32 then fail "invalid bit width";
    let bytes = ((n * bw) + 7) / 8 in
    if bytes > String.length s - !pos then fail "truncated block payload";
    if bw = 0 then ()
    else begin
      let acc = ref 0L and bits = ref 0 and src = ref !pos in
      let read_byte () =
        let v = Char.code (String.unsafe_get s !src) in
        incr src;
        v
      in
      for i = 0 to n - 1 do
        while !bits < bw do
          acc := Int64.logor !acc (Int64.shift_left (Int64.of_int (read_byte ())) !bits);
          bits := !bits + 8
        done;
        let mask = if bw = 32 then 0xffff_ffffL else Int64.pred (Int64.shift_left 1L bw) in
        out.(!dst + i) <- Int64.to_int (Int64.logand !acc mask);
        acc := Int64.shift_right_logical !acc bw;
        bits := !bits - bw
      done;
      if !bits > 0 && Int64.logand !acc (Int64.pred (Int64.shift_left 1L !bits)) <> 0L then
        fail "non-zero padding bits"
    end;
    pos := !pos + bytes;
    dst := !dst + n
  done;
  if !pos <> String.length s then fail "trailing bytes";
  out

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
    let streams =
      List.concat_map
        (fun s ->
          let t = Map_chunk_v3.read s in
          let c = Container.read ~magic:Map_chunk_v3.magic ~version:Map_chunk_v3.version s in
          let nf = Map_chunk_v3.features t.head in
          let stored = Array.fold_left ( + ) 0 t.part_lens in
          [
            (Container.bytes c "part_lens", Array.length t.part_lens);
            (Container.bytes c "pt_anchors", 2 * nf);
            (Container.bytes c "pt_deltas", 2 * (stored - nf));
          ])
        chunks
    in
    let ints = List.fold_left (fun a (_, k) -> a + k) 0 streams in
    let bytes = List.fold_left (fun a (s, _) -> a + String.length s) 0 streams in
    List.iter (fun (s, k) -> assert (decode_int64 s ~count:k = Bp32.decode s ~count:k)) streams;
    Printf.printf "%s: %d geometry chunks, %d integers in %d BP32 bytes\n" name n ints bytes;
    let out = Array.make (List.fold_left (fun a (_, k) -> max a k) 0 streams) 0 in
    List.iter
      (fun (label, f) ->
        let t = best passes (fun () -> List.iter (fun (s, k) -> f s k) streams) in
        Printf.printf "  BP32 %-28s: %7.1f ms, %6.2f ns/integer, %5.0f MB/s decoded (u32), %4.0f MB/s coded\n" label
          (1e3 *. t)
          (1e9 *. t /. float ints)
          (4. *. float ints /. t /. 1e6)
          (float bytes /. t /. 1e6))
      [
        ("Int64 accumulator (before)", fun s k -> ignore (Sys.opaque_identity (decode_int64 s ~count:k)));
        ("Bp32.decode", fun s k -> ignore (Sys.opaque_identity (Bp32.decode s ~count:k)));
        ( "Bp32.decode_into",
          fun s k -> Bp32.decode_into s ~pos:0 ~len:(String.length s) ~count:k out ~dst:0 );
      ];
    let points = List.fold_left (fun a s -> a + Map_chunk_v3.points (Map_chunk_v3.read_head s)) 0 chunks in
    List.iter
      (fun (label, f) ->
        let t = best passes (fun () -> List.iter f chunks) in
        Printf.printf "  %-28s: %7.1f ms, %6.3f ms/chunk, %5.1f ns/point\n" label (1e3 *. t)
          (1e3 *. t /. float n)
          (1e9 *. t /. float points))
      [
        ("Map_chunk_v3.read_head", fun s -> ignore (Sys.opaque_identity (Map_chunk_v3.read_head s)));
        ("Map_chunk_v3.read", fun s -> ignore (Sys.opaque_identity (Map_chunk_v3.read s)));
        ( "read + to_chunk",
          fun s -> ignore (Sys.opaque_identity (Map_chunk_v3.to_chunk (Map_chunk_v3.read s)))
        );
      ]
  end
  else begin
    let t = best passes (fun () -> List.iter (fun s -> ignore (Sys.opaque_identity (Map_chunk.read s))) chunks) in
    Printf.printf "%s: %d geometry chunks (format 2), Map_chunk.read: %.1f ms, %.3f ms/chunk\n" name n (1e3 *. t)
      (1e3 *. t /. float n)
  end
