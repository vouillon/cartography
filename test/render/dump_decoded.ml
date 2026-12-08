(* The reference of the Rust decoder's differential test (tricodec-rs): the indices the
   OCaml decoder (Map_format.Tri_codec) gives for every chunk of a map that has
   triangles.

     dump_decoded MAP.map OUT.bin

   OUT.bin: per such chunk, little-endian u32: the chunk's index in the manifest, its
   byte offset in the data file, its byte length, the number of indices n, then the n
   indices (u32).

   A map of chunk format 3 (Map_chunk_v3, the reference of tricodec-rs tests/v3.rs):
   per geometry chunk, little-endian u32: its index in the manifest, offset, length,
   the number of points p and of indices n, then the 2p point coordinates (f32 bits)
   and the n indices, as Map_chunk_v3.read and to_chunk then Tri_codec give them. *)

open Map_format

let () =
  match Sys.argv with
  | [| _; map; out |] ->
      let read f = In_channel.with_open_bin f In_channel.input_all in
      let m = Map_manifest.read (Container.source_of_string (read map)) in
      if m.paging.index <> "" then
        Map_manifest.load_index m (Container.source_of_string (read (Filename.concat (Filename.dirname map) m.paging.index)));
      let data = read (Filename.concat (Filename.dirname map) m.data) in
      let src = Container.source_of_string data in
      let b = Buffer.create (1 lsl 20) in
      let u32 v = Buffer.add_int32_le b (Int32.of_int v) in
      let n = ref 0 in
      Array.iteri
        (fun i (e : Map_manifest.chunk) ->
          let pos = int_of_float e.offset in
          if m.chunk_format = 3 then begin
            if not (Map_manifest.is_label_chunk m i) then begin
              let c = Map_chunk_v3.to_chunk (Map_chunk_v3.read (Container.sub_source src ~pos ~len:e.length)) in
              incr n;
              let np = Map_chunk.points c in
              let ind = if Map_chunk.triangle_count c > 0 then Some (Tri_codec.decode c) else None in
              let k = match ind with Some (U16 a) -> Bigarray.Array1.dim a | Some (U32 a) -> Bigarray.Array1.dim a | None -> 0 in
              List.iter u32 [ i; pos; e.length; np; k ];
              for j = 0 to (2 * np) - 1 do
                Buffer.add_int32_le b (Int32.bits_of_float c.points.{j})
              done;
              Option.iter (fun ind -> for j = 0 to k - 1 do u32 (Map_chunk.index_get ind j) done) ind
            end
          end
          else if not (Map_manifest.is_label_chunk m i) then
          let c = Map_chunk.read (Container.sub_source src ~pos ~len:e.length) in
          if Map_chunk.triangle_count c > 0 then begin
            incr n;
            let ind = Tri_codec.decode c in
            let k = match ind with U16 a -> Bigarray.Array1.dim a | U32 a -> Bigarray.Array1.dim a in
            List.iter u32 [ i; pos; e.length; k ];
            for j = 0 to k - 1 do
              u32 (Map_chunk.index_get ind j)
            done
          end)
        m.chunks;
      Out_channel.with_open_bin out (fun oc -> Buffer.output_buffer oc b);
      Printf.printf "%s: %d chunks%s, %d bytes\n" out !n (if m.chunk_format = 3 then " (format 3: points and indices)" else " with triangles") (Buffer.length b)
  | _ ->
      prerr_endline "usage: dump_decoded MAP.map OUT.bin";
      exit 2
